module ConnectionTest exposing (tests)

{-| Batching, recovery, and queue limits around the WebSocket connection manager.
-}

import Expect
import Json.Decode as D
import Offworld as Replica
import Offworld.Connection as Stream
import Test exposing (Test, describe, test)
import WebsocketSimple as Ws
import WebsocketSimple.Connection as Connection


{-| Advance the stream without executing browser effects.
-}
step : Stream.Msg -> Stream.Model Int -> Stream.Model Int
step message model =
    Stream.update (\_ -> Cmd.none) D.int message model |> Tuple.first


{-| Deliver an event from a specific socket generation.
-}
socket : Int -> Ws.RawMsg -> Stream.Model Int -> Stream.Model Int
socket generation message =
    step (Stream.Socket (Connection.receive { handle = Ws.handle ("elm-wss:default:" ++ String.fromInt generation), timestamp = 0, message = message }))


{-| Flush the currently pending batch.
-}
flush : Stream.Model Int -> Stream.Model Int
flush model =
    step (Stream.Flush model.epoch) model


{-| An established connection awaiting its first snapshot.
-}
initial : Stream.Model Int
initial =
    Stream.init (\_ -> Cmd.none) "ws://example/view" |> Tuple.first |> socket 1 (Ws.Connected Nothing)


{-| An established connection with a validated snapshot.
-}
current : Stream.Model Int
current =
    initial |> socket 1 (Ws.Text "1") |> flush


{-| A failed stream retains validated data and abandons its pending batch.
-}
expectFailure : Maybe Int -> Stream.Model Int -> Expect.Expectation
expectFailure value model =
    Expect.equal
        { value = value, stale = value /= Nothing, queue = ( [], 0, 0 ), connected = False, error = True, status = Stream.Reconnecting }
        { value = Replica.model model.replica
        , stale = Replica.isStale model.replica
        , queue = ( model.pending, model.count, model.characters )
        , connected = Connection.get model.connection /= Nothing
        , error = model.error /= Nothing
        , status = model.status
        }


{-| Exercise stream boundaries and recovery from unusable input.
-}
tests : Test
tests =
    describe "Managed replica stream"
        [ test "messages wait for a flush and obsolete callbacks leave the next batch pending"
            (\_ ->
                let
                    queued =
                        initial |> socket 1 (Ws.Text "0") |> socket 1 (Ws.Text """[{"op":"replace","path":"","value":2}]""")

                    committed =
                        flush queued

                    next =
                        committed |> socket 1 (Ws.Text """[{"op":"replace","path":"","value":3}]""") |> step (Stream.Flush queued.epoch)
                in
                Expect.equal
                    { before = Nothing, committed = Just 2, pending = 1, after = Just 3, phases = ( Stream.AwaitingSnapshot, Stream.Connected ) }
                    { before = Replica.model queued.replica
                    , committed = Replica.model committed.replica
                    , pending = next.count
                    , after = Replica.model (flush next).replica
                    , phases = ( queued.status, committed.status )
                    }
            )
        , test "reconnection clears pending data and ignores old events until a fresh snapshot arrives"
            (\_ ->
                let
                    queued =
                        current |> socket 1 (Ws.Text "[]")

                    ( connection, _ ) =
                        Connection.reconnect queued.connection

                    waiting =
                        { queued | connection = connection }
                            |> socket 2 (Ws.Connected Nothing)
                            |> socket 1 (Ws.Text "obsolete")
                            |> socket 2 (Ws.Text "7")
                            |> step (Stream.Flush queued.epoch)

                    fresh =
                        flush waiting
                in
                Expect.equal
                    { retained = Just 1, stale = True, pending = 1, fresh = Just 7, recovered = True, phases = ( Stream.AwaitingSnapshot, Stream.Connected ) }
                    { retained = Replica.model waiting.replica
                    , stale = Replica.isStale waiting.replica
                    , pending = waiting.count
                    , fresh = Replica.model fresh.replica
                    , recovered = not (Replica.isStale fresh.replica)
                    , phases = ( waiting.status, fresh.status )
                    }
            )
        , test "disconnection marks the committed replica stale and clears pending updates"
            (\_ ->
                let
                    disconnected =
                        current
                            |> socket 1 (Ws.Text "[]")
                            |> socket 1 (Ws.Disconnected { code = 1006, reason = "", wasClean = False, initiatedLocally = False })
                in
                Expect.equal
                    { value = Just 1, stale = True, pending = 0, status = Stream.Reconnecting }
                    { value = Replica.model disconnected.replica, stale = Replica.isStale disconnected.replica, pending = disconnected.count, status = disconnected.status }
            )
        , test "invalid messages abandon the batch while preserving the last validated model"
            (\_ ->
                Expect.all
                    [ \_ -> initial |> socket 1 (Ws.Text "{") |> flush |> expectFailure Nothing
                    , socket 1 (Ws.Text "{") >> flush >> expectFailure (Just 1)
                    , socket 1 (Ws.Text """[{"op":"remove","path":"/missing"}]""") >> flush >> expectFailure (Just 1)
                    , socket 1 (Ws.Text """[{"op":"replace","path":"","value":"invalid schema"}]""") >> flush >> expectFailure (Just 1)
                    ]
                    current
            )
        , test "either queue limit forces recovery"
            (\_ ->
                Expect.all
                    [ socket 1 (Ws.Text (String.repeat 1048577 "x")) >> expectFailure (Just 1)
                    , \model -> List.range 1 129 |> List.foldl (\_ -> socket 1 (Ws.Text "[]")) model |> expectFailure (Just 1)
                    ]
                    current
            )
        ]
