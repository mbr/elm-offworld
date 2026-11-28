module ConnectionTest exposing (tests)

{-| Verifies application batching and generation boundaries around `elm-wss`.
-}

import Expect
import Json.Decode as D
import Offworld as Replica
import Offworld.Connection as Stream
import Test exposing (Test, describe, test)
import WebsocketSimple as Ws
import WebsocketSimple.Connection as Connection


{-| Advance the real stream state machine without executing browser effects.
-}
step : Stream.Msg -> Stream.Model Int -> Stream.Model Int
step message model =
    Stream.update (\_ -> Cmd.none) D.int message model |> Tuple.first


{-| Deliver a timestamped event from a specific socket generation.
-}
socket : Int -> Ws.RawMsg -> Stream.Model Int -> Stream.Model Int
socket generation message =
    step (Stream.Socket (Connection.receive { handle = Ws.handle ("elm-wss:default:" ++ String.fromInt generation), timestamp = 0, message = message }))


{-| Begin an established stream whose next frame must be a snapshot.
-}
initial : Stream.Model Int
initial =
    Stream.init (\_ -> Cmd.none) "ws://example/view" |> Tuple.first |> socket 1 (Ws.Connected Nothing)


{-| Exercise batching, stale callbacks, reconnects, and both backlog limits.
-}
tests : Test
tests =
    describe "Managed replica stream"
        [ test "decode once per ordered batch and ignore obsolete timer callbacks"
            (\_ ->
                let
                    queued =
                        initial |> socket 1 (Ws.Text "0") |> socket 1 (Ws.Text """[{"op":"replace","path":"","value":2}]""")

                    committed =
                        step (Stream.Flush queued.epoch) queued

                    next =
                        committed |> socket 1 (Ws.Text """[{"op":"replace","path":"","value":3}]""") |> step (Stream.Flush queued.epoch)
                in
                Expect.equal ( ( Nothing, Just 2 ), ( 1, Just 3 ) )
                    ( ( Replica.model queued.replica, Replica.model committed.replica )
                    , ( next.count, Replica.model (step (Stream.Flush next.epoch) next).replica )
                    )
            )
        , test "reconnection discards queued data and ignores old socket events and timers"
            (\_ ->
                let
                    queued =
                        initial |> socket 1 (Ws.Text "1")

                    ( connection, _ ) =
                        Connection.reconnect queued.connection

                    reopened =
                        { queued | connection = connection } |> socket 2 (Ws.Connected Nothing)

                    next =
                        reopened |> socket 1 (Ws.Text "stale") |> socket 2 (Ws.Text "7") |> step (Stream.Flush queued.epoch)
                in
                Expect.equal ( Nothing, 1, Just 7 )
                    ( Replica.model next.replica, next.count, Replica.model (step (Stream.Flush next.epoch) next).replica )
            )
        , test "disconnection discards the committed replica and pending updates"
            (\_ ->
                let
                    committed =
                        initial |> socket 1 (Ws.Text "1") |> step (Stream.Flush initial.epoch)

                    disconnected =
                        committed
                            |> socket 1 (Ws.Text "[]")
                            |> socket 1 (Ws.Disconnected { code = 1006, reason = "", wasClean = False, initiatedLocally = False })
                in
                Expect.equal ( Nothing, 0, Nothing )
                    ( Replica.model disconnected.replica, disconnected.count, Connection.get disconnected.connection )
            )
        , test "overflow or invalid data fails the connection and clears all pending state"
            (\_ ->
                let
                    oversized =
                        initial |> socket 1 (Ws.Text (String.repeat 1048577 "x"))

                    overfull =
                        List.range 1 129 |> List.foldl (\_ -> socket 1 (Ws.Text "0")) initial

                    invalid =
                        initial |> socket 1 (Ws.Text "\"not an integer\"") |> step (Stream.Flush initial.epoch)

                    malformed =
                        initial |> socket 1 (Ws.Text "{") |> step (Stream.Flush initial.epoch)

                    failedPatch =
                        initial
                            |> socket 1 (Ws.Text "0")
                            |> socket 1 (Ws.Text """[{"op":"remove","path":"/missing"}]""")
                            |> step (Stream.Flush initial.epoch)
                in
                [ oversized, overfull, invalid, malformed, failedPatch ]
                    |> List.all
                        (\model ->
                            model.count == 0 && Connection.get model.connection == Nothing && Replica.model model.replica == Nothing && model.error /= Nothing
                        )
                    |> Expect.equal True
            )
        ]
