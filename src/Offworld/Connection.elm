module Offworld.Connection exposing (Model, Status(..), statusToString, Msg(..), init, subscriptions, update)

{-| A reconnecting snapshot and patch client with bounded message batching.
Batches flush on animation frames or a background-tab timer. Connection changes
mark the replica stale and clear pending messages.

@docs Model, Status, statusToString, Msg, init, subscriptions, update

-}

import Browser.Events
import Json.Decode as D
import Offworld as Replica
import Process
import Task
import WebsocketSimple as Ws
import WebsocketSimple.Connection as Connection


{-| Connection state and the latest replica.
-}
type alias Model a =
    { connection : Connection.Model
    , replica : Replica.Replica a
    , pending : List String
    , count : Int
    , characters : Int
    , epoch : Int
    , status : Status
    , error : Maybe String
    }


{-| The client's synchronization phase.
-}
type Status
    = Connecting
    | AwaitingSnapshot
    | Connected
    | Reconnecting


{-| A default display label for a synchronization phase.
-}
statusToString : Status -> String
statusToString status =
    case status of
        Connecting ->
            "Connecting"

        AwaitingSnapshot ->
            "Waiting for snapshot"

        Connected ->
            "Connected"

        Reconnecting ->
            "Reconnecting"


{-| `Socket` delivers transport events; `Flush` carries the local batch generation.
-}
type Msg
    = Socket Connection.Msg
    | Flush Int


{-| Open a URL through the supplied command port, reconnecting automatically.
Only the first message of each connection is a snapshot.
-}
init : Ws.CommandPort Msg -> String -> ( Model a, Cmd Msg )
init commandPort url =
    let
        ( connection, action ) =
            Connection.init (Connection.config url)
    in
    ( { connection = connection, replica = Replica.empty, pending = [], count = 0, characters = 0, epoch = 0, status = Connecting, error = Nothing }
    , Connection.perform commandPort Socket action
    )


{-| Subscribe to lifecycle events and request animation frames only while dirty.
-}
subscriptions : Ws.EventPort (Ws.Event Ws.RawMsg) -> Model a -> Sub Msg
subscriptions eventPort model =
    Sub.batch
        [ Connection.subscribe eventPort |> Sub.map Socket
        , if model.count > 0 then
            Browser.Events.onAnimationFrame (\_ -> Flush model.epoch)

          else
            Sub.none
        ]


{-| Handle transport events and validate completed batches with the supplied decoder.

Failures mark the replica stale and trigger reconnection.

-}
update : Ws.CommandPort Msg -> D.Decoder a -> Msg -> Model a -> ( Model a, Cmd Msg )
update commandPort decoder message model =
    case message of
        Flush epoch ->
            if epoch /= model.epoch || model.count == 0 then
                ( model, Cmd.none )

            else
                case Replica.applyBatch decoder (List.reverse model.pending) model.replica of
                    Ok replica ->
                        ( clearBatch { model | replica = replica, status = Connected, error = Nothing }, Cmd.none )

                    Err error ->
                        fail commandPort (Replica.errorToString error) model

        Socket incoming ->
            let
                ( connection, action, event ) =
                    Connection.update incoming model.connection

                next =
                    { model | connection = connection }

                ( handled, command ) =
                    case event of
                        Just (Connection.Established _) ->
                            ( reset AwaitingSnapshot next, Cmd.none )

                        Just (Connection.Text body) ->
                            enqueue commandPort body next

                        Just (Connection.Binary _) ->
                            fail commandPort "Unexpected binary frame" next

                        Just (Connection.Error error) ->
                            fail commandPort (Ws.errorToString error) next

                        Nothing ->
                            if Connection.get model.connection /= Nothing && Connection.get connection == Nothing then
                                ( reset Reconnecting next, Cmd.none )

                            else
                                ( next, Cmd.none )
            in
            ( handled, Cmd.batch [ Connection.perform commandPort Socket action, command ] )


{-| Queue without decoding, rejecting the entire stream on overflow.
-}
enqueue : Ws.CommandPort Msg -> String -> Model a -> ( Model a, Cmd Msg )
enqueue commandPort body model =
    if model.count >= 128 || model.characters + String.length body > 1048576 then
        fail commandPort "Replication backlog exceeded" model

    else
        ( { model | pending = body :: model.pending, count = model.count + 1, characters = model.characters + String.length body }
        , if model.count == 0 then
            Process.sleep 250 |> Task.perform (\_ -> Flush model.epoch)

          else
            Cmd.none
        )


{-| Clear a completed or abandoned batch and invalidate its delayed callbacks.
-}
clearBatch : Model a -> Model a
clearBatch model =
    { model | pending = [], count = 0, characters = 0, epoch = model.epoch + 1 }


{-| Require a fresh snapshot while preserving the last validated value.
-}
reset : Status -> Model a -> Model a
reset status model =
    clearBatch { model | replica = Replica.invalidate model.replica, status = status }


{-| Close unusable streams through the connection manager's standard retry policy.
-}
fail : Ws.CommandPort Msg -> String -> Model a -> ( Model a, Cmd Msg )
fail commandPort reason model =
    let
        ( connection, action ) =
            Connection.fail reason model.connection
    in
    ( reset Reconnecting { model | connection = connection, error = Just reason }
    , Connection.perform commandPort Socket action
    )
