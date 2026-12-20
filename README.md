# elm-offworld

`elm-offworld` keeps a typed Elm model in sync with a JSON document on the server. The application uses a single decoder for the complete document.

## The Offworld protocol

Each WebSocket connection starts with a complete JSON snapshot in a text message. Every subsequent text message contains a [JSON Patch](https://www.rfc-editor.org/rfc/rfc6902). The client applies these patches in order.

If the server cannot deliver an update, it closes the connection. Reconnection starts with a fresh snapshot.

See [Prior art and related projects](https://github.com/mbr/elm-offworld/blob/main/PRIOR_ART.md) for a comparison with Meteor, LiveState, and other synchronization protocols.

## Applying messages

In this example, a snapshot of a departure board is followed by a platform change. `Offworld.applyBatch` applies the change before decoding the updated board once.

```elm
import Json.Decode as Decode
import Offworld


platforms =
    Decode.dict (Decode.field "platform" Decode.string)


result =
    Offworld.applyBatch platforms
        [ """{"ICE42":{"platform":"3"},"RE7":{"platform":"1"}}"""
        , """[{"op":"replace","path":"/ICE42/platform","value":"5"}]"""
        ]
        Offworld.empty
        |> Result.map Offworld.model

-- Ok (Just (Dict.fromList [ ( "ICE42", "5" ), ( "RE7", "1" ) ]))
```

Keep the returned replica for the next batch. It retains the full JSON document, including fields your decoder ignores.

On disconnection or error, call `Offworld.invalidate` and reconnect. `Offworld.model` keeps the last valid value available; `Offworld.isStale` tells you when it's out of date.

## Batching

By default, `applyBatch` updates the replica immediately. With `withWaitForFlush True`, it queues incoming messages instead. A call to `flush` applies all pending messages in order and decodes the resulting document once.

Subscribe to animation frames only while messages are pending. If the browser pauses animation frames in a background tab, `withMaxMessages 128` flushes the queue as soon as it reaches 128 messages.

```elm
import Browser.Events
import Dict exposing (Dict)
import Json.Decode as Decode
import Offworld
import Time


type Msg
    = Received String
    | Flush Time.Posix


type alias Board =
    Offworld.Replica (Dict String String)


platforms =
    Decode.dict (Decode.field "platform" Decode.string)


initial : Board
initial =
    Offworld.empty
        |> Offworld.withWaitForFlush True
        |> Offworld.withMaxMessages 128


updateReplica : Msg -> Board -> Result Offworld.Error Board
updateReplica message replica =
    case message of
        Received frame ->
            Offworld.applyBatch platforms [ frame ] replica

        Flush now ->
            Offworld.flush now platforms replica


subscriptions : Board -> Sub Msg
subscriptions replica =
    if Offworld.hasPending replica then
        Browser.Events.onAnimationFrame Flush

    else
        Sub.none
```

For a fixed interval, use `Time.every 100 Flush` instead of `Browser.Events.onAnimationFrame Flush`. Both work without `withMaxFps`.
