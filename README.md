# elm-offworld

An Elm client for Offworld: snapshot and JSON Patch synchronization over WebSocket.

## Protocol

Each connection starts with a complete JSON snapshot in a text message. Every subsequent text message contains an RFC 6902 JSON Patch array, applied in order to the current document. The snapshot can be any JSON value.

The server delivers a continuous sequence of updates from the snapshot onward, closing the connection if an update would be lost. On disconnection, malformed data, patch failure, or application decoding failure, the client marks its replica stale and reconnects for a fresh snapshot.

## Applying messages

`Offworld` retains raw JSON alongside its typed interpretation, preserving fields your decoder ignores. It applies all patches in a batch before decoding the final application model.

```elm
import Json.Decode as Decode
import Offworld

result =
    Offworld.applyBatch (Decode.field "count" Decode.int)
        [ """{"count":1}"""
        , """[{"op":"replace","path":"/count","value":2}]"""
        ]
        Offworld.empty
        |> Result.map Offworld.model

-- Ok (Just 2)
```

Keep the returned replica for subsequent batches. Call `Offworld.invalidate` on failure or reconnection to require a fresh snapshot while retaining the last validated data. `Offworld.model` and `Offworld.raw` continue returning that data; use `Offworld.isStale` to decide how to display it.

## Batching

Enable deferred application with `withWaitForFlush True`, then call `flush` with timestamps from a timer or animation-frame subscription. Subscribe only while `hasPending` is true:

```elm
import Browser.Events
import Json.Decode as Decode
import Offworld
import Time


type Msg
    = Received String
    | Flush Time.Posix


initial : Offworld.Replica Int
initial =
    Offworld.empty
        |> Offworld.withWaitForFlush True
        |> Offworld.withMaxMessages 128
        |> Offworld.withMaxCharacters 1048576


updateReplica : Msg -> Offworld.Replica Int -> Result Offworld.Error (Offworld.Replica Int)
updateReplica message replica =
    case message of
        Received frame ->
            Offworld.applyBatch (Decode.field "count" Decode.int) [ frame ] replica

        Flush now ->
            Offworld.flush now (Decode.field "count" Decode.int) replica


subscriptions : Offworld.Replica Int -> Sub Msg
subscriptions replica =
    if Offworld.hasPending replica then
        Browser.Events.onAnimationFrame Flush

    else
        Sub.none
```

Store successful results from `updateReplica`; on an error, invalidate and reconnect as above. In an application's subscriptions, pass its replica to `subscriptions` and map `Msg` into the application's message type with `Sub.map`.

For a fixed cadence, replace `Browser.Events.onAnimationFrame Flush` with `Time.every 100 Flush`. Neither approach requires an FPS setting. Add `Offworld.withMaxFps 30` to the builder to leave messages pending when callbacks arrive too soon.

The optional message and character thresholds trigger an immediate flush when reached, keeping each incoming batch together. These flushes bypass the FPS limit. Invalidation clears the queue and resets the flush interval while preserving configuration and the last validated value.
