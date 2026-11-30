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

## Managed connections

`Offworld.Connection` handles reconnection and bounded batching using `mbr/elm-wss`. Supply the command and event ports connected to that package's JavaScript runtime.
