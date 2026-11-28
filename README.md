# elm-offworld

An Elm client for Offworld: snapshot and JSON Patch synchronization over WebSocket.

## Protocol

Each connection starts with a complete JSON snapshot in a text message. Every subsequent text message contains an RFC 6902 JSON Patch array, applied in order to the current document. A message contains one complete JSON value, regardless of WebSocket frame fragmentation.

There are no sequence numbers, revisions, acknowledgements, or resume tokens. Every new connection starts with a fresh snapshot. The snapshot can be any JSON value; its position in the stream distinguishes it from a patch.

The server must coordinate the snapshot with subsequent patches so no updates are missed. If it cannot deliver every patch, it closes the connection rather than skipping one. The client discards its replica on disconnection, malformed data, patch failure, or application decoding failure and reconnects.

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

Keep the returned replica for subsequent batches. Start again with `Offworld.empty` whenever you open a new connection.

## Managed connections

`Offworld.Connection` handles reconnection and bounded batching using `mbr/elm-wss`. Supply the command and event ports connected to that package's JavaScript runtime.

Initialize with `init commandPort url`, pass messages through `update commandPort decoder`, and include `subscriptions eventPort model` in your subscriptions. Read the current value with `Offworld.model model.replica`.

Pending messages flush on animation frames, with a 250 ms timer fallback. A backlog exceeding 128 messages or 1,048,576 characters triggers reconnection. Authentication, server publication cadence, and application schemas are outside the protocol.
