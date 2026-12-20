# Prior art and related projects

The Offworld protocol replicates one server-computed JSON document per WebSocket connection. The first message is a snapshot. Each subsequent message is an RFC 6902 patch. The position of a message determines its meaning, so an array is a valid snapshot even if it looks like a patch.

## Streaming a document

[Steve](https://github.com/WebDevEngines/steve) uses much the same sequence over Server-Sent Events. Publishers submit complete documents over HTTP. Subscribers get the current document on connection, then JSON patches.

[WebSocket JSON Patch](https://cetra3.github.io/blog/synchronising-with-websocket/) demonstrates a closely related Rust implementation. An Axum server serializes application state with Serde, computes a diff, and broadcasts it to connected clients. The example uses explicit `Full` and `Patch` messages and accepts actions from clients.

[go-realtime](https://github.com/jpillora/go-realtime/blob/master/object.go) tracked versions of Go objects and chose between sending a patch and sending the full object. Its successor, [Velox](https://github.com/jpillora/velox#protocol), can compute changes against retained versions. The Offworld Rust publisher compares the encoded diff with a single `replace` operation at the document root and sends the smaller patch.

## Choosing what to replicate

[Meteor's DDP](https://github.com/meteor/meteor/blob/devel/packages/ddp/DDP.md) keeps collections of identified documents in sync. A client subscribes to named publications and receives `added`, `changed`, and `removed` messages. Overlapping subscriptions contribute to the same local collection. With Offworld, the server assembles the view before publishing it, and the Elm application decodes that view as a single value.

[GraphQL Live Query](https://github.com/n1ru4l/graphql-live-query) takes a different approach: the client supplies a query. Its optional [patch middleware](https://github.com/n1ru4l/graphql-live-query/blob/main/packages/graphql-live-query-patch/src/createLiveQueryPatchGenerator.ts) compares successive query results and numbers each update so the client can detect gaps.

## Recovering from a gap

[LiveState](https://github.com/launchscout/live_state) sends versioned JSON patches over Phoenix channels. If a patch arrives out of sequence, the [client requests fresh state](https://github.com/launchscout/phx-live-state/blob/main/src/LiveState.ts) on the same channel.

Offworld relies on ordered delivery within a connection. If a subscriber falls behind and the server would have to drop a patch, it closes that connection. Starting each connection with a fresh snapshot can cost more bandwidth, but lets the server discard the patch history. [RFC 8895, section 13](https://www.rfc-editor.org/rfc/rfc8895.html#section-13) explains the same tradeoff for ALTO update streams: even a server that buffers updates must be able to send a full replacement when a client has been away too long.
