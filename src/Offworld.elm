module Offworld exposing
    ( Replica, empty, withWaitForFlush, applyBatch, hasPending, flush, invalidate, isStale, model, raw
    , Error(..), errorToString
    )

{-| Snapshot and patch replication with a typed view of the current document.
Apply messages in order and decode the final document once per batch.

@docs Replica, empty, withWaitForFlush, applyBatch, hasPending, flush, invalidate, isStale, model, raw
@docs Error, errorToString

-}

import Json.Decode as D
import JsonPatch


{-| A replica with its batching configuration and pending messages.
-}
type Replica a
    = Replica
        { state : State a
        , waitForFlush : Bool
        , pending : List String
        }


{-| The last validated document and its synchronization state.
-}
type State a
    = AwaitingSnapshot
    | Current D.Value a
    | Stale D.Value a


{-| Failures when decoding a message (`InvalidJson`), applying a patch
(`InvalidPatch`), or decoding the final application model (`InvalidModel`).
-}
type Error
    = InvalidJson D.Error
    | InvalidPatch JsonPatch.Error
    | InvalidModel D.Error


{-| Start a new stream, applying messages immediately by default.
-}
empty : Replica a
empty =
    Replica { state = AwaitingSnapshot, waitForFlush = False, pending = [] }


{-| Queue messages until flushed. Disabling this makes the next batch apply all
pending messages immediately.
-}
withWaitForFlush : Bool -> Replica a -> Replica a
withWaitForFlush enabled (Replica replica) =
    Replica { replica | waitForFlush = enabled }


{-| Whether messages are waiting to be applied.
-}
hasPending : Replica a -> Bool
hasPending (Replica replica) =
    not (List.isEmpty replica.pending)


{-| Require a fresh snapshot, clearing pending messages and retaining validated data.
-}
invalidate : Replica a -> Replica a
invalidate (Replica replica) =
    Replica
        { replica
            | pending = []
            , state =
                case replica.state of
                    Current document value ->
                        Stale document value

                    state ->
                        state
        }


{-| Whether the retained value belongs to an interrupted stream.
-}
isStale : Replica a -> Bool
isStale (Replica replica) =
    case replica.state of
        Stale _ _ ->
            True

        _ ->
            False


{-| Read the latest validated application model, including stale values.
-}
model : Replica a -> Maybe a
model (Replica replica) =
    case replica.state of
        AwaitingSnapshot ->
            Nothing

        Current _ value ->
            Just value

        Stale _ value ->
            Just value


{-| Read the latest validated JSON, including stale data and unknown fields.
-}
raw : Replica a -> Maybe D.Value
raw (Replica replica) =
    case replica.state of
        AwaitingSnapshot ->
            Nothing

        Current value _ ->
            Just value

        Stale value _ ->
            Just value


{-| Accept an ordered batch of complete text messages, applying it immediately
unless configured to wait for a flush.

On failure or reconnection, invalidate the replica before accepting new messages.

-}
applyBatch : D.Decoder a -> List String -> Replica a -> Result Error (Replica a)
applyBatch decoder frames (Replica replica) =
    let
        queued =
            Replica { replica | pending = List.foldl (::) replica.pending frames }
    in
    if replica.waitForFlush then
        Ok queued

    else
        flush decoder queued


{-| Apply all pending messages and decode their final application model.
-}
flush : D.Decoder a -> Replica a -> Result Error (Replica a)
flush decoder (Replica replica) =
    applyFrames decoder (List.reverse replica.pending) replica.state
        |> Result.map (\state -> Replica { replica | state = state, pending = [] })


{-| Interpret messages according to the stream's snapshot boundary.
-}
applyFrames : D.Decoder a -> List String -> State a -> Result Error (State a)
applyFrames decoder frames state =
    case frames of
        [] ->
            Ok state

        first :: rest ->
            let
                ( baseDocument, patches ) =
                    case state of
                        AwaitingSnapshot ->
                            ( D.decodeString D.value first |> Result.mapError InvalidJson, rest )

                        Current value _ ->
                            ( Ok value, frames )

                        Stale _ _ ->
                            ( D.decodeString D.value first |> Result.mapError InvalidJson, rest )
            in
            baseDocument
                |> Result.andThen (applyPatches patches)
                |> Result.andThen
                    (\document ->
                        D.decodeValue decoder document |> Result.mapError InvalidModel |> Result.map (Current document)
                    )


{-| Decode patch frames before applying them to the current raw document.
-}
applyPatches : List String -> D.Value -> Result Error D.Value
applyPatches frames document =
    frames
        |> List.foldr (\frame rest -> Result.map2 (::) (D.decodeString JsonPatch.decoder frame |> Result.mapError InvalidJson) rest) (Ok [])
        |> Result.andThen (\patches -> JsonPatch.applyBatch patches document |> Result.mapError InvalidPatch)


{-| Describe a synchronization failure for display or logging.
-}
errorToString : Error -> String
errorToString error =
    case error of
        InvalidJson cause ->
            D.errorToString cause

        InvalidPatch cause ->
            JsonPatch.errorToString cause

        InvalidModel cause ->
            D.errorToString cause
