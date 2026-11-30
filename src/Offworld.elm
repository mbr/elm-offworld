module Offworld exposing
    ( Replica, empty, applyBatch, invalidate, isStale, model, raw
    , Error(..), errorToString
    )

{-| Snapshot and patch replication with a typed view of the current document.
Apply messages in order and decode the final document once per batch.
Retain the last validated value while waiting for a fresh snapshot after a stream gap.

@docs Replica, empty, applyBatch, invalidate, isStale, model, raw
@docs Error, errorToString

-}

import Json.Decode as D
import JsonPatch


{-| A replica awaiting its first snapshot, holding current data, or retaining stale data.
-}
type Replica a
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


{-| Start a new stream, whose first frame must be a full snapshot.
-}
empty : Replica a
empty =
    AwaitingSnapshot


{-| Require a fresh snapshot while retaining the last validated document and model.
-}
invalidate : Replica a -> Replica a
invalidate replica =
    case replica of
        Current document value ->
            Stale document value

        _ ->
            replica


{-| Whether the retained value belongs to an interrupted stream.
-}
isStale : Replica a -> Bool
isStale replica =
    case replica of
        Stale _ _ ->
            True

        _ ->
            False


{-| Read the latest validated application model, including stale values.
-}
model : Replica a -> Maybe a
model replica =
    case replica of
        AwaitingSnapshot ->
            Nothing

        Current _ value ->
            Just value

        Stale _ value ->
            Just value


{-| Read the latest validated JSON, including stale data and unknown fields.
-}
raw : Replica a -> Maybe D.Value
raw replica =
    case replica of
        AwaitingSnapshot ->
            Nothing

        Current value _ ->
            Just value

        Stale value _ ->
            Just value


{-| Apply an ordered batch of complete text messages.

On failure or reconnection, invalidate the replica before accepting new messages.

-}
applyBatch : D.Decoder a -> List String -> Replica a -> Result Error (Replica a)
applyBatch decoder frames replica =
    case frames of
        [] ->
            Ok replica

        first :: rest ->
            let
                ( baseDocument, patches ) =
                    case replica of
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
