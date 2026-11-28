module Offworld exposing
    ( Replica, empty, applyBatch, model, raw
    , Error(..), errorToString
    )

{-| Snapshot and patch replication with a typed view of the current document.
Apply messages in order and decode the final document once per batch.
Start with an empty replica for each connection.

@docs Replica, empty, applyBatch, model, raw
@docs Error, errorToString

-}

import Json.Decode as D
import JsonPatch


{-| A replica is either awaiting a snapshot or holds an atomically validated pair.
-}
type Replica a
    = AwaitingSnapshot
    | Current D.Value a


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


{-| Read the latest validated application model.
-}
model : Replica a -> Maybe a
model replica =
    case replica of
        AwaitingSnapshot ->
            Nothing

        Current _ value ->
            Just value


{-| Read the exact replicated JSON, including fields unknown to the typed decoder.
-}
raw : Replica a -> Maybe D.Value
raw replica =
    case replica of
        AwaitingSnapshot ->
            Nothing

        Current value _ ->
            Just value


{-| Apply an ordered batch of complete text messages. The first message of a new
replica is a snapshot; all subsequent messages are patches. Decode the application
model only after the last patch. An empty batch leaves the replica unchanged.

On failure, discard the replica and reconnect for a fresh snapshot.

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
