module Offworld exposing
    ( Replica, empty, withWaitForFlush, withMaxMessages, withMaxCharacters, withMaxFps, applyBatch, hasPending, flush, invalidate, isStale, model, raw
    , Error(..), errorToString
    )

{-| Snapshot and patch replication with a typed view of the current document.
Apply messages in order and decode the final document once per batch.

@docs Replica, empty, withWaitForFlush, withMaxMessages, withMaxCharacters, withMaxFps, applyBatch, hasPending, flush, invalidate, isStale, model, raw
@docs Error, errorToString

-}

import Json.Decode as D
import JsonPatch
import Time exposing (Posix)


{-| A replica with its batching configuration and pending messages.
-}
type Replica a
    = Replica
        { state : State a
        , waitForFlush : Bool
        , pending : List String
        , count : Int
        , characters : Int
        , maxMessages : Maybe Int
        , maxCharacters : Maybe Int
        , maxFps : Maybe Int
        , lastFlush : Maybe Int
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
    Replica { state = AwaitingSnapshot, waitForFlush = False, pending = [], count = 0, characters = 0, maxMessages = Nothing, maxCharacters = Nothing, maxFps = Nothing, lastFlush = Nothing }


{-| Queue messages until flushed. Disabling this makes the next batch apply all
pending messages immediately.
-}
withWaitForFlush : Bool -> Replica a -> Replica a
withWaitForFlush enabled (Replica replica) =
    Replica { replica | waitForFlush = enabled }


{-| Flush when the queued message count reaches this threshold, clamped to at
least one. No count threshold is configured by default.
-}
withMaxMessages : Int -> Replica a -> Replica a
withMaxMessages count (Replica replica) =
    Replica { replica | maxMessages = Just (max 1 count) }


{-| Flush when queued text reaches this many characters, clamped to at least one.
No size threshold is configured by default. Incoming batches are kept together.
-}
withMaxCharacters : Int -> Replica a -> Replica a
withMaxCharacters characters (Replica replica) =
    Replica { replica | maxCharacters = Just (max 1 characters) }


{-| Limit scheduled flushes per second, clamped to at least one. Enable deferred
batching with `withWaitForFlush True`. There is no rate limit by default.
Threshold-triggered flushes bypass this limit.
-}
withMaxFps : Int -> Replica a -> Replica a
withMaxFps fps (Replica replica) =
    Replica { replica | maxFps = Just (max 1 fps) }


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
            , count = 0
            , characters = 0
            , lastFlush = Nothing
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
unless configured to wait for a flush. Queue thresholds can trigger an earlier flush.

On failure or reconnection, invalidate the replica before accepting new messages.

-}
applyBatch : D.Decoder a -> List String -> Replica a -> Result Error (Replica a)
applyBatch decoder frames (Replica replica) =
    let
        queued =
            { replica
                | pending = List.foldl (::) replica.pending frames
                , count = replica.count + List.length frames
                , characters = replica.characters + List.sum (List.map String.length frames)
            }
    in
    if not replica.waitForFlush || reached queued.maxMessages queued.count || reached queued.maxCharacters queued.characters then
        flushPending decoder (Replica queued)

    else
        Ok (Replica queued)


{-| Apply pending messages using a timer or animation-frame timestamp. Calls
before the configured FPS interval has elapsed leave messages pending.
-}
flush : Posix -> D.Decoder a -> Replica a -> Result Error (Replica a)
flush time decoder ((Replica replica) as original) =
    let
        now =
            Time.posixToMillis time

        ready =
            case ( replica.lastFlush, replica.maxFps ) of
                ( Just previous, Just fps ) ->
                    now < previous || toFloat (now - previous) >= 1000 / toFloat fps

                _ ->
                    True
    in
    if hasPending original && ready then
        flushPending decoder original
            |> Result.map (\(Replica flushed) -> Replica { flushed | lastFlush = Just now })

    else
        Ok original


{-| Commit the pending batch regardless of scheduling limits.
-}
flushPending : D.Decoder a -> Replica a -> Result Error (Replica a)
flushPending decoder (Replica replica) =
    applyFrames decoder (List.reverse replica.pending) replica.state
        |> Result.map (\state -> Replica { replica | state = state, pending = [], count = 0, characters = 0 })


{-| Whether a configured queue threshold has been reached.
-}
reached : Maybe Int -> Int -> Bool
reached threshold value =
    case threshold of
        Just limit ->
            value >= limit

        Nothing ->
            False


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
    if List.isEmpty frames then
        Ok document

    else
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
