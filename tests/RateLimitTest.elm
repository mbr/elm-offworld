module RateLimitTest exposing (tests)

{-| Scheduling limits around explicit and threshold-triggered flushes.
-}

import Expect
import Json.Decode as D
import Offworld as Replica
import Test exposing (Test, describe, test)
import Time


{-| Flush at a supplied millisecond timestamp.
-}
flushAt : Int -> Replica.Replica Int -> Result Replica.Error (Replica.Replica Int)
flushAt millis =
    Replica.flush (Time.millisToPosix millis) D.int


{-| A rate-limited replica with one committed value and a pending replacement.
-}
pending : Result Replica.Error (Replica.Replica Int)
pending =
    Replica.empty
        |> Replica.withWaitForFlush True
        |> Replica.withMaxFps 2
        |> flushAt 0
        |> Result.andThen (Replica.applyBatch D.int [ "1" ])
        |> Result.andThen (flushAt 0)
        |> Result.andThen (Replica.applyBatch D.int [ """[{"op":"replace","path":"","value":2}]""" ])


{-| Verify interval boundaries and recovery without delaying fresh snapshots.
-}
tests : Test
tests =
    describe "Flush rate"
        [ test "early ticks leave data pending until the interval boundary"
            (\_ ->
                [ 499, 500 ]
                    |> List.map
                        (\millis ->
                            pending
                                |> Result.andThen (flushAt millis)
                                |> Result.map (\replica -> ( Replica.model replica, Replica.hasPending replica ))
                        )
                    |> Expect.equal [ Ok ( Just 1, True ), Ok ( Just 2, False ) ]
            )
        , test "invalidation resets the interval for a fresh snapshot"
            (\_ ->
                pending
                    |> Result.map Replica.invalidate
                    |> Result.andThen (Replica.applyBatch D.int [ "7" ])
                    |> Result.andThen (flushAt 1)
                    |> Result.map Replica.model
                    |> Expect.equal (Ok (Just 7))
            )
        , test "queue thresholds flush without waiting for a tick"
            (\_ ->
                pending
                    |> Result.map (Replica.withMaxMessages 2)
                    |> Result.andThen (Replica.applyBatch D.int [ "[]" ])
                    |> Result.map (\replica -> ( Replica.model replica, Replica.hasPending replica ))
                    |> Expect.equal (Ok ( Just 2, False ))
            )
        ]
