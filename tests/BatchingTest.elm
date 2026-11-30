module BatchingTest exposing (tests)

{-| Deferred application and stream boundaries.
-}

import Expect
import Json.Decode as D
import Offworld as Replica
import Test exposing (Test, describe, test)


{-| Exercise queues through the public replica API.
-}
tests : Test
tests =
    describe "Batching"
        [ test "messages remain pending until their final model is flushed"
            (\_ ->
                Replica.empty
                    |> Replica.withWaitForFlush True
                    |> Replica.applyBatch D.int [ "\"intermediate\"" ]
                    |> Result.andThen (Replica.applyBatch D.int [ """[{"op":"replace","path":"","value":3}]""" ])
                    |> Result.andThen
                        (\queued ->
                            Replica.flush D.int queued
                                |> Result.map
                                    (\flushed ->
                                        ( ( Replica.model queued, Replica.hasPending queued )
                                        , ( Replica.model flushed, Replica.hasPending flushed )
                                        )
                                    )
                        )
                    |> Expect.equal (Ok ( ( Nothing, True ), ( Just 3, False ) ))
            )
        , test "invalidation abandons pending messages and preserves batching configuration"
            (\_ ->
                Replica.applyBatch D.int [ "1" ] Replica.empty
                    |> Result.map (Replica.withWaitForFlush True)
                    |> Result.andThen (Replica.applyBatch D.int [ "obsolete" ])
                    |> Result.map Replica.invalidate
                    |> Result.andThen (Replica.applyBatch D.int [ "7" ])
                    |> Result.andThen
                        (\queued ->
                            Replica.flush D.int queued
                                |> Result.map
                                    (\flushed ->
                                        ( ( Replica.model queued, Replica.isStale queued )
                                        , ( Replica.model flushed, Replica.isStale flushed )
                                        )
                                    )
                        )
                    |> Expect.equal (Ok ( ( Just 1, True ), ( Just 7, False ) ))
            )
        ]
