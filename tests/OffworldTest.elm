module OffworldTest exposing (tests)

{-| Snapshot and patch integration with raw and typed replica state.
-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Offworld as Replica
import Test exposing (Test, describe, test)


{-| Verify document retention, batch decoding, and message interpretation.
-}
tests : Test
tests =
    describe "Replication"
        [ test "batches decode only their final model and retain unknown fields when stale"
            (\_ ->
                Replica.applyBatch (D.field "n" D.int)
                    [ """{"n":"pending","hidden":1}"""
                    , """[{"op":"replace","path":"/n","value":2}]"""
                    ]
                    Replica.empty
                    |> Result.andThen
                        (Replica.applyBatch (D.field "n" D.int)
                            [ """[{"op":"replace","path":"/n","value":"pending"}]"""
                            , """[{"op":"replace","path":"/n","value":3},{"op":"replace","path":"/hidden","value":4}]"""
                            ]
                        )
                    |> Result.map
                        (Replica.invalidate
                            >> (\replica ->
                                    { model = Replica.model replica
                                    , raw = Replica.raw replica |> Maybe.map (E.encode 0)
                                    , stale = Replica.isStale replica
                                    }
                               )
                        )
                    |> Expect.equal (Ok { model = Just 3, raw = Just """{"hidden":4,"n":3}""", stale = True })
            )
        , test "an array snapshot is distinguished from patches by message position"
            (\_ ->
                Replica.applyBatch (D.list D.int)
                    [ "[1]"
                    , """[{"op":"add","path":"/-","value":2}]"""
                    ]
                    Replica.empty
                    |> Result.map Replica.model
                    |> Expect.equal (Ok (Just [ 1, 2 ]))
            )
        ]
