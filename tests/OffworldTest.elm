module OffworldTest exposing (tests)

{-| Snapshot and patch integration with raw and typed replica state.
-}

import Dict
import Expect
import Json.Decode as D
import Offworld as Replica
import Test exposing (Test, describe, test)


{-| Verify document retention, batch decoding, and message interpretation.
-}
tests : Test
tests =
    describe "Replication"
        [ test "literal object keys survive both separate and batched updates"
            (\_ ->
                let
                    snapshot =
                        """{"__proto__":7,"hasOwnProperty":0}"""

                    update =
                        """[{"op":"replace","path":"/__proto__","value":8}]"""

                    apply =
                        Replica.applyBatch (D.dict D.int)

                    expected =
                        Ok (Just (Dict.fromList [ ( "__proto__", 8 ), ( "hasOwnProperty", 0 ) ]))
                in
                [ apply [ snapshot ] Replica.empty |> Result.andThen (apply [ update ])
                , apply [ snapshot, update ] Replica.empty
                ]
                    |> List.map (Result.map Replica.model)
                    |> Expect.equal [ expected, expected ]
            )
        , test "batches decode only their final model and retain unknown fields when stale"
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
                                    , raw = Replica.raw replica |> Maybe.map (D.decodeValue (D.dict D.int))
                                    , stale = Replica.isStale replica
                                    }
                               )
                        )
                    |> Expect.equal (Ok { model = Just 3, raw = Just (Ok (Dict.fromList [ ( "n", 3 ), ( "hidden", 4 ) ])), stale = True })
            )
        , test "a stale replica becomes current from a fresh snapshot and its patches"
            (\_ ->
                Replica.applyBatch D.int [ "1" ] Replica.empty
                    |> Result.map Replica.invalidate
                    |> Result.andThen
                        (Replica.applyBatch D.int
                            [ "7", """[{"op":"replace","path":"","value":8}]""" ]
                        )
                    |> Result.map (\replica -> ( Replica.model replica, Replica.isStale replica ))
                    |> Expect.equal (Ok ( Just 8, False ))
            )
        , test "failures distinguish message decoding, patch application, and model decoding"
            (\_ ->
                case
                    [ "{"
                    , """[{"op":"remove","path":"/missing"}]"""
                    , """[{"op":"replace","path":"","value":"invalid schema"}]"""
                    ]
                        |> List.map (\message -> Replica.applyBatch D.int [ "0", message ] Replica.empty)
                of
                    [ Err (Replica.InvalidJson _), Err (Replica.InvalidPatch _), Err (Replica.InvalidModel _) ] ->
                        Expect.pass

                    _ ->
                        Expect.fail "Expected JSON, patch, and model errors respectively"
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
