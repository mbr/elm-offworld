module OffworldTest exposing (tests)

{-| Snapshot and patch integration with raw and typed replica state.
-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Offworld as Replica
import Test exposing (Test, describe, test)


{-| Cover frame decoding, unknown-field preservation, and final-model validation.
-}
tests : Test
tests =
    describe "Replication"
        [ test "snapshot and patch frames share a batch while preserving unknown fields"
            (\_ ->
                Replica.applyBatch (D.field "n" D.int)
                    [ """{"n":"pending","hidden":1}"""
                    , """[{"op":"replace","path":"/n","value":2}]"""
                    ]
                    Replica.empty
                    |> Result.andThen
                        (Replica.applyBatch (D.field "n" D.int)
                            [ """[{"op":"test","path":"/hidden","value":1},{"op":"replace","path":"/hidden","value":3}]""" ]
                        )
                    |> Result.map
                        (\replica ->
                            ( Replica.model replica
                            , Replica.raw replica |> Maybe.map (E.encode 0)
                            )
                        )
                    |> Expect.equal (Ok ( Just 2, Just """{"hidden":3,"n":2}""" ))
            )
        , test "invalidation retains the last pair until a valid fresh snapshot replaces it"
            (\_ ->
                Replica.applyBatch (D.field "n" D.int) [ """{"n":1,"hidden":2}""" ] Replica.empty
                    |> Result.andThen (Replica.invalidate >> Replica.invalidate >> Replica.applyBatch (D.field "n" D.int) [])
                    |> Result.map
                        (\stale ->
                            let
                                failed =
                                    Replica.applyBatch (D.field "n" D.int) [ """{"n":"invalid"}""" ] stale

                                recovered =
                                    Replica.applyBatch (D.field "n" D.int)
                                        [ """{"n":4}"""
                                        , """[{"op":"replace","path":"/n","value":5}]"""
                                        ]
                                        (Replica.invalidate stale)
                                        |> Result.map
                                            (\fresh ->
                                                ( Replica.model fresh, Replica.raw fresh |> Maybe.map (E.encode 0), Replica.isStale fresh )
                                            )
                            in
                            ( ( Replica.model stale, Replica.raw stale |> Maybe.map (E.encode 0), Replica.isStale stale )
                            , Result.toMaybe failed == Nothing
                            , recovered
                            )
                        )
                    |> Expect.equal
                        (Ok
                            ( ( Just 1, Just """{"hidden":2,"n":1}""", True )
                            , True
                            , Ok ( Just 5, Just """{"n":5}""", False )
                            )
                        )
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
        , test "malformed patch frames are rejected during replication"
            (\_ ->
                [ "{"
                , "{}"
                , """[{"op":"replace","path":"/n"}]"""
                , """[{"op":"remove","path":"/~2"}]"""
                ]
                    |> List.map
                        (\frame ->
                            Replica.applyBatch (D.field "n" D.int)
                                [ """{"n":0}""", frame ]
                                Replica.empty
                                |> Result.toMaybe
                        )
                    |> List.all ((==) Nothing)
                    |> Expect.equal True
            )
        , test "a batch validates only the final typed model and never commits partial failure"
            (\_ ->
                let
                    decoder =
                        D.field "n" D.int

                    initial =
                        Replica.applyBatch decoder [ "{\"n\":0}" ] Replica.empty

                    result =
                        initial
                            |> Result.andThen
                                (Replica.applyBatch decoder
                                    [ """[{"op":"replace","path":"/n","value":"intermediate"}]"""
                                    , """[{"op":"replace","path":"/n","value":2}]"""
                                    ]
                                )

                    failed =
                        initial |> Result.andThen (Replica.applyBatch decoder [ """[{"op":"remove","path":"/n"}]""" ])
                in
                Expect.equal ( Just 0, Just 2, True )
                    ( initial |> Result.toMaybe |> Maybe.andThen Replica.model
                    , result |> Result.toMaybe |> Maybe.andThen Replica.model
                    , case failed of
                        Err _ ->
                            True

                        Ok _ ->
                            False
                    )
            )
        ]
