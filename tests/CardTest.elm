module CardTest exposing (suite)

import Card exposing (Answer(..), Card(..), Verdict(..))
import DegreeQuestion
import Expect
import Set
import Test exposing (Test, describe, test)
import Theory exposing (Degree(..), Key, Mode(..))


{-| Written out by hand rather than computed, as an independent check.
-}
scales : List ( Mode, String )
scales =
    [ ( Major, "Gb Ab Bb Cb Db Eb F" )
    , ( Major, "Db Eb F Gb Ab Bb C" )
    , ( Major, "Ab Bb C Db Eb F G" )
    , ( Major, "Eb F G Ab Bb C D" )
    , ( Major, "Bb C D Eb F G A" )
    , ( Major, "F G A Bb C D E" )
    , ( Major, "C D E F G A B" )
    , ( Major, "G A B C D E F#" )
    , ( Major, "D E F# G A B C#" )
    , ( Major, "A B C# D E F# G#" )
    , ( Major, "E F# G# A B C# D#" )
    , ( Major, "B C# D# E F# G# A#" )
    , ( Major, "F# G# A# B C# D# E#" )
    , ( Minor, "Eb F Gb Ab Bb Cb Db" )
    , ( Minor, "Bb C Db Eb F Gb Ab" )
    , ( Minor, "F G Ab Bb C Db Eb" )
    , ( Minor, "C D Eb F G Ab Bb" )
    , ( Minor, "G A Bb C D Eb F" )
    , ( Minor, "D E F G A Bb C" )
    , ( Minor, "A B C D E F G" )
    , ( Minor, "E F# G A B C D" )
    , ( Minor, "B C# D E F# G A" )
    , ( Minor, "F# G# A B C# D E" )
    , ( Minor, "C# D# E F# G# A B" )
    , ( Minor, "G# A# B C# D# E F#" )
    , ( Minor, "D# E# F# G# A# B C#" )
    ]


keys : Mode -> List Key
keys mode =
    List.range -6 6 |> List.map (Theory.keyFromSignature mode)


degreesOnly : List Card
degreesOnly =
    List.map DegreesOnly (DegreeQuestion.deck DegreeQuestion.defaultSettings)


everything : List Card
everything =
    degreesOnly
        ++ Card.deck
            { majorToMinor = True
            , minorToMajor = True
            , degrees = Theory.allDegrees
            , degreeOfKey = True
            , keyOfDegree = True
            , signatureOfKey = True
            , keyOfSignature = True
            , modes = [ Major, Minor ]
            , maxAccidentals = 6
            }


suite : Test
suite =
    describe "cards"
        [ test "scale degrees match the written-out scales" <|
            \_ ->
                (keys Major ++ keys Minor)
                    |> List.map
                        (\key ->
                            ( key.mode
                            , (key.tonic :: List.map (\d -> Theory.degreeNote d key) Theory.allDegrees)
                                |> List.map Theory.noteId
                                |> String.join " "
                            )
                        )
                    |> Expect.equal scales
        , test "relative minors" <|
            \_ ->
                keys Major
                    |> List.map (Theory.relative >> .tonic >> Theory.noteId)
                    |> Expect.equal [ "Eb", "Bb", "F", "C", "G", "D", "A", "E", "B", "F#", "C#", "G#", "D#" ]
        , test "relative is its own inverse" <|
            \_ ->
                keys Minor
                    |> List.map (Theory.relative >> Theory.relative)
                    |> Expect.equal (keys Minor)
        , test "signature accidentals are in written order" <|
            \_ ->
                [ 3, 0, -4 ]
                    |> List.map (Theory.signatureNotes >> List.map Theory.noteId)
                    |> Expect.equal [ [ "F#", "C#", "G#" ], [], [ "Bb", "Eb", "Ab", "Db" ] ]
        , test "ids are unique" <|
            \_ ->
                Set.size (Set.fromList (List.map Card.id everything))
                    |> Expect.equal (List.length everything)
        , test "no two cards ask the same question" <|
            \_ ->
                Set.size (Set.fromList (List.map Card.prompt everything))
                    |> Expect.equal (List.length everything)
        , test "every note answer has a button (at most one accidental)" <|
            \_ ->
                everything
                    |> List.filter
                        (\card ->
                            case Card.answer card of
                                NoteAnswer note ->
                                    note < -8 || note > 12

                                _ ->
                                    False
                        )
                    |> Expect.equal []
        , test "enharmonic answers count, but are flagged" <|
            \_ ->
                [ 9, -3, 0 ]
                    |> List.map (NoteAnswer >> Card.grade (Relative { tonic = 6, mode = Major }))
                    |> Expect.equal [ Correct, OtherSpelling, Wrong ]
        , test "the enharmonic key does not have the signature asked for" <|
            \_ ->
                Card.isCorrect (KeyOfSignature { tonic = 6, mode = Major }) (NoteAnswer -6)
                    |> Expect.equal False
        , test "degrees around the circle, from the subdominant in major and the submediant in minor" <|
            \_ ->
                [ ( Major, List.range -2 6 ), ( Minor, List.range -5 3 ) ]
                    |> List.map
                        (\( mode, hours ) ->
                            List.map (Theory.degreeAtHour mode >> Maybe.map Theory.degreeNumber >> Maybe.withDefault 0) hours
                        )
                    |> Expect.equal [ [ 0, 4, 1, 5, 2, 6, 3, 7, 0 ], [ 0, 6, 3, 7, 4, 1, 5, 2, 0 ] ]
        , test "fifths between degrees agree with the written-out scales" <|
            \_ ->
                -- A fifth up is four scale degrees up.
                degreesOnly
                    |> List.filterMap
                        (\card ->
                            case card of
                                DegreesOnly ((DegreeQuestion.FifthFrom direction _ degree) as question) ->
                                    Just
                                        ( modBy 7 (Theory.degreeNumber (DegreeQuestion.target question) - Theory.degreeNumber degree)
                                        , if direction == DegreeQuestion.Above then
                                            4

                                          else
                                            3
                                        )

                                _ ->
                                    Nothing
                        )
                    |> List.filter (\( actual, expected ) -> actual /= expected)
                    |> Expect.equal []
        , test "number of degree questions" <|
            \_ -> List.length degreesOnly |> Expect.equal 72
        , test "numerals around the circle" <|
            \_ ->
                [ ( Major, List.range -1 5 ), ( Minor, List.range -4 2 ) ]
                    |> List.map
                        (\( mode, hours ) ->
                            List.filterMap (Theory.degreeAtHour mode >> Maybe.map (Theory.numeral mode)) hours
                                |> String.join " "
                        )
                    |> Expect.equal [ "IV I V ii vi iii vii°", "VI III VII iv i v ii°" ]
        ]
