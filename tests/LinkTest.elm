module LinkTest exposing (suite)

import Card
import DegreeQuestion
import Expect
import Fuzz exposing (Fuzzer)
import Link exposing (Practice(..))
import Test exposing (Test, describe, fuzz, test)
import Theory exposing (Mode(..))


type alias Choices =
    { practice : Practice
    , settings : Card.Settings
    , degreeSettings : DegreeQuestion.Settings
    , labels : Bool
    }


defaults : Choices
defaults =
    { practice = NotesAndKeys
    , settings = Card.defaultSettings
    , degreeSettings = DegreeQuestion.defaultSettings
    , labels = False
    }


subset : List a -> Fuzzer (List a)
subset items =
    Fuzz.listOfLength (List.length items) Fuzz.bool
        |> Fuzz.map (List.map2 Tuple.pair items >> List.filter Tuple.second >> List.map Tuple.first)


notes : Fuzzer Choices
notes =
    Fuzz.map2 (\settings labels -> { defaults | settings = settings, labels = labels })
        (Fuzz.constant Card.Settings
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap (subset Theory.allDegrees)
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap (subset [ Major, Minor ])
            |> Fuzz.andMap (Fuzz.oneOfValues [ 2, 4, 6 ])
        )
        Fuzz.bool


degrees : Fuzzer Choices
degrees =
    Fuzz.map2 (\settings labels -> { defaults | practice = DegreesAlone, degreeSettings = settings, labels = labels })
        (Fuzz.constant DegreeQuestion.Settings
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap Fuzz.bool
            |> Fuzz.andMap (subset [ Major, Minor ])
        )
        Fuzz.bool


suite : Test
suite =
    describe "links"
        [ fuzz (Fuzz.oneOf [ notes, degrees ]) "restore every choice" <|
            \choices ->
                Link.fromHash (Link.toHash choices) defaults |> Expect.equal choices
        , fuzz (Fuzz.oneOf [ notes, degrees ]) "survive percent-encoding" <|
            \choices ->
                Link.fromHash (String.replace "," "%2C" (Link.toHash choices)) defaults |> Expect.equal choices
        , test "without a hash are the defaults" <|
            \_ -> Link.fromHash "" defaults |> Expect.equal defaults
        , test "ignore what they don't understand" <|
            \_ ->
                Link.fromHash "#practice=notes&accidentals=99&new=thing&%E0%A4%A" defaults
                    |> Expect.equal defaults
        ]
