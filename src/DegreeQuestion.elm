module DegreeQuestion exposing
    ( Answer(..)
    , Direction(..)
    , Question(..)
    , Settings
    , answer
    , answerText
    , deck
    , defaultSettings
    , explanation
    , id
    , mode
    , prompt
    , rule
    , target
    )

{-| Questions about scale degrees alone, without naming any key or note.
-}

import Theory exposing (Degree(..), Mode(..))


type Question
    = NameByPlace Mode Degree
    | PlaceByName Mode Degree
    | NameByNumeral Mode Degree
    | NumeralByName Mode Degree
    | FifthFrom Direction Mode Degree


type Direction
    = Above
    | Below


type Answer
    = Name Degree
    | Numeral Degree
    | Place Int -- hour on the circle, with the tonic at the top



-- DECK


type alias Settings =
    { nameByPlace : Bool
    , placeByName : Bool
    , nameByNumeral : Bool
    , numeralByName : Bool
    , fifthAbove : Bool
    , fifthBelow : Bool
    , modes : List Mode
    }


defaultSettings : Settings
defaultSettings =
    { nameByPlace = True
    , placeByName = True
    , nameByNumeral = True
    , numeralByName = True
    , fifthAbove = True
    , fifthBelow = True
    , modes = [ Major, Minor ]
    }


deck : Settings -> List Question
deck settings =
    let
        when enabled questions =
            if enabled then
                questions

            else
                []

        inEachMode toQuestion =
            List.concatMap (\m -> List.map (toQuestion m) Theory.allDegrees) settings.modes

        fifths direction =
            List.concatMap
                (\m ->
                    Theory.scaleDegrees
                        |> List.filter (\degree -> fifthFrom direction m degree /= Nothing)
                        |> List.map (FifthFrom direction m)
                )
                settings.modes
    in
    List.concat
        [ when settings.nameByNumeral (inEachMode NameByNumeral)
        , when settings.numeralByName (inEachMode NumeralByName)
        , when settings.placeByName (inEachMode PlaceByName)
        , when settings.nameByPlace (inEachMode NameByPlace)
        , when settings.fifthAbove (fifths Above)
        , when settings.fifthBelow (fifths Below)
        ]


{-| Nothing if it would fall outside the scale.
-}
fifthFrom : Direction -> Mode -> Degree -> Maybe Degree
fifthFrom direction m degree =
    Theory.degreeAtHour m
        (Theory.degreeOffset m degree
            + (case direction of
                Above ->
                    1

                Below ->
                    -1
              )
        )



-- CONTENT


{-| The degree to answer with, or to place on the circle.
-}
target : Question -> Degree
target question =
    case question of
        NameByPlace _ degree ->
            degree

        PlaceByName _ degree ->
            degree

        NameByNumeral _ degree ->
            degree

        NumeralByName _ degree ->
            degree

        FifthFrom direction m degree ->
            -- The deck only has questions with an answer.
            fifthFrom direction m degree |> Maybe.withDefault degree


mode : Question -> Mode
mode question =
    case question of
        NameByPlace m _ ->
            m

        PlaceByName m _ ->
            m

        NameByNumeral m _ ->
            m

        NumeralByName m _ ->
            m

        FifthFrom _ m _ ->
            m


id : Question -> String
id question =
    let
        named kind m degree =
            "degrees/" ++ kind ++ ":" ++ Theory.modeName m ++ "-" ++ Theory.degreeId degree
    in
    case question of
        NameByPlace m degree ->
            named "name-by-place" m degree

        PlaceByName m degree ->
            named "place-by-name" m degree

        NameByNumeral m degree ->
            named "name-by-number" m degree

        NumeralByName m degree ->
            named "number-by-name" m degree

        FifthFrom Above m degree ->
            named "fifth-above" m degree

        FifthFrom Below m degree ->
            named "fifth-below" m degree


prompt : Question -> String
prompt question =
    case question of
        NameByPlace m degree ->
            "Which degree of a "
                ++ Theory.modeName m
                ++ " key is "
                ++ place m degree
                ++ " from the tonic?"

        PlaceByName m degree ->
            "Where is the "
                ++ Theory.degreeName m degree
                ++ " of a "
                ++ Theory.modeName m
                ++ " key?"

        NameByNumeral m degree ->
            "What is "
                ++ Theory.numeral m degree
                ++ " called in a "
                ++ Theory.modeName m
                ++ " key?"

        NumeralByName m degree ->
            "What is the numeral for the "
                ++ Theory.degreeName m degree
                ++ " of a "
                ++ Theory.modeName m
                ++ " key?"

        FifthFrom direction m degree ->
            "In a "
                ++ Theory.modeName m
                ++ " key, which degree is a fifth "
                ++ (case direction of
                        Above ->
                            "above"

                        Below ->
                            "below"
                   )
                ++ " the "
                ++ Theory.degreeName m degree
                ++ "?"


answer : Question -> Answer
answer question =
    case question of
        PlaceByName m degree ->
            Place (modBy 12 (Theory.degreeOffset m degree))

        NumeralByName _ degree ->
            Numeral degree

        _ ->
            Name (target question)


answerText : Question -> String
answerText question =
    let
        nameAndNumeral m =
            Theory.degreeName m (target question)
                ++ " ("
                ++ Theory.numeral m (target question)
                ++ ")"
    in
    case question of
        NameByPlace m _ ->
            nameAndNumeral m

        PlaceByName m degree ->
            place m degree

        NameByNumeral m degree ->
            Theory.degreeName m degree

        NumeralByName m degree ->
            Theory.numeral m degree

        FifthFrom _ m _ ->
            nameAndNumeral m


explanation : Question -> String
explanation question =
    case question of
        NameByPlace m degree ->
            compareModes m degree

        PlaceByName m degree ->
            compareModes m degree

        NameByNumeral m degree ->
            rule degree m

        NumeralByName m degree ->
            rule degree m

        FifthFrom direction m degree ->
            (case direction of
                Above ->
                    "A fifth up is 1 step clockwise"

                Below ->
                    "A fifth down is 1 step counterclockwise"
            )
                ++ ": "
                ++ Theory.numeral m degree
                ++ " to "
                ++ Theory.numeral m (target question)
                ++ "."


compareModes : Mode -> Degree -> String
compareModes m degree =
    let
        other =
            case m of
                Major ->
                    Minor

                Minor ->
                    Major
    in
    if Theory.degreeOffset m degree == Theory.degreeOffset other degree then
        "It is in the same place in " ++ Theory.modeName other ++ "."

    else
        "In "
            ++ Theory.modeName other
            ++ ", the "
            ++ Theory.degreeName other degree
            ++ " is "
            ++ place other degree
            ++ " instead."


rule : Degree -> Mode -> String
rule degree m =
    "The "
        ++ Theory.degreeName m degree
        ++ " of a "
        ++ Theory.modeName m
        ++ " key is "
        ++ place m degree
        ++ " from the tonic."


place : Mode -> Degree -> String
place m degree =
    Theory.stepsText (Theory.degreeOffset m degree)
