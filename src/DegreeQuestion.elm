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
    , modes
    , prompt
    , rule
    , target
    )

{-| Questions about scale degrees alone, without naming any key or note.
-}

import Theory exposing (Degree(..), Mode(..))


{-| Names and numbers are the same in major and minor except for the seventh, so
those questions use Major for all other degrees.
-}
type Question
    = NameByPlace Mode Degree
    | PlaceByName Mode Degree
    | NameByNumber Mode Degree
    | NumberByName Mode Degree
    | FifthFrom Direction Mode Degree


type Direction
    = Above
    | Below


type Answer
    = Name Degree
    | Number Degree
    | Place Int -- hour on the circle, with the tonic at the top



-- DECK


type alias Settings =
    { nameByPlace : Bool
    , placeByName : Bool
    , nameByNumber : Bool
    , numberByName : Bool
    , fifthAbove : Bool
    , fifthBelow : Bool
    , modes : List Mode
    }


defaultSettings : Settings
defaultSettings =
    { nameByPlace = True
    , placeByName = True
    , nameByNumber = True
    , numberByName = True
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
            List.concatMap (\mode -> List.map (toQuestion mode) Theory.allDegrees) settings.modes

        named toQuestion =
            if List.isEmpty settings.modes then
                []

            else
                List.map (toQuestion Major) (List.filter ((/=) Seventh) Theory.allDegrees)
                    ++ List.map (\mode -> toQuestion mode Seventh) settings.modes

        fifths direction =
            List.concatMap
                (\mode ->
                    Theory.scaleDegrees
                        |> List.filter (\degree -> fifthFrom direction mode degree /= Nothing)
                        |> List.map (FifthFrom direction mode)
                )
                settings.modes
    in
    List.concat
        [ when settings.nameByNumber (named NameByNumber)
        , when settings.numberByName (named NumberByName)
        , when settings.placeByName (inEachMode PlaceByName)
        , when settings.nameByPlace (inEachMode NameByPlace)
        , when settings.fifthAbove (fifths Above)
        , when settings.fifthBelow (fifths Below)
        ]


{-| Nothing if it would fall outside the scale.
-}
fifthFrom : Direction -> Mode -> Degree -> Maybe Degree
fifthFrom direction mode degree =
    Theory.degreeAtHour mode
        (Theory.degreeOffset mode degree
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

        NameByNumber _ degree ->
            degree

        NumberByName _ degree ->
            degree

        FifthFrom direction mode degree ->
            -- The deck only has questions with an answer.
            fifthFrom direction mode degree |> Maybe.withDefault degree


{-| The modes a question applies to.
-}
modes : Question -> List Mode
modes question =
    case question of
        NameByPlace mode _ ->
            [ mode ]

        PlaceByName mode _ ->
            [ mode ]

        NameByNumber mode degree ->
            modesSharingName mode degree

        NumberByName mode degree ->
            modesSharingName mode degree

        FifthFrom _ mode _ ->
            [ mode ]


modesSharingName : Mode -> Degree -> List Mode
modesSharingName mode degree =
    if degree == Seventh then
        [ mode ]

    else
        [ Major, Minor ]


id : Question -> String
id question =
    let
        named kind mode degree =
            "degrees/" ++ kind ++ ":" ++ Theory.modeName mode ++ "-" ++ Theory.degreeId degree
    in
    case question of
        NameByPlace mode degree ->
            named "name-by-place" mode degree

        PlaceByName mode degree ->
            named "place-by-name" mode degree

        NameByNumber mode degree ->
            named "name-by-number" mode degree

        NumberByName mode degree ->
            named "number-by-name" mode degree

        FifthFrom Above mode degree ->
            named "fifth-above" mode degree

        FifthFrom Below mode degree ->
            named "fifth-below" mode degree


prompt : Question -> String
prompt question =
    case question of
        NameByPlace mode degree ->
            "Which degree of a "
                ++ Theory.modeName mode
                ++ " key is "
                ++ place mode degree
                ++ " from the tonic?"

        PlaceByName mode degree ->
            "Where is the "
                ++ Theory.degreeName mode degree
                ++ " of a "
                ++ Theory.modeName mode
                ++ " key?"

        NameByNumber mode degree ->
            "What is the "
                ++ ordinal degree
                ++ " degree of a "
                ++ (if degree == Seventh then
                        Theory.modeName mode ++ " "

                    else
                        ""
                   )
                ++ "scale called?"

        NumberByName mode degree ->
            "What number is the " ++ Theory.degreeName mode degree ++ "?"

        FifthFrom direction mode degree ->
            "In a "
                ++ Theory.modeName mode
                ++ " key, which degree is a fifth "
                ++ (case direction of
                        Above ->
                            "above"

                        Below ->
                            "below"
                   )
                ++ " the "
                ++ Theory.degreeName mode degree
                ++ "?"


answer : Question -> Answer
answer question =
    case question of
        PlaceByName mode degree ->
            Place (modBy 12 (Theory.degreeOffset mode degree))

        NumberByName _ degree ->
            Number degree

        _ ->
            Name (target question)


answerText : Question -> String
answerText question =
    let
        nameAndNumber mode =
            Theory.degreeName mode (target question)
                ++ " ("
                ++ String.fromInt (Theory.degreeNumber (target question))
                ++ ")"
    in
    case question of
        NameByPlace mode _ ->
            nameAndNumber mode

        PlaceByName mode degree ->
            place mode degree

        NameByNumber mode degree ->
            Theory.degreeName mode degree

        NumberByName _ degree ->
            String.fromInt (Theory.degreeNumber degree)

        FifthFrom _ mode _ ->
            nameAndNumber mode


explanation : Question -> String
explanation question =
    case question of
        NameByPlace mode degree ->
            compareModes mode degree

        PlaceByName mode degree ->
            compareModes mode degree

        NameByNumber mode degree ->
            whereItIs mode degree

        NumberByName mode degree ->
            whereItIs mode degree

        FifthFrom direction _ degree ->
            (case direction of
                Above ->
                    "A fifth up is 1 step clockwise"

                Below ->
                    "A fifth down is 1 step counterclockwise"
            )
                ++ ": "
                ++ String.fromInt (Theory.degreeNumber degree)
                ++ " to "
                ++ String.fromInt (Theory.degreeNumber (target question))
                ++ "."


compareModes : Mode -> Degree -> String
compareModes mode degree =
    let
        other =
            case mode of
                Major ->
                    Minor

                Minor ->
                    Major
    in
    if Theory.degreeOffset mode degree == Theory.degreeOffset other degree then
        "It is in the same place in " ++ Theory.modeName other ++ "."

    else
        "In "
            ++ Theory.modeName other
            ++ ", the "
            ++ Theory.degreeName other degree
            ++ " is "
            ++ place other degree
            ++ " instead."


whereItIs : Mode -> Degree -> String
whereItIs mode degree =
    if degree == Seventh then
        rule degree mode

    else if Theory.degreeOffset Major degree == Theory.degreeOffset Minor degree then
        "In both major and minor, it is " ++ place Major degree ++ " from the tonic."

    else
        "It is "
            ++ place Major degree
            ++ " in major, "
            ++ place Minor degree
            ++ " in minor."


rule : Degree -> Mode -> String
rule degree mode =
    "The "
        ++ Theory.degreeName mode degree
        ++ " of a "
        ++ Theory.modeName mode
        ++ " key is "
        ++ place mode degree
        ++ " from the tonic."


place : Mode -> Degree -> String
place mode degree =
    Theory.stepsText (Theory.degreeOffset mode degree)


ordinal : Degree -> String
ordinal degree =
    case Theory.degreeNumber degree of
        1 ->
            "1st"

        2 ->
            "2nd"

        3 ->
            "3rd"

        n ->
            String.fromInt n ++ "th"
