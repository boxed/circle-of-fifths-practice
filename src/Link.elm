module Link exposing (Choices, Practice(..), fromHash, toHash)

{-| The user's choices as a URL hash, for bookmarks and sharing:

    #practice=degrees&ask=fifth-above,fifth-below&modes=major

Only the settings for the current kind of practice are included. The words used
here are in people's bookmarks, so don't rename them.

-}

import Card
import DegreeQuestion
import Dict exposing (Dict)
import Theory exposing (Mode(..))
import Url


type Practice
    = NotesAndKeys
    | DegreesAlone


type alias Choices a =
    { a
        | practice : Practice
        , settings : Card.Settings
        , degreeSettings : DegreeQuestion.Settings
        , labels : Bool
    }



-- WRITE


toHash : Choices a -> String
toHash { practice, settings, degreeSettings, labels } =
    let
        parameters =
            case practice of
                NotesAndKeys ->
                    [ ( "practice", "notes" )
                    , ( "ask"
                      , names
                            [ ( "major-to-minor", settings.majorToMinor )
                            , ( "minor-to-major", settings.minorToMajor )
                            , ( "degree-to-note", settings.degreeOfKey )
                            , ( "degree-to-key", settings.keyOfDegree )
                            , ( "key-to-signature", settings.signatureOfKey )
                            , ( "signature-to-key", settings.keyOfSignature )
                            ]
                      )
                    , ( "degrees", String.join "," (List.map Theory.degreeId settings.degrees) )
                    , ( "modes", modeNames settings.modes )
                    , ( "accidentals", String.fromInt settings.maxAccidentals )
                    ]

                DegreesAlone ->
                    [ ( "practice", "degrees" )
                    , ( "ask"
                      , names
                            [ ( "numeral-to-name", degreeSettings.nameByNumeral )
                            , ( "name-to-numeral", degreeSettings.numeralByName )
                            , ( "name-to-place", degreeSettings.placeByName )
                            , ( "place-to-name", degreeSettings.nameByPlace )
                            , ( "fifth-above", degreeSettings.fifthAbove )
                            , ( "fifth-below", degreeSettings.fifthBelow )
                            ]
                      )
                    , ( "modes", modeNames degreeSettings.modes )
                    ]

        labelParameter =
            if labels then
                [ ( "labels", "show" ) ]

            else
                []
    in
    "#" ++ String.join "&" (List.map (\( key, value ) -> key ++ "=" ++ value) (parameters ++ labelParameter))


names : List ( String, Bool ) -> String
names options =
    options |> List.filter Tuple.second |> List.map Tuple.first |> String.join ","


modeNames : List Mode -> String
modeNames =
    List.map Theory.modeName >> String.join ","



-- READ


{-| Anything missing or not understood is left as it was.
-}
fromHash : String -> Choices a -> Choices a
fromHash hash choices =
    let
        parameters =
            parse hash

        list key convert current =
            case Dict.get key parameters of
                Just value ->
                    convert (String.split "," value)

                Nothing ->
                    current

        asks name current =
            list "ask" (List.member name) current

        modes current =
            list "modes" (pick Theory.modeName [ Major, Minor ]) current

        labelled =
            { choices | labels = Dict.get "labels" parameters == Just "show" }

        settings =
            choices.settings

        degreeSettings =
            choices.degreeSettings
    in
    case Dict.get "practice" parameters of
        Just "notes" ->
            { labelled
                | practice = NotesAndKeys
                , settings =
                    { majorToMinor = asks "major-to-minor" settings.majorToMinor
                    , minorToMajor = asks "minor-to-major" settings.minorToMajor
                    , degreeOfKey = asks "degree-to-note" settings.degreeOfKey
                    , keyOfDegree = asks "degree-to-key" settings.keyOfDegree
                    , signatureOfKey = asks "key-to-signature" settings.signatureOfKey
                    , keyOfSignature = asks "signature-to-key" settings.keyOfSignature
                    , degrees = list "degrees" (pick Theory.degreeId Theory.allDegrees) settings.degrees
                    , modes = modes settings.modes
                    , maxAccidentals =
                        case Dict.get "accidentals" parameters of
                            Just "2" ->
                                2

                            Just "4" ->
                                4

                            Just "6" ->
                                6

                            _ ->
                                settings.maxAccidentals
                    }
            }

        Just "degrees" ->
            { labelled
                | practice = DegreesAlone
                , degreeSettings =
                    { nameByNumeral = asks "numeral-to-name" degreeSettings.nameByNumeral
                    , numeralByName = asks "name-to-numeral" degreeSettings.numeralByName
                    , placeByName = asks "name-to-place" degreeSettings.placeByName
                    , nameByPlace = asks "place-to-name" degreeSettings.nameByPlace
                    , fifthAbove = asks "fifth-above" degreeSettings.fifthAbove
                    , fifthBelow = asks "fifth-below" degreeSettings.fifthBelow
                    , modes = modes degreeSettings.modes
                    }
            }

        _ ->
            choices


pick : (a -> String) -> List a -> List String -> List a
pick toName options chosen =
    List.filter (\option -> List.member (toName option) chosen) options


{-| Some apps percent-encode the commas when a link is shared.
-}
parse : String -> Dict String String
parse hash =
    (if String.startsWith "#" hash then
        String.dropLeft 1 hash

     else
        hash
    )
        |> (\text -> Maybe.withDefault text (Url.percentDecode text))
        |> String.split "&"
        |> List.filterMap
            (\parameter ->
                case String.split "=" parameter of
                    [ key, value ] ->
                        Just ( key, value )

                    _ ->
                        Nothing
            )
        |> Dict.fromList
