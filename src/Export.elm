port module Export exposing (main)

{-| Writes every card out as data, for anki/build.py to package.
-}

import Card exposing (Card(..))
import Circle
import DegreeQuestion exposing (Direction(..), Question(..))
import Json.Encode as Encode
import Markup
import Theory exposing (Degree(..), Key, Mode(..))


port cards : Encode.Value -> Cmd msg


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), cards (Encode.list encode (List.sortBy order everything ++ List.map DegreesOnly (DegreeQuestion.deck DegreeQuestion.defaultSettings))) )
        , update = \_ _ -> ( (), Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


everything : List Card
everything =
    Card.deck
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


encode : Card -> Encode.Value
encode card =
    let
        circle revealed =
            Circle.markup { labels = False, revealed = revealed, picked = Nothing } card
                |> Markup.toString
                |> Encode.string

        { deck, tags } =
            describe card
    in
    Encode.object
        [ ( "package"
          , Encode.string
                (case card of
                    DegreesOnly _ ->
                        "circle-of-fifths-degrees"

                    _ ->
                        "circle-of-fifths"
                )
          )
        , ( "id", Encode.string (Card.id card) )
        , ( "deck", Encode.string deck )
        , ( "tags", Encode.list Encode.string tags )
        , ( "question", Encode.string (Card.prompt card) )
        , ( "answer", Encode.string (Card.answerText card) )
        , ( "explanation", Encode.string (Card.explanation card) )
        , ( "questionCircle", circle False )
        , ( "answerCircle", circle True )
        ]


{-| Decks are numbered because Anki introduces them in alphabetical order.
-}
describe : Card -> { deck : String, tags : List String }
describe card =
    let
        mode key =
            Theory.modeName key.mode

        degreeTag =
            Theory.degreeId
    in
    case card of
        Relative key ->
            { deck = "1 Relative keys", tags = [ mode key ++ "-to-" ++ mode (Theory.relative key) ] }

        KeyOfSignature key ->
            { deck = "2 Key signatures", tags = [ "signature-to-key", mode key ] }

        SignatureOfKey key ->
            { deck = "2 Key signatures", tags = [ "key-to-signature", mode key ] }

        DegreeOfKey degree key ->
            { deck = "3 Scale degrees", tags = [ degreeTag degree, mode key ] }

        KeyOfDegree degree key ->
            { deck = "4 Keys from scale degrees", tags = [ degreeTag degree, mode key ] }

        DegreesOnly question ->
            let
                ( deck, kind ) =
                    case question of
                        NameByNumeral _ _ ->
                            ( "1 Names and numbers", "numeral-to-name" )

                        NumeralByName _ _ ->
                            ( "1 Names and numbers", "name-to-numeral" )

                        PlaceByName _ _ ->
                            ( "2 Places on the circle", "name-to-place" )

                        NameByPlace _ _ ->
                            ( "2 Places on the circle", "place-to-name" )

                        FifthFrom Above _ _ ->
                            ( "3 Fifths between degrees", "fifth-above" )

                        FifthFrom Below _ _ ->
                            ( "3 Fifths between degrees", "fifth-below" )
            in
            { deck = deck
            , tags =
                [ kind
                , degreeTag (DegreeQuestion.target question)
                , Theory.modeName (DegreeQuestion.mode question)
                ]
            }


{-| One degree at a time, the most useful first, and simple keys before keys
with many accidentals.
-}
order : Card -> ( Int, Int )
order card =
    let
        accidentals key =
            abs (Theory.signature key)

        rank degree =
            case degree of
                Dominant ->
                    0

                Subdominant ->
                    1

                Supertonic ->
                    2

                Submediant ->
                    3

                Mediant ->
                    4

                Seventh ->
                    5

                Tonic ->
                    6
    in
    case card of
        Relative key ->
            ( 0, accidentals key )

        SignatureOfKey key ->
            ( 0, accidentals key )

        KeyOfSignature key ->
            ( 0, accidentals key )

        DegreeOfKey degree key ->
            ( rank degree, accidentals key )

        KeyOfDegree degree key ->
            ( rank degree, accidentals key )

        DegreesOnly _ ->
            -- Already in a good order.
            ( 0, 0 )
