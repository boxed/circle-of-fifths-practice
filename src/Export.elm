port module Export exposing (main)

{-| Writes every card out as data, for anki/build.py to package.
-}

import Card exposing (Card(..))
import Circle
import Json.Encode as Encode
import Markup
import Theory exposing (Degree(..), Key, Mode(..))


port cards : Encode.Value -> Cmd msg


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), cards (Encode.list encode (List.sortBy order everything)) )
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
            Circle.markup { labels = False, revealed = revealed } card
                |> Markup.toString
                |> Encode.string

        { deck, tags } =
            describe card
    in
    Encode.object
        [ ( "id", Encode.string (Card.id card) )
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

        degreeTag degree =
            case degree of
                Seventh ->
                    "seventh"

                _ ->
                    Theory.degreeName Major degree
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
