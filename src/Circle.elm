module Circle exposing (markup, view)

{-| The circle of fifths, major keys outside and minor keys inside.

Colors follow Scriabin's key-color associations, which he laid out around the
circle of fifths.

-}

import Card exposing (Card(..))
import DegreeQuestion exposing (Question(..))
import Html exposing (Html)
import Markup exposing (Node, attr, node, text)
import Theory exposing (Degree(..), Key, Mode(..))


{-| A highlighted slice. The label is the exact spelling in question, which can
differ from the usual one: the leading tone of F♯ major is E♯, where F sits.
-}
type alias Mark =
    { position : Int, mode : Mode, label : String, colors : ( String, String ) }


type alias Options =
    { labels : Bool
    , revealed : Bool
    , picked : Maybe Int -- hour chosen by the user, when asked for a place
    }


view : Options -> Card -> Html msg
view options card =
    Markup.toSvg (markup options card)


markup : Options -> Card -> Node
markup { labels, revealed, picked } card =
    let
        marks =
            if revealed then
                -- The first mark on a slice wins.
                solution card ++ question card

            else
                question card

        usual mode hour =
            if labels || revealed then
                usualLabel card mode hour

            else
                ""

        plainColor hour =
            case card of
                DegreesOnly _ ->
                    neutral

                _ ->
                    Tuple.first (hue hour)

        pickAttributes mode hour =
            case card of
                DegreesOnly (PlaceByName asked _) ->
                    if mode == asked && hour /= 0 then
                        { isPicked = picked == Just hour
                        , attributes = [ attr "data-hour" (String.fromInt hour) ]
                        }

                    else
                        { isPicked = False, attributes = [] }

                _ ->
                    { isPicked = False, attributes = [] }

        toSlice mode hour =
            let
                pick =
                    pickAttributes mode hour
            in
            slice
                { mark = List.head (List.filter (\m -> m.position == hour && m.mode == mode) marks)
                , usualLabel = usual mode hour
                , plainColor = plainColor hour
                , isPicked = pick.isPicked
                , attributes = pick.attributes
                }
                mode
                hour
    in
    node "svg"
        [ attr "viewBox" "-200 -200 400 400"
        , attr "class" "circle"
        , attr "role" "img"
        , attr "aria-label" "Circle of fifths"
        ]
        (List.concatMap
            (\mode ->
                -- The picked slice goes last, so its outline is on top.
                List.range 0 11
                    |> List.partition (\hour -> picked /= Just hour)
                    |> (\( others, last ) -> List.map (toSlice mode) (others ++ last))
            )
            [ Major, Minor ]
            ++ [ center revealed card ]
        )


{-| Without keys, the key colors mean nothing, so degrees get their own: the
tonic, the slice asked about and the answer.
-}
neutral : String
neutral =
    "#a897c8"


tonicColors : ( String, String )
tonicColors =
    ( "#f6f1fb", "#1d1430" )


askedColors : ( String, String )
askedColors =
    ( "#9ad6ee", "#1d1430" )


answerColors : ( String, String )
answerColors =
    ( "#f4cf3a", "#1d1430" )


bareDegreeMark : ( String, String ) -> Mode -> Theory.Degree -> Mark
bareDegreeMark colors mode degree =
    { position = modBy 12 (Theory.degreeOffset mode degree)
    , mode = mode
    , label = String.fromInt (Theory.degreeNumber degree)
    , colors = colors
    }


keyMark : Key -> Mark
keyMark key =
    { position = Theory.position key
    , mode = key.mode
    , label = Theory.shortKeyName key
    , colors = hue (Theory.position key)
    }


{-| A scale degree is drawn in the same ring as its key, so that each degree is
always the same number of steps away.
-}
degreeMark : Theory.Degree -> Key -> Mark
degreeMark degree key =
    let
        note =
            Theory.degreeNote degree key

        position =
            Theory.position { key | tonic = note }
    in
    { position = position
    , mode = key.mode
    , label = Theory.noteName note
    , colors = hue position
    }


question : Card -> List Mark
question card =
    case card of
        Relative key ->
            [ keyMark key ]

        DegreeOfKey _ key ->
            [ keyMark key ]

        KeyOfDegree degree key ->
            [ degreeMark degree key ]

        SignatureOfKey _ ->
            -- Its place on the circle would give the answer away.
            []

        KeyOfSignature _ ->
            []

        DegreesOnly degreeQuestion ->
            let
                tonics =
                    DegreeQuestion.modes degreeQuestion
                        |> List.map (\mode -> bareDegreeMark tonicColors mode Tonic)
            in
            case degreeQuestion of
                NameByPlace mode degree ->
                    let
                        mark =
                            bareDegreeMark askedColors mode degree
                    in
                    { mark | label = "?" } :: tonics

                FifthFrom _ mode degree ->
                    bareDegreeMark askedColors mode degree :: tonics

                _ ->
                    tonics


solution : Card -> List Mark
solution card =
    case card of
        Relative key ->
            [ keyMark (Theory.relative key) ]

        DegreeOfKey degree key ->
            [ degreeMark degree key ]

        KeyOfDegree _ key ->
            [ keyMark key ]

        SignatureOfKey key ->
            [ keyMark key ]

        KeyOfSignature key ->
            [ keyMark key ]

        DegreesOnly degreeQuestion ->
            DegreeQuestion.modes degreeQuestion
                |> List.map
                    (\mode -> bareDegreeMark answerColors mode (DegreeQuestion.target degreeQuestion))


center : Bool -> Card -> Node
center revealed card =
    let
        label key =
            node "text"
                [ attr "class" "circle-center", attr "dy" "0.35em" ]
                [ text (compactSignature (Theory.signature key)) ]
    in
    case card of
        KeyOfSignature key ->
            label key

        SignatureOfKey key ->
            if revealed then
                label key

            else
                text ""

        _ ->
            text ""


compactSignature : Int -> String
compactSignature count =
    if count == 0 then
        "0"

    else if count > 0 then
        String.fromInt count ++ "♯"

    else
        String.fromInt -count ++ "♭"


slice :
    { mark : Maybe Mark
    , usualLabel : String
    , plainColor : String
    , isPicked : Bool
    , attributes : List Markup.Attribute
    }
    -> Mode
    -> Int
    -> Node
slice options mode hour =
    let
        ( inner, outer ) =
            case mode of
                Major ->
                    ( 126, 194 )

                Minor ->
                    ( 72, 122 )

        middle =
            polar ((inner + outer) / 2) (toFloat hour * 30)

        { label, color, ink, class } =
            case options.mark of
                Just mark ->
                    { label = mark.label
                    , color = Tuple.first mark.colors
                    , ink = Tuple.second mark.colors
                    , class = "slice marked"
                    }

                Nothing ->
                    { label = options.usualLabel
                    , color = options.plainColor
                    , ink = "#d9d0e6"
                    , class = "slice"
                    }
    in
    node "g"
        [ attr "class"
            (if options.isPicked then
                class ++ " picked"

             else
                class
            )
        ]
        [ node "path"
            ([ attr "d" (sector inner outer (toFloat hour * 30)), attr "fill" color ]
                ++ options.attributes
            )
            []
        , node "text"
            [ attr "x" (coordinate (Tuple.first middle))
            , attr "y" (coordinate (Tuple.second middle))
            , attr "fill" ink
            , attr "font-size" (String.fromInt (labelSize mode label))
            ]
            (labelLines (Tuple.first middle) label)
        ]


{-| Two spellings of the same key are stacked to fit the slice.
-}
labelLines : Float -> String -> List Node
labelLines x label =
    let
        line dy content =
            node "tspan" [ attr "x" (coordinate x), attr "dy" dy ] [ text content ]
    in
    case String.split "/" label of
        [ first, second ] ->
            [ line "-0.2em" first, line "1.1em" second ]

        _ ->
            [ line "0.35em" label ]


labelSize : Mode -> String -> Int
labelSize mode label =
    case ( mode, String.contains "/" label ) of
        ( Major, False ) ->
            28

        ( Major, True ) ->
            23

        ( Minor, _ ) ->
            16


usualLabel : Card -> Mode -> Int -> String
usualLabel card mode hour =
    case card of
        DegreesOnly degreeQuestion ->
            if List.member mode (DegreeQuestion.modes degreeQuestion) then
                Theory.degreeAtHour mode hour
                    |> Maybe.map (Theory.degreeNumber >> String.fromInt)
                    |> Maybe.withDefault ""

            else
                ""

        _ ->
            keyLabel mode hour


keyLabel : Mode -> Int -> String
keyLabel mode hour =
    let
        name count =
            Theory.shortKeyName (Theory.keyFromSignature mode count)
    in
    if hour < 6 then
        name hour

    else if hour == 6 then
        name 6 ++ "/" ++ name -6

    else
        name (hour - 12)


{-| Fill color and a readable text color on top of it.
-}
hue : Int -> ( String, String )
hue hour =
    let
        dark =
            "#1d1430"

        light =
            "#ffffff"
    in
    case hour of
        0 ->
            ( "#d9343a", light )

        1 ->
            ( "#f07f2e", dark )

        2 ->
            ( "#f4cf3a", dark )

        3 ->
            ( "#58b368", dark )

        4 ->
            ( "#9ad6ee", dark )

        5 ->
            ( "#5fa3e6", dark )

        6 ->
            ( "#3f66d6", light )

        7 ->
            ( "#7a58d6", light )

        8 ->
            ( "#b673d6", dark )

        9 ->
            ( "#d99ab8", dark )

        10 ->
            ( "#9aa7bd", dark )

        _ ->
            ( "#a3283f", light )


{-| Degrees are clockwise from the top.
-}
polar : Float -> Float -> ( Float, Float )
polar radius angle =
    ( radius * sin (degrees angle), -radius * cos (degrees angle) )


sector : Float -> Float -> Float -> String
sector inner outer angle =
    let
        point radius offset =
            let
                ( x, y ) =
                    polar radius (angle + offset)
            in
            coordinate x ++ " " ++ coordinate y

        arc radius sweep end =
            "A" ++ String.fromFloat radius ++ " " ++ String.fromFloat radius ++ " 0 0 " ++ sweep ++ " " ++ end
    in
    String.join " "
        [ "M" ++ point outer -15
        , arc outer "1" (point outer 15)
        , "L" ++ point inner 15
        , arc inner "0" (point inner -15)
        , "Z"
        ]


{-| One decimal is plenty, and keeps the exported cards small.
-}
coordinate : Float -> String
coordinate value =
    String.fromFloat (toFloat (round (value * 10)) / 10)
