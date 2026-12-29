module Circle exposing (markup, view)

{-| The circle of fifths, major keys outside and minor keys inside.

Colors follow Scriabin's key-color associations, which he laid out around the
circle of fifths.

-}

import Card exposing (Card(..))
import Html exposing (Html)
import Markup exposing (Node, attr, node, text)
import Theory exposing (Key, Mode(..))


{-| A highlighted slice. The label is the exact spelling in question, which can
differ from the usual one: the leading tone of F♯ major is E♯, where F sits.
-}
type alias Mark =
    { position : Int, mode : Mode, label : String }


view : { labels : Bool, revealed : Bool } -> Card -> Html msg
view options card =
    Markup.toSvg (markup options card)


markup : { labels : Bool, revealed : Bool } -> Card -> Node
markup { labels, revealed } card =
    let
        marks =
            if revealed then
                question card ++ solution card

            else
                question card
    in
    node "svg"
        [ attr "viewBox" "-200 -200 400 400"
        , attr "class" "circle"
        , attr "role" "img"
        , attr "aria-label" "Circle of fifths"
        ]
        (List.concatMap
            (\mode ->
                List.map (slice (labels || revealed) marks mode) (List.range 0 11)
            )
            [ Major, Minor ]
            ++ [ center revealed card ]
        )


keyMark : Key -> Mark
keyMark key =
    { position = Theory.position key
    , mode = key.mode
    , label = Theory.shortKeyName key
    }


{-| A scale degree is drawn in the same ring as its key, so that each degree is
always the same number of steps away.
-}
degreeMark : Theory.Degree -> Key -> Mark
degreeMark degree key =
    let
        note =
            Theory.degreeNote degree key
    in
    { position = Theory.position { key | tonic = note }
    , mode = key.mode
    , label = Theory.noteName note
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


slice : Bool -> List Mark -> Mode -> Int -> Node
slice showLabel marks mode hour =
    let
        mark =
            marks
                |> List.filter (\m -> m.position == hour && m.mode == mode)
                |> List.head

        ( inner, outer ) =
            case mode of
                Major ->
                    ( 126, 194 )

                Minor ->
                    ( 72, 122 )

        middle =
            polar ((inner + outer) / 2) (toFloat hour * 30)

        ( color, ink ) =
            hue hour

        ( label, isMarked ) =
            case mark of
                Just m ->
                    ( m.label, True )

                Nothing ->
                    ( if showLabel then
                        usualLabel mode hour

                      else
                        ""
                    , False
                    )
    in
    node "g"
        [ attr "class"
            (if isMarked then
                "slice marked"

             else
                "slice"
            )
        ]
        [ node "path" [ attr "d" (sector inner outer (toFloat hour * 30)), attr "fill" color ] []
        , node "text"
            [ attr "x" (coordinate (Tuple.first middle))
            , attr "y" (coordinate (Tuple.second middle))
            , attr "fill"
                (if isMarked then
                    ink

                 else
                    "#d9d0e6"
                )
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


usualLabel : Mode -> Int -> String
usualLabel mode hour =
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
