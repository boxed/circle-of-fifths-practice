module Markup exposing (Attribute, Node, attr, node, text, toString, toSvg)

{-| SVG that can be shown on the page or written out as text, for use in Anki.
-}

import Html.Attributes
import Svg exposing (Svg)


type Node
    = Node String (List Attribute) (List Node)
    | Text String


type alias Attribute =
    ( String, String )


node : String -> List Attribute -> List Node -> Node
node =
    Node


text : String -> Node
text =
    Text


attr : String -> String -> Attribute
attr =
    Tuple.pair


toSvg : Node -> Svg msg
toSvg markup =
    case markup of
        Node name attributes children ->
            Svg.node name
                (List.map (\( key, value ) -> Html.Attributes.attribute key value) attributes)
                (List.map toSvg children)

        Text content ->
            Svg.text content


toString : Node -> String
toString markup =
    case markup of
        Node name attributes children ->
            "<"
                ++ name
                ++ String.concat (List.map (\( key, value ) -> " " ++ key ++ "=\"" ++ escape value ++ "\"") attributes)
                ++ ">"
                ++ String.concat (List.map toString children)
                ++ "</"
                ++ name
                ++ ">"

        Text content ->
            escape content


escape : String -> String
escape =
    String.replace "&" "&amp;"
        >> String.replace "<" "&lt;"
        >> String.replace "\"" "&quot;"
