module Theory exposing
    ( Degree(..)
    , Key
    , Mode(..)
    , Note
    , allDegrees
    , degreeName
    , degreeNote
    , degreeOffset
    , isEnharmonic
    , keyFromSignature
    , keyName
    , modeName
    , noteFromLetter
    , noteId
    , noteName
    , position
    , relative
    , shortKeyName
    , signature
    , signatureNotes
    )

{-| Notes are positions on the line of fifths: C is 0, each fifth up adds one
and each fifth down subtracts one.

    ... B♭ -2, F -1, C 0, G 1, D 2 ... F♯ 6 ...

This keeps spelling (F♯ is 6, G♭ is -6) and turns every interval question into
an addition. Wrapping the line at 12 gives the circle.

-}


type alias Note =
    Int


type Mode
    = Major
    | Minor


type alias Key =
    { tonic : Note, mode : Mode }


{-| Scale degrees other than the tonic. In minor, these are the degrees of the
natural minor scale.
-}
type Degree
    = Supertonic
    | Mediant
    | Subdominant
    | Dominant
    | Submediant
    | Seventh


allDegrees : List Degree
allDegrees =
    [ Supertonic, Mediant, Subdominant, Dominant, Submediant, Seventh ]



-- NOTES


noteName : Note -> String
noteName =
    spell { sharp = "♯", flat = "♭" }


{-| ASCII spelling, for stable identifiers.
-}
noteId : Note -> String
noteId =
    spell { sharp = "#", flat = "b" }


spell : { sharp : String, flat : String } -> Note -> String
spell symbols note =
    let
        letter =
            String.slice (modBy 7 (note + 1)) (modBy 7 (note + 1) + 1) "FCGDAEB"

        accidentals =
            floor (toFloat (note + 1) / 7)
    in
    if accidentals >= 0 then
        letter ++ String.repeat accidentals symbols.sharp

    else
        letter ++ String.repeat -accidentals symbols.flat


{-| Accidentals: 1 is sharp, -1 is flat.
-}
noteFromLetter : Char -> Int -> Maybe Note
noteFromLetter letter accidentals =
    String.indexes (String.fromChar (Char.toUpper letter)) "FCGDAEB"
        |> List.head
        |> Maybe.map (\index -> index - 1 + 7 * accidentals)


{-| Same pitch, different spelling, such as F♯ and G♭.
-}
isEnharmonic : Note -> Note -> Bool
isEnharmonic a b =
    a /= b && modBy 12 (a - b) == 0



-- KEYS


modeName : Mode -> String
modeName mode =
    case mode of
        Major ->
            "major"

        Minor ->
            "minor"


keyName : Key -> String
keyName key =
    noteName key.tonic ++ "\u{00A0}" ++ modeName key.mode


shortKeyName : Key -> String
shortKeyName key =
    case key.mode of
        Major ->
            noteName key.tonic

        Minor ->
            noteName key.tonic ++ "m"


{-| Number of sharps, or of flats if negative.
-}
signature : Key -> Int
signature key =
    key.tonic - minorShift key.mode


keyFromSignature : Mode -> Int -> Key
keyFromSignature mode count =
    { tonic = count + minorShift mode, mode = mode }


minorShift : Mode -> Int
minorShift mode =
    case mode of
        Major ->
            0

        Minor ->
            3


{-| The accidentals in a key signature, in the order they are written.
-}
signatureNotes : Int -> List Note
signatureNotes count =
    if count >= 0 then
        List.range 6 (5 + count)

    else
        List.range 1 -count |> List.map (\n -> -1 - n)


{-| The key with the same signature in the other mode.
-}
relative : Key -> Key
relative key =
    case key.mode of
        Major ->
            keyFromSignature Minor (signature key)

        Minor ->
            keyFromSignature Major (signature key)


{-| Hour on the circle, clockwise from C major / A minor at the top.
-}
position : Key -> Int
position key =
    modBy 12 (signature key)



-- DEGREES


degreeNote : Degree -> Key -> Note
degreeNote degree key =
    key.tonic + degreeOffset key.mode degree


{-| Steps clockwise from the tonic.
-}
degreeOffset : Mode -> Degree -> Int
degreeOffset mode degree =
    case ( degree, mode ) of
        ( Supertonic, _ ) ->
            2

        ( Subdominant, _ ) ->
            -1

        ( Dominant, _ ) ->
            1

        ( Mediant, Major ) ->
            4

        ( Mediant, Minor ) ->
            -3

        ( Submediant, Major ) ->
            3

        ( Submediant, Minor ) ->
            -4

        ( Seventh, Major ) ->
            5

        ( Seventh, Minor ) ->
            -2


degreeName : Mode -> Degree -> String
degreeName mode degree =
    case degree of
        Supertonic ->
            "supertonic"

        Mediant ->
            "mediant"

        Subdominant ->
            "subdominant"

        Dominant ->
            "dominant"

        Submediant ->
            "submediant"

        Seventh ->
            case mode of
                Major ->
                    "leading tone"

                Minor ->
                    "subtonic"
