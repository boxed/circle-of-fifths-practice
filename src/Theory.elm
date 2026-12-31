module Theory exposing
    ( Degree(..)
    , Key
    , Mode(..)
    , Note
    , allDegrees
    , degreeAtHour
    , degreeId
    , degreeName
    , degreeNote
    , degreeNumber
    , degreeOffset
    , isEnharmonic
    , keyFromSignature
    , keyName
    , modeName
    , noteFromLetter
    , noteId
    , noteName
    , numeral
    , position
    , relative
    , scaleDegrees
    , shortKeyName
    , signature
    , signatureNotes
    , stepsText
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


{-| In minor, these are the degrees of the natural minor scale.
-}
type Degree
    = Tonic
    | Supertonic
    | Mediant
    | Subdominant
    | Dominant
    | Submediant
    | Seventh


{-| Every degree but the tonic, which there is nothing to ask about.
-}
allDegrees : List Degree
allDegrees =
    [ Supertonic, Mediant, Subdominant, Dominant, Submediant, Seventh ]


scaleDegrees : List Degree
scaleDegrees =
    Tonic :: allDegrees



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
        ( Tonic, _ ) ->
            0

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
        Tonic ->
            "tonic"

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


{-| The same in major and minor, for stable identifiers.
-}
degreeId : Degree -> String
degreeId degree =
    case degree of
        Seventh ->
            "seventh"

        _ ->
            degreeName Major degree


degreeNumber : Degree -> Int
degreeNumber degree =
    case degree of
        Tonic ->
            1

        Supertonic ->
            2

        Mediant ->
            3

        Subdominant ->
            4

        Dominant ->
            5

        Submediant ->
            6

        Seventh ->
            7


{-| The degree a number of steps clockwise from the tonic, if it is in the scale.
-}
degreeAtHour : Mode -> Int -> Maybe Degree
degreeAtHour mode hour =
    scaleDegrees
        |> List.filter (\degree -> modBy 12 (degreeOffset mode degree - hour) == 0)
        |> List.head


stepsText : Int -> String
stepsText offset =
    (if abs offset == 1 then
        "1 step"

     else
        String.fromInt (abs offset) ++ " steps"
    )
        ++ (if offset > 0 then
                " clockwise"

            else
                " counterclockwise"
           )


{-| Uppercase for a major triad, lowercase for minor and ° for diminished.
-}
numeral : Mode -> Degree -> String
numeral mode degree =
    case ( mode, degree ) of
        ( Major, Tonic ) ->
            "I"

        ( Major, Supertonic ) ->
            "ii"

        ( Major, Mediant ) ->
            "iii"

        ( Major, Subdominant ) ->
            "IV"

        ( Major, Dominant ) ->
            "V"

        ( Major, Submediant ) ->
            "vi"

        ( Major, Seventh ) ->
            "vii°"

        ( Minor, Tonic ) ->
            "i"

        ( Minor, Supertonic ) ->
            "ii°"

        ( Minor, Mediant ) ->
            "III"

        ( Minor, Subdominant ) ->
            "iv"

        ( Minor, Dominant ) ->
            "v"

        ( Minor, Submediant ) ->
            "VI"

        ( Minor, Seventh ) ->
            "VII"
