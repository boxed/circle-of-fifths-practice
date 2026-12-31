module Card exposing
    ( Answer(..)
    , Card(..)
    , Settings
    , Verdict(..)
    , answer
    , answerText
    , deck
    , defaultSettings
    , explanation
    , grade
    , id
    , isCorrect
    , prompt
    , signatureText
    )

{-| Every question the app can ask, independent of the UI.

`id`, `prompt`, `answerText` and `explanation` are plain strings, so a card can
be written straight to an Anki note. Keep `id` stable: Anki needs it to update
notes on re-import rather than duplicate them.

-}

import DegreeQuestion
import Theory exposing (Degree(..), Key, Mode(..), Note)


type Card
    = Relative Key
    | DegreeOfKey Degree Key
    | KeyOfDegree Degree Key
    | SignatureOfKey Key
    | KeyOfSignature Key
    | DegreesOnly DegreeQuestion.Question


type Answer
    = NoteAnswer Note
    | SignatureAnswer Int
    | DegreeAnswer DegreeQuestion.Answer


type Verdict
    = Correct
    | OtherSpelling
    | Wrong



-- DECK


type alias Settings =
    { majorToMinor : Bool
    , minorToMajor : Bool
    , degrees : List Degree
    , degreeOfKey : Bool
    , keyOfDegree : Bool
    , signatureOfKey : Bool
    , keyOfSignature : Bool
    , modes : List Mode
    , maxAccidentals : Int
    }


defaultSettings : Settings
defaultSettings =
    { majorToMinor = True
    , minorToMajor = True
    , degrees = [ Supertonic, Subdominant, Dominant ]
    , degreeOfKey = True
    , keyOfDegree = False
    , signatureOfKey = False
    , keyOfSignature = False
    , modes = [ Major, Minor ]
    , maxAccidentals = 6
    }


deck : Settings -> List Card
deck settings =
    let
        keysIn mode =
            List.range -settings.maxAccidentals settings.maxAccidentals
                |> List.map (Theory.keyFromSignature mode)

        keys =
            List.concatMap keysIn settings.modes

        when enabled cards =
            if enabled then
                cards

            else
                []

        degreeCards toCard =
            List.concatMap (\degree -> List.map (toCard degree) keys) settings.degrees
    in
    List.concat
        [ when settings.majorToMinor (List.map Relative (keysIn Major))
        , when settings.minorToMajor (List.map Relative (keysIn Minor))
        , when settings.degreeOfKey (degreeCards DegreeOfKey)
        , when settings.keyOfDegree (degreeCards KeyOfDegree)
        , when settings.signatureOfKey (List.map SignatureOfKey keys)
        , when settings.keyOfSignature (List.map KeyOfSignature keys)
        ]



-- CONTENT


id : Card -> String
id card =
    let
        keyId key =
            Theory.noteId key.tonic ++ "-" ++ Theory.modeName key.mode
    in
    case card of
        Relative key ->
            "relative-of:" ++ keyId key

        DegreeOfKey degree key ->
            Theory.degreeId degree ++ "-of:" ++ keyId key

        KeyOfDegree degree key ->
            "key-by-" ++ Theory.degreeId degree ++ ":" ++ keyId key

        SignatureOfKey key ->
            "signature-of:" ++ keyId key

        KeyOfSignature key ->
            "key-by-signature:" ++ keyId key

        DegreesOnly question ->
            DegreeQuestion.id question


prompt : Card -> String
prompt card =
    case card of
        Relative key ->
            "What is the relative "
                ++ Theory.modeName (Theory.relative key).mode
                ++ " of "
                ++ Theory.keyName key
                ++ "?"

        DegreeOfKey degree key ->
            "What is the "
                ++ Theory.degreeName key.mode degree
                ++ " of "
                ++ Theory.keyName key
                ++ "?"

        KeyOfDegree degree key ->
            Theory.noteName (Theory.degreeNote degree key)
                ++ " is the "
                ++ Theory.degreeName key.mode degree
                ++ " of which "
                ++ Theory.modeName key.mode
                ++ " key?"

        SignatureOfKey key ->
            "What is the key signature of " ++ Theory.keyName key ++ "?"

        KeyOfSignature key ->
            "Which "
                ++ Theory.modeName key.mode
                ++ " key has "
                ++ signatureText (Theory.signature key)
                ++ "?"

        DegreesOnly question ->
            DegreeQuestion.prompt question


answer : Card -> Answer
answer card =
    case card of
        Relative key ->
            NoteAnswer (Theory.relative key).tonic

        DegreeOfKey degree key ->
            NoteAnswer (Theory.degreeNote degree key)

        KeyOfDegree _ key ->
            NoteAnswer key.tonic

        SignatureOfKey key ->
            SignatureAnswer (Theory.signature key)

        KeyOfSignature key ->
            NoteAnswer key.tonic

        DegreesOnly question ->
            DegreeAnswer (DegreeQuestion.answer question)


answerText : Card -> String
answerText card =
    case card of
        Relative key ->
            Theory.keyName (Theory.relative key)

        DegreeOfKey degree key ->
            Theory.noteName (Theory.degreeNote degree key)

        KeyOfDegree _ key ->
            Theory.keyName key

        SignatureOfKey key ->
            signatureText (Theory.signature key)

        KeyOfSignature key ->
            Theory.keyName key

        DegreesOnly question ->
            DegreeQuestion.answerText question


{-| Why the answer is right, in terms of the circle.
-}
explanation : Card -> String
explanation card =
    case card of
        Relative key ->
            "Relative keys share a slice of the circle. Both have "
                ++ signatureText (Theory.signature key)
                ++ "."

        DegreeOfKey degree key ->
            DegreeQuestion.rule degree key.mode

        KeyOfDegree degree key ->
            DegreeQuestion.rule degree key.mode

        SignatureOfKey key ->
            signatureRule key

        KeyOfSignature key ->
            signatureRule key

        DegreesOnly question ->
            DegreeQuestion.explanation question


signatureRule : Key -> String
signatureRule key =
    case Theory.signature key of
        0 ->
            Theory.keyName key ++ " sits at the top of the circle."

        count ->
            Theory.keyName key
                ++ " is "
                ++ Theory.stepsText count
                ++ " from the top: "
                ++ String.join ", " (List.map Theory.noteName (Theory.signatureNotes count))
                ++ "."


signatureText : Int -> String
signatureText count =
    if count == 0 then
        "no sharps or flats"

    else if count > 0 then
        plural count "sharp"

    else
        plural -count "flat"


plural : Int -> String -> String
plural count noun =
    if count == 1 then
        "1 " ++ noun

    else
        String.fromInt count ++ " " ++ noun ++ "s"



-- GRADING


{-| The right pitch under another name counts, except when asked for the key with
a given signature: F♯ major has 6 sharps, but G♭ major has 6 flats.
-}
grade : Card -> Answer -> Verdict
grade card given =
    if given == answer card then
        Correct

    else
        case ( card, given, answer card ) of
            ( KeyOfSignature _, _, _ ) ->
                Wrong

            ( _, NoteAnswer a, NoteAnswer b ) ->
                if Theory.isEnharmonic a b then
                    OtherSpelling

                else
                    Wrong

            _ ->
                Wrong


isCorrect : Card -> Answer -> Bool
isCorrect card given =
    grade card given /= Wrong
