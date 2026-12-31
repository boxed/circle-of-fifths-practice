port module Main exposing (main)

import Browser
import Browser.Dom
import Browser.Events
import Card exposing (Answer(..), Card, Settings, Verdict(..))
import Circle
import DegreeQuestion
import Html exposing (Html, a, button, div, fieldset, footer, h1, h2, header, input, label, legend, main_, p, section, span, text)
import Html.Attributes exposing (attribute, checked, class, classList, disabled, download, href, id, name, type_)
import Html.Events exposing (on, onCheck, onClick)
import Json.Decode as Decode
import Link exposing (Practice(..))
import Random
import Task
import Theory exposing (Degree(..), Mode(..))


{-| Shows the current choices in the address bar.
-}
port saveHash : String -> Cmd msg


{-| The user edited the address, or followed a link to this page.
-}
port hashChanged : (String -> msg) -> Sub msg


main : Program Decode.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , subscriptions = \_ -> Sub.batch [ Browser.Events.onKeyDown keyDecoder, hashChanged HashChanged ]
        , view = view
        }



-- MODEL


type alias Model =
    { practice : Practice
    , settings : Settings
    , degreeSettings : DegreeQuestion.Settings
    , labels : Bool
    , cards : List Card -- the head is the current card
    , phase : Phase
    , right : Int
    , answered : Int
    }


type Phase
    = Asking Draft
    | Answered Answer


{-| An answer being entered: a letter or digit, then an accidental. When asked
for a place, the hour on the circle instead, where 0 is no choice yet.
-}
type alias Draft =
    { symbol : Maybe Char, accidental : Int, hour : Int }


emptyDraft : Draft
emptyDraft =
    { symbol = Nothing, accidental = 0, hour = 0 }


init : Decode.Value -> ( Model, Cmd Msg )
init flags =
    Decode.decodeValue Decode.string flags
        |> Result.withDefault ""
        |> start


start : String -> ( Model, Cmd Msg )
start hash =
    deal <|
        Link.fromHash hash
            { practice = NotesAndKeys
            , settings = Card.defaultSettings
            , degreeSettings = DegreeQuestion.defaultSettings
            , labels = False
            , cards = []
            , phase = Asking emptyDraft
            , right = 0
            , answered = 0
            }


deal : Model -> ( Model, Cmd Msg )
deal model =
    let
        deck =
            case model.practice of
                NotesAndKeys ->
                    Card.deck model.settings

                DegreesAlone ->
                    List.map Card.DegreesOnly (DegreeQuestion.deck model.degreeSettings)
    in
    ( model, Random.generate Dealt (shuffle deck) )


shuffle : List a -> Random.Generator (List a)
shuffle items =
    Random.list (List.length items) (Random.float 0 1)
        |> Random.map
            (\weights ->
                List.map2 Tuple.pair weights items
                    |> List.sortBy Tuple.first
                    |> List.map Tuple.second
            )



-- UPDATE


type Msg
    = Dealt (List Card)
    | Answer Answer
    | Next
    | Typed Char
    | Move Int
    | Enter
    | Switch Practice
    | ChangeSettings (Settings -> Settings)
    | ChangeDegreeSettings (DegreeQuestion.Settings -> DegreeQuestion.Settings)
    | ShowLabels Bool
    | HashChanged String
    | Focused


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Dealt cards ->
            ( { model | cards = cards, phase = Asking emptyDraft }, Cmd.none )

        Answer answer ->
            submit answer model

        Next ->
            next model

        Typed char ->
            case ( model.phase, model.cards ) of
                ( Asking draft, card :: _ ) ->
                    ( { model | phase = Asking (typeInto card char draft) }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        Move steps ->
            case ( model.phase, padFor model.cards ) of
                ( Asking draft, Just PlacePad ) ->
                    ( { model | phase = Asking { draft | hour = modBy 12 (draft.hour + steps) } }, Cmd.none )

                _ ->
                    ( model, Cmd.none )

        Enter ->
            case ( model.phase, model.cards ) of
                ( Asking draft, card :: _ ) ->
                    case draftAnswer card draft of
                        Just answer ->
                            submit answer model

                        Nothing ->
                            ( model, Cmd.none )

                ( Answered _, _ ) ->
                    next model

                _ ->
                    ( model, Cmd.none )

        ChangeSettings change ->
            save (deal { model | settings = change model.settings })

        ChangeDegreeSettings change ->
            save (deal { model | degreeSettings = change model.degreeSettings })

        Switch practice ->
            let
                ( switched, dealing ) =
                    save (deal { model | practice = practice, cards = [], right = 0, answered = 0 })
            in
            -- Without focus on the button, Enter goes to the card again.
            ( switched
            , Cmd.batch [ dealing, Task.attempt (always Focused) (Browser.Dom.blur (switchId practice)) ]
            )

        ShowLabels labels ->
            save ( { model | labels = labels }, Cmd.none )

        HashChanged hash ->
            start hash

        Focused ->
            ( model, Cmd.none )


save : ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
save ( model, command ) =
    ( model, Cmd.batch [ command, saveHash (Link.toHash model) ] )


submit : Answer -> Model -> ( Model, Cmd Msg )
submit answer model =
    case ( model.phase, model.cards ) of
        ( Asking _, card :: _ ) ->
            ( { model
                | phase = Answered answer
                , answered = model.answered + 1
                , right =
                    if Card.isCorrect card answer then
                        model.right + 1

                    else
                        model.right
              }
            , Task.attempt (always Focused) (Browser.Dom.focus nextButtonId)
            )

        _ ->
            ( model, Cmd.none )


{-| Missed cards come back a few cards later in the same round.
-}
next : Model -> ( Model, Cmd Msg )
next model =
    case ( model.phase, model.cards ) of
        ( Answered answer, card :: rest ) ->
            let
                remaining =
                    if Card.isCorrect card answer then
                        rest

                    else
                        List.take 4 rest ++ card :: List.drop 4 rest
            in
            if List.isEmpty remaining then
                deal model

            else
                ( { model | cards = remaining, phase = Asking emptyDraft }, Cmd.none )

        _ ->
            ( model, Cmd.none )



-- TYPING


keyDecoder : Decode.Decoder Msg
keyDecoder =
    Decode.map4
        (\key ctrl meta tag -> { key = key, modified = ctrl || meta, tag = tag })
        (Decode.field "key" Decode.string)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.field "metaKey" Decode.bool)
        (Decode.at [ "target", "tagName" ] Decode.string)
        |> Decode.andThen
            (\{ key, modified, tag } ->
                if modified then
                    Decode.fail "browser shortcut"

                else if key == "Enter" then
                    -- A focused button already handles Enter as a click.
                    if tag == "BUTTON" then
                        Decode.fail "handled by the button"

                    else
                        Decode.succeed Enter

                else if key == "ArrowRight" then
                    Decode.succeed (Move 1)

                else if key == "ArrowLeft" then
                    Decode.succeed (Move -1)

                else
                    case String.toList key of
                        [ char ] ->
                            Decode.succeed (Typed (Char.toLower char))

                        _ ->
                            Decode.fail "not a character"
            )


type Pad
    = NotePad
    | SignaturePad
    | NamePad { mode : Mode, typeable : Bool }
    | NumeralPad Mode
    | PlacePad


padFor : List Card -> Maybe Pad
padFor cards =
    Maybe.map cardPad (List.head cards)


{-| How a card is answered.
-}
cardPad : Card -> Pad
cardPad card =
    case card of
        Card.SignatureOfKey _ ->
            SignaturePad

        Card.DegreesOnly question ->
            case question of
                DegreeQuestion.PlaceByName _ _ ->
                    PlacePad

                DegreeQuestion.NumeralByName mode _ ->
                    NumeralPad mode

                DegreeQuestion.NameByNumeral mode _ ->
                    -- Typing the numeral from the question would be cheating.
                    NamePad { mode = mode, typeable = False }

                DegreeQuestion.NameByPlace mode _ ->
                    NamePad { mode = mode, typeable = True }

                DegreeQuestion.FifthFrom _ mode _ ->
                    NamePad { mode = mode, typeable = True }

        _ ->
            NotePad


{-| "b" means the note B at first, and a flat once a letter is there.
-}
typeInto : Card -> Char -> Draft -> Draft
typeInto card char draft =
    let
        ( startsAnswer, takesAccidental ) =
            case cardPad card of
                NotePad ->
                    ( char >= 'a' && char <= 'g', True )

                SignaturePad ->
                    ( char >= '0' && char <= '6', True )

                NumeralPad _ ->
                    ( char >= '1' && char <= '7', False )

                NamePad { typeable } ->
                    ( typeable && char >= '1' && char <= '7', False )

                PlacePad ->
                    ( False, False )
    in
    if takesAccidental && char == '#' && draft.symbol /= Nothing then
        { draft | accidental = 1 }

    else if takesAccidental && char == 'b' && draft.symbol /= Nothing then
        { draft | accidental = -1 }

    else if startsAnswer then
        { draft | symbol = Just char, accidental = 0 }

    else
        draft


draftAnswer : Card -> Draft -> Maybe Answer
draftAnswer card draft =
    let
        digit =
            draft.symbol |> Maybe.andThen (String.fromChar >> String.toInt)

        degree =
            digit
                |> Maybe.andThen
                    (\n -> List.head (List.filter (\d -> Theory.degreeNumber d == n) Theory.scaleDegrees))
    in
    case cardPad card of
        NotePad ->
            draft.symbol
                |> Maybe.andThen (\letter -> Theory.noteFromLetter letter draft.accidental)
                |> Maybe.map NoteAnswer

        SignaturePad ->
            case ( digit, draft.accidental ) of
                ( Just 0, _ ) ->
                    Just (SignatureAnswer 0)

                ( Just _, 0 ) ->
                    Nothing

                ( Just count, accidental ) ->
                    Just (SignatureAnswer (count * accidental))

                ( Nothing, _ ) ->
                    Nothing

        NumeralPad _ ->
            Maybe.map (DegreeQuestion.Numeral >> DegreeAnswer) degree

        NamePad _ ->
            Maybe.map (DegreeQuestion.Name >> DegreeAnswer) degree

        PlacePad ->
            if draft.hour == 0 then
                Nothing

            else
                Just (DegreeAnswer (DegreeQuestion.Place draft.hour))



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "page" ]
        [ header []
            [ h1 [] [ text "Circle of fifths" ]
            , div [ class "switch" ]
                [ viewSwitch model.practice NotesAndKeys "Notes and keys"
                , viewSwitch model.practice DegreesAlone "Degrees only"
                ]
            , p [ class "score" ] [ text (scoreText model) ]
            ]
        , case model.cards of
            card :: _ ->
                viewCard model card

            [] ->
                p [ class "empty" ]
                    [ text "Nothing to practice yet. Pick at least one kind of question below." ]
        , section [ class "settings" ]
            (h2 [] [ text "What to practice" ]
                :: (case model.practice of
                        NotesAndKeys ->
                            viewSettings model

                        DegreesAlone ->
                            viewDegreeSettings model
                   )
            )
        , footer []
            [ h2 [] [ text "Practice in Anki" ]
            , p [] [ text "Every question with the same circle, tagged so you can pick what to learn." ]
            , a [ class "download", href "circle-of-fifths.apkg", download "" ] [ text "Download notes and keys deck" ]
            , a [ class "download", href "circle-of-fifths-degrees.apkg", download "" ] [ text "Download degrees only deck" ]
            ]
        ]


viewSwitch : Practice -> Practice -> String -> Html Msg
viewSwitch current practice caption =
    button
        [ id (switchId practice)
        , attribute "aria-pressed"
            (if current == practice then
                "true"

             else
                "false"
            )
        , onClick (Switch practice)
        ]
        [ text caption ]


switchId : Practice -> String
switchId practice =
    case practice of
        NotesAndKeys ->
            "switch-notes"

        DegreesAlone ->
            "switch-degrees"


scoreText : Model -> String
scoreText model =
    let
        left =
            case List.length model.cards of
                1 ->
                    "1 card left"

                count ->
                    String.fromInt count ++ " cards left"
    in
    if model.answered == 0 then
        left

    else
        String.fromInt model.right
            ++ " of "
            ++ String.fromInt model.answered
            ++ " right, "
            ++ left


viewCard : Model -> Card -> Html Msg
viewCard model card =
    let
        given =
            case model.phase of
                Answered answer ->
                    Just answer

                Asking _ ->
                    Nothing
    in
    main_ [ class "card" ]
        [ h2 [ class "prompt", attribute "aria-live" "polite" ] [ text (Card.prompt card) ]
        , div [ class "wheel", classList [ ( "pickable", given == Nothing ) ], on "click" pickDecoder ]
            [ Circle.view
                { labels = model.labels, revealed = given /= Nothing, picked = pickedHour model.phase }
                card
            ]
        , div [ class "respond" ]
            [ viewPad model.phase card
            , div [ class "feedback", attribute "aria-live" "polite" ]
                (case given of
                    Just answer ->
                        viewFeedback card answer

                    Nothing ->
                        [ p [ class "hint" ] [ text (hint card) ] ]
                )
            ]
        ]


{-| Slices that can be picked carry their hour.
-}
pickDecoder : Decode.Decoder Msg
pickDecoder =
    Decode.at [ "target", "dataset", "hour" ] Decode.string
        |> Decode.andThen
            (\hour ->
                case String.toInt hour of
                    Just h ->
                        Decode.succeed (Answer (DegreeAnswer (DegreeQuestion.Place h)))

                    Nothing ->
                        Decode.fail "not an hour"
            )


pickedHour : Phase -> Maybe Int
pickedHour phase =
    case phase of
        Asking draft ->
            Just draft.hour

        Answered (DegreeAnswer (DegreeQuestion.Place hour)) ->
            Just hour

        Answered _ ->
            Nothing


hint : Card -> String
hint card =
    case cardPad card of
        NotePad ->
            "Or type it, like f# or bb, then press Enter."

        SignaturePad ->
            "Or type it, like 3# or 2b, then press Enter."

        NumeralPad _ ->
            "Or type it as a number, like 4, then press Enter."

        NamePad { typeable } ->
            if typeable then
                "Or type its number, like 4, then press Enter."

            else
                ""

        PlacePad ->
            "Pick its slice on the circle, with the tonic at the top. The arrow keys and Enter work too."


viewFeedback : Card -> Answer -> List (Html Msg)
viewFeedback card given =
    let
        verdict =
            case Card.grade card given of
                Correct ->
                    "Correct: " ++ Card.answerText card

                OtherSpelling ->
                    "Correct, but here it’s spelled " ++ Card.answerText card

                Wrong ->
                    "Not quite: it’s " ++ Card.answerText card
    in
    [ p [ class "verdict" ] [ text verdict ]
    , p [] [ text (Card.explanation card) ]
    , button [ id nextButtonId, class "next", onClick Next ] [ text "Next card" ]
    ]


nextButtonId : String
nextButtonId =
    "next"


viewPad : Phase -> Card -> Html Msg
viewPad phase card =
    let
        option answer caption =
            viewOption phase card answer caption
    in
    case cardPad card of
        SignaturePad ->
            div [ class "pad signatures" ]
                (List.map (\n -> option (SignatureAnswer n) (String.fromInt n ++ "♯")) (List.range 1 6)
                    ++ List.map (\n -> option (SignatureAnswer -n) (String.fromInt n ++ "♭")) (List.range 1 6)
                    ++ [ option (SignatureAnswer 0) "No sharps or flats" ]
                )

        NotePad ->
            div [ class "pad notes" ]
                (List.concatMap
                    (\accidental ->
                        String.toList "CDEFGAB"
                            |> List.filterMap (\letter -> Theory.noteFromLetter letter accidental)
                            |> List.map (\note -> option (NoteAnswer note) (Theory.noteName note))
                    )
                    [ 1, 0, -1 ]
                )

        NumeralPad mode ->
            div [ class "pad notes" ]
                (List.map
                    (\degree ->
                        option (DegreeAnswer (DegreeQuestion.Numeral degree))
                            (Theory.numeral mode degree)
                    )
                    Theory.scaleDegrees
                )

        NamePad { mode } ->
            div [ class "pad names" ]
                (List.map
                    (\degree ->
                        option (DegreeAnswer (DegreeQuestion.Name degree))
                            (capitalize (Theory.degreeName mode degree))
                    )
                    Theory.scaleDegrees
                )

        PlacePad ->
            text ""


capitalize : String -> String
capitalize string =
    String.toUpper (String.left 1 string) ++ String.dropLeft 1 string


viewOption : Phase -> Card -> Answer -> String -> Html Msg
viewOption phase card answer caption =
    let
        ( isDraft, isRight, isWrong ) =
            case phase of
                Asking draft ->
                    ( draftAnswer card draft == Just answer, False, False )

                Answered given ->
                    ( False
                    , answer == Card.answer card
                    , answer == given && not (Card.isCorrect card given)
                    )
    in
    button
        [ classList [ ( "draft", isDraft ), ( "right", isRight ), ( "wrong", isWrong ) ]
        , disabled
            (case phase of
                Answered _ ->
                    True

                Asking _ ->
                    False
            )
        , onClick (Answer answer)
        ]
        [ text caption ]



-- SETTINGS


viewSettings : Model -> List (Html Msg)
viewSettings { settings, labels } =
    let
        change toSettings =
            \on -> ChangeSettings (toSettings on)

        degreeToggle degree =
            toggle (degreeCaption degree)
                (List.member degree settings.degrees)
                (change (\on s -> { s | degrees = setMember Theory.allDegrees degree on s.degrees }))

        modeToggle caption mode =
            toggle caption
                (List.member mode settings.modes)
                (change (\on s -> { s | modes = setMember [ Major, Minor ] mode on s.modes }))

        limit count caption =
            label [ class "toggle" ]
                [ input
                    [ type_ "radio"
                    , name "limit"
                    , checked (settings.maxAccidentals == count)
                    , onCheck (\_ -> ChangeSettings (\s -> { s | maxAccidentals = count }))
                    ]
                    []
                , span [] [ text caption ]
                ]
    in
    [ group "Relative keys"
        [ toggle "Major to minor" settings.majorToMinor (change (\on s -> { s | majorToMinor = on }))
        , toggle "Minor to major" settings.minorToMajor (change (\on s -> { s | minorToMajor = on }))
        ]
    , group "Scale degree questions"
        [ toggle "Name the note" settings.degreeOfKey (change (\on s -> { s | degreeOfKey = on }))
        , toggle "Name the key" settings.keyOfDegree (change (\on s -> { s | keyOfDegree = on }))
        ]
    , group "Scale degrees" (List.map degreeToggle Theory.allDegrees)
    , group "Key signatures"
        [ toggle "Key to signature" settings.signatureOfKey (change (\on s -> { s | signatureOfKey = on }))
        , toggle "Signature to key" settings.keyOfSignature (change (\on s -> { s | keyOfSignature = on }))
        ]
    , group "Modes for degrees and signatures"
        [ modeToggle "Major" Major
        , modeToggle "Minor" Minor
        ]
    , group "Keys with"
        [ limit 2 "Up to 2 sharps or flats"
        , limit 4 "Up to 4"
        , limit 6 "Up to 6"
        ]
    , group "Circle"
        [ toggle "Show key names while answering" labels ShowLabels ]
    ]


viewDegreeSettings : Model -> List (Html Msg)
viewDegreeSettings { degreeSettings, labels } =
    let
        change toSettings =
            \on -> ChangeDegreeSettings (toSettings on)

        modeToggle caption mode =
            toggle caption
                (List.member mode degreeSettings.modes)
                (change (\on s -> { s | modes = setMember [ Major, Minor ] mode on s.modes }))
    in
    [ group "Names and numerals"
        [ toggle "Numeral to name" degreeSettings.nameByNumeral (change (\on s -> { s | nameByNumeral = on }))
        , toggle "Name to numeral" degreeSettings.numeralByName (change (\on s -> { s | numeralByName = on }))
        ]
    , group "Places on the circle"
        [ toggle "Name to place" degreeSettings.placeByName (change (\on s -> { s | placeByName = on }))
        , toggle "Place to name" degreeSettings.nameByPlace (change (\on s -> { s | nameByPlace = on }))
        ]
    , group "Fifths between degrees"
        [ toggle "A fifth above" degreeSettings.fifthAbove (change (\on s -> { s | fifthAbove = on }))
        , toggle "A fifth below" degreeSettings.fifthBelow (change (\on s -> { s | fifthBelow = on }))
        ]
    , group "Modes"
        [ modeToggle "Major" Major
        , modeToggle "Minor" Minor
        ]
    , group "Circle"
        [ toggle "Show numerals while answering" labels ShowLabels ]
    ]


degreeCaption : Degree -> String
degreeCaption degree =
    case degree of
        Tonic ->
            "Tonic (I)"

        Supertonic ->
            "Supertonic (II)"

        Mediant ->
            "Mediant (III)"

        Subdominant ->
            "Subdominant (IV)"

        Dominant ->
            "Dominant (V)"

        Submediant ->
            "Submediant (VI)"

        Seventh ->
            "Leading tone / subtonic (VII)"


{-| Add or remove an item, keeping the order of the full list.
-}
setMember : List a -> a -> Bool -> List a -> List a
setMember all item on current =
    List.filter
        (\candidate ->
            if candidate == item then
                on

            else
                List.member candidate current
        )
        all


group : String -> List (Html Msg) -> Html Msg
group title toggles =
    fieldset [] [ legend [] [ text title ], div [ class "toggles" ] toggles ]


toggle : String -> Bool -> (Bool -> Msg) -> Html Msg
toggle caption isOn toMsg =
    label [ class "toggle" ]
        [ input [ type_ "checkbox", checked isOn, onCheck toMsg ] []
        , span [] [ text caption ]
        ]
