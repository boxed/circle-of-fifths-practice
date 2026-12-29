module Main exposing (main)

import Browser
import Browser.Dom
import Browser.Events
import Card exposing (Answer(..), Card, Settings, Verdict(..))
import Circle
import Html exposing (Html, a, button, div, fieldset, footer, h1, h2, header, input, label, legend, main_, p, section, span, text)
import Html.Attributes exposing (attribute, checked, class, classList, disabled, download, href, id, name, type_)
import Html.Events exposing (onCheck, onClick)
import Json.Decode as Decode
import Random
import Task
import Theory exposing (Degree(..), Mode(..))


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> init
        , update = update
        , subscriptions = \_ -> Browser.Events.onKeyDown keyDecoder
        , view = view
        }



-- MODEL


type alias Model =
    { settings : Settings
    , labels : Bool
    , cards : List Card -- the head is the current card
    , phase : Phase
    , right : Int
    , answered : Int
    }


type Phase
    = Asking Draft
    | Answered Answer


{-| An answer being typed: a letter or digit, then an accidental.
-}
type alias Draft =
    { symbol : Maybe Char, accidental : Int }


emptyDraft : Draft
emptyDraft =
    { symbol = Nothing, accidental = 0 }


init : ( Model, Cmd Msg )
init =
    ( { settings = Card.defaultSettings
      , labels = False
      , cards = []
      , phase = Asking emptyDraft
      , right = 0
      , answered = 0
      }
    , deal Card.defaultSettings
    )


deal : Settings -> Cmd Msg
deal settings =
    Random.generate Dealt (shuffle (Card.deck settings))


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
    | Enter
    | ChangeSettings (Settings -> Settings)
    | ShowLabels Bool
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
            let
                settings =
                    change model.settings
            in
            ( { model | settings = settings }, deal settings )

        ShowLabels labels ->
            ( { model | labels = labels }, Cmd.none )

        Focused ->
            ( model, Cmd.none )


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
                ( model, deal model.settings )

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

                else
                    case String.toList key of
                        [ char ] ->
                            Decode.succeed (Typed (Char.toLower char))

                        _ ->
                            Decode.fail "not a character"
            )


asksForSignature : Card -> Bool
asksForSignature card =
    case Card.answer card of
        SignatureAnswer _ ->
            True

        NoteAnswer _ ->
            False


{-| "b" means the note B at first, and a flat once a letter is there.
-}
typeInto : Card -> Char -> Draft -> Draft
typeInto card char draft =
    let
        startsAnswer =
            if asksForSignature card then
                char >= '0' && char <= '6'

            else
                char >= 'a' && char <= 'g'
    in
    if char == '#' && draft.symbol /= Nothing then
        { draft | accidental = 1 }

    else if char == 'b' && draft.symbol /= Nothing then
        { draft | accidental = -1 }

    else if startsAnswer then
        { symbol = Just char, accidental = 0 }

    else
        draft


draftAnswer : Card -> Draft -> Maybe Answer
draftAnswer card draft =
    case draft.symbol of
        Nothing ->
            Nothing

        Just symbol ->
            if asksForSignature card then
                case ( Char.toCode symbol - Char.toCode '0', draft.accidental ) of
                    ( 0, _ ) ->
                        Just (SignatureAnswer 0)

                    ( _, 0 ) ->
                        Nothing

                    ( count, accidental ) ->
                        Just (SignatureAnswer (count * accidental))

            else
                Theory.noteFromLetter symbol draft.accidental
                    |> Maybe.map NoteAnswer



-- VIEW


view : Model -> Html Msg
view model =
    div [ class "page" ]
        [ header []
            [ h1 [] [ text "Circle of fifths" ]
            , p [ class "score" ] [ text (scoreText model) ]
            ]
        , case model.cards of
            card :: _ ->
                viewCard model card

            [] ->
                p [ class "empty" ]
                    [ text "Nothing to practice yet. Pick at least one kind of question below." ]
        , viewSettings model
        , footer []
            [ h2 [] [ text "Practice in Anki" ]
            , p [] [ text "Every question with the same circle, split into decks and tagged so you can pick what to learn." ]
            , a [ class "download", href "circle-of-fifths.apkg", download "" ] [ text "Download Anki deck" ]
            ]
        ]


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
        , div [ class "wheel" ]
            [ Circle.view { labels = model.labels, revealed = given /= Nothing } card ]
        , div [ class "respond" ]
            [ viewPad model.phase card
            , div [ class "feedback", attribute "aria-live" "polite" ]
                (case given of
                    Just answer ->
                        viewFeedback card answer

                    Nothing ->
                        [ p [ class "hint" ] [ text (typingHint card) ] ]
                )
            ]
        ]


typingHint : Card -> String
typingHint card =
    if asksForSignature card then
        "Or type it, like 3# or 2b, then press Enter."

    else
        "Or type it, like f# or bb, then press Enter."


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
    if asksForSignature card then
        div [ class "pad signatures" ]
            (List.map (\n -> option (SignatureAnswer n) (String.fromInt n ++ "♯")) (List.range 1 6)
                ++ List.map (\n -> option (SignatureAnswer -n) (String.fromInt n ++ "♭")) (List.range 1 6)
                ++ [ option (SignatureAnswer 0) "No sharps or flats" ]
            )

    else
        div [ class "pad notes" ]
            (List.concatMap
                (\accidental ->
                    String.toList "CDEFGAB"
                        |> List.filterMap (\letter -> Theory.noteFromLetter letter accidental)
                        |> List.map (\note -> option (NoteAnswer note) (Theory.noteName note))
                )
                [ 1, 0, -1 ]
            )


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


viewSettings : Model -> Html Msg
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
    section [ class "settings" ]
        [ h2 [] [ text "What to practice" ]
        , group "Relative keys"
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


degreeCaption : Degree -> String
degreeCaption degree =
    case degree of
        Supertonic ->
            "Supertonic (2)"

        Mediant ->
            "Mediant (3)"

        Subdominant ->
            "Subdominant (4)"

        Dominant ->
            "Dominant (5)"

        Submediant ->
            "Submediant (6)"

        Seventh ->
            "Leading tone / subtonic (7)"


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
