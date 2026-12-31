# Circle of fifths practice

Flashcards for the circle of fifths, in major and minor and in both directions:

- **Notes and keys**: relative keys, scale degrees and key signatures
- **Degrees only**: names, numerals, places on the circle and fifths between degrees, without naming any note

**[Practice here](https://boxed.github.io/circle-of-fifths-practice/)**

The address holds your settings, so you can bookmark or share them.

To build and run it locally:

    elm make src/Main.elm --optimize --output=elm.js
    open index.html

GitHub Pages serves the `main` branch as is, so commit `elm.js` after rebuilding it.

Run the tests with `npx elm-test@0.19.2-1`. The `elm-test` version has to match the Elm version (0.19.2).

## Anki decks

`circle-of-fifths.apkg` has the notes and keys cards, and `circle-of-fifths-degrees.apkg` the degrees only cards. Both are tagged by degree, mode and kind of question. Rebuild them with:

    uv run anki/build.py

Importing a new version updates the existing cards and keeps their progress, as long as `Card.id` and the IDs in `anki/build.py` don't change.

## Code

- `src/Theory.elm`: notes, keys and degrees, as positions on the line of fifths
- `src/Card.elm`: every question with its id, prompt, answer and explanation. No UI, so the app and the Anki deck share it.
- `src/DegreeQuestion.elm`: the degrees only questions
- `src/Circle.elm`: draws the circle
- `src/Markup.elm`: SVG for both the page and the Anki cards
- `src/Link.elm`: the settings as a URL
- `src/Main.elm`: the practice app
- `src/Export.elm`: the cards as data, for `anki/build.py`

## Terms

"Relative" keys share a key signature (C major and A minor). This is *parallelltonart* in Swedish. In English, "parallel" means the same tonic (C major and C minor).

Minor degrees use the natural minor scale, so the seventh is the subtonic (G in A minor).
