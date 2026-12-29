# Circle of fifths practice

Flashcards for the circle of fifths: relative keys, scale degrees and key signatures, in major and minor and in both directions.

**[Practice here](https://boxed.github.io/circle-of-fifths-practice/)**

To build and run it locally:

    elm make src/Main.elm --optimize --output=elm.js
    open index.html

GitHub Pages serves the `main` branch as is, so commit `elm.js` after rebuilding it.

Run the tests with `npx elm-test@0.19.2-1`. The `elm-test` version has to match the Elm version (0.19.2).

## Code

- `src/Theory.elm`: notes, keys and degrees, as positions on the line of fifths
- `src/Card.elm`: every question with its id, prompt, answer and explanation. No UI, so an Anki export can use it as is.
- `src/Circle.elm`: draws the circle
- `src/Main.elm`: the practice app

## Terms

"Relative" keys share a key signature (C major and A minor). This is *parallelltonart* in Swedish. In English, "parallel" means the same tonic (C major and C minor).

Minor degrees use the natural minor scale, so the seventh is the subtonic (G in A minor).
