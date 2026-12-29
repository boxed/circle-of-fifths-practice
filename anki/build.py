# /// script
# dependencies = ["genanki==0.13.1"]
# ///
"""Builds circle-of-fifths.apkg from the cards defined in src/Card.elm."""

import json
import subprocess
import zipfile
from pathlib import Path

import genanki

ROOT = Path(__file__).resolve().parent.parent
TMP = ROOT / "tmp" / "anki-build"

# Never change these: Anki uses them to recognize the deck on re-import.
MODEL_ID = 1735482301
DECK_IDS = {
    "1 Relative keys": 1735482311,
    "2 Key signatures": 1735482312,
    "3 Scale degrees": 1735482313,
    "4 Keys from scale degrees": 1735482314,
}

FIELDS = ["Question", "Answer", "Explanation", "Question circle", "Answer circle"]

MODEL = genanki.Model(
    MODEL_ID,
    "Circle of fifths",
    fields=[{"name": name} for name in FIELDS],
    templates=[
        {
            "name": "Card",
            "qfmt": '<div class="question">{{Question}}</div>\n'
            '<div class="result"></div>\n'
            "{{Question circle}}",
            "afmt": '<div class="question">{{Question}}</div>\n'
            '<div class="result"><div id="answer">{{Answer}}</div>'
            "<div>{{Explanation}}</div></div>\n"
            "{{Answer circle}}",
        }
    ],
    css=(ROOT / "anki" / "card.css").read_text(),
)


def export_cards():
    TMP.mkdir(parents=True, exist_ok=True)
    js = TMP / "export.js"
    subprocess.run(
        ["elm", "make", "src/Export.elm", "--optimize", f"--output={js}"],
        cwd=ROOT,
        check=True,
        stdout=subprocess.DEVNULL,
    )
    script = (
        "require(process.argv[1]).Elm.Export.init()"
        ".ports.cards.subscribe(c => process.stdout.write(JSON.stringify(c)))"
    )
    result = subprocess.run(
        ["node", "-e", script, str(js)], check=True, capture_output=True, text=True
    )
    return json.loads(result.stdout)


def compress(source, target):
    """genanki stores files uncompressed, which makes the deck over 40 times larger."""
    with (
        zipfile.ZipFile(source) as old,
        zipfile.ZipFile(target, "w", zipfile.ZIP_DEFLATED, compresslevel=9) as new,
    ):
        for name in old.namelist():
            new.writestr(name, old.read(name))


def main():
    decks = {
        name: genanki.Deck(deck_id, f"Circle of fifths::{name}")
        for name, deck_id in DECK_IDS.items()
    }
    cards = export_cards()
    for position, card in enumerate(cards):
        decks[card["deck"]].add_note(
            genanki.Note(
                model=MODEL,
                fields=[
                    card["question"],
                    card["answer"],
                    card["explanation"],
                    card["questionCircle"],
                    card["answerCircle"],
                ],
                guid=genanki.guid_for("circle-of-fifths-practice", card["id"]),
                tags=card["tags"],
                due=position,
            )
        )
    output = ROOT / "circle-of-fifths.apkg"
    uncompressed = TMP / "uncompressed.apkg"
    genanki.Package(list(decks.values())).write_to_file(uncompressed)
    compress(uncompressed, output)
    print(f"{len(cards)} cards, {output.stat().st_size // 1024} kB: {output}")


if __name__ == "__main__":
    main()
