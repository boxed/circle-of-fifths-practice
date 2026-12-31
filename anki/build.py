# /// script
# dependencies = ["genanki==0.13.1"]
# ///
"""Builds the Anki decks from the cards defined in src/Card.elm."""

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
    "Circle of fifths::1 Relative keys": 1735482311,
    "Circle of fifths::2 Key signatures": 1735482312,
    "Circle of fifths::3 Scale degrees": 1735482313,
    "Circle of fifths::4 Keys from scale degrees": 1735482314,
    "Circle of fifths (degrees only)::1 Names and numbers": 1735482321,
    "Circle of fifths (degrees only)::2 Places on the circle": 1735482322,
    "Circle of fifths (degrees only)::3 Fifths between degrees": 1735482323,
}

# File name to top deck.
PACKAGES = {
    "circle-of-fifths": "Circle of fifths",
    "circle-of-fifths-degrees": "Circle of fifths (degrees only)",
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


def build(package, cards):
    decks = {}
    for position, card in enumerate(cards):
        name = f"{PACKAGES[package]}::{card['deck']}"
        deck = decks.setdefault(name, genanki.Deck(DECK_IDS[name], name))
        deck.add_note(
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
    output = ROOT / f"{package}.apkg"
    uncompressed = TMP / "uncompressed.apkg"
    genanki.Package(list(decks.values())).write_to_file(uncompressed)
    compress(uncompressed, output)
    print(f"{len(cards)} cards, {output.stat().st_size // 1024} kB: {output}")


def main():
    cards = export_cards()
    for package in PACKAGES:
        build(package, [card for card in cards if card["package"] == package])


if __name__ == "__main__":
    main()
