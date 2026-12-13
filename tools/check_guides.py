#!/usr/bin/env python3
"""Prüft die Anweisungsdateien: jede Themendatei unter docs/intern steht in docs/intern/VERZEICHNIS.md, und jeder dort
genannte Name existiert. Dazu in Code, Prüfungen und Werkzeugen: Jeder Verweis auf docs/….md zeigt auf eine vorhandene
Datei, und Kommentare tragen keine Verlaufskürzel (Block-, Review- und Wunschnummern), die nur das Archiv erklärt. Größen und Zahl der Dateien prüft tools/check_budgets.py (Budgets topic_*, claude_*).

  tools/check_guides.py [--self-test]
"""
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TOPICS = os.path.join(ROOT, "docs", "intern")
INDEX = os.path.join(TOPICS, "VERZEICHNIS.md")
NAME_RE = re.compile(r"`([\w.-]+\.md)`")
DOC_REF_RE = re.compile(r"\b(?:docs|protokoll)/[\w./-]+(?:\.md)?")
# Kürzel aus Buchstaben und Ziffern, die nur der Verlauf des Archivs erklärt (T2b, W28, PW-3, EX3, O6a, MP2).
CODE = r"(?:[A-Z]{1,3}-?\d{1,2}[a-z]?)"
# Formate, Tasten, Normen und Größen, die wie Kürzel aussehen.
ALLOWED = re.compile(r"^(?:F\d{1,2}|L[12]|R\d{1,2}|BC\d|X11|MP3|SDL\d|UTF-?\d+|RGBA?\d+|BGRA\d+|RG\d+|D\d{2}|ES\d|"
                     r"GL\d|DX\d{1,2}|SM\d|V\d|ISO|IEEE|CRC\d+|SHA\d|MD\d|AES\d+|H26\d|S\d)$")
HISTORY_PATTERNS = [
    re.compile(r"\b(?:Block|Review|Godot-Abgleich|Befund|Nachbesserung|Entwurf|Wunsch) (" + CODE + r")\b"),
    re.compile(r"^\s*(" + CODE + r"):\s"),                                 # am Anfang des Kommentars: „T2b: …“
    re.compile(r"[(,;]\s*(" + CODE + r")\s*(?=[),;])"),                     # in Klammerlisten: „(datei, PW-3)“
    re.compile(r"\(\w[^()]*\s(" + CODE + r")\)"),                            # am Ende einer Klammer: „(siehe W17)“
    re.compile(r"\b(20\d\d-\d\d-\d\d)\b"),                                 # Datum einer Entscheidung oder Probe
]
COMMENT_MARKS = {".f90": "!", ".sh": "#", ".py": "#", ".fnl": ";", ".lua": "--", ".glsl": "//", ".vert": "//",
                 ".frag": "//", ".comp": "//"}


def comment_of(line, mark):
    """Der Kommentarteil einer Zeile (grob: ab dem ersten Kommentarzeichen außerhalb einfacher Strings)."""
    quote = None
    for index, char in enumerate(line):
        if quote:
            if char == quote:
                quote = None
        elif char in "\"'" and mark != ";":
            quote = char
        elif line.startswith(mark, index):
            return line[index + len(mark):]
    return None


def history(comment):
    for pattern in HISTORY_PATTERNS:
        for match in pattern.finditer(comment):
            if not ALLOWED.match(match.group(1)):
                return match.group(0).strip()
    return None


CODE_DIRS = ("src/", "app/", "test/", "tools/", "shaders/", "scripts/")


def problems(index_text, present):
    named = set(NAME_RE.findall(index_text))
    errors = ["docs/intern/%s steht nicht in VERZEICHNIS.md" % name for name in sorted(present - named)]
    errors += ["VERZEICHNIS.md nennt %s, die Datei fehlt" % name for name in sorted(named - present)]
    return errors


def code_problems():
    import subprocess
    out = subprocess.run(["git", "ls-files", "-co", "--exclude-standard"], cwd=ROOT, capture_output=True, text=True,
                         check=True).stdout
    errors = []
    for path in out.splitlines():
        mark = COMMENT_MARKS.get(os.path.splitext(path)[1])
        if mark is None or not path.startswith(CODE_DIRS) or path == "tools/check_guides.py":
            continue
        if not os.path.isfile(os.path.join(ROOT, path)):
            continue
        try:
            with open(os.path.join(ROOT, path), encoding="utf-8") as handle:
                lines = handle.readlines()
        except UnicodeDecodeError:
            continue
        comments = [(number, comment_of(line, mark)) for number, line in enumerate(lines, 1)]
        comments = [(number, text) for number, text in comments if text is not None]
        for at, (number, text) in enumerate(comments):
            joined = text.rstrip()
            # Ein Verweis, den der Umbruch teilt („docs/intern/“ am Zeilenende), wird mit der nächsten Zeile gelesen.
            if joined.endswith("/") and at + 1 < len(comments) and comments[at + 1][0] == number + 1:
                joined += comments[at + 1][1].strip()
            for ref in DOC_REF_RE.findall(joined):
                if not os.path.exists(os.path.join(ROOT, ref)):
                    errors.append("%s:%d verweist auf %s, die Datei gibt es nicht" % (path, number, ref))
            found = history(text)
            if found:
                errors.append("%s:%d Verlaufskürzel „%s“" % (path, number, found))
    return errors


def main():
    if "--self-test" in sys.argv:
        assert problems("`a.md`", {"a.md"}) == []
        assert problems("`a.md`", {"a.md", "b.md"}) == ["docs/intern/b.md steht nicht in VERZEICHNIS.md"]
        assert problems("`a.md` `c.md`", {"a.md"}) == ["VERZEICHNIS.md nennt c.md, die Datei fehlt"]
        for text in [" T2b: Texelformat", " Plätze (job_control.f90, PW-3): x", " (siehe W17)", " Review EX3",
                     " Probe 2026-10-25", " O6a: zwei Fenster"]:
            assert history(text), text
        for text in [" Neuladen (F5)", " Wayland, X11: im Hauptthread", " Format (R8, BC7)", " Norm (L2)",
                     " Block 3 der Datei", " Befund 2 Bytes", " (MP3)"]:
            assert not history(text), text
        assert comment_of('print *, "! kein Kommentar" ! doch', "!") == " doch"
        print("check_guides: Selbsttest bestanden")
        return 0
    if not os.path.exists(INDEX):
        print("FEHLER: docs/intern/VERZEICHNIS.md fehlt")
        return 1
    present = {name for name in os.listdir(TOPICS) if name.endswith(".md") and name != "VERZEICHNIS.md"}
    with open(INDEX, encoding="utf-8") as handle:
        errors = problems(handle.read(), present)
    errors += code_problems()
    for error in errors:
        print("FEHLER: " + error)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
