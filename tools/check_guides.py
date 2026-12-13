#!/usr/bin/env python3
"""Prüft die Anweisungsdateien: jede Themendatei unter docs/intern steht in docs/intern/VERZEICHNIS.md, und jeder dort
genannte Name existiert. Größen und Zahl der Dateien prüft tools/check_budgets.py (Budgets topic_*, claude_*).

  tools/check_guides.py [--self-test]
"""
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TOPICS = os.path.join(ROOT, "docs", "intern")
INDEX = os.path.join(TOPICS, "VERZEICHNIS.md")
NAME_RE = re.compile(r"`([\w.-]+\.md)`")


def problems(index_text, present):
    named = set(NAME_RE.findall(index_text))
    errors = ["docs/intern/%s steht nicht in VERZEICHNIS.md" % name for name in sorted(present - named)]
    errors += ["VERZEICHNIS.md nennt %s, die Datei fehlt" % name for name in sorted(named - present)]
    return errors


def main():
    if "--self-test" in sys.argv:
        assert problems("`a.md`", {"a.md"}) == []
        assert problems("`a.md`", {"a.md", "b.md"}) == ["docs/intern/b.md steht nicht in VERZEICHNIS.md"]
        assert problems("`a.md` `c.md`", {"a.md"}) == ["VERZEICHNIS.md nennt c.md, die Datei fehlt"]
        print("check_guides: Selbsttest bestanden")
        return 0
    if not os.path.exists(INDEX):
        print("FEHLER: docs/intern/VERZEICHNIS.md fehlt")
        return 1
    present = {name for name in os.listdir(TOPICS) if name.endswith(".md") and name != "VERZEICHNIS.md"}
    with open(INDEX, encoding="utf-8") as handle:
        errors = problems(handle.read(), present)
    for error in errors:
        print("FEHLER: " + error)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
