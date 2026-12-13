#!/usr/bin/env python3
"""Hält das öffentliche Repo frei von Namen privater Projekte und von Gesprächsbezügen.

- Namen: Die Liste steht privat in fen-intern (migration/forbidden_names.txt, je Zeile ein regulärer Ausdruck); der Pfad
  kommt aus FEN_INTERN (Vorgabe ~/Projects/fen-intern). Fehlt die Liste, wird dieser Teil mit einer Zeile übersprungen.
- Gesprächsbezüge: „Nutzer am/vom <Datum>“, „Entscheidung des Nutzers“, „Wunsch W<n>“ in Code, Doku und Werkzeugen.

  tools/check_names.py [--message DATEI] [--self-test]   mit --message nur die Commit-Nachricht in DATEI prüfen
"""
import os
import re
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CONVERSATION = re.compile(r"Nutzer(?:s)? (?:am|vom) \d|Entscheidung des Nutzers|Wunsch W\d+|\bW\d{1,3}\b von ")
SELF = "tools/check_names.py"


def forbidden():
    intern = os.environ.get("FEN_INTERN", os.path.expanduser("~/Projects/fen-intern"))
    path = os.path.join(intern, "migration", "forbidden_names.txt")
    if not os.path.exists(path):
        return None
    with open(path, encoding="utf-8") as handle:
        return [re.compile(line.strip()) for line in handle if line.strip() and not line.startswith("#")]


def findings(text, names):
    found = [m.group(0) for m in CONVERSATION.finditer(text)]
    for pattern in names or []:
        found += [m.group(0) for m in pattern.finditer(text)]
    return found


def main():
    args = sys.argv[1:]
    if "--self-test" in args:
        names = [re.compile(r"\bgeheimport\b")]
        assert findings("ein geheimport hier", names) == ["geheimport"]
        assert findings("Entscheidung des Nutzers vom 2026-01-01", []) == ["Entscheidung des Nutzers"]
        assert findings("Wunsch W17 umgesetzt", []) == ["Wunsch W17"]
        assert findings("Nutzer drücken Tasten", []) == []
        print("check_names: Selbsttest bestanden")
        return 0
    names = forbidden()
    if names is None:
        print("check_names: Namensliste aus fen-intern fehlt, nur Gesprächsbezüge geprüft")
    errors = []
    if args[:1] == ["--message"]:
        with open(args[1], encoding="utf-8") as handle:
            errors = ["Commit-Nachricht: " + f for f in findings(handle.read(), names)]
    else:
        out = subprocess.run(["git", "ls-files", "-co", "--exclude-standard"], cwd=ROOT,
                             capture_output=True, text=True, check=True).stdout
        for path in out.splitlines():
            full = os.path.join(ROOT, path)
            if path == SELF or not os.path.isfile(full) or path.startswith("assets/"):
                continue
            try:
                with open(full, encoding="utf-8") as handle:
                    text = handle.read()
            except UnicodeDecodeError:
                continue
            errors += ["%s: %s" % (path, f) for f in findings(text, names)]
    for error in errors:
        print("FEHLER: " + error)
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())
