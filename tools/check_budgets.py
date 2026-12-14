#!/usr/bin/env python3
"""Prüft die Budgets aus tools/budgets.txt gegen den Baum (und, falls vorhanden, gegen die Zeiten des letzten Laufs).

  tools/check_budgets.py            prüft; Rückgabe 1 bei einer Überschreitung oder einer nicht zugeordneten Datei
  tools/check_budgets.py --times F  prüft zusätzlich die Zeiten aus F (Gruppe<TAB>Stufe<TAB>Sekunden)
  tools/check_budgets.py --lower    senkt bei „ratchet on“ zu hohe Grenzen (nur voller Lauf und Tageslauf)
  tools/check_budgets.py --raised   nennt Budgets, die gegenüber HEAD angehoben sind (für den Commit-Hook)
  tools/check_budgets.py --self-test

Die Regeln stehen im Kopf von tools/budgets.txt und in docs/intern/budgets.md.
"""
import argparse
import fnmatch
import os
import re
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BUDGETS = os.path.join(ROOT, "tools", "budgets.txt")
ENGINE_MIN_BYTES = 200 * 1024
SCREENPLAY_RE = re.compile(r"scripts/test_\w+\.fnl")
TEST_OPTION_RE = re.compile(r"""case\s*\(\s*["']--[\w-]*test[\w-]*["']""", re.I)
ENV_RE = re.compile(r"""["']((?:FEN|ENGINE)_[A-Z0-9_]+)["']""")
REQUIRED = ("test_ratio", "groups_full", "group_seconds", "scripts_per_group", "unit_tests", "full_seconds",
            "groups_daily", "daily_seconds", "variant_groups", "reference_kb", "assets_kb", "topic_files", "topic_kb",
            "claude_top_bytes", "claude_dir_bytes", "python_tools", "examples_kb", "tool_kb")
VARIABLE_SCREENPLAY_RE = re.compile(r"scripts/[\w/]*test[^\s\"']*\$")
TOOL_CALL_RE = re.compile(r"tools/[\w./-]+")


def parse(text):
    limits, areas, classes, ratchet = {}, [], [], "off"
    envs, reserves = [], {}
    for number, raw in enumerate(text.splitlines(), 1):
        line = raw.split("#", 1)[0].strip()
        if not line:
            continue
        parts = line.split()
        if parts[0] == "limit" and (len(parts) == 3 or (len(parts) == 5 and parts[3] == "reserve")):
            limits[parts[1]] = float(parts[2])
            reserves[parts[1]] = float(parts[4]) if len(parts) == 5 else 0.0
        elif parts[0] == "area" and len(parts) == 2:
            areas.append(parts[1])
        elif parts[0] == "class" and len(parts) == 3:
            classes.append((parts[1], parts[2]))
        elif parts[0] == "env" and len(parts) >= 3:
            envs.append(parts[1])
        elif parts[0] == "ratchet" and len(parts) == 2 and parts[1] in ("on", "off"):
            ratchet = parts[1]
        else:
            raise ValueError("budgets.txt:%d: Zeile nicht lesbar: %s" % (number, raw))
    ENVS[:] = envs
    RESERVES.clear()
    RESERVES.update(reserves)
    return limits, areas, classes, ratchet


def structure(text):
    """Alles außer den Grenzen: Zuordnung, Gebiete, Umgebungsvariablen, Sperrklinke (Änderung = Budgetänderung)."""
    kept = []
    for raw in text.splitlines():
        line = raw.split("#", 1)[0].strip()
        if line and not line.startswith("limit "):
            kept.append(" ".join(line.split()))
    return kept


def files():
    out = subprocess.run(["git", "ls-files", "-co", "--exclude-standard"], cwd=ROOT,
                         capture_output=True, text=True, check=True).stdout
    return [path for path in out.splitlines() if os.path.isfile(os.path.join(ROOT, path))]


def classify(classes, path):
    for kind, pattern in classes:
        if fnmatch.fnmatchcase(path, pattern):
            return kind
    return None


def size(path):
    return os.path.getsize(os.path.join(ROOT, path))


def header(path, key):
    values = []
    with open(os.path.join(ROOT, path), encoding="utf-8", errors="replace") as handle:
        for line in handle:
            stripped = line.strip()
            if not stripped.startswith(("#", "!")):
                if stripped:
                    break
                continue
            body = stripped.lstrip("#!").strip()
            if body.lower().startswith(key.lower() + ":"):
                values.append(body.split(":", 1)[1].strip())
    return values


def stage_of(path):
    """Die eine Stelle, die die Stufe einer Gruppe liest: daily oder full (Kopfzeile „# Stufen:“ vor dem Code)."""
    return "daily" if "täglich" in " ".join(header(path, "Stufen")).lower() else "full"


def measure(paths, classes, areas):
    errors, values = [], {}
    by_class = {}
    for path in paths:
        kind = classify(classes, path)
        if kind is None:
            errors.append("%s: keiner Klasse zugeordnet (tools/budgets.txt, Abschnitt Zuordnung)" % path)
            continue
        by_class.setdefault(kind, []).append(path)
    # Werkzeuge, die eine Gruppe aufruft, sind Prüfcode.
    called = set()
    for group in [p for p in paths if fnmatch.fnmatchcase(p, "tools/check/*.sh")]:
        with open(os.path.join(ROOT, group), encoding="utf-8", errors="replace") as handle:
            called.update(TOOL_CALL_RE.findall(handle.read()))
    for path in list(by_class.get("tool", [])):
        if path in called:
            by_class["tool"].remove(path)
            by_class.setdefault("test", []).append(path)
    values["tool_kb"] = sum(size(p) for p in by_class.get("tool", [])) / 1024
    values["examples_kb"] = sum(size(p) for p in by_class.get("example", [])) / 1024
    engine_bytes = sum(size(p) for p in by_class.get("engine", []))
    test_bytes = sum(size(p) for p in by_class.get("test", []) if not p.startswith("test/reference/"))
    for path in by_class.get("engine", []):
        if not path.endswith((".f90", ".fnl", ".lua")):
            continue
        with open(os.path.join(ROOT, path), encoding="utf-8", errors="replace") as handle:
            for name in sorted(set(ENV_RE.findall(handle.read()))):
                if name not in ENVS:
                    errors.append("%s liest %s: nicht in der Liste env von tools/budgets.txt (Prüfschalter gehören "
                                  "nicht in die Engine)" % (path, name))
    values["test_ratio"] = (test_bytes / engine_bytes) if engine_bytes >= ENGINE_MIN_BYTES else 0.0

    groups = [p for p in paths if fnmatch.fnmatchcase(p, "tools/check/*.sh") and p != "tools/check/lib.sh"]
    full, daily, variants = 0, 0, 0
    for group in groups:
        if stage_of(group) == "daily":
            daily += 1
        else:
            full += 1
        if header(group, "Variants"):
            variants += 1
        area = header(group, "Area")
        if len(area) != 1 or area[0] not in areas:
            errors.append("%s: braucht genau eine Kopfzeile „# Area:“ aus der Liste in tools/budgets.txt" % group)
        with open(os.path.join(ROOT, group), encoding="utf-8", errors="replace") as handle:
            text = handle.read()
        screenplays = set(SCREENPLAY_RE.findall(text))
        if VARIABLE_SCREENPLAY_RE.search(text):
            errors.append("%s: Drehbuch über eine Variable genannt; Drehbücher stehen wörtlich in der Gruppe" % group)
        if len(screenplays) > LIMITS["scripts_per_group"]:
            errors.append("%s: %d Drehbücher, erlaubt %d" % (group, len(screenplays), LIMITS["scripts_per_group"]))
    unit_tests = [p for p in paths if fnmatch.fnmatchcase(p, "test/*.f90")]
    for test in unit_tests:
        area = header(test, "Area")
        if len(area) != 1 or area[0] not in areas:
            errors.append("%s: braucht genau eine Kopfzeile „! Area:“ aus der Liste in tools/budgets.txt" % test)
    values["groups_full"] = full
    values["groups_daily"] = daily
    values["variant_groups"] = variants
    values["unit_tests"] = len(unit_tests)
    values["reference_kb"] = sum(size(p) for p in paths if p.startswith("test/reference/")) / 1024
    values["assets_kb"] = sum(size(p) for p in paths if p.startswith("assets/")) / 1024
    topics = [p for p in paths if fnmatch.fnmatchcase(p, "docs/intern/*.md")]
    values["topic_files"] = len(topics)
    values["topic_kb"] = sum(size(p) for p in topics) / 1024
    values["claude_top_bytes"] = size("CLAUDE.md") if "CLAUDE.md" in paths else 0
    nested = [size(p) for p in paths if p.endswith("/CLAUDE.md")]
    values["claude_dir_bytes"] = max(nested) if nested else 0
    values["python_tools"] = len([p for p in paths if p.startswith("tools/") and p.endswith(".py")])

    if os.path.exists(os.path.join(ROOT, "app", "main.f90")):
        with open(os.path.join(ROOT, "app", "main.f90"), encoding="utf-8") as handle:
            for match in TEST_OPTION_RE.finditer(handle.read()):
                errors.append("app/main.f90: Option nur für Prüfungen (%s); Prüfungen laufen über Skripte und den "
                              "Befehlskanal" % match.group(0))
    return values, errors


def times(path):
    group_max, full_sum, daily_sum, worst = 0.0, 0.0, 0.0, ""
    with open(path, encoding="utf-8") as handle:
        for line in handle:
            parts = line.rstrip("\n").split("\t")
            if len(parts) != 3:
                continue
            group, stage, seconds = parts[0], parts[1], float(parts[2])
            if stage == "daily":
                daily_sum += seconds
            else:
                full_sum += seconds
            if seconds > group_max:
                group_max, worst = seconds, group
    return {"group_seconds": group_max, "full_seconds": full_sum, "daily_seconds": daily_sum}, worst


def raised():
    head = subprocess.run(["git", "show", "HEAD:tools/budgets.txt"], cwd=ROOT, capture_output=True, text=True)
    if head.returncode != 0:
        return []
    old, _, _, _ = parse(head.stdout)
    old_reserves = dict(RESERVES)
    with open(BUDGETS, encoding="utf-8") as handle:
        new, _, _, _ = parse(handle.read())
    with open(BUDGETS, encoding="utf-8") as handle:
        current = handle.read()
    found = ["%s %g -> %g" % (name, old[name], new[name]) for name in sorted(new)
             if name in old and new[name] > old[name]]
    found += ["%s neu (%g)" % (name, new[name]) for name in sorted(new) if name not in old]
    found += ["%s entfernt (war %g)" % (name, old[name]) for name in sorted(old) if name not in new]
    found += ["%s.reserve %g -> %g" % (name, old_reserves.get(name, 0.0), RESERVES[name]) for name in sorted(RESERVES)
              if RESERVES[name] > old_reserves.get(name, 0.0)]
    if structure(head.stdout) != structure(current):
        found.append("structure geändert (Zuordnung, Gebiete, Umgebungsvariablen oder Sperrklinke)")
    return found


def lower(values):
    """Sperrklinke: Budgets über 125 % des Ist-Werts plus Vorrat auf Ist + 10 % plus Vorrat senken (Vorrat: „reserve“
    der Zeile, sonst 0); liefert die Änderungen."""
    with open(BUDGETS, encoding="utf-8") as handle:
        lines = handle.read().splitlines(keepends=True)
    changes = []
    for index, line in enumerate(lines):
        parts = line.split("#", 1)[0].split()
        if len(parts) in (3, 5) and parts[0] == "limit" and parts[1] in values and not parts[1].endswith("_seconds"):
            limit, actual, reserve = float(parts[2]), values[parts[1]], RESERVES.get(parts[1], 0.0)
            if actual > 0 and limit > 1.25 * actual + reserve:
                new = actual * 1.1 + reserve
                text = ("%.2f" % new) if limit < 10 else str(int(new + 0.999))
                lines[index] = line.replace(parts[2], text, 1)
                changes.append("%s %s -> %s" % (parts[1], parts[2], text))
    if changes:
        with open(BUDGETS, "w", encoding="utf-8") as handle:
            handle.writelines(lines)
    return changes


def self_test():
    limits, areas, classes, ratchet = parse("limit a 3\narea core\nclass test test/*\nratchet on\n")
    assert limits == {"a": 3.0} and areas == ["core"] and classes == [("test", "test/*")] and ratchet == "on"
    assert classify([("test", "test/*"), ("engine", "src/*")], "src/core/x.f90") == "engine"
    assert classify([("test", "test/*")], "README.md") is None
    try:
        parse("limit a\n")
        raise AssertionError("kaputte Zeile angenommen")
    except ValueError:
        pass
    limits, _, _, _ = parse("limit a 60 reserve 29\nlimit b 3\n")
    assert limits == {"a": 60.0, "b": 3.0} and RESERVES == {"a": 29.0, "b": 0.0}
    for bad in ("limit a 3 reserve\n", "limit a 3 spare 2\n"):
        try:
            parse(bad)
            raise AssertionError("kaputte Zeile angenommen: " + bad)
        except ValueError:
            pass
    assert structure("limit a 1\narea x\n") == structure("limit a 2\narea x  # c\n")
    assert structure("area x\n") != structure("area y\n")
    assert ENV_RE.findall('call get_environment_variable("FEN_LISTEN", v)') == ["FEN_LISTEN"]
    assert ENV_RE.findall("call get_environment_variable('FEN_FAKE', v)") == ["FEN_FAKE"]
    assert VARIABLE_SCREENPLAY_RE.search('run scripts/test_$s.fnl') and not VARIABLE_SCREENPLAY_RE.search('scripts/test_a.fnl')
    assert TEST_OPTION_RE.search('case ("--reload-test")') and not TEST_OPTION_RE.search('case ("--listen")')
    global BUDGETS
    kept, BUDGETS = BUDGETS, os.path.join(ROOT, "build", "tmp", "check_budgets_self_test.txt")
    try:
        os.makedirs(os.path.dirname(BUDGETS), exist_ok=True)
        with open(BUDGETS, "w", encoding="utf-8") as handle:
            handle.write("limit a 100 reserve 29  # x\nlimit b 64 reserve 29\nlimit c 20\nlimit d_seconds 9\n")
        with open(BUDGETS, encoding="utf-8") as handle:
            parse(handle.read())
        changes = lower({"a": 28, "b": 28, "c": 10, "d_seconds": 1})
        assert changes == ["a 100 -> 60", "c 20 -> 11"], changes
        with open(BUDGETS, encoding="utf-8") as handle:
            assert handle.read().startswith("limit a 60 reserve 29  # x\n")
    finally:
        os.remove(BUDGETS)
        BUDGETS = kept
    print("check_budgets: Selbsttest bestanden")


def main():
    global LIMITS
    parser = argparse.ArgumentParser()
    parser.add_argument("--times")
    parser.add_argument("--raised", action="store_true")
    parser.add_argument("--lower", action="store_true")
    parser.add_argument("--self-test", action="store_true")
    parser.add_argument("--stage-of")
    args = parser.parse_args()
    if args.self_test:
        self_test()
        return 0
    if args.stage_of:
        print(stage_of(os.path.relpath(os.path.abspath(args.stage_of), ROOT)))
        return 0
    if args.raised:
        for line in raised():
            print(line)
        return 0
    with open(BUDGETS, encoding="utf-8") as handle:
        LIMITS, areas, classes, ratchet = parse(handle.read())
    missing = [name for name in REQUIRED if name not in LIMITS]
    if missing:
        for name in missing:
            print("FEHLER: Budget %s fehlt in tools/budgets.txt (jedes Budget ist Pflicht)" % name)
        return 1
    values, errors = measure(files(), classes, areas)
    if args.times:
        timed, worst = times(args.times)
        values.update(timed)
        if timed["group_seconds"] > LIMITS["group_seconds"]:
            errors.append("Gruppe %s braucht %.0f s, erlaubt %.0f s: teilen oder kürzen"
                          % (worst, timed["group_seconds"], LIMITS["group_seconds"]))
    for name, limit in sorted(LIMITS.items()):
        if name in values and name != "group_seconds" and values[name] > limit:
            errors.append("Budget %s: %g über der Grenze %g" % (name, values[name], limit))
    if ratchet == "on" and args.lower and not errors:
        for change in lower(values):
            print("Budget gesenkt (Sperrklinke): %s – Änderung an tools/budgets.txt gehört in den Commit" % change)
    for name in sorted(LIMITS):
        if name in values:
            print("budget %-18s %10.2f von %g" % (name, values[name], LIMITS[name]))
    for error in errors:
        print("FEHLER: " + error)
    return 1 if errors else 0


LIMITS = {}
RESERVES = {}
ENVS = []

if __name__ == "__main__":
    sys.exit(main())
