#!/usr/bin/env python3
"""Erzeugt die Skript-Schnittstelle aus api/script_api.txt.

Schreibt src/script/script_api.f90 (bind(C)-Schnittstellen) und scripts/engine_c.lua (C-Deklarationen für
die LuaJIT-FFI), nur bei geändertem Inhalt. Beide Dateien sind erzeugt und nicht eingecheckt (.gitignore); vor
fpm ist dieses Werkzeug aufzurufen. Ein Name darf in der Beschreibung nur einmal stehen (Fehler mit beiden
Zeilennummern).

    tools/gen_script_api.py                    erzeugt beide Dateien
    tools/gen_script_api.py --names            nur die C-Namen der Funktionen
    tools/gen_script_api.py --check <Datei>    liest eine andere Beschreibung und schreibt nichts
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SOURCE = ROOT / "api" / "script_api.txt"

# Typ der Beschreibung -> (C-Typ, Fortran-Deklaration als Argument, Fortran-Deklaration als Ergebnis)
TYPES = {
    "void": ("void", None, None),
    "int64": ("int64_t", "integer(c_int64_t), value, intent(in)", "integer(c_int64_t)"),
    "bytes*": ("unsigned char *", "type(c_ptr), value, intent(in)", "type(c_ptr)"),
    "int": ("int", "integer(c_int), value, intent(in)", "integer(c_int)"),
    "double": ("double", "real(c_double), value, intent(in)", "real(c_double)"),
    "float": ("float", "real(c_float), value, intent(in)", "real(c_float)"),
    "bool": ("bool", "logical(c_bool), value, intent(in)", "logical(c_bool)"),
    "string": ("const char *", "type(c_ptr), value, intent(in)", "type(c_ptr)"),
    "float*": ("float *", None, "type(c_ptr)"),
    "double*": ("double *", None, "type(c_ptr)"),
    "int*": ("int *", None, "type(c_ptr)"),
}


def parse(text=None, label=None):
    functions = []
    seen = {}
    label = label or SOURCE.name
    if text is None:
        text = SOURCE.read_text(encoding="utf-8")
    for number, line in enumerate(text.splitlines(), start=1):
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        signature, _, doc = line.partition("##")
        match = re.fullmatch(r"(\S+)\s+(\w+)\((.*)\)", signature.strip())
        if not match:
            sys.exit(f"{label}:{number}: Zeile nicht verstanden")
        returns, name, argument_text = match.groups()
        arguments = []
        for part in filter(None, (a.strip() for a in argument_text.split(","))):
            kind, _, argument = part.rpartition(" ")
            arguments.append((kind.strip(), argument))
        for kind in [returns] + [a[0] for a in arguments]:
            if kind not in TYPES:
                sys.exit(f"{label}:{number}: unbekannter Typ {kind}")
        if TYPES[returns][2] is None and returns != "void":
            sys.exit(f"{label}:{number}: {returns} ist als Rückgabe nicht erlaubt")
        if any(TYPES[kind][1] is None for kind, _ in arguments):
            sys.exit(f"{label}:{number}: Argumenttyp nicht erlaubt")
        if name in seen:
            sys.exit(f"{label}:{number}: {name} ist schon in Zeile {seen[name]} beschrieben (jeder Name nur einmal)")
        seen[name] = number
        functions.append((returns, name, arguments, doc.strip()))
    return functions


def fortran(functions):
    out = [
        "! Erzeugt von tools/gen_script_api.py aus api/script_api.txt; nicht von Hand ändern.",
        "! Die bind(C)-Schnittstellen, die Skripte über die LuaJIT-FFI aufrufen. Sie reichen an die Prozeduren",
        "! api_<name> in den Modulen api_* der Engine weiter (zusammengeführt in engine_state) und lösen keine Lua-Fehler aus.",
        "module script_api",
        "    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_double, c_int, c_int64_t, c_ptr",
        "    use :: c_strings, only: c_string",
        "    use :: engine_state",
        "    implicit none",
        "    private",
        "",
        "    public :: script_api_keep",
        "    ! Ausdrücklich öffentlich: Manche gfortran-Fassungen (etwa die von Arch Linux) exportieren private",
        "    ! bind(C)-Prozeduren nicht, und die FFI fände sie dann nicht.",
    ]
    out += [f"    public :: engine_{name}" for _, name, _, _ in functions]
    out += [
        "",
        "contains",
        "",
        "    ! Tut nichts. Das Hauptprogramm ruft sie auf, damit der Linker dieses Modul in das Programm aufnimmt;",
        "    ! sonst fehlten die Funktionen, weil sie nur zur Laufzeit über ihren Namen gesucht werden.",
        "    subroutine script_api_keep()",
        "    end subroutine script_api_keep",
    ]
    for returns, name, arguments, doc in functions:
        names = ", ".join(argument for _, argument in arguments)
        call_arguments = ", ".join(f"c_string({argument})" if kind == "string" else argument for kind, argument in arguments)
        out.append("")
        out.append(f"    ! {doc}")
        if returns == "void":
            out.append(f'    subroutine engine_{name}({names}) bind(C, name="engine_{name}")')
        else:
            out.append(f'    function engine_{name}({names}) bind(C, name="engine_{name}") result(value)')
        for kind, argument in arguments:
            out.append(f"        {TYPES[kind][1]} :: {argument}")
        if returns == "void":
            out.append("")
            out.append(f"        call api_{name}({call_arguments})")
            out.append(f"    end subroutine engine_{name}")
        else:
            out.append(f"        {TYPES[returns][2]} :: value")
            out.append("")
            out.append(f"        value = api_{name}({call_arguments})")
            out.append(f"    end function engine_{name}")
    out += ["", "end module script_api", ""]
    return "\n".join(out)


def lua(functions):
    out = [
        "-- Erzeugt von tools/gen_script_api.py aus api/script_api.txt; nicht von Hand ändern.",
        "-- C-Deklarationen der Skript-API für die LuaJIT-FFI.",
        'local ffi = require("ffi")',
        "",
        "ffi.cdef[[",
    ]
    for returns, name, arguments, doc in functions:
        parameters = ", ".join(f"{TYPES[kind][0]}{'' if TYPES[kind][0].endswith('*') else ' '}{argument}"
                               for kind, argument in arguments) or "void"
        c_return = TYPES[returns][0]
        out.append(f"// {doc}")
        out.append(f"{c_return}{'' if c_return.endswith('*') else ' '}engine_{name}({parameters});")
    out += ["]]", "", "return ffi.C", ""]
    return "\n".join(out)


if "--check" in sys.argv:
    other = Path(sys.argv[sys.argv.index("--check") + 1])
    print(f"{other.name}: {len(parse(other.read_text(encoding='utf-8'), other.name))} Funktionen")
    sys.exit(0)
functions = parse()
if "--names" in sys.argv:
    print("\n".join(f"engine_{name}" for _, name, _, _ in functions))
else:
    # Geschrieben wird nur bei geändertem Inhalt: Eine neuere Datei ohne Änderung ließe fpm alle Programme und Tests
    # neu binden.
    written = []
    for path, text in [(ROOT / "src" / "script" / "script_api.f90", fortran(functions)),
                       (ROOT / "scripts" / "engine_c.lua", lua(functions))]:
        if not path.exists() or path.read_text(encoding="utf-8") != text:
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8")
            written.append(path.name)
    print(f"Skript-API: {len(functions)} Funktionen, " + (f"neu geschrieben: {', '.join(written)}" if written else "erzeugte Dateien unverändert"))
