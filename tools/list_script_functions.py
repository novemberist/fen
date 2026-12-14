#!/usr/bin/env python3
# Liest die öffentlichen Skript-Funktionen mit Argumenten, Beschreibung und Quelle aus scripts/*.fnl und
# api/script_api.txt.
#   tools/list_script_functions.py --table PFAD  schreibt die Datentabelle für den Editor (Lua, gibt einen Text
#                                               zurück; build.sh legt sie unter build/editor/ an, nicht eingecheckt);
#                                               aus ihr lesen Hilfe → Skript-Funktionen sowie Hinweis und
#                                               Vervollständigung des Skripteditors
#   tools/list_script_functions.py --self-test  prüft den eigenen Fennel-Leser ohne Fennel und Engine
# Nur Standardbibliothek; der Leser führt nichts aus. Unbekannte Exportformen sind Fehler mit Datei und Zeile.
import argparse
from dataclasses import dataclass
from pathlib import Path
import re
import sys
import tempfile

sys.dont_write_bytecode = True
from fennel_forms import Form, SourceError, atom, fail, head, read_forms, show, walk

ROOT = Path(__file__).resolve().parent.parent


def pairs(form, path):
    if form.kind != '{':
        fail(path, form, 'Auslieferung ist keine Tabelle')
    children, result, index = form.value, [], 0
    while index < len(children):
        key = children[index]
        if atom(key) == ':':
            index += 1
            if index == len(children) or not atom(children[index]):
                fail(path, key, 'Kurzform : erwartet einen Namen')
            value = children[index]
            name = atom(value)
        else:
            name = atom(key)
            if name and name.startswith(':'):
                name = name[1:]
            elif key.kind == 'string':
                name = key.value
            else:
                fail(path, key, 'Tabellenschlüssel nicht verstanden')
            index += 1
            if index == len(children):
                fail(path, key, f'Tabellenwert für {name} fehlt')
            value = children[index]
        if any(previous == name for previous, _ in result):
            fail(path, key, f'doppelter Tabellenname {name}')
        result.append((name, value))
        index += 1
    return result


@dataclass
class Function:
    args: str
    doc: str
    path: str
    line: int
    kind: str = 'Funktion'


@dataclass
class ModuleRef:
    name: str


@dataclass
class ExportTable:
    module: str
    form: Form


# Daten tragen keine Aufrufsignatur; abstrakte Typen haben keinen brauchbaren Konstruktor.
DATA = object()


def signature(form, path):
    if form.kind != '[':
        fail(path, form, 'Argumentliste nicht verstanden (erwartet [...])')
    for item in form.value:
        if item.kind == '(':
            if len(item.value) != 2 or not all(atom(x) for x in item.value):
                fail(path, item, 'typisiertes Argument erwartet (Name Typ)')
        elif not atom(item) and item.kind not in ('[', '{'):
            fail(path, item, 'Argument nicht verstanden')
    return show(form)


class Catalogue:
    def __init__(self, root=ROOT):
        self.root = root
        self.forms, self.bindings, self.methods, self.cache = {}, {}, {}, {}
        self.resolving = set()
        self.origins = {}
        self.api = {}
        # Docstring einer früheren (set name (fn …)), wenn die spätere keinen hat; nach id der späteren Form.
        self.inherited = {}
        self.buffer_signatures = {}
        for number, line in enumerate((root / 'api/script_api.txt').read_text(encoding='utf-8').splitlines(), 1):
            if not line.strip() or line.lstrip().startswith('#'):
                continue
            sig, _, doc = line.partition('##')
            match = re.fullmatch(r'\s*(\S+)\s+(\w+)\((.*?)\)\s*', sig)
            if not match:
                raise SourceError(f'api/script_api.txt:{number}: Signatur nicht verstanden')
            returns, name, args = match.groups()
            if returns not in ('void', 'int', 'int64', 'float', 'double', 'bool', 'string', 'float*', 'double*', 'int*', 'bytes*'):
                raise SourceError(f'api/script_api.txt:{number}: Rückgabetyp nicht verstanden: {returns}')
            names = []
            for arg in filter(None, (x.strip() for x in args.split(','))):
                parsed = re.fullmatch(r'(?:int|int64|bytes\*|float|double|bool|string)\s+(\w+)', arg)
                if not parsed:
                    raise SourceError(f'api/script_api.txt:{number}: Argument nicht verstanden: {arg}')
                names.append(parsed[1])
            if name in self.api:
                raise SourceError(f'api/script_api.txt:{number}: doppelter Name {name}')
            self.api[name] = Function('[' + ' '.join(names) + ']', doc.strip(), 'api/script_api.txt', number)
            if returns in ('float*', 'double*', 'int*'):
                c_types = {'int': 'int', 'int64': 'int64_t', 'bytes*': 'uint8_t *',
                           'float': 'float', 'double': 'double', 'bool': 'bool', 'string': 'const char *'}
                parameters = [c_types[arg.strip().split()[0]] for arg in args.split(',') if arg.strip()]
                self.buffer_signatures[name] = 'void (*)(' + (', '.join(parameters) or 'void') + ')'
        for path in sorted((root / 'scripts').glob('*.fnl')):
            if path.stem in ('world', 'game'):
                continue
            if not path.name.startswith(('test_', 'play_', 'bench_')):
                self.load(path)

    def load(self, path):
        module = path.stem
        label = f'scripts/{path.name}'
        forms = read_forms(path.read_text(encoding='utf-8'), label)
        self.forms[module] = forms
        bindings, methods = {}, {}
        variables = set()
        for form in forms:
            op = head(form)
            if op in ('fn', 'generic', 'struct', 'mutable-struct', 'abstract', 'component'):
                if len(form.value) < 2 or not atom(form.value[1]):
                    fail(label, form, f'{op}: Name nicht verstanden')
                bindings[atom(form.value[1])] = form
            elif op in ('local', 'var'):
                if len(form.value) != 3:
                    fail(label, form, 'Bindung nicht verstanden')
                name, value = form.value[1:]
                if atom(name):
                    bindings[atom(name)] = value
                    if op == 'var':
                        variables.add(atom(name))
                elif name.kind == '{':
                    ref = value
                    for key, local in pairs(name, label):
                        if not atom(local):
                            fail(label, local, 'Importname nicht verstanden')
                        bindings[atom(local)] = (ref, key, local)
                # Mehrfachwerte und andere Destrukturierungen sind Daten; bei einem Export werden sie geprüft.
            elif op == 'import-macros':
                continue
            elif op == 'set' and len(form.value) == 3 and atom(form.value[1]) in variables \
                    and head(form.value[2]) == 'fn':
                # (var name nil) mit späterem (set name (fn …)) auf oberster Ebene: Es gilt die letzte Funktion
                # (ihre Argumente); hat sie keinen Docstring, bleibt der der früheren.
                name = atom(form.value[1])
                previous = bindings.get(name)
                if isinstance(previous, Form) and head(previous) == 'fn' and not self.fn_doc(form.value[2]):
                    self.inherited[id(form.value[2])] = self.fn_doc(previous) or self.inherited.get(id(previous), '')
                bindings[name] = form.value[2]
            if op == 'method':
                if len(form.value) < 3 or not atom(form.value[1]):
                    fail(label, form, 'Methode nicht verstanden')
                signature(form.value[2], label)
                methods.setdefault(atom(form.value[1]), []).append(form)
        self.bindings[module], self.methods[module] = bindings, methods

    def require(self, form, path):
        if len(form.value) != 2:
            fail(path, form, 'require erwartet einen festen Modulnamen')
        name = form.value[1]
        if name.kind == 'string':
            return ModuleRef(name.value)
        if atom(name) and atom(name).startswith(':'):
            return ModuleRef(atom(name)[1:])
        fail(path, name, 'dynamischer Modulname nicht verstanden')

    @staticmethod
    def fn_doc(form):
        """Der Docstring einer (fn [args] "Text" …) oder (fn name [args] "Text" …), sonst ''."""
        at = 1 if len(form.value) > 1 and form.value[1].kind == '[' else 2
        rest = form.value[at + 1:]
        return rest[0].value if len(rest) > 1 and rest[0].kind == 'string' else ''

    def function(self, module, form):
        path = f'scripts/{module}.fnl'
        op = head(form)
        if len(form.value) < 2:
            fail(path, form, f'{op}: Argumentliste fehlt')
        at = 1 if form.value[1].kind == '[' else 2
        if len(form.value) <= at:
            fail(path, form, f'{op}: Argumentliste fehlt')
        args = signature(form.value[at], path)
        doc = self.fn_doc(form)
        if not doc:
            doc = self.inherited.get(id(form), '')
        if op == 'generic' and not doc:
            # Methoden derselben Schicht beschreiben auch importierte generische Funktionen.
            name = atom(form.value[1])
            found = self.methods[module].get(name, [])
            descriptions = [self.function(module, f).doc for f in found]
            doc = next((x for x in descriptions if x), '')
        return Function(args, doc, path, form.line, 'generisch' if op == 'generic' else 'Funktion')

    def resolve(self, module, form, seen=()):
        path = f'scripts/{module}.fnl'
        if isinstance(form, tuple):
            expression, key, where = form
            ref = self.resolve(module, expression, seen)
            if not isinstance(ref, ModuleRef):
                fail(path, where, 'Importtabelle nicht als Modul aufgelöst')
            return self.member(ref, key, path, where)
        op = head(form)
        if op in ('fn', 'generic', 'method'):
            return self.function(module, form)
        if op in ('struct', 'mutable-struct'):
            # Ein Text nach den Feldern ist die Beschreibung (types-macros nimmt ihn an und lässt ihn fallen).
            described = form.value[-1].kind == 'string'
            doc = form.value[-1].value if described else ''
            args = signature(form.value[-2] if described else form.value[-1], path)
            return Function(args, doc, path, form.line, 'Konstruktor')
        if op == 'abstract':
            return DATA
        if op == 'component':
            # Spielkomponente (Makro component): ein Konstruktor wie mutable-struct, Felder je Angabe [name :art …]
            # in ihrer Folge, vorn entity.
            names = ['entity'] + [atom(spec.value[0]) for spec in form.value[2:]
                                  if spec.kind == '[' and spec.value and atom(spec.value[0])]
            # Die Beschreibung der Komponente: der Text nach Name und freiwilligem Obertyp.
            rest = form.value[2:]
            if rest and atom(rest[0]) and not atom(rest[0]).startswith(':'):
                rest = rest[1:]
            doc = rest[0].value if rest and rest[0].kind == 'string' else ''
            return Function('[' + ' '.join(names) + ']', doc, path, form.line, 'Konstruktor')
        if op == 'require':
            return self.require(form, path)
        if op == 'fixed-result' and len(form.value) == 4:
            factory = self.resolve(module, Form('atom', op, form.line), seen)
            if isinstance(factory, ModuleRef) and factory.name == 'engine_buffers':
                # Der Leser behält Argumente und Bedeutung der nativen Abfrage bei.
                name = atom(form.value[1])
                sig = form.value[2]
                native = self.resolve(module, form.value[3], seen)
                key = name[1:] if name and name.startswith(':') else None
                if (key not in self.buffer_signatures or sig.kind != 'string'
                        or sig.value != self.buffer_signatures[key] or native != self.api[key]):
                    fail(path, form, 'Ergebnispuffer: Name, Zeigerrückgabe oder void-Signatur passt nicht zur API')
                return native
        if op == '.' and len(form.value) == 3:
            base = self.resolve(module, form.value[1], seen)
            key = show(form.value[2]).lstrip(':')
            if isinstance(base, ModuleRef):
                return self.member(base, key, path, form)
            return DATA
        if form.kind == 'atom':
            name = atom(form)
            if name in seen:
                fail(path, form, f'zyklischer Alias {name}')
            if name in self.bindings[module]:
                result = self.resolve(module, self.bindings[module][name], seen + (name,))
                if isinstance(result, Function) and name in self.methods[module]:
                    docs = [self.function(module, f).doc for f in self.methods[module][name]]
                    doc = next((x for x in docs if x), '')
                    if doc:
                        return Function(result.args, doc, path, self.methods[module][name][0].line, result.kind)
                return result
            if '.' in name:
                base, key = name.split('.', 1)
                if base in self.bindings[module]:
                    ref = self.resolve(module, self.bindings[module][base], seen)
                    if isinstance(ref, ModuleRef):
                        return self.member(ref, key, path, form)
                    return DATA
            if name in ('nil', 'true', 'false') or name.startswith(':') or re.fullmatch(r'-?(?:\d.*|0x[\da-fA-F]+)', name):
                return DATA
            if name.startswith('_G.'):
                return DATA
            fail(path, form, f'Exportname {name} nicht aufgelöst')
        if form.kind == '{':
            return ExportTable(module, form)
        if form.kind in ('string', '['):
            return DATA
        # Lokale Aufrufe/let/or erzeugen Daten oder Zeiger. Funktionsfabriken dürfen nur explizit erkannt werden.
        if op in ('let', 'or', 'if', 'do', '+', '-', '*', '/', '%', 'not', 'and'):
            if any(head(x) == 'fn' for x in walk(form.value[1:])):
                fail(path, form, 'Funktionsfabrik im Export nicht verstanden')
            return DATA
        if op and op.startswith(('c.', 'ffi.', 'math.', 'string.', 'bit.')):
            return DATA
        if op and '.' in op and op.split('.', 1)[0] in self.bindings[module] \
                and not any(head(x) == 'fn' for x in walk(form.value[1:])):
            # Aufruf einer Funktion aus einem anderen Modul (etwa metrics.get): ein Wert.
            return DATA
        if op in self.bindings[module]:
            called = self.resolve(module, Form('atom', op, form.line), seen)
            if isinstance(called, Function) and called.kind == 'Konstruktor':
                return DATA
            if op == 'switch?':
                return DATA
        fail(path, form, f'Exportwert nicht verstanden: {show(form)}')

    def member(self, ref, key, path, form):
        if ref.name == 'engine_c':
            name = key.removeprefix('engine_')
            if name not in self.api:
                fail(path, form, f'C-Funktion {key} nicht beschrieben')
            return self.api[name]
        if ref.name not in self.forms:
            candidate = self.root / 'scripts' / f'{ref.name}.fnl'
            if candidate.is_file() and ref.name not in ('world', 'game'):
                self.load(candidate)
            else:
                fail(path, form, f'Modul {ref.name} für Export {key} nicht aufgelöst')
        exports = self.exports(ref.name)
        if key not in exports:
            fail(path, form, f'{ref.name} liefert {key} nicht aus')
        return exports[key][0]

    def exports(self, module):
        if module in self.resolving:
            raise SourceError(f'scripts/{module}.fnl:1: zyklische Auslieferung')
        if module in self.cache:
            return self.cache[module]
        self.resolving.add(module)
        path = f'scripts/{module}.fnl'
        forms = self.forms[module]
        result = {}
        self.cache[module] = result
        if module == 'engine':
            if not forms or atom(forms[-1]) != 'exports':
                fail(path, forms[-1], 'engine muss exports ausliefern')
            parts = self.bindings[module].get('parts')
            if parts is None or parts.kind != '[':
                raise SourceError(f'{path}:1: Liste parts nicht verstanden')
            for part in parts.value:
                name = atom(part)
                if not name or not name.startswith(':'):
                    fail(path, part, 'Teil nicht verstanden')
                for key, entry in self.exports(name[1:]).items():
                    if key in result:
                        fail(path, part, f'doppelter Engine-Export {key}')
                    result[key] = entry
                    self.origins[module, key] = self.origins[name[1:], key]
            table = self.bindings[module]['exports']
        elif module == 'things':
            if not forms or atom(forms[-1]) != 'things':
                fail(path, forms[-1], 'things muss things ausliefern')
            result.update(self.exports('engine'))
            for key in result:
                self.origins[module, key] = self.origins['engine', key]
            for form in walk(forms):
                if head(form) == 'pairs' and len(form.value) == 2 and form.value[1].kind == '{':
                    for key, value in pairs(form.value[1], path):
                        fn = self.resolve(module, value)
                        if not isinstance(fn, Function):
                            fail(path, value, 'lift erwartet eine Funktion')
                        args = fn.args
                        # Das erste Argument nimmt jetzt auch ein Thing.
                        args = re.sub(r'^\[\S+', '[thing', args)
                        result[key] = (Function(args, fn.doc, path, value.line, 'generisch'), value.line)
                        self.origins[module, key] = (path, value.line)
            table = None
        elif forms and forms[-1].kind == '{':
            table = forms[-1]
        elif forms and (head(forms[-1]) in ('fn', 'print', 'let') or forms[-1].kind == '['
                        or (atom(forms[-1]) and head(self.bindings[module].get(atom(forms[-1]))
                                                     if isinstance(self.bindings[module].get(atom(forms[-1])), Form)
                                                     else None) == 'require')):
            # Programme mit globalen Rückrufen, Datensammlungen, die Tabelle des Editors für Drehbücher (am Ende ein
            # let) und Programme, die ein anderes Modul weiterreichen, liefern keine eigene Modultabelle.
            table = None
        else:
            fail(path, forms[-1] if forms else Form('atom', '', 1), 'Auslieferung am Dateiende nicht verstanden')
        if table is not None:
            for key, value in pairs(table, path):
                result[key] = (self.resolve(module, value), value.line)
                self.origins[module, key] = (path, value.line)
        if module == 'engine':
            # Exporte, die engine.fnl im Rumpf eines let der obersten Ebene setzt: (set exports.x (fn …))
            # (set-mesh-rounding und Verwandte) oder (tset exports :x (fn …)) (view mit options); tiefer (in Funktionen,
            # Bedingungen) gilt nichts.
            for form in (x for top in forms if head(top) == 'let' for x in top.value[2:]):
                key = None
                if head(form) == 'set' and len(form.value) == 3 and atom(form.value[1]) \
                        and atom(form.value[1]).startswith('exports.') and head(form.value[2]) == 'fn':
                    key, value = atom(form.value[1]).split('.', 1)[1], form.value[2]
                elif head(form) == 'tset' and len(form.value) == 4 and atom(form.value[1]) == 'exports' \
                        and atom(form.value[2]) and atom(form.value[2]).startswith(':') and head(form.value[3]) == 'fn':
                    key, value = atom(form.value[2])[1:], form.value[3]
                if key:
                    result[key] = (self.resolve(module, value), form.line)
                    self.origins[module, key] = (path, form.line)
        if module in ('engine', 'things'):
            for form in forms:
                if head(form) == 'tset' and atom(form.value[1]) == 'exports' and form.value[2].kind == 'atom' \
                        and atom(form.value[2]).startswith(':'):
                    key = atom(form.value[2])[1:]
                    result[key] = (self.resolve(module, form.value[3]), form.line)
                    self.origins[module, key] = (path, form.line)
                elif head(form) == 'set' and atom(form.value[1]) and atom(form.value[1]).startswith('things.'):
                    key = atom(form.value[1]).split('.', 1)[1]
                    result[key] = (self.resolve(module, form.value[2]), form.line)
                    self.origins[module, key] = (path, form.line)
        for key, (_, line) in result.items():
            self.origins.setdefault((module, key), (path, line))
        self.resolving.remove(module)
        return result


def collect(catalogue):
    """Je öffentlich aufrufbarer Funktion (Name, Argumente, Modul, Quelle, ganze Beschreibung), Module alphabetisch,
    Namen darin alphabetisch."""
    table = []
    for module in sorted(list(catalogue.forms)):
        if module.endswith('-macros') or module.startswith(('test_', 'play_', 'bench_')):
            continue
        entries = catalogue.exports(module)
        mine = []
        expanded = dict(entries)
        for name, (value, line) in entries.items():
            if isinstance(value, ModuleRef) and value.name == 'engine_c':
                for key, fn in sorted(catalogue.api.items()):
                    expanded[name + '.engine_' + key] = (fn, line)
            elif isinstance(value, ModuleRef) and value.name == 'types':
                for key, (fn, _) in catalogue.exports('types').items():
                    if isinstance(fn, Function):
                        expanded[name + '.' + key] = (fn, line)
        def expand_table(prefix, table, seen=()):
            identity = id(table.form)
            if identity in seen:
                raise SourceError(f'scripts/{table.module}.fnl:{table.form.line}: zyklische Exporttabelle')
            for key, expression in pairs(table.form, f'scripts/{table.module}.fnl'):
                nested = catalogue.resolve(table.module, expression)
                full_name = prefix + '.' + key
                if isinstance(nested, Function):
                    expanded[full_name] = (nested, expression.line)
                    catalogue.origins[module, full_name] = (f'scripts/{table.module}.fnl', expression.line)
                elif isinstance(nested, ExportTable):
                    expand_table(full_name, nested, seen + (identity,))
        for name, (value, _) in entries.items():
            if isinstance(value, ExportTable):
                expand_table(name, value)
        for name, (value, line) in sorted(expanded.items()):
            if not isinstance(value, Function):
                continue
            # Bei einer dünnen Fennel-Hülle ohne Docstring gilt nur eine eindeutige C-Zielbeschreibung.
            doc = value.doc
            if not doc and value.kind != 'Konstruktor' and value.path.startswith('scripts/'):
                source_module = Path(value.path).stem
                definitions = [x for x in walk(catalogue.forms[source_module])
                               if head(x) in ('fn', 'method') and x.line == value.line]
                targets = {head(x)[2:] for definition in definitions for x in walk([definition])
                           if head(x) and head(x).startswith('c.engine_')}
                for definition in definitions:
                    for call in walk([definition]):
                        binding = catalogue.bindings[source_module].get(head(call))
                        if isinstance(binding, Form) and head(binding) == 'fixed-result' and len(binding.value) == 4:
                            getter = atom(binding.value[3])
                            if getter and getter.startswith('c.engine_'):
                                targets.add(getter[2:])
                if len(targets) == 1:
                    doc = catalogue.api[next(iter(targets)).removeprefix('engine_')].doc
            mine.append((module, name, value, doc, line))
        for _, name, fn, doc, line in mine:
            origin_name = 'raw' if name.startswith('raw.engine_') else 'types' if name.startswith('types.') else name
            source, line = catalogue.origins.get((module, origin_name), (f'scripts/{module}.fnl', line))
            full = ' '.join(doc.split()) if doc else ''
            if fn.kind != 'Funktion':
                full = fn.kind + (': ' + full if full else '')
            table.append((f'{module}.{name}', ' '.join(fn.args.split()), module, f'{source}:{line}', full))
    return table


def table_text(entries):
    """Datentabelle der Liste „Skript-Funktionen“ im Editor: eine Lua-Datei, die einen Text liefert, je Zeile Name,
    Argumente, Modul, Quelle und ganze Beschreibung durch Tabulator getrennt (ein Text statt einer Tabelle: Lua erlaubt höchstens 65.536 Konstanten je Funktion). Weggelassen werden Dubletten und Interna, die
    ein Skript nicht schreibt: `*.raw.*` (C-Namen), die Teile `engine_<gebiet>` (sie stehen in `engine`) und `things.x`,
    wenn es `engine.x` gibt (things übernimmt alle Engine-Funktionen). Andere Module bleiben: Anwendungen benutzen die
    Widget- und Editor-Schichten (ui_widgets_*, editor_*) selbst."""
    names = {entry[0] for entry in entries}
    lines = []
    for name, args, module, source, description in entries:
        if '.raw.' in name or (module.startswith('engine_') and module != 'engine_c'):
            continue
        if module == 'things' and 'engine.' + name.split('.', 1)[1] in names:
            continue
        lines.append('\t'.join(part.replace('\t', ' ') for part in (name, args, module, source, description)))
    body = '\n'.join(lines) + '\n'
    level = 1
    while (']' + '=' * level + ']') in body:
        level += 1
    fence = '=' * level
    return (f'-- Erzeugt von tools/list_script_functions.py --table (build.sh); nicht einchecken, nicht von Hand ändern.\n'
            f'-- Je Zeile: Name, Argumente, Modul, Quelle, Beschreibung (Tabulator). {len(lines)} Einträge.\n'
            f'return [{fence}[\n{body}]{fence}]\n')


def self_test():
    cases = [
        ('; Kommentar\n(fn f [x] "Ein Text; (Klammer)." x)', '(fn f [x] Ein Text; (Klammer). x)'),
        ('{: f :alias f}', '{: f :alias f}'),
        ('(method f [(x Thing) y] "Text\\nZeile" y)', '(method f [(x Thing) y] Text\nZeile y)'),
        ('`(fn ,name [,...] ,body)', '`(fn ,name [,...] ,body)'),
        ('(fn [] "a\\\"b\\\\c" nil)', '(fn [] a"b\\c nil)'),
    ]
    for source, expected in cases:
        assert show(read_forms(source, 'Selbsttest')[0]) == expected
    assert [(key, show(value)) for key, value in pairs(read_forms('{: f :alias (fn [x] x)}', 'Probe')[0], 'Probe')] \
        == [('f', 'f'), ('alias', '(fn [x] x)')]
    for source in ('(', '(]', '"offen', ')', '{:name}', '{:}', "'", '"\\q"'):
        try:
            forms = read_forms(source, 'Probe')
            if source.startswith('{'):
                pairs(forms[0], 'Probe')
        except SourceError as error:
            assert re.match(r'Probe:\d+:', str(error))
        else:
            raise AssertionError(f'Fehler wurde verschluckt: {source}')
    assert read_forms('; x\n\n(fn f [] nil)', 'Probe')[0].line == 3
    # Exportauflösung separat prüfen: Alias, Import, generische Methode, Daten und unbekannte Fabrik.
    (ROOT / 'build/tmp').mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix='reference-reader-', dir=ROOT / 'build/tmp') as folder:
        root = Path(folder)
        (root / 'api').mkdir()
        (root / 'scripts').mkdir()
        (root / 'api/script_api.txt').write_text('void set_value(int id)  ## Setzt den Wert.\n'
                                               'float* get_value(int id)  ## Liest den Wert.\n'
                                               'double time_value(double seconds)  ## Zeit.\n', encoding='utf-8')
        (root / 'scripts/base.fnl').write_text(
            '(local c (require :engine_c))\n(local fixed-result (require :engine_buffers))\n'
            '(local reader (fixed-result :get_value "void (*)(int)" c.engine_get_value))\n'
            '(fn helper [x] "Hilft." x)\n'
            '(generic action [who & rest])\n(method action [(who Thing) x] "Handelt." x)\n'
            '(struct Box [value])\n(local data {})\n'
            '(var later nil)\n(set later (fn [x] "Später." x))\n(struct Doc [a] "Beschrieben.")\n'
            '(component Part Thing "Teil." [size :number 1 "Größe"])\n'
            '(var twice nil)\n(set twice (fn [x] "Zuerst." x))\n(set twice (fn [x y] (+ x y)))\n'
            '(var inner nil)\n(fn setter [] (set inner (fn [z] "Innen." z)))\n'
            '(struct Child Thing [b] "Mit Obertyp.")\n(struct Empty [e] "")\n(fn answer [] "nur Wert")\n(component Bare "Ohne Obertyp." [size :number 1 "Größe"])\n'
            '{:alias helper : action : Box : data : reader :nested {:helper helper} :direct c.engine_set_value :clock c.engine_time_value'
            ' : later : Doc : Part : twice : inner : Child : Bare : Empty : answer}', encoding='utf-8')
        (root / 'scripts/engine.fnl').write_text(
            '(local parts [])\n(local exports {})\n'
            '(let [r 1] (set exports.in-let (fn [x] "Im let." x)))\n'
            '(let [r 1] (tset exports :by-tset (fn [x y] "Mit tset." x)))\n'
            '(fn deeper [] (let [r 1] (set exports.too-deep (fn [x] "Zu tief." x))))\n'
            'exports', encoding='utf-8')
        (root / 'scripts/upper.fnl').write_text(
            '(local {:alias helper : action} (require :base))\n{: helper : action}', encoding='utf-8')
        catalogue = Catalogue(root)
        base = catalogue.exports('base')
        upper = catalogue.exports('upper')
        assert base['alias'][0].args == '[x]'
        assert base['clock'][0].args == '[seconds]' and base['clock'][0].doc == 'Zeit.'
        assert base['direct'][0].args == '[id]' and base['direct'][0].doc == 'Setzt den Wert.'
        assert base['reader'][0].args == '[id]' and base['reader'][0].doc == 'Liest den Wert.'
        assert base['action'][0].args == '[who & rest]' and base['action'][0].doc == 'Handelt.'
        assert base['Box'][0].args == '[value]' and base['Box'][0].kind == 'Konstruktor'
        assert base['later'][0].doc == 'Später.'
        assert base['Doc'][0].args == '[a]' and base['Doc'][0].doc == 'Beschrieben.'
        assert base['Part'][0].args == '[entity size]' and base['Part'][0].doc == 'Teil.'
        assert base['twice'][0].args == '[x y]' and base['twice'][0].doc == 'Zuerst.'
        assert base['inner'][0] is DATA
        assert base['Child'][0].args == '[b]' and base['Child'][0].doc == 'Mit Obertyp.'
        assert base['Bare'][0].args == '[entity size]' and base['Bare'][0].doc == 'Ohne Obertyp.'
        engine = catalogue.exports('engine')
        assert engine['in-let'][0].doc == 'Im let.' and 'too-deep' not in engine
        assert engine['by-tset'][0].args == '[x y]' and engine['by-tset'][0].doc == 'Mit tset.'
        assert base['Empty'][0].args == '[e]' and base['Empty'][0].doc == ''
        assert base['answer'][0].doc == ''
        assert isinstance(base['data'][0], ExportTable)
        assert upper['helper'][0].doc == 'Hilft.'
        table = table_text(collect(catalogue))
        assert '\nbase.nested.helper\t[x]\tbase\tscripts/base.fnl:' in table
        assert '\nbase.direct\t[id]\tbase\tscripts/base.fnl:' in table and 'Setzt den Wert.' in table
        for source in ('{:missing unknown}', '(fn factory [] (fn [] nil))\n{:new (factory)}', '{:new (fn)}',
                       '(local c (require :engine_c))\n(local fixed-result (require :engine_buffers))\n'
                       '{:new (fixed-result :get_value "void (*)(float)" c.engine_get_value)}'):
            candidate = root / 'scripts/bad.fnl'
            candidate.write_text(source, encoding='utf-8')
            try:
                Catalogue(root).exports('bad')
            except SourceError as error:
                assert re.match(r'scripts/bad.fnl:\d+:', str(error))
            else:
                raise AssertionError('Unbekannter Export wurde verschluckt')
    print('Fennel-Leser: alle Selbsttests bestanden.')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument('--self-test', action='store_true')
    mode.add_argument('--table', metavar='PFAD')
    args = parser.parse_args()
    try:
        if args.self_test:
            self_test()
            return 0
        text = table_text(collect(Catalogue()))
        path = Path(args.table)
        if not path.exists() or path.read_text(encoding='utf-8') != text:
            path.parent.mkdir(parents=True, exist_ok=True)
            temporary = path.with_name('.' + path.name + '.tmp')
            temporary.write_text(text, encoding='utf-8')
            temporary.replace(path)
        return 0
    except (SourceError, OSError) as error:
        print(f'FEHLER: {error}', file=sys.stderr)
        return 1


if __name__ == '__main__':
    sys.exit(main())
