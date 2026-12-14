#!/usr/bin/env python3
# Fennel-Leser für Werkzeuge: Formen mit Zeilen (Klammern, Texte, Kommentare, Lesemakros), ohne etwas auszuführen.
#   from fennel_forms import Form, SourceError, fail, read_forms, atom, head, show, walk
# Selbsttest: tools/list_script_functions.py --self-test.
from dataclasses import dataclass


@dataclass
class Form:
    kind: str
    value: object
    line: int


class SourceError(ValueError):
    pass


def fail(path, form, message):
    raise SourceError(f'{path}:{form.line}: {message}')


def read_forms(text, path):
    """Klammern, Texte, Kommentare und Lesemakros; keine Auswertung der Formen."""
    index, line = 0, 1

    def one():
        nonlocal index, line
        while index < len(text):
            char = text[index]
            if char.isspace():
                line += char == '\n'
                index += 1
            elif char == ';':
                while index < len(text) and text[index] != '\n':
                    index += 1
            else:
                break
        if index == len(text):
            return None
        start = line
        char = text[index]
        index += 1
        if char in '([{':
            closing = {'(': ')', '[': ']', '{': '}'}[char]
            children = []
            while True:
                item = one()
                if item is None:
                    raise SourceError(f'{path}:{start}: offene Klammer {char}')
                if item.kind == 'close':
                    if item.value != closing:
                        fail(path, item, f'erwartet {closing}, gefunden {item.value}')
                    break
                children.append(item)
            return Form(char, children, start)
        if char in ')]}':
            return Form('close', char, start)
        if char in "`,\u0027":
            item = one()
            if item is None or item.kind == 'close':
                raise SourceError(f'{path}:{start}: Lesemakro ohne Form')
            return Form('prefix', (char, item), start)
        if char == '"':
            value = ''
            while index < len(text):
                char = text[index]
                index += 1
                line += char == '\n'
                if char == '"':
                    return Form('string', value, start)
                if char == '\\':
                    if index == len(text):
                        break
                    char = text[index]
                    index += 1
                    line += char == '\n'
                    # Numerische Lua-Escapes; \u{hex} wie in LuaJIT.
                    if char == 'u' and index < len(text) and text[index] == '{':
                        end = text.find('}', index)
                        digits = text[index + 1:end] if end > index else ''
                        if not digits or any(c not in '0123456789abcdefABCDEF' for c in digits):
                            raise SourceError(f'{path}:{line}: Textflucht \\u{{…}} nicht verstanden')
                        value += chr(int(digits, 16))
                        index = end + 1
                        continue
                    if char.isdigit():
                        digits = char
                        while len(digits) < 3 and index < len(text) and text[index].isdigit():
                            digits += text[index]
                            index += 1
                        value += chr(int(digits))
                        continue
                    escapes = {'n': '\n', 'r': '\r', 't': '\t', '"': '"', '\\': '\\',
                               'a': '\a', 'b': '\b', 'f': '\f', 'v': '\v', '\n': '\n'}
                    if char not in escapes:
                        raise SourceError(f'{path}:{line}: unbekannte Textflucht \\{char}')
                    value += escapes[char]
                else:
                    value += char
            raise SourceError(f'{path}:{start}: offener Text')
        begin = index - 1
        while index < len(text) and not text[index].isspace() and text[index] not in '()[]{};"`,':
            index += 1
        return Form('atom', text[begin:index], start)

    result = []
    while (item := one()) is not None:
        if item.kind == 'close':
            fail(path, item, 'schließende Klammer ohne Anfang')
        result.append(item)
    return result


def atom(form):
    return form.value if form.kind == 'atom' else None


def head(form):
    return atom(form.value[0]) if form.kind == '(' and form.value else None


def show(form):
    if form.kind in ('atom', 'string'):
        return form.value
    if form.kind == 'prefix':
        return form.value[0] + show(form.value[1])
    return form.kind + ' '.join(show(x) for x in form.value) + {'(': ')', '[': ']', '{': '}'}[form.kind]


def walk(forms):
    for form in forms:
        yield form
        # Zitierte Formen sind Code für Makros, keine Definitionen in diesem Modul.
        if form.kind in ('(', '[', '{'):
            yield from walk(form.value)
