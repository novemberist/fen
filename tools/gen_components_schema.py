#!/usr/bin/env python3
# Erzeugt aus dem Schema der Engine-Komponenten (api/components.json) das Laufzeitschema und prüft, dass Schema und
# Szenenschichten zusammenpassen.
#   python3 tools/gen_components_schema.py             erzeugt scripts/components_schema.fnl (schreibt nur bei
#                                                      geändertem Inhalt)
#   python3 tools/gen_components_schema.py --check     schreibt nichts: Form des Schemas, Datei aktuell, Abgleich mit
#                                                      den Schichten; je Abweichung eine Zeile FEHLER, Status 1
# Abgleich: Jede Eigenschaft, die scripts/scenes.fnl, scripts/areas.fnl oder scripts/worlds.fnl aus einem Knoten liest
# (properties.<name>, in areas.fnl auch p.<name>), steht im Schema (als Feld mit from.property oder als reservierte
# Eigenschaft), und jede Eigenschaft des Schemas liest eine dieser Dateien. Eine feste Vorgabe im Code der Form
# (or (tonumber p.<name>) [settings.<name>] <Zahl>) muss die Vorgabe eines Felds mit dieser Eigenschaft sein.
import json
import math
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SOURCE = 'api/components.json'
FENNEL_TARGET = 'scripts/components_schema.fnl'
# Die Schichten, die heute Eigenschaften der Knoten lesen, mit den Namen, unter denen sie die Tabelle führen.
SCANNED = (('scripts/scene_probes.fnl', ('properties', 'p')), ('scripts/scenes.fnl', ('properties',)),
           ('scripts/scene_bindings.fnl', ('properties',)), ('scripts/areas.fnl', ('properties', 'p')),
           ('scripts/worlds.fnl', ('properties',)), ('scripts/entity_audio.fnl', ('properties',)),
           ('scripts/entity_effects.fnl', ('properties',)), ('scripts/scene_navigation.fnl', ('p',)))
KINDS = ('number', 'integer', 'angle', 'boolean', 'enum', 'text', 'vector3', 'color', 'asset', 'entity', 'list')
ASSET_KINDS = ('model', 'scene', 'image', 'heightmap', 'script', 'environment', 'audio', 'animgraph', 'lightmaps', 'timeline',
               'material')
# scene: eine Einstellung der ganzen Szene, die beim Aufstellen über die genannte Funktion der Engine gesetzt wird.
FROM_KEYS = ('property', 'properties', 'node', 'light', 'camera', 'scene')
# only: {"field": <enum-, boolean- oder Zahlenfeld derselben Komponente>, "values": [...]}: Das Feld gilt nur bei diesen
# Werten (der Inspektor zeigt es sonst nicht; etwa Feld light der Komponente effect nur bei kind fire); "except" statt
# "values": bei allen anderen Werten.
FIELD_KEYS = {'name', 'type', 'unit', 'label-key', 'default', 'required', 'min', 'max', 'choices', 'aliases', 'numbers', 'only',
              'asset', 'node', 'fields', 'items', 'max_items', 'from', 'description', 'uniform'}
# Eine Liste trägt entweder Datensätze (fields) oder Texte (items): text für beliebige Texte, tag für die Etiketten
# der Komponente tags (Kleinbuchstaben, Ziffern, - und _, höchstens 48 Zeichen), entity für Verweise auf Entities der
# Szene wie die Feldart entity, mehrere in Folge (im Editor mit Wähler), layer für Lichtebenen 1 bis 8 (ohne
# Dopplung).
ITEM_KINDS = ('text', 'tag', 'entity', 'layer')
COMPONENT_KEYS = {'name', 'description', 'marker', 'fields', 'free', 'label', 'editor-icon', 'editor-rank', 'required',
                  'requires', 'hidden', 'groups'}
NAME = re.compile(r'^[a-z][a-z0-9]*(-[a-z0-9]+)*$')
TAG = re.compile(r'^[a-z0-9_-]{1,48}$')


def unique_object(pairs):
    seen = {}
    for key, value in pairs:
        if key in seen:
            raise ValueError('doppelter JSON-Schlüssel ' + key)
        seen[key] = value
    return seen


def load(text):
    return json.loads(text, object_pairs_hook=unique_object)


def number(value):
    return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)


def value_problem(field, value):
    """Warum value kein gültiger Wert des Felds ist, oder None (dieselben Regeln wie component_values.fnl)."""
    kind = field['type']
    low, high = field.get('min'), field.get('max')

    def outside(x):
        if low is not None and x < low:
            return '%r liegt unter %r' % (x, low)
        if high is not None and x > high:
            return '%r liegt über %r' % (x, high)
        return None

    if kind in ('number', 'angle'):
        return outside(value) if number(value) else '%r ist keine Zahl' % (value,)
    if kind == 'integer':
        return outside(value) if number(value) and value == int(value) else '%r ist keine ganze Zahl' % (value,)
    if kind == 'boolean':
        return None if isinstance(value, bool) else '%r ist kein Wahrheitswert' % (value,)
    if kind == 'enum':
        if field.get('numbers') and number(value):
            return outside(value)
        return None if value in field.get('choices', []) else '%r steht nicht in choices' % (value,)
    if kind in ('text', 'entity'):
        return None if isinstance(value, str) else '%r ist kein Text' % (value,)
    if kind == 'asset':
        if not isinstance(value, str):
            return '%r ist kein Pfad' % (value,)
        if '#' in value and not field.get('node'):
            return '%r nennt einen Knoten, das Feld erlaubt keinen' % (value,)
        return None
    if kind in ('vector3', 'color'):
        if not (isinstance(value, list) and len(value) == 3 and all(number(x) for x in value)):
            return '%r sind nicht drei Zahlen' % (value,)
        if kind == 'color' and any(x < 0 for x in value):
            return '%r hat einen negativen Anteil' % (value,)
        return next((outside(x) for x in value if outside(x)), None)
    if kind == 'list':
        if not isinstance(value, list):
            return '%r ist keine Liste' % (value,)
        item = field.get('items')
        if item == 'layer':
            for entry in value:
                if not (isinstance(entry, str) and re.match(r'^[1-8]$', entry)):
                    return '%r ist keine Lichtebene (1 bis 8)' % (entry,)
            if len(set(value)) != len(value):
                return 'eine Lichtebene steht doppelt in %r' % (value,)
        if item == 'tag':
            seen = set()
            for entry in value:
                if not isinstance(entry, str):
                    return '%r ist kein Text in der Liste' % (entry,)
                if not TAG.match(entry):
                    return '%r ist kein Tag (a-z, 0-9, - und _, höchstens 48 Zeichen)' % (entry,)
                if entry in seen:
                    return 'Tag %r steht doppelt' % (entry,)
                seen.add(entry)
        elif item == 'text':
            for entry in value:
                if not isinstance(entry, str):
                    return '%r ist kein Text in der Liste' % (entry,)
        return None
    return 'unbekannte Art'


def check_fields(where, fields, errors, nested=False):
    if not isinstance(fields, list) or not fields:
        errors.append(where + ': fields muss eine nichtleere Liste sein')
        return
    names = set()
    for field in fields:
        name = field.get('name', '?')
        at = where + '.' + str(name)
        if not isinstance(name, str) or not NAME.match(name):
            errors.append(at + ': Name in Kleinbuchstaben mit Bindestrich erwartet')
        if name in names:
            errors.append(at + ': Feld doppelt')
        names.add(name)
        for key in sorted(set(field) - FIELD_KEYS):
            errors.append(at + ': unbekannter Schlüssel ' + key)
        for key in ('type', 'unit', 'default', 'description'):
            if key not in field:
                errors.append(at + ': ' + key + ' fehlt')
        if not nested and 'from' not in field:
            errors.append(at + ': from fehlt (null, wenn heute nichts das Feld liest)')
        kind = field.get('type')
        if kind not in KINDS:
            errors.append(at + ': unbekannte Art %r' % (kind,))
            continue
        if not field.get('description'):
            errors.append(at + ': Beschreibung fehlt')
        if not nested:
            # Jedes Feld einer Komponente trägt eine Beschriftung: nur den Schlüssel, den Text haben die Sprachtabellen.
            key = field.get('label-key')
            expected = 'schema.%s.%s.label' % (where, name)
            if not (isinstance(key, str) and key.strip()):
                errors.append(at + ': label-key fehlt (Beschriftung als Schlüssel ' + expected + ')')
            elif key != expected:
                errors.append(at + ': label-key muss ' + expected + ' sein')
        elif 'label-key' in field:
            errors.append(at + ': label-key nur an Feldern einer Komponente, nicht in Datensätzen')
        if kind == 'enum':
            choices = field.get('choices')
            if not (isinstance(choices, list) and choices and all(isinstance(c, str) for c in choices)
                    and len(set(choices)) == len(choices)):
                errors.append(at + ': enum braucht eindeutige choices')
            for alias, target in sorted(field.get('aliases', {}).items()):
                if target not in (choices or []):
                    errors.append(at + ': alias %s zeigt auf %r, das nicht in choices steht' % (alias, target))
        elif 'choices' in field or 'aliases' in field or 'numbers' in field:
            errors.append(at + ': choices, aliases und numbers nur bei enum')
        if kind == 'asset':
            if field.get('asset') not in ASSET_KINDS:
                errors.append(at + ': asset muss eine von %s sein' % ', '.join(ASSET_KINDS))
        elif 'asset' in field or 'node' in field:
            errors.append(at + ': asset und node nur bei asset')
        if kind == 'list':
            item = field.get('items')
            if item is not None:
                if item not in ITEM_KINDS:
                    errors.append(at + ': items muss eine von %s sein' % ', '.join(ITEM_KINDS))
                if 'fields' in field:
                    errors.append(at + ': eine Liste hat fields (Datensätze) oder items (Texte), nicht beides')
            else:
                check_fields(at, field.get('fields'), errors, nested=True)
            if 'max_items' in field and not (isinstance(field['max_items'], int) and field['max_items'] > 0):
                errors.append(at + ': max_items muss eine positive ganze Zahl sein')
        elif 'fields' in field or 'items' in field or 'max_items' in field:
            errors.append(at + ': fields, items und max_items nur bei list')
        if 'uniform' in field and not (kind == 'vector3' and field['uniform'] is True):
            errors.append(at + ': uniform (eine Zahl für alle drei) nur als true bei vector3')
        for key in ('min', 'max'):
            if key in field and not number(field[key]):
                errors.append(at + ': ' + key + ' ist keine Zahl')
        if number(field.get('min')) and number(field.get('max')) and field['min'] > field['max']:
            errors.append(at + ': min liegt über max')
        default = field.get('default')
        if field.get('required') and default is not None:
            errors.append(at + ': ein Pflichtfeld hat keine Vorgabe')
        if default is not None:
            problem = value_problem(field, default)
            if problem:
                errors.append(at + ': Vorgabe ungültig: ' + problem)
        source = field.get('from')
        if source is not None:
            if not (isinstance(source, dict) and len(source) == 1 and next(iter(source)) in FROM_KEYS):
                errors.append(at + ': from muss genau einen von %s nennen' % ', '.join(FROM_KEYS))
            elif 'properties' in source and not (isinstance(source['properties'], list) and source['properties']):
                errors.append(at + ': from.properties muss eine nichtleere Liste sein')
    by_name = {f.get('name'): f for f in fields if isinstance(f, dict)}
    for field in fields:
        only = field.get('only')
        if only is None:
            continue
        at = where + '.' + str(field.get('name', '?'))
        target = by_name.get(only.get('field')) if isinstance(only, dict) else None
        # except statt values: gilt bei allen anderen Werten (wie component_types; editor-small-17).
        named = [key for key in ('values', 'except') if isinstance(only, dict) and key in only]
        values = only.get(named[0]) if len(named) == 1 else None
        if nested:
            errors.append(at + ': only nur an Feldern einer Komponente')
        elif not (target and target.get('type') in ('enum', 'boolean', 'number', 'integer', 'angle')
                  and target is not field):
            errors.append(at + ': only.field muss ein anderes enum-, boolean- oder Zahlenfeld derselben Komponente nennen')
        elif len(named) != 1:
            errors.append(at + ': only nennt entweder values oder except')
        elif target.get('type') == 'boolean':
            if not (isinstance(values, list) and len(values) == 1 and isinstance(values[0], bool)):
                errors.append(at + ': only.values/except muss bei boolean genau einen Wahrheitswert nennen')
        elif target.get('type') == 'enum':
            if not (isinstance(values, list) and values and all(v in target.get('choices', []) for v in values)):
                errors.append(at + ': only.values/except muss eine nichtleere Liste aus den choices von %s sein' % target['name'])
        elif not (isinstance(values, list) and values
                  and all(isinstance(v, (int, float)) and not isinstance(v, bool) for v in values)):
            errors.append(at + ': only.values/except muss bei einem Zahlenfeld Zahlen nennen')


def check_groups(name, component, errors):
    """groups: Gruppen des Inspektors wie :groups der Spielkomponenten, je {name, fields,
    collapsed?}; Name klein mit Bindestrich und eindeutig, jedes Feld ein Feld der Komponente in höchstens einer
    Gruppe; collapsed true: anfangs zugeklappt. Die Überschrift steht in den Sprachtabellen (schema.<k>.group.<name>)."""
    groups = component.get('groups')
    if groups is None:
        return
    if not (isinstance(groups, list) and groups):
        errors.append(name + ': groups muss eine nichtleere Liste sein')
        return
    known = {f.get('name') for f in component.get('fields', []) if isinstance(f, dict)}
    seen, placed = set(), {}
    for group in groups:
        group_name = group.get('name') if isinstance(group, dict) else None
        at = '%s: groups.%s' % (name, group_name)
        if not (isinstance(group_name, str) and NAME.match(group_name)):
            errors.append(name + ': groups: Name %r (klein mit Bindestrich)' % (group_name,))
            continue
        if group_name in seen:
            errors.append(at + ': Gruppe doppelt')
        seen.add(group_name)
        for key in sorted(set(group) - {'name', 'fields', 'collapsed'}):
            errors.append(at + ': unbekannter Schlüssel ' + key)
        if not isinstance(group.get('collapsed', False), bool):
            errors.append(at + ': collapsed muss true oder false sein')
        fields = group.get('fields')
        if not (isinstance(fields, list) and fields):
            errors.append(at + ': nennt kein Feld')
            continue
        for field in fields:
            if field not in known:
                errors.append(at + ': kein Feld %r' % (field,))
            elif field in placed:
                errors.append(at + ': %s steht schon in %s' % (field, placed[field]))
            else:
                placed[field] = group_name


def validate(schema):
    """Fehler in der Form des Schemas, eine Zeile je Fehler."""
    errors = []
    if not isinstance(schema.get('version'), int):
        errors.append('version fehlt')
    kinds = [kind.get('name') for kind in schema.get('kinds', [])]
    if sorted(kinds) != sorted(KINDS):
        errors.append('kinds beschreibt nicht genau die Feldarten %s' % ', '.join(KINDS))
    names = set()
    for component in schema.get('components', []):
        name = component.get('name', '?')
        if name == 'script':
            errors.append('script entfällt: Verhalten stehen unter ihrem Komponentennamen in der Szene')
        if not isinstance(name, str) or not NAME.match(name):
            errors.append(str(name) + ': Name in Kleinbuchstaben mit Bindestrich erwartet')
        if name in names:
            errors.append(name + ': Komponente doppelt')
        names.add(name)
        if not component.get('description'):
            errors.append(name + ': Beschreibung fehlt')
        if 'marker' not in component:
            errors.append(name + ': marker fehlt (null ohne Kennzeichen)')
        for key in sorted(set(component) - COMPONENT_KEYS):
            errors.append(name + ': unbekannter Schlüssel ' + key)
        free = component.get('free', False)
        if free not in (True, False):
            errors.append(name + ': free muss true oder false sein')
        if free is True:
            # Freie Felder: beliebige Namen, Werte als Text; das Schema nennt keine.
            if component.get('fields') != []:
                errors.append(name + ': eine Komponente mit freien Feldern hat fields = []')
            if component.get('marker') is not None:
                errors.append(name + ': eine Komponente mit freien Feldern hat kein Kennzeichen')
        else:
            check_fields(name, component.get('fields'), errors)
        check_groups(name, component, errors)
        marker = component.get('marker')
        if marker is not None and not (isinstance(marker, str) and NAME.match(marker)):
            errors.append(name + ': Kennzeichen %r ist kein Name einer Eigenschaft' % (marker,))
        # Angaben für den Editor (Anzeigename, Symbol, Rang im Szenenbaum, Pflicht, Abhängigkeiten, verborgen).
        if not (isinstance(component.get('label'), str) and component['label']):
            errors.append(name + ': label (Anzeigename) fehlt')
        icon = component.get('editor-icon')
        if not (isinstance(icon, str) and NAME.match(icon)):
            errors.append(name + ': editor-icon fehlt oder ist kein Symbolname')
        rank = component.get('editor-rank')
        if rank is not None and not (isinstance(rank, int) and not isinstance(rank, bool) and rank > 0):
            errors.append(name + ': editor-rank muss eine positive ganze Zahl sein')
        for key in ('required', 'hidden'):
            if component.get(key, False) not in (True, False):
                errors.append(name + ': %s muss true oder false sein' % key)
        requires = component.get('requires', [])
        if not (isinstance(requires, list) and all(isinstance(r, str) for r in requires)):
            errors.append(name + ': requires muss eine Liste von Komponentennamen sein')
        elif name in requires:
            errors.append(name + ': requires nennt die Komponente selbst')
        elif component.get('required') and requires:
            errors.append(name + ': eine Pflichtkomponente braucht keine andere')
    if not names:
        errors.append('keine Komponenten')
    for component in schema.get('components', []):
        for other in component.get('requires', []) if isinstance(component.get('requires', []), list) else []:
            if other not in names:
                errors.append('%s: requires nennt die unbekannte Komponente %s' % (component.get('name', '?'), other))
            elif next(c for c in schema['components'] if c['name'] == other).get('hidden'):
                errors.append('%s: requires nennt die verborgene Komponente %s' % (component.get('name', '?'), other))
    reserved = [entry.get('property') for entry in schema.get('reserved', [])]
    for property_name in reserved:
        if any(property_name in properties_of(c) for c in schema.get('components', [])):
            errors.append('reservierte Eigenschaft %s ist zugleich Feld einer Komponente' % property_name)
    return errors


def properties_of(component):
    """Die Eigenschaften der Knoten, aus denen die Felder einer Komponente heute kommen."""
    found = []
    for field in component.get('fields', []):
        source = field.get('from') or {}
        if 'property' in source:
            found.append(source['property'])
        found += source.get('properties', [])
    return found


def schema_properties(schema):
    """Eigenschaft -> Liste der Stellen (Komponente.Feld) samt Vorgabe, dazu die reservierten."""
    table = {}
    for component in schema['components']:
        for field in component['fields']:
            source = field.get('from') or {}
            for property_name in ([source['property']] if 'property' in source else []) + source.get('properties', []):
                table.setdefault(property_name, []).append((component['name'] + '.' + field['name'], field['default']))
        marker = component['marker']
        if marker and not any(place.startswith(component['name'] + '.') for place, _ in table.get(marker, [])):
            table.setdefault(marker, []).append((component['name'] + ' (Kennzeichen)', None))
    for entry in schema.get('reserved', []):
        table.setdefault(entry['property'], []).append(('reserviert', None))
    return table


DEFAULT = re.compile(r'\(or \(tonumber (?:[\w.-]*\.)?(?:properties|p)\.([a-z][a-z0-9-]*)\)'
                     r'(?: settings\.[a-z][a-z0-9-]*)? (-?[0-9][0-9.]*(?:e[+-]?[0-9]+)?)\)')


def scan(sources):
    """Liest aus den Schichten, welche Eigenschaften sie lesen (Name -> erste Stelle) und welche festen Vorgaben im
    Code stehen (Liste von Name, Zahl, Stelle). sources: Liste von (Datei, Text, Namen der Tabelle)."""
    read = {}
    defaults = []
    for path, text, aliases in sources:
        pattern = re.compile(r'(?<![\w.-])(?:[\w-]+\.)?(?:' + '|'.join(aliases) + r')\.([a-z][a-z0-9-]*)')
        for number_, line in enumerate(text.split('\n'), 1):
            code = line.split(';', 1)[0]
            for match in pattern.finditer(code):
                read.setdefault(match.group(1), '%s:%d' % (path, number_))
            for match in DEFAULT.finditer(code):
                defaults.append((match.group(1), float(match.group(2)), '%s:%d' % (path, number_)))
    return read, defaults


def compare(schema, sources):
    """Abweichungen zwischen Schema und Schichten, eine Zeile je Abweichung."""
    errors = []
    known = schema_properties(schema)
    read, defaults = scan(sources)
    for name in sorted(read):
        if name not in known:
            errors.append('%s liest die Eigenschaft %s, die %s nicht nennt' % (read[name], name, SOURCE))
    for name in sorted(known):
        if name not in read:
            places = ', '.join(place for place, _ in known[name])
            errors.append('%s (%s) nennt die Eigenschaft %s, die keine der Schichten liest' % (SOURCE, places, name))
    for name, value, place in defaults:
        fields = known.get(name, [])
        if fields and not any(number(default) and float(default) == value for _, default in fields):
            errors.append('%s nimmt für %s die Vorgabe %g, %s sagt %s' % (
                place, name, value, SOURCE, ', '.join('%s %s' % (f, json.dumps(d)) for f, d in fields)))
    return errors


def fennel(value):
    if value is None:
        return 'nil'
    if value is True:
        return 'true'
    if value is False:
        return 'false'
    if isinstance(value, str):
        return json.dumps(value, ensure_ascii=False)
    if isinstance(value, list):
        return '[' + ' '.join(map(fennel, value)) + ']'
    if isinstance(value, dict):
        keys = (':' + key if NAME.match(key) and key not in ('true', 'false', 'nil') else json.dumps(key)
                for key in value)
        return '{' + ' '.join(k + ' ' + fennel(v) for k, v in zip(keys, value.values()) if v is not None) + '}'
    return repr(value)


















def runtime(schema):
    """Das Laufzeitschema: Komponenten nach Namen und ihre Folge."""
    components = {c['name']: {'name': c['name'], 'marker': c['marker'], 'fields': c['fields'], 'description': c['description'],
                              'free': c.get('free') or None, 'label': c['label'], 'icon': c['editor-icon'],
                              'rank': c.get('editor-rank'), 'required': c.get('required') or None,
                              'requires': c.get('requires') or None, 'hidden': c.get('hidden') or None,
                              'groups': c.get('groups') or None}
                  for c in schema['components']}
    data = {'version': schema['version'], 'order': [c['name'] for c in schema['components']],
            'components': components, 'reserved': [entry['property'] for entry in schema['reserved']]}
    return ';; Erzeugt aus %s; mit tools/gen_components_schema.py erneuern.\n%s\n' % (SOURCE, fennel(data))


def scanned_sources(root):
    return [(path, (root / path).read_text(encoding='utf-8'), aliases) for path, aliases in SCANNED]




def main():
    check = '--check' in sys.argv
    try:
        schema = load((ROOT / SOURCE).read_text(encoding='utf-8'))
    except ValueError as error:
        print('FEHLER: %s: %s' % (SOURCE, error))
        return 1
    errors = validate(schema)
    if errors:
        for error in errors:
            print('FEHLER: %s: %s' % (SOURCE, error))
        return 1
    failed = False
    content = runtime(schema)
    path = ROOT / FENNEL_TARGET
    if not (path.exists() and path.read_text(encoding='utf-8') == content):
        if check:
            print('FEHLER: veraltet %s (python3 tools/gen_components_schema.py)' % FENNEL_TARGET)
            failed = True
        else:
            path.write_text(content, encoding='utf-8')
    for error in compare(schema, scanned_sources(ROOT)):
        print('FEHLER: ' + error)
        failed = True
    if check and not failed:
        print('ok: Komponentenschema (%d Komponenten, %d Felder), Abgleich mit den Szenenschichten' % (
            len(schema['components']), sum(len(c['fields']) for c in schema['components'])))
    return int(failed)


if __name__ == '__main__':
    sys.exit(main())
