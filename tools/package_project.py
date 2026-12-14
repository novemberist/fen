#!/usr/bin/env python3
"""Packt ein Projekt (Ordner mit project.game) in einen Ordner mit Starter: <Projekt> [Ziel] [--program Pfad].

Bühne als versteckter Ordner neben dem Ziel, Prüfung dort, danach atomare Veröffentlichung. Läuft auch aus einer
Installation (build.sh install); dort ohne Bau mit deren Programm, und es schreibt nie in die Engine-Wurzel. Ohne --program baut der Packer das Programm im
Profil dist (generisch, läuft auf anderen Rechnern); mit --program nimmt er das genannte Programm und die vorhandenen
build/scripts und build/shaders.
"""
import argparse
import ctypes
import hashlib
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from contextlib import contextmanager

MARKER = 'Fen Package 1'
STARTER = Path('tools/package_start.sh.in')
SIGNALS = {signal.SIGINT, signal.SIGTERM}
# Ordner des Projekts im Paket: <Paket>/project/<Name>, übersetzte Skripte unter <Paket>/build/project/<Name>.
PROJECT_DIR = Path('project')
# Namen an der Paketwurzel; ein Projekt dieses Namens gäbe dem Programm denselben Pfad.
RESERVED_NAMES = {'assets', 'build', 'licenses', 'project', 'start.sh', 'MANIFEST.txt'}
# Engine-Assets: alles unter assets/ außer diesen Ordnern (nur der Editor liest sie).
EXCLUDED_ASSETS = {'editor'}
EXCLUDED_SCRIPTS = {'main.lua', 'hello.lua', 'dev_bootstrap.lua', 'fennel_cache.lua', 'runtime_fennel.lua'}
# Ordner eines Projekts ohne Verhalten und ohne Paketinhalt; dieselbe Liste wie SKIP in scripts/behavior_files.fnl.
EXCLUDED_PROJECT_DIRS = {'assets', 'tools', 'docs', 'dist', 'generated', 'build', 'original', 'convert', 'node_modules'}
# Dezimale Bytes, mit rund 20 bis 30 % Luft über dem Paket von examples/crystal_hunt.
SIZE_LIMITS = {'Programm': 30_000_000, 'Shader': 36_000_000, 'Skripte': 9_000_000,
               'Engine-Assets': 8_000_000, 'Projekt': 1_000_000, 'Beilagen': 200_000}
# So lange darf eine Kindgruppe nach SIGTERM aufräumen, dann SIGKILL.
CHILD_GRACE = 0.5
# Grobe Reserve über Shader, Skripte und Projekt hinaus (Programm, Beilagen, Bauzwischenstände) für die Platzprobe.
SPACE_RESERVE = 100_000_000
# Datei in jeder Bühne mit PID, Startzeit und PID-Namensraum des Packers: Ohne lebenden Besitzer räumt der nächste
# Lauf die Bühne ab (remove_orphan_stages).
OWNER_FILE = 'owner'
# Bühnen liegen als <Zielordner>/.package-project.<zufall>/ neben dem Ziel: dasselbe Dateisystem für renameat2.
STAGE_PREFIX = '.package-project.'
# Ordner für Bauausgaben eines Laufs (in der Bühne); vorher die Vorgabe von tempfile.
scratch = None


class Cancelled(Exception):
    pass


@contextmanager
def cancellation():
    def stop(number, frame):
        for item in SIGNALS:
            signal.signal(item, signal.SIG_IGN)
        raise Cancelled(f'Abgebrochen ({signal.Signals(number).name}); altes Paket unverändert')
    previous = {number: signal.signal(number, stop) for number in SIGNALS}
    try:
        yield
    finally:
        for number, handler in previous.items():
            signal.signal(number, handler)


@contextmanager
def blocked_signals():
    previous = signal.pthread_sigmask(signal.SIG_BLOCK, SIGNALS)
    try:
        yield
    finally:
        signal.pthread_sigmask(signal.SIG_SETMASK, previous)


# Zeilen eines Übersetzers mit Ort (pfad:zeile:spalte: Meldung) und Farbfolgen des Terminals in der Bauausgabe.
COMPILER_LINE = re.compile(r'^[^\s:]+:\d+:\d+: ')
ANSI_SEQUENCE = re.compile(r'\x1b\[[0-9;?]*[A-Za-z]')
# So viele Ortszeilen eines gescheiterten Baus druckt der Packer einzeln.
COMPILER_LINES = 20


def failure_lines(text):
    """(Ortszeilen, Zusammenfassung) einer gescheiterten Bauausgabe: jede Zeile der Form pfad:zeile:spalte: (höchstens
    COMPILER_LINES, ohne Farbfolgen) und die letzten fünf Zeilen, mit „ | “ verbunden. Fennel schreibt nach der
    Ortszeile bis zu sechs Zeilen Rat; ohne die Ortszeilen fehlte im Fehler genau die Stelle."""
    lines = [ANSI_SEQUENCE.sub('', line) for line in text.splitlines()]
    located = [line for line in lines if COMPILER_LINE.match(line)][:COMPILER_LINES]
    return located, ' | '.join(lines[-5:])[:1600]


def run_command(command, output_path=None, **kwargs):
    """Eigene Prozessgruppe, begrenzte Fehlerausgabe, auch Enkel bei Abbruch beenden. Mit output_path geht die
    Standardausgabe in diese Datei, und zurück kommt nur die Fehlerausgabe."""
    # Die Datei verhindert volle Pipes und hält Bauausgaben aus dem Fortschrittsprotokoll heraus.
    with tempfile.TemporaryFile(dir=scratch) as output:
        child = None
        target = open(output_path, 'wb') if output_path else output
        try:
            # Kein Signal zwischen Anlegen des Kindes und Merken seiner PID verlieren.
            with blocked_signals():
                child = subprocess.Popen(command, stdout=target, stderr=output if output_path else subprocess.STDOUT,
                                         start_new_session=True,
                                         preexec_fn=lambda: signal.pthread_sigmask(signal.SIG_UNBLOCK, SIGNALS),
                                         **kwargs)
            status = child.wait()
            output.seek(0)
            text = output.read().decode('utf-8', errors='replace')
            if status:
                located, detail = failure_lines(text)
                # Jede Ortszeile als eigene Zeile vor dem Fehler.
                for line in located:
                    print(line, flush=True)
                raise ValueError(f'{command[0]}: Status {status}: {detail}')
            return text
        finally:
            if output_path:
                target.close()
            if child is not None:
                with blocked_signals():
                    stop_group(child)


def leader_done(pid):
    """Ob der Leiter beendet ist, ohne ihn einzusammeln: Als Zombie hält er die Nummer seiner Gruppe fest."""
    try:
        return os.waitid(os.P_PID, pid, os.WEXITED | os.WNOHANG | os.WNOWAIT) is not None
    except ChildProcessError:
        return True


def stop_group(child):
    """Läuft das Kind noch (Abbruch), bekommt seine Gruppe SIGTERM und CHILD_GRACE Sekunden zum Aufräumen (build.sh
    gibt seine Sperre frei). Danach trifft SIGKILL die eigens angelegte Gruppe, auch nach Ende ihres Leiters (Enkel,
    die SIGTERM übergehen oder übrig blieben); erst dann wird der Leiter eingesammelt."""
    if not leader_done(child.pid):
        try:
            os.killpg(child.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        deadline = time.monotonic() + CHILD_GRACE
        for _ in range(int(CHILD_GRACE / 0.02) + 1):
            if leader_done(child.pid) or time.monotonic() >= deadline:
                break
            time.sleep(0.02)
    try:
        os.killpg(child.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    child.wait()


def process_start(pid):
    """Startzeit eines Prozesses (Feld 22 von /proc/<pid>/stat), None, wenn es ihn nicht gibt. Jeder andere Fehler
    (fehlendes Recht, kein /proc) geht als OSError an den Aufrufer: Er heißt nicht „tot“."""
    try:
        text = Path(f'/proc/{pid}/stat').read_text()
    except (FileNotFoundError, ProcessLookupError):
        return None
    return text[text.rfind(')') + 2:].split()[19]


def owner_text():
    """Inhalt der Datei owner: PID, Startzeit und PID-Namensraum dieses Packers; None ohne lesbares /proc (dann bleibt
    die Bühne ohne owner, und kein späterer Lauf räumt sie ab)."""
    try:
        start = process_start(os.getpid())
        namespace = os.readlink('/proc/self/ns/pid')
    except OSError:
        return None
    return f'{os.getpid()} {start} {namespace}\n' if start else None


def remove_orphan_stages(folder):
    """Bühnen früherer Läufe im Zielordner folder, deren Besitzer sicher nicht mehr lebt (SIGKILL, Absturz): owner nennt PID, Startzeit und
    Namensraum. Tot heißt: /proc/<pid>/stat fehlt, oder die Startzeit weicht ab (neuer Prozess mit derselben Nummer).
    Ohne lesbare owner, aus einem anderen PID-Namensraum (Container), bei jedem anderen Lesefehler und ohne /proc
    bleibt eine Bühne stehen."""
    try:
        own_namespace = os.readlink('/proc/self/ns/pid')
    except OSError:
        return
    for stage in folder.glob(STAGE_PREFIX + '*'):
        owner = stage / OWNER_FILE
        try:
            if stage.is_symlink() or not stage.is_dir() or owner.is_symlink() or not owner.is_file():
                continue
            pid, start, namespace = owner.read_text().split()
            if namespace != own_namespace or process_start(int(pid)) == start:
                continue
        except (OSError, ValueError):
            continue
        shutil.rmtree(stage, ignore_errors=True)


def make_parents(folder):
    """Legt die fehlenden Ordner bis folder an und liefert die neu angelegten (oberster zuerst). Ein Vorfahr, der kein
    Ordner oder nicht beschreibbar ist, ergibt einen lesbaren Fehler statt der Meldung des Systems (Errno)."""
    missing = []
    current = folder
    while not current.exists() and not current.is_symlink() and current.parent != current:
        missing.append(current)
        current = current.parent
    if not current.is_dir():
        raise ValueError(f'{current}: kein Ordner; anderen Zielordner wählen')
    if not os.access(current, os.W_OK | os.X_OK):
        raise ValueError(f'{current}: Zielordner ist nicht beschreibbar; anderen Ordner wählen')
    created = []
    for path in reversed(missing):
        try:
            path.mkdir()
        except FileExistsError:
            # Ein Glied „..“ (a/fehlt/../b) nennt einen Ordner, den es nach dem Anlegen davor schon gibt.
            if path.is_dir():
                continue
            remove_empty(created)
            raise ValueError(f'{path}: kein Ordner; anderen Zielordner wählen') from None
        except OSError as error:
            remove_empty(created)
            raise ValueError(f'{path}: Ordner lässt sich nicht anlegen ({error.strerror})') from None
        created.append(path)
    return created


def remove_empty(created):
    """Nimmt beim Scheitern die eben angelegten Ordner wieder fort, soweit sie leer sind (unterster zuerst)."""
    for path in reversed(created):
        try:
            path.rmdir()
        except OSError:
            pass


def package_folder(path):
    """Ob path ein Paket der Engine ist (MANIFEST.txt mit MARKER in der ersten Zeile)."""
    try:
        with open(os.path.join(path, 'MANIFEST.txt'), encoding='utf-8', errors='replace') as file:
            return file.readline().rstrip('\n') == MARKER
    except OSError:
        return False


def tree_size(path, skip=()):
    """Bytes der Dateien unter path ohne Verweise; Ordner mit einem Namen aus skip (nur oberste Ebene) und Pakete
    (package_folder) zählen nicht. Unlesbares wird übersprungen."""
    total = 0
    for root, directories, files in os.walk(path):
        directories[:] = [name for name in directories
                          if not (root == str(path) and name in skip)
                          and not package_folder(os.path.join(root, name))]
        for name in files:
            try:
                info = os.lstat(os.path.join(root, name))
            except OSError:
                continue
            if not os.path.islink(os.path.join(root, name)):
                total += info.st_size
    return total


def check_space(project, folder):
    """Grobe Probe in Schritt 1: Shader, Skripte, das Projekt ohne build/ und Pakete und SPACE_RESERVE müssen im
    Zielordner folder frei sein (dort liegt die Bühne; ein altes Paket geht erst nach dem Tausch fort)."""
    needed = tree_size('build/shaders') + tree_size('build/scripts') + tree_size(project, skip=('build',)) + SPACE_RESERVE
    free = shutil.disk_usage(folder).free
    if free < needed:
        raise ValueError(f'zu wenig freier Platz unter {folder}: {free // 1_000_000} MB frei, '
                         f'rund {needed // 1_000_000} MB nötig')


def digest(path):
    with path.open('rb') as file:
        return hashlib.file_digest(file, 'sha256').hexdigest()


def step(number, name):
    print(f'Schritt {number}/6 {name}', flush=True)


def empty_folder(target):
    """Ob target ein leerer Ordner (kein Verweis) ist: Er gilt wie ein fehlendes Ziel."""
    return target.is_dir() and not target.is_symlink() and not any(target.iterdir())


def validate_target(target, name):
    """Ein Ziel fehlt, ist ein leerer Ordner oder ein beschreibbares Paket dieses Projekts (Marke, Zeile Projekt:)."""
    if target.is_symlink():
        raise ValueError(f'{target}: Ziel ist ein Symlink')
    if not target.exists() or empty_folder(target):
        return
    marker = target / 'MANIFEST.txt'
    if not target.is_dir() or marker.is_symlink() or not marker.is_file():
        raise ValueError(f'{target}: kein eigenes Paket (MANIFEST.txt fehlt)')
    with marker.open(encoding='utf-8', errors='replace') as file:
        if file.readline().rstrip('\n') != MARKER:
            raise ValueError(f'{target}: keine gültige Paketmarke')
        owner = file.readline().rstrip('\n')
    if owner != f'Projekt: {name}':
        raise ValueError(f'{target}: Paket eines anderen Projekts ({owner.removeprefix("Projekt: ")}); anderes Ziel '
                         'wählen oder den Ordner selbst löschen')
    # Ersetzen verschiebt den Ordner und löscht darin; ohne Schreibrecht scheiterte das erst nach dem Packen.
    for path in [target, *(p for p in target.rglob('*') if p.is_dir() and not p.is_symlink())]:
        if not os.access(path, os.W_OK | os.X_OK):
            raise ValueError(f'{path}: vorhandenes Paket ist schreibgeschützt; Schreibrecht geben '
                             f'(chmod -R u+w) oder anderes Ziel wählen')


def foreign_files(target):
    """Dateien und Verweise im vorhandenen Paket target, die sein MANIFEST.txt nicht nennt (außer dem Manifest selbst),
    etwa dort abgelegte Spielstände oder Fotos. Das Ersetzen würfe sie mit dem alten Paket fort."""
    if not target.is_dir() or empty_folder(target):
        return []
    listed = set()
    for line in (target / 'MANIFEST.txt').read_text(encoding='utf-8', errors='replace').splitlines():
        match = re.fullmatch(r'[0-9a-f]{64}  (.+)', line)
        if match:
            listed.add(match.group(1))
    found = []
    def unreadable(error):
        raise ValueError(f'{error.filename}: im vorhandenen Paket nicht lesbar; Rechte prüfen, dann erneut packen')

    for root, directories, files in os.walk(target, onerror=unreadable):
        for name in sorted(files) + sorted(d for d in directories if os.path.islink(os.path.join(root, d))):
            relative = os.path.relpath(os.path.join(root, name), target)
            if relative != 'MANIFEST.txt' and relative not in listed:
                found.append(relative)
    return sorted(found)


def publish(stage, target, name):
    """Linux renameat2: kein Zwischenzustand ohne altes oder neues Paket, kein Überschreiben fremder Ziele."""
    validate_target(target, name)
    # NOREPLACE schützt ein inzwischen neu angelegtes Ziel; EXCHANGE tauscht zwei geprüfte Ordner.
    flag = 2 if target.exists() else 1
    libc = ctypes.CDLL(None, use_errno=True)
    rename = libc.renameat2
    rename.argtypes = [ctypes.c_int, ctypes.c_char_p, ctypes.c_int, ctypes.c_char_p, ctypes.c_uint]
    rename.restype = ctypes.c_int
    if rename(-100, os.fsencode(stage), -100, os.fsencode(target), flag):
        error = ctypes.get_errno()
        raise OSError(error, os.strerror(error), str(target))


def copy_item(source, destination, ancestors=()):
    """Asset-Verweise auflösen, Verweisschleifen vor dem Lesen abweisen."""
    resolved = source.resolve()
    if resolved in ancestors:
        raise ValueError(f'{source}: Verweisschleife')
    if source.is_dir():
        destination.mkdir(parents=True, exist_ok=True)
        for path in sorted(source.iterdir()):
            # Blender-Dateien und Reste von Zwischendateien (<ziel>.<prozess>.<zähler>.new) kommen nicht mit.
            if path.suffix in {'.blend', '.blend1'} or re.search(r'\.\d+\.new$', path.name):
                continue
            copy_item(path, destination / path.name, (*ancestors, resolved))
    elif source.is_file():
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, destination)
    else:
        raise ValueError(f'{source}: reguläre Datei oder Verzeichnis erwartet')


def script_allowed(path):
    """Engine-Skripte ohne Prüfskripte, Spielwiesen, Messungen und Prüfhilfen *_probe."""
    return (not path.name.startswith(('test_', 'bench_', 'play_')) and not path.stem.endswith('_probe')
            and path.name not in EXCLUDED_SCRIPTS)


def read_config(project):
    """Die Projektdatei als Liste von (Schlüssel, Wert) in Dateifolge; Kommentare und Zeilen ohne = fehlen. Der Wert ist
    wie in project.f90 der Rest der Zeile ohne Leerraum an den Enden."""
    entries = []
    for line in (project / 'project.game').read_text(encoding='utf-8').splitlines():
        stripped = line.strip()
        split = stripped.find('=')
        if not stripped or stripped.startswith('#') or split < 1:
            continue
        entries.append((stripped[:split].strip(), stripped[split + 1:].strip()))
    return entries


def config_value(entries, key):
    """Der letzte Wert des Schlüssels (wie die Engine: später gewinnt) oder None."""
    value = None
    for name, text in entries:
        if name == key:
            value = text
    return value


def scene_directories(project):
    """Die Verzeichnisse mit Szenendateien, Vorlagen und Materialdateien, die ein Paket mitnimmt: scenes und prefabs,
    dazu die, die die Projektdatei unter scenes nennt, und materials. Nur Namen im Projekt (kein absoluter Pfad, kein
    ..)."""
    names = ['scenes', 'prefabs']
    for key, text in read_config(project):
        if key == 'scenes':
            names = names + text.split()
    names.append('materials')
    result = []
    for name in names:
        parts = [part for part in name.split('/') if part not in ('', '.')]
        if not parts or '..' in parts or name.startswith('/'):
            raise ValueError(f'project.game: scenes {name}: Verzeichnis im Projekt erwartet')
        clean = '/'.join(parts)
        if clean not in result:
            result.append(clean)
    return result


def licenses():
    """Die beigelegten Lizenzen (Quelle, Name unter licenses/): die der Engine und jede Lizenzdatei unter assets/
    (Schriften, Nachschlagetabellen)."""
    result = [(Path('LICENSE.md'), 'LICENSE.md')]
    for path in sorted(Path('assets').rglob('*LICENSE*')):
        if path.is_file():
            result.append((path, '-'.join(path.relative_to('assets').parts)))
    return result


def prefixes(base, relative):
    """Die Pfade base/a, base/a/b, … zu den Gliedern von relative."""
    path, result = Path(base), []
    for part in Path(relative).parts:
        path = path / part
        result.append(path)
    return result


def outside_links(project):
    """Verweise unter assets/ und den Szenenordnern eines Projekts, die aus dem Projekt hinausführen und nicht im assets/
    der Engine enden: [(Verweis, aufgelöstes Ziel)]. Der Packer löst Verweise auf (copy_item); so geriete sonst Fremdes
    in das Paket. Ketten zählen mit ihrem letzten Ziel, Verweise auf Verzeichnisse ebenso; was im Projekt oder in den
    Engine-Assets liegt, wird weiter durchsucht."""
    root, engine = project.resolve(), Path('assets').resolve()
    found, seen = [], set()
    def allowed(target):
        return target.is_relative_to(root) or target.is_relative_to(engine)
    def walk(path):
        if path.is_symlink():
            target = path.resolve()
            if not allowed(target):
                found.append((path, target))
                return
        if path.is_dir():
            real = path.resolve()
            if real in seen:
                return
            seen.add(real)
            for child in sorted(path.iterdir()):
                walk(child)
    for name in ('assets', *scene_directories(project)):
        # Ein mehrteiliger Szenenordner (scenes = a/b/c) mit verlinkten Zwischenordnern: jedes verlinkte Glied zählt wie
        # ein Verweis, nicht nur das erste; das letzte Glied prüft walk.
        outside = next(((path, path.resolve()) for path in prefixes(project, Path(name).parent)
                        if path.is_symlink() and not allowed(path.resolve())), None)
        if outside is not None:
            found.append(outside)
            continue
        if (project / name).exists() or (project / name).is_symlink():
            walk(project / name)
    return found


def linked_part(base, relative):
    """Das erste Glied von base/relative unterhalb von base, das ein Verweis ist, oder None."""
    path = Path(base)
    for part in Path(relative).parts:
        path = path / part
        if path.is_symlink():
            return path
    return None


def stem_name(name):
    snake = ''.join('_' + letter.lower() if letter.isupper() else letter for letter in name)
    return snake[1:] if snake.startswith('_') else snake


def declares_component(path, stem):
    """Ob die Fennel-Quelle mit `(component Name …)` die Art dieses Dateinamens anlegt."""
    match = re.search(r'(?m)^\s*\(component\s+([A-Z][A-Za-z0-9]*)\b', path.read_text(encoding='utf-8', errors='replace'))
    return bool(match and stem_name(match.group(1)) == stem)


def project_script_allowed(project, path):
    """Der Ausschluss test*/bench_*/play_* gilt direkt in `scripts/` eines Projekts, außer die Datei ist ein Verhalten:
    Sie legt mit `(component Name …)` die Art an, deren Name zum Dateinamen passt. Außerhalb von `scripts/`
    (Verhaltensordner wie components/) gilt er nie; das prüft der Aufrufer."""
    if not path.name.startswith(('test_', 'bench_', 'play_')):
        return True
    source = project / 'scripts' / (path.stem + '.fnl')
    return source.is_file() and declares_component(source, path.stem)


def project_sources(project):
    """Alle Fennel-Quellen des Projekts (Projektpfade, sortiert) ohne ausgenommene Ordner, Punktordner und Verweise:
    dieselbe Suche wie scripts/behavior_files.fnl."""
    result = []
    for directory, folders, files in os.walk(project, followlinks=False):
        folders[:] = sorted(name for name in folders
                            if not name.startswith('.') and name not in EXCLUDED_PROJECT_DIRS)
        for name in sorted(files):
            path = Path(directory) / name
            if path.suffix == '.fnl' and not path.is_symlink():
                result.append(path.relative_to(project).as_posix())
    return sorted(result)


def compile_project(project, destination):
    """Übersetzt die Fennel-Quellen des Projekts nach destination (build/project/<Name> der Bühne) wie build.sh die
    der Engine: dieselben erlaubten Namen, automatischen Importe und Makropfade. scripts/*.fnl ohne Prüfskripte
    (project_script_allowed) und jede Verhaltensquelle außerhalb von scripts/ behalten ihren Projektpfad; dazu
    scripts/_project_behaviors.lua, die Dateiliste der Verhalten für das Paket (behavior_files.fnl, release-files)."""
    sources = project_sources(project)
    allowed = run_command(['luajit', 'tools/fennel_globals.lua']).strip()
    # Fennel aus vendor/ (in einer Installation dort), sonst das des Systems; wie tools/fennel_globals.lua.
    lua_env = dict(os.environ, LUA_PATH='vendor/?.lua;' + os.environ.get('LUA_PATH', ';'))
    for relative in sources:
        path = Path(relative)
        if path.name.endswith('-macros.fnl'):
            continue
        if path.parent == Path('scripts') and not project_script_allowed(project, path):
            continue
        target = destination / path.with_suffix('.lua')
        target.parent.mkdir(parents=True, exist_ok=True)
        run_command(['lua', 'tools/fennel_compile.lua', '--layer-names', 'build/scripts/_layer_names.lua',
                     '--add-macro-path', f'{project}/scripts/?.fnl', '--add-macro-path', 'scripts/?.fnl',
                     '--globals-only', allowed, '--compile', str(project / path)], output_path=target, env=lua_env)
        # Fennel übersetzt auch, was LuaJIT nicht lädt (zu viele lokale Namen); das fiele sonst erst beim Start auf.
        run_command(['luajit', '-bl', str(target)], output_path=os.devnull)
    listing = destination / 'scripts/_project_behaviors.lua'
    listing.parent.mkdir(parents=True, exist_ok=True)
    listing.write_text('-- Erzeugte Quelldateiliste für Verhalten (package_project.py).\nreturn {'
                       + ','.join('"' + path.replace('\\', '\\\\').replace('"', '\\"') + '"' for path in sources)
                       + '}\n')


def package_items(project, program):
    """Die einzige Liste der kopierten Teile außer den übersetzten Projektskripten (Quelle, Ziel, Teil)."""
    inside = PROJECT_DIR / project.name
    yield program, Path(project.name), 'Programm'
    for directory, pattern, part in ((Path('build/scripts'), '*.lua', 'Skripte'),
                                     (Path('build/shaders'), '*.spv', 'Shader')):
        files = sorted(directory.glob(pattern))
        if not files:
            raise ValueError(f'{directory}: Paketbestand fehlt; zuerst ./build.sh')
        for path in files:
            if part == 'Shader' or script_allowed(path):
                yield path, path, part
    for path in sorted(Path('assets').iterdir()):
        if path.name not in EXCLUDED_ASSETS:
            yield path, path, 'Engine-Assets'
    yield project / 'project.game', inside / 'project.game', 'Projekt'
    for name in ('assets', *scene_directories(project)):
        if (project / name).is_dir():
            yield project / name, inside / name, 'Projekt'
    # Herkunft der Assets, Lizenzen und weitere Texte an der Projektwurzel (SOURCES.md, LICENSE, COPYING).
    for path in sorted({*project.glob('*.md'), *project.glob('LICENSE*'), *project.glob('COPYING*')}):
        if path.is_file():
            yield path, inside / path.name, 'Projekt'
    for source, name in licenses():
        yield source, Path('licenses') / name, 'Beilagen'


def required_modules(text, fennel=False):
    """Liest nur literale require-Aufrufe, ohne Kommentare oder Zeichenketten als Code zu deuten."""
    token = re.compile(r'''--\[(=*)\[.*?\]\1\]|--[^\n]*|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|\[(=*)\[.*?\]\2\]|[A-Za-z_][\w.-]*|[^\s]''', re.DOTALL)
    tokens = []
    for match in token.finditer(text):
        value = match[0]
        if not fennel and value.startswith('--'):
            continue
        # Fennel-Kommentare bis zum Zeilenende separat überspringen (Semikolon ist in Lua gültiger Code).
        tokens.append((value, match.start()))
    if fennel:
        # Ein Semikolon in einer Zeichenkette ist bereits Teil eines einzigen Tokens.
        filtered, end = [], -1
        for value, start in tokens:
            if start < end:
                continue
            if value == ';':
                end = text.find('\n', start)
                if end < 0:
                    end = len(text)
            else:
                filtered.append((value, start))
        tokens = filtered
    values = [value for value, _ in tokens]
    for index, value in enumerate(values):
        if value != 'require':
            continue
        tail = values[index + 1:index + 4]
        if tail and tail[0] == '(':
            tail = tail[1:]
        if not tail:
            continue
        value = tail[0]
        if value.startswith(('"', "'")):
            yield value[1:-1]
        elif value.startswith('['):
            match = re.fullmatch(r'\[(=*)\[(.*?)\]\1\]', value, re.DOTALL)
            if match:
                yield match[2]
        elif fennel and value == ':' and len(tail) > 1:
            yield tail[1]


def check_play_dependencies(stage):
    engine_scripts = stage / 'build/scripts'
    for path in sorted(stage.rglob('*')):
        if path.suffix not in {'.lua', '.fnl'} or not path.is_file():
            continue
        # Spielwiesen sind Skripte der Engine; ein Projektmodul components/play_sound.lua ist ein Verhalten und bleibt.
        if path.name.startswith('play_') and path.is_relative_to(engine_scripts):
            raise ValueError(f'{path.relative_to(stage)}: Spielwiese im Paket')
        for name in required_modules(path.read_text(), path.suffix == '.fnl'):
            if name.startswith('play_'):
                raise ValueError(f'{path.relative_to(stage)} verlangt {name} (Spielwiese)')


def part_sizes(stage, name):
    sizes = dict.fromkeys(SIZE_LIMITS, 0)
    for path in stage.rglob('*'):
        if not path.is_file():
            continue
        relative = path.relative_to(stage)
        if relative == Path(name):
            part = 'Programm'
        elif relative.is_relative_to(PROJECT_DIR) or relative.is_relative_to(Path('build') / PROJECT_DIR):
            part = 'Projekt'
        elif relative.is_relative_to('build/shaders'):
            part = 'Shader'
        elif relative.is_relative_to('build/scripts'):
            part = 'Skripte'
        elif relative.is_relative_to('assets'):
            part = 'Engine-Assets'
        else:
            part = 'Beilagen'
        sizes[part] += path.stat().st_size
    return sizes


def check_sizes(stage, name, skip=()):
    """Größenwächter der Prüfgruppe: FEHLER ab der Grenze, WARNUNG ab 90 %; Teile aus skip zählen nicht."""
    failed = False
    for part, size in part_sizes(stage, name).items():
        limit = SIZE_LIMITS[part]
        if part in skip:
            continue
        if size >= limit:
            print(f'FEHLER: Paketteil {part} hat {size} von {limit} Bytes')
            failed = True
        elif size >= limit * 0.9:
            print(f'WARNUNG: Paketteil {part} hat {size} von {limit} Bytes (≥ 90 %)')
    if failed:
        raise ValueError('Paket überschreitet die Größengrenzen')


def installed():
    """Ob der Packer in einer Installation läuft (build.sh install: build/version, kein build.sh)."""
    return Path('build/version').is_file() and not Path('build.sh').exists()


def dist_program():
    env = dict(os.environ, PROFILE='dist')
    run_command(['./build.sh'], env=env)
    output = run_command(['./build.sh', 'fen', '--runner', 'echo'], env=dict(env, FPM_COMMAND='run'))
    programs = [Path(line.strip()) for line in output.splitlines() if line.strip().endswith('/app/fen')]
    if not programs or not os.access(programs[-1], os.X_OK):
        raise ValueError('Programm im Profil dist nicht gefunden')
    return programs[-1]


def export_options(args):
    """Kommandozeile vor Projektdatei vor Vorgabe <Projekt>/dist/<Name>. Ziel ist immer ein Ordner mit Starter; die
    Schlüssel export-target, export-form und export-fennel erlauben nur diese eine Form."""
    entries = read_config(args.project)
    for key, allowed in (('export-target', 'native'), ('export-form', 'folder'), ('export-fennel', 'off')):
        value = config_value(entries, key)
        if value is not None and value != allowed:
            raise ValueError(f'{key}: {value!r}; erlaubt: {allowed}')
    if args.destination is not None:
        return args.destination
    path = config_value(entries, 'export-path')
    if path is None:
        return args.project / 'dist' / args.project.name
    if not path:
        raise ValueError('export-path: leerer Pfad; Zielordner angeben oder die Zeile entfernen')
    return args.project / Path(path)


def package(args):
    project = args.project
    step(1, 'Prüfen')
    if not re.fullmatch(r'[a-zA-Z0-9_-]+', project.resolve().name) or project.resolve().name in RESERVED_NAMES:
        raise ValueError(f'{project}: Projektordner braucht einen Namen aus Buchstaben, Ziffern, _ und - '
                         f'(nicht {", ".join(sorted(RESERVED_NAMES))})')
    if project.is_symlink():
        raise ValueError('Projektwurzel darf kein Symlink sein')
    if not (project / 'project.game').is_file():
        raise ValueError(f'{project}: project.game fehlt (kein Projekt)')
    # Der Name des Projekts gilt auch für ein Projekt, das als „.“ oder mit „..“ genannt ist.
    project = args.project = Path(os.path.normpath(project.absolute()))
    target = export_options(args)
    if args.program is None and installed():
        # In einer Installation baut nichts; das Paket nimmt ihr Programm.
        args.program = Path('fen').absolute()
    if args.program is not None and not (args.program.is_file() and os.access(args.program, os.X_OK)):
        raise ValueError(f'{args.program}: kein ausführbares Programm')
    # Was ganz ins Paket kommt (assets/, Szenenordner), folgt keinem Verweis aus dem Projekt hinaus, außer in die Assets
    # der Engine.
    links = outside_links(project)
    if links:
        shown = '; '.join(f'{path} -> {target}' for path, target in links[:5])
        raise ValueError(f'Verweis führt aus dem Projekt hinaus: {shown}' + (f' (und {len(links) - 5} weitere)' if len(links) > 5 else '')
                         + '; erlaubt sind Ziele im Projekt und unter assets/ der Engine (die Datei selbst ins Projekt legen)')
    validate_target(target, project.name)
    # Kein Paket über seine Quellen oder über die Bühne schreiben, auch mit gefälschter Marke.
    resolved = target.resolve()
    if project.resolve().is_relative_to(resolved):
        raise ValueError(f'{target}: Ziel überlappt Projektwurzel {project}')
    # Ein Exportordner im Projekt ist erlaubt, Quellen und erklärte Szenenordner bleiben geschützt.
    sources = [project / name for name in ('assets', 'scripts', 'tools', 'materials', 'project.game',
                                           *scene_directories(project))]
    sources.extend(path for path in project.iterdir() if path.is_file())
    for source in (*sources, Path('assets'), Path('tools'), Path('scripts'), Path('build/tmp'),
                   Path('build/scripts'), Path('build/shaders')):
        if resolved.is_relative_to(source.resolve()) or source.resolve().is_relative_to(resolved):
            # Ziele unter build/tmp sind erlaubt, aber niemals build/tmp selbst oder dessen Eltern.
            if source == Path('build/tmp') and resolved != source.resolve() and resolved.is_relative_to(source.resolve()):
                continue
            raise ValueError(f'{target}: Ziel überlappt Quellen oder Bauverzeichnis {source}')
    # Ein altes Paket, in dem Spielstände, Fotos oder andere fremde Dateien liegen, wird nicht still samt diesen ersetzt.
    foreign = foreign_files(target)
    if foreign:
        shown = ', '.join(foreign[:3]) + (f' (und {len(foreign) - 3} weitere)' if len(foreign) > 3 else '')
        raise ValueError(f'{target}: enthält Dateien, die nicht zum Paket gehören: {shown}; beim Ersetzen gingen sie '
                         'verloren. Verschieben oder löschen, dann erneut packen')
    for source, _ in licenses():
        if not source.is_file():
            raise ValueError(f'{source} fehlt; Lizenzdateien zuerst bereitstellen')
    # Schreibrecht vor dem Bauen, nicht erst beim Veröffentlichen nach einer Minute Arbeit; was hier für das Ziel
    # angelegt wird, geht beim Scheitern wieder fort.
    created = make_parents(target.parent)
    try:
        remove_orphan_stages(target.parent)
        check_space(project, target.parent)
        build_package(args, project, target)
    except BaseException:
        remove_empty(created)
        raise


def build_package(args, project, target):
    """Schritte 2 bis 6 in einer eigenen Bühne neben dem Ziel, danach die atomare Veröffentlichung."""
    global scratch
    try:
        build_stage(args, project, target)
    finally:
        scratch = None


def build_stage(args, project, target):
    global scratch
    with tempfile.TemporaryDirectory(prefix=STAGE_PREFIX, dir=target.parent) as directory:
        scratch = directory
        owner = owner_text()
        if owner:
            (Path(directory) / OWNER_FILE).write_text(owner)
        stage = Path(directory) / 'package'
        stage.mkdir()
        step(2, 'Bauen')
        program = args.program if args.program is not None else dist_program()
        items = list(package_items(project, program))
        step(3, 'Skripte')
        for source, destination, part in items:
            if part in {'Programm', 'Skripte'}:
                copy_item(source, stage / destination)
        compile_project(project, stage / 'build' / PROJECT_DIR / project.name)
        step(4, 'Shader')
        for source, destination, part in items:
            if part == 'Shader':
                copy_item(source, stage / destination)
        step(5, 'Assets')
        for source, destination, part in items:
            if part in {'Engine-Assets', 'Beilagen', 'Projekt'}:
                copy_item(source, stage / destination)
        # Knotengruppen, die mitgepackte Materialien aufrufen (auch nur über eine andere Gruppe), kommen mit, auch aus
        # Ordnern, die das Paket sonst nicht nimmt; was fehlt, nennt die Warnung unten.
        images_missing = []
        groups_missing = material_groups(project, stage, images_missing)
        starter = STARTER.read_text().replace('@NAME@', project.name)
        (stage / 'start.sh').write_text(starter)
        (stage / 'start.sh').chmod(0o755)
        step(6, 'Paket prüfen')
        check_play_dependencies(stage)
        missing = material_parents(project, stage)
        for path, parent in missing[:10]:
            print(f'WARNUNG: {path} nennt das Elternmaterial {parent}; die Datei fehlt im Paket')
        if len(missing) > 10:
            print(f'WARNUNG: {len(missing) - 10} weitere fehlende Elternmaterialien')
        for path, group in groups_missing[:10]:
            print(f'WARNUNG: {path} nennt die Knotengruppe {group}; die Datei fehlt im Paket')
        if len(groups_missing) > 10:
            print(f'WARNUNG: {len(groups_missing) - 10} weitere fehlende Knotengruppen')
        # Bilder einer nachgeholten Gruppe (ihr Ordner kommt nicht mit): sonst fehlten sie still.
        for path, image in images_missing[:5]:
            print(f'WARNUNG: Knotengruppe {path} nennt das Bild {image}; die Datei fehlt im Paket')
        if len(images_missing) > 5:
            print(f'WARNUNG: {len(images_missing) - 5} weitere fehlende Bilder von Knotengruppen')
        entries = [f'{digest(p)}  {p.relative_to(stage)}' for p in sorted(stage.rglob('*')) if p.is_file()]
        (stage / 'MANIFEST.txt').write_text(MARKER + f'\nProjekt: {project.name}\n'
                                          'SHA-256 (ohne dieses Manifest):\n' + '\n'.join(entries) + '\n')
        for path in [stage, *stage.rglob('*')]:
            path.chmod(0o755 if path.is_dir() or path.stat().st_mode & 0o111 else 0o644)
        sizes = part_sizes(stage, project.name)
        # Nach dem Tausch liegt das alte eigene Paket in der eigenen Bühne und wird dort abgeräumt.
        # Ab hier ist Veröffentlichung abgeschlossen; ein Signal darf nicht mehr „altes Paket unverändert“ melden.
        with blocked_signals():
            publish(stage, target, project.name)
            for number in SIGNALS:
                signal.signal(number, signal.SIG_IGN)
    for name, size in sizes.items():
        print(f'Teil {name} {size}')
    megabytes = f'{sum(sizes.values()) / 1_000_000:.1f}'.replace('.', ',')
    print(f'Paket: {target} ({megabytes} MB), Start mit {target}/start.sh')


def line_words(line):
    """Die Wörter einer Zeile wie der Leser der Engine (scripts/text_lines.fnl, lex): getrennt durch Leerzeichen und
    Tabulatoren; `#` beginnt einen Kommentar nur am Anfang eines Worts; Anführungszeichen am Wortanfang, hinter `=` oder
    `@` umschließen Leerraum und kennen \\" \\\\ und \\n. Ein Wort ist (Teil vor den Anführungszeichen, Inhalt) bzw. (Wort,
    None). Eine Zeile, die der Leser ablehnt, liefert None."""
    words, pos, size = [], 0, len(line)
    while True:
        while pos < size and line[pos] in ' \t':
            pos += 1
        if pos >= size or line[pos] == '#':
            return words
        start = pos
        while pos < size and line[pos] not in ' \t"':
            pos += 1
        prefix = line[start:pos]
        if pos >= size or line[pos] != '"':
            words.append((prefix, None))
            continue
        if not (prefix in ('', '@') or prefix.endswith('=')):
            return None
        pos += 1
        parts = []
        while True:
            if pos >= size:
                return None
            char = line[pos]
            if char == '"':
                pos += 1
                break
            if char == '\\':
                escaped = line[pos + 1] if pos + 1 < size else None
                if escaped not in ('"', '\\', 'n'):
                    return None
                parts.append('\n' if escaped == 'n' else escaped)
                pos += 2
                continue
            parts.append(char)
            pos += 1
        if pos < size and line[pos] not in ' \t':
            return None
        words.append((prefix, ''.join(parts)))


def field_value(words, key):
    """Der Wert des Felds key=… unter den Wörtern (ohne Anführungszeichen) oder None."""
    for prefix, quoted in words:
        if prefix.startswith(key + '='):
            return quoted if quoted is not None else prefix[len(key) + 1:]
    return None


def material_parents(project, stage):
    """Elternmaterialien, die im Paket fehlen: je Zeile `parent path=…` einer mitgepackten Materialdatei wird geprüft,
    ob die Datei im Paket liegt. Ein Elternmaterial außerhalb der mitgenommenen Ordner fällt sonst still auf die glb
    zurück. Liefert [(Datei, Elternpfad)] im Projekt; schreibt nichts."""
    root = stage / PROJECT_DIR / project.name
    missing = []
    if not root.is_dir():
        return missing
    for path in sorted(root.rglob('*.material')):
        for line in path.read_text(encoding='utf-8', errors='replace').splitlines():
            words = line_words(line)
            if not words or words[0] != ('parent', None):
                continue
            parent = field_value(words[1:], 'path')
            if parent and not (root / parent).is_file():
                missing.append((path.relative_to(root), parent))
    return missing


NODEGROUP_SUFFIX = '.nodegroup'


def node_paths(text):
    """Je Knotenzeile (`node <Name> <Art> … path=…`) eines Material- oder Gruppentexts (Art, Pfad), Wörter wie der
    Leser der Engine (line_words). Die Art darf in Anführungszeichen stehen (`node a "nodegroup" …`)."""
    found = []
    for line in text.splitlines():
        words = line_words(line)
        if words and len(words) >= 3 and words[0] == ('node', None):
            prefix, quoted = words[2]
            kind = quoted if quoted is not None and prefix == '' else (prefix if quoted is None else None)
            if kind:
                fields = ('path', 'path-b') if kind == 'triplanar' else ('path',)
                for field in fields:
                    given = field_value(words[3:], field)
                    if given:
                        found.append((kind, given))
    return found


def nodegroup_calls(text):
    """Die Pfade der Aufrufe von Knotengruppen (`node <Name> nodegroup … path=…`) in einem Material- oder Gruppentext."""
    return [given for kind, given in node_paths(text) if kind == 'nodegroup']


def material_groups(project, stage, images=None):
    """Knotengruppen ins Paket: Jede Gruppe, die eine mitgepackte Material- oder Gruppendatei aufruft (auch nur über
    eine andere Gruppe), kommt mit, auch aus einem Ordner, den das Paket sonst nicht nimmt. Was nicht mitkommen kann
    (fehlt im Projekt, nur in der Engine, außerhalb des Projekts, hinter einem Verweis), ist eine Liste
    [(Datei, Gruppenpfad)] für die Warnung: Im Paket wäre der Aufruf ein Fehler am Knoten. Schreibt nur Gruppen in die
    Bühne. images (eine Liste) nimmt [(Gruppe, Bildpfad)] auf: Bilder (`sample`/`texture path=`) einer so nachgeholten
    Gruppe, die nicht im Paket liegen; die Gruppe kommt als Text, ihr Ordner nicht."""
    root = stage / PROJECT_DIR / project.name
    source_root = project.resolve()
    missing = []
    if not root.is_dir():
        return missing
    pending = sorted([*root.rglob('*.material'), *root.rglob('*' + NODEGROUP_SUFFIX)])
    seen, carried = set(), []
    while pending:
        path = pending.pop(0)
        if path in seen or not path.is_file():
            continue
        seen.add(path)
        for given in nodegroup_calls(path.read_text(encoding='utf-8', errors='replace')):
            parts = [part for part in given.split('/') if part not in ('', '.')]
            relative = '/'.join(parts)
            inside = bool(parts) and not given.startswith('/') and '..' not in parts
            if inside and (root / relative).is_file():
                pending.append(root / relative)
                continue
            source = (project / relative) if inside else None
            allowed = (inside and relative.endswith(NODEGROUP_SUFFIX)
                       and linked_part(project, relative) is None
                       and source.is_file() and source.resolve().is_relative_to(source_root))
            if not allowed:
                missing.append((path.relative_to(root), given))
                continue
            (root / relative).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(source, root / relative)
            carried.append(root / relative)
            pending.append(root / relative)
    if images is not None:
        for path in carried:
            for kind, given in node_paths(path.read_text(encoding='utf-8', errors='replace')):
                parts = [part for part in given.split('/') if part not in ('', '.')]
                if kind == 'nodegroup' or not parts or given.startswith('/') or '..' in parts:
                    continue
                if not (root / '/'.join(parts)).is_file():
                    images.append((path.relative_to(root), given))
    return missing


class ArgumentParser(argparse.ArgumentParser):
    def error(self, message):
        self.exit(2, f'FEHLER: {message}\n')


def main():
    parser = ArgumentParser(description=__doc__)
    parser.add_argument('project', type=Path)
    parser.add_argument('destination', nargs='?', type=Path)
    parser.add_argument('--program', type=Path, help='vorhandenes Programm statt des Baus im Profil dist')
    args = parser.parse_args()
    # Pfade gelten im Arbeitsverzeichnis des Aufrufs, gearbeitet wird in der Engine-Wurzel.
    start = Path.cwd()
    args.project = start / args.project
    if args.destination is not None:
        args.destination = start / args.destination
    if args.program is not None:
        args.program = start / args.program
    os.chdir(Path(__file__).resolve().parent.parent)
    try:
        with cancellation():
            package(args)
    except (ValueError, OSError, KeyError, TypeError, UnicodeDecodeError, Cancelled) as error:
        print('FEHLER: ' + ' '.join(str(error).splitlines()), file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
