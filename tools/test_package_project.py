#!/usr/bin/env python3
"""Selbsttest des Packers (tools/package_project.py) an erfundenen Projekten unter build/tmp; kein Bau, kein
Engine-Start. Übersetzen und Starten echter Beispiele prüft die Gruppe tools/check/package.sh."""
import argparse
from contextlib import redirect_stdout, redirect_stderr
import io
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import patch

import package_project as pack

ROOT = Path(__file__).resolve().parent.parent


def fake_compile(project, destination):
    """Ersatz für compile_project: eine Übersetzung je Projektskript, ohne Fennel."""
    for relative in pack.project_sources(project):
        path = Path(relative)
        if path.parent != Path('scripts') or pack.project_script_allowed(project, path):
            target = destination / path.with_suffix('.lua')
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text('return {}\n')


class PackageTests(unittest.TestCase):
    def setUp(self):
        (ROOT / 'build/tmp').mkdir(parents=True, exist_ok=True)
        self.temporary = tempfile.TemporaryDirectory(prefix='test-package-project.', dir=ROOT / 'build/tmp')
        self.root = Path(self.temporary.name)
        self.previous = Path.cwd()
        os.chdir(self.root)
        self.addCleanup(self.cleanup)
        self.project = (self.root / 'elsewhere/example').absolute()
        self.args = argparse.Namespace(project=self.project, destination=Path('out').absolute(),
                                       program=Path('program').absolute())
        for name, text in {
            'LICENSE.md': 'Engine-Lizenz\n', 'assets/fonts/Font-LICENSE.txt': 'Schriftlizenz\n',
            'assets/fonts/font.ttf': 'Schrift\n', 'assets/editor/editor.ui': 'nur Editor\n',
            'elsewhere/example/project.game': 'script = scripts/example.fnl\n',
            'elsewhere/example/SOURCES.md': 'Herkunft\n', 'elsewhere/example/COPYING': 'GPL\n',
            'elsewhere/example/LICENSE.txt': 'Lizenz des Projekts\n',
            'elsewhere/example/assets/a.dat': 'Asset\n', 'elsewhere/example/scenes/a.scene': 'scene 1\n',
            'elsewhere/example/scripts/example.fnl': '(print :example)\n',
            'elsewhere/example/scripts/test_example.fnl': '(print :test)\n',
            'build/scripts/engine.lua': 'return {}\n', 'build/scripts/play_probe.lua': 'return {}\n',
            'build/scripts/test_x.lua': 'return {}\n', 'build/scripts/dev_bootstrap.lua': 'return {}\n',
            'build/shaders/a.spv': 'Shader\n', 'program': 'Programm-Attrappe\n',
        }.items():
            self.write(name, text)
        Path('program').chmod(0o755)
        Path('build/tmp').mkdir()
        self.write('tools/package_start.sh.in', (ROOT / pack.STARTER).read_text())

    def cleanup(self):
        os.chdir(self.previous)
        for path in [self.root, *self.root.rglob('*')]:
            if path.is_dir() and not path.is_symlink():
                path.chmod(0o755)
        self.temporary.cleanup()

    def write(self, name, text):
        path = Path(name)
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        return path

    def build(self):
        with patch.object(pack, 'compile_project', fake_compile), redirect_stdout(io.StringIO()) as output:
            with pack.cancellation():
                pack.package(self.args)
        return output.getvalue()

    def stages(self, folder='.'):
        return list(Path(folder).glob(pack.STAGE_PREFIX + '*'))

    def snapshot(self, folder='.'):
        """Alles unter folder samt Verweisen: Ein abgewiesenes Ziel darf nichts davon ändern."""
        result = {}
        for path in sorted(Path(folder).rglob('*')):
            if path.is_symlink():
                result[str(path)] = ('link', os.readlink(path))
            elif path.is_file():
                result[str(path)] = ('file', path.read_bytes(), path.stat().st_mode)
        return result

    def test_package_and_replace(self):
        output = self.build()
        self.assertLess(len(output.splitlines()), 40)
        self.assertEqual(Path('out/MANIFEST.txt').read_text().splitlines()[0], pack.MARKER)
        inside = Path('out/project/example')
        for name in ('project.game', 'SOURCES.md', 'COPYING', 'LICENSE.txt', 'assets/a.dat', 'scenes/a.scene'):
            self.assertTrue((inside / name).is_file(), name)
        self.assertTrue(Path('out/build/project/example/scripts/example.lua').is_file())
        self.assertFalse(Path('out/build/project/example/scripts/test_example.lua').exists())
        self.assertEqual(sorted(p.name for p in Path('out/build/scripts').iterdir()), ['engine.lua'])
        self.assertFalse(Path('out/assets/editor').exists())
        self.assertEqual(sorted(p.name for p in Path('out/licenses').iterdir()), ['LICENSE.md', 'fonts-Font-LICENSE.txt'])
        self.assertTrue(os.access('out/example', os.X_OK) and os.access('out/start.sh', os.X_OK))
        self.write('elsewhere/example/assets/a.dat', 'neu')
        self.build()
        self.assertEqual((inside / 'assets/a.dat').read_text(), 'neu')
        self.assertEqual(self.stages(), [])
        # Vorgabeziel ohne Angabe: <Projekt>/dist/<Name>.
        self.args.destination = pack.export_options(argparse.Namespace(project=self.project, destination=None))
        self.assertEqual(self.args.destination, self.project / 'dist/example')
        self.build()
        self.assertTrue((self.project / 'dist/example/MANIFEST.txt').is_file())

    def test_project_names(self):
        for name in ('assets', 'with space'):
            with self.subTest(name=name):
                shutil.copytree(self.project, self.root / 'names' / name)
                self.args.project = self.root / 'names' / name
                with self.assertRaisesRegex(ValueError, 'Projektordner braucht'):
                    self.build()
        self.args.project = self.root / 'missing'
        self.args.project.mkdir()
        with self.assertRaisesRegex(ValueError, 'project.game fehlt'):
            self.build()

    def test_scripts_named_test_only_as_behaviors(self):
        self.write('elsewhere/example/scripts/test_tool.fnl', '(component TestTool Thing "Ein Verhalten.")\n')
        self.write('elsewhere/example/components/play_sound.fnl', '(print :sound)\n')
        self.write('elsewhere/example/dist/ignored.fnl', '(print :dist)\n')
        self.assertEqual(pack.project_sources(self.project),
                         ['components/play_sound.fnl', 'scripts/example.fnl', 'scripts/test_example.fnl',
                          'scripts/test_tool.fnl'])
        self.build()
        self.assertTrue(Path('out/build/project/example/scripts/test_tool.lua').is_file())
        self.assertTrue(Path('out/build/project/example/components/play_sound.lua').is_file())

    def test_foreign_target_and_files(self):
        self.write('out/foreign.dat', 'Unberührt')
        before = self.snapshot()
        with self.assertRaisesRegex(ValueError, 'kein eigenes Paket'):
            self.build()
        self.write('out/MANIFEST.txt', 'Andere Engine\n')
        with self.assertRaisesRegex(ValueError, 'keine gültige Paketmarke'):
            self.build()
        shutil.rmtree('out')
        self.build()
        # Spielstände, die jemand ins Paket legte, gingen beim Ersetzen verloren: Schritt 1 hält an.
        self.write('out/build/saves/example/slot.save', 'Stand')
        before = self.snapshot()
        with self.assertRaisesRegex(ValueError, 'build/saves/example/slot.save'):
            self.build()
        self.assertEqual(before, self.snapshot())

    def test_target_kinds(self):
        """Ein leerer Ordner gilt wie ein fehlendes Ziel; das Paket eines anderen Projekts und ein schreibgeschütztes
        Paket werden in Schritt 1 abgewiesen, ohne etwas zu ändern."""
        Path('out').mkdir()
        self.build()
        Path('out/MANIFEST.txt').write_text(Path('out/MANIFEST.txt').read_text().replace('Projekt: example', 'Projekt: x'))
        before = self.snapshot()
        with self.assertRaisesRegex(ValueError, 'Paket eines anderen Projekts \\(x\\)'):
            self.build()
        self.assertEqual(before, self.snapshot())
        shutil.rmtree('out')
        self.build()
        Path('out/build').chmod(0o555)
        before = self.snapshot()
        with self.assertRaisesRegex(ValueError, 'out/build: vorhandenes Paket ist schreibgeschützt'), \
                patch.object(pack, 'step', wraps=pack.step) as steps:
            self.build()
        self.assertEqual([call.args[0] for call in steps.call_args_list], [1])
        self.assertEqual(before, self.snapshot())

    def test_stage_beside_target(self):
        """Die Bühne liegt versteckt neben dem Ziel (dasselbe Dateisystem); eine verwaiste dort räumt der Lauf ab."""
        self.args.destination = (self.root / 'away/out').absolute()
        self.write('away/.package-project.dead/owner', f'999999999 1 {os.readlink("/proc/self/ns/pid")}\n')
        self.write('away/.package-project.dead/package/x', 'Rest')
        seen = []
        def compile_here(project, destination):
            seen.append(destination)
            fake_compile(project, destination)
        with patch.object(pack, 'compile_project', compile_here), redirect_stdout(io.StringIO()):
            pack.package(self.args)
        self.assertEqual(seen[0].parent.parent.parent.parent.parent, self.root / 'away')
        self.assertTrue(seen[0].parent.parent.parent.parent.name.startswith(pack.STAGE_PREFIX))
        self.assertEqual(sorted(p.name for p in Path('away').iterdir()), ['out'])

    def test_installed_engine(self):
        """In einer Installation (build/version, kein build.sh) baut der Packer nicht, nimmt ihr fen und schreibt
        nichts außerhalb des Ziels."""
        self.write('build/version', 'Commit 0, Profil dist\n')
        self.write('fen', 'installiertes Programm\n').chmod(0o755)
        self.args.program = None
        self.args.destination = (self.root / 'away/out').absolute()
        before = self.snapshot()
        with patch.object(pack, 'dist_program', side_effect=AssertionError('baut')):
            self.build()
        self.assertEqual(Path('away/out/example').read_text(), 'installiertes Programm\n')
        self.assertEqual(before, {k: v for k, v in self.snapshot().items() if not k.startswith('away/')})

    def test_target_symlink_and_overlaps(self):
        self.write('foreign/keep', 'Unberührt')
        Path('out').symlink_to('foreign', target_is_directory=True)
        with self.assertRaisesRegex(ValueError, 'Symlink'):
            self.build()
        Path('out').unlink()
        self.write('elsewhere/example/MANIFEST.txt', pack.MARKER + '\nProjekt: example\n')
        self.write('build/tmp/MANIFEST.txt', pack.MARKER + '\nProjekt: example\n')
        before = self.snapshot()
        for destination, reason in [(Path('/'), 'Paket|Marke|überlappt'), (self.project, 'überlappt'),
                                    (self.project / 'assets/out', 'überlappt'), (Path('assets/out'), 'überlappt'),
                                    (Path('build/scripts/out'), 'überlappt'), (Path('build/tmp'), 'überlappt')]:
            with self.subTest(destination=str(destination)):
                self.args.destination = destination.absolute()
                with self.assertRaisesRegex(ValueError, reason):
                    self.build()
                self.assertEqual(before, self.snapshot())

    def test_links_leaving_the_project(self):
        self.write('elsewhere/data/thing.glb', 'fremd\n')
        self.write('assets/models/engine.glb', 'Engine\n')
        allowed = self.project / 'assets/engine.glb'
        allowed.symlink_to(Path('assets/models/engine.glb').resolve())
        self.build()
        self.assertEqual(Path('out/project/example/assets/engine.glb').read_text(), 'Engine\n')
        leaving = self.project / 'scenes/outside'
        leaving.symlink_to(Path('elsewhere/data').resolve())
        with self.assertRaisesRegex(ValueError, 'aus dem Projekt hinaus.*scenes/outside'):
            self.build()

    def test_starter(self):
        """Der Starter setzt FEN_ROOT auf das Paket und immer FEN_WRITE_DIR auf den Benutzerordner, auch im
        schreibgeschützten Paket, und startet aus jedem Arbeitsverzeichnis."""
        self.write('program', '#!/bin/sh\nprintf "%s\\n" "$FEN_ROOT" "$FEN_WRITE_DIR" "$@"\n')
        self.build()
        data = Path('data').resolve()
        environment = {'PATH': os.environ['PATH'], 'HOME': str(Path('home').resolve()), 'XDG_DATA_HOME': str(data),
                       'FEN_WRITE_DIR': '/anderswo'}
        for folder in [Path('out'), *(p for p in Path('out').rglob('*') if p.is_dir())]:
            folder.chmod(0o555)
        run = subprocess.run([str(Path('out/start.sh').resolve()), '--frames', '1'], env=environment, cwd='/',
                             capture_output=True, text=True)
        self.assertEqual(run.returncode, 0, run.stderr)
        package = str(Path('out').resolve())
        self.assertEqual(run.stdout.splitlines(), [package, str(data / 'fen/userdata/example'), '--release', '--game',
                                                   package + '/project/example', '--frames', '1'])
        self.assertTrue((data / 'fen/userdata/example').is_dir())
        run = subprocess.run(['out/start.sh'], env=dict(environment, XDG_DATA_HOME='relativ'), capture_output=True,
                             text=True)
        self.assertEqual((run.returncode, run.stderr.strip()), (2, 'XDG_DATA_HOME muss absolut sein'))

    def test_failed_publish_keeps_previous(self):
        self.build()
        before = self.snapshot('out')
        with patch.object(pack, 'publish', side_effect=OSError('Probe')), self.assertRaises(OSError):
            self.build()
        self.assertEqual(before, self.snapshot('out'))
        self.assertEqual(self.stages(), [])

    def test_play_dependency(self):
        self.write('build/scripts/engine.lua', 'local p = require("play_probe")\n')
        with self.assertRaisesRegex(ValueError, 'play_probe'):
            self.build()
        lua = '-- require "play_comment"\nlocal text = "require(\\"play_string\\")"\nrequire [=[play_long]=]'
        self.assertEqual(list(pack.required_modules(lua)), ['play_long'])

    def test_size_guard(self):
        self.build()
        with patch.dict(pack.SIZE_LIMITS, Shader=7), redirect_stdout(io.StringIO()) as output:
            with self.assertRaises(ValueError):
                pack.check_sizes(Path('out'), 'example')
            pack.check_sizes(Path('out'), 'example', skip=('Shader',))
        self.assertIn('FEHLER: Paketteil Shader', output.getvalue())

    def test_compiler_lines(self):
        script = ("import sys; print('x/a.fnl:3:3: Compile error: unknown identifier: prnt'); "
                  "print('\\x1b[7m(prnt 1)\\x1b[0m'); [print('* Try ' + str(n)) for n in range(6)]; sys.exit(1)")
        printed = io.StringIO()
        with redirect_stdout(printed), self.assertRaises(ValueError) as caught:
            pack.run_command([sys.executable, '-c', script])
        self.assertEqual(printed.getvalue().splitlines(), ['x/a.fnl:3:3: Compile error: unknown identifier: prnt'])
        self.assertIn('* Try 5', str(caught.exception))

    def test_line_contract(self):
        """Die Zeilen, die ein Aufrufer (Editor) deutet: Schritt n/6 Name, Teil Name Bytes, Paket: Ziel (x,y MB),
        Start mit Ziel/start.sh, im Fehler FEHLER: auf stderr."""
        self.args.destination = Path('with (1 MB) name').absolute()
        lines = self.build().splitlines()
        self.assertEqual([line for line in lines if line.startswith('Schritt ')],
                         [f'Schritt {n}/6 {name}' for n, name in enumerate(
                             ('Prüfen', 'Bauen', 'Skripte', 'Shader', 'Assets', 'Paket prüfen'), 1)])
        self.assertEqual({line.split()[1] for line in lines if re.fullmatch(r'Teil \S+ \d+', line)},
                         set(pack.SIZE_LIMITS))
        [last] = [line for line in lines if line.startswith('Paket: ')]
        match = re.fullmatch(r'Paket: (.+) \((\d+,\d) MB\), Start mit (.+)/start\.sh', last)
        self.assertEqual(match.group(1), match.group(3))
        self.assertEqual(match.group(1), str(self.args.destination))
        with patch.object(sys, 'argv', ['package_project.py', str(self.project), 'out', '--program', 'missing']), \
                patch.object(pack, '__file__', str(self.root / 'tools/package_project.py')), \
                redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()) as error:
            self.assertEqual(pack.main(), 1)
        self.assertRegex(error.getvalue(), r'^FEHLER: .*missing: kein ausführbares Programm\n$')

    def test_signal_in_step_four_keeps_previous(self):
        """SIGTERM im vierten Schritt: Status 1, „Abgebrochen“, altes Paket bytegleich, keine Bühne bleibt."""
        self.build()
        before = self.snapshot('out')
        code = f'''import pathlib, sys, time
sys.path.insert(0, {str(ROOT / 'tools')!r})
import package_project as p
import test_package_project as t
p.compile_project = t.fake_compile
original = p.copy_item
def copy(source, destination, ancestors=()):
    if source.suffix == '.spv':
        pathlib.Path('ready').write_text('ready')
        time.sleep(30)
    original(source, destination, ancestors)
p.copy_item = copy
p.__file__ = {str(self.root / 'tools/package_project.py')!r}
sys.argv = ['package_project.py', {str(self.project)!r}, 'out', '--program', 'program']
sys.exit(p.main())
'''
        child = subprocess.Popen([sys.executable, '-c', code], stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        deadline = time.monotonic() + 10
        while not Path('ready').exists() and time.monotonic() < deadline and child.poll() is None:
            time.sleep(0.02)
        child.send_signal(signal.SIGTERM)
        output, error = child.communicate(timeout=10)
        self.assertIn('Schritt 4/6 Shader', output)
        self.assertEqual(child.returncode, 1, error)
        self.assertIn('Abgebrochen (SIGTERM); altes Paket unverändert', error)
        self.assertEqual(before, self.snapshot('out'))
        self.assertEqual(self.stages(), [])


if __name__ == '__main__':
    result = unittest.main(exit=False, verbosity=0).result
    if result.wasSuccessful():
        print('Selbsttest bestanden')
    sys.exit(0 if result.wasSuccessful() else 1)
