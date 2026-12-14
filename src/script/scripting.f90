! Verwaltung der LuaJIT-VM: Start, Laden von Skripten (vorab kompiliert oder als Fennel-Quelle),
! Aufruf von update pro Frame und Steuerung des Collectors.
module scripting
    use, intrinsic :: iso_c_binding, only: c_associated, c_double, c_float, c_funloc, c_int, c_null_char, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: luajit
    use :: load_timing, only: load_scope, load_enter, load_leave, load_log_active, load_pulse, LOAD_TIME_SCRIPT, &
                              LOAD_TIME_COMPILE
    use :: project, only: write_root_directory, fennel_cache_directory
    implicit none
    private

    public :: script_vm

    ! Verschachtelte Übersetzung von Makro-Modulen; nur die optionale Compiler-Hülle benutzt diese Wächter.
    integer, parameter :: MAX_COMPILE_DEPTH = 64
    ! Während load meldet jedes require ein Lebenszeichen (Ladehinweis); danach gilt wieder das ursprüngliche require.
    ! Ein Haken des Interpreters (lua_sethook) hielte LuaJIT vom Übersetzen ab und verlängerte das Laden spürbar.
    character(len=*), parameter :: PULSE_REQUIRE = "local plain = require; engine_plain_require = plain; " // &
        "require = function(...) engine_load_pulse() return plain(...) end"
    character(len=*), parameter :: PLAIN_REQUIRE = "require = engine_plain_require; engine_plain_require = nil"
    type(load_scope), save :: compile_scopes(MAX_COMPILE_DEPTH)
    integer, save :: compile_depth = 0

    type :: script_vm
        private
        type(c_ptr) :: state = c_null_ptr
        logical :: dev_mode = .false.
        logical :: runtime_fennel = .false.
        logical :: update_enabled = .false.
        logical :: repl_enabled = .false.
        logical :: console_broken = .false.
        logical :: inspector_broken = .false.
        logical :: time_broken = .false.
        logical :: channel_broken = .false.
        ! Ob dieser Lauf auf Anfragen lauscht (--listen); stop räumt dann das Verzeichnis des Kanals auf.
        logical :: listening = .false.
        ! Schritte der Spiellogik seit dem Start (Aufrufe von update), für Fehlermeldungen.
        integer :: steps = 0
        ! Lua-Heap in KB nach dem letzten Schritt des Sammlers (collect_garbage); der Zuwachs seitdem bemisst den nächsten.
        integer(c_int) :: heap_kb_after_collect = 0
    contains
        procedure :: start
        procedure :: load
        procedure :: update
        procedure :: select_track
        procedure :: start_tracks
        procedure :: call_hook
        procedure :: add_game
        procedure :: start_repl
        procedure :: poll_repl
        procedure :: command
        procedure :: console
        procedure :: inspector
        procedure :: time_tools
        procedure :: listen
        procedure :: channel
        procedure :: heap_bytes
        procedure :: collect_garbage
        procedure :: stop
    end type script_vm

contains

    ! engine_load_pulse() für Lua: ein Lebenszeichen an load_timing (Ladehinweis), keine Ergebnisse.
    function script_pulse(state) bind(C) result(count)
        type(c_ptr), value, intent(in) :: state
        integer(c_int) :: count

        call load_pulse(LOAD_TIME_SCRIPT)
        count = 0
    end function script_pulse

    ! Führt einen festen Lua-Text der Engine aus; Fehler sind Programmfehler.
    subroutine run_snippet(state, code)
        type(c_ptr), intent(in) :: state
        character(len=*), intent(in) :: code

        if (lual_loadstring(state, code // c_null_char) /= 0) error stop "scripting: fester Lua-Text nicht ladbar"
        if (lua_pcall(state, 0_c_int, 0_c_int, 0_c_int) /= 0) error stop "scripting: fester Lua-Text gescheitert"
    end subroutine run_snippet

    function compile_begin(state) bind(C) result(count)
        type(c_ptr), value, intent(in) :: state
        integer(c_int) :: count

        if (compile_depth == MAX_COMPILE_DEPTH) error stop '--load-log: Compiler zu tief verschachtelt'
        compile_depth = compile_depth + 1
        call load_enter(compile_scopes(compile_depth), LOAD_TIME_COMPILE)
        count = 0
    end function compile_begin

    function compile_end(state) bind(C) result(count)
        type(c_ptr), value, intent(in) :: state
        integer(c_int) :: count

        if (compile_depth <= 0) error stop '--load-log: Compilerbereich fehlt'
        call load_leave(compile_scopes(compile_depth))
        compile_depth = compile_depth - 1
        count = 0
    end function compile_end

    ! dev_mode lädt den Fennel-Compiler und scripts/dev_bootstrap.lua in die VM; dann liest load die .fnl-Quelle
    ! statt der kompilierten Datei.
    function start(self, dev_mode, runtime_fennel) result(ok)
        class(script_vm), intent(inout) :: self
        logical, intent(in) :: dev_mode
        logical, intent(in), optional :: runtime_fennel
        logical :: ok

        character(len=*), parameter :: DEV_BOOTSTRAP = "scripts/dev_bootstrap.lua"
        ! Release: Module liegen vorab kompiliert in build/scripts/.
        character(len=*), parameter :: RELEASE_PATHS = 'package.path = "build/scripts/?.lua;" .. package.path'
        character(len=:), allocatable :: fennel_dir, code
        integer(c_int) :: ignored
        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_SCRIPT)
        self%dev_mode = dev_mode
        self%runtime_fennel = .false.
        if (present(runtime_fennel)) self%runtime_fennel = runtime_fennel
        self%update_enabled = .false.
        self%state = lual_newstate()
        ok = c_associated(self%state)
        if (.not. ok) return
        call lual_openlibs(self%state)
        call lua_pushcclosure(self%state, c_funloc(script_pulse), 0_c_int)
        call lua_setfield(self%state, LUA_GLOBALSINDEX, 'engine_load_pulse' // c_null_char)
        call line_output(self%state)
        call publish_paths(self%state)

        if (dev_mode) then
            fennel_dir = fennel_directory()
            if (len(fennel_dir) == 0) then
                print '(a)', "fennel.lua nicht gefunden: Fennel installieren oder fennel.lua nach vendor/ legen."
                ok = .false.
                return
            end if
            ! Der Pfad geht als Wert, nicht als Text im Code (sonst bräche " oder \ im Pfad den Start).
            code = 'package.path = ... .. "/?.lua;" .. package.path'
            ok = lual_loadstring(self%state, code // c_null_char) == 0
            if (ok) then
                call lua_pushstring(self%state, fennel_dir // c_null_char)
                ok = lua_pcall(self%state, 1_c_int, 0_c_int, 0_c_int) == 0
            end if
            if (ok .and. load_log_active()) then
                call lua_pushcclosure(self%state, c_funloc(compile_begin), 0_c_int)
                call lua_setfield(self%state, LUA_GLOBALSINDEX, 'load_log_compile_begin' // c_null_char)
                call lua_pushcclosure(self%state, c_funloc(compile_end), 0_c_int)
                call lua_setfield(self%state, LUA_GLOBALSINDEX, 'load_log_compile_end' // c_null_char)
                ok = lual_loadfile(self%state, 'scripts/load_timing.lua' // c_null_char) == 0
                if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
            end if
            if (ok) ok = lual_loadfile(self%state, DEV_BOOTSTRAP // c_null_char) == 0
            if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
            if (.not. ok) call report(self, "Fennel-Compiler laden")
        else
            ok = lual_loadstring(self%state, RELEASE_PATHS // c_null_char) == 0
            if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
            if (.not. ok) call report(self, "Modulpfad setzen")
            if (ok .and. self%runtime_fennel) then
                ok = lual_loadfile(self%state, 'build/scripts/runtime_fennel.lua' // c_null_char) == 0
                if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
                if (.not. ok) call report(self, "Laufzeit-Fennel laden")
            end if
        end if

        ! Der Collector läuft nie von selbst; update gibt ihm je Schritt so viel Arbeit, wie angelegt wurde
        ! (collect_garbage).
        ignored = lua_gc(self%state, LUA_GCSTOP, 0_c_int)
        self%heap_kb_after_collect = lua_gc(self%state, LUA_GCCOUNT, 0_c_int)
    end function start

    ! Schreibwurzel und Fennel-Cache für die Lua-Seite als Modul engine_paths, vor jedem Skript (dev_bootstrap.lua,
    ! fennel_cache.lua, runtime_fennel.lua, reports, tracks). Kein globaler Name: Die erlaubten Globalen beim
    ! Übersetzen bleiben dieselben wie im Bau. root endet auf /; ohne Schreibwurzel "build/", ohne eigenen Cache-Ort
    ! fehlt cache (fennel_cache.lua nimmt dann build/fennel-cache).
    subroutine publish_paths(state)
        type(c_ptr), intent(in) :: state

        character(len=*), parameter :: SETTER = 'return function(root, cache) ' // &
            'package.loaded.engine_paths = {root = root, cache = cache ~= "" and cache or nil} end'
        character(len=:), allocatable :: root
        logical :: ok

        root = "build/"
        if (len(write_root_directory()) > 0) root = write_root_directory() // "/"
        ok = lual_loadstring(state, SETTER // c_null_char) == 0
        if (ok) ok = lua_pcall(state, 0_c_int, 1_c_int, 0_c_int) == 0
        if (.not. ok) then
            call lua_pop(state, 1)
            return
        end if
        call lua_pushstring(state, root // c_null_char)
        call lua_pushstring(state, fennel_cache_directory() // c_null_char)
        if (lua_pcall(state, 2_c_int, 0_c_int, 0_c_int) /= 0) call lua_pop(state, 1)
    end subroutine publish_paths

    ! LuaJIT print schreibt zeilenweise statt in Blöcken von 4 KiB: Liest ein anderes Programm die Ausgabe über ein
    ! Rohr (process_start_captured), kommen die Zeilen sofort und in der Reihenfolge der Fortran-Ausgabe, nicht erst
    ! beim Ende des Spiels.
    subroutine line_output(state)
        type(c_ptr), intent(in) :: state

        logical :: ok

        ok = lual_loadstring(state, 'io.stdout:setvbuf("line")' // c_null_char) == 0
        if (ok) ok = lua_pcall(state, 0_c_int, 0_c_int, 0_c_int) == 0
        if (.not. ok) call lua_pop(state, 1)
    end subroutine line_output

    ! Verzeichnis mit fennel.lua: der erste Treffer unter den üblichen Orten (vendor/ im Projekt, dann die Lua-Verzeichnisse der Distribution). Leer, wenn nichts passt.
    function fennel_directory() result(directory)
        character(len=:), allocatable :: directory

        character(len=*), parameter :: CANDIDATES(*) = [character(len=24) :: &
            "vendor", "/usr/share/lua/5.5", "/usr/share/lua/5.4", "/usr/share/lua/5.3", "/usr/share/lua/5.1", &
            "/usr/local/share/lua/5.1"]
        integer :: i
        logical :: found

        do i = 1, size(CANDIDATES)
            inquire (file=trim(CANDIDATES(i)) // "/fennel.lua", exist=found)
            if (found) then
                directory = trim(CANDIDATES(i))
                return
            end if
        end do
        directory = ""
    end function fennel_directory

    ! Lädt das Skript (neu). Schlägt das fehl, bleibt die bisherige update-Funktion in Kraft.
    ! Mit run_init wird danach einmal die Skript-Funktion init aufgerufen, sofern es sie gibt; beim Neuladen
    ! im laufenden Betrieb unterbleibt das, damit die Szene erhalten bleibt.
    function load(self, source_path, compiled_path, run_init) result(ok)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: source_path, compiled_path
        logical, intent(in) :: run_init
        logical :: ok

        integer(c_int) :: ignored, base, handler
        logical :: compiled_exists

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_SCRIPT)
        call run_snippet(self%state, PULSE_REQUIRE)
        ! Während des Ladens (Übersetzen, require, init) läuft der Sammler von selbst; am Ende sammelt load ganz und hält
        ! ihn wieder an. Stünde er auch hier, wüchse ein Programm, das mit kaltem Fennel-Zwischenspeicher seine Module
        ! übersetzt, binnen Sekunden auf mehrere GB.
        ignored = lua_gc(self%state, LUA_GCRESTART, 0_c_int)
        if (self%dev_mode) then
            call lua_getglobal(self%state, "engine_load_fennel")
            call lua_pushstring(self%state, source_path // c_null_char)
            ok = lua_pcall(self%state, 1_c_int, 0_c_int, 0_c_int) == 0
        else if (self%runtime_fennel) then
            inquire (file=compiled_path, exist=compiled_exists)
            if (compiled_exists) then
                ok = lual_loadfile(self%state, compiled_path // c_null_char) == 0
                if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
            else
                call lua_getglobal(self%state, "engine_runtime_load")
                call lua_pushstring(self%state, source_path // c_null_char)
                ok = lua_pcall(self%state, 1_c_int, 0_c_int, 0_c_int) == 0
            end if
        else
            ok = lual_loadfile(self%state, compiled_path // c_null_char) == 0
            if (ok) ok = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) == 0
        end if

        if (ok) then
            self%update_enabled = .true.
        else
            call report(self, "Skript laden")
        end if

        if (ok .and. run_init) then
            base = lua_gettop(self%state)
            handler = push_handler(self)
            call lua_getglobal(self%state, "init")
            if (lua_type(self%state, -1_c_int) == LUA_TFUNCTION) then
                if (lua_pcall(self%state, 0_c_int, 0_c_int, handler) /= 0) call report(self, "Skriptfehler in init")
            end if
            call lua_settop(self%state, base)
        end if

        call run_snippet(self%state, PLAIN_REQUIRE)
        ! Laden ist kein zeitkritischer Moment: den Müll des Compilers hier vollständig einsammeln. Zwei Durchgänge,
        ! weil Objekte mit Aufräumfunktion erst im zweiten wirklich frei werden.
        ignored = lua_gc(self%state, LUA_GCCOLLECT, 0_c_int)
        ignored = lua_gc(self%state, LUA_GCCOLLECT, 0_c_int)
        ignored = lua_gc(self%state, LUA_GCSTOP, 0_c_int)
        self%heap_kb_after_collect = lua_gc(self%state, LUA_GCCOUNT, 0_c_int)
    end function load

    ! Ruft update(dt, time) im Skript auf. Nach einem Laufzeitfehler pausiert der Aufruf bis zum nächsten load.
    ! Nimmt die Skripte des Spiels im Verzeichnis directory in die Suche auf, vor denen der Engine: im
    ! Entwicklungsmodus directory/scripts/*.fnl, sonst die vorab übersetzten unter build/directory/scripts/.
    function add_game(self, directory) result(ok)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: directory
        logical :: ok

        character(len=:), allocatable :: code

        ! Das Verzeichnis geht als Wert, nicht als Text im Code (sonst bräche " oder \ im Projektpfad den Start).
        if (self%dev_mode) then
            code = 'local directory = ...; engine_add_script_directory(directory .. "/scripts")'
        else
            code = 'local directory = ...; package.path = "build/" .. directory .. "/scripts/?.lua;" .. package.path'
            if (self%runtime_fennel) code = code // '; engine_runtime_directory(directory .. "/scripts")'
        end if
        ok = lual_loadstring(self%state, code // c_null_char) == 0
        if (ok) then
            call lua_pushstring(self%state, directory // c_null_char)
            ok = lua_pcall(self%state, 1_c_int, 0_c_int, 0_c_int) == 0
        end if
        if (.not. ok) call report(self, "Skriptpfad des Spiels setzen")
    end function add_game

    ! path wurde vom Hauptprogramm auf Buchstaben, Ziffern und . _ - / geprüft.
    function start_tracks(self, path) result(ok)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical :: ok
        integer(c_int) :: status
        ok = .false.
        if (.not. c_associated(self%state)) return
        status = lual_loadstring(self%state, 'require("tracks").start("' // path // '")' // c_null_char)
        if (status == 0) status = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int)
        ok = status == 0
        if (.not. ok) call report(self, "Verlauf starten")
    end function start_tracks

    ! entity ist eine Kennung; fields besteht aus dem geprüften Feldalphabet des Hauptprogramms.
    function select_track(self, entity, fields) result(ok)
        class(script_vm), intent(inout) :: self
        integer, intent(in) :: entity
        character(len=*), intent(in) :: fields
        logical :: ok
        integer(c_int) :: status
        character(len=32) :: number
        ok = .false.
        if (.not. c_associated(self%state)) return
        write(number, '(i0)') entity
        status = lual_loadstring(self%state, 'require("tracks")["select-entity"](' // trim(number) // &
            ', "' // fields // '")' // c_null_char)
        if (status == 0) status = lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int)
        ok = status == 0
        if (.not. ok) call report(self, "Verlaufauswahl")
    end function select_track

    ! Ruft die globale Lua-Funktion name ohne Argumente auf, wenn es sie gibt; so erfahren Skripte von Ereignissen
    ! der Engine.
    subroutine call_hook(self, name)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: name

        integer(c_int) :: base, handler

        if (.not. c_associated(self%state)) return
        base = lua_gettop(self%state)
        handler = push_handler(self)
        call lua_getglobal(self%state, name)
        if (lua_type(self%state, -1_c_int) == LUA_TFUNCTION) then
            if (lua_pcall(self%state, 0_c_int, 0_c_int, handler) /= 0) call report(self, "Skriptfehler in " // name, self%steps)
        end if
        call lua_settop(self%state, base)
    end subroutine call_hook

    subroutine update(self, dt, time)
        class(script_vm), intent(inout) :: self
        real(c_double), intent(in) :: dt, time

        integer(c_int) :: base, handler
        logical :: has_entity_scripts

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_SCRIPT)
        self%steps = self%steps + 1
        ! Auch ohne update (Skriptfehler, noch nichts geladen) sammeln: Hooks, Kanal und Konsole legen weiter an.
        if (.not. self%update_enabled) then
            call self%collect_garbage()
            return
        end if

        base = lua_gettop(self%state)
        handler = push_handler(self)
        ! Übergang der Umgebung (scripts/environments.fnl) vor update: Das Spiel sieht im Schritt schon die neuen Werte
        ! und kann einzelne davon setzen. Ohne die Schicht oder ohne Übergang geschieht nichts.
        call lua_getglobal(self%state, "engine_environment_step")
        if (lua_type(self%state, -1_c_int) == LUA_TFUNCTION) then
            call lua_pushnumber(self%state, dt)
            if (lua_pcall(self%state, 1_c_int, 0_c_int, handler) /= 0) then
                call report(self, "Skriptfehler im Übergang der Umgebung", self%steps)
            end if
        end if
        call lua_settop(self%state, base + 1)
        ! Skripte an Entities (scripts/entity_scripts.fnl) laufen nach update; wer nur sie hat, braucht kein update.
        call lua_getglobal(self%state, "engine_entity_scripts_step")
        has_entity_scripts = lua_type(self%state, -1_c_int) == LUA_TFUNCTION
        call lua_settop(self%state, base + 1)
        call lua_getglobal(self%state, "update")
        if (has_entity_scripts .and. lua_type(self%state, -1_c_int) /= LUA_TFUNCTION) then
            call lua_settop(self%state, base + 1)
        else
            call lua_pushnumber(self%state, dt)
            call lua_pushnumber(self%state, time)
            if (lua_pcall(self%state, 2_c_int, 0_c_int, handler) /= 0) then
                call report(self, "Skriptfehler in update (pausiert bis zum nächsten Laden)", self%steps)
                self%update_enabled = .false.
            end if
        end if
        if (has_entity_scripts .and. self%update_enabled) then
            ! Fehler einzelner Skripte fängt die Schicht selbst und gibt sie als Text zurück; sie halten nichts an.
            call lua_getglobal(self%state, "engine_entity_scripts_step")
            call lua_pushnumber(self%state, dt)
            if (lua_pcall(self%state, 1_c_int, 1_c_int, handler) /= 0) then
                call report(self, "Skriptfehler an einer Entity", self%steps)
            else if (lua_type(self%state, -1_c_int) == LUA_TSTRING) then
                call report(self, "Skriptfehler an einer Entity", self%steps)
            end if
        end if
        call lua_settop(self%state, base)

        call self%collect_garbage()
    end subroutine update

    ! Ein Schritt des Sammlers, der zwischen den Schritten steht (LUA_GCSTOP): so viel Arbeit, wie seit dem letzten
    ! Schritt angelegt wurde (LUA_GCSTEP mit dem Zuwachs in KB; LuaJIT macht daraus stepmul × Zuwachs, die Regel des
    ! Sammlers, der von selbst läuft). Ein fester Schritt (LUA_GCSTEP 0, rund 2.000 Arbeitseinheiten) ließe den Heap
    ! ab rund 30 KB Müll je Schritt ohne Grenze wachsen. Ohne Zuwachs bleibt es dieser kleine Schritt. Keine
    ! Obergrenze je Schritt: Die Arbeit
    ! steht im Verhältnis zu dem, was der Schritt selbst angelegt hat, LuaJIT beendet die Schleife spätestens mit dem
    ! Ende eines Zyklus, und ungetilgte Schuld trägt der Sammler in die folgenden Schritte (gc.debt). Eine Grenze
    ! ließe den Heap bei mehr Müll je Schritt wieder wachsen.
    subroutine collect_garbage(self)
        class(script_vm), intent(inout) :: self

        integer(c_int) :: ignored, grown

        if (.not. c_associated(self%state)) return
        grown = lua_gc(self%state, LUA_GCCOUNT, 0_c_int) - self%heap_kb_after_collect
        ignored = lua_gc(self%state, LUA_GCSTEP, max(0_c_int, grown))
        ignored = lua_gc(self%state, LUA_GCSTOP, 0_c_int)
        self%heap_kb_after_collect = lua_gc(self%state, LUA_GCCOUNT, 0_c_int)
    end subroutine collect_garbage

    ! Startet im Entwicklungsmodus die REPL im Terminal, wenn die Eingabe ein Terminal ist. Liefert, ob sie läuft.
    function start_repl(self) result(running)
        class(script_vm), intent(inout) :: self
        logical :: running

        running = .false.
        if (.not. self%dev_mode) return
        ! Die Lua-Funktion liefert einen Wahrheitswert; ein Fehler dabei schaltet die REPL nur ab.
        running = call_flag(self, "return engine_repl_start()", "REPL starten")
        self%repl_enabled = running
    end function start_repl

    ! Wertet ein, was seit dem letzten Frame im Terminal eingegeben wurde.
    subroutine poll_repl(self)
        class(script_vm), intent(inout) :: self

        if (.not. self%repl_enabled) return
        call lua_getglobal(self%state, "engine_repl_poll")
        if (lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) /= 0) then
            call report(self, "REPL (abgeschaltet)")
            self%repl_enabled = .false.
        end if
    end subroutine poll_repl

    ! Ein Befehl an das laufende Spiel (engine_command in dev_bootstrap.lua): ein Fennel-Ausdruck oder die Kurzform
    ! eines Abzugs; nur im Entwicklungsmodus. So ruft --report-at einen Abzug im genannten Schritt.
    subroutine command(self, text)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: text

        if (.not. self%dev_mode .or. .not. c_associated(self%state)) return
        call lua_getglobal(self%state, "engine_command")
        call lua_pushstring(self%state, text // c_null_char)
        if (lua_pcall(self%state, 1_c_int, 0_c_int, 0_c_int) /= 0) call report(self, "Befehl an das Spiel", self%steps)
    end subroutine command

    ! Die Konsole im Fenster: reicht weiter, ob sie offen ist und was getippt wurde (siehe dev_bootstrap.lua).
    subroutine console(self, open, typed)
        class(script_vm), intent(inout) :: self
        logical, intent(in) :: open
        character(len=*), intent(in) :: typed

        if (.not. self%dev_mode .or. self%console_broken) return
        call lua_getglobal(self%state, "engine_console")
        call lua_pushstring(self%state, typed // c_null_char)
        call lua_pushnumber(self%state, merge(1.0_c_double, 0.0_c_double, open))
        if (lua_pcall(self%state, 2_c_int, 0_c_int, 0_c_int) /= 0) then
            call report(self, "Konsole (abgeschaltet)")
            self%console_broken = .true.
        end if
    end subroutine console

    ! Die Anzeigen zum Hinsehen beim Entwickeln (siehe engine_inspector in dev_bootstrap.lua): je Bild, mit der
    ! Auskunft, ob F3 (Zeiten ein oder aus) oder F4 (nächste Debug-Ansicht) gedrückt wurde.
    subroutine inspector(self, stats, views)
        class(script_vm), intent(inout) :: self
        logical, intent(in) :: stats, views

        if (.not. self%dev_mode .or. self%inspector_broken) return
        call lua_getglobal(self%state, "engine_inspector")
        call lua_pushnumber(self%state, merge(1.0_c_double, 0.0_c_double, stats))
        call lua_pushnumber(self%state, merge(1.0_c_double, 0.0_c_double, views))
        if (lua_pcall(self%state, 2_c_int, 0_c_int, 0_c_int) /= 0) then
            call report(self, "Debug-Anzeige (abgeschaltet)")
            self%inspector_broken = .true.
        end if
    end subroutine inspector

    ! Zeit zum Hinsehen (siehe engine_dev_time in dev_bootstrap.lua): je Bild, auch in der Pause, mit der Taste der
    ! Zeit (TIME_KEY_* aus platform oder 0), der echten Dauer des Bildes und der Eingabe für die freie Kamera
    ! (controls: vor, seitwärts, hoch je -1 bis 1, eilen 0 oder 1, Maus waagrecht und senkrecht in Bildpunkten).
    subroutine time_tools(self, key, seconds, controls)
        class(script_vm), intent(inout) :: self
        integer, intent(in) :: key
        real(c_double), intent(in) :: seconds
        real(c_float), intent(in) :: controls(6)

        integer :: i

        if (.not. self%dev_mode .or. self%time_broken) return
        call lua_getglobal(self%state, "engine_dev_time")
        call lua_pushnumber(self%state, real(key, c_double))
        call lua_pushnumber(self%state, seconds)
        do i = 1, size(controls)
            call lua_pushnumber(self%state, real(controls(i), c_double))
        end do
        if (lua_pcall(self%state, 8_c_int, 0_c_int, 0_c_int) /= 0) then
            call report(self, "Zeit zum Hinsehen (abgeschaltet)")
            self%time_broken = .true.
        end if
    end subroutine time_tools

    ! Befehlskanal ins laufende Spiel (--listen name; engine_listen_start in dev_bootstrap.lua): legt das Verzeichnis
    ! build/control/<name>/ (oder, mit /, das genannte Verzeichnis) mit der Nummer dieses Prozesses an. Liefert, ob der
    ! Lauf lauscht; name enthält keine Anführungszeichen und keinen Rückstrich (das prüft das Hauptprogramm).
    function listen(self, name) result(running)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: name
        logical :: running

        running = .false.
        if (.not. self%dev_mode .or. .not. c_associated(self%state)) return
        running = call_flag(self, 'return engine_listen_start("' // name // '")', "Befehlskanal starten")
        self%listening = running
    end function listen

    ! Je Bild, nach den Schritten der Spiellogik und vor dem Zusammenstellen des Bildes, auch in der Pause
    ! (engine_channel in dev_bootstrap.lua): die Merktaste (remember: eben gedrückt) und, wenn der Lauf lauscht, die
    ! nächste Anfrage aus dem Kanal. photos sagt, ob dieser Lauf Bilder speichern kann. Liefert den Pfad eines Fotos,
    ! das vom entstehenden Bild zu speichern ist (der Ordner der Merktaste liegt außerhalb des Verzeichnisses, in
    ! das Skripte Fotos schreiben), sonst einen leeren Text.
    function channel(self, remember, photos, busy) result(photo)
        class(script_vm), intent(inout) :: self
        logical, intent(in) :: remember, photos
        logical, intent(out), optional :: busy
        character(len=:), allocatable :: photo

        photo = ""
        if (present(busy)) busy = .false.
        if (.not. self%dev_mode .or. self%channel_broken .or. .not. c_associated(self%state)) return
        call lua_getglobal(self%state, "engine_channel")
        call lua_pushnumber(self%state, merge(1.0_c_double, 0.0_c_double, remember))
        call lua_pushnumber(self%state, merge(1.0_c_double, 0.0_c_double, photos))
        if (lua_pcall(self%state, 2_c_int, 2_c_int, 0_c_int) /= 0) then
            call report(self, "Befehlskanal und Merktaste (abgeschaltet)")
            self%channel_broken = .true.
            return
        end if
        if (present(busy)) busy = lua_toboolean(self%state, -1_c_int) /= 0
        if (lua_type(self%state, -2_c_int) == LUA_TSTRING) photo = lua_tostring(self%state, -2)
        call lua_pop(self%state, 2)
    end function channel

    ! Führt Lua-Code aus, der einen Wahrheitswert liefert; bei Fehlern .false.
    function call_flag(self, code, what) result(flag)
        class(script_vm), intent(inout) :: self
        character(len=*), intent(in) :: code, what
        logical :: flag

        flag = .false.
        if (lual_loadstring(self%state, code // c_null_char) /= 0) then
            call lua_pop(self%state, 1)
        else if (lua_pcall(self%state, 0_c_int, 1_c_int, 0_c_int) /= 0) then
            call report(self, what)
        else
            flag = lua_toboolean(self%state, -1_c_int) /= 0
            call lua_pop(self%state, 1)
        end if
    end function call_flag

    function heap_bytes(self) result(bytes)
        class(script_vm), intent(in) :: self
        integer(int64) :: bytes

        bytes = int(lua_gc(self%state, LUA_GCCOUNT, 0_c_int), int64) * 1024 + lua_gc(self%state, LUA_GCCOUNTB, 0_c_int)
    end function heap_bytes

    subroutine stop(self)
        class(script_vm), intent(inout) :: self

        ! Der Kanal räumt sein Verzeichnis auf: Wer danach fragt, erfährt, dass niemand mehr lauscht.
        if (c_associated(self%state) .and. self%listening) then
            call lua_getglobal(self%state, "engine_listen_stop")
            if (lua_pcall(self%state, 0_c_int, 0_c_int, 0_c_int) /= 0) call report(self, "Befehlskanal beenden")
            self%listening = .false.
        end if
        call self%call_hook("engine_timer_errors_report")
        call self%call_hook("engine_entity_scripts_report")
        if (self%dev_mode .and. c_associated(self%state)) call self%call_hook("engine_cache_report")
        if (c_associated(self%state)) call lua_close(self%state)
        self%state = c_null_ptr
        self%update_enabled = .false.
    end subroutine stop

    ! Legt die Meldungsfunktion für lua_pcall auf den Stack und liefert ihre Stelle (0: keine). Im Entwicklungsmodus
    ! hängt engine_error_handler aus scripts/dev_bootstrap.lua an die Meldung an, über welche Stellen der Aufruf kam
    ! (Datei und Zeile der Fennel-Quelle, höchstens fünf Ebenen); mit --release gibt es sie nicht, und die Meldung
    ! bleibt so knapp, wie Lua sie liefert. Wer sie benutzt, merkt sich vorher lua_gettop und setzt den Stack nach
    ! dem Aufruf dorthin zurück.
    function push_handler(self) result(place)
        class(script_vm), intent(in) :: self
        integer(c_int) :: place

        place = 0
        if (.not. self%dev_mode) return
        call lua_getglobal(self%state, "engine_error_handler")
        if (lua_type(self%state, -1_c_int) == LUA_TFUNCTION) then
            place = lua_gettop(self%state)
        else
            call lua_pop(self%state, 1)
        end if
    end function push_handler

    ! Gibt die Fehlermeldung oben auf dem Lua-Stack aus und entfernt sie; mit step dazu den Schritt der Spiellogik.
    subroutine report(self, what, step)
        class(script_vm), intent(in) :: self
        character(len=*), intent(in) :: what
        integer, intent(in), optional :: step

        character(len=:), allocatable :: text
        character(len=24) :: number

        if (present(step)) then
            write (number, '(i0)') step
            text = what // ", Schritt " // trim(number) // ": " // lua_tostring(self%state, -1)
        else
            text = what // ": " // lua_tostring(self%state, -1)
        end if
        print '(a)', text
        call lua_pop(self%state, 1)
    end subroutine report

end module scripting
