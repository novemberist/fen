-- Entwicklungsmodus der Skript-VM: Fennel-Quellen direkt laden, Neuladen mit F5 und eine REPL im Terminal.
-- Die Engine lädt diese Datei beim Start, wenn sie nicht mit --release läuft (src/script/scripting.f90).
local fennel = require("fennel")
local ffi = require("ffi")

-- Die Engine läuft auf LuaJIT (Lua 5.1); der Fennel-Compiler der Distribution (1.6 auf Lua 5.5) erzeugt
-- `table.unpack`, das LuaJIT nicht kennt. Ohne diese Zeile scheitert jedes im Entwicklungsmodus frisch übersetzte
-- Modul mit „attempt to call field 'unpack' (a nil value)“.
if table.unpack == nil then table.unpack = unpack end

-- Module (require) kommen als Fennel-Quelle aus scripts/. Die Option correlate hält die Zeilen des erzeugten
-- Lua-Codes deckungsgleich mit der Fennel-Quelle, damit Fehlermeldungen die richtige Zeile nennen.
fennel.path = "scripts/?.fnl;" .. fennel.path
fennel["macro-path"] = "scripts/?.fnl;" .. fennel["macro-path"]
package.path = "scripts/?.lua;" .. package.path
local options = {correlate = true}
-- Schreibwurzel aus der Engine (src/script/scripting.f90): "build/" oder W mit / am Ende.
local write_root = (package.loaded.engine_paths and package.loaded.engine_paths.root) or "build/"
local fennel_cache = require("fennel_cache")
engine_cache_report = fennel_cache.report

-- Automatische Importe (scripts/auto_import.lua): Namen der Standardschichten ohne Kopf, für Spielskripte, Verhalten,
-- Prüfskripte (nicht für die Schichten unter scripts/), und für Konsole, REPL, Kanal und --report-at (Option
-- auto-import). Die Liste der Namen erzeugt der Bau (build/scripts/_layer_names.lua); refresh gleicht sie mit den
-- geladenen Schichten ab: Ein neuer Export gilt ohne Bau für Konsole, Kanal und später übersetzte Dateien, nicht für
-- das Startskript (es wird vor jeder Schicht übersetzt; ./build.sh).
local auto_import = require("auto_import")
local LAYER_NAMES = "build/scripts/_layer_names.lua"
local function layer_names()
  return auto_import.refresh(auto_import.load_names(LAYER_NAMES), package.loaded)
end
auto_import.install(fennel, function(opts)
  if opts.filename then return auto_import.applies(opts.filename) end
  return opts["auto-import"] == true
end, layer_names, fennel_cache.preludes)

-- Erlaubte globale Namen beim Übersetzen einer Fennel-Quelle (feste Prüfliste, automatische Importe): die Namen der Lua-Umgebung am Ende dieser Datei (Standardbibliotheken und die
-- engine_*-Funktionen des Bootstraps), ohne die Hilfen für Konsole, REPL und Kanal (REPL_HELPERS). Damit meldet der
-- Compiler einen unbekannten Namen schon beim Laden („unknown identifier“), und die automatischen Importe lösen
-- Namen der Standardschichten auf. Die Liste hängt nicht davon ab, was ein Lauf später global anlegt (engine und state
-- nach dem ersten Laden, F5): Das Ergebnis ist mit und ohne F5 dasselbe. Der Bau (build.sh, tools/fennel_globals.lua)
-- ruft dieselbe Funktion, damit er dieselbe Regel anwendet wie die Engine. Konsole, REPL und Kanal prüfen weiter gegen
-- die ganze Umgebung (Fennels Vorgabe): Dort gelten die Hilfen und alles, was man in der Sitzung global anlegt.
local REPL_HELPERS = {report = true, ["find-things"] = true, find_2dthings = true,
                      __fnl_global__find_2dthings = true, mark = true, changes = true, remember = true, note = true,
                      where = true}
local fixed_globals = nil
function engine_allowed_globals()
  return fixed_globals
end
-- (where :set-position) in Konsole, REPL und Kanal: woher ein Name ohne Kopf kommt; bei den
-- Hilfen beides (Konsole: die Hilfe, Skriptdatei: die Schicht).
function _G.where(name)
  return auto_import.where(name, layer_names(), package.loaded, REPL_HELPERS)
end

-- Ein Spiel bringt eigene Skripte mit; sie werden vor denen der Engine gefunden.
function engine_add_script_directory(directory)
  fennel.path = directory .. "/?.fnl;" .. fennel.path
  fennel["macro-path"] = directory .. "/?.fnl;" .. fennel["macro-path"]
  package.path = directory .. "/?.lua;" .. package.path
end
local search = (fennel.makeSearcher or fennel["make-searcher"])(options)
local fennel_modules = {}
table.insert(package.loaders, function(name)
  local loader, argument = search(name)
  if type(loader) == "function" then fennel_modules[name] = true end
  return loader, argument
end)

-- Meldungsfunktion für Fehler in init, update und Rückrufen (src/script/scripting.f90 gibt sie lua_pcall mit): hängt
-- an die Meldung an, über welche Stellen der Aufruf kam, je Ebene eine Zeile mit Datei, Zeile und Name, höchstens
-- fünf. Dank correlate sind es die Zeilen der Fennel-Quelle. Funktionen in C (error, pcall) sagen nichts und fehlen.
local TRACE_LEVELS = 5

-- Aus dem Namen, den Fennel im erzeugten Lua vergibt, wieder der aus der Quelle: key_down_3f wird key-down?.
local function fennel_name(name)
  name = name:gsub("_(%x%x)", function(code)
    local character = string.char(tonumber(code, 16))
    if character:match("[%p]") and character ~= "_" then return character end
  end)
  return (name:gsub("_", "-"))
end

function engine_error_handler(message)
  local lines = {tostring(message)}
  local shown, hidden, level = 0, 0, 2
  while true do
    local info = debug.getinfo(level, "Sln")
    if not info then break end
    if info.what ~= "C" then
      if shown < TRACE_LEVELS then
        shown = shown + 1
        local name = info.name
        if name and info.short_src:match("%.fnl$") then name = fennel_name(name) end
        lines[#lines + 1] = string.format("    %s:%d%s", info.short_src, info.currentline, name and (" in " .. name) or "")
      else
        hidden = hidden + 1
      end
    end
    level = level + 1
  end
  if hidden > 0 then lines[#lines + 1] = string.format("    ... und %d weitere Ebenen", hidden) end
  return table.concat(lines, "\n")
end

-- Lädt ein Fennel-Skript (neu). Vorher werden die Fennel-Module vergessen, damit F5 auch geänderte Module neu
-- liest. Lua-Module bleiben geladen; das betrifft vor allem die erzeugten FFI-Deklarationen, die LuaJIT bei
-- jeder Wiederholung erneut ablegt und nie freigibt.
function engine_load_fennel(path)
  -- Das erste geladene Skript ist das Spielskript; `--script` nennt dann eine andere Datei. Die Schicht
  -- (behavior_files.game-script) nimmt diesen Pfad, weil project-setting den Schlüssel script nicht herausgibt.
  if rawget(_G, "__engine_start_script") == nil then _G.__engine_start_script = path end
  -- Der Compiler arbeitet mit kurzlebigen ASTs und Makro-Closures. JIT-Spuren seiner Schleifen halten diese
  -- über die vollständige GC hinaus fest; größere Module können so bei jedem F5 den Heap vergrößern.
  -- Nur während des Ladens im Interpreter bleiben. Spielcode läuft danach mit dem bisherigen JIT-Zustand.
  -- Ebenso halten die Spuren, die der Spielcode der alten Fassung im Lauf bekommen hat, deren Funktionen und
  -- Konstanten fest, obwohl nach F5 nichts sie mehr erreicht; sonst wüchse der Lua-Heap mit jedem F5. Deshalb vor
  -- dem Laden alle Spuren verwerfen; der neue Code bekommt seine eigenen.
  local jit = rawget(_G, "jit")
  if jit then jit.flush() end
  local restore_jit = jit and jit.status()
  if restore_jit then jit.off() end
  local function resume_jit()
    if restore_jit then jit.on() end
  end
  -- Verlaufdatei, Auswahl und Reader überleben F5 wie der Zustand des Spiels.
  for name in pairs(fennel_modules) do
    if name ~= "tracks" then package.loaded[name] = nil end
  end
  -- Auch Makro-Module neu lesen.
  for name in pairs(fennel["macro-loaded"]) do fennel["macro-loaded"][name] = nil end
  -- Die erlaubten Globalen je Laden neu: F5 bringt engine und state hinzu. Ohne diese Angabe bildet Fennel dieselbe
  -- Liste je Quelle selbst; der Bau braucht sie aber aus einer Quelle (engine_allowed_globals).
  options.allowedGlobals = engine_allowed_globals()
  fennel_cache.begin()
  local ok, message = xpcall(function() return fennel.dofile(path, options) end, fennel.traceback)
  fennel_cache.finish()
  if not ok then
    resume_jit()
    error(message, 0)
  end
  -- Für die REPL: das Modul engine und sein Zustand unter festen Namen.
  local loaded, engine = pcall(require, "engine")
  if loaded and type(engine) == "table" then
    _G.engine = engine
    _G.state = engine.state
  end
  resume_jit()
end

-- Abzug als Text (scripts/reports.fnl): report, find-things, mark und changes stehen in Konsole und REPL als globale
-- Namen bereit und laden die Schicht beim ersten Aufruf. Fennel schreibt einen globalen Namen mit Bindestrich im
-- erzeugten Lua um (die REPL zu find_2dthings, fennel.eval in Konsole, --report-at und Kanal zu
-- __fnl_global__find_2dthings); deshalb steht find-things unter allen drei Schreibweisen.
for _, name in ipairs({"report", "find-things", "mark", "changes"}) do
  local stub = function(...) return require("reports")[name](...) end
  _G[name] = stub
  if name:find("-", 1, true) then
    _G[(name:gsub("%-", "_2d"))] = stub
    _G["__fnl_global__" .. name:gsub("%-", "_2d")] = stub
  end
end

-- Zeigt einen mehrzeiligen Text (einen Abzug) im Terminal: kurze ganz; lange gehen in eine Datei unter
-- build/reports/ (reports.write-report), und das Terminal nennt Pfad und Zeilenzahl, damit ein Lauf bei wenigen
-- Zeilen bleibt. Mit always (--report-at) entsteht immer die Datei, und im Terminal steht nur die Zeile dazu: Ein
-- Lauf mit mehreren Abzügen bleibt so kurz, und die Dateien zweier Läufe lassen sich mit diff vergleichen. Liefert,
-- was im Terminal stehen soll.
local REPORT_LINES = 30
local report_serial = 0
-- Antworten des Kanals als JSON (Anfrage mit der Marke @json): Text bleibt ganz in der Antwort, keine Auslagerung in eine Datei.
local reply_raw = false
local function report_shown(text, label, always)
  if reply_raw then return text end
  local _, breaks = text:gsub("\n", "\n")
  local lines = breaks + 1
  if lines <= REPORT_LINES and not always then return text end
  -- Eine einzelne Zeile (die Antwort auf mark) braucht keine Datei.
  if lines == 1 then return text end
  local step = _G.engine and _G.engine["step-number"] and _G.engine["step-number"]() or 0
  if not label then
    report_serial = report_serial + 1
    label = "report-" .. report_serial
  end
  local path, written = require("reports")["write-report"](text, string.format("%06d-%s", step, label))
  if not path then return text .. "\n" .. tostring(written) end
  return string.format("Abzug im Schritt %d: %d Zeilen in %s", step, written, path)
end

-- Ein Wert als Text für Konsole und REPL: mehrzeiliger Text roh (so liest sich ein Abzug), alles andere wie Fennel
-- es zeigt.
local function is_struct(value)
  local meta = type(value) == "table" and getmetatable(value)
  return type(meta) == "table" and rawget(meta, "struct-type") ~= nil
end

local function view_value(value)
  if type(value) == "string" and value:find("\n", 1, true) then return report_shown(value) end
  -- Structs und Listen von Structs (find-things) mit Typ und Feldnamen statt als nackte Listen von Werten.
  if is_struct(value) then return tostring(value) end
  if type(value) == "table" and #value > 0 and is_struct(value[1]) then
    local parts = {}
    for i, item in ipairs(value) do parts[i] = is_struct(item) and tostring(item) or fennel.view(item) end
    return "[" .. table.concat(parts, "\n ") .. "]"
  end
  return fennel.view(value)
end

-- Kurzformen für das, was man im laufenden Spiel am häufigsten will (pause, step 10, shot, remember …): unten bei
-- Merktaste und Befehlskanal; --report-at und der Kanal kennen dieselben.
local short_form

-- Ein Befehl an das laufende Spiel, von --report-at (app/main.f90): ein Fennel-Ausdruck, wenn der Text mit einer
-- Klammer beginnt, sonst eine Kurzform (pause, shot …, siehe SHORT_FORMS) oder die Kurzform eines Abzugs (world,
-- things, lights …, oder ein Suchtext wie bei find-things).
-- Ergebnisse, die Text sind, gehen in eine Datei unter build/reports/; im Terminal steht je Abzug eine Zeile mit
-- Pfad und Zeilenzahl (eine einzelne Zeile wie die Antwort auf mark steht selbst da).
function engine_command(text)
  local done, handled, _, message = pcall(short_form, text)
  if done and handled then
    io.write(tostring(message), "\n")
    io.flush()
    return
  end
  local source = text
  local label = text:gsub("[^%w]+", "-"):gsub("^%-+", ""):gsub("%-+$", ""):sub(1, 40)
  if label == "" then label = "report" end
  if not text:match("^%s*%(") then source = string.format("(report %q)", text) end
  local results = {pcall(fennel.eval, source, {correlate = true, ["auto-import"] = true})}
  if results[1] then
    for i = 2, #results do
      if type(results[i]) == "string" then
        io.write(report_shown(results[i], label, true), "\n")
      else
        io.write(fennel.view(results[i]), "\n")
      end
    end
  else
    io.write("Fehler in --report-at „", text, "“: ", tostring(results[2]), "\n")
  end
  io.flush()
  collectgarbage("collect")
  collectgarbage("stop")
end

-- REPL: Die Engine fragt in jedem Frame, ob im Terminal eine Zeile eingegeben wurde, und wertet sie aus.
-- Fennels REPL läuft dafür als Coroutine und wartet in readChunk auf die nächste Zeile.
ffi.cdef[[
struct engine_pollfd { int fd; short events; short revents; };
int poll(struct engine_pollfd *fds, unsigned long count, int timeout);
long read(int fd, void *buffer, size_t count);
int isatty(int fd);
int getpid(void);
int kill(int pid, int signal);
int mkdir(const char *path, unsigned int mode);
]]
local STDIN, POLLIN, BUFFER_SIZE = 0, 1, 4096
local pollfd = ffi.new("struct engine_pollfd[1]")
local buffer = ffi.new("char[?]", BUFFER_SIZE)
local pending = ""
local repl = nil

local function prompt(continuing)
  io.write(continuing and ".. " or ">> ")
  io.flush()
end

-- Startet die REPL, wenn die Eingabe ein Terminal ist oder force gesetzt ist. Liefert, ob sie läuft.
-- Automatische Importe in der REPL: Eine Eingabe wird erst gelesen, bis ihre Klammern geschlossen sind; Namen der
-- Standardschichten, die weder REPL-Locals noch erlaubte Globale sind, kommen als local-Formen davor. Die REPL behält
-- sie als eigene Locals (wie ein von Hand getipptes local); ihre leeren Ergebnisse erscheinen nicht.
-- repl_known: Namen, die ein früherer Vorspann als REPL-Local angelegt hat; set darauf ist wie in Dateien ein Fehler
-- (auto_import.guard). Definiert eine Eingabe einen solchen Namen auf oberster Ebene selbst, gehört er ihr.
local repl_options, repl_skip, repl_known = nil, 0, {}
local function repl_incomplete(text)
  local ok, problem = pcall(function() for _ in fennel.parser(text) do end end)
  return not ok and tostring(problem):find("expected closing delimiter", 1, true) ~= nil
end
local function repl_prelude(text)
  if not repl_options or text:match("^%s*,") then return text end
  local ok, prelude, resolved = pcall(auto_import.resolve, fennel, fennel["compile-string"], text,
                                      {allowedGlobals = repl_options.allowedGlobals, scope = repl_options.scope,
                                       useMetadata = repl_options.useMetadata}, layer_names(), repl_known)
  if not ok then
    io.write("Compile-Fehler: ", tostring(prelude), "\n")
    return "\n"
  end
  for name in pairs(auto_import.top_level_definitions(fennel, text)) do repl_known[name] = nil end
  for _, entry in ipairs(resolved or {}) do
    if not entry[2]:find("^Makro") then repl_known[entry[1]] = true end
  end
  if prelude == "" then return text end
  local _, locals = prelude:gsub("%(local ", "")
  local _, macros = prelude:gsub("%(import%-macros ", "")
  repl_skip = locals + macros
  return prelude .. " " .. text
end

function engine_repl_start(force)
  if not force and ffi.C.isatty(STDIN) == 0 then return false end
  repl = coroutine.create(function()
    fennel.repl({
      readChunk = function(parser_state)
        if parser_state and parser_state["stack-size"] > 0 then
          prompt(true)
          return coroutine.yield()
        end
        prompt(false)
        local text = coroutine.yield()
        while text and repl_incomplete(text) do
          prompt(true)
          local more = coroutine.yield()
          if not more then break end
          text = text .. more
        end
        return text and repl_prelude(text)
      end,
      init = function(opts) repl_options = opts end,
      pp = view_value,
      onValues = function(values)
        if repl_skip > 0 and (#values == 0 or (#values == 1 and values[1] == "nil")) then
          repl_skip = repl_skip - 1
          return
        end
        repl_skip = 0
        io.write(table.concat(values, "\t"), "\n")
      end,
      onError = function(kind, message)
        repl_skip = 0
        local ok, explained = pcall(auto_import.explain, tostring(message), layer_names())
        io.write(tostring(kind), "-Fehler: ", ok and explained or tostring(message), "\n")
      end,
    })
  end)
  -- Der Hinweis kommt vor dem ersten Prompt, damit die Eingabezeile sichtbar mit ">> " beginnt.
  io.write("REPL bereit: Fennel-Ausdrücke hier eingeben, z. B. (engine.entity-count) oder (engine.set-environment-value :ambient :color 1 1 1)\n")
  local ok, message = coroutine.resume(repl)
  if not ok then
    io.write("REPL nicht startbar: ", tostring(message), "\n")
    repl = nil
  end
  return repl ~= nil
end

-- Wertet alle vollständigen Zeilen aus, die seit dem letzten Aufruf eingegeben wurden. Ohne Eingabe kostet
-- der Aufruf einen Systemaufruf und erzeugt keinen Müll.
function engine_repl_poll()
  if not repl then return end
  pollfd[0].fd, pollfd[0].events, pollfd[0].revents = STDIN, POLLIN, 0
  if ffi.C.poll(pollfd, 1, 0) <= 0 then return end

  local count = ffi.C.read(STDIN, buffer, BUFFER_SIZE)
  if count <= 0 then
    -- Eingabe beendet (Strg-D oder Ende einer Pipe).
    repl = nil
    return
  end
  pending = pending .. ffi.string(buffer, count)

  while repl do
    local newline = pending:find("\n", 1, true)
    if not newline then break end
    local line = pending:sub(1, newline)
    pending = pending:sub(newline + 1)
    local ok, message = coroutine.resume(repl, line)
    if not ok then io.write("REPL beendet: ", tostring(message), "\n") end
    if not ok or coroutine.status(repl) == "dead" then repl = nil end
  end

  -- Der Compiler hinterlässt Müll; eine Eingabe ist kein zeitkritischer Moment.
  collectgarbage("collect")
  collectgarbage("stop")
end

-- Konsole im Fenster: F1 blendet am unteren Bildrand eine Eingabezeile mit den letzten Ausgaben ein. Die Engine
-- ruft engine_console in jedem Bild mit dem, was getippt wurde (dazwischen Steuerzeichen für Eingabe, Rücktaste
-- und die Pfeile, siehe CONSOLE_* in src/core/platform.f90), und der Auskunft, ob die Konsole offen ist.
-- Ausgewertet wird jede Zeile für sich als Fennel; engine und state stehen wie in der REPL im Terminal bereit.
local console = {line = "", history = {}, at = 0, output = {}, shown = false, dirty = true}
local LINES, TEXT_SIZE, MARGIN, LAYER = 9, 20, 12, 7
-- Die Overlays rechnen in der 720 hohen Zeichenfläche, auch wenn die Oberfläche in dp rechnet: Ihre Texte tragen
-- deshalb die Einheit :canvas. Ihre Flächen stehen in Bildpunkten, und zwar auf genau denen, die das Raster für das
-- Rechteck in der Zeichenfläche deckt (ein Bildpunkt gehört dazu, wenn seine Mitte innen liegt), auch wo eine Kante
-- auf einen halben Bildpunkt fällt (Kästen runden dort auf). Das Rechteck in der Zeichenfläche bleibt je Kasten
-- gemerkt (overlay_rects); ändert sich die Höhe des Fensters, legt follow_overlay_rects (je Bild aus
-- engine_inspector) die Flächen neu, auch wenn ein Overlay selbst ruht: Sie wachsen so mit wie ihre Texte.
local overlay_rects = {}
local function place_overlay_rect(engine, id, rect, height)
  local scale = height / 720
  local x, y, width, tall = rect[1], rect[2], rect[3], rect[4]
  local x0, y0 = math.ceil(x * scale - 0.5), math.ceil(y * scale - 0.5)
  local x1, y1 = math.ceil((x + width) * scale - 0.5), math.ceil((y + tall) * scale - 0.5)
  engine["set-box-rect"](id, x0, y0, x1 - x0, y1 - y0)
end
local function overlay_rect(engine, id, x, y, width, height)
  local rect = {x, y, width, height, engine["window-height"]()}
  overlay_rects[id] = rect
  place_overlay_rect(engine, id, rect, rect[5])
end
local function follow_overlay_rects(engine)
  local height = nil
  for id, rect in pairs(overlay_rects) do
    height = height or engine["window-height"]()
    if rect[5] ~= height then
      rect[5] = height
      place_overlay_rect(engine, id, rect, height)
    end
  end
end

local function console_say(text)
  -- Der Schriftatlas kennt keinen Tabulator.
  for line in (tostring(text):gsub("\t", "  ") .. "\n"):gmatch("(.-)\n") do
    table.insert(console.output, line)
  end
  while #console.output > 200 do table.remove(console.output, 1) end
  console.dirty = true
end

local function console_evaluate(line)
  console_say(">> " .. line)
  io.write(">> ", line, "\n")
  -- Was die Zeile mit print ausgibt, erscheint auch in der Konsole.
  local real_print = _G.print
  _G.print = function(...)
    local parts = {}
    for i = 1, select("#", ...) do parts[i] = tostring((select(i, ...))) end
    console_say(table.concat(parts, "\t"))
    real_print(...)
  end
  local results = {pcall(fennel.eval, line, {correlate = true, ["auto-import"] = true})}
  _G.print = real_print
  if results[1] then
    local shown = {}
    for i = 2, #results do shown[#shown + 1] = view_value(results[i]) end
    if #shown > 0 then
      console_say(table.concat(shown, "\t"))
      io.write(table.concat(shown, "\t"), "\n")
    end
  else
    -- Von einer Fehlermeldung genügt die erste Zeile; der Rest steht im Terminal.
    local message = tostring(results[2])
    console_say("Fehler: " .. (message:match("^[^\n]*") or message))
    io.write("Fehler: ", message, "\n")
  end
  io.flush()
  collectgarbage("collect")
  collectgarbage("stop")
end

-- Auswertung für die Eingabezeile der Editor-Konsole. Derselbe Weg wie die Konsole im Fenster und die
-- Terminal-REPL; engine und state stehen global bereit. Liefert true und die Ausgabe (print-Zeilen und Werte, je
-- Zeile) oder false und die erste Zeile der Fehlermeldung. Nur im Entwicklungsmodus vorhanden, weil diese Datei
-- dann geladen wird.
function engine_eval_fennel(source)
  local lines = {}
  local real_print = _G.print
  _G.print = function(...)
    local parts = {}
    for i = 1, select("#", ...) do parts[i] = tostring((select(i, ...))) end
    lines[#lines + 1] = table.concat(parts, "\t")
  end
  local results = {pcall(fennel.eval, source, {correlate = true, ["auto-import"] = true})}
  _G.print = real_print
  if results[1] then
    for i = 2, #results do
      local shown = view_value(results[i])
      if shown ~= nil and shown ~= "" then lines[#lines + 1] = shown end
    end
    return true, table.concat(lines, "\n")
  end
  local message = tostring(results[2]):gsub("\27%[[%d;]*m", "")
  return false, (message:match("^[^\n]*") or message)
end

local function console_type(text)
  for i = 1, #text do
    local code = text:byte(i)
    if code == 10 then
      local line = console.line
      console.line = ""
      if line:match("%S") then
        if console.history[#console.history] ~= line then table.insert(console.history, line) end
        console.at = #console.history + 1
        console_evaluate(line)
      end
    elseif code == 8 then
      -- Ein ganzes Zeichen: Folgebytes von UTF-8 gehören zum Byte davor.
      console.line = console.line:gsub("[%z\1-\127\192-\255][\128-\191]*$", "")
    elseif code == 1 then
      if console.at > 1 then
        console.at = console.at - 1
        console.line = console.history[console.at]
      end
    elseif code == 2 then
      if console.at < #console.history then
        console.at = console.at + 1
        console.line = console.history[console.at]
      else
        console.at = #console.history + 1
        console.line = ""
      end
    elseif code >= 32 then
      console.line = console.line .. string.char(code)
    end
  end
  console.dirty = true
end


-- Hat ein Skript mit Thema (ui_theme.use) die Overlays der Entwicklung eingefärbt, nehmen Konsole,
-- Zeitanzeige, Inspektor und Merkzettel dessen Flächen- und Textfarbe (lineare Werte) statt der festen Farben unten.
-- Ohne Thema ist `engine_dev_theme` nil und jedes Bild bleibt gleich.
local function themed(kind, r, g, b, a)
  local theme = _G.engine_dev_theme
  if type(theme) == "table" and theme[kind] then
    local c = theme[kind]
    return c[1], c[2], c[3], c[4] or a
  end
  return r, g, b, a
end

-- Wechselt ein Skript das Thema (ui_theme.use, etwa von dunkel auf hell), tragen die schon angelegten Kästen der
-- Overlays noch die alten Farben.
-- engine_dev_time vergleicht die Tabelle des Themas mit der zuletzt angewendeten und färbt dann um; recolor_overlays
-- ist unten definiert, wo alle Zustände der Overlays bekannt sind. Ohne Themenwechsel ändert sich nichts.
local recolor_overlays
local seen_theme = nil

function engine_console(typed, open)
  local engine = _G.engine
  if type(engine) ~= "table" or not engine.box then return end
  open = open ~= 0
  if not open and not console.shown then return end
  if not console.panel then
    console.panel = engine.box(0, 0, 10, 10)
    engine["set-box-units"](console.panel, "pixels")
    engine["set-box-color"](console.panel, themed("console", 0.02, 0.03, 0.05, 0.93))
    engine["set-box-layer"](console.panel, LAYER)
    console.text = engine["text-box"](MARGIN, 0, TEXT_SIZE)
    engine["set-box-units"](console.text, "canvas")
    engine["set-box-layer"](console.text, LAYER)
    engine["set-box-color"](console.text, themed("text", 0.78, 0.86, 0.8, 1))
    console.input = engine["text-box"](MARGIN, 0, TEXT_SIZE)
    engine["set-box-units"](console.input, "canvas")
    engine["set-box-layer"](console.input, LAYER)
    console_say("Konsole: Fennel-Ausdruck und Eingabe; Pfeile blättern, F1 oder Escape schließt")
  end
  if open ~= console.shown then
    console.shown = open
    engine["set-box-visible"](console.panel, open)
    engine["set-box-visible"](console.text, open)
    engine["set-box-visible"](console.input, open)
    console.dirty = true
  end
  if not open then return end
  if #typed > 0 then console_type(typed) end
  if not console.dirty then return end
  console.dirty = false
  -- Am unteren Rand der Zeichenfläche (720 Einheiten hoch): die letzten Zeilen der Ausgabe, darunter die Eingabe.
  local width = engine["canvas-width"]()
  local height = (LINES + 1) * (TEXT_SIZE + 2) + 2 * MARGIN
  local top = 720 - height
  local columns = math.max(20, math.floor((width - 2 * MARGIN) / (TEXT_SIZE * 0.5)))
  overlay_rect(engine, console.panel, 0, top, width, height)
  local rows = {}
  for i = math.max(1, #console.output - LINES + 1), #console.output do
    rows[#rows + 1] = console.output[i]:sub(1, columns)
  end
  engine["set-box-position"](console.text, MARGIN, top + MARGIN + (LINES - #rows) * (TEXT_SIZE + 2))
  engine["set-box-text"](console.text, table.concat(rows, "\n"))
  engine["set-box-position"](console.input, MARGIN, top + MARGIN + LINES * (TEXT_SIZE + 2))
  engine["set-box-text"](console.input, (">> " .. console.line):sub(-columns + 1) .. "_")
end

-- Anzeigen zum Hinsehen: F3 blendet rechts oben die Zeiten und Zahlen des Bildes ein, F4 schaltet die Debug-Ansichten
-- der Engine durch (Linien im Bild, siehe src/engine/api_debug.f90). Die Engine ruft engine_inspector in jedem
-- Bild mit der Auskunft, ob eine der Tasten gedrückt wurde. Aus der Konsole dasselbe: (_G.engine_inspector 1 0)
-- für F3, (_G.engine_inspector 0 1) für F4; einzelne Ansichten schaltet (engine.set-debug-view :bodies).
local inspector = {stats = false, preset = 1, age = 0, shown = false}

-- Nach engine.clear-world gibt es die Kästen von Konsole und Inspektor nicht mehr: Sie entstehen
-- beim nächsten Gebrauch neu.
function _G.engine_dev_cleared()
  for id in pairs(overlay_rects) do overlay_rects[id] = nil end
  console.panel, console.text, console.input = nil, nil, nil
  console.dirty = true
  inspector.panel, inspector.text = nil, nil
  if _G.engine_time_cleared then _G.engine_time_cleared() end
  if _G.engine_memo_cleared then _G.engine_memo_cleared() end
end
-- Was F4 der Reihe nach zeigt: Name und die Ansichten dazu.
local PRESETS = {
  {"aus"},
  {"Körper", "bodies"},
  {"Wegfindung", "nav"},
  {"Zonen", "zones"},
  {"Licht", "probes", "lights", "shadows"},
}
local STATS_SIZE, STATS_EVERY = 18, 10

local function inspector_text(engine, always)
  local time, count = engine["frame-time"], engine["frame-count"]
  local rows = {}
  if inspector.stats or always then
    local frame = time("frame")
    rows[#rows + 1] = string.format("Bild %6.2f ms  (längstes %.2f)  %4.0f je Sekunde", frame, time("worst"),
                                    frame > 0 and 1000 / frame or 0)
    rows[#rows + 1] = string.format("Körper %.2f  Skript %.2f  Szene %.2f  Zeichnen %.2f", time("physics"),
                                    time("script"), time("scene"), time("draw"))
    rows[#rows + 1] = string.format("Entities %d, sichtbar %d  Aufträge %d + %d Schatten", count("entities"),
                                    count("visible"), count("batches"), count("shadow-batches"))
    rows[#rows + 1] = string.format("Schatten %.2f ms, %.0f Dreiecke", time("shadows"),
                                    engine["stream-stat"]("shadow-triangles"))
    -- Je Ansicht der Schattenkarte, die etwas zeichnet: Stufen der Sonne 1 bis 4, Strahler 5 bis 8.
    for view = 1, 8 do
      local batches = engine["shadow-count"](view, "batches")
      if batches > 0 then
        rows[#rows + 1] = string.format("  %s %d: Aufträge %d, Exemplare %d, Dreiecke %d",
                                        view <= 4 and "Stufe" or "Strahler", view <= 4 and view or view - 4, batches,
                                        engine["shadow-count"](view, "instances"),
                                        engine["shadow-count"](view, "triangles"))
      end
    end
    rows[#rows + 1] = string.format("Körper %d, wach %d  Berührungen %d  Lichter %d", count("bodies"), count("awake"),
                                    count("body-contacts"), count("lights"))
    rows[#rows + 1] = string.format("Partikel %d  Bewuchs %d  Linien %d  Lua %.1f MB", count("particles"),
                                    count("scatter"), count("lines"), collectgarbage("count") / 1024)
    if count("lines-dropped") > 0 then
      rows[#rows + 1] = string.format("%d Linien entfallen (zu viele)", count("lines-dropped"))
    end
  end
  if inspector.preset > 1 then rows[#rows + 1] = "Ansicht (F4): " .. PRESETS[inspector.preset][1] end
  return rows
end

function engine_inspector(stats_key, views_key)
  local engine = _G.engine
  if type(engine) ~= "table" or not engine.box or not engine["frame-time"] then return end
  follow_overlay_rects(engine)
  local changed = false
  if stats_key ~= 0 then
    inspector.stats = not inspector.stats
    changed = true
  end
  if views_key ~= 0 then
    for i = 2, #PRESETS[inspector.preset] do engine["set-debug-view"](PRESETS[inspector.preset][i], false) end
    inspector.preset = inspector.preset % #PRESETS + 1
    for i = 2, #PRESETS[inspector.preset] do engine["set-debug-view"](PRESETS[inspector.preset][i], true) end
    io.write("Debug-Ansicht: ", PRESETS[inspector.preset][1], "\n")
    changed = true
  end
  local wanted = inspector.stats or inspector.preset > 1
  if not wanted and not inspector.shown then return end
  if not inspector.panel then
    inspector.panel = engine.box(0, 0, 10, 10)
    engine["set-box-units"](inspector.panel, "pixels")
    engine["set-box-color"](inspector.panel, themed("panel", 0.02, 0.03, 0.05, 0.88))
    engine["set-box-layer"](inspector.panel, LAYER)
    inspector.text = engine["text-box"](MARGIN, MARGIN, STATS_SIZE)
    engine["set-box-units"](inspector.text, "canvas")
    engine["set-box-layer"](inspector.text, LAYER)
    engine["set-box-color"](inspector.text, themed("text", 0.85, 0.92, 0.85, 1))
  end
  if wanted ~= inspector.shown then
    inspector.shown = wanted
    engine["set-box-visible"](inspector.panel, wanted)
    engine["set-box-visible"](inspector.text, wanted)
    changed = true
  end
  if not wanted then return end
  -- Die Zahlen nur alle paar Bilder neu: So bleiben sie lesbar, und es entsteht wenig Müll.
  inspector.age = inspector.age + 1
  if not changed and inspector.age < STATS_EVERY then return end
  inspector.age = 0
  local rows = inspector_text(engine)
  local longest = 0
  -- Zeichen zählen, nicht Bytes: Folgebytes von UTF-8 gehören zum Byte davor.
  for i = 1, #rows do longest = math.max(longest, select(2, rows[i]:gsub("[^\128-\191]", ""))) end
  -- Rechts oben: Links stehen in den Spielwiesen die Hinweise.
  local width = 2 * MARGIN + longest * STATS_SIZE * 0.5
  local left = engine["canvas-width"]() - width
  overlay_rect(engine, inspector.panel, left, 0, width, 2 * MARGIN + #rows * (STATS_SIZE + 2))
  engine["set-box-position"](inspector.text, left + MARGIN, MARGIN)
  engine["set-box-text"](inspector.text, table.concat(rows, "\n"))
end

-- Zeit zum Hinsehen: Pause, Einzelschritt, Zeitlupe und eine freie Kamera, um Bewegtes im Fenster zu beurteilen
-- (src/engine/api_time.f90, Schleife in app/main.f90). Die Engine ruft engine_dev_time in jedem Bild, auch in der
-- Pause, mit der Taste (Nummer aus TIME_KEYS oder 0), der echten Dauer des Bildes und der Eingabe für die freie Kamera.
--   F8 Pause ein und aus          F9 ein Schritt weiter (hält vorher an; gehalten Schritt um Schritt)
--   F7 langsamer, F10 schneller   F11 zurück auf einfache Zeit (beendet auch die Pause)
--   F2 freie Kamera ein und aus: W A S D oder Pfeile fliegen, Q und E sinken und steigen, Umschalt eilt, die Maus
--      blickt. Sie fliegt mit der echten Zeit, auch in der Pause; das Spiel sieht so lange keine Eingabe, und seine
--      Kamera steht danach wieder genau wie zuvor.
-- Aus Konsole und REPL dasselbe: (_G.engine_time_key :pause), ebenso :step :slower :faster :normal :camera; oder
-- gleich die Funktionen der Engine: (engine.pause-time) (engine.step-once 10) (engine.set-time-scale 0.1)
-- (engine.resume-time). Die Anzeige unten in der Mitte nennt den Stand, solange er nicht der gewöhnliche ist;
-- (_G.engine_time_display false) lässt sie weg (für Bilder, die Byte für Byte verglichen werden).
-- Für Drehbücher: Gibt es die globale Funktion engine-each-image, ruft die Engine sie in jedem Bild mit dessen
-- Nummer (die, die --screenshot-at zählt), auch in der Pause, in der update nicht läuft.
local TIME_KEYS = {"pause", "step", "slower", "faster", "normal", "camera"}
local TIME_SCALES = {1 / 30, 1 / 10, 1 / 4, 1 / 2, 1, 2, 4}
local TIME_NAMES = {"1/30", "1/10", "1/4", "1/2", "1", "2x", "4x"}
local LOOK, PITCH_LIMIT, FLY_SPEED, FLY_FAST = 0.0025, 1.45, 6, 4
local time_view = {image = 0, steps = 0, display = true, shown = false, text = "", fly = nil, hook_broken = false}

local function nearest_scale(scale)
  local best = 1
  for i = 2, #TIME_SCALES do
    if math.abs(math.log(TIME_SCALES[i] / scale)) < math.abs(math.log(TIME_SCALES[best] / scale)) then best = i end
  end
  return best
end

local function free_camera_start(engine)
  local x, y, z = engine["camera-position"]()
  local dx, dy, dz = engine["camera-direction"]()
  time_view.fly = {x = x, y = y, z = z, yaw = math.atan2(dx, dz),
                   pitch = math.asin(math.max(-1, math.min(1, dy)))}
  engine["set-free-camera"](x, y, z, x + dx, y + dy, z + dz)
  -- Im Entwicklungsmodus ohne Wirkung geblieben (etwa nach clear-world ohne Engine): dann gibt es keine.
  if not engine["free-camera?"]() then time_view.fly = nil end
end

-- Die Rechnung der freien Kamera aus scripts/controllers.fnl (spectator), mit der echten Zeit des Bildes.
local function free_camera_fly(engine, seconds, ahead, aside, rise, fast, mouse_x, mouse_y)
  local fly = time_view.fly
  fly.yaw = fly.yaw - LOOK * mouse_x
  fly.pitch = math.max(-PITCH_LIMIT, math.min(PITCH_LIMIT, fly.pitch - LOOK * mouse_y))
  -- yaw 0 blickt entlang +z wie die Drehung einer Entity; vorn (fx, fz), rechts (-fz, fx).
  local fx, fz, cos_pitch = math.sin(fly.yaw), math.cos(fly.yaw), math.cos(fly.pitch)
  local dx, dy, dz = fx * cos_pitch, math.sin(fly.pitch), fz * cos_pitch
  local pace = seconds * FLY_SPEED * (fast ~= 0 and FLY_FAST or 1)
  fly.x = fly.x + pace * (ahead * dx - aside * fz)
  fly.y = fly.y + pace * (ahead * dy + rise)
  fly.z = fly.z + pace * (ahead * dz + aside * fx)
  engine["set-free-camera"](fly.x, fly.y, fly.z, fly.x + dx, fly.y + dy, fly.z + dz)
end

function engine_time_key(name)
  local engine = _G.engine
  if type(engine) ~= "table" or not engine["time-scale"] then return end
  if name == "pause" then
    if engine["time-paused?"]() then engine["resume-time"]() else engine["pause-time"]() end
  elseif name == "step" then
    engine["step-once"](1)
  elseif name == "slower" or name == "faster" then
    local level = nearest_scale(engine["time-scale"]()) + (name == "faster" and 1 or -1)
    engine["set-time-scale"](TIME_SCALES[math.max(1, math.min(#TIME_SCALES, level))])
  elseif name == "normal" then
    engine["set-time-scale"](1)
    engine["resume-time"]()
  elseif name == "camera" then
    if engine["free-camera?"]() then
      engine["remove-free-camera"]()
      time_view.fly = nil
    else
      free_camera_start(engine)
    end
  else
    io.write("engine_time_key kennt pause, step, slower, faster, normal und camera, nicht ", tostring(name), "\n")
  end
end

function engine_time_display(on)
  time_view.display = on ~= false
end

local function time_text(engine, paused, scale, flying)
  local parts = {}
  if paused then
    parts[#parts + 1] = time_view.steps > 0 and string.format("Pause +%d", time_view.steps) or "Pause"
  end
  if scale ~= 1 then
    local level = nearest_scale(scale)
    local name = math.abs(TIME_SCALES[level] - scale) < 1e-4 and TIME_NAMES[level] or string.format("%.3g", scale)
    parts[#parts + 1] = "Zeit " .. name
  end
  if flying then parts[#parts + 1] = "freie Kamera" end
  return table.concat(parts, "   ")
end

function engine_dev_time(key, seconds, ahead, aside, rise, fast, mouse_x, mouse_y)
  local engine = _G.engine
  if type(engine) ~= "table" or not engine.box or not engine["time-scale"] then return end
  time_view.image = time_view.image + 1
  if _G.engine_dev_theme ~= seen_theme then
    seen_theme = _G.engine_dev_theme
    if recolor_overlays then recolor_overlays(engine) end
  end
  local hook = rawget(_G, "engine-each-image")
  if hook and not time_view.hook_broken then
    local ok, message = xpcall(hook, debug.traceback, time_view.image)
    if not ok then
      time_view.hook_broken = true
      io.write("Skriptfehler in engine-each-image (abgeschaltet): ", tostring(message), "\n")
    end
  end
  if key ~= 0 and TIME_KEYS[key] then engine_time_key(TIME_KEYS[key]) end

  local flying = engine["free-camera?"]()
  -- Geflogen wird nur die Kamera, die hier eingeschaltet wurde (Taste, engine_time_key); eine, die ein Skript mit
  -- set-free-camera selbst hinstellt, bleibt, wo es sie haben will.
  if flying and time_view.fly then
    free_camera_fly(engine, seconds, ahead, aside, rise, fast, mouse_x, mouse_y)
  elseif not flying then
    time_view.fly = nil
  end

  -- Die Anzeige: nur neu, wenn sich der Stand ändert; in der Pause zählt sie die einzeln gegangenen Schritte.
  local paused, scale = engine["time-paused?"](), engine["time-scale"]()
  if not paused then
    time_view.steps = 0
  elseif key == 2 then
    time_view.steps = time_view.steps + 1
  end
  local wanted = time_view.display and (paused or scale ~= 1 or flying)
  if not wanted and not time_view.shown then return end
  if wanted and not time_view.panel then
    time_view.panel = engine.box(0, 0, 10, 10)
    engine["set-box-units"](time_view.panel, "pixels")
    engine["set-box-color"](time_view.panel, themed("panel", 0.02, 0.03, 0.05, 0.88))
    engine["set-box-layer"](time_view.panel, LAYER)
    time_view.label = engine["text-box"](MARGIN, MARGIN, STATS_SIZE)
    engine["set-box-units"](time_view.label, "canvas")
    engine["set-box-layer"](time_view.label, LAYER)
    engine["set-box-color"](time_view.label, themed("text", 1.0, 0.85, 0.45, 1))
    time_view.text = ""
  end
  if wanted ~= time_view.shown then
    time_view.shown = wanted
    if time_view.panel then
      engine["set-box-visible"](time_view.panel, wanted)
      engine["set-box-visible"](time_view.label, wanted)
    end
    time_view.text = ""
  end
  if not wanted then return end
  if paused == time_view.was_paused and scale == time_view.was_scale and flying == time_view.was_flying
     and time_view.steps == time_view.was_steps and console.shown == time_view.was_console and time_view.text ~= "" then
    return
  end
  time_view.was_paused, time_view.was_scale, time_view.was_flying = paused, scale, flying
  time_view.was_steps, time_view.was_console = time_view.steps, console.shown
  local text = time_text(engine, paused, scale, flying)
  time_view.text = text
  local width = 2 * MARGIN + select(2, text:gsub("[^\128-\191]", "")) * STATS_SIZE * 0.5
  -- Unten in der Mitte: Oben stehen links die Hinweise der Spielwiesen und rechts die Zeiten des Bildes; ist die
  -- Konsole offen, über ihr.
  local height = 2 * MARGIN + STATS_SIZE + 2
  local left = (engine["canvas-width"]() - width) / 2
  local top = 720 - height - MARGIN - (console.shown and (LINES + 1) * (TEXT_SIZE + 2) + 2 * MARGIN or 0)
  overlay_rect(engine, time_view.panel, left, top, width, height)
  engine["set-box-position"](time_view.label, left + MARGIN, top + MARGIN)
  engine["set-box-text"](time_view.label, text)
end

function _G.engine_time_cleared()
  time_view.panel, time_view.label = nil, nil
  time_view.shown = false
end

-- Merktaste und Befehlskanal: „diese Stelle, jetzt“ für den, der vor dem Fenster sitzt, und Fragen an das laufende
-- Spiel für den, der es von außen untersucht (--listen). Die Engine ruft engine_channel in jedem Bild nach den
-- Schritten der Spiellogik und vor dem Zusammenstellen des Bildes, auch in der Pause (app/main.f90): Abzug, Antwort
-- und Foto zeigen so denselben Stand.
--
-- Merktaste (Umschalt und F8; aus Konsole und REPL (remember) oder (remember "Notiz"); über den Kanal remember):
-- legt build/reports/<Schritt sechsstellig>/ an (unter der Schreibwurzel; ein zweiter Druck im selben Schritt bekommt
-- -2 angehängt) mit
--   photo.png    das Bild dieses Augenblicks, wie das Fenster es zeigt
--   world.txt    (report :world)
--   center.txt   was in der Bildmitte liegt: Strahl von der Kamera durch die Bildmitte gegen Körper (raycast), dazu
--                der Abzug des Getroffenen; mit der freien Kamera (F2) deren Blick
--   camera.txt   Kamera des Spiels, freie Kamera, Pause und Zeitfaktor
--   times.txt    Zeiten und Zahlen des Bildes (was F3 zeigt)
--   note.txt     eine Zeile des Nutzers: (note "Tür schwingt falsch") schreibt sie in den zuletzt angelegten Ordner
-- Im Bild steht danach kurz der Pfad (nicht, wenn der Wunsch über den Kanal oder --report-at kam: Dessen Fotos
-- sollen keine Meldung tragen).
local memo = {last = nil, photo = nil, wish = nil, confirm = nil, shown = 0, can_photo = true}
local MEMO_IMAGES = 300
local channel = {directory = nil, name = nil, request = nil, image = 0, wait = nil, replies = {}, log = nil, taken = false}

local function step_now()
  local engine = _G.engine
  return type(engine) == "table" and engine["step-number"] and engine["step-number"]() or 0
end

-- Strahl durch die Bildmitte: Standort, Richtung und woher er stammt.
local function view_ray(engine)
  local x, y, z = engine["camera-position"]()
  local dx, dy, dz = engine["camera-direction"]()
  local source = "Kamera des Spiels"
  if engine["free-camera?"]() then
    local fly = time_view.fly
    if fly then
      x, y, z = fly.x, fly.y, fly.z
      dx, dy, dz = math.sin(fly.yaw) * math.cos(fly.pitch), math.sin(fly.pitch), math.cos(fly.yaw) * math.cos(fly.pitch)
      source = "freie Kamera"
    else
      source = "Kamera des Spiels; die freie Kamera hat ein Skript gestellt, ihr Blick ist hier nicht bekannt"
    end
  end
  return x, y, z, dx, dy, dz, source
end

local function center_text(engine, reports)
  local num = reports.num
  local x, y, z, dx, dy, dz, source = view_ray(engine)
  local _, _, far = engine["camera-lens"]()
  local rows = {string.format("center  Schritt %d", step_now()),
                string.format("  ray  from %s %s %s  direction %s %s %s  reach %s  (%s)", num(x), num(y), num(z), num(dx),
                              num(dy), num(dz), num(far), source)}
  local body = engine.raycast(x, y, z, dx, dy, dz, far)
  if not body then
    rows[#rows + 1] = "  nothing  (kein Körper im Strahl; Dinge ohne Körper trifft er nicht)"
    return table.concat(rows, "\n")
  end
  local hit = engine["ray-hit"]
  rows[#rows + 1] = string.format("  body  entity %d  distance %s  point %s %s %s  normal %s %s %s  surface %d", body,
                                  num(hit[0]), num(hit[1]), num(hit[2]), num(hit[3]), num(hit[4]), num(hit[5]),
                                  num(hit[6]), hit[7])
  rows[#rows + 1] = string.format("  nearest  entity %d", body)
  rows[#rows + 1] = reports.report(body)
  return table.concat(rows, "\n")
end

local function camera_text(engine, reports)
  local num = reports.num
  local x, y, z = engine["camera-position"]()
  local tx, ty, tz = engine["camera-target"]()
  local dx, dy, dz = engine["camera-direction"]()
  local angle, near, far = engine["camera-lens"]()
  local rows = {string.format("camera  Schritt %d", step_now()),
                string.format("  position %s %s %s", num(x), num(y), num(z)),
                string.format("  target %s %s %s", num(tx), num(ty), num(tz)),
                string.format("  direction %s %s %s", num(dx), num(dy), num(dz)),
                string.format("  lens %s  near %s  far %s", num(angle), num(near), num(far))}
  -- Die Neigung nur, wenn die Kamera geneigt ist.
  if engine["camera-roll"]() ~= 0 then rows[#rows + 1] = string.format("  roll %s", num(engine["camera-roll"]())) end
  if engine["free-camera?"]() then
    local fx, fy, fz, fdx, fdy, fdz, source = view_ray(engine)
    if source == "freie Kamera" then
      rows[#rows + 1] = string.format("  free-camera ja  position %s %s %s  direction %s %s %s", num(fx), num(fy), num(fz),
                                      num(fdx), num(fdy), num(fdz))
    else
      rows[#rows + 1] = "  free-camera ja  (von einem Skript gestellt)"
    end
  else
    rows[#rows + 1] = "  free-camera nein"
  end
  rows[#rows + 1] = string.format("  time  paused %s  scale %s", engine["time-paused?"]() and "ja" or "nein",
                                  num(engine["time-scale"]()))
  return table.concat(rows, "\n")
end

-- Legt den Ordner an und füllt ihn; liefert Pfad und Liste der Teile. Ein Teil, der scheitert, trägt die Meldung,
-- statt die übrigen mitzureißen. Das Foto entsteht nach diesem Bild: engine_channel nennt dem Hauptprogramm den Pfad.
local function remember_now(note, quiet)
  local engine = _G.engine
  local reports = require("reports")
  local step = step_now()
  local base = write_root .. "reports"
  local name, serial = string.format("%06d", step), 1
  while true do
    local taken = io.open(base .. "/" .. name .. "/camera.txt", "r")
    if not taken then break end
    taken:close()
    serial = serial + 1
    name = string.format("%06d-%d", step, serial)
  end
  local parts = {
    {"world", function() return reports.report("world") end},
    {"center", function() return center_text(engine, reports) end},
    {"camera", function() return camera_text(engine, reports) end},
    {"times", function()
      return string.format("times  Schritt %d\n  ", step) .. table.concat(inspector_text(engine, true), "\n  ")
    end},
    {"note", function() return note or "" end},
  }
  local folder, names = nil, {}
  for _, part in ipairs(parts) do
    local ok, text = pcall(part[2])
    if not ok then text = "Fehler: " .. tostring(text) end
    local path, problem = reports["write-report"](text, name .. "/" .. part[1])
    if not path then error(problem, 0) end
    folder = folder or path:match("^(.*)/[^/]*$")
    names[#names + 1] = part[1] .. ".txt"
  end
  if memo.can_photo then
    memo.photo = folder .. "/photo.png"
    table.insert(names, 1, "photo.png")
  end
  memo.last = folder
  if not quiet then
    memo.confirm = "Gemerkt: " .. folder .. "/    Notiz dazu: F1, (note \"Text\")"
    io.write("Gemerkt im Schritt ", step, ": ", folder, "/ (", table.concat(names, " "), ")\n")
    io.flush()
  end
  return folder, names
end

-- Aus Konsole und REPL: Der Ordner entsteht nach den Schritten dieses Bildes, wie beim Druck auf die Taste.
function _G.remember(note)
  memo.wish = note ~= nil and tostring(note) or true
  return "Wird mit diesem Bild gemerkt; der Ordner steht gleich im Terminal und im Bild."
end

-- Eine Zeile des Nutzers zum zuletzt gemerkten Stand.
function _G.note(text)
  if not memo.last then return "Noch nichts gemerkt: erst Umschalt und F8 oder (remember)." end
  local path = memo.last .. "/note.txt"
  local file = io.open(path, "w")
  if not file then return "Die Notiz lässt sich nicht schreiben: " .. path end
  file:write(tostring(text), "\n")
  file:close()
  return "Notiz in " .. path
end

recolor_overlays = function(engine)
  local function recolor(panel, label, kind_panel, kind_text, pr, pg, pb, pa, tr, tg, tb, ta)
    if panel then engine["set-box-color"](panel, themed(kind_panel, pr, pg, pb, pa)) end
    if label then engine["set-box-color"](label, themed(kind_text, tr, tg, tb, ta)) end
  end
  recolor(console.panel, console.text, "console", "text", 0.02, 0.03, 0.05, 0.93, 0.78, 0.86, 0.8, 1)
  recolor(inspector.panel, inspector.text, "panel", "text", 0.02, 0.03, 0.05, 0.88, 0.85, 0.92, 0.85, 1)
  recolor(time_view.panel, time_view.label, "panel", "text", 0.02, 0.03, 0.05, 0.88, 1.0, 0.85, 0.45, 1)
  recolor(memo.panel, memo.label, "panel", "text", 0.02, 0.03, 0.05, 0.88, 0.6, 0.95, 0.7, 1)
end

-- Die Bestätigung im Bild: oben in der Mitte, für MEMO_IMAGES Bilder.
local function memo_show(engine, text)
  if not engine.box then return end
  if not memo.panel then
    memo.panel = engine.box(0, 0, 10, 10)
    engine["set-box-units"](memo.panel, "pixels")
    engine["set-box-color"](memo.panel, themed("panel", 0.02, 0.03, 0.05, 0.88))
    engine["set-box-layer"](memo.panel, LAYER)
    memo.label = engine["text-box"](MARGIN, MARGIN, STATS_SIZE)
    engine["set-box-units"](memo.label, "canvas")
    engine["set-box-layer"](memo.label, LAYER)
    engine["set-box-color"](memo.label, themed("text", 0.6, 0.95, 0.7, 1))
  end
  local width = 2 * MARGIN + select(2, text:gsub("[^\128-\191]", "")) * STATS_SIZE * 0.5
  local left = math.max(0, (engine["canvas-width"]() - width) / 2)
  overlay_rect(engine, memo.panel, left, MARGIN, width, 2 * MARGIN + STATS_SIZE + 2)
  engine["set-box-position"](memo.label, left + MARGIN, 2 * MARGIN)
  engine["set-box-text"](memo.label, text)
  engine["set-box-visible"](memo.panel, true)
  engine["set-box-visible"](memo.label, true)
  memo.shown = MEMO_IMAGES
end

function _G.engine_memo_cleared()
  memo.panel, memo.label = nil, nil
  memo.shown = 0
end

-- Kurzformen, für --report-at und den Kanal. Liefert: ob der Text eine war, ob sie gelang, die Antwort und, worauf
-- der Kanal vor dem Antworten wartet ({images = n}: so viele Bilder, bis das Foto gespeichert ist; {step = n}: bis
-- dieser Schritt gegangen ist, mit pause hält er das Spiel dann an). Wer nach einem Ding sucht, das wie eine Kurzform heißt, schreibt (report "pause").
local SHORT_FORMS = [[Kurzformen (sonst: Fennel-Ausdruck in Klammern, oder ein Abzug wie bei --report-at):
  world things npcs puppets movers vehicles zones lights joints scenes worlds ui state timers particles sound greenery   Abzug dieser Art
  <Suchtext>           Abzug aller Dinge, auf die der Text passt (Typ, Name, Modell)
  shot [name.png]      Foto dieses Bildes nach build/screenshots/ (ohne Name: ask/<Kanal>-<Schritt>.png)
  pause | resume       die Zeit anhalten (alles steht, auch das Skript) | weiterlaufen lassen
  status               nur der Stand (Schritt, Pause, Zeitfaktor), ohne Zeile im Protokoll und ohne Müllabfuhr: für
                       Fragende, die oft nachsehen (der Editor beim Spielen alle 0,5 s)
  tree [fassung] [kennung]   alle lebenden Entities mit Eltern, Name, Komponenten (scripts/running_tree.fnl), mit
                       derselben Fassung nur „same“; mit Kennung dazu deren Werte. Wie status ohne Zeile im Protokoll
                       (der Editor fragt beim Spielen im Takt, Baum „Laufend“)
  step [n]             n Schritte weiter (Vorgabe 1) und wieder Pause; die Antwort kommt nach dem letzten Schritt
  until n              bis zum Schritt n laufen und dort anhalten; die Antwort kommt, wenn er erreicht ist (Fehler,
                       wenn er schon vorbei ist). Für die erste Frage an einen Lauf, der mit --report-at n pause
                       gestartet ist: Sie wartet, bis er dort steht
  scale x              Zeitfaktor (0.1 ist Zehntelzeit, 1 die gewöhnliche)
  remember [Notiz]     Merktaste: Ordner build/reports/<Schritt>/ mit Foto, Welt, Bildmitte, Kamera, Zeiten, Notiz
  note <Text>          Notiz zum zuletzt gemerkten Stand
  quit                 das Spiel beenden
  help                 diese Liste

Eingaben, Elemente, Befehle (Einheit der Oberfläche, im Editor dp; jede Eingabe braucht einen Schritt der Spiellogik, in
der Pause geht je ein Einzelschritt; die Antwort kommt, wenn die Oberfläche geantwortet hat):
  pointer [x y]        Zeiger setzen; ohne Zahlen: Ort, Element darunter, Zeigerform, gehaltene Tasten
  move x y [n] | move <Ziel>      Zeiger in n Schritten (Vorgabe 4) dorthin führen; hover <Ziel> ebenso
  down [taste] | up [taste]       Maustaste halten | loslassen (left, middle, right; Vorgabe left)
  click [taste] <Ziel> | rclick <Ziel> | dclick <Ziel>   Klick | Rechtsklick | Doppelklick; ohne Ziel am Zeiger
  drag x1 y1 x2 y2 [n]            Ziehen mit der linken Taste über n Schritte (Vorgabe 8); dragby <Ziel> dx dy [n]
  wheel dy [dx]        Rad drehen (positiv: vom Nutzer weg, nach oben)
  key <kombination>…   Taste drücken und lösen: key ctrl+shift+s, key enter, key escape, key a b c
  keydown <taste> | keyup <taste> | hold <taste> <schritte>     halten, lösen, n Schritte halten
  repeat <taste> [n]   n Wiederholungen der gehaltenen Taste vortäuschen (key-repeat am Fokusziel), je eine je Schritt
  type <Text>          Text tippen (UTF-8, Umlaute; "…" bewahrt Leerzeichen am Rand, \n ist Zeilenwechsel)
  release              Zeiger, Tasten und Maustasten des Kanals zurückgeben (die Maus des Fensters gilt wieder)
  find <Suche>         Elemente finden: #name, "Text" (genau) oder Text (enthält), role:rolle, kind:art, @kennung;
                       zeigt Rechteck, Mitte, Zustand, ob erreichbar, Pfad
  <Ziel>               wie die Suche; ein Ort ist x y, hinter einer Suche wählt eine Zahl den n-ten Treffer
  commands [Filter]    Befehle des Registers (Kennung, Titel, Gruppe, Kürzel, aktiv/gesperrt, angehakt)
  run <befehl>         einen Befehl des Registers ausführen (wie über das Menü)
Mit der Marke @json in der ersten Zeile kommt jede Antwort als ein JSON-Objekt {ok, step, paused, scale, text, result}.]]

-- Kurzformen für Eingaben, Elemente und Befehle: scripts/channel_control.fnl (wird erst bei der ersten geladen).
local CONTROL_VERBS = {pointer = true, move = true, hover = true, down = true, up = true, click = true,
  rclick = true, dclick = true, drag = true, dragby = true, wheel = true, key = true, keydown = true, keyup = true,
  hold = true, ["repeat"] = true, type = true, release = true, find = true, commands = true, run = true}

short_form = function(text)
  local engine = _G.engine
  local word, rest = text:match("^%s*([%a]+)%s*(.-)%s*$")
  if not word or type(engine) ~= "table" or not engine["step-number"] then return false end
  local step = step_now()
  if word == "help" and rest == "" then
    return true, true, SHORT_FORMS
  elseif word == "pause" and rest == "" then
    engine["pause-time"]()
    if not engine["time-paused?"]() then return true, false, "Fehler: Die Pause der Entwicklung gibt es hier nicht." end
    return true, true, "Pause"
  elseif word == "resume" and rest == "" then
    engine["resume-time"]()
    return true, true, "läuft weiter"
  elseif word == "step" and (rest == "" or rest:match("^%d+$")) then
    local count = math.max(1, tonumber(rest) or 1)
    engine["step-once"](count)
    if not engine["time-paused?"]() then return true, false, "Fehler: Einzelschritte gibt es hier nicht." end
    return true, true, string.format("%d %s weiter, Pause", count, count == 1 and "Schritt" or "Schritte"),
           {step = step + count}
  elseif word == "until" and rest:match("^%d+$") then
    local target = tonumber(rest)
    if step > target then
      return true, false, string.format("Fehler: Schritt %d ist vorbei (das Spiel steht im Schritt %d).", target, step)
    end
    if step == target then
      engine["pause-time"]()
      return true, true, string.format("Schritt %d erreicht, Pause", target)
    end
    -- In der Pause sind es Einzelschritte; sonst läuft das Spiel weiter, und der Kanal hält es an, sobald der
    -- Schritt gegangen ist (in festen Schritten genau dort; im Fenster, wo ein Bild mehrere Schritte gehen kann,
    -- beim ersten Bild danach).
    if engine["time-paused?"]() then engine["step-once"](target - step) end
    return true, true, string.format("Schritt %d erreicht, Pause", target), {step = target, pause = true}
  elseif word == "scale" and tonumber(rest) then
    engine["set-time-scale"](tonumber(rest))
    return true, true, string.format("Zeitfaktor %.4g", engine["time-scale"]())
  elseif word == "shot" and (rest == "" or rest:match("^[%w%._%-/]+$")) then
    local name = rest
    if name == "" then name = string.format("ask/%s%06d.png", channel.name and (channel.name .. "-") or "", step) end
    if not name:match("%.png$") then name = name .. ".png" end
    if not engine.screenshot(name) then
      return true, false, "Fehler: kein Foto (ohne Grafik, oder der Name taugt nicht: " .. name .. ")"
    end
    -- engine.screenshot legt unter W/screenshots/ ab (capture_directory); die Antwort nennt denselben Ort.
    return true, true, string.format("Bildschirmfoto im Schritt %d: %sscreenshots/%s", step, write_root, name),
           {images = 1}
  elseif word == "remember" then
    local folder, names = remember_now(rest ~= "" and rest or nil, true)
    return true, true, string.format("Gemerkt im Schritt %d: %s/ (%s)", step, folder, table.concat(names, " ")),
           {images = 1}
  elseif word == "note" and rest ~= "" then
    local answer = _G.note(rest)
    return true, answer:match("^Notiz in ") ~= nil, answer
  elseif word == "tree" then
    -- Bei --report-at und in der Konsole geht die Liste in eine Datei wie jeder Abzug (der Kanal antwortet weiter
    -- unten in channel_poll ohne diesen Weg; beide nehmen dieselbe Prüfung der Angaben, running_tree.parse-args).
    local done, answer = pcall(require("running_tree").answer, rest)
    if not done then return true, false, "Fehler: " .. tostring(answer) end
    return true, true, report_shown(answer, "tree", true)
  elseif word == "quit" and rest == "" then
    engine.quit()
    return true, true, "Das Spiel beendet sich."
  elseif CONTROL_VERBS[word] then
    local handled, ok, message, job, data = require("channel_control").short(word, rest, {channel = channel.directory ~= nil})
    return handled, ok, message, job, data
  end
  return false
end

-- Befehlskanal (--listen name): Anfragen kommen als Datei build/control/<name>/request (erste Zeile eine Kennung
-- des Fragenden, danach der Text: Kurzform oder Fennel-Ausdruck), die Antwort geht nach reply.<Kennung> (erste
-- Zeile ok oder error, zweite der Schritt und der Stand der Zeit, danach Ausgabe und Ergebnis; über 30 Zeilen als
-- Datei unter build/reports/, die Antwort nennt Pfad und Zeilenzahl). Beide Seiten schreiben unter anderem Namen
-- und benennen um: Niemand liest eine halbe Datei. Die Datei pid nennt den Prozess, solange er lauscht; log hält
-- je Anfrage Schritt, Bild und Text fest (ein Lauf mit Anfragen ist nur damit nachvollziehbar). Eine Anfrage nach
-- der anderen: Die nächste liest das Spiel erst, wenn die laufende beantwortet ist. Ohne Anfrage kostet das
-- Nachsehen einen Systemaufruf je Bild (das Öffnen der Datei scheitert).
local function channel_values(...)
  return select("#", ...), {...}
end

local function channel_run(text)
  local handled, ok, message, wait, data = short_form(text)
  if handled then return ok, message, wait, data end
  local source = text
  local label = text:gsub("[^%w]+", "-"):gsub("^%-+", ""):gsub("%-+$", ""):sub(1, 40)
  if label == "" then label = "report" end
  if not text:match("^%s*%(") then source = string.format("(report %q)", text) end
  -- Was der Ausdruck mit print ausgibt, gehört zur Antwort.
  local lines = {}
  local real_print = _G.print
  _G.print = function(...)
    local parts = {}
    for i = 1, select("#", ...) do parts[i] = tostring((select(i, ...))) end
    lines[#lines + 1] = table.concat(parts, "\t")
  end
  local count, results = channel_values(pcall(fennel.eval, source, {correlate = true, ["auto-import"] = true}))
  _G.print = real_print
  local printed = #lines
  if not results[1] then
    -- Fennel hebt die Stelle eines Lesefehlers mit Steuerzeichen für das Terminal hervor; in der Antwort stören sie.
    lines[#lines + 1] = "Fehler: " .. tostring(results[2]):gsub("\27%[[%d;]*m", "")
    return false, table.concat(lines, "\n")
  end
  local data = nil
  if reply_raw then
    -- JSON: was ausgegeben wurde und die Ergebnisse als Werte, nicht nur als Text.
    local control = require("channel_control")
    local output, values = {}, {}
    for i = 1, printed do output[i] = lines[i] end
    for i = 2, count do values[i - 1] = control.plain(results[i], 0) end
    data = {output = output, results = values}
  end
  for i = 2, count do
    lines[#lines + 1] = type(results[i]) == "string" and results[i] or view_value(results[i])
  end
  return true, report_shown(table.concat(lines, "\n"), label), nil, data
end

local function channel_reply(id, ok, text, data, json)
  local engine = _G.engine
  local state = string.format("Schritt %d", step_now())
  if engine["time-paused?"]() then state = state .. ", Pause" end
  if engine["time-scale"]() ~= 1 then state = state .. string.format(", Zeitfaktor %.4g", engine["time-scale"]()) end
  local path = channel.directory .. "/reply." .. id
  local file = io.open(path .. ".tmp", "w")
  if not file then
    io.write("Kanal: Die Antwort lässt sich nicht schreiben: ", path, "\n")
    return
  end
  if json then
    -- Eine Zeile JSON statt der Zeile mit dem Stand: der Stand steht im Objekt.
    local body = require("channel_control")["reply-json"](step_now(), engine["time-paused?"](), engine["time-scale"](), ok, text, data)
    file:write(ok and "ok" or "error", "\n", body, "\n")
  else
    file:write(ok and "ok" or "error", "\n", state, "\n", tostring(text), "\n")
  end
  file:close()
  os.rename(path .. ".tmp", path)
  -- Antworten, die niemand abholt (der Fragende gab auf), bleiben nicht für immer liegen.
  local replies = channel.replies
  replies[#replies + 1] = path
  if #replies > 16 then os.remove(table.remove(replies, 1)) end
end

local function channel_poll()
  local wait = channel.wait
  if wait then
    if wait.tick then
      -- Ein Auftrag aus channel_control.fnl (Eingaben): läuft Schritt um Schritt und antwortet, wenn er fertig ist.
      local done, ok, text, data = wait.tick()
      if not done then return end
      channel.wait = nil
      channel_reply(wait.id, ok, text, data, wait.json)
      return
    end
    if wait.images then
      wait.images = wait.images - 1
      if wait.images > 0 then return end
    elseif step_now() < wait.step then
      return
    end
    if wait.pause then _G.engine["pause-time"]() end
    channel.wait = nil
    channel_reply(wait.id, wait.ok, wait.text, nil, wait.json)
    return
  end
  local file = io.open(channel.request, "r")
  if not file then return end
  local content = file:read("*a")
  file:close()
  os.remove(channel.request)
  channel.taken = true
  local id, text = content:match("^([%w%-]+)\n(.*)$")
  if not id then
    io.write("Kanal: unlesbare Anfrage verworfen\n")
    return
  end
  text = text:gsub("%s+$", "")
  -- Antwort als JSON: erste Zeile des Textes ist die Marke @json.
  local json = false
  if text:sub(1, 6) == "@json\n" then
    json = true
    text = text:sub(7)
  end
  -- Kurzform status: nur der Stand, den jede Antwort ohnehin trägt. Ein Fragender, der oft nachsieht, schreibt so
  -- keine Zeile ins Protokoll und löst keine volle Müllabfuhr aus; kein Kompilat, kein Abzug.
  if text == "status" then
    channel_reply(id, true, "status", nil, json)
    return
  end
  -- Kurzform tree: Der Editor fragt im Takt nach der laufenden Welt; ebenso ohne Zeile im Protokoll und ohne volle
  -- Müllabfuhr (die Antwort ist kein Kompilat; der Schritt räumt in Stufen auf). Das Modul erst laden, wenn der Text
  -- mit tree beginnt (sonst kostet jede Anfrage nichts mehr als vorher).
  local tree_rest = text:sub(1, 4) == "tree" and require("running_tree")["tree-request"](text)
  if tree_rest then
    local done, answer = pcall(require("running_tree").answer, tree_rest)
    channel_reply(id, done, done and answer or ("Fehler: " .. tostring(answer)), nil, json)
    -- In der Pause läuft kein update, und mit ihm kein Schritt des Sammlers (scripting.f90); die Antwort hinterlässt
    -- Müll. Ein begrenzter Schritt räumt ihn auf, danach steht der Sammler wieder.
    collectgarbage("step", 256)
    collectgarbage("stop")
    return
  end
  if channel.log then
    channel.log:write(string.format("%d\t%d\t%s\n", step_now(), channel.image, (text:gsub("\n", "\\n"))))
    channel.log:flush()
  end
  reply_raw = json
  local done, ok, reply, pause, data = pcall(channel_run, text)
  reply_raw = false
  if not done then ok, reply, pause, data = false, "Fehler: " .. tostring(ok), nil, nil end
  if pause then
    pause.id, pause.ok, pause.text, pause.json = id, ok, reply, json
    channel.wait = pause
  else
    channel_reply(id, ok, reply, data, json)
  end
  -- Der Compiler hinterlässt Müll; eine Anfrage ist kein zeitkritischer Moment.
  collectgarbage("collect")
  collectgarbage("stop")
end

-- Liefert, ob der Lauf lauscht. Lauscht unter dem Namen schon ein lebender Prozess, lauscht dieser nicht.
-- name: ein Name (Verzeichnis W/control/<name>) oder, mit /, das Verzeichnis selbst (der Editor gibt so seinem Spiel
-- den Ort vor; das Hauptprogramm hat den Wert geprüft).
function engine_listen_start(name)
  local directory = name:find("/", 1, true) and name or (write_root .. "control/" .. name)
  name = directory:match("([^/]+)$")
  -- Jede Stufe anlegen (wie mkdir -p): build/control/<name>, W/control/<name> oder das genannte Verzeichnis.
  local prefix = directory:sub(1, 1) == "/" and "" or nil
  for part in directory:gmatch("[^/]+") do
    prefix = prefix and (prefix .. "/" .. part) or part
    ffi.C.mkdir(prefix, 493)
  end
  local pid = ffi.C.getpid()
  local file = io.open(directory .. "/pid", "r")
  if file then
    local other = tonumber(file:read("*l") or "")
    file:close()
    if other and other ~= pid and ffi.C.kill(other, 0) == 0 then
      io.write("--listen: Unter ", directory, " lauscht schon der Prozess ", other, "; dieser Lauf lauscht nicht.\n")
      return false
    end
  end
  -- Reste eines früheren Laufs (eine Anfrage, die niemand mehr las; Antworten, die niemand abholte).
  os.remove(directory .. "/request")
  os.execute("rm -f '" .. directory .. "'/reply.* '" .. directory .. "'/.ask.*")
  file = io.open(directory .. "/pid.tmp", "w")
  if not file then
    io.write("--listen: ", directory, " lässt sich nicht anlegen; dieser Lauf lauscht nicht.\n")
    return false
  end
  file:write(pid, "\n")
  file:close()
  os.rename(directory .. "/pid.tmp", directory .. "/pid")
  channel.directory, channel.name, channel.request = directory, name, directory .. "/request"
  channel.log = io.open(directory .. "/log", "w")
  io.write("Kanal: lauscht unter ", directory, " (Anfrage help nennt die Kurzformen)\n")
  io.flush()
  return true
end

-- Am Ende des Laufs: Wer danach fragt, erfährt, dass niemand mehr lauscht. Antworten bleiben liegen (die auf quit
-- holt der Fragende erst nach dem Ende ab); der nächste Lauf unter dem Namen räumt sie weg.
function engine_listen_stop()
  if not channel.directory then return end
  local wait = channel.wait
  if wait then
    channel.wait = nil
    channel_reply(wait.id, wait.tick and false or wait.ok,
                  tostring(wait.text or "") .. "\n(Der Lauf endete, bevor die Anfrage ganz erledigt war.)", nil, wait.json)
  end
  os.remove(channel.request)
  os.remove(channel.directory .. "/pid")
  if channel.log then channel.log:close() end
  channel.directory = nil
end

function engine_channel(key, photos)
  local engine = _G.engine
  if type(engine) ~= "table" or not engine["step-number"] then return end
  channel.image = channel.image + 1
  memo.can_photo = photos ~= 0
  -- Die Bestätigung erscheint erst im Bild nach dem Foto und verschwindet von selbst.
  if memo.confirm then
    memo_show(engine, memo.confirm)
    memo.confirm = nil
  elseif memo.shown > 0 then
    memo.shown = memo.shown - 1
    if memo.shown == 0 and memo.panel then
      engine["set-box-visible"](memo.panel, false)
      engine["set-box-visible"](memo.label, false)
    end
  end
  if key ~= 0 or memo.wish then
    local note = type(memo.wish) == "string" and memo.wish or nil
    memo.wish = nil
    local ok, message = pcall(remember_now, note, false)
    if not ok then io.write("Merktaste: ", tostring(message), "\n") end
    collectgarbage("collect")
    collectgarbage("stop")
  end
  channel.taken = false
  if channel.directory then channel_poll() end
  local photo = memo.photo
  memo.photo = nil
  -- Zweiter Wert: ob der Kanal gerade arbeitet (eine Anfrage kam, ein Auftrag läuft, die Merktaste); redraw = on-demand
  -- zeichnet dann in jedem Durchgang.
  local busy = channel.taken or channel.wait ~= nil or key ~= 0 or photo ~= nil
  if photo and memo.can_photo then return photo, busy end
  return nil, busy
end

-- Die feste Prüfliste (engine_allowed_globals oben): die Umgebung, wie diese Datei sie hinterlässt.
fixed_globals = {}
for name in pairs(_G) do
  if not REPL_HELPERS[name] then fixed_globals[#fixed_globals + 1] = tostring(name) end
end
table.sort(fixed_globals)
