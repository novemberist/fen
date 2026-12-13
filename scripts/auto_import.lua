-- Automatische Importe: Ein Name, den eine Fennel-Quelle benutzt, ohne ihn zu binden, und der kein erlaubter
-- globaler Name ist, wird in den zehn Standardschichten (Satz A) nachgeschlagen. Treffer werden ein Vorspann aus
-- echten local-Zeilen und import-macros in Zeile 1 vor der Quelle; Zeilen der Quelle verschieben sich nicht.
--
--   Satz A:        things scenes worlds controllers actions movers npcs effects ui_game dice
--   Modultabellen: engine und die Schichten unter ihrem Namen (ui-game für ui_game), etwa engine.position-x
--   Makros:        abstract struct mutable-struct component generic method (types-macros), when-let if-let
--                  (core-macros); nur in Rufstellung
--
-- Vorrang: was die Datei bindet, dann erlaubte globale Namen, dann ausgeschriebenes require, zuletzt Satz A.
-- Eine Quelle, die ohne Auflösung übersetzt (vollständiger Kopf), ergibt dasselbe Lua wie ohne dieses Modul: Erst wenn
-- das Übersetzen an einem unbekannten Namen scheitert, wird aufgelöst. Fehler: mehrdeutige Namen (zwei Schichten, zwei
-- Werte) mit Kandidaten; ein aufgelöster Name, den die Datei später auf oberster Ebene selbst definiert (Verwendung
-- vor der Definition); unbekannte Namen wie ohne dieses Modul, dazu ein Vorschlag aus Satz A, Makros und den eigenen
-- Namen.
--
-- Reines Lua ohne Fennel beim Laden (tools/layer_names.lua liest nur die Listen); Fennel kommt über install/resolve
-- als Argument. Benutzt von tools/fennel_compile.lua (Bau, PUC Lua), scripts/dev_bootstrap.lua (Entwicklungsmodus,
-- REPL, Konsole, Kanal) und scripts/runtime_fennel.lua (Fennel-Laufzeit im Paket).
local M = {}
-- Stand der Regeln: Der Vorspann-Cache (fennel_cache.preludes) nimmt ihn in seinen Schlüssel; wer eine Prüfung in
-- resolve ändert, zählt ihn hoch.
M.RULES = "name-guard-1"

M.LAYERS = {"things", "scenes", "worlds", "controllers", "actions", "movers", "npcs", "effects", "ui_game", "dice"}
M.MODULES = {engine = "engine", things = "things", scenes = "scenes", worlds = "worlds", controllers = "controllers",
             actions = "actions", movers = "movers", npcs = "npcs", effects = "effects", ["ui-game"] = "ui_game",
             dice = "dice"}
-- Schichten außerhalb von Satz A: nur für den Hinweis bei einem unbekannten Namen, nie aufgelöst.
M.HINT_LAYERS = {"timers", "signals", "countdowns", "sequences", "saves", "snapshots", "tags", "zones", "decals",
                 "vehicles", "puppets", "lang", "animation_graphs", "entity_scripts", "component_types", "ui", "keys",
                 "types", "switches", "data_tables"}
M.MACRO_MODULES = {{"types-macros", {"abstract", "struct", "mutable-struct", "component", "generic", "method"}},
                   {"core-macros", {"when-let", "if-let"}}}
M.MACROS = {}
for _, entry in ipairs(M.MACRO_MODULES) do
  for _, name in ipairs(entry[2]) do M.MACROS[name] = entry[1] end
end
local layer_rank = {}
for index, layer in ipairs(M.LAYERS) do layer_rank[layer] = index end

-- Ob ein Schlüssel als Name in Fennel taugt (keine Punkte, Doppelpunkte, Leerzeichen, Klammern).
function M.symbol_name(name)
  return name:match("^[^%s%.:;\"'`,~@%(%)%[%]{}#0-9][^%s%.:;\"'`,~@%(%)%[%]{}]*$") ~= nil and name ~= "&"
end

-- Gilt die Auflösung für diese Quelle? Aus für die Schichten unter scripts/ der Engine (sie binden nur engine_c,
-- engine_base, ffi oder andere Schichten ausdrücklich; eine Schicht, die eine andere automatisch bekäme, liefe in
-- Ladekreise), an für Drehbücher, Spielwiesen und Messskripte dort und für alles andere.
function M.applies(filename)
  if not filename then return true end
  local name = filename:gsub("\\", "/"):gsub("^%./", ""):match("^scripts/([^/]+)%.fnl$")
  if not name then return true end
  return name:match("^test_") ~= nil or name:match("^play_") ~= nil or name:match("^bench_") ~= nil
end

-- Ähnlichkeit zweier Namen wie difflib (2 · gemeinsame Teilfolge / Summe der Längen).
local function similarity(a, b)
  local la, lb = #a, #b
  if la == 0 or lb == 0 then return 0 end
  if math.abs(la - lb) * 5 > la + lb then return 0 end
  local previous, current = {}, {}
  for j = 0, lb do previous[j] = 0 end
  for i = 1, la do
    current[0] = 0
    local ai = a:byte(i)
    for j = 1, lb do
      if ai == b:byte(j) then current[j] = previous[j - 1] + 1
      else current[j] = math.max(previous[j], current[j - 1]) end
    end
    previous, current = current, previous
  end
  return 2 * previous[lb] / (la + lb)
end
M.similarity = similarity

-- Der ähnlichste bekannte Name (Schwelle 0,8) mit seiner Herkunft, oder nil.
function M.suggest(name, names, locals)
  local best, best_score, origin = nil, 0.8 - 1e-9, nil
  local function consider(candidate, from)
    if candidate == name then return end
    local score = similarity(name, candidate)
    if score > best_score or (score == best_score and best and candidate < best) then
      best, best_score, origin = candidate, score, from
    end
  end
  for candidate in pairs(locals or {}) do consider(candidate, "eigener Name") end
  for candidate, layer in pairs(names) do consider(candidate, layer) end
  for candidate in pairs(M.MODULES) do consider(candidate, "Modultabelle") end
  for candidate, module in pairs(M.MACROS) do consider(candidate, "Makro aus " .. module) end
  if best then return best, origin end
end

-- Liste der Namen (Name -> Schicht), erzeugt von tools/layer_names.lua. Entwicklungsmodus und Bau lesen dieselbe
-- Datei build/scripts/_layer_names.lua; refresh gleicht sie mit den schon geladenen Schichten ab (F5 nach einem neuen
-- Export, ohne neu zu bauen).
local lists = {}
function M.load_names(path)
  local cached = lists[path]
  if cached then return cached end
  local chunk, message = loadfile(path)
  if not chunk then
    error("automatische Importe: die Liste der Schichten fehlt (" .. tostring(message) .. "); ./build.sh erzeugt sie", 0)
  end
  local names = chunk()
  local list = {names = names, ambiguous = {}, signature = tostring(#names)}
  -- Prüfsumme unabhängig von der Folge von pairs: je Name eine eigene, dann addiert.
  local count, sum = 0, 0
  for name, layer in pairs(names) do
    count = count + 1
    local one = layer_rank[layer] or 0
    for i = 1, #name do one = (one * 31 + name:byte(i)) % 2147483647 end
    sum = (sum + one) % 2147483647
  end
  list.signature = count .. ":" .. sum
  list.hints_path = path:gsub("_layer_names%.lua$", "_layer_hints.lua")
  lists[path] = list
  return list
end

-- Abgleich mit den geladenen Schichten (package.loaded): neue, entfernte und mehrdeutige Namen ohne neuen Bau.
-- Liefert eine neue Liste, wenn sich etwas geändert hat, sonst die gegebene.
function M.refresh(list, loaded)
  local changed, names, ambiguous = false, {}, {}
  for name, layer in pairs(list.names) do names[name] = layer end
  local seen = {}
  for _, layer in ipairs(M.LAYERS) do
    local exports = loaded[layer]
    if type(exports) == "table" then
      for name, layer_of in pairs(list.names) do
        if layer_of == layer and exports[name] == nil then names[name] = nil; changed = true end
      end
      for name, value in pairs(exports) do
        if type(name) == "string" and M.symbol_name(name) then
          local first = seen[name]
          if first == nil then
            seen[name] = {layer, value}
            if names[name] == nil then names[name] = layer; changed = true end
          elseif not rawequal(first[2], value) then
            ambiguous[name] = ambiguous[name] or {first[1]}
            table.insert(ambiguous[name], layer)
            changed = true
          end
        end
      end
    end
  end
  if not changed then return list end
  local signature = {list.signature}
  local keys = {}
  for name in pairs(names) do keys[#keys + 1] = name end
  table.sort(keys)
  for _, name in ipairs(keys) do
    if names[name] ~= list.names[name] then signature[#signature + 1] = name .. "=" .. names[name] end
  end
  for name in pairs(list.names) do
    if names[name] == nil then signature[#signature + 1] = "-" .. name end
  end
  local doubtful = {}
  for name in pairs(ambiguous) do doubtful[#doubtful + 1] = name end
  table.sort(doubtful)
  for _, name in ipairs(doubtful) do signature[#signature + 1] = "?" .. name end
  table.sort(signature)
  return {names = names, ambiguous = ambiguous, signature = table.concat(signature, ","), hints_path = list.hints_path}
end

local function message_at(ast, filename, text)
  local line = type(ast) == "table" and ast.line or "?"
  local col = type(ast) == "table" and ast.col or "?"
  return string.format("%s:%s:%s: Compile error: %s", filename or "unknown", tostring(line), tostring(col), text)
end

-- Auf oberster Ebene gebundene Namen der Quelle mit Zeile: local, var, global, fn, lambda, λ, macro.
local DEFINERS = {["local"] = true, var = true, global = true, fn = true, lambda = true, ["\206\187"] = true,
                  macro = true}
local function top_level_definitions(fennel, source, filename)
  local found = {}
  local function bind(target, line)
    if fennel["sym?"](target) then
      local name = tostring(target)
      if name ~= "&" and name ~= "&as" and not name:find("[.:]") and not found[name] then found[name] = line end
    elseif type(target) == "table" then
      for key, value in pairs(target) do
        if type(key) == "number" or fennel["sym?"](value) or type(value) == "table" then bind(value, line) end
      end
    end
  end
  local ok = pcall(function()
    for good, form in fennel.parser(source, filename) do
      if not good then break end
      local head = fennel["list?"](form) and fennel["sym?"](form[1]) and tostring(form[1])
      if head and DEFINERS[head] and form[2] ~= nil then
        -- fn, lambda, λ und macro binden nur ihren Namen (eine namenlose Funktion bindet oben nichts).
        local named = head == "local" or head == "var" or head == "global" or fennel["sym?"](form[2])
        if named then bind(form[2], form.line or (type(form[2]) == "table" and form[2].line)) end
      end
    end
  end)
  return ok and found or {}
end
M.top_level_definitions = top_level_definitions

local function unknown_name(message)
  return type(message) == "string" and message:match("unknown identifier: ([^%s;]+)")
end

-- Ein Name, der an seiner Stelle nicht gebunden ist: „unknown identifier: x“, oder der Folgefehler „expected local x“
-- von (set x.feld …) mit unbekanntem x. Eine Erkennung für Sammeln, Übersetzen und Meldung.
local function missing_name(message)
  if type(message) ~= "string" then return nil end
  return unknown_name(message) or message:match("expected local ([^%s%.:;]+)")
end
M.missing_name = missing_name

-- Übersetzt mit einem Kindbereich von options.scope (REPL), ohne den Bereich der REPL zu verändern: Fennel merkt einen
-- globalen Bezug auf oberster Ebene im Elternbereich (refedglobals), und ein späteres (local light …) im Vorspann
-- schlüge dann mit „use of global light is aliased by a local“ fehl. Liefert ok und Ergebnis wie pcall.
local function pcall_in_child(compile, text, copy)
  local base = copy.scope
  if not base then return pcall(compile, text, copy) end
  copy.scope = require("fennel.compiler")["make-scope"](base)
  local before = {}
  for name, value in pairs(base.refedglobals) do before[name] = value end
  local results = {pcall(compile, text, copy)}
  for name in pairs(base.refedglobals) do base.refedglobals[name] = before[name] end
  return (table.unpack or unpack)(results, 1, 2)
end

-- Sammeldurchgang: übersetzt mit einem Plugin, das unbekannte Namen notiert, statt abzubrechen. Liefert die Namen in
-- der Folge des ersten Vorkommens (je mit dem Symbol), die Makros in Rufstellung, die Namen im Bereich an der Stelle
-- jedes Vorkommens (für Vorschläge) und den Fehler, falls das Übersetzen trotzdem scheiterte.
local function collect(fennel, compile, source, options)
  local heads = setmetatable({}, {__mode = "k"})
  local scopes = setmetatable({}, {__mode = "k"})
  local found, order, macros = {}, {}, {}
  local plugin = {name = "auto-import", versions = {fennel.version}}
  plugin.call = function(ast)
    if type(ast[1]) == "table" then heads[ast[1]] = true end
  end
  plugin["symbol-to-expression"] = function(symbol, scope)
    scopes[symbol] = scope
  end
  plugin["assert-compile"] = function(_, message, ast)
    local name = missing_name(message)
    if not name then return nil end
    if not unknown_name(message) then
      -- (set state.x …) mit unbekanntem state bricht mit „expected local state“ ab: Der Name zählt trotzdem; die
      -- nächste Runde übersetzt mit ihm im Vorspann weiter.
      if not found[name] then
        found[name] = {ast = ast, scope = scopes[ast]}
        order[#order + 1] = name
      end
      return nil
    end
    if heads[ast] and M.MACROS[name] then
      macros[name] = true
    elseif not found[name] then
      found[name] = {ast = ast, scope = scopes[ast]}
      order[#order + 1] = name
    end
    return true
  end
  local copy = {}
  for key, value in pairs(options) do copy[key] = value end
  local plugins = {plugin}
  for _, other in ipairs(options.plugins or {}) do plugins[#plugins + 1] = other end
  copy.plugins = plugins
  if copy.source then copy.source = source end
  local ok, problem = pcall_in_child(compile, source, copy)
  return order, found, macros, (not ok) and problem or nil
end

local function locals_of(scope)
  local names = {}
  while scope do
    for name in pairs(scope.manglings or {}) do names[name] = true end
    scope = scope.parent
  end
  return names
end

local function macro_header(macros)
  local parts = {}
  for _, entry in ipairs(M.MACRO_MODULES) do
    local used = {}
    for _, name in ipairs(entry[2]) do if macros[name] then used[#used + 1] = ": " .. name end end
    if #used > 0 then parts[#parts + 1] = string.format("(import-macros {%s} :%s)", table.concat(used, " "), entry[1]) end
  end
  return parts
end

-- Baut den Vorspann aus Makros, Modultabellen und Namen je Schicht (feste Folge, Namen sortiert).
local function header_of(macros, tables, by_layer)
  local parts = macro_header(macros)
  local sorted = {}
  for name in pairs(tables) do sorted[#sorted + 1] = name end
  table.sort(sorted)
  for _, name in ipairs(sorted) do
    parts[#parts + 1] = string.format("(local %s (require :%s))", name, M.MODULES[name])
  end
  for _, layer in ipairs(M.LAYERS) do
    local names = {}
    for name in pairs(by_layer[layer] or {}) do names[#names + 1] = name end
    if #names > 0 then
      table.sort(names)
      local fields = {}
      for _, name in ipairs(names) do fields[#fields + 1] = ": " .. name end
      parts[#parts + 1] = string.format("(local {%s} (require :%s))", table.concat(fields, " "), layer)
    end
  end
  return table.concat(parts, " ")
end

-- Schutz der Schichtnamen: Ein Name, den erst der Vorspann bindet, darf gelesen und aufgerufen, aber nicht neu belegt
-- werden. Ein Prüfdurchgang übersetzt Vorspann und Quelle mit einem Plugin; die Haken call (Sonderformen mit dem
-- Bereich an ihrer Stelle) und macroexpand (match) sehen jede Bindung und jedes set, bevor Fennel sie ausführt. Ein
-- Name gehört dem Vorspann, wenn seine Bindung an der Stelle ein Symbol des Vorspanns ist (Zeile 1, Byte bis zu seiner
-- Länge) oder in der REPL ein Name, den ein früherer Vorspann als REPL-Local angelegt hat (known). Wer den Namen im
-- Kopf holt oder selbst definiert, ist nie betroffen: Dann bindet ihn nicht der Vorspann.
-- Formen: set (auch set-forcibly! und Ziele in Tabellen); Muster in match (match-try): ein Name des Vorspanns
-- vergleicht dort, statt zu binden; dazu die verdeckenden Formen local, var, let (with-open), Parameter von fn, lambda
-- und λ, each und for. GUARDED nennt, welche davon ein Fehler sind (die übrigen zählt nur die Messung).
M.GUARDED = {set = true, match = true}
local LET_LIKE = {let = true, ["with-open"] = true}
local FN_LIKE = {fn = true, lambda = true, ["\206\187"] = true}

-- Die Symbole eines Bindungsziels (Symbol, Tabelle, Liste mehrerer Werte), ohne Felder (a.b), & und ....
local function target_symbols(fennel, target, out)
  if fennel["sym?"](target) then
    local name = tostring(target)
    if not name:find("[.:]") and not name:find("^&") and name ~= "..." then out[#out + 1] = target end
  elseif type(target) == "table" and not fennel["sym?"](target) then
    for key, value in pairs(target) do
      if type(key) == "number" or type(value) == "table" then target_symbols(fennel, value, out) end
    end
  end
  return out
end

-- Die Namen, die ein Muster von match binden würde (wie Fennels bound-symbols-in-pattern, ohne Wächter).
local function pattern_symbols(fennel, pattern, out)
  if fennel["list?"](pattern) then
    local head = fennel["sym?"](pattern[1]) and tostring(pattern[1])
    if head == "where" then
      pattern_symbols(fennel, pattern[2], out)
    elseif head == "=" then
      return out -- ausdrücklich angeheftet
    elseif fennel["sym?"](pattern[2]) and tostring(pattern[2]) == "?" then
      pattern_symbols(fennel, pattern[1], out)
    else
      for index, child in ipairs(pattern) do
        if not (index == 1 and head == "or") then pattern_symbols(fennel, child, out) end
      end
    end
  elseif fennel["sym?"](pattern) then
    local name = tostring(pattern)
    if name ~= "or" and name ~= "nil" and name ~= "_" and not name:find("^[&?_]") and not name:find("[.:]") then
      out[#out + 1] = pattern
    end
  elseif type(pattern) == "table" then
    for key, value in pairs(pattern) do
      if type(key) == "table" then pattern_symbols(fennel, key, out) end
      pattern_symbols(fennel, value, out)
    end
  end
  return out
end

-- Die gebundenen Ziele einer Sonderform: Liste {Form, Symbol} (Form wie in GUARDED).
local function bindings_of(fennel, head, ast)
  local found = {}
  local function add(kind, target)
    for _, symbol in ipairs(target_symbols(fennel, target, {})) do found[#found + 1] = {kind, symbol} end
  end
  if head == "set" or head == "set-forcibly!" then
    add("set", ast[2])
  elseif head == "local" or head == "var" then
    add(head, ast[2])
  elseif LET_LIKE[head] then
    local bindings = ast[2]
    if type(bindings) == "table" then
      for index = 1, #bindings, 2 do add("let", bindings[index]) end
    end
  elseif FN_LIKE[head] then
    for index = 2, 3 do
      local arglist = ast[index]
      if type(arglist) == "table" and not fennel["sym?"](arglist) and not fennel["list?"](arglist) then
        add("arg", arglist)
        break
      end
    end
  elseif head == "each" then
    local bindings = ast[2]
    if type(bindings) == "table" then
      local targets = {}
      local index = 1
      while bindings[index] ~= nil do
        local item = bindings[index]
        if fennel["sym?"](item) and tostring(item):find("^&until") then index = index + 2
        else targets[#targets + 1] = item; index = index + 1 end
      end
      for i = 1, #targets - 1 do add("each", targets[i]) end
    end
  elseif head == "for" then
    local bindings = ast[2]
    if type(bindings) == "table" then add("for", bindings[1]) end
  end
  return found
end

M.bindings_of, M.pattern_symbols = bindings_of, pattern_symbols

local function origin_of(name, list)
  local module = M.MODULES[name]
  if module then return "die Modultabelle " .. name .. " (require :" .. module .. ")", module end
  local layer = list.names[name]
  if layer then return layer .. "." .. name .. " aus den Standardschichten", layer end
  return name, nil
end

-- Meldung für einen Treffer: Datei, Zeile, Spalte wie getippt (Zeile 1 ohne den Vorspann), Name, Herkunft, Auswege.
local function guard_message(hit, filename, prelude_length, list)
  local symbol, name = hit.symbol, hit.name
  local line, col = symbol.line or "?", symbol.col or "?"
  if line == 1 and prelude_length > 0 and type(col) == "number" and col >= prelude_length + 1 then
    col = col - prelude_length - 1
  end
  local origin, layer = origin_of(name, list)
  local head = layer and string.format("(local {: %s} (require :%s))", name, layer) or ""
  if M.MODULES[name] then head = string.format("(local %s (require :%s))", name, M.MODULES[name]) end
  local text
  if hit.kind == "set" then
    text = string.format("%s ist %s und lässt sich nicht mit set ändern. Für eine eigene "
      .. "Variable einen anderen Namen wählen oder sie vor der ersten Verwendung anlegen: (var %s …)", name, origin,
      name)
  elseif hit.kind == "match" then
    -- Ein Kopf hilft hier nicht: Auch ein Name aus dem Kopf ist im Muster schon gebunden und vergleicht.
    text = string.format("%s ist hier schon %s (der Name wird an anderer Stelle benutzt); in einem match-Muster "
      .. "wird deshalb verglichen, nicht gebunden. Einen anderen Namen wählen oder case statt match nehmen", name,
      origin)
  else
    text = string.format("%s verdeckt hier %s. Einen anderen Namen wählen oder die Schicht "
      .. "im Kopf nennen, dann ist das Verdecken gewollt: %s", name, origin, head)
  end
  return string.format("%s:%s:%s: Compile error: %s", filename or "unknown", tostring(line), tostring(col), text)
end

-- Prüfdurchgang über prelude .. " " .. source. Liefert alle Treffer {kind, name, symbol} (auch nicht geschützte
-- Formen, für die Messung) in der Folge ihres Vorkommens. known: Namen, die in options.scope (REPL) aus einem früheren
-- Vorspann stammen.
function M.guard_hits(fennel, compile, source, prelude, options, known)
  local text = prelude ~= "" and (prelude .. " " .. source) or source
  local limit = prelude ~= "" and #prelude or 0
  local base = options.scope
  local hits = {}
  local function from_prelude(name, scope)
    local meta = scope.symmeta[name]
    if not meta then return false end
    -- Aus dem REPL-Bereich geerbte Bindungen zählen nur über known: Deren Symbole stammen aus früheren Eingaben, und
    -- Zeile und Versatz sagen über den Vorspann dieser Eingabe nichts (ein eigenes (var score 0) in Zeile 1).
    if base and rawget(base.symmeta, name) == meta then return known ~= nil and known[name] == true end
    local symbol = meta.symbol
    return limit > 0 and type(symbol) == "table" and symbol.line == 1 and type(symbol.bytestart) == "number"
      and symbol.bytestart <= limit
  end
  local function check(kind, symbol, scope)
    local name = tostring(symbol)
    if symbol.line == 1 and type(symbol.bytestart) == "number" and symbol.bytestart <= limit then return end
    if from_prelude(name, scope) then hits[#hits + 1] = {kind = kind, name = name, symbol = symbol} end
  end
  local plugin = {name = "auto-import-guard", versions = {fennel.version}}
  plugin.call = function(ast, scope)
    local head = fennel["sym?"](ast[1]) and tostring(ast[1])
    if not head then return end
    for _, entry in ipairs(bindings_of(fennel, head, ast)) do check(entry[1], entry[2], scope) end
  end
  plugin.macroexpand = function(ast, _, scope)
    local head = fennel["sym?"](ast[1]) and tostring(ast[1])
    -- Nur match: match-try wird zu verschachtelten match-Formen erweitert (Muster des catch eingeschlossen), die dieser
    -- Haken einzeln sieht; eine eigene Lesung von match-try nähme die Rümpfe des catch als Muster.
    if head ~= "match" then return end
    for index = 3, #ast, 2 do
      for _, symbol in ipairs(pattern_symbols(fennel, ast[index], {})) do check("match", symbol, scope) end
    end
  end
  local copy = {}
  for key, value in pairs(options) do copy[key] = value end
  local plugins = {plugin}
  for _, other in ipairs(options.plugins or {}) do plugins[#plugins + 1] = other end
  copy.plugins = plugins
  if copy.source then copy.source = text end
  -- set auf einen Namen des Vorspanns bricht bei Fennel mit „expected var“ ab: weiterübersetzen, damit die Messung auch
  -- spätere Treffer sieht.
  plugin["assert-compile"] = function(_, message)
    if type(message) == "string" and message:find("^expected var ") then return true end
  end
  -- Andere Fehler meldet die eigentliche Übersetzung danach; hier zählen nur die Treffer bis dahin.
  pcall_in_child(compile, text, copy)
  return hits
end

-- Wirft den ersten Treffer einer geschützten Form als Übersetzungsfehler.
local function guard(fennel, compile, source, prelude, options, list, known)
  if prelude == "" and not (known and next(known)) then return end
  for _, hit in ipairs(M.guard_hits(fennel, compile, source, prelude, options, known)) do
    if M.GUARDED[hit.kind] then error(guard_message(hit, options.filename, #prelude, list), 0) end
  end
end
M.guard = guard

-- Der Vorspann für source oder ein Fehler (error mit Meldung wie die des Übersetzers). compile ist das rohe
-- compile-string (ohne Cache), list die Liste der Namen. Liefert den Vorspann (Text, leer wenn nichts aufzulösen ist),
-- eine Liste {Name, Herkunft} der aufgelösten Namen und je unbekanntem Namen das erste Vorkommen.
-- Sammeln in Runden: Ein Durchgang kann an einem Folgefehler eines noch unbekannten Namens abbrechen ((set state.x …)
-- mit unbekanntem state); die nächste Runde übersetzt mit dem bisher Aufgelösten und findet die übrigen.
function M.resolve(fennel, compile, source, options, list, known)
  local filename = options.filename
  local macros, tables, by_layer, first = {}, {}, {}, {}
  local resolved, definitions = {}, nil
  local header = ""
  for _ = 1, 64 do
    local order, found, seen, problem =
      collect(fennel, compile, (header ~= "" and (header .. " ") or "") .. source, options)
    local grown = false
    for name in pairs(seen) do if not macros[name] then macros[name] = true; grown = true end end
    -- Kamen Makros neu dazu, war ihr Aufruf in dieser Runde noch ein Funktionsaufruf, und seine Argumente (Feldnamen
    -- wie in (struct Walker Thing [position speed])) galten als unbekannte Namen: Diese Runde zählt nicht, die
    -- nächste sammelt mit den Makros neu.
    if grown then order = {} end
    for _, name in ipairs(order) do
      if not first[name] then first[name] = found[name] end
      local layer, module = list.names[name], M.MODULES[name]
      local where = first[name]
      if list.ambiguous[name] then
        local candidates = {}
        for _, other in ipairs(list.ambiguous[name]) do candidates[#candidates + 1] = other .. "." .. name end
        error(message_at(where.ast, filename, string.format(
          "%s ist mehrdeutig: %s; eindeutig mit einem eigenen Kopf, etwa (local {: %s} (require :%s))",
          name, table.concat(candidates, ", "), name, list.ambiguous[name][1])), 0)
      elseif (module and not tables[name]) or (layer and not (by_layer[layer] and by_layer[layer][name])) then
        definitions = definitions or top_level_definitions(fennel, source, filename)
        if definitions[name] then
          error(message_at(where.ast, filename, string.format(
            "%s wird in Zeile %s benutzt, bevor Zeile %s es definiert; ohne die Definition wäre es %s. Die "
            .. "Definition nach oben ziehen oder den Namen ändern.", name, tostring(where.ast.line or "?"),
            tostring(definitions[name] or "?"), module and ("das Modul " .. module) or (layer .. "." .. name))), 0)
        end
        if module then
          tables[name] = true
          resolved[#resolved + 1] = {name, "Modul " .. module}
        else
          by_layer[layer] = by_layer[layer] or {}
          by_layer[layer][name] = true
          resolved[#resolved + 1] = {name, layer}
        end
        grown = true
      end
    end
    local macros_only = grown and #order == 0
    header = header_of(macros, tables, by_layer)
    if not grown or (not problem and not macros_only) then break end
  end
  for name in pairs(macros) do resolved[#resolved + 1] = {name, "Makro aus " .. M.MACROS[name]} end
  table.sort(resolved, function(a, b) return a[1] < b[1] end)
  guard(fennel, compile, source, header, options, list, known)
  return header, resolved, first
end

-- Hängt an die erste Zeile einer Meldung „unknown identifier“ einen Vorschlag an (Satz A, Makros, eigene Namen an der
-- Stelle): Konsole und Editor zeigen nur die erste Zeile.
local hints = {}
local function hint_of(list, name)
  local path = list and list.hints_path
  if not path then return nil end
  if hints[path] == nil then
    local chunk = loadfile(path)
    local ok, table_of = false, nil
    if chunk then ok, table_of = pcall(chunk) end
    hints[path] = (ok and type(table_of) == "table") and table_of or false
  end
  return hints[path] and hints[path][name]
end

-- Fehler in Zeile 1 nach einem Vorspann: Spalte und gezeigte Quellzeile so, wie der Nutzer sie getippt hat.
local function without_prelude(message, prelude)
  if not prelude or prelude == "" then return message end
  local skip = #prelude + 1
  local head, column, tail = message:match("^(.-:1:)(%d+)(:.*)$")
  if head then
    local col = tonumber(column)
    if col > skip then message = head .. (col - skip) .. tail end
  end
  local at = message:find(prelude .. " ", 1, true)
  if at then message = message:sub(1, at - 1) .. message:sub(at + skip) end
  return message
end
M.without_prelude = without_prelude

function M.explain(message, list, found, prelude)
  message = without_prelude(message, prelude)
  local name = missing_name(message)
  if not name then return message end
  local extra
  local other = not M.MACROS[name] and hint_of(list, name)
  if M.MACROS[name] then
    extra = string.format("%s ist ein Standardmakro (%s) und gilt ohne Kopf nur in Rufstellung: (%s …)",
                          name, M.MACROS[name], name)
  elseif list and list.names[name] == nil and other and not M.MODULES[name] then
    extra = string.format("%s gibt es in %s, keiner Standardschicht: (local {: %s} (require :%s))",
                          name, other, name, other)
  else
    local where = found and found[name]
    local best, origin = M.suggest(name, list and list.names or {}, where and where.scope and locals_of(where.scope))
    if best then extra = string.format("meintest du %s (%s)?", best, origin) end
  end
  if not extra then return message end
  local first, rest = message:match("^([^\n]*)(.*)$")
  return first .. "; " .. extra .. rest
end

-- Optionen für eine Übersetzung von text statt der Quelle: Fennel zeigt bei Fehlern die Zeile aus options.source.
local function for_text(options, text)
  if not options.source then return options end
  local copy = {}
  for key, value in pairs(options) do copy[key] = value end
  copy.source = text
  return copy
end

function M.compile(fennel, inner, raw, names, source, options, prelude_cache, ...)
  M.last = nil
  local ok, result, extra = pcall(inner, source, options, ...)
  if ok then return result, extra end
  if not missing_name(result) then error(result, 0) end
  local list = names()
  local prelude = prelude_cache and prelude_cache.lookup(source, options, list)
  local found, resolved
  if not prelude then
    prelude, resolved, found = M.resolve(fennel, raw, source, options, list)
    if prelude == "" then error(M.explain(result, list, found), 0) end
    if prelude_cache then prelude_cache.store(source, options, list, prelude) end
  end
  local done, lua, more = pcall(inner, prelude .. " " .. source, for_text(options, prelude .. " " .. source), ...)
  if not done and found == nil and missing_name(lua) then
    -- Ein gemerkter Vorspann passt nicht mehr (etwa ein geändertes Makromodul): neu auflösen.
    prelude, resolved, found = M.resolve(fennel, raw, source, options, list)
    if prelude_cache then prelude_cache.store(source, options, list, prelude) end
    local text = (prelude ~= "" and (prelude .. " ") or "") .. source
    done, lua, more = pcall(inner, text, for_text(options, text), ...)
  end
  if not done then error(M.explain(lua, list, found, prelude), 0) end
  M.last = {prelude = prelude, resolved = resolved}
  return lua, more
end

-- Schaltet die Auflösung für compiler["compile-string"] ein (Entwicklungsmodus, Paket). wanted(options) entscheidet
-- je Aufruf; names() liefert die Liste. Liefert das ersetzte compile-string.
function M.install(fennel, wanted, names, prelude_cache)
  local compiler = require("fennel.compiler")
  local inner = compiler["compile-string"]
  local raw = M.raw or inner
  M.raw = raw
  compiler["compile-string"] = function(source, options, ...)
    if not options or options.env == "_COMPILER" or not wanted(options) then return inner(source, options, ...) end
    return M.compile(fennel, inner, raw, names, source, options, prelude_cache, ...)
  end
  return inner
end

-- Herkunft eines Namens für (where name) in Konsole und Kanal.
function M.where(name, list, loaded, helpers)
  if type(name) ~= "string" then
    -- (where set-position) ohne Doppelpunkt: den Wert in den geladenen Schichten suchen.
    local value, hit = name, nil
    for _, layer in ipairs(M.LAYERS) do
      local exports = loaded and loaded[layer]
      if type(exports) == "table" then
        for key, item in pairs(exports) do
          if rawequal(item, value) and type(key) == "string" and (hit == nil or key < hit) then hit = key end
        end
      end
    end
    if not hit then return "where erwartet den Namen als Text: (where :set-position)" end
    name = hit
  end
  if helpers and helpers[name] then
    local layer = list.names[name]
    return string.format("%s: in Konsole, REPL und Kanal die Hilfe der Entwicklung (global)%s", name,
                         layer and string.format("; in Skriptdateien %s.%s", layer, name) or "")
  end
  if M.MODULES[name] then return string.format("%s: Modultabelle (require :%s)", name, M.MODULES[name]) end
  if M.MACROS[name] then return string.format("%s: Standardmakro aus %s (nur in Rufstellung)", name, M.MACROS[name]) end
  local layer = list.names[name]
  if list.ambiguous[name] then return name .. ": mehrdeutig (" .. table.concat(list.ambiguous[name], ", ") .. ")" end
  if not layer then
    local best, origin = M.suggest(name, list.names)
    return name .. ": nicht in den Standardschichten" .. (best and string.format("; meintest du %s (%s)?", best, origin) or "")
  end
  local exports = loaded and loaded[layer]
  local value = type(exports) == "table" and exports[name]
  local info = type(value) == "function" and debug.getinfo(value, "S")
  if info and info.short_src and info.linedefined and info.linedefined > 0 then
    return string.format("%s: %s (%s:%d)", name, layer, info.short_src, info.linedefined)
  end
  return string.format("%s: %s (scripts/%s.fnl)", name, layer, layer)
end

return M
