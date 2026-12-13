-- Erzeugt die Liste der Namen, die die automatischen Importe kennen: je Name der
-- Standardschichten (Satz A in scripts/auto_import.lua) die Schicht, die ihn liefert. Lädt dafür die übersetzten
-- Schichten aus dem Bauordner unter LuaJIT mit einer Attrappe für engine_c (jede C-Funktion liefert 0, Felder einen
-- Puffer) und liest die Schlüssel der gelieferten Tabellen. build.sh ruft es nach dem Übersetzen der Engine-Skripte.
--   luajit tools/layer_names.lua <Bauordner der Skripte> <Ziel.lua>
-- Schreibt nur bei geändertem Inhalt und meldet dann „geändert“ auf der Standardausgabe. Status 1, wenn eine Schicht
-- mit Attrappe nicht lädt oder zwei Schichten einen Namen mit verschiedenem Wert liefern (mehrdeutig): Wer eine
-- Schicht in Satz A aufnimmt oder dort einen Export anlegt, sieht den Konflikt im Bau, nicht erst ein Spiel. Derselbe
-- Wert unter demselben Namen (eine generische Funktion, die zwei Schichten ausliefern) ist eindeutig.
local directory, target = arg[1], arg[2]
if not directory or not target then
  io.stderr:write("Aufruf: luajit tools/layer_names.lua <Bauordner der Skripte> <Ziel.lua>\n")
  os.exit(2)
end
if table.unpack == nil then table.unpack = unpack end
package.path = directory .. "/?.lua;" .. package.path
local ffi = require("ffi")
local floats = ffi.new("float[65536]")
local function stub() return 0 end
-- Attrappe für engine_c: Funktionen liefern 0, Zugriffe auf Felder der Engine einen Puffer.
package.preload.engine_c = function()
  return setmetatable({}, {__index = function(_, key)
    if type(key) == "string" and key:match("array") then return function() return floats end end
    return stub
  end})
end
local here = (arg[0] or ""):match("^(.*)/[^/]*$") or "."
local auto = dofile(here .. "/../scripts/auto_import.lua")
local values, owners, problems = {}, {}, {}
for _, layer in ipairs(auto.LAYERS) do
  -- Eine Schicht, die es im Bauordner nicht gibt, liefert nichts.
  local present = io.open(directory .. "/" .. layer .. ".lua", "rb")
  if present then present:close() end
  local ok, exports = true, nil
  if present then ok, exports = pcall(require, layer) else exports = {} end
  if not ok then
    io.stderr:write("layer_names: FEHLER: Schicht ", layer, " lädt nicht mit Attrappe: ", tostring(exports):sub(1, 400), "\n")
    os.exit(1)
  end
  if type(exports) ~= "table" then
    io.stderr:write("layer_names: FEHLER: Schicht ", layer, " liefert keine Tabelle\n")
    os.exit(1)
  end
  for name, value in pairs(exports) do
    if type(name) == "string" and auto.symbol_name(name) then
      if owners[name] == nil then
        owners[name], values[name] = {layer}, value
      elseif rawequal(values[name], value) then
        owners[name][#owners[name] + 1] = layer
      else
        owners[name][#owners[name] + 1] = layer
        problems[name] = true
      end
    end
  end
end
local names = {}
for name in pairs(owners) do names[#names + 1] = name end
table.sort(names)
local bad = {}
for _, name in ipairs(names) do
  if problems[name] then bad[#bad + 1] = name .. " (" .. table.concat(owners[name], ", ") .. ")" end
  if auto.MODULES[name] and auto.MODULES[name] ~= name and owners[name][1] ~= auto.MODULES[name] then
    bad[#bad + 1] = name .. " (Export von " .. owners[name][1] .. " und Name der Modultabelle " .. auto.MODULES[name] .. ")"
  end
  if auto.MACROS[name] then
    bad[#bad + 1] = name .. " (Export von " .. owners[name][1] .. " und Standardmakro aus " .. auto.MACROS[name] .. ")"
  end
end
if #bad > 0 then
  io.stderr:write("layer_names: FEHLER: Namen in Satz A mit verschiedenem Wert (mehrdeutig): ",
                  table.concat(bad, "; "), "\n")
  os.exit(1)
end
local lines = {"-- Erzeugt von tools/layer_names.lua aus den übersetzten Schichten (Satz A, scripts/auto_import.lua).",
               "-- Name -> Schicht. Nicht von Hand ändern; build.sh erzeugt die Datei neu.",
               "return {"}
for _, name in ipairs(names) do lines[#lines + 1] = string.format("[%q] = %q,", name, owners[name][1]) end
lines[#lines + 1] = "}"
-- Hinweise: Namen der übrigen Schichten, die Satz A nicht liefert, mit der ersten Schicht, die sie exportiert.
-- Nur für Meldungen bei einem unbekannten Namen; eine Schicht, die mit Attrappe nicht lädt, liefert keine Hinweise.
-- Eigene Datei ohne Meldung „geändert“: Übersetzungen hängen nicht von ihr ab.
local hint_of = {}
for _, layer in ipairs(auto.HINT_LAYERS) do
  local present = io.open(directory .. "/" .. layer .. ".lua", "rb")
  if present then
    present:close()
    local ok, exports = pcall(require, layer)
    if ok and type(exports) == "table" then
      for name in pairs(exports) do
        if type(name) == "string" and auto.symbol_name(name) and owners[name] == nil and hint_of[name] == nil then
          hint_of[name] = layer
        end
      end
    end
  end
end
local hint_names = {}
for name in pairs(hint_of) do hint_names[#hint_names + 1] = name end
table.sort(hint_names)
local hint_lines = {"-- Erzeugt von tools/layer_names.lua: Namen außerhalb von Satz A -> Schicht, nur für Hinweise in Meldungen.",
                    "return {"}
for _, name in ipairs(hint_names) do hint_lines[#hint_lines + 1] = string.format("[%q] = %q,", name, hint_of[name]) end
hint_lines[#hint_lines + 1] = "}"
local hint_text = table.concat(hint_lines, "\n") .. "\n"
local hint_target = target:gsub("_layer_names%.lua$", "_layer_hints.lua")
if hint_target ~= target then
  local old_hints = io.open(hint_target, "rb")
  local before_hints = old_hints and old_hints:read("*a")
  if old_hints then old_hints:close() end
  if before_hints ~= hint_text then
    local file = assert(io.open(hint_target .. ".tmp", "wb"))
    file:write(hint_text)
    file:close()
    assert(os.rename(hint_target .. ".tmp", hint_target))
  end
end

local text = table.concat(lines, "\n") .. "\n"
local old = io.open(target, "rb")
local before = old and old:read("*a")
if old then old:close() end
if before ~= text then
  local temporary = target .. ".tmp"
  local file = assert(io.open(temporary, "wb"))
  file:write(text)
  file:close()
  assert(os.rename(temporary, target))
  io.write("geändert\n")
end
