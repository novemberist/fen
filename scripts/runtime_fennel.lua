-- Optionaler Compiler im Spielerpaket. Keine Entwicklungshilfen und kein Fennel-Cache.
local fennel = require("fennel")
-- LuaJIT kennt `table.unpack` nicht; der System-Fennel erzeugt es (siehe dev_bootstrap.lua).
if table.unpack == nil then table.unpack = unpack end
local options = {correlate = true, compilerEnv = _G}
-- mods/ liegt unter der Schreibwurzel (engine_paths); ohne eigene Schreibwurzel relativ zum Arbeitsverzeichnis.
local engine_paths = package.loaded.engine_paths
local mods = (engine_paths and engine_paths.root ~= "build/") and (engine_paths.root .. "mods/") or "mods/"
fennel.path = mods .. "?.fnl;scripts/?.fnl"
fennel["macro-path"] = mods .. "?.fnl;scripts/?.fnl"
-- Automatische Importe wie im Entwicklungsmodus und im Bau: Mods sehen dieselben Regeln wie Spielskripte. Die
-- Liste der Namen liegt als _layer_names.lua neben den übersetzten Schichten; ohne Kopf geht auch fennel.eval mit
-- der Option auto-import.
local auto_import = require("auto_import")
local layer_list = nil
auto_import.install(fennel, function(opts)
  if opts.filename then return auto_import.applies(opts.filename) end
  return opts["auto-import"] == true
end, function()
  if not layer_list then
    local ok, names = pcall(require, "_layer_names")
    if not ok then error("automatische Importe: _layer_names.lua fehlt im Paket", 0) end
    layer_list = {names = names, ambiguous = {}, signature = "package"}
  end
  return layer_list
end)
-- Vorab übersetzte Lua-Module behalten Vorrang vor Quellen und Mods.
table.insert(package.loaders, (fennel.makeSearcher or fennel["make-searcher"])(options))
function engine_runtime_directory(directory)
  package.path = package.path .. ";" .. directory .. "/?.lua"
  fennel.path = directory .. "/?.fnl;" .. fennel.path
  fennel["macro-path"] = directory .. "/?.fnl;" .. fennel["macro-path"]
end
function engine_runtime_load(path)
  local enabled = jit.status()
  if enabled then jit.off() end
  local ok, result = pcall(fennel.dofile, path, options)
  if enabled then jit.on() end
  if not ok then error(result, 0) end
  return result
end
-- Spiele können require("fennel").eval/dofile/repl selbst anbieten; F1 und --repl bleiben Entwicklung.
