-- Übersetzt Fennel-Quellen für build.sh wie `fennel --compile`, dazu mit automatischen Importen
-- (scripts/auto_import.lua). Läuft auf demselben Lua wie der Fennel des Systems (PUC
-- Lua, Aufruf `lua`), mit denselben Optionen; eine Quelle mit vollständigem Kopf ergibt Byte für Byte dasselbe Lua wie
-- `fennel --compile`. Erst wenn das Übersetzen an einem unbekannten Namen scheitert, löst es die Namen der
-- Standardschichten auf (Liste aus tools/layer_names.lua) und übersetzt mit dem Vorspann.
--   lua tools/fennel_compile.lua [--add-macro-path P …] [--globals-only NAME,NAME,…] [--layer-names LISTE]
--       [--imports DATEI] --compile QUELLE > AUSGABE
--   lua tools/fennel_compile.lua --stale-imports LISTE < Liste der .imports-Dateien
-- --imports schreibt die aufgelösten Namen (Name<TAB>Schicht) nach DATEI, wenn ein Vorspann nötig war, und löscht
-- DATEI sonst. --stale-imports liest solche Dateien (je Zeile ein Pfad) und löscht die Übersetzung daneben (DATEI ohne
-- .imports), wenn ein Name nicht mehr in derselben Schicht steht; build.sh übersetzt sie dann neu. Status 1 bei einem
-- Fehler des Übersetzers (Meldung auf stderr wie bei fennel, mit Vorschlag bei unbekannten Namen).
local here = (arg[0] or ""):match("^(.*)/[^/]*$") or "."
local auto = dofile(here .. "/../scripts/auto_import.lua")

if arg[1] == "--stale-imports" then
  local names = dofile(arg[2])
  local count = 0
  for path in io.lines() do
    if path ~= "" then
      local output = path:gsub("%.imports$", "")
      local stale = false
      for line in io.lines(path) do
        local name, layer = line:match("^([^\t]+)\t([^\t]+)$")
        if name and names[name] ~= layer then stale = true; break end
      end
      if stale or not io.open(output, "rb") then
        os.remove(output)
        os.remove(path)
        if stale then count = count + 1 end
      end
    end
  end
  if count > 0 then io.write(count, "\n") end
  os.exit(0)
end

local fennel = require("fennel")
local options = {keywords = {}, plugins = {}}
local layer_names, imports, files = nil, nil, {}
local i = 1
while arg[i] do
  local flag = arg[i]
  if flag == "--add-macro-path" then
    fennel["macro-path"] = arg[i + 1] .. ";" .. fennel["macro-path"]
    i = i + 2
  elseif flag == "--globals-only" then
    local list = {}
    for name in arg[i + 1]:gmatch("([^,]+),?") do list[#list + 1] = name end
    options.allowedGlobals = list
    i = i + 2
  elseif flag == "--layer-names" then
    layer_names = arg[i + 1]
    i = i + 2
  elseif flag == "--imports" then
    imports = arg[i + 1]
    i = i + 2
  elseif flag == "--compile" then
    for j = i + 1, #arg do files[#files + 1] = arg[j] end
    break
  else
    io.stderr:write("fennel_compile: unbekannte Angabe ", flag, "\n")
    os.exit(2)
  end
end

-- Wie die Kommandozeile von fennel: ein Sucher mit einer Kopie der Optionen.
local searcher_options = {}
for key, value in pairs(options) do searcher_options[key] = value end
table.insert(package.loaders or package.searchers, fennel["make-searcher"](searcher_options))

local compile_string = fennel["compile-string"]
local list = nil
local function names()
  if not list then
    if not layer_names then error("automatische Importe: build.sh nennt keine Liste der Schichten (--layer-names)", 0) end
    list = auto.load_names(layer_names)
  end
  return list
end

for _, filename in ipairs(files) do
  options.filename = filename
  local file = assert(io.open(filename, "rb"))
  local source = file:read("*a")
  file:close()
  local ok, result = xpcall(function()
    if not auto.applies(filename) then return compile_string(source, options) end
    return auto.compile(fennel, compile_string, compile_string, names, source, options)
  end, fennel.traceback)
  if not ok then
    io.stderr:write(tostring(result), "\n")
    os.exit(1)
  end
  print(result)
  if imports then
    -- Die aufgelösten Namen der Schichten: Ändert sich die Liste, prüft --stale-imports nur sie.
    local last = auto.applies(filename) and auto.last
    if last and last.prelude ~= "" then
      local out = assert(io.open(imports, "wb"))
      for _, entry in ipairs(last.resolved or {}) do
        if names().names[entry[1]] == entry[2] then out:write(entry[1], "\t", entry[2], "\n") end
      end
      out:close()
    else
      os.remove(imports)
    end
  end
end
