-- Druckt die globalen Namen, die die Engine beim Laden einer Fennel-Quelle zulässt, als eine mit Komma getrennte
-- Liste für `fennel --compile --globals-only`. Die Engine prüft mit Fennels Vorgabe allowedGlobals = die Namen der
-- Lua-Umgebung (_G); die entsteht aus den Standardbibliotheken und scripts/dev_bootstrap.lua. Damit der Bau dieselbe
-- Regel anwendet wie das Laden, ruft er dieses Werkzeug; die eine Quelle der Liste ist
-- engine_allowed_globals in scripts/dev_bootstrap.lua. Unbekannte Namen meldet `fennel --compile` dann mit Datei,
-- Zeile und Namen („unknown identifier“), und build.sh bricht mit Status 1 ab.
--   luajit tools/fennel_globals.lua
-- Im Projektverzeichnis aufrufen (scripts/ muss im package.path liegen); build.sh tut das.
local fennel_dir = os.getenv("FENNEL_LUA_DIR")
if not fennel_dir or fennel_dir == "" then
  -- Dieselben Orte wie fennel_directory in src/script/scripting.f90.
  for _, candidate in ipairs({"vendor", "/usr/share/lua/5.5", "/usr/share/lua/5.4", "/usr/share/lua/5.3",
                              "/usr/share/lua/5.1", "/usr/local/share/lua/5.1"}) do
    local probe = io.open(candidate .. "/fennel.lua", "rb")
    if probe then probe:close(); fennel_dir = candidate; break end
  end
end
if not fennel_dir then
  io.stderr:write("fennel_globals: fennel.lua nicht gefunden (FENNEL_LUA_DIR setzen)\n")
  os.exit(2)
end
package.path = fennel_dir .. "/?.lua;scripts/?.lua;" .. package.path
require("dev_bootstrap")
if type(engine_allowed_globals) ~= "function" then
  io.stderr:write("fennel_globals: scripts/dev_bootstrap.lua liefert engine_allowed_globals nicht\n")
  os.exit(2)
end
io.write(table.concat(engine_allowed_globals(), ","), "\n")
