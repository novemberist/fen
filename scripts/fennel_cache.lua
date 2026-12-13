-- Zwischenspeicher nur für dateibasierte, korrelierte Übersetzungen während engine_load_fennel.
-- Fennels eval/dofile und load-code bleiben zuständig für Umgebung, Argumente und Quelldateinamen.
local fennel = require("fennel")
local compiler = require("fennel.compiler")
local ffi = require("ffi")
local bit = require("bit")
ffi.cdef[[int mkdir(const char *path, unsigned int mode); int getpid(void);]]
local cache = {hits = 0, compiled = 0, prelude_hits = 0, prelude_stored = 0}
-- Ort aus der Engine (engine_paths, src/script/scripting.f90): in einer Installation ~/.cache/fen/fennel-cache,
-- sonst build/fennel-cache. --release benutzt den Zwischenspeicher nie.
local engine_cache = package.loaded.engine_paths and package.loaded.engine_paths.cache
local directory = engine_cache or "build/fennel-cache"
local open = io.open
local function read(path)
  local file = open(path, "rb")
  if not file then return false end
  local contents = file:read("*a")
  file:close()
  return contents or false
end
-- CRC dient nur dem Dateinamen und der Beschädigungsprüfung. Der vollständige Schlüssel und die Inhalte
-- aller Abhängigkeiten stehen im Eintrag: Auch eine Kollision kann keinen falschen Treffer erzeugen.
local crc_table = {}
for i = 0, 255 do
  local value = i
  for _ = 1, 8 do
    value = bit.bxor(bit.rshift(value, 1), bit.band(value, 1) == 1 and 0xedb88320 or 0)
  end
  crc_table[i] = value
end
local function hash(text)
  local value = -1
  for i = 1, #text do
    value = bit.bxor(bit.rshift(value, 8), crc_table[bit.band(bit.bxor(value, text:byte(i)), 255)])
  end
  return bit.tohex(bit.bnot(value)) .. ":" .. #text
end
local function field(text) return #text .. ":" .. text end
-- Optionen werden vollständig und in fester Reihenfolge aufgenommen. Unbekannte Objekte umgehen den Cache.
local function encode(value, depth)
  depth = (depth or 0) + 1
  if depth > 16 then return nil end
  local kind = type(value)
  if kind == "string" then return "s" .. field(value) end
  if kind == "boolean" or kind == "number" then return kind .. tostring(value) end
  if kind ~= "table" or getmetatable(value) then return nil end
  local parts = {}
  for key, item in pairs(value) do
    local left, right = encode(key, depth), encode(item, depth)
    if not left or not right then return nil end
    parts[#parts + 1] = field(left) .. field(right)
  end
  table.sort(parts)
  return "t" .. table.concat(parts)
end
local compiler_path = debug.getinfo(fennel.dofile, "S").source:match("^@(.*)$")
local compiler_source = compiler_path and read(compiler_path)
local identity = compiler_source and (fennel.version .. ":" .. hash(compiler_source))
local active, compiling, dependencies = false, false, {}
local serial = 0
local original = compiler["compile-string"]
local function unpack_entry(contents)
  local checksum_end = assert(contents:find(":", 1, true))
  local checksum_length = assert(tonumber(contents:sub(1, checksum_end - 1)))
  assert(checksum_length >= 0 and checksum_length <= #contents - checksum_end)
  local checksum = contents:sub(checksum_end + 1, checksum_end + checksum_length)
  contents = contents:sub(checksum_end + checksum_length + 1)
  assert(hash(contents) == checksum)
  local at = 1
  local function take()
    local finish = assert(contents:find(":", at, true))
    local count = assert(tonumber(contents:sub(at, finish - 1)))
    assert(count >= 0 and count % 1 == 0 and count <= #contents - finish)
    at = finish + count + 1
    return contents:sub(finish + 1, at - 1)
  end
  assert(take() == "fennel-cache-2")
  local key, lua, checksum = take(), take(), take()
  local globals = {}
  local global_count = assert(tonumber(take()))
  assert(global_count >= 0 and global_count % 1 == 0 and global_count <= #contents)
  for i = 1, global_count do globals[i] = take() end
  assert(hash(lua) == checksum and loadstring(lua))
  local deps = {}
  while at <= #contents do
    local path, exists, content = take(), take(), take()
    assert(exists == "0" or exists == "1")
    deps[path] = exists == "1" and content or false
  end
  return key, lua, deps, globals
end
local function write_entry(path, key, lua, deps, globals)
  -- Jede Stufe des Pfades anlegen (wie mkdir -p): build/… oder ein absoluter Cache-Ort.
  local prefix = directory:sub(1, 1) == "/" and "" or nil
  for part in directory:gmatch("[^/]+") do
    prefix = prefix and (prefix .. "/" .. part) or part
    ffi.C.mkdir(prefix, 493)
  end
  serial = serial + 1
  local temporary = path .. "." .. tonumber(ffi.C.getpid()) .. "." .. serial .. ".tmp"
  local file = open(temporary, "wb")
  if not file then return end -- Schreibgeschützter/voller Speicher verhindert das Laden nicht.
  local parts = {field("fennel-cache-2"), field(key), field(lua), field(hash(lua)), field(tostring(#globals))}
  for _, name in ipairs(globals) do parts[#parts + 1] = field(name) end
  local paths = {}
  for dependency in pairs(deps) do paths[#paths + 1] = dependency end
  table.sort(paths)
  for _, dependency in ipairs(paths) do
    local content = deps[dependency]
    parts[#parts + 1] = field(dependency) .. field(content and "1" or "0") .. field(content or "")
  end
  local body = table.concat(parts)
  local written = file:write(field(hash(body)) .. body)
  local closed = file:close()
  if written and closed then os.rename(temporary, path) end
  os.remove(temporary)
end
compiler["compile-string"] = function(source, options, ...)
  if not identity or not active or compiling or not options or not options.correlate or not options.filename
     or options.env == "_COMPILER" then return original(source, options, ...) end
  local option_copy = {}
  for key, value in pairs(options) do option_copy[key] = value end
  if options.allowedGlobals then
    -- allowedGlobals ist eine Zulässigkeitsprüfung, keine Codeerzeugungsoption. Zusätzliche globale
    -- Namen nach init/F5 ändern das Lua nicht; entfernte Namen erzwingen die erneute Prüfung unten.
    option_copy.allowedGlobals = "checked-superset"
  end
  local encoded = encode(option_copy)
  if not encoded then return original(source, options, ...) end
  local key = field("cache-2") .. field(identity) .. field(encoded) .. field(source)
    .. field(fennel.path) .. field(fennel["macro-path"]) .. field(package.path)
  local path = directory .. "/" .. hash(key):gsub(":", "-") .. ".cache"
  local contents = read(path)
  if contents then
    local ok, stored_key, lua, deps, globals = pcall(unpack_entry, contents)
    if not ok then
      io.write("Fennel-Cache: beschädigter Eintrag, neu übersetzen: ", options.filename, "\n")
    elseif stored_key == key then
      local valid, allowed = true, {}
      for _, name in ipairs(options.allowedGlobals or {}) do allowed[name] = true end
      for _, name in ipairs(globals) do if not allowed[name] then valid = false; break end end
      for dependency, content in pairs(deps) do
        if read(dependency) ~= content then valid = false; break end
      end
      if valid then
        for dependency, content in pairs(deps) do dependencies[dependency] = content end
        cache.hits = cache.hits + 1
        return lua, {} -- correlate liefert auch ohne Cache eine leere Quellzuordnung.
      end
    end
  end
  -- Alle beim Übersetzen geöffneten Dateien einschließlich erfolgloser Suchpfade festhalten. Das erfasst
  -- Makros, deren weitere Imports und include, auch wenn Makrodateien nicht *-macros heißen. Bereits geladene
  -- Makros werden konservativ mitgeführt; eine Makroänderung darf auch weitere Module ungültig machen.
  local previous_open = io.open
  io.open = function(filename, mode)
    if type(filename) == "string" and (not mode or mode == "r" or mode == "rb") then
      dependencies[filename] = read(filename)
    end
    return previous_open(filename, mode)
  end
  compiling = true
  local results = {pcall(original, source, options, ...)}
  compiling, io.open = false, previous_open
  if not results[1] then error(results[2], 0) end
  cache.compiled = cache.compiled + 1
  write_entry(path, key, results[2], dependencies, options.allowedGlobals or {})
  return unpack(results, 2)
end
-- Vorspänne der automatischen Importe (scripts/auto_import.lua): Ihr Schlüssel ist die Quelle mit Dateiname, Liste der
-- Namen (Signatur), erlaubten Globalen und Suchpfaden. Ein Treffer spart die Sammeldurchgänge; die eigentliche
-- Übersetzung von Vorspann und Quelle geht danach durch den Cache oben. Passt ein gemerkter Vorspann nicht mehr (ein
-- Makromodul änderte sich), löst auto_import neu auf und merkt ihn neu.
-- RULES von auto_import (Stand der Prüfungen, etwa des Schutzes der Schichtnamen): Ein gemerkter Vorspann überspringt
-- die Prüfdurchgänge; ändern sich die Regeln, gilt er nicht mehr.
local function prelude_key(source, options, list)
  local auto = package.loaded.auto_import
  return field("prelude-1") .. field(identity) .. field(type(auto) == "table" and tostring(auto.RULES) or "")
    .. field(source) .. field(options.filename)
    .. field(list.signature) .. field(type(options.allowedGlobals) == "table" and table.concat(options.allowedGlobals, ",") or tostring(options.allowedGlobals))
    .. field(fennel.path) .. field(fennel["macro-path"])
end
local function prelude_usable(options)
  return identity and active and not compiling and options and options.filename
end
cache.preludes = {}
function cache.preludes.lookup(source, options, list)
  if not prelude_usable(options) then return nil end
  local key = prelude_key(source, options, list)
  local contents = read(directory .. "/" .. hash(key):gsub(":", "-") .. ".prelude")
  if not contents then return nil end
  local ok, stored_key, lua = pcall(unpack_entry, contents)
  if not ok or stored_key ~= key then return nil end
  local loaded, prelude = pcall(loadstring(lua))
  if loaded and type(prelude) == "string" then
    cache.prelude_hits = cache.prelude_hits + 1
    return prelude
  end
end
function cache.preludes.store(source, options, list, prelude)
  if not prelude_usable(options) then return end
  local key = prelude_key(source, options, list)
  cache.prelude_stored = cache.prelude_stored + 1
  write_entry(directory .. "/" .. hash(key):gsub(":", "-") .. ".prelude", key, string.format("return %q", prelude), {}, {})
end
-- Nur die interne Tabelle ersetzen: REPL und öffentliche Compiler-Aliase behalten ihr Verhalten.
function cache.begin()
  active, dependencies = true, {}
end
function cache.finish() active = false end
function cache.report()
  if cache.hits + cache.compiled > 0 then
    local preludes = ""
    if cache.prelude_hits + cache.prelude_stored > 0 then
      preludes = string.format("; Vorspänne: %d Treffer, %d neu", cache.prelude_hits, cache.prelude_stored)
    end
    io.write(string.format("Fennel-Cache: %d Treffer, %d Übersetzungen%s\n", cache.hits, cache.compiled, preludes))
  end
end
return cache
