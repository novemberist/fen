-- Nur mit --load-log vor dem Entwicklungs-Bootstrap geladen. Fennels interner Compiler wird gemessen,
-- damit auch require und Makros zählen, die Ausführung der übersetzten Module dagegen nicht.
local fennel = require("fennel")
local compiler = require("fennel.compiler")
local original = assert(compiler["compile-string"], "--load-log: Fennel-Compiler nicht zugänglich")
local begin = assert(load_log_compile_begin)
local finish = assert(load_log_compile_end)
local function pack(...)
  return {n = select("#", ...), ...}
end
compiler["compile-string"] = function(...)
  begin()
  local result = pack(pcall(original, ...))
  finish()
  if not result[1] then error(result[2], 0) end
  return unpack(result, 2, result.n)
end
-- Die öffentlichen Aliase benutzen denselben Zugang; eval/dofile benutzen die interne Tabelle.
fennel.compileString = compiler["compile-string"]
fennel["compile-string"] = compiler["compile-string"]
