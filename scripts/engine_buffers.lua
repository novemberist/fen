-- Leser für Ergebnispuffer mit fester Adresse. Nur nach Prüfung der nativen Lebensdauer verwenden.
-- Das Füllen bleibt je Aufruf erhalten; eine void-Sicht verwirft die native Zeigerrückgabe bereits in der FFI,
-- damit auch der Interpreter kein neues cdata anlegt. Argumenttypen und Aufrufkonvention bleiben identisch.
-- Lua-Module bleiben bei F5 geladen: Leser, Zeiger und FFI-Typen werden wiederverwendet.
local ffi = require("ffi")
local readers = {}

local function fixed_result(name, signature, getter)
    local known = readers[name]
    if known then
        assert(known.getter == getter and known.signature == signature, "Ergebnispuffer anders gebunden: " .. name)
        return known.read
    end
    local pointer
    local refresh
    local function read(...)
        if refresh then
            refresh(...)
        else
            -- Erst beim ersten wirklichen Aufruf: kein Modell laden, keine Berichte beim Modulladen füllen.
            pointer = getter(...)
            refresh = ffi.cast(signature, getter)
        end
        return pointer
    end
    readers[name] = {getter = getter, signature = signature, read = read}
    return read
end

return fixed_result
