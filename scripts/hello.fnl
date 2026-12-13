;; Prüft die Kette Fennel -> Lua -> LuaJIT einschließlich FFI.
(local ffi (require :ffi))

(ffi.cdef "int abs(int x);")

(print (.. "Fennel auf " jit.version ", ffi abs(-42) = " (ffi.C.abs -42)))

;; Ohne update gäbe jeder Schritt einen Skriptfehler.
(fn _G.update [_dt _time])
