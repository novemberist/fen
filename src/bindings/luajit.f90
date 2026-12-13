! Minimale Schnittstellen zur Lua-C-API von LuaJIT (ABI von Lua 5.1).
! Makros der C-API (lua_getglobal, lua_pop, lua_tostring) sind unten als Fortran-Prozeduren nachgebaut.
module luajit
    use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_double, c_f_pointer, c_funptr, c_int, c_null_char, c_ptr, c_size_t
    implicit none
    private

    public :: lual_newstate, lual_openlibs, lual_loadfile, lual_loadstring
    public :: lua_close, lua_pcall, lua_getfield, lua_pushnumber, lua_pushstring, lua_settop, lua_tolstring, lua_gc
    public :: lua_type, lua_toboolean, lua_gettop
    public :: lua_pushcclosure, lua_setfield
    public :: lua_getglobal, lua_pop, lua_tostring

    integer(c_int), parameter, public :: LUA_GLOBALSINDEX = -10002_c_int
    integer(c_int), parameter, public :: LUA_TFUNCTION = 6_c_int
    integer(c_int), parameter, public :: LUA_TSTRING = 4_c_int
    integer(c_int), parameter, public :: LUA_GCSTOP = 0, LUA_GCRESTART = 1, LUA_GCCOLLECT = 2
    integer(c_int), parameter, public :: LUA_GCCOUNT = 3, LUA_GCCOUNTB = 4, LUA_GCSTEP = 5

    interface
        subroutine lua_pushcclosure(state, function, count) bind(C, name="lua_pushcclosure")
            import :: c_ptr, c_funptr, c_int
            type(c_ptr), value, intent(in) :: state
            type(c_funptr), value, intent(in) :: function
            integer(c_int), value, intent(in) :: count
        end subroutine lua_pushcclosure

        subroutine lua_setfield(state, index, key) bind(C, name="lua_setfield")
            import :: c_ptr, c_int, c_char
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: index
            character(kind=c_char), intent(in) :: key(*)
        end subroutine lua_setfield

        function lual_newstate() bind(C, name="luaL_newstate") result(state)
            import :: c_ptr
            implicit none
            type(c_ptr) :: state
        end function lual_newstate

        subroutine lual_openlibs(state) bind(C, name="luaL_openlibs")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
        end subroutine lual_openlibs

        function lual_loadfile(state, filename) bind(C, name="luaL_loadfile") result(status)
            import :: c_char, c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            character(kind=c_char), intent(in) :: filename(*)
            integer(c_int) :: status
        end function lual_loadfile

        function lual_loadstring(state, code) bind(C, name="luaL_loadstring") result(status)
            import :: c_char, c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            character(kind=c_char), intent(in) :: code(*)
            integer(c_int) :: status
        end function lual_loadstring

        subroutine lua_close(state) bind(C, name="lua_close")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
        end subroutine lua_close

        function lua_pcall(state, nargs, nresults, errfunc) bind(C, name="lua_pcall") result(status)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: nargs, nresults, errfunc
            integer(c_int) :: status
        end function lua_pcall

        subroutine lua_getfield(state, idx, key) bind(C, name="lua_getfield")
            import :: c_char, c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: idx
            character(kind=c_char), intent(in) :: key(*)
        end subroutine lua_getfield

        subroutine lua_pushnumber(state, number) bind(C, name="lua_pushnumber")
            import :: c_double, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            real(c_double), value, intent(in) :: number
        end subroutine lua_pushnumber

        subroutine lua_pushstring(state, string) bind(C, name="lua_pushstring")
            import :: c_char, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            character(kind=c_char), intent(in) :: string(*)
        end subroutine lua_pushstring

        subroutine lua_settop(state, idx) bind(C, name="lua_settop")
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: idx
        end subroutine lua_settop

        function lua_gettop(state) bind(C, name="lua_gettop") result(top)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int) :: top
        end function lua_gettop

        function lua_tolstring(state, idx, length) bind(C, name="lua_tolstring") result(address)
            import :: c_int, c_ptr, c_size_t
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: idx
            integer(c_size_t), intent(out) :: length
            type(c_ptr) :: address
        end function lua_tolstring

        function lua_type(state, idx) bind(C, name="lua_type") result(type_id)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: idx
            integer(c_int) :: type_id
        end function lua_type

        function lua_toboolean(state, idx) bind(C, name="lua_toboolean") result(truth)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: idx
            integer(c_int) :: truth
        end function lua_toboolean

        function lua_gc(state, what, data) bind(C, name="lua_gc") result(res)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: state
            integer(c_int), value, intent(in) :: what, data
            integer(c_int) :: res
        end function lua_gc
    end interface

contains

    subroutine lua_getglobal(state, name)
        type(c_ptr), intent(in) :: state
        character(len=*), intent(in) :: name

        call lua_getfield(state, LUA_GLOBALSINDEX, name // c_null_char)
    end subroutine lua_getglobal

    subroutine lua_pop(state, count)
        type(c_ptr), intent(in) :: state
        integer, intent(in) :: count

        call lua_settop(state, int(-count - 1, c_int))
    end subroutine lua_pop

    function lua_tostring(state, idx) result(string)
        type(c_ptr), intent(in) :: state
        integer, intent(in) :: idx
        character(len=:), allocatable :: string

        type(c_ptr) :: address
        integer(c_size_t) :: length
        character(kind=c_char), pointer :: characters(:)
        integer :: i

        address = lua_tolstring(state, int(idx, c_int), length)
        if (.not. c_associated(address)) then
            string = ""
            return
        end if
        call c_f_pointer(address, characters, [length])
        allocate (character(len=int(length)) :: string)
        do i = 1, int(length)
            string(i:i) = characters(i)
        end do
    end function lua_tostring

end module luajit
