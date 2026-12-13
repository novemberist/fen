! Ein Thread neben dem Hauptprogramm und Sperren, über SDL. Für Arbeit, die neben den Bildern herläuft (Laden im
! Hintergrund); Schleifen, die ein Bild lang auf mehrere Kerne verteilt werden, nehmen OpenMP (parallel.f90).
! Das Binding kennt weder Threads noch Sperren; die Schnittstellen stehen deshalb hier.
module threads
    use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_funptr, c_int, c_null_char, c_null_funptr, c_null_ptr, c_ptr
    implicit none
    private

    public :: mutex, start_thread, wait_thread, text_lock

    ! Eine Sperre: Zwischen lock und unlock läuft höchstens ein Thread. Solange sie nicht angelegt ist (create), tun
    ! lock und unlock nichts; so kostet Code, der sie benutzt, ohne zweiten Thread nichts.
    type :: mutex
        private
        type(c_ptr) :: handle = c_null_ptr
    contains
        procedure :: create
        procedure :: lock
        procedure :: unlock
        procedure :: destroy
    end type mutex

    ! gfortran hält die Länge jedes Funktionsergebnisses mit character(len=:), allocatable statisch je Aufrufstelle
    ! (slen.N). Zeilen, die Hauptprogramm und ein Thread beide ausführen und die solche
    ! Funktionen rufen (Meldungen mit brief_image_name oder sdl_get_error), stehen zwischen text_lock%lock() und
    ! unlock(). Angelegt mit dem ersten Thread (start_thread); SDL-Sperren sind rekursiv.
    type(mutex), save :: text_lock

    interface
        function sdl_create_thread_runtime(fn, name, data, begin_thread, end_thread) bind(c, name="SDL_CreateThreadRuntime") &
            result(thread)
            import :: c_char, c_funptr, c_ptr
            type(c_funptr), value :: fn, begin_thread, end_thread
            character(kind=c_char), intent(in) :: name(*)
            type(c_ptr), value :: data
            type(c_ptr) :: thread
        end function sdl_create_thread_runtime

        subroutine sdl_wait_thread(thread, status) bind(c, name="SDL_WaitThread")
            import :: c_ptr
            type(c_ptr), value :: thread, status
        end subroutine sdl_wait_thread

        function sdl_create_mutex() bind(c, name="SDL_CreateMutex") result(handle)
            import :: c_ptr
            type(c_ptr) :: handle
        end function sdl_create_mutex

        subroutine sdl_lock_mutex(handle) bind(c, name="SDL_LockMutex")
            import :: c_ptr
            type(c_ptr), value :: handle
        end subroutine sdl_lock_mutex

        subroutine sdl_unlock_mutex(handle) bind(c, name="SDL_UnlockMutex")
            import :: c_ptr
            type(c_ptr), value :: handle
        end subroutine sdl_unlock_mutex

        subroutine sdl_destroy_mutex(handle) bind(c, name="SDL_DestroyMutex")
            import :: c_ptr
            type(c_ptr), value :: handle
        end subroutine sdl_destroy_mutex
    end interface

contains

    ! Startet work in einem eigenen Thread. work ist die Adresse (c_funloc) einer Funktion mit bind(c), die einen
    ! c_ptr als Wert nimmt und eine ganze Zahl liefert. c_null_ptr, wenn der Thread nicht entsteht.
    function start_thread(work, name) result(thread)
        type(c_funptr), intent(in) :: work
        character(len=*), intent(in) :: name
        type(c_ptr) :: thread

        call text_lock%create()
        thread = sdl_create_thread_runtime(work, name // c_null_char, c_null_ptr, c_null_funptr, c_null_funptr)
    end function start_thread

    ! Wartet, bis der Thread zu Ende ist, und gibt ihn frei.
    subroutine wait_thread(thread)
        type(c_ptr), intent(inout) :: thread

        if (c_associated(thread)) call sdl_wait_thread(thread, c_null_ptr)
        thread = c_null_ptr
    end subroutine wait_thread

    subroutine create(self)
        class(mutex), intent(inout) :: self

        if (.not. c_associated(self%handle)) self%handle = sdl_create_mutex()
    end subroutine create

    subroutine lock(self)
        class(mutex), intent(in) :: self

        if (c_associated(self%handle)) call sdl_lock_mutex(self%handle)
    end subroutine lock

    subroutine unlock(self)
        class(mutex), intent(in) :: self

        if (c_associated(self%handle)) call sdl_unlock_mutex(self%handle)
    end subroutine unlock

    subroutine destroy(self)
        class(mutex), intent(inout) :: self

        if (c_associated(self%handle)) call sdl_destroy_mutex(self%handle)
        self%handle = c_null_ptr
    end subroutine destroy

end module threads
