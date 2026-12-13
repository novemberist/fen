! Speicher-Schnittstellen von SDL3, die das Binding fortran-sdl3 nicht mitbringt: einen IO-Strom über einem
! vorhandenen Speicherbereich lesen (SDL_IOFromConstMem) und Speicher zurückgeben, den SDL angelegt hat (SDL_free).
! Gebraucht wird beides beim Laden von Samples aus Bytes. Keine Ausgabe auf dem Terminal, kein Zustand über den
! Aufruf hinaus.
!
! SDL_IOFromConstMem kopiert nichts: Der Speicherbereich muss gültig bleiben, solange der Strom gelesen wird. Wer den
! Strom mit closeio = true an SDL_LoadWAV_IO gibt, braucht ihn nicht selbst zu schließen.
module sdl3_memory
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_ptr, c_size_t
    implicit none
    private

    public :: sdl_io_from_const_mem, sdl_free_memory

    interface
        ! SDL_IOStream *SDL_IOFromConstMem(const void *mem, size_t size)
        ! NULL bei einem Fehler; die Ursache nennt SDL_GetError. Der Bereich wird nicht kopiert und nicht verändert.
        function sdl_io_from_const_mem(memory, size) bind(C, name="SDL_IOFromConstMem") result(stream)
            import :: c_ptr, c_size_t
            implicit none
            type(c_ptr), value, intent(in) :: memory
            integer(c_size_t), value, intent(in) :: size
            type(c_ptr) :: stream
        end function sdl_io_from_const_mem

        ! void SDL_free(void *mem)
        ! Gibt Speicher zurück, den SDL angelegt hat (etwa den Puffer von SDL_LoadWAV_IO oder SDL_ConvertAudioSamples).
        subroutine sdl_free_memory(memory) bind(C, name="SDL_free")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: memory
        end subroutine sdl_free_memory
    end interface

end module sdl3_memory
