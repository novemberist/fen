! Dateisystem-Schnittstellen von SDL3, die das Binding fortran-sdl3 nicht mitbringt: ein Verzeichnis aufzählen und
! Angaben zu einem Pfad lesen. Die Engine kapselt beides in platform.f90 (Verzeichnisliste für Skripte). Keine
! Ausgabe auf dem Terminal, kein Zustand über den Aufruf hinaus.
module sdl3_filesystem
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_funloc, c_funptr, c_int, c_int64_t, c_null_ptr, c_ptr
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_stdinc, only: c_f_str_ptr, f_c_str
    implicit none
    private

    ! Arten eines Pfads wie in SDL_PathType; NONE heißt, dass er nicht existiert. Symbolische Verweise folgt SDL.
    integer(c_int), parameter, public :: SDL_PATHTYPE_NONE = 0_c_int
    integer(c_int), parameter, public :: SDL_PATHTYPE_FILE = 1_c_int
    integer(c_int), parameter, public :: SDL_PATHTYPE_DIRECTORY = 2_c_int
    integer(c_int), parameter, public :: SDL_PATHTYPE_OTHER = 3_c_int

    ! Ergebnis der Aufzählung: weiter, erfolgreich beenden oder als Fehler beenden.
    integer(c_int), parameter :: SDL_ENUM_CONTINUE = 0_c_int
    integer(c_int), parameter :: SDL_ENUM_FAILURE = 2_c_int

    ! Längster Eintragsname (Linux läßt 255 Byte zu) und größte Zahl von Einträgen eines Verzeichnisses. Mehr ist ein
    ! Fehler, keine stille Kürzung; die Liste ist Ladearbeit, nicht je Bild.
    integer, parameter, public :: SDL_ENTRY_NAME_MAX = 255
    integer, parameter, public :: SDL_MAX_ENTRIES = 32768

    ! Aufbau wie SDL_PathInfo: Art, Größe, drei Zeiten in Nanosekunden.
    type, bind(C), public :: sdl_path_info
        integer(c_int) :: path_type = SDL_PATHTYPE_NONE
        integer(c_int64_t) :: size = 0_c_int64_t
        integer(c_int64_t) :: create_time = 0_c_int64_t
        integer(c_int64_t) :: modify_time = 0_c_int64_t
        integer(c_int64_t) :: access_time = 0_c_int64_t
    end type sdl_path_info

    public :: enumerate_directory, path_information, sdl_create_directory

    interface
        function sdl_create_directory(path) bind(C, name="SDL_CreateDirectory") result(ok)
            import :: c_bool, c_char
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            logical(c_bool) :: ok
        end function sdl_create_directory

        function sdl_enumerate_directory(path, callback, userdata) bind(C, name="SDL_EnumerateDirectory") result(ok)
            import :: c_bool, c_char, c_funptr, c_ptr
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            type(c_funptr), value, intent(in) :: callback
            type(c_ptr), value, intent(in) :: userdata
            logical(c_bool) :: ok
        end function sdl_enumerate_directory

        function sdl_get_path_info(path, information) bind(C, name="SDL_GetPathInfo") result(ok)
            import :: c_bool, c_char, sdl_path_info
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            type(sdl_path_info), intent(out) :: information
            logical(c_bool) :: ok
        end function sdl_get_path_info
    end interface

    ! Zustand der laufenden Aufzählung. Die Aufzählung läuft im Hauptthread und kehrt vor dem nächsten Aufruf zurück;
    ! der Rückruf von SDL bekommt keinen anderen Zugang. Gleichzeitige Aufrufe gibt es deshalb nicht.
    character(len=SDL_ENTRY_NAME_MAX), allocatable :: collected(:)
    integer :: collected_count = 0
    integer :: collect_status = 0      ! 0 in Ordnung, 1 Name zu lang oder mit Schrägstrich, 2 zu viele Einträge

contains

    ! Liest die Namen der Einträge von path in aufsteigender Folge, wie das Dateisystem sie liefert, in names.
    ! count ist ihre Zahl (0 bei einem leeren Verzeichnis); bei einem Fehler ist error nicht leer und names leer.
    ! Die Ordnung sortiert erst platform.f90, damit die Liste unabhängig von der Folge des Dateisystems ist.
    subroutine enumerate_directory(path, names, count, error)
        character(len=*), intent(in) :: path
        character(len=SDL_ENTRY_NAME_MAX), allocatable, intent(out) :: names(:)
        integer, intent(out) :: count
        character(len=:), allocatable, intent(out) :: error

        logical(c_bool) :: ok

        count = 0
        error = ''
        collected_count = 0
        collect_status = 0
        if (allocated(collected)) deallocate (collected)
        allocate (collected(256))
        ok = sdl_enumerate_directory(f_c_str(path), c_funloc(collect_entry), c_null_ptr)
        if (collect_status == 1) then
            error = 'Name eines Eintrags ist leer, zu lang oder enthält einen Schrägstrich'
            call release_collected()
            return
        else if (collect_status == 2) then
            error = 'zu viele Einträge (höchstens ' // trim(adjustl(int_text(SDL_MAX_ENTRIES))) // ')'
            call release_collected()
            return
        end if
        if (.not. logical(ok)) then
            error = 'SDL_EnumerateDirectory: ' // sdl_get_error()
            call release_collected()
            return
        end if
        count = collected_count
        if (count > 0) then
            allocate (names(count))
            names = collected(1:count)
        else
            allocate (names(0))
        end if
        call release_collected()
    end subroutine enumerate_directory

    ! Angaben zu einem Pfad; ok ist falsch, wenn er nicht existiert oder nicht gelesen werden kann. Die Ursache steht
    ! dann im Fehlertext von SDL (sdl_get_error), den der Aufrufer nur bei Bedarf holt.
    function path_information(path, information) result(ok)
        character(len=*), intent(in) :: path
        type(sdl_path_info), intent(out) :: information
        logical :: ok

        information = sdl_path_info()
        ok = logical(sdl_get_path_info(f_c_str(path), information))
    end function path_information

    ! Rückruf von SDL_EnumerateDirectory. Er sammelt nur die Namen; Art und Größe holt danach SDL_GetPathInfo.
    function collect_entry(userdata, dirname, fname) bind(C) result(result_code)
        type(c_ptr), value, intent(in) :: userdata, dirname, fname
        integer(c_int) :: result_code
        character(len=:), allocatable :: name

        result_code = SDL_ENUM_FAILURE
        if (collect_status /= 0) return
        if (.not. c_associated(fname)) then
            collect_status = 1
            return
        end if
        ! Der Aufrufer übergibt keinen Verweis; die Sammlung steht im Modul. dirname gehört zum Vertrag von SDL.
        if (c_associated(userdata) .or. .not. c_associated(dirname)) then
            collect_status = 1
            return
        end if
        call c_f_str_ptr(fname, name)
        if (len(name) == 0 .or. len(name) > SDL_ENTRY_NAME_MAX .or. index(name, '/') > 0) then
            collect_status = 1
            return
        end if
        if (collected_count >= SDL_MAX_ENTRIES) then
            collect_status = 2
            return
        end if
        if (collected_count >= size(collected)) call grow_collected()
        if (collect_status /= 0) return
        collected_count = collected_count + 1
        collected(collected_count) = name
        result_code = SDL_ENUM_CONTINUE
    end function collect_entry

    ! Verdoppelt den Sammelvorrat bis zur Obergrenze; ein Fehlschlag setzt collect_status.
    subroutine grow_collected()
        character(len=SDL_ENTRY_NAME_MAX), allocatable :: grown(:)
        integer :: capacity

        capacity = min(2 * size(collected), SDL_MAX_ENTRIES)
        if (capacity <= size(collected)) then
            collect_status = 2
            return
        end if
        allocate (grown(capacity))
        if (collected_count > 0) grown(1:collected_count) = collected(1:collected_count)
        call move_alloc(grown, collected)
    end subroutine grow_collected

    ! Gibt den Sammelvorrat nach dem Aufzählen wieder frei; zwischen zwei Aufrufen hält das Modul keinen Namen fest.
    subroutine release_collected()
        if (allocated(collected)) deallocate (collected)
        collected_count = 0
    end subroutine release_collected

    ! Eine Zahl als Text für Fehlermeldungen (ohne Formatierung einer Ausgabe).
    function int_text(value) result(text)
        integer, intent(in) :: value
        character(len=16) :: text
        write (text, '(i0)') value
    end function int_text

end module sdl3_filesystem
