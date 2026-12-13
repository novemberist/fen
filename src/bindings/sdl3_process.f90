! Prozess-Schnittstellen von SDL3, die das Binding fortran-sdl3 nicht mitbringt: einen Kindprozess starten, seinen
! Zustand abfragen, ihn stoppen, ihn freigeben und den Ordner des laufenden Programms lesen. Die Engine kapselt sie in
! process_control.f90. Keine Ausgabe auf dem Terminal, kein Zustand über den Aufruf hinaus.
!
! Die Prozess-API kam mit SDL 3.2; hier belegt gegen die installierten Header 3.4.18. SDL_Process ist ein
! undurchsichtiger Zeiger, dessen Objekt nur SDL_DestroyProcess freigibt. Auf POSIX darf niemand sonst waitpid auf das
! Kind anwenden; SDL führt die Buchführung.
module sdl3_process
    use, intrinsic :: iso_c_binding, only: c_bool, c_char, c_int, c_int64_t, c_int32_t, c_null_char, c_ptr
    implicit none
    private

    public :: sdl_process_create, sdl_process_kill, sdl_process_wait, sdl_process_destroy, sdl_base_path
    ! Start mit Eigenschaften (Rohr für stdin, eigene Umgebung) und was der Start dafür braucht.
    public :: sdl_process_create_with_properties, sdl_process_input, sdl_create_properties_id, &
        sdl_destroy_properties_id, sdl_set_pointer_property_id, sdl_set_number_property_id, &
        sdl_get_number_property_id, sdl_io_properties_id, sdl_environment_create, sdl_environment_set, &
        sdl_environment_destroy, sdl_process_properties_id
    ! Ausgabe des Kindes als Rohr (Standardausgabe, Fehlerausgabe dorthin umgeleitet), damit der
    ! Editor print und Skriptfehler des Spiels in seiner Konsole zeigt.
    public :: sdl_process_output, sdl_set_boolean_property_id
    ! Auftrag: Ausgabe des Kindes in eine Datei umleiten.
    public :: sdl_io_from_file, sdl_close_io

    ! SDL_ProcessIO: woher die Standardeingabe kommt.
    integer(c_int64_t), parameter, public :: SDL_PROCESS_STDIO_INHERITED = 0, SDL_PROCESS_STDIO_NULL = 1, &
        SDL_PROCESS_STDIO_APP = 2, SDL_PROCESS_STDIO_REDIRECT = 3
    ! Namen der Eigenschaften, nullterminiert (SDL_process.h, SDL_iostream.h).
    character(len=*), parameter, public :: PROP_CREATE_ARGS = "SDL.process.create.args" // c_null_char
    character(len=*), parameter, public :: PROP_CREATE_ENVIRONMENT = "SDL.process.create.environment" // c_null_char
    character(len=*), parameter, public :: PROP_CREATE_STDIN = "SDL.process.create.stdin_option" // c_null_char
    character(len=*), parameter, public :: PROP_CREATE_STDOUT = "SDL.process.create.stdout_option" // c_null_char
    character(len=*), parameter, public :: PROP_CREATE_STDERR_TO_STDOUT = "SDL.process.create.stderr_to_stdout" // &
        c_null_char
    character(len=*), parameter, public :: PROP_IO_DESCRIPTOR = "SDL.iostream.file_descriptor" // c_null_char
    character(len=*), parameter, public :: PROP_PROCESS_PID = "SDL.process.pid" // c_null_char
    character(len=*), parameter, public :: PROP_CREATE_STDOUT_SOURCE = "SDL.process.create.stdout_source" // c_null_char

    interface
        ! SDL_Process *SDL_CreateProcess(const char * const *args, bool pipe_stdio)
        ! args ist eine Liste von Zeigern auf nullterminierte Zeichenketten, abgeschlossen mit NULL. Das erste ist
        ! das Programm, die übrigen sind seine Argumente. Es gibt keinen Shell-Aufruf: Jeder Zeiger wird genau ein
        ! Argument. pipe_stdio false lässt das Kind die Ein- und Ausgabe des Aufrufers erben.
        function sdl_process_create(args, pipe_stdio) bind(C, name="SDL_CreateProcess") result(process)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), intent(in) :: args(*)
            logical(c_bool), value, intent(in) :: pipe_stdio
            type(c_ptr) :: process
        end function sdl_process_create

        ! bool SDL_KillProcess(SDL_Process *process, bool force)
        ! force false bittet um ein geordnetes Ende (SIGTERM), true beendet sofort (SIGKILL).
        function sdl_process_kill(process, force) bind(C, name="SDL_KillProcess") result(ok)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
            logical(c_bool), value, intent(in) :: force
            logical(c_bool) :: ok
        end function sdl_process_kill

        ! bool SDL_WaitProcess(SDL_Process *process, bool block, int *exitcode)
        ! block false fragt nur nach; die Rückgabe sagt, ob das Kind beendet ist, und exitcode trägt dann seinen
        ! Code (bei einem Signal den negativen Signalwert, sonst -255). Solange es läuft, bleibt exitcode unberührt.
        ! Wiederholte Aufrufe sind erlaubt.
        function sdl_process_wait(process, block, exit_code) bind(C, name="SDL_WaitProcess") result(exited)
            import :: c_bool, c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
            logical(c_bool), value, intent(in) :: block
            integer(c_int), intent(out) :: exit_code
            logical(c_bool) :: exited
        end function sdl_process_wait

        ! void SDL_DestroyProcess(SDL_Process *process)
        ! Gibt nur das SDL-Objekt frei; ein laufendes Kind läuft weiter. Wer es nicht mehr braucht, stoppt es vorher.
        subroutine sdl_process_destroy(process) bind(C, name="SDL_DestroyProcess")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
        end subroutine sdl_process_destroy

        ! const char *SDL_GetBasePath(void)
        ! Ordner, aus dem das Programm gestartet wurde, mit Schrägstrich am Ende; SDL hält und zwischenspeichert die
        ! Zeichenkette selbst (nicht freigeben). NULL bei einem Fehler; die Ursache nennt SDL_GetError.
        function sdl_base_path() bind(C, name="SDL_GetBasePath") result(path)
            import :: c_ptr
            implicit none
            type(c_ptr) :: path
        end function sdl_base_path

        ! SDL_PropertiesID SDL_CreateProperties(void); SDL_PropertiesID ist Uint32, 0 bei einem Fehler.
        function sdl_create_properties_id() bind(C, name="SDL_CreateProperties") result(properties)
            import :: c_int32_t
            implicit none
            integer(c_int32_t) :: properties
        end function sdl_create_properties_id

        ! void SDL_DestroyProperties(SDL_PropertiesID props)
        subroutine sdl_destroy_properties_id(properties) bind(C, name="SDL_DestroyProperties")
            import :: c_int32_t
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
        end subroutine sdl_destroy_properties_id

        ! bool SDL_SetPointerProperty(SDL_PropertiesID props, const char *name, void *value)
        function sdl_set_pointer_property_id(properties, name, value) bind(C, name="SDL_SetPointerProperty") result(ok)
            import :: c_bool, c_char, c_int32_t, c_ptr
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
            character(kind=c_char), intent(in) :: name(*)
            type(c_ptr), value, intent(in) :: value
            logical(c_bool) :: ok
        end function sdl_set_pointer_property_id

        ! bool SDL_SetNumberProperty(SDL_PropertiesID props, const char *name, Sint64 value)
        function sdl_set_number_property_id(properties, name, value) bind(C, name="SDL_SetNumberProperty") result(ok)
            import :: c_bool, c_char, c_int32_t, c_int64_t
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int64_t), value, intent(in) :: value
            logical(c_bool) :: ok
        end function sdl_set_number_property_id

        ! Sint64 SDL_GetNumberProperty(SDL_PropertiesID props, const char *name, Sint64 default_value)
        function sdl_get_number_property_id(properties, name, default_value) bind(C, name="SDL_GetNumberProperty") &
                result(value)
            import :: c_char, c_int32_t, c_int64_t
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int64_t), value, intent(in) :: default_value
            integer(c_int64_t) :: value
        end function sdl_get_number_property_id

        ! SDL_Process *SDL_CreateProcessWithProperties(SDL_PropertiesID props)
        function sdl_process_create_with_properties(properties) bind(C, name="SDL_CreateProcessWithProperties") &
                result(process)
            import :: c_int32_t, c_ptr
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
            type(c_ptr) :: process
        end function sdl_process_create_with_properties

        ! SDL_IOStream *SDL_GetProcessInput(SDL_Process *process): der Strom für die Standardeingabe des Kindes
        ! (nur mit SDL_PROCESS_STDIO_APP), gehört SDL und wird mit dem Prozessobjekt freigegeben.
        function sdl_process_input(process) bind(C, name="SDL_GetProcessInput") result(stream)
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
            type(c_ptr) :: stream
        end function sdl_process_input

        ! SDL_IOStream *SDL_GetProcessOutput(SDL_Process *process): der Strom der Standardausgabe des Kindes (nur mit
        ! SDL_PROCESS_STDIO_APP), gehört SDL und wird mit dem Prozessobjekt freigegeben.
        function sdl_process_output(process) bind(C, name="SDL_GetProcessOutput") result(stream)
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
            type(c_ptr) :: stream
        end function sdl_process_output

        ! bool SDL_SetBooleanProperty(SDL_PropertiesID props, const char *name, bool value)
        function sdl_set_boolean_property_id(properties, name, value) bind(C, name="SDL_SetBooleanProperty") result(ok)
            import :: c_bool, c_char, c_int32_t
            implicit none
            integer(c_int32_t), value, intent(in) :: properties
            character(kind=c_char), intent(in) :: name(*)
            logical(c_bool), value, intent(in) :: value
            logical(c_bool) :: ok
        end function sdl_set_boolean_property_id

        ! SDL_PropertiesID SDL_GetProcessProperties(SDL_Process *process) (Prozessnummer des Kindes)
        function sdl_process_properties_id(process) bind(C, name="SDL_GetProcessProperties") result(properties)
            import :: c_int32_t, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: process
            integer(c_int32_t) :: properties
        end function sdl_process_properties_id

        ! SDL_PropertiesID SDL_GetIOProperties(SDL_IOStream *context)
        function sdl_io_properties_id(stream) bind(C, name="SDL_GetIOProperties") result(properties)
            import :: c_int32_t, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: stream
            integer(c_int32_t) :: properties
        end function sdl_io_properties_id

        ! SDL_Environment *SDL_CreateEnvironment(bool populated): populated übernimmt die Umgebung des Aufrufers.
        function sdl_environment_create(populated) bind(C, name="SDL_CreateEnvironment") result(environment)
            import :: c_bool, c_ptr
            implicit none
            logical(c_bool), value, intent(in) :: populated
            type(c_ptr) :: environment
        end function sdl_environment_create

        ! bool SDL_SetEnvironmentVariable(SDL_Environment *env, const char *name, const char *value, bool overwrite)
        function sdl_environment_set(environment, name, value, overwrite) bind(C, name="SDL_SetEnvironmentVariable") &
                result(ok)
            import :: c_bool, c_char, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: environment
            character(kind=c_char), intent(in) :: name(*), value(*)
            logical(c_bool), value, intent(in) :: overwrite
            logical(c_bool) :: ok
        end function sdl_environment_set

        ! void SDL_DestroyEnvironment(SDL_Environment *env)
        subroutine sdl_environment_destroy(environment) bind(C, name="SDL_DestroyEnvironment")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: environment
        end subroutine sdl_environment_destroy


        ! SDL_IOStream *SDL_IOFromFile(const char *file, const char *mode): Dateistrom mit Deskriptor
        ! (SDL_PROP_IOSTREAM_FILE_DESCRIPTOR_NUMBER), wie ihn SDL_PROCESS_STDIO_REDIRECT verlangt. NULL bei einem
        ! Fehler (Ursache in SDL_GetError).
        function sdl_io_from_file(file, mode) bind(C, name="SDL_IOFromFile") result(stream)
            import :: c_char, c_ptr
            implicit none
            character(kind=c_char), intent(in) :: file(*), mode(*)
            type(c_ptr) :: stream
        end function sdl_io_from_file

        ! bool SDL_CloseIO(SDL_IOStream *context): schließt den Strom (nach dem Start des Kindes, wie SDL_process.h
        ! es für umgeleitete Ströme verlangt; das Kind hält seine eigene Kopie des Deskriptors).
        function sdl_close_io(stream) bind(C, name="SDL_CloseIO") result(ok)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: stream
            logical(c_bool) :: ok
        end function sdl_close_io
    end interface

end module sdl3_process
