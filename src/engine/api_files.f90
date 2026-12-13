! Verzeichnisliste und Dateiangaben für Skripte: Ein Aufruf liest ein Verzeichnis in den Vorrat dieses Moduls,
! danach nennen Abfragen je Eintrag Name, Art und Größe. Dazu kommen der Arbeitsbereich der Werkzeuge
! (--open/open-workspace), Pfade darin und Angaben zu einem Pfad (Art, Größe, Änderungszeit). Der Vorrat gilt bis
! zur nächsten Liste; er gehört nicht zur Welt und überlebt clear_world. Pfadregeln und Sortierung:
! directory_listing in platform.f90.
module api_files
    use, intrinsic :: iso_c_binding, only: c_bool, c_int, c_int64_t, c_ptr, c_null_ptr
    use :: material_png, only: clear_png_sources
    use :: platform, only: directory_entry, directory_listing, file_details, file_information, open_workspace, &
        workspace_file, absolute_directory_listing, absolute_file_information, home_directory
    use :: project, only: workspace_directory, game_directory
    use :: engine_world, only: shared_text
    implicit none
    private
    public :: api_directory_list, api_directory_error, api_directory_entry_name, api_directory_entry_kind, &
        api_directory_entry_size
    public :: api_open_workspace, api_open_workspace_error, api_workspace_directory, api_workspace_file, &
        api_workspace_file_error, api_game_directory
    public :: api_file_info, api_file_info_error, api_file_info_size, api_file_info_modified
    public :: api_directory_list_absolute, api_file_info_absolute, api_home_directory

    type(directory_entry), allocatable :: listed(:)
    character(len=:), allocatable :: listing_error
    ! Angaben der letzten erfolgreichen file_info-Abfrage; file_info_size und file_info_modified lesen sie.
    type(file_details) :: information
    logical :: information_known = .false.
    character(len=:), allocatable :: information_error, open_error, workspace_error

contains

    ! Liest das Verzeichnis; liefert die Zahl der Einträge (nach Namen sortiert) oder -1. Die Ursache eines Fehlers
    ! holt api_directory_error.
    function api_directory_list(path) result(count)
        character(len=*), intent(in) :: path
        integer(c_int) :: count

        type(directory_entry), allocatable :: entries(:)

        call directory_listing(path, entries, listing_error)
        if (allocated(listed)) deallocate (listed)
        call move_alloc(entries, listed)
        if (len(listing_error) > 0) then
            count = -1_c_int
        else
            count = int(size(listed), c_int)
        end if
    end function api_directory_list

    ! Wie api_directory_list, aber für einen absoluten Pfad irgendwo im Dateisystem (nur Lesen). Liste, Fehler und
    ! Leser sind dieselben; api_directory_list bleibt auf Projektpfade beschränkt.
    function api_directory_list_absolute(path) result(count)
        character(len=*), intent(in) :: path
        integer(c_int) :: count

        type(directory_entry), allocatable :: entries(:)

        call absolute_directory_listing(path, entries, listing_error)
        if (allocated(listed)) deallocate (listed)
        call move_alloc(entries, listed)
        if (len(listing_error) > 0) then
            count = -1_c_int
        else
            count = int(size(listed), c_int)
        end if
    end function api_directory_list_absolute

    ! Das Benutzerverzeichnis (HOME) ohne Schrägstrich am Ende; NULL, wenn es keines gibt.
    function api_home_directory() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: home

        home = home_directory()
        address = c_null_ptr
        if (len(home) > 0) address = shared_text(home)
    end function api_home_directory

    ! Ursache des letzten Fehlers von api_directory_list; NULL, wenn es keinen gab.
    function api_directory_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(listing_error) > 0) address = shared_text(listing_error)
    end function api_directory_error

    ! Name des Eintrags position (ab 0) der letzten Liste; NULL außerhalb.
    function api_directory_entry_name(position) result(address)
        integer(c_int), intent(in) :: position
        type(c_ptr) :: address

        address = c_null_ptr
        if (.not. valid(position)) return
        address = shared_text(listed(position + 1)%name)
    end function api_directory_entry_name

    ! Art des Eintrags (ENTRY_FILE, ENTRY_DIRECTORY, ENTRY_OTHER); -1 außerhalb der Liste.
    function api_directory_entry_kind(position) result(kind)
        integer(c_int), intent(in) :: position
        integer(c_int) :: kind

        if (.not. valid(position)) then
            kind = -1_c_int
        else
            kind = int(listed(position + 1)%kind, c_int)
        end if
    end function api_directory_entry_kind

    ! Größe des Eintrags in Bytes, wie das Dateisystem sie meldet; -1 außerhalb der Liste.
    function api_directory_entry_size(position) result(bytes)
        integer(c_int), intent(in) :: position
        integer(c_int64_t) :: bytes

        if (.not. valid(position)) then
            bytes = -1_c_int64_t
        else
            bytes = listed(position + 1)%bytes
        end if
    end function api_directory_entry_size

    ! Öffnet ein Projektverzeichnis als Arbeitsbereich; die Ursache eines Fehlschlags holt api_open_workspace_error.
    function api_open_workspace(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: opened

        block
            character(:), allocatable :: previous
            previous = workspace_directory()
            opened = open_workspace(path, error)
            if (opened .and. previous /= workspace_directory()) call clear_png_sources()
        end block
        open_error = error
        ok = logical(opened, c_bool)
    end function api_open_workspace

    ! Ursache des letzten abgelehnten api_open_workspace; NULL, wenn es keinen gab.
    function api_open_workspace_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(open_error) > 0) address = shared_text(open_error)
    end function api_open_workspace_error

    ! Verzeichnis des laufenden Spiels oder der Anwendung ohne Schrägstrich am Ende; NULL, wenn keines läuft.
    function api_game_directory() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: directory

        directory = game_directory()
        address = c_null_ptr
        if (len(directory) > 0) address = shared_text(directory)
    end function api_game_directory

    ! Projektwurzel des Arbeitsbereichs ohne Schrägstrich am Ende; NULL, wenn keine geöffnet ist.
    function api_workspace_directory() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: directory

        directory = workspace_directory()
        address = c_null_ptr
        if (len(directory) > 0) address = shared_text(directory)
    end function api_workspace_directory

    ! Der Pfad im Dateisystem zu path innerhalb des Arbeitsbereichs; NULL bei Fehler, die Ursache nennt
    ! api_workspace_file_error.
    function api_workspace_file(path) result(address)
        character(len=*), intent(in) :: path
        type(c_ptr) :: address

        character(len=:), allocatable :: resolved, error

        call workspace_file(path, resolved, error)
        workspace_error = error
        address = c_null_ptr
        if (len(resolved) > 0) address = shared_text(resolved)
    end function api_workspace_file

    ! Ursache des letzten Fehlers von api_workspace_file; NULL, wenn es keinen gab.
    function api_workspace_file_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(workspace_error) > 0) address = shared_text(workspace_error)
    end function api_workspace_file_error

    ! Art eines Pfads (ENTRY_FILE, ENTRY_DIRECTORY, ENTRY_OTHER) wie bei api_directory_list aufgelöst; -1 bei einem
    ! Fehler oder wenn es den Pfad nicht gibt. Die Ursache holt api_file_info_error.
    function api_file_info(path) result(kind)
        character(len=*), intent(in) :: path
        integer(c_int) :: kind

        character(len=:), allocatable :: error

        information_known = .false.
        call file_information(path, information, error)
        information_error = error
        if (len(error) > 0) then
            kind = -1_c_int
        else
            information_known = .true.
            kind = int(information%kind, c_int)
        end if
    end function api_file_info

    ! Wie api_file_info für einen absoluten Pfad irgendwo im Dateisystem; Leser und Ursache sind dieselben.
    function api_file_info_absolute(path) result(kind)
        character(len=*), intent(in) :: path
        integer(c_int) :: kind

        character(len=:), allocatable :: error

        information_known = .false.
        call absolute_file_information(path, information, error)
        information_error = error
        if (len(error) > 0) then
            kind = -1_c_int
        else
            information_known = .true.
            kind = int(information%kind, c_int)
        end if
    end function api_file_info_absolute

    ! Ursache des letzten Fehlers von api_file_info; NULL, wenn es keinen gab.
    function api_file_info_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(information_error) > 0) address = shared_text(information_error)
    end function api_file_info_error

    ! Größe des Pfads der letzten erfolgreichen api_file_info-Abfrage; -1, wenn keine vorliegt.
    function api_file_info_size() result(bytes)
        integer(c_int64_t) :: bytes

        if (information_known) then
            bytes = information%bytes
        else
            bytes = -1_c_int64_t
        end if
    end function api_file_info_size

    ! Änderungszeit des Pfads der letzten erfolgreichen api_file_info-Abfrage in Sekunden seit 1970 (UTC); -1, wenn
    ! keine vorliegt.
    function api_file_info_modified() result(seconds)
        integer(c_int64_t) :: seconds

        if (information_known) then
            seconds = information%modified
        else
            seconds = -1_c_int64_t
        end if
    end function api_file_info_modified

    ! Ob position in die letzte Liste zeigt. positions sind ab 0 gezählt wie in den übrigen Listen der Skript-API.
    logical function valid(position)
        integer(c_int), intent(in) :: position

        valid = .false.
        if (.not. allocated(listed)) return
        if (position < 0 .or. position >= size(listed)) return
        valid = .true.
    end function valid

end module api_files