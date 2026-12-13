! Spielstandordner unabhängig von Assetpfaden und Szenenangaben der Projektdatei; Texte im gemeinsamen
! Ergebnispuffer.
module api_saves
    use, intrinsic :: iso_c_binding, only: c_bool, c_ptr, c_null_ptr
    use :: project, only: save_directory, project_value, project_default
    use :: engine_world, only: shared_text
    implicit none
    private
    public :: api_save_directory, api_project_setting, api_project_default
contains
    function api_save_directory(name, create) result(address)
        character(len=*), intent(in) :: name
        logical(c_bool), intent(in) :: create
        type(c_ptr) :: address
        character(len=:), allocatable :: directory

        address = c_null_ptr
        directory = save_directory(name, logical(create))
        if (len(directory) > 0) address = shared_text(directory)
    end function api_save_directory

    ! Eine Szenenangabe aus project.game (start-scene, scenes); NULL, wenn sie fehlt.
    function api_project_setting(name) result(address)
        character(len=*), intent(in) :: name
        type(c_ptr) :: address
        character(len=:), allocatable :: value

        address = c_null_ptr
        value = project_value(name)
        if (len(value) > 0) address = shared_text(value)
    end function api_project_setting

    ! Der wirksame Vorgabewert einer Projektangabe ohne Zeile in der Projektdatei (width, height, max-fps, …);
    ! NULL für unbekannte Namen und Angaben ohne Vorgabe.
    function api_project_default(name) result(address)
        character(len=*), intent(in) :: name
        type(c_ptr) :: address
        character(len=:), allocatable :: value

        address = c_null_ptr
        value = project_default(name)
        if (len(value) > 0) address = shared_text(value)
    end function api_project_default
end module api_saves
