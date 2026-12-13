! Szene des Backlaufs: Das Hauptprogramm bekommt sie mit --bake-scene und reicht sie hierher; das Skript
! scripts/bake_light.fnl stellt sie auf, damit die Engine am Laufende backt. Der Zustand gehört nicht zur Welt;
! Weltleeren lässt ihn stehen, F5 auch.
module api_bake
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr
    use :: engine_world, only: shared_text
    implicit none
    private
    public :: api_bake_scene, set_bake_scene

    character(len=:), allocatable :: bake_scene_path

contains

    ! Die Szene aus --bake-scene (so, wie sie auf der Befehlszeile stand); leer nimmt sie zurück.
    subroutine set_bake_scene(path)
        character(len=*), intent(in) :: path

        bake_scene_path = path
    end subroutine set_bake_scene

    ! Die Szene des Backlaufs; NULL ohne --bake-scene. Der Text gilt bis zum nächsten Aufruf, der Text liefert.
    function api_bake_scene() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(bake_scene_path) > 0) address = shared_text(bake_scene_path)
    end function api_bake_scene

end module api_bake
