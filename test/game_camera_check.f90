! Area: world
! Höhenmischung beim Sammeln des Spielbilds, einschließlich Umschaltung und Kameraschnitt.
program game_camera_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_null_ptr
    use :: engine_state, only: engine_start, engine_stop, engine_collect_scene, engine_release_scene, &
        api_set_camera_ortho, camera, view_camera, engine_begin_frame
    use :: renderer, only: frame_scene
    implicit none
    type(frame_scene) :: scene
    if (.not. engine_start(c_null_ptr, c_null_ptr, 0_c_int, 0_c_int)) error stop 'Start'
    call api_set_camera_ortho(4.0_c_float)
    call engine_begin_frame(1.0_c_float/60)
    call api_set_camera_ortho(8.0_c_float)
    call check_height(6.0_c_float)
    call api_set_camera_ortho(0.0_c_float)
    call engine_begin_frame(1.0_c_float/60)
    call api_set_camera_ortho(8.0_c_float)
    call check_height(8.0_c_float)
    call api_set_camera_ortho(4.0_c_float)
    call engine_begin_frame(1.0_c_float/60)
    call api_set_camera_ortho(8.0_c_float)
    camera%eye(1) = camera%eye(1) + 100.0_c_float
    call check_height(8.0_c_float)
    call engine_stop()
    print '(a)', 'game_camera_check: alle Prüfungen bestanden'
contains
    subroutine check_height(expected)
        real(c_float), intent(in) :: expected
        call engine_collect_scene(1.0_c_float, scene, 0.5_c_float)
        if (.not. view_camera%ortho .or. view_camera%ortho_height /= expected) error stop 'Orthografische Höhe'
        call engine_release_scene(scene)
    end subroutine check_height
end program game_camera_check
