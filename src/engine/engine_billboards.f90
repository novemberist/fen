module engine_billboards
    use, intrinsic :: iso_c_binding, only: c_float
    use :: renderer, only: camera_view, camera_look
    use :: math3d, only: cross
    use :: engine_world, only: BILLBOARD_UPRIGHT, BILLBOARD_VIEW
    implicit none
    private
    public :: turn_to_camera, view_axes
contains
    ! Ersetzt den Drehteil der Matrix m so, dass +z zur Kamera zeigt; Ort und Größe je Achse bleiben. upright (mode
    ! BILLBOARD_UPRIGHT): nur um die Hochachse. view (BILLBOARD_VIEW): +x, +y und +z sind Quer-, Hoch- und Rückachse der
    ! Kamera, genau die Zeilen ihrer Blickmatrix (camera_look, also mit Neigung roll und Oben-Vektor); die Fläche bleibt
    ! so überall im Bild parallel zur Bildebene, auch seitlich und bei geneigter Kamera, statt wie full zum Auge zu
    ! kippen. axes: view_axes(camera), einmal je Ansicht gerechnet (face_camera); ohne die Angabe rechnet die Routine
    ! sie selbst.
    pure subroutine turn_to_camera(m, mode, camera, axes)
        real(c_float), intent(inout) :: m(4, 4)
        integer, intent(in) :: mode
        type(camera_view), intent(in) :: camera
        real(c_float), intent(in), optional :: axes(4, 4)

        real(c_float) :: toward(3), right(3), up(3), length, look(4, 4)

        if (mode == BILLBOARD_VIEW) then
            ! Ohne Blickrichtung gibt es keine Bildebene; dann bleibt alles, wie es ist.
            if (norm2(camera%target - camera%eye) < 1.0e-5_c_float) return
            if (present(axes)) then
                look = axes
            else
                look = camera_look(camera)
            end if
            m(1:3, 1) = look(1, 1:3) * norm2(m(1:3, 1))
            m(1:3, 2) = look(2, 1:3) * norm2(m(1:3, 2))
            m(1:3, 3) = look(3, 1:3) * norm2(m(1:3, 3))
            return
        end if
        if (camera%ortho) then
            toward = camera%eye - camera%target
        else
            toward = camera%eye - m(1:3, 4)
        end if
        if (mode == BILLBOARD_UPRIGHT) toward(2) = 0.0_c_float
        length = norm2(toward)
        if (length < 1.0e-5_c_float) return
        toward = toward / length
        right = [toward(3), 0.0_c_float, -toward(1)]
        length = norm2(right)
        ! Genau von oben oder unten gesehen gibt es keine Seite; dann bleibt alles, wie es ist.
        if (length < 1.0e-5_c_float) return
        right = right / length
        up = cross(toward, right)
        m(1:3, 1) = right * norm2(m(1:3, 1))
        m(1:3, 2) = up * norm2(m(1:3, 2))
        m(1:3, 3) = toward * norm2(m(1:3, 3))
    end subroutine turn_to_camera

    ! Blickmatrix der Kamera für turn_to_camera (Modus view), einmal je Ansicht statt je Entity; ohne Blickrichtung
    ! Nullen (turn_to_camera liest sie dann nicht).
    pure function view_axes(camera) result(look)
        type(camera_view), intent(in) :: camera
        real(c_float) :: look(4, 4)

        look = 0.0_c_float
        if (norm2(camera%target - camera%eye) >= 1.0e-5_c_float) look = camera_look(camera)
    end function view_axes
end module engine_billboards
