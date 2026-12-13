! Area: render
! Modultest für culling: Ebenen des Sichtkegels, Kugeln davor und daneben, Gruppierung nach Modell, Sortierung.
program culling_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: culling
    use :: math3d, only: look_at, perspective
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)
    real(c_float) :: planes(4, 6), view_projection(4, 4)
    real(c_float) :: px(8), py(8), pz(8), radius(8)
    logical :: candidate(8), visible(8)
    integer(c_int32_t) :: order(8)
    integer :: failures, first(3), count(3), total, model(8)

    failures = 0

    ! Kamera im Ursprung, Blick entlang -z, 90 Grad Öffnung, quadratisches Bild, Sichtweite 1 bis 100.
    view_projection = matmul(perspective(0.5_c_float * PI, 1.0_c_float, 1.0_c_float, 100.0_c_float), &
                             look_at([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                                     [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    planes = frustum_planes(view_projection)
    call check("Normalen der Ebenen haben die Länge 1", all(abs(norm2(planes(1:3, :), dim=1) - 1.0_c_float) < 1.0e-5))
    call check("ein Punkt mitten im Sichtkegel liegt vor allen Ebenen", &
               all(matmul([0.0_c_float, 0.0_c_float, -10.0_c_float, 1.0_c_float], planes) > 0.0_c_float))

    !       mittig  hinter  links   knapp   nah     fern    kein    rechts
    !               Kamera  außen   links   davor   dahinter Kandidat innen
    px = [0.0, 0.0, -30.0, -11.0, 0.0, 0.0, 0.0, 9.0]
    py = 0.0
    pz = [-10.0, 5.0, -10.0, -10.0, -0.5, -150.0, -10.0, -10.0]
    radius = [1.0, 1.0, 1.0, 2.0, 0.2, 1.0, 1.0, 1.0]
    candidate = [.true., .true., .true., .true., .true., .true., .false., .true.]
    call cull_spheres(px, py, pz, radius, candidate, planes, visible)
    call check("Kugel mitten im Bild ist sichtbar", visible(1))
    call check("Kugel hinter der Kamera ist unsichtbar", .not. visible(2))
    call check("Kugel weit links ist unsichtbar", .not. visible(3))
    call check("Kugel, die den linken Rand nur berührt, ist sichtbar", visible(4))
    call check("Kugel vor der nahen Ebene ist unsichtbar", .not. visible(5))
    call check("Kugel hinter der fernen Ebene ist unsichtbar", .not. visible(6))
    call check("wer kein Kandidat ist, bleibt unsichtbar", .not. visible(7))
    call check("Kugel rechts innerhalb ist sichtbar", visible(8))

    model = [2, 1, 3, 2, 1, 2, 3, 1]
    visible = [.true., .true., .false., .true., .false., .true., .true., .true.]
    order = -1
    call group_by_model(model, visible, order, first, count, total)
    call check("Zahl der sichtbaren", total == 6)
    call check("Zahl pro Modell", all(count == [2, 3, 1]))
    call check("Anfang pro Modell, ab 0", all(first == [0, 2, 5]))
    call check("Nummern ab 0, Modell für Modell, in aufsteigender Folge", all(order(:6) == [1, 7, 0, 3, 5, 6]))

    px = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
    pz = [-1.0, -8.0, -3.0, -5.0, 0.0, 0.0, 0.0, 0.0]
    order(:4) = [0, 1, 2, 3]
    call sort_far_to_near(order(:4), px, py, pz, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call check("das Fernste zuerst", all(order(:4) == [1, 3, 2, 0]))
    call sort_far_to_near(order(:0), px, py, pz, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call check("leere Liste bleibt ohne Wirkung", all(order(:4) == [1, 3, 2, 0]))

    if (failures > 0) then
        print '(a, i0, a)', "culling_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "culling_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program culling_check
