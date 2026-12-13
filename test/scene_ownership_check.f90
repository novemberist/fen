! Area: render
! Modultest für die Besitzmarke der Zusammenstellung: Steht im Schritt ein Bild der Szene allein aus, sammelt
! `collect_viewports` das Hauptbild mit `own`; die Kopien gehören dann der Szene selbst. Der zweite Sammler für das Bild
! der Szene allein läuft mit eigenem Puffer und ohne `own` und darf die Marke nicht löschen: Sonst gäbe er die Kopien
! des Hauptbilds nicht frei, sondern verlöre sie beim nächsten Sammeln (ein Satz Szenenfelder je Kleinbild). Erst der
! besitzende Aufrufer gibt sie frei, vor seiner nächsten Zusammenstellung oder am Laufende.
program scene_ownership_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_null_ptr
    use :: engine_state, only: engine_start, engine_stop, api_spawn, camera, scene_entities
    use :: engine_viewports, only: collect_viewports, release_owned_scene
    use :: renderer, only: scene_renderer, frame_scene, draw_batch
    implicit none

    type(scene_renderer) :: painter
    type(frame_scene) :: shown, temp
    type(draw_batch), pointer :: borrowed(:) => null()
    real(c_float), pointer :: borrowed_transforms(:, :, :) => null()
    integer(c_int) :: handle
    integer :: failures

    failures = 0
    if (.not. engine_start(c_null_ptr, c_null_ptr, 0_c_int, 0_c_int)) then
        print '(a)', "FEHLER Engine ohne Grafikkarte"
        error stop 1
    end if
    handle = api_spawn('assets/models/ball.obj')
    call check("Testmodell geladen", scene_entities%resolve(int(handle)) >= 0)
    camera%eye = [0.0_c_float, 2.0_c_float, 8.0_c_float]
    camera%target = [0.0_c_float, 0.5_c_float, 0.0_c_float]

    ! Hauptbild mit own: Der Sammler legt eigene Felder an.
    call collect_viewports(painter, 4.0_c_float / 3.0_c_float, shown, 1.0_c_float, own=.true.)
    call check("Hauptbild sammelt eigene Felder", associated(shown%batches) .and. associated(shown%transforms))
    ! Bild der Szene allein: eigener Puffer, keine eigene Marke.
    call collect_viewports(painter, 4.0_c_float / 3.0_c_float, temp, 1.0_c_float)
    call check("Bild der Szene allein sammelt", associated(temp%batches))
    ! Die Marke steht noch: Der besitzende Aufrufer gibt die Kopien frei, und sie sind danach weg.
    call release_owned_scene(shown)
    call check("Besitzender Aufrufer gibt die Kopien frei", .not. associated(shown%batches) .and. &
                                                           .not. associated(shown%transforms))

    ! Der nächste Schritt ohne Bild der Szene allein sammelt neu (own genannt, falsch): Die vorige Kopie geht dabei
    ! zurück, die neue gehört dem Sammler. `release_owned_scene` lässt fremde Zeiger stehen.
    call collect_viewports(painter, 4.0_c_float / 3.0_c_float, shown, 1.0_c_float, own=.true.)
    call collect_viewports(painter, 4.0_c_float / 3.0_c_float, temp, 1.0_c_float)
    call collect_viewports(painter, 4.0_c_float / 3.0_c_float, shown, 1.0_c_float, own=.false.)
    borrowed => shown%batches
    borrowed_transforms => shown%transforms
    call check("Neue Zusammenstellung sammelt", associated(borrowed) .and. associated(borrowed_transforms))
    call release_owned_scene(shown)
    call check("Ohne Besitz bleiben die Zeiger des Sammlers stehen", associated(shown%batches, borrowed) .and. &
                                                                  associated(shown%transforms, borrowed_transforms))

    call engine_stop()
    if (failures > 0) then
        print '(a, i0, a)', "scene_ownership_check: ", failures, " Prüfungen gescheitert"
        error stop 1
    end if
    print '(a)', "scene_ownership_check: alle Prüfungen bestanden"

contains

    subroutine check(what, condition)
        character(len=*), intent(in) :: what
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER ", what
        end if
    end subroutine check

end program scene_ownership_check
