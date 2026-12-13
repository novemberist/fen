! Area: core
! Modultest für platform.property_text („Über den Editor“): vorhandene, fehlende und mehrzeilige Eigenschaften einer
! SDL-Eigenschaftsmenge. Eine fehlende Eigenschaft fragt SDL vorher (SDL_HasProperty) und liefert sonst den
! Vorgabezeiger zurück; ein freigegebenes Temporär als Vorgabe ergäbe heap-use-after-free unter ASAN. Läuft ohne
! Fenster und Gerät.
program gpu_property_check
    use :: platform, only: property_text, gpu_description
    use :: sdl3_properties, only: sdl_properties_id, sdl_create_properties, sdl_destroy_properties, &
        sdl_set_string_property
    use :: sdl3_stdinc, only: f_c_str
    use, intrinsic :: iso_c_binding, only: c_bool
    implicit none

    integer(sdl_properties_id) :: properties
    logical(c_bool) :: ok
    integer :: failures, i

    failures = 0
    properties = sdl_create_properties()
    call check("Eigenschaftsmenge angelegt", properties /= 0)
    ok = sdl_set_string_property(properties, f_c_str("probe.name"), f_c_str("Probe GPU"))
    ok = sdl_set_string_property(properties, f_c_str("probe.lines"), &
                                 f_c_str("Mesa 1.2" // achar(10) // "Zeile 2" // achar(10)))
    call check("vorhandene Eigenschaft", property_text(properties, "probe.name") == "Probe GPU")
    ! Mehrmals hintereinander: Ein freigegebener Vorgabezeiger fiele hier unter ASAN auf.
    do i = 1, 3
        call check("fehlende Eigenschaft ist leer", len(property_text(properties, "probe.missing")) == 0)
    end do
    call check("mehrzeilige Angabe in einer Zeile", property_text(properties, "probe.lines") == "Mesa 1.2 Zeile 2")
    call check("ohne Gerät keine Grafikkarte", len(gpu_description(1)) == 0 .and. len(gpu_description(3)) == 0)
    call check("unbekannte Nummer leer", len(gpu_description(9)) == 0)
    call sdl_destroy_properties(properties)

    if (failures == 0) then
        print '(a)', "gpu_property_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "gpu_property_check: ", failures, " Fehler"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            print '(2a)', "FEHLER: ", label
            failures = failures + 1
        end if
    end subroutine check

end program gpu_property_check
