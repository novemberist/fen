! Area: render
! Modultest für multisampling ohne Gerät: zulässige Zahlen und die Abweisung von Angaben, die der Durchgang einer
! Bühne nicht kann (begin_msaa_pass mit view ließe keep, stencil und load_color sonst still fallen).
program multisampling_check
    use :: multisampling, only: multisampling_allowed, stage_pass_refusal
    implicit none

    integer :: failures

    failures = 0
    call check("1, 2 und 4 sind zulässig", multisampling_allowed(1) .and. multisampling_allowed(2) .and. &
               multisampling_allowed(4))
    call check("3 und 8 nicht", .not. multisampling_allowed(3) .and. .not. multisampling_allowed(8))
    call check("Bühne ohne Angaben: nichts abgewiesen", len(stage_pass_refusal(.false., .false., .false.)) == 0)
    call check("keep abgewiesen", stage_pass_refusal(.true., .false., .false.) == " keep")
    call check("stencil abgewiesen", stage_pass_refusal(.false., .true., .false.) == " stencil")
    call check("load_color abgewiesen", stage_pass_refusal(.false., .false., .true.) == " load_color")
    call check("alle drei genannt", stage_pass_refusal(.true., .true., .true.) == " keep stencil load_color")

    if (failures > 0) then
        print '(a, i0, a)', "multisampling_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "multisampling_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check
end program multisampling_check
