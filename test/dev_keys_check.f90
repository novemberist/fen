! Area: core
! project.game `dev-keys` — Regeln der Angabe (project%dev_key_rule) und die Frage, ob F1, F2 und F7 bis F11 bei
! gegebenen Umschaltern der Engine gehören (platform%dev_key_owned). Ohne Angabe wirkt jede Kombination; `off`
! schaltet die Entwicklertasten aus, `none` verlangt genau keine Umschalter, eine Kombination wie ctrl+shift genau
! diese. Geprüft werden auch Trennzeichen, Groß- und Kleinschreibung, deutsche Namen und ungültige Angaben.
program dev_keys_check
    use :: project, only: dev_key_rule, DEV_KEYS_ANY, DEV_KEYS_OFF, DEV_KEYS_INVALID
    use :: platform, only: dev_key_owned
    use :: sdl3_keycode, only: SDL_KMOD_ALT, SDL_KMOD_CTRL, SDL_KMOD_GUI, SDL_KMOD_LCTRL, SDL_KMOD_SHIFT
    implicit none

    integer :: failures

    failures = 0
    call check_rule('on', DEV_KEYS_ANY)
    call check_rule('yes', DEV_KEYS_ANY)
    call check_rule('1', DEV_KEYS_ANY)
    call check_rule('off', DEV_KEYS_OFF)
    call check_rule('no', DEV_KEYS_OFF)
    call check_rule('0', DEV_KEYS_OFF)
    call check_rule('none', 0)
    call check_rule('plain', 0)
    call check_rule('ctrl', 1)
    call check_rule('ctrl+shift', 3)
    call check_rule('shift-ctrl', 3)
    call check_rule('CTRL+ALT', 5)
    call check_rule('strg+umschalt', 3)
    call check_rule('gui', 8)
    call check_rule('super', 8)
    call check_rule('ctrl+shift+alt+gui', 15)
    call check_rule('', DEV_KEYS_INVALID)
    call check_rule('viel', DEV_KEYS_INVALID)
    call check_rule('ctrl+', DEV_KEYS_INVALID)
    call check_rule('ctrl++shift', DEV_KEYS_INVALID)
    call check_rule('hyper', DEV_KEYS_INVALID)
    ! dev_key_owned: -2 jede Kombination, -1 nie, sonst genau die Umschalter (SDL-Maske der linken Seite genügt).
    call check_owned(DEV_KEYS_ANY, 0, .true.)
    call check_owned(DEV_KEYS_ANY, int(SDL_KMOD_CTRL), .true.)
    call check_owned(DEV_KEYS_OFF, 0, .false.)
    call check_owned(DEV_KEYS_OFF, int(SDL_KMOD_CTRL + SDL_KMOD_SHIFT), .false.)
    call check_owned(0, 0, .true.)
    call check_owned(0, int(SDL_KMOD_SHIFT), .false.)
    call check_owned(0, int(SDL_KMOD_CTRL), .false.)
    call check_owned(1, int(SDL_KMOD_LCTRL), .true.)
    call check_owned(1, int(SDL_KMOD_CTRL + SDL_KMOD_GUI), .false.)
    call check_owned(1, int(SDL_KMOD_CTRL + SDL_KMOD_SHIFT), .false.)
    call check_owned(1, 0, .false.)
    call check_owned(3, int(SDL_KMOD_SHIFT + SDL_KMOD_CTRL), .true.)
    call check_owned(3, int(SDL_KMOD_SHIFT), .false.)
    call check_owned(15, int(SDL_KMOD_CTRL + SDL_KMOD_SHIFT + SDL_KMOD_ALT + SDL_KMOD_GUI), .true.)
    call check_owned(15, int(SDL_KMOD_CTRL + SDL_KMOD_SHIFT + SDL_KMOD_ALT), .false.)

    if (failures > 0) then
        print '(a,i0,a)', 'dev_keys_check: ', failures, ' Fehler'
        stop 1
    end if
    print '(a)', 'dev_keys_check: alle Prüfungen bestanden'
contains
    subroutine check_rule(text, expected)
        character(len=*), intent(in) :: text
        integer, intent(in) :: expected
        integer :: actual

        actual = dev_key_rule(text)
        if (actual /= expected) then
            print '(2a,i0,a,i0)', 'dev_keys_check: dev-keys "', trim(text) // '" ergab ', actual, ', erwartet ', expected
            failures = failures + 1
        end if
    end subroutine

    subroutine check_owned(rule, mods, expected)
        integer, intent(in) :: rule, mods
        logical, intent(in) :: expected
        logical :: actual

        actual = dev_key_owned(rule, mods)
        if (actual .neqv. expected) then
            print '(2(a,i0),a,l1)', 'dev_keys_check: Regel ', rule, ' bei Umschaltern ', mods, ' ergab ', actual
            failures = failures + 1
        end if
    end subroutine
end program dev_keys_check
