! Hauptprogramm von Fen. Schicht F0: nur das Gerüst, das baut und sich meldet; Fenster, Skripte und Welt kommen mit
! den Schichten F1 bis F6 (Plan in fen-intern, Entwurf Neustart).
program fen
    implicit none
    character(len=*), parameter :: VERSION = "0.1.0"
    character(len=64) :: argument
    integer :: index

    do index = 1, command_argument_count()
        call get_command_argument(index, argument)
        select case (trim(argument))
        case ("--version")
            print '(a)', "fen " // VERSION
            stop
        case ("--help")
            print '(a)', "Aufruf: fen [--version] [--help]"
            stop
        case default
            print '(a)', "fen: unbekannte Option " // trim(argument)
            error stop 2
        end select
    end do
    print '(a)', "fen " // VERSION // ": Gerüst (Schicht F0)"
end program fen
