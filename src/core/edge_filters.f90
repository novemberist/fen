! Kantenfilter des fertigen Bildes: Nummern und Namen für Skript und project.game.
!
! Die eine Stelle, an der die Namen stehen (Vorbild diffuse_models.f90). Vorgabe ist SMAA 1x; FXAA bleibt mit
! edge_filter = fxaa in project.game. Die Nebenansicht glättet immer mit FXAA, solange ein Filter gewählt ist.
module edge_filters
    implicit none
    private

    public :: edge_filter_code, edge_filter_name

    integer, parameter, public :: EDGE_OFF = 0, EDGE_FXAA = 1, EDGE_SMAA = 2
    integer, parameter, public :: EDGE_DEFAULT = EDGE_SMAA

contains

    ! Nummer zu einem Namen (off, fxaa, smaa; Groß- und Kleinschreibung zählen), -1 für Unbekanntes.
    pure function edge_filter_code(name) result(code)
        character(len=*), intent(in) :: name
        integer :: code

        select case (trim(adjustl(name)))
        case ("off")
            code = EDGE_OFF
        case ("fxaa")
            code = EDGE_FXAA
        case ("smaa")
            code = EDGE_SMAA
        case default
            code = -1
        end select
    end function edge_filter_code

    pure function edge_filter_name(code) result(name)
        integer, intent(in) :: code
        character(len=:), allocatable :: name

        select case (code)
        case (EDGE_OFF)
            name = "off"
        case (EDGE_FXAA)
            name = "fxaa"
        case (EDGE_SMAA)
            name = "smaa"
        case default
            name = ""
        end select
    end function edge_filter_name

end module edge_filters
