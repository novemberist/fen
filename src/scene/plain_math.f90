! Skalare Mathematikaufrufe ohne Vektorvarianten. gfortran 16 ruft in vektorisierten Schleifen (release, -O3) die
! libmvec-Fassungen von sin, cos, exp und pow auf, deren Ergebnisse sich in den letzten Bits von der skalaren libm
! unterscheiden, und zwar je nach Lage in der Schleife (Vektorkörper oder Rest). Wo ein Ergebnis über den Bau eines
! Netzes entscheidet (Pflanzen), laufen die Aufrufe hier hindurch: Die Funktionen werden nicht eingebettet, die Schleife
! bleibt skalar, und debug wie release rechnen mit derselben libm-Funktion.
module plain_math
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private
    public :: sin_s,cos_s,exp_s,pow_s
contains
    real(c_float) function sin_s(x) result(y)
        !GCC$ ATTRIBUTES noinline :: sin_s
        real(c_float), intent(in) :: x
        y=sin(x)
    end function
    real(c_float) function cos_s(x) result(y)
        !GCC$ ATTRIBUTES noinline :: cos_s
        real(c_float), intent(in) :: x
        y=cos(x)
    end function
    real(c_float) function exp_s(x) result(y)
        !GCC$ ATTRIBUTES noinline :: exp_s
        real(c_float), intent(in) :: x
        y=exp(x)
    end function
    real(c_float) function pow_s(x,e) result(y)
        !GCC$ ATTRIBUTES noinline :: pow_s
        real(c_float), intent(in) :: x,e
        y=x**e
    end function
end module
