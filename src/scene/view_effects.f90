! Wirkung auf den Blick: Übergänge gehören den festen Schritten, nicht dem Zeichnen oder einem Foto.
module view_effects
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: view_effect_state, view_border_settings, view_radius, vignette_weight, distorted_uv

    ! Kopierbare Spielerwirkung ohne Uhr oder GPU-Besitz. Radius 1 liegt an den Bildecken.
    type :: view_border_settings
        real(c_float) :: strength = 0.0_c_float, inner = 0.5_c_float, outer = 1.0_c_float
        real(c_float) :: color(3) = 0.0_c_float
        real(c_float) :: distortion = 0.0_c_float
    contains
        procedure :: set_vignette
        procedure :: set_distortion
    end type view_border_settings

    type :: view_effect_state
        real(c_float) :: blur = 0.0_c_float, blur_from = 0.0_c_float, blur_goal = 0.0_c_float
        real(real64) :: blur_elapsed = 0.0_real64
        real(c_float) :: blur_seconds = 0.0_c_float
        real(c_float) :: afterimage = 0.0_c_float, afterimage_from = 0.0_c_float
        real(real64) :: afterimage_elapsed = 0.0_real64
        real(c_float) :: afterimage_seconds = 0.0_c_float
        integer(int64) :: stamp = 0_int64
        type(view_border_settings) :: border
    contains
        procedure :: set_blur
        procedure :: hold
        procedure :: advance
        procedure :: clear
    end type view_effect_state
contains
    logical function set_vignette(self, strength, inner, outer, red, green, blue) result(ok)
        class(view_border_settings), intent(inout) :: self
        real(c_float), intent(in) :: strength, inner, outer, red, green, blue

        ok = .false.
        if (.not. all(ieee_is_finite([strength, inner, outer, red, green, blue]))) return
        if (strength < 0 .or. strength > 1 .or. inner < 0 .or. outer <= inner .or. outer > 2) return
        if (any([red, green, blue] < 0) .or. any([red, green, blue] > 1)) return
        self%strength = strength
        self%inner = inner
        self%outer = outer
        self%color = [red, green, blue]
        ok = .true.
    end function set_vignette

    logical function set_distortion(self, amount) result(ok)
        class(view_border_settings), intent(inout) :: self
        real(c_float), intent(in) :: amount

        ok = .false.
        if (.not. ieee_is_finite(amount)) return
        if (amount < -0.25_c_float .or. amount > 0.25_c_float) return
        self%distortion = amount
        ok = .true.
    end function set_distortion

    pure function view_radius(uv, aspect) result(radius)
        real(c_float), intent(in) :: uv(2), aspect
        real(c_float) :: radius
        radius = sqrt(sum(((uv-0.5_c_float)*[aspect, 1.0_c_float])**2)) &
            / (0.5_c_float*sqrt(aspect**2+1.0_c_float))
    end function view_radius

    pure function vignette_weight(uv, aspect, border) result(weight)
        real(c_float), intent(in) :: uv(2), aspect
        type(view_border_settings), intent(in) :: border
        real(c_float) :: weight, t
        t = min(max((view_radius(uv,aspect)-border%inner)/(border%outer-border%inner), &
            0.0_c_float), 1.0_c_float)
        weight = border%strength*t*t*(3.0_c_float-2.0_c_float*t)
    end function vignette_weight

    pure function distorted_uv(uv, aspect, amount) result(source)
        real(c_float), intent(in) :: uv(2), aspect, amount
        real(c_float) :: source(2)
        source = uv
        if (amount /= 0) source = 0.5_c_float+(uv-0.5_c_float)*(1+amount*view_radius(uv,aspect)**2)
    end function distorted_uv

    subroutine set_blur(self, strength, seconds)
        class(view_effect_state), intent(inout) :: self
        real(c_float), intent(in) :: strength, seconds

        if (.not. ieee_is_finite(strength) .or. .not. ieee_is_finite(seconds)) return
        self%blur_from = self%blur
        self%blur_goal = min(max(strength, 0.0_c_float), 1.0_c_float)
        self%blur_elapsed = 0.0_c_float
        self%blur_seconds = min(max(seconds, 0.0_c_float), 3600.0_c_float)
        if (self%blur_seconds == 0.0_c_float) self%blur = self%blur_goal
    end subroutine set_blur

    subroutine hold(self, strength, seconds)
        class(view_effect_state), intent(inout) :: self
        real(c_float), intent(in) :: strength, seconds

        if (.not. ieee_is_finite(strength) .or. .not. ieee_is_finite(seconds)) return
        self%stamp = modulo(self%stamp, huge(self%stamp) - 1_int64) + 1_int64
        self%afterimage_from = min(max(strength, 0.0_c_float), 1.0_c_float)
        self%afterimage_seconds = min(max(seconds, 0.0_c_float), 3600.0_c_float)
        self%afterimage_elapsed = 0.0_c_float
        self%afterimage = self%afterimage_from
        if (self%afterimage_seconds == 0.0_c_float) self%afterimage = 0.0_c_float
    end subroutine hold

    subroutine advance(self, dt)
        class(view_effect_state), intent(inout) :: self
        real(c_float), intent(in) :: dt

        if (self%blur /= self%blur_goal .and. self%blur_seconds > 0.0_c_float) then
            self%blur_elapsed = min(self%blur_elapsed + real(dt, real64), real(self%blur_seconds, real64))
            self%blur = self%blur_from + (self%blur_goal - self%blur_from) * self%blur_elapsed / self%blur_seconds
            if (self%blur_elapsed >= self%blur_seconds) self%blur = self%blur_goal
        end if
        if (self%afterimage > 0.0_c_float) then
            self%afterimage_elapsed = min(self%afterimage_elapsed + real(dt, real64), real(self%afterimage_seconds, real64))
            self%afterimage = self%afterimage_from * (1.0_c_float - self%afterimage_elapsed / self%afterimage_seconds)
        end if
    end subroutine advance

    subroutine clear(self)
        class(view_effect_state), intent(inout) :: self

        self%border = view_border_settings()
        call self%set_blur(0.0_c_float, 0.0_c_float)
        call self%hold(0.0_c_float, 0.0_c_float)
    end subroutine clear
end module view_effects
