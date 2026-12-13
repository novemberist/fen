! Farbvertrag v1: lineare Rec.709-Grundkorrekturen, danach LGG auf sRGB-Codewerten.
! Rechenkern ohne GPU; der kopierbare Zustand gehört zur Lichtkonfiguration des Hauptauftrags.
module color_grade
    use, intrinsic :: iso_c_binding, only: c_float, c_double
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: color_settings, white_matrix, color_hdr, color_sdr, srgb_encode, srgb_decode

    type :: color_settings
        real(c_float) :: temperature = 6500.0_c_float, tint = 0.0_c_float
        real(c_float) :: balance(3, 3) = reshape([1., 0., 0., 0., 1., 0., 0., 0., 1.], [3, 3])
        real(c_float) :: contrast = 1.0_c_float, saturation = 1.0_c_float
        real(c_float) :: lift(3) = 0.0_c_float, gamma(3) = 1.0_c_float, gain(3) = 1.0_c_float
        ! Kennungen besitzen hier keine Referenz; api_color verwaltet die gewählten Endpunkte.
        integer :: lut_handles(2) = -1
        integer :: dither_size = 0
        logical :: dither_world = .false.
        real(c_float) :: dither_strength = 0
        real(c_float) :: lut_weight = 0, lut_strength = 0
        ! Späte Linseneffekte, unabhängig von active() für die Tonvariante.
        real(c_float) :: grain_strength = 0, grain_size = 1, grain_color = 0, aberration = 0
        ! Eigener einfacher EV-Wert.
        real(c_float) :: exposure_ev = 0.0_c_float
    contains
        procedure :: set_lut_weight
        procedure :: active
        procedure :: set_white
        procedure :: set_basic
        procedure :: set_lgg
        procedure :: set_ev
        procedure :: set_grain
        procedure :: set_aberration
        procedure :: clear
    end type color_settings
contains
    ! Schnitt: Die Umgebung schickt je Schritt das Gewicht des Übergangs; das Bild übernimmt es ohne Mischung.
    logical function set_lut_weight(self, weight) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: weight
        ok = .false.
        if (.not. ieee_is_finite(weight)) return
        if (weight < 0 .or. weight > 1) return
        self%lut_weight = weight
        ok = .true.
    end function

    pure logical function active(self)
        class(color_settings), intent(in) :: self
        active = self%temperature /= 6500.0_c_float .or. self%tint /= 0.0_c_float &
            .or. self%contrast /= 1.0_c_float .or. self%saturation /= 1.0_c_float &
            .or. any(self%lift /= 0.0_c_float) .or. any(self%gamma /= 1.0_c_float) &
            .or. any(self%gain /= 1.0_c_float) .or. self%exposure_ev /= 0.0_c_float
    end function active

    logical function set_white(self, temperature, tint) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: temperature, tint
        ok = .false.
        if (.not. all(ieee_is_finite([temperature, tint]))) return
        if (temperature < 2000 .or. temperature > 12000 .or. abs(tint) > 1) return
        self%balance = white_matrix(temperature, tint)
        self%temperature = temperature
        self%tint = tint
        ok = .true.
    end function set_white

    logical function set_basic(self, contrast, saturation) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: contrast, saturation
        ok = .false.
        if (.not. all(ieee_is_finite([contrast, saturation]))) return
        if (min(contrast, saturation) < 0 .or. max(contrast, saturation) > 2) return
        self%contrast = contrast
        self%saturation = saturation
        ok = .true.
    end function set_basic

    logical function set_lgg(self, lift, gamma, gain) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: lift(3), gamma(3), gain(3)
        ok = .false.
        if (.not. all(ieee_is_finite(lift))) return
        if (.not. all(ieee_is_finite(gamma))) return
        if (.not. all(ieee_is_finite(gain))) return
        if (any(abs(lift) > 1) .or. any(gamma < 0.1_c_float) .or. any(gamma > 4)) return
        if (any(gain < 0) .or. any(gain > 4)) return
        self%lift = lift
        self%gamma = gamma
        self%gain = gain
        ok = .true.
    end function set_lgg

    logical function set_ev(self, ev) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: ev
        ok = .false.
        if (.not. ieee_is_finite(ev)) return
        if (abs(ev) > 16) return
        self%exposure_ev = ev
        ok = .true.
    end function set_ev

    logical function set_grain(self, strength, size, color) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: strength, size, color
        ok = .false.
        if (.not. all(ieee_is_finite([strength, size, color]))) return
        if (strength < 0 .or. strength > 1 .or. size < 1 .or. size > 4 .or. color < 0 .or. color > 1) return
        self%grain_strength = strength
        self%grain_size = size
        self%grain_color = color
        ok = .true.
    end function set_grain

    logical function set_aberration(self, strength) result(ok)
        class(color_settings), intent(inout) :: self
        real(c_float), intent(in) :: strength
        ok = .false.
        if (.not. ieee_is_finite(strength)) return
        if (strength < 0 .or. strength > 1) return
        self%aberration = strength
        ok = .true.
    end function set_aberration

    subroutine clear(self)
        class(color_settings), intent(inout) :: self
        type(color_settings) :: neutral
        self%lut_handles = -1
        self%dither_size = 0; self%dither_world = .false.; self%dither_strength = 0
        self%lut_weight = 0; self%lut_strength = 0
        self%temperature = neutral%temperature
        self%tint = neutral%tint
        self%balance = neutral%balance
        self%contrast = neutral%contrast
        self%saturation = neutral%saturation
        self%lift = neutral%lift
        self%gamma = neutral%gamma
        self%gain = neutral%gain
        self%exposure_ev = neutral%exposure_ev
        self%grain_strength = 0
        self%grain_size = 1
        self%grain_color = 0
        self%aberration = 0
    end subroutine clear

    ! Planckort-Polynom v1 (xy), relativ zu seinem 6500-K-Punkt in CIE-1960-uv an D65 verankert.
    ! Tönung verschiebt v um 0,005*tint. Bradford korrigiert angenommenes Quellweiß nach D65.
    pure function planck_uv(temperature) result(uv)
        real(c_double), intent(in) :: temperature
        real(c_double) :: uv(2), x, y, t
        t = temperature
        if (t <= 4000) then
            x = -0.2661239e9_c_double/t**3 - 0.2343580e6_c_double/t**2 + 0.8776956e3_c_double/t + 0.179910_c_double
        else
            x = -3.0258469e9_c_double/t**3 + 2.1070379e6_c_double/t**2 + 0.2226347e3_c_double/t + 0.240390_c_double
        end if
        if (t <= 2222) then
            y = -1.1063814_c_double*x**3 - 1.34811020_c_double*x**2 + 2.18555832_c_double*x - 0.20219683_c_double
        else if (t <= 4000) then
            y = -0.9549476_c_double*x**3 - 1.37418593_c_double*x**2 + 2.09137015_c_double*x - 0.16748867_c_double
        else
            y = 3.0817580_c_double*x**3 - 5.87338670_c_double*x**2 + 3.75112997_c_double*x - 0.37001483_c_double
        end if
        uv = [4*x, 6*y] / (-2*x + 12*y + 3)
    end function planck_uv

    pure function white_matrix(temperature, tint) result(matrix)
        real(c_float), intent(in) :: temperature, tint
        real(c_float) :: matrix(3, 3)
        real(c_double), parameter :: rgb_xyz(3, 3) = reshape([ &
            .4123907993_c_double, .2126390059_c_double, .0193308187_c_double, &
            .3575843394_c_double, .7151686788_c_double, .1191947798_c_double, &
            .1804807884_c_double, .0721923154_c_double, .9505321522_c_double], [3, 3])
        real(c_double), parameter :: bradford(3, 3) = transpose(reshape([ &
            .8951_c_double, .2664_c_double, -.1614_c_double, &
            -.7502_c_double, 1.7135_c_double, .0367_c_double, &
            .0389_c_double, -.0685_c_double, 1.0296_c_double], [3, 3]))
        real(c_double) :: uv(2), d65(3), source(3), ratio(3), diagonal(3, 3), x, y, divisor
        integer :: i
        matrix = reshape([1., 0., 0., 0., 1., 0., 0., 0., 1.], [3, 3])
        if (temperature == 6500 .and. tint == 0) return
        x = .3127_c_double
        y = .3290_c_double
        d65 = [x/y, 1.0_c_double, (1-x-y)/y]
        uv = planck_uv(real(temperature, c_double)) - planck_uv(6500.0_c_double) &
            + [4*x, 6*y]/(-2*x+12*y+3)
        uv(2) = uv(2) + .005_c_double * real(tint, c_double)
        divisor = 2*uv(1) - 8*uv(2) + 4
        x = 3*uv(1)/divisor
        y = 2*uv(2)/divisor
        source = [x/y, 1.0_c_double, (1-x-y)/y]
        ratio = matmul(bradford, d65)/matmul(bradford, source)
        diagonal = 0
        do i = 1, 3
            diagonal(i, i) = ratio(i)
        end do
        matrix = real(matmul(inverse(rgb_xyz), matmul(inverse(bradford), &
            matmul(diagonal, matmul(bradford, rgb_xyz)))), c_float)
    end function white_matrix

    pure function inverse(a) result(b)
        real(c_double), intent(in) :: a(3, 3)
        real(c_double) :: b(3, 3), determinant
        b(1, :) = [a(2,2)*a(3,3)-a(2,3)*a(3,2), a(1,3)*a(3,2)-a(1,2)*a(3,3), &
                   a(1,2)*a(2,3)-a(1,3)*a(2,2)]
        b(2, :) = [a(2,3)*a(3,1)-a(2,1)*a(3,3), a(1,1)*a(3,3)-a(1,3)*a(3,1), &
                   a(1,3)*a(2,1)-a(1,1)*a(2,3)]
        b(3, :) = [a(2,1)*a(3,2)-a(2,2)*a(3,1), a(1,2)*a(3,1)-a(1,1)*a(3,2), &
                   a(1,1)*a(2,2)-a(1,2)*a(2,1)]
        determinant = sum(a(1, :)*b(:, 1))
        b = b / determinant
    end function inverse

    pure function color_hdr(color, settings) result(graded)
        real(c_float), intent(in) :: color(3)
        type(color_settings), intent(in) :: settings
        real(c_float) :: graded(3), luma
        graded = matmul(settings%balance, color)
        if (settings%contrast /= 1.0_c_float) then
            graded = .18_c_float * 2.0_c_float**min(log(65504.0_c_float/.18_c_float)/log(2.0_c_float), &
                settings%contrast*log(max(graded, 1e-6_c_float)/.18_c_float)/log(2.0_c_float))
        end if
        luma = sum(graded*[.2126_c_float, .7152_c_float, .0722_c_float])
        if (settings%saturation /= 1.0_c_float) graded = luma + settings%saturation*(graded-luma)
        graded = min(max(graded, 0.0_c_float), 65504.0_c_float)
    end function color_hdr

    elemental real(c_float) function srgb_encode(linear) result(code)
        real(c_float), intent(in) :: linear
        if (linear <= .0031308_c_float) then
            code = 12.92_c_float*linear
        else
            code = 1.055_c_float*linear**(1.0_c_float/2.4_c_float)-.055_c_float
        end if
    end function srgb_encode

    elemental real(c_float) function srgb_decode(code) result(linear)
        real(c_float), intent(in) :: code
        if (code <= .04045_c_float) then
            linear = code/12.92_c_float
        else
            linear = ((code+.055_c_float)/1.055_c_float)**2.4_c_float
        end if
    end function srgb_decode

    pure function color_sdr(color, settings) result(graded)
        real(c_float), intent(in) :: color(3)
        type(color_settings), intent(in) :: settings
        real(c_float) :: graded(3), code(3)
        code = srgb_encode(min(max(color, 0.0_c_float), 1.0_c_float))
        code = max((code+settings%lift*(1-code))*settings%gain, 0.0_c_float)**(1/settings%gamma)
        graded = srgb_decode(min(code, 1.0_c_float))
    end function color_sdr
end module color_grade
