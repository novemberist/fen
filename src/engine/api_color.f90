! Skript-API für die kreative Farbe des Hauptbilds; Weltleeren und F5 behalten die Lichtkonfiguration.
! Der Zwei-Look-Weg (color_lut, remove_color_lut, set_color_luts) ist der innere Weg der Umgebung
! (scripts/environments.fnl): Sie lädt den Look je `.environment` und schickt beim Überblenden Gewicht = Fortschritt.
! Den Spielstand der Umgebung trägt environment-capture/restore.
module api_color
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: lens_dirt, only: lens_dirt_mask, dirt_strength_valid
    use :: project, only: asset_path
    use :: engine_world, only: lights, color_lut_files, gpu_device, shared_text
    implicit none
    private
    public :: api_set_white_balance, api_set_color_basic, api_set_color_lgg
    public :: api_set_palette_dither
    public :: api_set_exposure_compensation
    public :: api_color_lut, api_remove_color_lut, api_set_color_luts
    public :: api_set_film_grain, api_set_chromatic_aberration
    public :: api_set_lens_dirt, api_lens_dirt_path, api_lens_dirt_strength
contains
    integer(c_int) function api_color_lut(path) result(handle)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: error
        handle = int(color_lut_files%load(gpu_device,asset_path(path),error),c_int)
        if (len(error) > 0) print '(4a)', 'Farblook ', path, ': ', error
    end function

    subroutine api_remove_color_lut(lut)
        integer(c_int), intent(in) :: lut
        call color_lut_files%remove(int(lut))
    end subroutine

    function api_set_color_luts(first, second, weight, strength) result(ok)
        integer(c_int), intent(in) :: first, second
        real(c_float), intent(in) :: weight, strength
        logical(c_bool) :: ok
        integer :: handles(2), i, j
        ok = .false.; handles = [int(first),int(second)]
        if (.not. all(ieee_is_finite([weight,strength]))) return
        if (min(weight,strength) < 0 .or. max(weight,strength) > 1) return
        ! Erst beide neuen Referenzen halten, erst dann den alten Stand freigeben.
        do i = 1,2
            if (handles(i) == -1) cycle
            if (color_lut_files%retain(handles(i))) cycle
            do j = 1,i-1
                if (handles(j) /= -1) call color_lut_files%drop(handles(j))
            end do
            return
        end do
        do i = 1,2
            call color_lut_files%drop(lights%color%lut_handles(i))
        end do
        lights%color%lut_handles = handles
        lights%color%lut_strength = strength
        ok = lights%color%set_lut_weight(weight)
    end function

    logical(c_bool) function api_set_palette_dither(matrix, strength, world) result(ok)
        integer(c_int), intent(in) :: matrix
        real(c_float), intent(in) :: strength
        logical(c_bool), intent(in) :: world
        ok = .false.
        if (all(matrix /= [0,4,8])) return
        if (.not. ieee_is_finite(strength)) return
        if (strength < 0 .or. strength > 1) return
        lights%color%dither_size = matrix
        lights%color%dither_strength = strength
        lights%color%dither_world = world
        ok = .true.
    end function

    function api_set_white_balance(temperature, tint) result(ok)
        real(c_float), intent(in) :: temperature, tint
        logical(c_bool) :: ok
        ok = lights%color%set_white(temperature, tint)
    end function api_set_white_balance

    function api_set_color_basic(contrast, saturation) result(ok)
        real(c_float), intent(in) :: contrast, saturation
        logical(c_bool) :: ok
        ok = lights%color%set_basic(contrast, saturation)
    end function api_set_color_basic

    function api_set_color_lgg(lr, lg, lb, gr, gg, gb, rr, rg, rb) result(ok)
        real(c_float), intent(in) :: lr, lg, lb, gr, gg, gb, rr, rg, rb
        logical(c_bool) :: ok
        ok = lights%color%set_lgg([lr, lg, lb], [gr, gg, gb], [rr, rg, rb])
    end function api_set_color_lgg

    function api_set_exposure_compensation(ev) result(ok)
        real(c_float), intent(in) :: ev
        logical(c_bool) :: ok
        ok = lights%color%set_ev(ev)
    end function api_set_exposure_compensation

    function api_set_film_grain(strength, size, color) result(ok)
        real(c_float), intent(in) :: strength, size, color
        logical(c_bool) :: ok
        ok = lights%color%set_grain(strength, size, color)
    end function api_set_film_grain

    function api_set_chromatic_aberration(strength) result(ok)
        real(c_float), intent(in) :: strength
        logical(c_bool) :: ok
        ok = lights%color%set_aberration(strength)
    end function api_set_chromatic_aberration

    ! Linsendreck: Maske und Stärke atomar. Leerer Pfad gibt die Maske frei; derselbe Pfad lädt nicht neu (so lässt
    ! sich die Stärke billig ändern). Nicht endlich, außerhalb 0..2 oder eine ungültige Maske: false, alles bleibt.
    function api_set_lens_dirt(path, strength) result(ok)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: strength
        logical(c_bool) :: ok
        character(len=:), allocatable :: resolved, error
        ok = .false.
        if (.not. dirt_strength_valid(strength)) return
        if (len(path) == 0) then
            call lens_dirt_mask%clear(gpu_device)
        else
            resolved = asset_path(path)
            if (resolved /= lens_dirt_mask%current_path()) then
                call lens_dirt_mask%load(gpu_device, resolved, error)
                if (len(error) > 0) then
                    print '(4a)', 'Linsendreck ', path, ': ', error
                    return
                end if
            end if
        end if
        lights%lens_dirt = strength
        ok = .true.
    end function api_set_lens_dirt

    function api_lens_dirt_path() result(address)
        type(c_ptr) :: address
        address = shared_text(lens_dirt_mask%current_path())
    end function api_lens_dirt_path

    real(c_float) function api_lens_dirt_strength() result(strength)
        strength = lights%lens_dirt
    end function api_lens_dirt_strength
end module api_color
