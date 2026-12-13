! Skript-API für Bewuchs und Kleinkram: Schichten anlegen und über den Boden verteilen (src/scene/scatter.f90).
module api_scatter
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use :: bodies, only: ray_hit
    use :: engine_world, only: greenery, MAX_MODELS, model_bounds, model_centers, model_high, model_low, model_files, physics, scatter_shown, &
        scene_entities, texture_files
    use :: project, only: asset_path
    use :: scatter, only: MAX_LAYERS, cell_seed_of, density_at, instance_matrix, noise
    use :: images, only: decode_file, decoded_image
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: api_scatter_set_part, api_scatter_remove_part
    public :: api_scatter_count, api_scatter_create, api_scatter_fill, api_scatter_remove, api_scatter_set_look, &
        api_scatter_set_mask, api_scatter_set_clumps, api_scatter_set_nature, &
        api_scatter_set_spread, api_scatter_set_band

    ! Kantenlänge der Zellen, in die eine Fläche geteilt wird; jede kommt für sich ins Bild oder nicht.
    real(c_float), parameter :: CELL = 8.0_c_float
    ! So viele Exemplare stehen höchstens in einer Zelle.
    integer, parameter :: CELL_LIMIT = 4096

contains

    function known(layer) result(ok)
        integer(c_int), intent(in) :: layer
        logical :: ok

        ok = layer >= 0 .and. layer < MAX_LAYERS
        if (ok) ok = greenery%layers(layer + 1)%used
    end function known

    function api_scatter_create(model_path, far) result(layer)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: far
        integer(c_int) :: layer

        integer :: model_index

        layer = -1
        model_index = model_files%index_of(asset_path(model_path), texture_files)
        if (model_index > MAX_MODELS) then
            print '(a, i0, a)', "scatter_create: zu viele verschiedene Modelle (höchstens ", MAX_MODELS, ")"
            return
        end if
        associate (loaded => model_files%loaded_model(model_index))
            model_bounds(model_index) = loaded%bound
            model_centers(:, model_index) = loaded%center
            model_low(:, model_index) = loaded%low
            model_high(:, model_index) = loaded%high
        end associate
        layer = int(greenery%create(model_index, far) - 1, c_int)
        if (layer < 0) print '(a, i0, a)', "scatter_create: höchstens ", MAX_LAYERS, " Schichten"
    end function api_scatter_create

    subroutine api_scatter_set_look(layer, min_scale, max_scale, max_slope_degrees, align)
        integer(c_int), intent(in) :: layer
        real(c_float), intent(in) :: min_scale, max_scale, max_slope_degrees
        logical(c_bool), intent(in) :: align

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        if (.not. known(layer)) return
        associate (l => greenery%layers(layer + 1))
            l%min_scale = max(min(min_scale, max_scale), 1.0e-3_c_float)
            l%max_scale = max(min_scale, max_scale, 1.0e-3_c_float)
            l%min_up = cos(min(max(max_slope_degrees, 0.0_c_float), 89.0_c_float) * RADIANS)
            l%align = logical(align)
        end associate
    end subroutine api_scatter_set_look

    function api_scatter_fill(layer, x0, z0, x1, z1, top, count, seed, ground) result(placed)
        integer(c_int), intent(in) :: layer, count, seed, ground
        real(c_float), intent(in) :: x0, z0, x1, z1, top
        integer(c_int) :: placed

        real(c_float), allocatable :: found(:, :, :)
        real(c_float) :: low(2), high(2), from(2), to(2), share, wanted, reach, x, z, size, thin
        type(ray_hit) :: hit
        integer :: columns, rows, i, j, k, n, kept, cell_seed, thin_seed, only

        placed = 0
        if (.not. known(layer) .or. count <= 0) return
        low = [min(x0, x1), min(z0, z1)]
        high = [max(x0, x1), max(z0, z1)]
        if (any(high - low < 1.0e-4_c_float)) return
        only = -1
        if (ground >= 0) only = scene_entities%resolve(int(ground))
        allocate (found(4, 4, CELL_LIMIT))
        associate (l => greenery%layers(layer + 1))
            reach = (model_bounds(l%model) + norm2(model_centers(:, l%model))) * l%max_scale
            columns = max(1, ceiling((high(1) - low(1)) / CELL))
            rows = max(1, ceiling((high(2) - low(2)) / CELL))
            do j = 1, rows
                do i = 1, columns
                    from = low + [real(i - 1, c_float), real(j - 1, c_float)] * CELL
                    to = min(from + CELL, high)
                    ! Mit Fenster nur die Zellen, deren Mitte darin liegt (an der Ober- und Unterkante halb offen, damit
                    ! zwei benachbarte Fenster keine Zelle doppelt nehmen). Alles Übrige rechnet wie ohne Fenster: Jede
                    ! Zelle wird dieselbe wie beim Verteilen über die ganze Fläche.
                    if (l%windowed) then
                        if (any(0.5_c_float * (from + to) < l%window(1:2)) .or. any(0.5_c_float * (from + to) >= l%window(3:4))) cycle
                    end if
                    ! Jede Zelle bekommt ihren Anteil nach Fläche; den Bruchteil entscheidet der Zufall der Zelle.
                    cell_seed = cell_seed_of(int(seed), i, j)
                    share = product(to - from) / product(high - low)
                    wanted = real(count, c_float) * share
                    n = int(wanted) + merge(1, 0, noise(cell_seed, 0) < wanted - real(int(wanted), c_float))
                    call limit_miss("Bewuchs je Verteilzelle", n - CELL_LIMIT, CELL_LIMIT)
                    n = min(n, CELL_LIMIT)
                    ! Die Folge fürs Ausdünnen hat einen eigenen Startwert (cell_seed + 7717 modulo 2**32).
                    thin_seed = cell_seed_of(int(seed), i, j, 7717)
                    kept = 0
                    do k = 1, n
                        x = from(1) + (to(1) - from(1)) * noise(cell_seed, 4 * k + 1)
                        z = from(2) + (to(2) - from(2)) * noise(cell_seed, 4 * k + 2)
                        ! Dichtekarte und Büschel: Je geringer die Dichte hier, desto eher entfällt das Exemplar.
                        thin = density_at(l, (x - low(1)) / (high(1) - low(1)), (z - low(2)) / (high(2) - low(2)), x, z)
                        ! Zum Rand der Fläche hin dünner, statt an einer geraden Kante zu enden.
                        if (l%feather > 0.0_c_float) thin = thin * min(1.0_c_float, &
                            min(x - low(1), high(1) - x, z - low(2), high(2) - z) / l%feather)
                        if (noise(thin_seed, k) >= thin) cycle
                        hit = scene_entities%raycast_bodies(physics, [x, top, z], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                                                            10000.0_c_float, -1, static_only=.true.)
                        if (hit%entity < 0 .or. hit%normal(2) < l%min_up .or. hit%normal(2) > l%max_up) cycle
                        if (only >= 0 .and. hit%entity /= only) cycle
                        if (hit%point(2) < l%low .or. hit%point(2) > l%high) cycle
                        size = l%min_scale + (l%max_scale - l%min_scale) * noise(cell_seed, 4 * k + 3)
                        kept = kept + 1
                        found(:, :, kept) = instance_matrix(hit%point, hit%normal, 6.2831853_c_float * noise(cell_seed, 4 * k + 4), &
                                                            size, l%align)
                    end do
                    if (kept > 0) call greenery%add_cell(layer + 1, found(:, :, :kept), reach, l%fill_group)
                    placed = placed + kept
                end do
            end do
        end associate
    end function api_scatter_fill

    ! Für das nächste Verteilen dieser Schicht: nur die Zellen, deren Mitte im Rechteck (x0, z0) bis (x1, z1) liegt,
    ! angelegt als Gruppe group. Liegt x1 nicht über x0, gilt wieder die ganze Fläche (Gruppe bleibt).
    subroutine api_scatter_set_part(layer, group, x0, z0, x1, z1)
        integer(c_int), intent(in) :: layer, group
        real(c_float), intent(in) :: x0, z0, x1, z1

        if (.not. known(layer)) return
        associate (l => greenery%layers(layer + 1))
            l%fill_group = int(group)
            l%windowed = x1 > x0 .and. z1 > z0
            l%window = [x0, z0, x1, z1]
        end associate
    end subroutine api_scatter_set_part

    ! Nimmt alle Zellen der Gruppe group aus der Schicht.
    subroutine api_scatter_remove_part(layer, group)
        integer(c_int), intent(in) :: layer, group

        if (known(layer)) call greenery%remove_group(layer + 1, int(group))
    end subroutine api_scatter_remove_part

    ! Dichtekarte für alles, was danach verteilt wird: die Helligkeit des Bildes, über die Fläche des nächsten
    ! scatter_fill gelegt (links im Bild ist x0, oben z0). Leerer Pfad: keine Karte.
    subroutine api_scatter_set_mask(layer, image_path)
        integer(c_int), intent(in) :: layer
        character(len=*), intent(in) :: image_path

        type(decoded_image) :: image
        integer :: column, row, first

        if (.not. known(layer)) return
        associate (l => greenery%layers(layer + 1))
            if (allocated(l%mask)) deallocate (l%mask)
            if (len_trim(image_path) == 0) return
            image = decode_file(asset_path(image_path))
            if (.not. image%valid()) return
            allocate (l%mask(image%width, image%height))
            do row = 1, image%height
                do column = 1, image%width
                    first = 4 * (column - 1)
                    ! Vorzeichenbehaftete Bytes; Mittel aus Rot, Grün und Blau.
                    l%mask(column, row) = real(sum(iand(int(image%rows(first + 1:first + 3, row)), 255)), c_float) / 765.0_c_float
                end do
            end do
            call image%release()
        end associate
    end subroutine api_scatter_set_mask

    subroutine api_scatter_set_clumps(layer, size, strength)
        integer(c_int), intent(in) :: layer
        real(c_float), intent(in) :: size, strength

        if (.not. known(layer)) return
        greenery%layers(layer + 1)%clump_size = max(size, 0.0_c_float)
        greenery%layers(layer + 1)%clump_strength = min(max(strength, 0.0_c_float), 1.0_c_float)
    end subroutine api_scatter_set_clumps

    ! Aussehen der Exemplare: variation lässt sie sich in Helligkeit und Farbton unterscheiden (0 gar nicht, 1
    ! stark), foot dunkelt ihren Fuß ab (0 gar nicht, 1 schwarz), foot_height nennt, bis in welche Höhe (für ein
    ! Exemplar der Größe 1).
    subroutine api_scatter_set_nature(layer, variation, foot, foot_height)
        integer(c_int), intent(in) :: layer
        real(c_float), intent(in) :: variation, foot, foot_height

        if (.not. known(layer)) return
        greenery%layers(layer + 1)%vary = min(max(variation, 0.0_c_float), 1.0_c_float)
        greenery%layers(layer + 1)%foot = min(max(foot, 0.0_c_float), 1.0_c_float)
        greenery%layers(layer + 1)%foot_height = max(foot_height, 0.01_c_float)
    end subroutine api_scatter_set_nature

    ! Verteilung, für alles, was danach verteilt wird: feather ist die Strecke, über die die Schicht zum Rand der
    ! Fläche hin ausdünnt (0: gerade Kante); shift_x und shift_z verschieben das Rauschen der Büschel, damit zwei
    ! Schichten ihre Flecken nicht an denselben Stellen haben.
    subroutine api_scatter_set_spread(layer, feather, shift_x, shift_z)
        integer(c_int), intent(in) :: layer
        real(c_float), intent(in) :: feather, shift_x, shift_z

        if (.not. known(layer)) return
        greenery%layers(layer + 1)%feather = max(feather, 0.0_c_float)
        greenery%layers(layer + 1)%clump_shift = [shift_x, shift_z]
    end subroutine api_scatter_set_spread

    ! Wo die Schicht wächst, für alles, was danach verteilt wird: nur zwischen den Höhen low und high der Welt, nur
    ! wo der Boden mindestens least_slope_degrees geneigt ist (0: auch auf ebenem).
    subroutine api_scatter_set_band(layer, low, high, least_slope_degrees)
        integer(c_int), intent(in) :: layer
        real(c_float), intent(in) :: low, high, least_slope_degrees

        if (.not. known(layer)) return
        greenery%layers(layer + 1)%low = low
        greenery%layers(layer + 1)%high = high
        greenery%layers(layer + 1)%max_up = cos(min(max(least_slope_degrees, 0.0_c_float), 89.0_c_float) &
                                                * atan(1.0_c_float) / 45.0_c_float)
    end subroutine api_scatter_set_band

    subroutine api_scatter_remove(layer)
        integer(c_int), intent(in) :: layer

        if (known(layer)) call greenery%remove(layer + 1)
    end subroutine api_scatter_remove

    function api_scatter_count(layer) result(count)
        integer(c_int), intent(in) :: layer
        integer(c_int) :: count

        count = int(scatter_shown, c_int)
        if (layer < 0) return
        count = 0
        if (known(layer)) count = int(greenery%layers(layer + 1)%stored, c_int)
    end function api_scatter_count

end module api_scatter
