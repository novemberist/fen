! Indirektes Licht vorberechnen: füllt die Messpunkte eines Gitters in derselben Form wie relight_probes in
! light_field.f90 (je Messpunkt das Licht aus sechs Richtungen entlang der Achsen, ohne das direkte Licht von Sonne und
! Lampen am Messpunkt selbst), aber mit Strahlen gegen die echten Dreiecke (ray_scene.f90) statt gegen Voxel und mit
! echten Folgestrahlen statt des Lichts der vorigen Runde.
! Je Messpunkt gehen paths Pfade in feste Richtungen über die Kugel. Trifft ein Pfad nichts, sieht er den Himmel;
! trifft er eine Fläche, sieht er ihr Eigenleuchten und ihre Farbe im Licht der Sonne und der Lampen (je ein
! Schattenstrahl) und in dem, was ein Folgestrahl in eine um die Normale verteilte Richtung sieht, bis zu SEGMENTS
! Flächen weit. Die Farbe einer Fläche kommt aus ihrem Bild an der getroffenen Stelle; wo ein ausgestanztes Material
! dort nicht deckt, geht der Strahl hindurch.
! Nichts ist zufällig: Alle Richtungen folgen aus den Nummern von Messpunkt, Pfad und Abschnitt. Dieselbe Szene
! ergibt dasselbe Licht, gleich wie die Messpunkte auf Threads verteilt werden. Reine Rechnung ohne Grafik.
module light_bake
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: light_field, only: ray_rotation, sky_light, sky_radiance, relight_lamp, lamp_direction
    use :: probe_depth, only: DEPTH_TEXELS, DEPTH_VALUES, depth_add, depth_directions, depth_finish, depth_reach
    use :: ray_scene, only: traced_scene
    use :: reflection_probes, only: cube_direction
    implicit none
    private

    public :: bake_probes, bake_texels, bake_cube_row, fill_buried, bake_world, bake_surface, bake_image, lamp_set

    ! So viele Flächen weit folgt ein Pfad dem Licht (die erste getroffene und zwei Rückwürfe dahinter).
    integer, parameter, public :: SEGMENTS = 3
    ! Durch so viele nicht deckende Stellen ausgestanzter Flächen geht ein Strahl höchstens; danach gilt die nächste
    ! als deckend.
    integer, parameter :: MAX_HOLES = 32
    ! Zellen des Gitters, in das die Lampen sortiert sind, je Seite höchstens.
    integer, parameter :: LAMP_CELLS = 64
    ! Was näher als so an einer Lampe steht, hält ihr Licht nicht auf: ihr eigenes Gehäuse (die leuchtende Kugel, in
    ! deren Mitte das Punktlicht sitzt, der Schirm). Im Bild scheinen Lampen ohnehin durch alles, was sie umgibt.
    real(c_float), parameter, public :: LAMP_CLEARANCE = 0.35_c_float
    real(c_float), parameter :: FAR = 1.0e30_c_float
    real(c_float), parameter :: FULL_TURN = 6.2831853_c_float
    ! Goldener Winkel: Punkte auf einer Spirale um die Kugel liegen damit gleichmäßig.
    real(c_float), parameter :: GOLDEN_ANGLE = 2.39996323_c_float
    real(c_float), parameter :: AXES(3, 6) = reshape([1.0, 0.0, 0.0, -1.0, 0.0, 0.0, 0.0, 1.0, 0.0, &
                                                       0.0, -1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, -1.0], [3, 6])

    ! Das Material hinter einer Marke der Dreiecke: Farbe und Deckkraft (mal dem Bild, wenn es eines hat),
    ! Eigenleuchten (in den Einheiten des Szenen-Shaders, der es ohne Licht zur Farbe zählt), die Nummer des Bilds in
    ! bake_world%images (0: keines) und die Schwelle zum Ausstanzen (0: die Fläche deckt überall).
    type :: bake_surface
        real(c_float) :: color(3) = 1.0_c_float
        real(c_float) :: opacity = 1.0_c_float
        real(c_float) :: emissive(3) = 0.0_c_float
        integer :: image = 0
        real(c_float) :: cutoff = 0.0_c_float
    end type bake_surface

    ! Ein Bild im Hauptspeicher: rot, grün, blau (linear) und Deckkraft je Bildpunkt (Kanal, Spalte, Zeile; die
    ! oberste Zeile zuerst). Gelesen wird der nächste Bildpunkt, das Bild wiederholt sich in beide Richtungen.
    type :: bake_image
        real(c_float), allocatable :: texels(:, :, :)
    end type bake_image

    ! Punktlichter und Strahler, wie light_cells.f90 sie führt (cone: Kosinus des inneren und äußeren Kegelwinkels,
    ! äußerer 0 oder weniger: Punktlicht), in ein Gitter über dem Boden sortiert: je Zelle die Lampen, deren
    ! Reichweite sie berührt.
    type :: lamp_set
        integer :: count = 0
        real(c_float), allocatable :: position(:, :), color(:, :), range(:), direction(:, :), cone(:, :)
        ! Kennzeichen je Lampe wie in light_cells (Bit 1 Einfallswinkel aus, Bit 2 Abfallkurve smooth, Bit 8 Röhre).
        real(c_float), allocatable :: flags(:)
        ! Röhrenlicht: das Ende der Strecke (der Anfang ist position) und ob die Lampe eine ist.
        real(c_float), allocatable :: tube_end(:, :)
        logical, allocatable :: tube(:)
        real(c_float) :: corner(2) = 0.0_c_float
        real(c_float) :: cell = 1.0_c_float
        integer :: cells(2) = 0
        integer, allocatable :: first(:), listed(:)
    contains
        procedure :: set => set_lamps
    end type lamp_set

    ! Alles, was ein Pfad außer den Dreiecken braucht.
    type :: bake_world
        type(sky_light) :: sky
        type(bake_surface), allocatable :: surfaces(:)
        type(bake_image), allocatable :: images(:)
        type(lamp_set) :: lamps
        ! Ob es ausgestanzte Flächen gibt: Dann fragen auch Schattenstrahlen nach der getroffenen Stelle.
        logical :: cutouts = .false.
    end type bake_world

contains

    ! Übernimmt die ersten count Lampen und sortiert sie ins Gitter. flags sind ihre Kennzeichen wie in light_cells
    ! (Bit 1 Einfallswinkel aus, Bit 2 Abfallkurve smooth, Bit 8 Röhre); ohne Angabe sind alle Kennzeichen aus. tube
    ! und tube_end nennen die Röhren: Das Ende der Strecke je Lampe, der Anfang ist position.
    subroutine set_lamps(self, position, color, range, direction, cone, count, flags, tube, tube_end)
        class(lamp_set), intent(inout) :: self
        real(c_float), intent(in) :: position(:, :), color(:, :), range(:), direction(:, :), cone(:, :)
        integer, intent(in) :: count
        real(c_float), intent(in), optional :: flags(:)
        logical, intent(in), optional :: tube(:)
        real(c_float), intent(in), optional :: tube_end(:, :)

        real(c_float) :: low(2), high(2), start(2), finish(2)
        integer, allocatable :: filled(:)
        integer :: lamp, from(2), to(2), x, z, cell, round

        self%count = count
        self%position = position(:, :count)
        self%color = color(:, :count)
        self%range = range(:count)
        self%direction = direction(:, :count)
        self%cone = cone(:, :count)
        if (present(flags)) then
            self%flags = flags(:count)
        else
            if (allocated(self%flags)) deallocate (self%flags)
            allocate (self%flags(count))
            self%flags = 0.0_c_float
        end if
        if (allocated(self%tube)) deallocate (self%tube)
        if (allocated(self%tube_end)) deallocate (self%tube_end)
        allocate (self%tube(count), self%tube_end(3, count))
        self%tube = .false.
        self%tube_end = 0.0_c_float
        if (present(tube) .and. present(tube_end)) then
            self%tube = tube(:count)
            self%tube_end = tube_end(:, :count)
        end if
        self%cells = 0
        if (count == 0) return
        low = huge(1.0_c_float)
        high = -huge(1.0_c_float)
        do lamp = 1, count
            start(1) = position(1, lamp)
            start(2) = position(3, lamp)
            finish = start
            if (self%tube(lamp)) then
                finish(1) = self%tube_end(1, lamp)
                finish(2) = self%tube_end(3, lamp)
            end if
            low = min(low, min(start, finish) - range(lamp))
            high = max(high, max(start, finish) + range(lamp))
        end do
        self%corner = low
        self%cell = max(maxval(high - low) / real(LAMP_CELLS, c_float), 1.0_c_float)
        self%cells = max(1, ceiling((high - low) / self%cell))
        allocate (filled(product(self%cells)))
        if (allocated(self%first)) deallocate (self%first)
        allocate (self%first(product(self%cells) + 1))
        ! Erst zählen, dann eintragen.
        do round = 1, 2
            filled = 0
            do lamp = 1, count
                start(1) = position(1, lamp)
                start(2) = position(3, lamp)
                finish = start
                if (self%tube(lamp)) then
                    finish(1) = self%tube_end(1, lamp)
                    finish(2) = self%tube_end(3, lamp)
                end if
                from = max(1, min(self%cells, floor((min(start, finish) - range(lamp) - low) / self%cell) + 1))
                to = max(1, min(self%cells, floor((max(start, finish) + range(lamp) - low) / self%cell) + 1))
                do z = from(2), to(2)
                    do x = from(1), to(1)
                        cell = x + self%cells(1) * (z - 1)
                        if (round == 2) self%listed(self%first(cell) + filled(cell)) = lamp
                        filled(cell) = filled(cell) + 1
                    end do
                end do
            end do
            if (round == 1) then
                self%first(1) = 1
                do cell = 1, size(filled)
                    self%first(cell + 1) = self%first(cell) + filled(cell)
                end do
                if (allocated(self%listed)) deallocate (self%listed)
                allocate (self%listed(self%first(size(filled) + 1) - 1))
            end if
        end do
    end subroutine set_lamps

    ! Rechnet die Messpunkte list (Nummern im Gitter, x am schnellsten, ab 1) eines Gitters mit counts Messpunkten
    ! je Achse ab origin im Abstand spacing. world hält je Marke der Dreiecke von scene ein Material, dazu Himmel,
    ! Sonne und Lampen. light (Farbe, Richtung +x -x +y -y +z -z, Stelle in list) bekommt das Licht; buried meldet
    ! je Stelle, ob der Messpunkt steckt (die nächste Fläche um ihn ist eine Rückseite: unter dem Boden, in einem
    ! Körper, außerhalb eines Baus mit nur Innenseiten). Sein Licht ist dann ohne Wert; fill_buried ersetzt es.
    ! Mit depth (Werte, Texel, Stelle in list) dazu das Tiefenfeld aus den ersten Treffern derselben Pfade (probe_depth.f90);
    ! das Licht bleibt dabei dasselbe.
    ! Jeder Messpunkt für sich: Verschiedene Bereiche von list dürfen gleichzeitig laufen.
    pure subroutine bake_probes(scene, world, origin, spacing, counts, list, paths, light, buried, depth)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: origin(3), spacing(3)
        integer, intent(in) :: counts(3), list(:), paths
        real(c_float), intent(out) :: light(:, :, :)
        logical, intent(out) :: buried(:)
        real(c_float), intent(out), optional :: depth(:, :, :)

        real(c_float), allocatable :: lobes(:, :), weights(:), totals(:, :)
        real(c_float) :: reach, seen
        real(c_float) :: place(3), rotation(3, 3), direction(3), height, radius, around, gathered(3, 6), radiance(3)
        real(c_float) :: nearest_front, nearest_behind, first_distance, weight
        integer :: entry, probe, i, j, k, path, face
        logical :: first_hit, first_back

        if (present(depth)) then
            allocate (lobes(3, DEPTH_TEXELS), weights(DEPTH_TEXELS), totals(DEPTH_VALUES, DEPTH_TEXELS))
            call depth_directions(lobes)
            reach = depth_reach(spacing)
        end if
        do entry = 1, size(list)
            probe = list(entry) - 1
            i = modulo(probe, counts(1)) + 1
            j = modulo(probe / counts(1), counts(2)) + 1
            k = probe / (counts(1) * counts(2)) + 1
            place = origin + spacing * real([i, j, k] - 1, c_float)
            rotation = ray_rotation(list(entry), 0)
            if (present(depth)) then
                weights = 0.0_c_float
                totals = 0.0_c_float
            end if
            gathered = 0.0_c_float
            nearest_front = huge(1.0_c_float)
            nearest_behind = huge(1.0_c_float)
            do path = 1, paths
                height = 1.0_c_float - 2.0_c_float * (real(path, c_float) - 0.5_c_float) / real(paths, c_float)
                radius = sqrt(max(1.0_c_float - height * height, 0.0_c_float))
                around = GOLDEN_ANGLE * real(path, c_float)
                direction = matmul(rotation, [radius * cos(around), height, radius * sin(around)])
                call follow(scene, world, place, direction, list(entry), path, radiance, first_hit, first_distance, first_back)
                if (first_hit .and. first_back) nearest_behind = min(nearest_behind, first_distance)
                if (first_hit .and. .not. first_back) nearest_front = min(nearest_front, first_distance)
                do face = 1, 6
                    weight = dot_product(direction, AXES(:, face))
                    if (weight > 0.0_c_float) gathered(:, face) = gathered(:, face) + radiance * weight
                end do
                if (present(depth)) then
                    seen = reach
                    if (first_hit) seen = min(first_distance, reach)
                    call depth_add(lobes, direction, seen, weights, totals)
                end if
            end do
            ! Gleichmäßig über die Kugel verteilte Richtungen: Der Mittelwert mit dem Kosinus zur Achse, mal vier,
            ! ist das Licht, das eine Fläche mit dieser Normale erreicht (in den Einheiten des Szenen-Shaders).
            light(:, :, entry) = gathered * (4.0_c_float / real(max(paths, 1), c_float))
            buried(entry) = nearest_behind < nearest_front
            if (present(depth)) call depth_finish(weights, totals, reach, depth(:, :, entry))
        end do
    end subroutine bake_probes

    ! Rechnet das Licht an Stellen auf Flächen, für Lichtkarten: positions und normals (3, Anzahl) nennen Ort und
    ! Normale, numbers je Stelle eine feste Nummer (aus ihr folgen die Richtungen ihrer Pfade). direct bekommt das
    ! Licht der Sonne mit ihrem Schatten und, mit lamp_light, das der Lampen; indirect den Himmel und alles, was
    ! andere Flächen zurückwerfen oder selbst leuchten, als Mittel über paths Pfade in um die Normale verteilte
    ! Richtungen. Beides in den Einheiten des Szenen-Shaders: mal der Farbe der Fläche ist es, was sie zeigt.
    ! lost meldet Stellen, von denen aus mehr als die Hälfte der Pfade zuerst eine Rückseite trifft: Sie stecken in
    ! oder hinter anderer Geometrie, und ihr Licht ist ohne Wert.
    ! Jede Stelle für sich: Verschiedene Bereiche dürfen gleichzeitig laufen.
    pure subroutine bake_texels(scene, world, positions, normals, numbers, paths, lamp_direct, direct, indirect, lost)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: positions(:, :), normals(:, :)
        integer, intent(in) :: numbers(:), paths
        logical, intent(in) :: lamp_direct
        real(c_float), intent(out) :: direct(:, :), indirect(:, :)
        logical, intent(out) :: lost(:)

        real(c_float) :: from(3), normal(3), radiance(3), total(3), weight, distance
        integer :: entry, path, behind
        logical :: hit, back

        do entry = 1, size(numbers)
            normal = normals(:, entry)
            from = positions(:, entry) + normal * 1.0e-3_c_float
            direct(:, entry) = 0.0_c_float
            weight = dot_product(normal, world%sky%sun_direction)
            if (weight > 0.0_c_float .and. any(world%sky%sun_color > 0.0_c_float)) then
                if (.not. shadowed(scene, world, from, world%sky%sun_direction, FAR)) direct(:, entry) = world%sky%sun_color * weight
            end if
            if (lamp_direct .and. world%lamps%count > 0) direct(:, entry) = direct(:, entry) + lamp_light(scene, world, from, normal)
            total = 0.0_c_float
            behind = 0
            do path = 1, paths
                ! Abschnitt 0: die Richtungen von der Stelle selbst; follow nimmt für seine Folgestrahlen 1 bis SEGMENTS.
                call follow(scene, world, from, scattered(normal, numbers(entry), path, 0), numbers(entry), path, radiance, hit, &
                            distance, back)
                total = total + radiance
                if (hit .and. back) behind = behind + 1
            end do
            indirect(:, entry) = total / real(max(paths, 1), c_float)
            lost(entry) = 2 * behind > paths
        end do
    end subroutine bake_texels

    ! Reflexionsproben: Eine Zeile der Würfelfläche face mit Kante edge, gesehen vom Mittelpunkt center. row (edge Bildpunkte) bekommt
    ! je Bildpunkt, was ein Strahl durch seine Mitte trifft: Himmel oder Eigenleuchten plus Farbe mal Sonne, Lampen und
    ! dem Mittel aus paths Pfaden um die Normale, deren Richtungen nur von number und Pfad abhängen. So rauscht die
    ! Fläche nicht von Bildpunkt zu Bildpunkt. Was eine Rückseite trifft, steckt in einem Körper und bleibt schwarz.
    pure subroutine bake_cube_row(scene, world, center, number, paths, edge, face, line, row)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: center(3)
        integer, intent(in) :: number, paths, edge, face, line
        real(c_float), intent(out) :: row(:, :)

        real(c_float) :: direction(3), u, v, reach, normal(3), color(3), from(3), arriving(3), total(3), radiance(3), weight, distance
        integer :: column, path, tag
        logical :: struck, behind, hit, back

        v = 2.0_c_float * (real(line, c_float) - 0.5_c_float) / real(edge, c_float) - 1.0_c_float
        do column = 1, edge
            u = 2.0_c_float * (real(column, c_float) - 0.5_c_float) / real(edge, c_float) - 1.0_c_float
            direction = cube_direction(face, u, v)
            direction = direction / norm2(direction)
            call strike(scene, world, center, direction, struck, reach, normal, tag, behind, color)
            if (.not. struck) then
                row(:, column) = sky_radiance(world%sky, direction)
                cycle
            end if
            if (behind) then
                row(:, column) = 0.0_c_float
                cycle
            end if
            from = center + direction * reach + normal * (1.0e-3_c_float + 1.0e-4_c_float * reach)
            arriving = 0.0_c_float
            weight = dot_product(normal, world%sky%sun_direction)
            if (weight > 0.0_c_float .and. any(world%sky%sun_color > 0.0_c_float)) then
                if (.not. shadowed(scene, world, from, world%sky%sun_direction, FAR)) arriving = world%sky%sun_color * weight
            end if
            if (world%lamps%count > 0) arriving = arriving + lamp_light(scene, world, from, normal)
            total = 0.0_c_float
            do path = 1, paths
                call follow(scene, world, from, scattered(normal, number, path, 0), number, path, radiance, hit, distance, back)
                total = total + radiance
            end do
            row(:, column) = world%surfaces(tag)%emissive + color * (arriving + total / real(max(paths, 1), c_float))
        end do
    end subroutine bake_cube_row

    ! Was ein Pfad von origin in Richtung direction sieht. hit, distance und back beschreiben seinen ersten Treffer.
    pure subroutine follow(scene, world, origin, direction, probe, path, radiance, hit, distance, back)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: origin(3), direction(3)
        integer, intent(in) :: probe, path
        real(c_float), intent(out) :: radiance(3), distance
        logical, intent(out) :: hit, back

        real(c_float) :: from(3), along(3), reach, normal(3), share(3), color(3), weight
        integer :: segment, tag
        logical :: struck, behind

        radiance = 0.0_c_float
        hit = .false.
        back = .false.
        distance = 0.0_c_float
        share = 1.0_c_float
        from = origin
        along = direction
        do segment = 1, SEGMENTS
            call strike(scene, world, from, along, struck, reach, normal, tag, behind, color)
            if (segment == 1) then
                hit = struck
                distance = reach
                back = behind
            end if
            if (.not. struck) then
                radiance = radiance + share * sky_radiance(world%sky, along)
                return
            end if
            radiance = radiance + share * world%surfaces(tag)%emissive
            ! Ein Stück vor die Fläche: Der nächste Strahl soll sie nicht selbst treffen.
            from = from + along * reach + normal * (1.0e-3_c_float + 1.0e-4_c_float * reach)
            weight = dot_product(normal, world%sky%sun_direction)
            if (weight > 0.0_c_float .and. any(world%sky%sun_color > 0.0_c_float)) then
                if (.not. shadowed(scene, world, from, world%sky%sun_direction, FAR)) then
                    radiance = radiance + share * color * world%sky%sun_color * weight
                end if
            end if
            if (world%lamps%count > 0) radiance = radiance + share * color * lamp_light(scene, world, from, normal)
            share = share * color
            along = scattered(normal, probe, path, segment)
        end do
    end subroutine follow

    ! Der nächste deckende Treffer eines Strahls: wie closest, aber durch die Stellen ausgestanzter Flächen, die nicht
    ! decken, geht er hindurch. tag ist die Marke des getroffenen Dreiecks, color die Farbe der Fläche an der Stelle.
    pure subroutine strike(scene, world, origin, direction, hit, distance, normal, tag, back, color)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: origin(3), direction(3)
        logical, intent(out) :: hit, back
        real(c_float), intent(out) :: distance, normal(3), color(3)
        integer, intent(out) :: tag

        real(c_float) :: from(3), passed, reach, texel(4), step
        integer :: hole, triangle

        from = origin
        passed = 0.0_c_float
        color = 1.0_c_float
        tag = 0
        distance = 0.0_c_float
        do hole = 0, MAX_HOLES
            call scene%closest(from, direction, FAR, hit, reach, normal, triangle, back)
            if (.not. hit) return
            tag = scene%tag(triangle)
            associate (surface => world%surfaces(tag))
                texel = 1.0_c_float
                if (surface%image > 0) texel = texel_at(world%images(surface%image), scene%uv_at(triangle, from, direction))
                if (surface%cutoff <= 0.0_c_float .or. texel(4) * surface%opacity >= surface%cutoff .or. hole == MAX_HOLES) then
                    distance = passed + reach
                    color = surface%color * texel(1:3)
                    return
                end if
            end associate
            ! Hinter der Fläche weiter.
            step = reach + 1.0e-3_c_float + 1.0e-4_c_float * reach
            from = from + direction * step
            passed = passed + step
        end do
    end subroutine strike

    ! Ob zwischen origin und limit in Richtung direction etwas Deckendes steht.
    pure function shadowed(scene, world, origin, direction, limit) result(blocked)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: origin(3), direction(3), limit
        logical :: blocked

        real(c_float) :: distance, normal(3), color(3)
        integer :: tag
        logical :: back

        if (.not. world%cutouts) then
            blocked = scene%occluded(origin, direction, limit)
        else
            call strike(scene, world, origin, direction, blocked, distance, normal, tag, back, color)
            if (blocked) blocked = distance <= limit
        end if
    end function shadowed

    ! Das Licht aller Lampen, das an der Stelle at auf eine Fläche mit der Normale normal fällt: Farbe mal Abnahme
    ! mal Kosinus, wie lamp_light in shaders/lamps.glsl (Abnahme mit dem Quadrat der Entfernung, zur Reichweite hin
    ! weich auf null, mit Kennzeichen stattdessen 1 - 3s² + 2s³ ohne Kosinus; Strahler voll im inneren Kegel, zum
    ! äußeren hin auf null), je Lampe mit einem Schattenstrahl, der LAMP_CLEARANCE vor ihr endet.
    pure function lamp_light(scene, world, at, normal) result(arriving)
        type(traced_scene), intent(in) :: scene
        type(bake_world), intent(in) :: world
        real(c_float), intent(in) :: at(3), normal(3)
        real(c_float) :: arriving(3)

        real(c_float) :: to_light(3), toward(3), squared, range, length, packed(4, 4), contribution(3)
        integer :: spot(2), cell, entry, lamp

        arriving = 0.0_c_float
        associate (lamps => world%lamps)
            spot = floor((at([1, 3]) - lamps%corner) / lamps%cell) + 1
            if (any(spot < 1) .or. any(spot > lamps%cells)) return
            cell = spot(1) + lamps%cells(1) * (spot(2) - 1)
            do entry = lamps%first(cell), lamps%first(cell + 1) - 1
                lamp = lamps%listed(entry)
                range = lamps%range(lamp)
                packed(:, 1) = [lamps%position(:, lamp), range]
                packed(:, 2) = [lamps%color(:, lamp), lamps%cone(1, lamp)]
                packed(:, 3) = [lamps%direction(:, lamp), lamps%cone(2, lamp)]
                packed(1, 4) = lamps%flags(lamp)
                ! Röhre: Das Ende der Strecke steht in den freien Plätzen; lamp_direction rechnet damit.
                packed(2, 4) = 0.0_c_float
                packed(3, 4) = 0.0_c_float
                packed(4, 4) = 0.0_c_float
                if (lamps%tube(lamp)) then
                    packed(2, 4) = lamps%tube_end(1, lamp)
                    packed(3, 4) = lamps%tube_end(2, lamp)
                    packed(4, 4) = lamps%tube_end(3, lamp)
                end if
                call lamp_direction(packed, at, to_light, squared)
                if (squared >= range * range .or. squared < 1.0e-12_c_float) cycle
                length = sqrt(squared)
                toward = to_light / length
                contribution = relight_lamp(packed, toward, squared, normal)
                if (.not. any(contribution > 0.0_c_float)) cycle
                if (shadowed(scene, world, at, toward, length - LAMP_CLEARANCE)) cycle
                arriving = arriving + contribution
            end do
        end associate
    end function lamp_light

    ! Der Bildpunkt an der Texturkoordinate uv: (0, 0) ist links oben, das Bild wiederholt sich.
    pure function texel_at(image, uv) result(texel)
        type(bake_image), intent(in) :: image
        real(c_float), intent(in) :: uv(2)
        real(c_float) :: texel(4)

        integer :: column, row

        column = min(int(modulo(uv(1), 1.0_c_float) * real(size(image%texels, 2), c_float)), size(image%texels, 2) - 1) + 1
        row = min(int(modulo(uv(2), 1.0_c_float) * real(size(image%texels, 3), c_float)), size(image%texels, 3) - 1) + 1
        texel = image%texels(:, column, row)
    end function texel_at

    ! Eine Richtung um normal, mit dem Kosinus zur Normale verteilt: Die Summe gleich gewichteter Folgestrahlen ist
    ! dann das Licht, das die Fläche erreicht. Die beiden Zahlen dahinter stammen aus einer Folge, die das Quadrat
    ! gleichmäßig füllt, je Messpunkt und Abschnitt verschoben.
    pure function scattered(normal, probe, path, segment) result(direction)
        real(c_float), intent(in) :: normal(3)
        integer, intent(in) :: probe, path, segment
        real(c_float) :: direction(3)

        real(real64), parameter :: STEP(2) = [0.7548776662466927_real64, 0.5698402909980532_real64]
        real(real64), parameter :: PER_PROBE(2) = [0.3819660112501051_real64, 0.2360679774997897_real64]
        real(real64), parameter :: PER_SEGMENT(2) = [0.4142135623730951_real64, 0.7320508075688772_real64]
        real(c_float) :: spot(2), height, radius, length

        spot = real(modulo(0.5_real64 + STEP * real(path, real64) + PER_PROBE * real(probe, real64) &
                           + PER_SEGMENT * real(segment, real64), 1.0_real64), c_float)
        height = 1.0_c_float - 2.0_c_float * spot(1)
        radius = sqrt(max(1.0_c_float - height * height, 0.0_c_float))
        direction = normal + [radius * cos(FULL_TURN * spot(2)), height, radius * sin(FULL_TURN * spot(2))]
        length = norm2(direction)
        if (length < 1.0e-4_c_float) then
            direction = normal
        else
            direction = direction / length
        end if
    end function scattered

    ! Steckende Messpunkte übernehmen den Mittelwert ihrer freien Nachbarn, in Runden nach innen; wer danach noch keinen
    ! freien Nachbarn hatte, bleibt dunkel. light: Farbe, Richtung, Gitter x, y, z.
    pure subroutine fill_buried(light, buried)
        real(c_float), intent(inout) :: light(:, :, :, :, :)
        logical, intent(in) :: buried(:, :, :)

        integer, parameter :: STEPS(3, 6) = reshape([1, 0, 0, -1, 0, 0, 0, 1, 0, 0, -1, 0, 0, 0, 1, 0, 0, -1], [3, 6])
        logical, allocatable :: valid(:, :, :), next_valid(:, :, :)
        real(c_float) :: total(3, 6)
        integer :: counts(3), round, x, y, z, face, side(3), neighbours
        logical :: changed

        counts = shape(buried)
        valid = .not. buried
        do z = 1, counts(3)
            do y = 1, counts(2)
                do x = 1, counts(1)
                    if (buried(x, y, z)) light(:, :, x, y, z) = 0.0_c_float
                end do
            end do
        end do
        do round = 1, maxval(counts)
            next_valid = valid
            changed = .false.
            do z = 1, counts(3)
                do y = 1, counts(2)
                    do x = 1, counts(1)
                        if (valid(x, y, z)) cycle
                        total = 0.0_c_float
                        neighbours = 0
                        do face = 1, 6
                            side = [x, y, z] + STEPS(:, face)
                            if (any(side < 1) .or. any(side > counts)) cycle
                            if (.not. valid(side(1), side(2), side(3))) cycle
                            total = total + light(:, :, side(1), side(2), side(3))
                            neighbours = neighbours + 1
                        end do
                        if (neighbours == 0) cycle
                        light(:, :, x, y, z) = total / real(neighbours, c_float)
                        next_valid(x, y, z) = .true.
                        changed = .true.
                    end do
                end do
            end do
            valid = next_valid
            if (.not. changed) exit
        end do
    end subroutine fill_buried

end module light_bake
