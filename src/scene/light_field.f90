! Indirektes Licht zur Laufzeit: Die feste Geometrie liegt als grobes Gitter von Voxeln vor (belegt, Normale, Farbe,
! Sonnensicht), und von den Messpunkten eines Gitters aus werden Strahlen hindurchgeschickt. Trifft ein Strahl nichts,
! sieht er den Himmel; trifft er eine Fläche, sieht er deren Farbe im Licht der Sonne (aus der Sonnensicht des Voxels,
! light_sun.f90) und im Licht, das der nächste Messpunkt aus der vorigen Runde dort meldet. So entstehen über die Zeit
! mehrere Rückwürfe.
! Je Messpunkt entsteht das Licht aus sechs Richtungen entlang der Achsen, in derselben Form wie das vorberechnete.
! Die Strahlen verfolgt die Grafikkarte (light_compute); hier liegen das Gitter, die gemeinsamen Teile der Rechnung und
! relight_probes als Orakel der Modultests, ohne Grafik.
module light_field
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t, c_int64_t
    use :: atmosphere_light, only: SKY_SAMPLES, supply_radiance
    implicit none
    private

    public :: relight_lamp, pick_lamps, lamp_direction
    public :: voxel_field, sky_light, relight_probes, sky_radiance, ray_rotation, ray_rotation_at
    public :: triangle_face, lattice_steps, pack_surface, stamp_state, DIRTY_BOXES

    ! Strahlen je Messpunkt und Runde, gleichmäßig über die Kugel verteilt.
    integer, parameter, public :: RAYS_PER_PROBE = 32
    ! Sätze fester Strahlrichtungen je Messpunkt; gemittelt wird über alle.
    integer, parameter, public :: RAY_SETS = 4
    ! So viele Voxel weit sucht ein Strahl; was dahinter liegt, gilt als Himmel.
    integer, parameter :: MAX_STEPS = 96
    integer(c_int8_t), parameter, public :: EMPTY = 0_c_int8_t, ONE_SIDED = 1_c_int8_t, TWO_SIDED = 2_c_int8_t
    ! Sonnensicht der Rückseite eines zweiseitigen Voxels in Stufen 0 bis BACK_SUN_STEPS (die Karte liest sie aus der
    ! Art des Voxels, die als Byte mit Vorzeichen nur bis 127 reicht: 2 + Stufe).
    integer, parameter, public :: BACK_SUN_STEPS = 125
    ! Gespeicherte Sonnensicht 0 (um 128 verschoben wie die Farbe).
    integer(c_int8_t), parameter :: NO_SUN = int(-128, c_int8_t)
    ! So viele Quader geänderter Voxel merkt sich ein Feld: ein Rücken hinterlässt zwei Streifen, Eintragen
    ! erweitert sie; reichen sie nicht, wächst der nächste (nur mehr Byte, nie ein falsches Bild).
    integer, parameter :: DIRTY_BOXES = 4
    ! Ab so vielen Voxeln im Überlapp kopiert shift auf mehreren Kernen; die Messung mit --threads 1 gegen mehr steht
    ! aus.
    integer(c_int64_t), parameter :: SHIFT_PARALLEL_VOXELS = 262144_c_int64_t

    ! Stelle einer Abtastung, an der ein budgetierter Lauf weitergeht (vorgestempelte Streifen): Dreieck ab 1,
    ! Zeile i und Spalte j. 0 steht für „von vorn“; triangle > Zahl der Dreiecke heißt „fertig“.
    type, public :: stamp_state
        integer :: triangle = 0
        integer :: i = 0
        integer :: j = 0
    end type stamp_state

    ! Voxel der festen Geometrie. kind: leer, mit einer Vorderseite (wer sie zuerst von hinten trifft, steckt unter
    ! dem Boden, in einem Körper oder außerhalb) oder mit zweien (dünne Wand, deren beide Seiten in einem Voxel liegen).
    type :: voxel_field
        logical :: ready = .false.
        integer :: counts(3) = 0
        real(c_float) :: origin(3) = 0.0_c_float      ! untere Ecke des ersten Voxels
        real(c_float) :: size = 1.0_c_float           ! Kantenlänge eines Voxels
        integer(c_int8_t), allocatable :: kind(:, :, :)
        integer(c_int8_t), allocatable :: normal(:, :, :, :)    ! mal 127
        integer(c_int8_t), allocatable :: color(:, :, :, :)     ! 0 bis 255, um 128 verschoben abgelegt
        ! Sonnensicht der Flächen, die zur Normale des Voxels zeigen: Mittel über die Stellen, an denen stamp sie
        ! einträgt, von Kosinus zur Sonne mal frei zur Sonne (gegen die Dreiecke, light_sun.f90), 0 bis 255, um 128
        ! verschoben. Gerechnet für die Sonnenrichtung des letzten Durchgangs; ein neues Voxel beginnt mit 0.
        integer(c_int8_t), allocatable :: sun(:, :, :)
        ! Ob sun schon einen ganzen Satz trägt: Bis der erste Durchgang über einem neuen Gitter fertig ist, nimmt das
        ! Licht die Sonne mit einem Schattenstrahl durch die Voxel statt aus sun.
        ! Der Aufrufer setzt es, wenn er einen vollständigen Satz übernommen hat; init und ein Rücken ohne Überlapp
        ! setzen es zurück.
        logical :: sun_ready = .false.
        ! Wie oft ein Voxel eingetragen wurde (je Abtastpunkt eines Dreiecks einmal, bis 127): remove_triangles zählt
        ! herunter, bei 0 ist es wieder leer. So bleibt eine Wand, die zwei Körper teilen, bis beide fort sind.
        integer(c_int8_t), allocatable :: refs(:, :, :)
        ! Die erste Fläche eines Voxels, die der in normal/color eingetragenen Gegenrichtung zeigt (nur bei TWO_SIDED).
        ! Sie ist der Randfall: Ein Voxel, in dem zwei gegenläufige Flächen liegen (dünne Wand, Platte auf dem Boden),
        ! merkt sie sich; alle anderen Voxel kosten dafür nichts. Gesucht wird sie über eine kleine Tabelle nach
        ! Voxelnummer (offene Kette je Hash-Eimer), nicht über ein Feld je Voxel: Bei 16 Mio. Voxeln wären eigene
        ! Felder für die Gegenfläche 7 Byte je Voxel, auch wenn fast keines sie braucht.
        ! Je Platz: opposite_key die Voxelnummer (0: frei), opposite_refs wie oft die Gegenfläche eingetragen wurde,
        ! opposite_normal und opposite_color ihre Normale und Farbe. take nimmt sie mit heraus: Ist die erste Fläche
        ! ganz fort, tritt sie an deren Stelle; ist sie selbst ganz fort, wird das Voxel wieder einseitig.
        integer(c_int32_t), allocatable :: opposite_key(:)
        integer(c_int8_t), allocatable :: opposite_refs(:)
        integer(c_int8_t), allocatable :: opposite_normal(:, :)
        integer(c_int8_t), allocatable :: opposite_color(:, :)
        ! Sonnensicht der Gegenflächen (Rückseite des Voxels) in Stufen 0 bis BACK_SUN_STEPS.
        integer(c_int8_t), allocatable :: opposite_sun(:)
        integer, allocatable :: opposite_head(:)       ! erster Platz je Eimer
        integer, allocatable :: opposite_next(:)       ! nächster Platz der Kette oder der freien Liste
        integer :: opposite_slots = 0                  ! angelegte Plätze (Zweierpotenz, zugleich Zahl der Eimer)
        integer :: opposite_free = 0                   ! erster freier Platz (0: keiner)
        integer :: filled = 0
        ! Die Quader der Voxel, die sich seit dem letzten clean geändert haben (dirty_count 0: keiner). Wer eine Kopie
        ! der Voxel hält, etwa auf der Grafikkarte, bringt nur sie nach: ein Rücken hinterlässt die zwei neuen
        ! Streifen, nicht das ganze Gitter.
        integer :: dirty_count = 0
        integer :: dirty_low(3, DIRTY_BOXES) = 1
        integer :: dirty_high(3, DIRTY_BOXES) = 0
    contains
        procedure :: init
        procedure :: add_triangles
        procedure :: remove_triangles
        procedure :: shift
        procedure :: trace
        procedure :: trace_light
        procedure :: clean
        procedure :: mark_all_dirty
        procedure :: reset_contents
        procedure :: set_counts_box
        procedure :: copy_block_from
        procedure :: opposite_at
        procedure :: back_sun
        procedure :: set_surface_layer
        procedure :: set_surface_block
    end type voxel_field

    integer, parameter, public :: MAX_RELIGHT_LAMPS = 64

    ! Woher das Licht kommt: Sonne und Himmel wie im Szenen-Shader.
    type :: sky_light
        integer :: lamp_count = 0
        ! Je Lampe vier Vierer: Position/Reichweite, Farbe/innerer Kegel, Richtung/äußerer Kegel und die
        ! Kennzeichen (Bit 1 Einfallswinkel aus, Bit 2 Abfallkurve smooth; 0 keines davon) in der ersten Zahl.
        real(c_float) :: lamps(4, 4, MAX_RELIGHT_LAMPS) = 0.0_c_float
        real(c_float) :: sun_direction(3) = [0.0_c_float, 1.0_c_float, 0.0_c_float]    ! zum Licht, Länge 1
        real(c_float) :: sun_color(3) = 1.0_c_float
        logical :: atmosphere = .false.
        real(c_float) :: radiance(4,SKY_SAMPLES)=0
        logical :: sky = .false.
        real(c_float) :: zenith(3) = 0.0_c_float
        real(c_float) :: horizon(3) = 0.0_c_float
        real(c_float) :: ground(3) = 0.0_c_float
        ! Ohne Himmel: gleichmäßiges Licht aus allen Richtungen.
        real(c_float) :: ambient(3) = 0.0_c_float
    end type sky_light

contains

    ! Abstand² des Punkts p zur Strecke a-b (eine Strecke der Länge 0 wirkt wie der Punkt a).
    pure function segment_distance_squared(ax, ay, az, bx, by, bz, px, py, pz) result(d2)
        real(c_float), intent(in) :: ax, ay, az, bx, by, bz, px, py, pz
        real(c_float) :: d2, abx, aby, abz, length2, t, cx, cy, cz

        abx = bx - ax
        aby = by - ay
        abz = bz - az
        length2 = abx * abx + aby * aby + abz * abz
        t = 0.0_c_float
        if (length2 > 1.0e-12_c_float) then
            t = ((px - ax) * abx + (py - ay) * aby + (pz - az) * abz) / length2
            t = min(max(t, 0.0_c_float), 1.0_c_float)
        end if
        cx = ax + t * abx - px
        cy = ay + t * aby - py
        cz = az + t * abz - pz
        d2 = cx * cx + cy * cy + cz * cz
    end function segment_distance_squared

    ! Welche Lampen ins Laufzeitlicht kommen: die höchstens limit mit dem kleinsten wirksamen Abstand
    ! max(0, Abstand von middle zum Lampenort - Reichweite), bei Gleichstand die kleinere Nummer. Unabhängig von Threads.
    ! Eine Röhre (tube / tube_end) wird mit dem Abstand zu ihrer Strecke gewertet.
    pure function pick_lamps(position, range, eligible, middle, limit, tube, tube_end) result(chosen)
        real(c_float), intent(in) :: position(:, :), range(:), middle(3)
        logical, intent(in) :: eligible(:)
        integer, intent(in) :: limit
        logical, intent(in), optional :: tube(:)
        real(c_float), intent(in), optional :: tube_end(:, :)
        logical :: chosen(size(range))
        real(c_float) :: distance(size(range)), best, reach
        integer :: lamp, entry, pick

        chosen = .false.
        distance = 0.0_c_float
        do lamp = 1, size(range)
            if (.not. eligible(lamp)) cycle
            reach = sum((position(:, lamp) - middle)**2)
            if (present(tube) .and. present(tube_end)) then
                if (tube(lamp)) reach = segment_distance_squared(position(1, lamp), position(2, lamp), position(3, lamp), &
                                                                 tube_end(1, lamp), tube_end(2, lamp), tube_end(3, lamp), &
                                                                 middle(1), middle(2), middle(3))
            end if
            distance(lamp) = max(0.0_c_float, sqrt(reach) - range(lamp))
        end do
        do entry = 1, min(limit, count(eligible))
            pick = 0
            best = 0.0_c_float
            do lamp = 1, size(range)
                if (.not. eligible(lamp)) cycle
                if (chosen(lamp)) cycle
                if (pick == 0) then
                    pick = lamp
                    best = distance(lamp)
                else if (distance(lamp) < best) then
                    pick = lamp
                    best = distance(lamp)
                end if
            end do
            chosen(pick) = .true.
        end do
    end function pick_lamps

    ! Vektor vom Punkt at zur Lampe, unnormalisiert; squared ist sein Betragsquadrat. Bei einer Röhre (Kennzeichen
    ! Bit 8) zeigt er zum nächsten Punkt ihrer Strecke, deren Ende in lamp(2:4, 4) steht. Dieselbe Rechnung für
    ! Laufzeitlicht und Vorberechner.
    pure subroutine lamp_direction(lamp, at, delta, squared)
        real(c_float), intent(in) :: lamp(4, 4), at(3)
        real(c_float), intent(out) :: delta(3), squared
        real(c_float) :: sx, sy, sz, ex, ey, ez, length2, along

        sx = lamp(1, 1)
        sy = lamp(2, 1)
        sz = lamp(3, 1)
        delta = [sx - at(1), sy - at(2), sz - at(3)]
        if (iand(nint(lamp(1, 4)), 8) /= 0) then
            ex = lamp(2, 4) - sx
            ey = lamp(3, 4) - sy
            ez = lamp(4, 4) - sz
            length2 = ex * ex + ey * ey + ez * ez
            along = 0.0_c_float
            if (length2 > 1.0e-12_c_float) then
                along = ((at(1) - sx) * ex + (at(2) - sy) * ey + (at(3) - sz) * ez) / length2
                along = min(max(along, 0.0_c_float), 1.0_c_float)
            end if
            delta = [sx + along * ex - at(1), sy + along * ey - at(2), sz + along * ez - at(3)]
        end if
        squared = dot_product(delta, delta)
    end subroutine lamp_direction

    ! Abnahme und Kegel wie beim Vorberechner; toward zeigt vom Treffer zur Lampe. Die Kennzeichen in lamp(1, 4)
    ! schalten den Einfallswinkel ab (Bit 1: die Fläche gilt als zugewandt, Kosinus 1) und wählen die Abfallkurve
    ! (Bit 2: 1 - 3s² + 2s³ mit s = Abstand/Reichweite, ohne UE1-Rundung; sonst 1/(1+d²) mit weichem Fenster).
    pure function relight_lamp(lamp, toward, squared, normal) result(color)
        real(c_float), intent(in) :: lamp(4, 4), toward(3), squared, normal(3)
        real(c_float) :: color(3), window, attenuation, inside, facing, range, q
        integer :: flags

        color = 0.0_c_float
        range = lamp(4, 1)
        if (range <= 0.0_c_float) return
        if (squared >= range * range .or. squared < 1.0e-12_c_float) return
        flags = nint(lamp(1, 4))
        if (iand(flags, 1) /= 0) then
            facing = 1.0_c_float
        else
            facing = dot_product(normal, toward)
            if (facing <= 0.0_c_float) return
        end if
        if (iand(flags, 2) /= 0) then
            q = squared / (range * range)
            attenuation = 1.0_c_float - q * (3.0_c_float - 2.0_c_float * sqrt(q))
        else
            window = min(max(1.0_c_float - (squared / (range * range))**2, 0.0_c_float), 1.0_c_float)
            attenuation = window * window / (1.0_c_float + squared)
        end if
        if (lamp(4, 3) > 0.0_c_float) then
            inside = (dot_product(-toward, lamp(1:3, 3)) - lamp(4, 3)) &
                     / max(lamp(4, 2) - lamp(4, 3), 1.0e-3_c_float)
            inside = min(max(inside, 0.0_c_float), 1.0_c_float)
            attenuation = attenuation * inside * inside
        end if
        color = lamp(1:3, 2) * (attenuation * facing)
    end function relight_lamp

    ! Legt ein leeres Gitter über den Quader von low bis high an, mit Voxeln der Kantenlänge size.
    subroutine init(self, low, high, size)
        class(voxel_field), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3), size

        self%size = max(size, 1.0e-3_c_float)
        self%origin = low
        self%counts = max(1, ceiling((high - low) / self%size))
        if (allocated(self%kind)) deallocate (self%kind, self%normal, self%color, self%refs, self%sun)
        allocate (self%kind(self%counts(1), self%counts(2), self%counts(3)), self%refs(self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%normal(3, self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%color(3, self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%sun(self%counts(1), self%counts(2), self%counts(3)))
        self%kind = EMPTY
        self%normal = 0_c_int8_t
        self%color = 0_c_int8_t
        self%refs = 0_c_int8_t
        self%sun = NO_SUN
        self%sun_ready = .false.
        call forget_opposite(self)
        self%filled = 0
        self%ready = .true.
        call self%mark_all_dirty()
    end subroutine init

    ! Ab jetzt gilt nichts mehr als geändert.
    subroutine clean(self)
        class(voxel_field), intent(inout) :: self

        self%dirty_count = 0
    end subroutine clean

    ! Alles gilt als geändert (ein frisch angelegtes Feld, das die Karte ganz bekommt).
    subroutine mark_all_dirty(self)
        class(voxel_field), intent(inout) :: self

        self%dirty_count = 1
        self%dirty_low(:, 1) = 1
        self%dirty_high(:, 1) = self%counts
    end subroutine mark_all_dirty

    ! Leert die Voxel, ohne die Felder neu anzulegen (eine Vorlage wird neu gebaut, etwa nach geänderter Geometrie).
    subroutine reset_contents(self)
        class(voxel_field), intent(inout) :: self

        if (.not. self%ready) return
        self%kind = EMPTY
        self%refs = 0_c_int8_t
        self%normal = 0_c_int8_t
        self%color = 0_c_int8_t
        self%sun = NO_SUN
        self%sun_ready = .false.
        call forget_opposite(self)
        self%filled = 0
        call self%mark_all_dirty()
    end subroutine reset_contents

    ! Legt ein leeres Gitter mit genau diesen Maßen an (die vier Vorlagen verankern in Weltzellen; ceiling aus dem
    ! Quader könnte durch Rundung eine Zelle zu viel geben). Dieselben Maße und dieselbe Kante: nur leeren.
    subroutine set_counts_box(self, origin, counts, size)
        class(voxel_field), intent(inout) :: self
        real(c_float), intent(in) :: origin(3), size
        integer, intent(in) :: counts(3)

        real(c_float) :: edge

        edge = max(size, 1.0e-3_c_float)
        if (self%ready) then
            if (all(self%counts == max(1, counts)) .and. self%size == edge) then
                self%origin = origin
                call self%reset_contents()
                return
            end if
        end if
        self%size = edge
        self%origin = origin
        self%counts = max(1, counts)
        if (allocated(self%kind)) deallocate (self%kind, self%normal, self%color, self%refs, self%sun)
        allocate (self%kind(self%counts(1), self%counts(2), self%counts(3)), &
                  self%refs(self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%normal(3, self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%color(3, self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%sun(self%counts(1), self%counts(2), self%counts(3)))
        self%kind = EMPTY
        self%normal = 0_c_int8_t
        self%color = 0_c_int8_t
        self%refs = 0_c_int8_t
        self%sun = NO_SUN
        self%sun_ready = .false.
        call forget_opposite(self)
        self%filled = 0
        self%ready = .true.
        call self%mark_all_dirty()
    end subroutine set_counts_box

    ! Kopiert einen Quader aus einem anderen Feld (den vorgestempelten Streifen): Die Zelle low + d entspricht
    ! source_low + d. Die Zellen des Ziels sind leer (nach dem Rücken); Art, Zählung, Normale, Farbe, Sonnensicht und
    ! die Gegenfläche wandern mit. Die Sonnensicht der Rückseite trägt die Vorlage in Stufen, so wie sie im Feld steht.
    subroutine copy_block_from(self, source, source_low, low, high)
        class(voxel_field), intent(inout) :: self
        class(voxel_field), intent(in) :: source
        integer, intent(in) :: source_low(3), low(3), high(3)

        integer :: cell(3), at(3), entries, added, x, y, z
        integer(c_int8_t) :: normal(3), color(3), sun

        added = 0
        do z = low(3), high(3)
            do y = low(2), high(2)
                do x = low(1), high(1)
                    cell = [x, y, z]
                    at = cell - low + source_low
                    if (source%kind(at(1), at(2), at(3)) == EMPTY) then
                        self%kind(cell(1), cell(2), cell(3)) = EMPTY
                        self%refs(cell(1), cell(2), cell(3)) = 0_c_int8_t
                        self%normal(:, cell(1), cell(2), cell(3)) = 0_c_int8_t
                        self%color(:, cell(1), cell(2), cell(3)) = 0_c_int8_t
                        self%sun(cell(1), cell(2), cell(3)) = NO_SUN
                        cycle
                    end if
                    self%kind(cell(1), cell(2), cell(3)) = source%kind(at(1), at(2), at(3))
                    self%refs(cell(1), cell(2), cell(3)) = source%refs(at(1), at(2), at(3))
                    self%normal(:, cell(1), cell(2), cell(3)) = source%normal(:, at(1), at(2), at(3))
                    self%color(:, cell(1), cell(2), cell(3)) = source%color(:, at(1), at(2), at(3))
                    self%sun(cell(1), cell(2), cell(3)) = source%sun(at(1), at(2), at(3))
                    if (source%kind(at(1), at(2), at(3)) == TWO_SIDED) then
                        call source%opposite_at(at, entries, normal, color, sun)
                        if (entries > 0) call put_opposite(self, cell_key(self, cell), int(min(entries, 127), c_int8_t), &
                                                           normal, color, sun)
                    end if
                    added = added + 1
                end do
            end do
        end do
        self%filled = self%filled + added
        call mark_box(self, low, high)
    end subroutine copy_block_from

    ! Merkt eine Zelle als geändert: Ein Quader, der sie fast umschließt, wächst um sie; sonst öffnet sich ein neuer,
    ! solange Plätze frei sind, danach wächst der erste. So bleiben es beim Rücken die zwei Streifen.
    subroutine mark_dirty(self, cell)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: cell(3)

        integer :: box, best, gap, nearest

        best = 0
        nearest = huge(1)
        do box = 1, self%dirty_count
            if (all(cell >= self%dirty_low(:, box)) .and. all(cell <= self%dirty_high(:, box))) return
            gap = sum(max(0, self%dirty_low(:, box) - cell, cell - self%dirty_high(:, box)))
            if (gap < nearest) then
                nearest = gap
                best = box
            end if
        end do
        if (self%dirty_count < DIRTY_BOXES .and. nearest > 1) then
            self%dirty_count = self%dirty_count + 1
            best = self%dirty_count
            self%dirty_low(:, best) = cell
            self%dirty_high(:, best) = cell
            return
        end if
        if (self%dirty_count == 0) then
            self%dirty_count = 1
            self%dirty_low(:, 1) = cell
            self%dirty_high(:, 1) = cell
            return
        end if
        self%dirty_low(:, best) = min(self%dirty_low(:, best), cell)
        self%dirty_high(:, best) = max(self%dirty_high(:, best), cell)
    end subroutine mark_dirty

    ! Dasselbe für einen ganzen Quader (set_surface_block, Streifen eines Rückens).
    subroutine mark_box(self, low, high)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: low(3), high(3)

        integer :: box, best, gap, nearest

        if (any(high < low)) return
        best = 0
        nearest = huge(1)
        do box = 1, self%dirty_count
            gap = sum(max(0, self%dirty_low(:, box) - high, low - self%dirty_high(:, box)))
            if (gap < nearest) then
                nearest = gap
                best = box
            end if
        end do
        ! Berührt er den nächsten Quader, wird verschmolzen, aber nur, wenn die Hülle nicht mehr Zellen hat als beide
        ! zusammen (die Hülle zweier Streifen eines diagonalen Rückens wäre das ganze Gitter).
        if (nearest == 0 .and. best > 0) then
            if (box_cells(min(self%dirty_low(:, best), low), max(self%dirty_high(:, best), high)) > &
                box_cells(self%dirty_low(:, best), self%dirty_high(:, best)) + box_cells(low, high)) nearest = 1
        end if
        if (self%dirty_count < DIRTY_BOXES .and. nearest > 0) then
            self%dirty_count = self%dirty_count + 1
            best = self%dirty_count
            self%dirty_low(:, best) = low
            self%dirty_high(:, best) = high
            return
        end if
        if (self%dirty_count == 0) then
            self%dirty_count = 1
            self%dirty_low(:, 1) = low
            self%dirty_high(:, 1) = high
            return
        end if
        self%dirty_low(:, best) = min(self%dirty_low(:, best), low)
        self%dirty_high(:, best) = max(self%dirty_high(:, best), high)
    end subroutine mark_box

    ! Zahl der Zellen eines Quaders (0, wenn er leer ist).
    pure integer(c_int64_t) function box_cells(low, high) result(cells)
        integer, intent(in) :: low(3), high(3)

        cells = product(int(max(0, high - low + 1), c_int64_t))
    end function box_cells

    ! Voxelnummer (ab 1, x am schnellsten) einer Zelle: der Schlüssel der Tabelle der Gegenflächen.
    pure integer(c_int32_t) function cell_key(self, cell) result(key)
        class(voxel_field), intent(in) :: self
        integer, intent(in) :: cell(3)

        key = int(cell(1) + self%counts(1) * ((cell(2) - 1) + self%counts(2) * (cell(3) - 1)), c_int32_t)
    end function cell_key

    ! Eimer einer Voxelnummer: multiplikatives Streuen, damit benachbarte Nummern nicht in einer Kette landen.
    pure integer function opposite_bucket(key, buckets) result(bucket)
        integer(c_int32_t), intent(in) :: key
        integer, intent(in) :: buckets

        bucket = int(modulo(int(key, c_int64_t) * 2654435761_c_int64_t, int(buckets, c_int64_t)))
    end function opposite_bucket

    ! Platz der Gegenfläche eines Voxels; 0, wenn es keine hat.
    pure integer function opposite_slot(self, key) result(slot)
        class(voxel_field), intent(in) :: self
        integer(c_int32_t), intent(in) :: key
        integer :: walk

        slot = 0
        if (self%opposite_slots == 0) return
        walk = self%opposite_head(opposite_bucket(key, self%opposite_slots) + 1)
        do while (walk > 0)
            if (self%opposite_key(walk) == key) then
                slot = walk
                return
            end if
            walk = self%opposite_next(walk)
        end do
    end function opposite_slot

    ! Verdoppelt die Tabelle (erster Aufruf: 64 Plätze) und hängt alle belegten Plätze in die neuen Eimer.
    subroutine grow_opposite(self)
        class(voxel_field), intent(inout) :: self

        integer(c_int32_t), allocatable :: key(:)
        integer(c_int8_t), allocatable :: refs(:), normal(:, :), color(:, :), sun(:)
        integer, allocatable :: head(:), next(:)
        integer :: old, slots, slot, bucket

        old = self%opposite_slots
        slots = max(64, 2 * old)
        allocate (key(slots), refs(slots), normal(3, slots), color(3, slots), next(slots), head(slots), sun(slots))
        key = 0_c_int32_t
        refs = 0_c_int8_t
        normal = 0_c_int8_t
        color = 0_c_int8_t
        sun = 0_c_int8_t
        next = 0
        head = 0
        if (old > 0) then
            key(1:old) = self%opposite_key
            refs(1:old) = self%opposite_refs
            normal(:, 1:old) = self%opposite_normal
            color(:, 1:old) = self%opposite_color
            sun(1:old) = self%opposite_sun
        end if
        ! Belegte Plätze in die Eimer, freie an die freie Liste.
        self%opposite_free = 0
        do slot = slots, 1, -1
            if (key(slot) == 0_c_int32_t) then
                next(slot) = self%opposite_free
                self%opposite_free = slot
            else
                bucket = opposite_bucket(key(slot), slots) + 1
                next(slot) = head(bucket)
                head(bucket) = slot
            end if
        end do
        call move_alloc(key, self%opposite_key)
        call move_alloc(refs, self%opposite_refs)
        call move_alloc(normal, self%opposite_normal)
        call move_alloc(color, self%opposite_color)
        call move_alloc(sun, self%opposite_sun)
        call move_alloc(next, self%opposite_next)
        call move_alloc(head, self%opposite_head)
        self%opposite_slots = slots
    end subroutine grow_opposite

    ! Legt die erste Gegenfläche eines Voxels ab (das Voxel wird damit zweiseitig). sun ist ihre Sonnensicht in Stufen;
    ! beim Eintragen dunkel (der nächste Durchgang rechnet sie, light_sun.f90), beim Kopieren einer Vorlage mitgegeben.
    subroutine put_opposite(self, key, refs, normal, color, sun)
        class(voxel_field), intent(inout) :: self
        integer(c_int32_t), intent(in) :: key
        integer(c_int8_t), intent(in) :: refs, normal(3), color(3), sun

        integer :: slot, bucket

        if (self%opposite_free == 0) call grow_opposite(self)
        slot = self%opposite_free
        self%opposite_free = self%opposite_next(slot)
        self%opposite_key(slot) = key
        self%opposite_refs(slot) = refs
        self%opposite_normal(:, slot) = normal
        self%opposite_color(:, slot) = color
        self%opposite_sun(slot) = sun
        bucket = opposite_bucket(key, self%opposite_slots) + 1
        self%opposite_next(slot) = self%opposite_head(bucket)
        self%opposite_head(bucket) = slot
    end subroutine put_opposite

    ! Nimmt einen Platz aus der Tabelle; er kommt an die freie Liste.
    subroutine drop_opposite(self, slot)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: bucket, walk, previous

        bucket = opposite_bucket(self%opposite_key(slot), self%opposite_slots) + 1
        walk = self%opposite_head(bucket)
        previous = 0
        do while (walk > 0)
            if (walk == slot) then
                if (previous == 0) then
                    self%opposite_head(bucket) = self%opposite_next(slot)
                else
                    self%opposite_next(previous) = self%opposite_next(slot)
                end if
                exit
            end if
            previous = walk
            walk = self%opposite_next(walk)
        end do
        self%opposite_key(slot) = 0_c_int32_t
        self%opposite_refs(slot) = 0_c_int8_t
        self%opposite_normal(:, slot) = 0_c_int8_t
        self%opposite_color(:, slot) = 0_c_int8_t
        self%opposite_sun(slot) = 0_c_int8_t
        self%opposite_next(slot) = self%opposite_free
        self%opposite_free = slot
    end subroutine drop_opposite

    ! Vergisst alle Gegenflächen (neues Gitter).
    subroutine forget_opposite(self)
        class(voxel_field), intent(inout) :: self

        if (allocated(self%opposite_key)) deallocate (self%opposite_key, self%opposite_refs, self%opposite_normal, &
                                                      self%opposite_color, self%opposite_head, self%opposite_next, &
                                                      self%opposite_sun)
        self%opposite_slots = 0
        self%opposite_free = 0
    end subroutine forget_opposite

    ! Rückt die Gegenflächen mit den Voxeln: Jede Voxelnummer wandert um offset, was hinausfällt, ist fort.
    subroutine shift_opposite(self, offset)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: offset(3)

        integer :: slot, bucket, x, y, z, nx, ny

        if (.not. allocated(self%opposite_key)) return
        nx = self%counts(1)
        ny = self%counts(2)
        self%opposite_head = 0
        self%opposite_free = 0
        do slot = self%opposite_slots, 1, -1
            if (self%opposite_key(slot) == 0_c_int32_t) then
                self%opposite_next(slot) = self%opposite_free
                self%opposite_free = slot
                cycle
            end if
            x = modulo(int(self%opposite_key(slot)) - 1, nx) + 1 - offset(1)
            y = modulo((int(self%opposite_key(slot)) - 1) / nx, ny) + 1 - offset(2)
            z = (int(self%opposite_key(slot)) - 1) / (nx * ny) + 1 - offset(3)
            if (x < 1 .or. x > nx .or. y < 1 .or. y > ny .or. z < 1 .or. z > self%counts(3)) then
                self%opposite_key(slot) = 0_c_int32_t
                self%opposite_refs(slot) = 0_c_int8_t
                self%opposite_normal(:, slot) = 0_c_int8_t
                self%opposite_color(:, slot) = 0_c_int8_t
                self%opposite_sun(slot) = 0_c_int8_t
                self%opposite_next(slot) = self%opposite_free
                self%opposite_free = slot
                cycle
            end if
            self%opposite_key(slot) = int(x + nx * ((y - 1) + ny * (z - 1)), c_int32_t)
            bucket = opposite_bucket(self%opposite_key(slot), self%opposite_slots) + 1
            self%opposite_next(slot) = self%opposite_head(bucket)
            self%opposite_head(bucket) = slot
        end do
    end subroutine shift_opposite

    ! Was das Feld über die Gegenfläche eines Voxels weiß: Zahl der Eintragungen (0: keine), ihre Normale, Farbe und
    ! Sonnensicht (Stufen, nur mit sun gefragt).
    subroutine opposite_at(self, cell, entries, normal, color, sun)
        class(voxel_field), intent(in) :: self
        integer, intent(in) :: cell(3)
        integer, intent(out) :: entries
        integer(c_int8_t), intent(out) :: normal(3), color(3)
        integer(c_int8_t), intent(out), optional :: sun

        integer :: slot

        entries = 0
        normal = 0_c_int8_t
        color = 0_c_int8_t
        if (present(sun)) sun = 0_c_int8_t
        slot = opposite_slot(self, cell_key(self, cell))
        if (slot == 0) return
        entries = int(self%opposite_refs(slot))
        normal = self%opposite_normal(:, slot)
        color = self%opposite_color(:, slot)
        if (present(sun)) sun = self%opposite_sun(slot)
    end subroutine opposite_at

    ! Trägt Dreiecke ein: positions (3, Anzahl) und indices (je drei, ab 0), mit transform in die Welt gebracht, alle
    ! in der Farbe color. Jedes Dreieck wird in Punkten abgetastet, die enger liegen als ein Voxel breit ist. Mit low
    ! und high nur in die Voxel dieses Teilgitters (Nummern je Achse ab 1): nach shift für den neuen Streifen, damit
    ! jeder Abtastpunkt im Gitter genau einmal zählt.
    subroutine add_triangles(self, positions, indices, transform, color, low, high, state, budget, spent, done, reference, &
                             offset)
        class(voxel_field), intent(inout) :: self
        real(c_float), intent(in) :: positions(:, :), transform(4, 4), color(3)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in), optional :: low(3), high(3)
        type(stamp_state), intent(inout), optional :: state
        integer, intent(in), optional :: budget
        integer, intent(out), optional :: spent
        logical, intent(out), optional :: done
        ! Zellen werden im Raster von reference gerechnet und um offset versetzt in dieses Feld gelegt; so tastet
        ! eine Vorlage mit genau demselben Ursprung ab wie das Hauptfeld und ist an Zellgrenzen bitgleich.
        real(c_float), intent(in), optional :: reference(3)
        integer, intent(in), optional :: offset(3)

        call stamp(self, positions, indices, transform, color, .true., low, high, state, budget, spent, done, reference, offset)
    end subroutine add_triangles

    ! Nimmt Dreiecke wieder heraus, die mit derselben Lage eingetragen wurden (dieselben Abtastpunkte): Jedes Voxel
    ! zählt herunter und ist bei 0 wieder leer. low und high wie bei add_triangles.
    subroutine remove_triangles(self, positions, indices, transform, low, high)
        class(voxel_field), intent(inout) :: self
        real(c_float), intent(in) :: positions(:, :), transform(4, 4)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in), optional :: low(3), high(3)

        call stamp(self, positions, indices, transform, [0.0_c_float, 0.0_c_float, 0.0_c_float], .false., low, high)
    end subroutine remove_triangles

    ! Ein Abtastpunkt und seine Zelle, genau der Ausdruck der Schleife in stamp und der Suche von sample_range; beide
    ! müssen ihn gemeinsam benutzen, sonst wäre die Einschränkung nicht bitgleich.
    pure subroutine sample_point(a, b, c, origin, size, i, j, steps, point, cell)
        real(c_float), intent(in) :: a(3), b(3), c(3), origin(3), size
        integer, intent(in) :: i, j, steps
        real(c_float), intent(out) :: point(3)
        integer, intent(out) :: cell(3)

        real(c_float) :: u, v

        u = real(i, c_float) / real(steps, c_float)
        v = real(j, c_float) / real(steps, c_float)
        point = a + u * (b - a) + v * (c - a)
        cell = floor((point - origin) / size) + 1
    end subroutine sample_point

    ! Ob die Zelle einer Achse die Schranke erfüllt (>= bound oder <= bound).
    pure function cell_meets(a, b, c, origin, size, i, j, steps, axis, bound, ge) result(meets)
        real(c_float), intent(in) :: a(3), b(3), c(3), origin(3), size
        integer, intent(in) :: i, j, steps, axis, bound
        logical, intent(in) :: ge
        logical :: meets

        real(c_float) :: point(3)
        integer :: cell(3)

        call sample_point(a, b, c, origin, size, i, j, steps, point, cell)
        if (ge) then
            meets = cell(axis) >= bound
        else
            meets = cell(axis) <= bound
        end if
    end function cell_meets

    ! Kleinstes j in [0, steps - i], für das die Bedingung gilt (sie läuft mit j von falsch nach wahr); steps - i + 1,
    ! wenn keines sie erfüllt (ein jenseits der Grenze).
    pure function first_meeting(a, b, c, origin, size, i, steps, axis, bound, ge) result(found)
        real(c_float), intent(in) :: a(3), b(3), c(3), origin(3), size
        integer, intent(in) :: i, steps, axis, bound
        logical, intent(in) :: ge
        integer :: found, low, high, middle

        low = 0
        high = steps - i
        found = high + 1
        do while (low <= high)
            middle = (low + high) / 2
            if (cell_meets(a, b, c, origin, size, i, middle, steps, axis, bound, ge)) then
                found = middle
                high = middle - 1
            else
                low = middle + 1
            end if
        end do
    end function first_meeting

    ! Größtes j in [0, steps - i], für das die Bedingung gilt (von wahr nach falsch); -1, wenn keines sie erfüllt.
    pure function last_meeting(a, b, c, origin, size, i, steps, axis, bound, ge) result(found)
        real(c_float), intent(in) :: a(3), b(3), c(3), origin(3), size
        integer, intent(in) :: i, steps, axis, bound
        logical, intent(in) :: ge
        integer :: found, low, high, middle

        low = 0
        high = steps - i
        found = -1
        do while (low <= high)
            middle = (low + high) / 2
            if (cell_meets(a, b, c, origin, size, i, middle, steps, axis, bound, ge)) then
                found = middle
                low = middle + 1
            else
                high = middle - 1
            end if
        end do
    end function last_meeting

    ! Die Spalten j einer Zeile i, deren Abtastpunkt in allen drei Schranken liegt: Für festes i ist jede
    ! Koordinate des Punkts und damit seine Zelle schwach monoton in j; jede Bedingung first <= Zelle <= last bildet
    ! darum je Achse ein Intervall, und der Schnitt der drei ist eines. Bestimmt wird es durch Zweiteilung mit genau
    ! dem Ausdruck von sample_point. Bitgleich, weil nur Punkte ausgelassen werden, die die Prüfung in stamp ohnehin
    ! verwirft.
    pure subroutine sample_range(a, b, c, origin, size, first, last, i, steps, j_first, j_last)
        real(c_float), intent(in) :: a(3), b(3), c(3), origin(3), size, first(3), last(3)
        integer, intent(in) :: i, steps
        integer, intent(out) :: j_first, j_last

        integer :: axis, low, high, span_last
        logical :: increasing

        j_first = 0
        span_last = steps - i
        j_last = span_last
        do axis = 1, 3
            increasing = c(axis) >= a(axis)
            if (increasing) then
                low = first_meeting(a, b, c, origin, size, i, steps, axis, nint(first(axis)), .true.)
                high = last_meeting(a, b, c, origin, size, i, steps, axis, nint(last(axis)), .false.)
            else
                ! Fallende Achse: Die Zelle sinkt mit j. Zelle <= last gilt ab einem j (von falsch nach wahr),
                ! Zelle >= first bis zu einem j (von wahr nach falsch).
                low = first_meeting(a, b, c, origin, size, i, steps, axis, nint(last(axis)), .false.)
                high = last_meeting(a, b, c, origin, size, i, steps, axis, nint(first(axis)), .true.)
            end if
            j_first = max(j_first, low)
            j_last = min(j_last, high)
            if (j_first > j_last) return
        end do
    end subroutine sample_range

    ! Tastet die Dreiecke ab und trägt jeden Punkt ein (adding) oder aus. Vorher wird ausgesiebt: erst im Modellraum
    ! gegen die Hülle des Streifens (ohne die Dreiecke zu transformieren), dann mit seiner Welthülle in Zellen, je um
    ! eine ganze Zelle geweitet (Rundung wächst mit dem Betrag der Koordinate; ein Epsilon von 1e-3 Voxel hielte bei
    ! 10 km nicht). Je Zeile werden nur die Spalten abgetastet, deren Zelle im Streifen liegen kann; die Bitgleichheit
    ! hängt an -ffp-contract=off (build.sh) und am gemeinsamen Ausdruck von sample_point. state, budget, spent, done:
    ! ein Lauf, der nach so vielen besuchten Abtastpunkten anhält und beim nächsten Aufruf dort weitergeht.
    subroutine stamp(self, positions, indices, transform, color, adding, low, high, state, budget, spent, done, reference, &
                     offset)
        type(voxel_field), intent(inout) :: self
        real(c_float), intent(in) :: positions(:, :), transform(4, 4), color(3)
        integer(c_int32_t), intent(in) :: indices(:)
        logical, intent(in) :: adding
        integer, intent(in), optional :: low(3), high(3)
        type(stamp_state), intent(inout), optional :: state
        integer, intent(in), optional :: budget
        integer, intent(out), optional :: spent
        logical, intent(out), optional :: done
        real(c_float), intent(in), optional :: reference(3)
        integer, intent(in), optional :: offset(3)

        real(c_float) :: a(3), b(3), c(3), face(3), point(3), corner(3), cell_origin(3)
        real(c_float) :: model_low(3), model_high(3), model_margin, inverse(3, 3), rotation(3, 3), translation(3)
        real(c_float) :: determinant, triangle_low(3), triangle_high(3), hull_low(3), hull_high(3)
        integer(c_int8_t) :: stored_color(3), stored_normal(3)
        integer :: triangle, steps, i, j, cell(3), ref_cell(3), first(3), last(3), first_ref(3), last_ref(3), cell_offset(3)
        integer :: j_first, j_last, j_from, corner_number, axis, triangle_count, i_start, j_start
        integer(c_int32_t) :: corners
        logical :: kept, model_filter, resuming
        type(stamp_state) :: position

        if (present(spent)) spent = 0
        if (present(done)) done = .false.
        if (.not. self%ready) then
            if (present(done)) done = .true.
            return
        end if
        first = 1
        last = self%counts
        if (present(low)) first = max(first, low)
        if (present(high)) last = min(last, high)
        ! Das Raster, in dem die Zellen gerechnet werden (Vorgabe: das eigene), und der Versatz in dieses Feld. Eine
        ! Vorlage rechnet im Raster des Hauptfelds und legt um offset versetzt ab; ihre Abtastung ist dann Punkt für
        ! Punkt dieselbe wie die im Bild, auch auf Zellgrenzen.
        cell_origin = self%origin
        if (present(reference)) cell_origin = reference
        cell_offset = 0
        if (present(offset)) cell_offset = offset
        first_ref = first + cell_offset
        last_ref = last + cell_offset
        triangle_count = int(size(indices) / 3)
        if (present(state)) then
            position = state
        else
            position = stamp_state()
        end if
        if (position%triangle > triangle_count) then
            if (present(done)) done = .true.
            if (present(state)) state = position
            return
        end if

        ! Sieben, erster Teil: Den Streifenquader mit der Kehrmatrix der Entity in Modellkoordinaten abbilden. Ein Dreieck,
        ! dessen Modellhülle diesen AABB nicht berührt, kann keinen Abtastpunkt im Streifen haben.
        ! Auch eine Vorlage (reference) siebt: ihr Feld ist der Quader, und viele Dreiecke einer großen Entity lägen
        ! sonst ganz im Budget, ohne einen Punkt zu treffen.
        model_filter = (present(low) .and. present(high)) .or. present(reference)
        if (model_filter) then
            rotation = transform(1:3, 1:3)
            translation = transform(1:3, 4)
            determinant = rotation(1, 1) * (rotation(2, 2) * rotation(3, 3) - rotation(2, 3) * rotation(3, 2)) &
                          - rotation(1, 2) * (rotation(2, 1) * rotation(3, 3) - rotation(2, 3) * rotation(3, 1)) &
                          + rotation(1, 3) * (rotation(2, 1) * rotation(3, 2) - rotation(2, 2) * rotation(3, 1))
            model_filter = abs(determinant) > 1.0e-20_c_float
        end if
        if (model_filter) then
            inverse(1, 1) = (rotation(2, 2) * rotation(3, 3) - rotation(2, 3) * rotation(3, 2)) / determinant
            inverse(1, 2) = (rotation(1, 3) * rotation(3, 2) - rotation(1, 2) * rotation(3, 3)) / determinant
            inverse(1, 3) = (rotation(1, 2) * rotation(2, 3) - rotation(1, 3) * rotation(2, 2)) / determinant
            inverse(2, 1) = (rotation(2, 3) * rotation(3, 1) - rotation(2, 1) * rotation(3, 3)) / determinant
            inverse(2, 2) = (rotation(1, 1) * rotation(3, 3) - rotation(1, 3) * rotation(3, 1)) / determinant
            inverse(2, 3) = (rotation(1, 3) * rotation(2, 1) - rotation(1, 1) * rotation(2, 3)) / determinant
            inverse(3, 1) = (rotation(2, 1) * rotation(3, 2) - rotation(2, 2) * rotation(3, 1)) / determinant
            inverse(3, 2) = (rotation(1, 2) * rotation(3, 1) - rotation(1, 1) * rotation(3, 2)) / determinant
            inverse(3, 3) = (rotation(1, 1) * rotation(2, 2) - rotation(1, 2) * rotation(2, 1)) / determinant
            model_low = huge(1.0_c_float)
            model_high = -huge(1.0_c_float)
            do corner_number = 0, 7
                do axis = 1, 3
                    if (btest(corner_number, axis - 1)) then
                        corner(axis) = cell_origin(axis) + real(last_ref(axis), c_float) * self%size
                    else
                        corner(axis) = cell_origin(axis) + real(first_ref(axis) - 1, c_float) * self%size
                    end if
                end do
                corner = matmul(inverse, corner - translation)
                model_low = min(model_low, corner)
                model_high = max(model_high, corner)
            end do
            ! Eine ganze Zelle Rand, in Modellmaß: das Bild einer Welteinheit ist höchstens die längste Zeile der Kehre.
            model_margin = self%size * max(norm2(inverse(1, :)), norm2(inverse(2, :)), norm2(inverse(3, :)))
            model_low = model_low - model_margin
            model_high = model_high + model_margin
        end if

        stored_color = int(nint(min(max(color, 0.0_c_float), 1.0_c_float) * 255.0_c_float) - 128, c_int8_t)
        do triangle = max(1, position%triangle), triangle_count
            ! Das Budget zählt auch jedes geprüfte Dreieck (auch die verworfenen) und hält an der Dreiecksgrenze an,
            ! sobald es aufgebraucht ist; ein angefangenes Dreieck geht weiter, wo es stand.
            if (present(budget) .and. present(spent)) then
                if (spent >= budget .and. .not. (position%triangle == triangle .and. position%triangle > 0)) then
                    position = stamp_state(triangle, 0, 0)
                    if (present(state)) state = position
                    return
                end if
            end if
            if (present(spent)) spent = spent + 1
            if (model_filter) then
                corners = int(indices(3 * triangle - 2), c_int32_t)
                triangle_low = positions(:, corners + 1)
                triangle_high = triangle_low
                corners = int(indices(3 * triangle - 1), c_int32_t)
                triangle_low = min(triangle_low, positions(:, corners + 1))
                triangle_high = max(triangle_high, positions(:, corners + 1))
                corners = int(indices(3 * triangle), c_int32_t)
                triangle_low = min(triangle_low, positions(:, corners + 1))
                triangle_high = max(triangle_high, positions(:, corners + 1))
                if (any(triangle_high < model_low) .or. any(triangle_low > model_high)) cycle
            end if
            resuming = position%triangle == triangle .and. position%triangle > 0
            i_start = 0
            j_start = 0
            if (resuming) then
                i_start = max(position%i, 0)
                j_start = max(position%j, 0)
            end if
            a = matmul(transform(1:3, 1:3), positions(:, indices(3 * triangle - 2) + 1)) + transform(1:3, 4)
            b = matmul(transform(1:3, 1:3), positions(:, indices(3 * triangle - 1) + 1)) + transform(1:3, 4)
            c = matmul(transform(1:3, 1:3), positions(:, indices(3 * triangle) + 1)) + transform(1:3, 4)
            ! Sieben, zweiter Teil: die Welthülle des Dreiecks in Zellen, eine ganze Zelle geweitet.
            hull_low = min(a, b, c)
            hull_high = max(a, b, c)
            triangle_low = floor((hull_low - cell_origin) / self%size) + 1.0_c_float
            triangle_high = floor((hull_high - cell_origin) / self%size) + 1.0_c_float
            if (any(triangle_high + 1.0_c_float < real(first_ref, c_float)) .or. &
                any(triangle_low - 1.0_c_float > real(last_ref, c_float))) cycle
            call triangle_face(a, b, c, face, kept)
            if (.not. kept) cycle
            stored_normal = int(nint(face * 127.0_c_float), c_int8_t)
            ! Dieselben Stellen tastet light_sun.f90 für Sonnensicht und Farbe ab: wer hier etwas ändert, ändert es dort.
            steps = lattice_steps(a, b, c, self%size)
            do i = i_start, steps
                j_first = 0
                j_last = steps - i
                if (steps - i > 32) call sample_range(a, b, c, cell_origin, self%size, real(first_ref, c_float), &
                                                     real(last_ref, c_float), i, steps, j_first, j_last)
                if (j_first > j_last) cycle
                j_from = j_first
                if (i == i_start) j_from = max(j_start, j_first)
                do j = j_from, j_last
                    call sample_point(a, b, c, cell_origin, self%size, i, j, steps, point, ref_cell)
                    cell = ref_cell - cell_offset
                    if (present(spent)) spent = spent + 1
                    if (all(cell >= first) .and. all(cell <= last)) then
                        if (adding) then
                            call put(cell, stored_normal, stored_color, face)
                        else
                            call take(cell, face)
                        end if
                    end if
                    if (present(budget)) then
                        if (present(spent)) then
                            if (spent >= budget) then
                                if (j < j_last) then
                                    position = stamp_state(triangle, i, j + 1)
                                else if (i < steps) then
                                    position = stamp_state(triangle, i + 1, 0)
                                else
                                    position = stamp_state(triangle + 1, 0, 0)
                                end if
                                if (present(state)) state = position
                                return
                            end if
                        end if
                    end if
                end do
            end do
        end do
        if (present(state)) state = stamp_state(triangle_count + 1, 0, 0)
        if (present(done)) done = .true.

    contains

        subroutine put(cell, stored_normal, stored_color, face)
            integer, intent(in) :: cell(3)
            integer(c_int8_t), intent(in) :: stored_normal(3), stored_color(3)
            real(c_float), intent(in) :: face(3)
            integer :: x, y, z, slot
            integer(c_int32_t) :: key

            x = cell(1)
            y = cell(2)
            z = cell(3)
            if (self%refs(x, y, z) < 127_c_int8_t) self%refs(x, y, z) = self%refs(x, y, z) + 1_c_int8_t
            if (self%kind(x, y, z) == EMPTY) then
                call mark_dirty(self, cell)
                self%kind(x, y, z) = ONE_SIDED
                self%normal(:, x, y, z) = stored_normal
                self%color(:, x, y, z) = stored_color
                ! Die Sonnensicht rechnet der nächste Durchgang (light_sun.f90); bis dahin bekommt das Voxel keine Sonne.
                self%sun(x, y, z) = NO_SUN
                self%filled = self%filled + 1
            else if (dot_product(real(self%normal(:, x, y, z), c_float), face) < -60.0_c_float) then
                ! Eine zweite Fläche, die in die Gegenrichtung zeigt: eine dünne Wand mit beiden Seiten in
                ! diesem Voxel. Sie hält Strahlen aus beiden Richtungen auf.
                if (self%kind(x, y, z) == ONE_SIDED) then
                    self%kind(x, y, z) = TWO_SIDED
                    ! Die erste Gegenfläche wird gemerkt: Fällt die erste Fläche fort, tritt sie an ihre Stelle.
                    call put_opposite(self, cell_key(self, cell), 1_c_int8_t, stored_normal, stored_color, 0_c_int8_t)
                    call mark_dirty(self, cell)
                else
                    ! Alle Gegenflächen zählen mit, auch wenn sie sich in ihrer Richtung untereinander unterscheiden.
                    slot = opposite_slot(self, cell_key(self, cell))
                    if (slot > 0) then
                        if (self%opposite_refs(slot) < self%refs(x, y, z)) &
                            self%opposite_refs(slot) = self%opposite_refs(slot) + 1_c_int8_t
                    end if
                end if
            end if
        end subroutine put

        ! Nimmt eine eingetragene Fläche heraus; face ist ihre Normale, so wie add_triangles sie eingetragen hat.
        ! Jedes Voxel kommt danach in den Zustand, den es ohne diese Fläche hätte: Die Zählung sinkt, und Art,
        ! Normale und Farbe folgen den verbleibenden Flächen.
        subroutine take(cell, face)
            integer, intent(in) :: cell(3)
            real(c_float), intent(in) :: face(3)
            integer :: x, y, z, slot
            integer(c_int32_t) :: key
            logical :: opposing

            x = cell(1)
            y = cell(2)
            z = cell(3)
            ! Ein voller Zähler (127) zählt nicht mehr herunter: Wie oft darüber hinaus eingetragen wurde, weiß
            ! niemand; das Voxel bleibt dann lieber stehen.
            if (self%refs(x, y, z) <= 0_c_int8_t .or. self%refs(x, y, z) == 127_c_int8_t) return
            ! Zeigt die herausgenommene Fläche in die Gegenrichtung der gemerkten ersten?
            opposing = self%kind(x, y, z) == TWO_SIDED .and. &
                       dot_product(real(self%normal(:, x, y, z), c_float), face) < -60.0_c_float
            key = cell_key(self, cell)
            self%refs(x, y, z) = self%refs(x, y, z) - 1_c_int8_t
            if (opposing) then
                slot = opposite_slot(self, key)
                if (slot > 0) then
                    if (self%opposite_refs(slot) > 0_c_int8_t) self%opposite_refs(slot) = self%opposite_refs(slot) - 1_c_int8_t
                    if (self%opposite_refs(slot) == 0_c_int8_t) then
                        ! Die Gegenfläche ist ganz fort: Das Voxel ist wieder einseitig wie vor ihr.
                        self%kind(x, y, z) = ONE_SIDED
                        call drop_opposite(self, slot)
                        call mark_dirty(self, cell)
                    end if
                end if
            else if (self%kind(x, y, z) == TWO_SIDED) then
                ! Fällt die erste Fläche ganz fort, tritt die gemerkte Gegenfläche an ihre Stelle. Danach zählen die
                ! übrigen Eintragungen als ihre; eine dritte eigene Fläche im selben Voxel merkt sich das Feld nicht.
                slot = opposite_slot(self, key)
                if (slot > 0) then
                    if (self%refs(x, y, z) == self%opposite_refs(slot)) then
                        self%kind(x, y, z) = ONE_SIDED
                        self%normal(:, x, y, z) = self%opposite_normal(:, slot)
                        self%color(:, x, y, z) = self%opposite_color(:, slot)
                        ! Mit ihr wird ihre Sonnensicht die vordere (bis der nächste Durchgang sie neu rechnet).
                        self%sun(x, y, z) = int(nint(real(self%opposite_sun(slot), c_float) * 255.0_c_float &
                                                     / real(BACK_SUN_STEPS, c_float)) - 128, c_int8_t)
                        call drop_opposite(self, slot)
                        call mark_dirty(self, cell)
                    end if
                end if
            end if
            if (self%refs(x, y, z) == 0_c_int8_t) then
                self%kind(x, y, z) = EMPTY
                self%normal(:, x, y, z) = 0_c_int8_t
                self%color(:, x, y, z) = 0_c_int8_t
                self%sun(x, y, z) = NO_SUN
                slot = opposite_slot(self, key)
                if (slot > 0) call drop_opposite(self, slot)
                self%filled = self%filled - 1
                call mark_dirty(self, cell)
            end if
        end subroutine take

    end subroutine stamp

    ! Rückt das Gitter um offset Voxel je Achse (das Fenster folgt der Kamera): Die Ecke wandert um offset mal die
    ! Kantenlänge, was im Überlapp lag, liegt danach an derselben Stelle der Welt, was hinausfällt, ist fort, und die
    ! neuen Voxel sind leer, bis der Aufrufer dort einträgt (add_triangles mit low und high). Fünf Felder werden ohne
    ! Füllung neu angelegt, der Überlapp in einem Durchgang über die Zielschichten hinüberkopiert (Quelle und Ziel sind
    ! verschiedene Felder) und nur die neuen Streifen geleert; die Byte sind dieselben wie beim Anlegen und Kopieren.
    ! Offene geänderte Quader rücken mit (was seit dem letzten clean eingetragen wurde, muss auch nach dem Rücken noch
    ! zur Karte), dazu kommen die neuen Streifen.
    subroutine shift(self, offset)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: offset(3)

        integer :: from_low(3), from_high(3), to_low(3), to_high(3), axis, x, y, z, box, kept
        integer(c_int8_t), allocatable :: kind(:, :, :), refs(:, :, :), sun(:, :, :), normal(:, :, :, :), color(:, :, :, :)
        logical :: many

        if (.not. self%ready .or. all(offset == 0)) return
        self%origin = self%origin + real(offset, c_float) * self%size
        ! Alte Nummer i liegt nach dem Rücken bei i - offset.
        from_low = max(1, 1 + offset)
        from_high = min(self%counts, self%counts + offset)
        if (all(from_high >= from_low)) then
            to_low = from_low - offset
            to_high = from_high - offset
            allocate (kind, mold=self%kind)
            allocate (refs, mold=self%refs)
            allocate (sun, mold=self%sun)
            allocate (normal, mold=self%normal)
            allocate (color, mold=self%color)
            ! Je Schicht z alle fünf Felder, auf mehreren Kernen erst ab SHIFT_PARALLEL_VOXELS (darunter kostet das
            ! Anwerfen der Threads mehr als die Kopie). Jede Zelle schreibt nur sich selbst: unabhängig von der Zahl
            ! der Threads.
            many = product(int(to_high - to_low + 1, c_int64_t)) >= SHIFT_PARALLEL_VOXELS
            !$omp parallel do schedule(static) private(x, y) if(many)
            do z = to_low(3), to_high(3)
                do y = to_low(2), to_high(2)
                    do x = to_low(1), to_high(1)
                        kind(x, y, z) = self%kind(x + offset(1), y + offset(2), z + offset(3))
                        refs(x, y, z) = self%refs(x + offset(1), y + offset(2), z + offset(3))
                        sun(x, y, z) = self%sun(x + offset(1), y + offset(2), z + offset(3))
                        normal(:, x, y, z) = self%normal(:, x + offset(1), y + offset(2), z + offset(3))
                        color(:, x, y, z) = self%color(:, x + offset(1), y + offset(2), z + offset(3))
                    end do
                end do
            end do
            call move_alloc(kind, self%kind)
            call move_alloc(refs, self%refs)
            call move_alloc(sun, self%sun)
            call move_alloc(normal, self%normal)
            call move_alloc(color, self%color)
            ! Die Tabelle der Gegenflächen rückt mit denselben Nummern.
            call shift_opposite(self, offset)
            ! Offene geänderte Quader rücken mit, auf das Gitter gekappt; was ganz hinausfällt, entfällt.
            kept = 0
            do box = 1, self%dirty_count
                to_low = max(1, self%dirty_low(:, box) - offset)
                to_high = min(self%counts, self%dirty_high(:, box) - offset)
                if (any(to_high < to_low)) cycle
                kept = kept + 1
                self%dirty_low(:, kept) = to_low
                self%dirty_high(:, kept) = to_high
            end do
            self%dirty_count = kept
            ! Die neuen Streifen (alle drei Achsen; y rückt die Engine nie, der Kern erlaubt es) sind leer und gelten
            ! als geändert.
            do axis = 1, 3
                call clear_new(self, axis, offset(axis))
            end do
        else
            self%kind = EMPTY
            self%refs = 0_c_int8_t
            self%normal = 0_c_int8_t
            self%color = 0_c_int8_t
            self%sun = NO_SUN
            self%sun_ready = .false.
            call forget_opposite(self)
            call mark_all_dirty(self)
        end if
        self%filled = count(self%kind /= EMPTY)
    end subroutine shift

    ! Leert den Streifen, der beim Rücken neu ins Gitter tritt (dort war keine Zelle), und merkt ihn als geändert.
    subroutine clear_new(self, axis, delta)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: axis, delta

        integer :: low(3), high(3)

        low = 1
        high = self%counts
        if (delta > 0) then
            low(axis) = max(1, self%counts(axis) - delta + 1)
        else
            high(axis) = min(self%counts(axis), -delta)
        end if
        if (any(high < low)) return
        self%kind(low(1):high(1), low(2):high(2), low(3):high(3)) = EMPTY
        self%refs(low(1):high(1), low(2):high(2), low(3):high(3)) = 0_c_int8_t
        self%normal(:, low(1):high(1), low(2):high(2), low(3):high(3)) = 0_c_int8_t
        self%color(:, low(1):high(1), low(2):high(2), low(3):high(3)) = 0_c_int8_t
        self%sun(low(1):high(1), low(2):high(2), low(3):high(3)) = NO_SUN
        call mark_box(self, low, high)
    end subroutine clear_new

    ! Schickt einen Strahl von origin in Richtung direction (Länge 1) durch das Gitter. hit: Er trifft eine Fläche
    ! von vorn; distance ist der Weg dorthin, normal ihre Normale (dem Strahl zugewandt), color ihre Farbe. Das
    ! Voxel, in dem der Strahl beginnt, zählt nicht. Auch die Rückseite einer Fläche hält den Strahl auf;
    ! from_behind meldet dann, dass er sie von hinten getroffen hat.
    pure subroutine trace(self, origin, direction, hit, distance, normal, color, from_behind)
        class(voxel_field), intent(in) :: self
        real(c_float), intent(in) :: origin(3), direction(3)
        logical, intent(out) :: hit
        real(c_float), intent(out) :: distance, normal(3), color(3)
        logical, intent(out), optional :: from_behind

        real(c_float) :: place(3), next(3), stride(3), facing
        integer :: cell(3), way(3), axis, step

        hit = .false.
        distance = 0.0_c_float
        normal = 0.0_c_float
        color = 0.0_c_float
        if (present(from_behind)) from_behind = .false.
        place = (origin - self%origin) / self%size
        cell = floor(place) + 1
        if (any(cell < 1) .or. any(cell > self%counts)) return
        do axis = 1, 3
            if (abs(direction(axis)) < 1.0e-8_c_float) then
                way(axis) = 0
                stride(axis) = huge(1.0_c_float)
                next(axis) = huge(1.0_c_float)
            else
                way(axis) = merge(1, -1, direction(axis) > 0.0_c_float)
                stride(axis) = 1.0_c_float / abs(direction(axis))
                ! Weg bis zur nächsten Voxelgrenze entlang dieser Achse, in Voxelbreiten.
                next(axis) = (real(cell(axis) - merge(0, 1, way(axis) > 0), c_float) - place(axis)) / direction(axis)
            end if
        end do
        do step = 1, MAX_STEPS
            axis = minloc(next, dim=1)
            distance = next(axis)
            next(axis) = next(axis) + stride(axis)
            cell(axis) = cell(axis) + way(axis)
            if (cell(axis) < 1 .or. cell(axis) > self%counts(axis)) return
            if (self%kind(cell(1), cell(2), cell(3)) == EMPTY) cycle
            normal = real(self%normal(:, cell(1), cell(2), cell(3)), c_float) / 127.0_c_float
            facing = dot_product(normal, direction)
            if (facing > 0.0_c_float) then
                if (present(from_behind)) from_behind = self%kind(cell(1), cell(2), cell(3)) == ONE_SIDED
                normal = -normal
            end if
            hit = .true.
            distance = distance * self%size
            color = real(int(self%color(:, cell(1), cell(2), cell(3))) + 128, c_float) / 255.0_c_float
            return
        end do
    end subroutine trace

    ! Strahl für das Licht: wie trace, aber die Rückseite eines einseitigen Voxels hält ihn nicht auf, er läuft
    ! weiter. Ein freier Messpunkt sieht eine solche Rückseite meist an einer Kante, die die Voxel verdicken (die
    ! Fläche dahinter liegt im selben Voxel wie die Kante), nicht im Inneren eines Körpers. first, first_distance und first_behind melden
    ! trotzdem den ersten Treffer wie trace (from_behind): Daran entscheidet sich weiter, ob ein Messpunkt steckt.
    ! hit, distance, normal, color: die Fläche, deren Licht der Strahl sieht; sun: Sonnensicht der getroffenen Seite
    ! (0 bis 1; die Rückseite eines zweiseitigen Voxels aus der Tabelle der Gegenflächen).
    pure subroutine trace_light(self, origin, direction, first, first_distance, first_behind, hit, distance, normal, &
                                color, sun)
        class(voxel_field), intent(in) :: self
        real(c_float), intent(in) :: origin(3), direction(3)
        logical, intent(out) :: first, first_behind, hit
        real(c_float), intent(out) :: first_distance, distance, normal(3), color(3), sun

        real(c_float) :: place(3), next(3), stride(3), along
        integer :: cell(3), way(3), axis, step
        logical :: behind

        first = .false.
        first_behind = .false.
        first_distance = 0.0_c_float
        hit = .false.
        distance = 0.0_c_float
        normal = 0.0_c_float
        color = 0.0_c_float
        sun = 0.0_c_float
        place = (origin - self%origin) / self%size
        cell = floor(place) + 1
        if (any(cell < 1) .or. any(cell > self%counts)) return
        do axis = 1, 3
            if (abs(direction(axis)) < 1.0e-8_c_float) then
                way(axis) = 0
                stride(axis) = huge(1.0_c_float)
                next(axis) = huge(1.0_c_float)
            else
                way(axis) = merge(1, -1, direction(axis) > 0.0_c_float)
                stride(axis) = 1.0_c_float / abs(direction(axis))
                next(axis) = (real(cell(axis) - merge(0, 1, way(axis) > 0), c_float) - place(axis)) / direction(axis)
            end if
        end do
        do step = 1, MAX_STEPS
            axis = minloc(next, dim=1)
            along = next(axis)
            next(axis) = next(axis) + stride(axis)
            cell(axis) = cell(axis) + way(axis)
            if (cell(axis) < 1 .or. cell(axis) > self%counts(axis)) return
            if (self%kind(cell(1), cell(2), cell(3)) == EMPTY) cycle
            normal = real(self%normal(:, cell(1), cell(2), cell(3)), c_float) / 127.0_c_float
            behind = dot_product(normal, direction) > 0.0_c_float
            if (.not. first) then
                first = .true.
                first_distance = along * self%size
                first_behind = behind .and. self%kind(cell(1), cell(2), cell(3)) == ONE_SIDED
            end if
            if (behind .and. self%kind(cell(1), cell(2), cell(3)) == ONE_SIDED) cycle
            hit = .true.
            distance = along * self%size
            color = real(int(self%color(:, cell(1), cell(2), cell(3))) + 128, c_float) / 255.0_c_float
            if (behind) then
                normal = -normal
                sun = self%back_sun(cell)
            else
                sun = real(int(self%sun(cell(1), cell(2), cell(3))) + 128, c_float) / 255.0_c_float
            end if
            return
        end do
    end subroutine trace_light

    ! Sonnensicht der Rückseite (Gegenfläche) eines zweiseitigen Voxels, 0 bis 1; ohne Gegenfläche 0.
    pure function back_sun(self, cell) result(sun)
        class(voxel_field), intent(in) :: self
        integer, intent(in) :: cell(3)
        real(c_float) :: sun

        integer :: slot

        sun = 0.0_c_float
        slot = opposite_slot(self, cell_key(self, cell))
        if (slot > 0) sun = real(self%opposite_sun(slot), c_float) / real(BACK_SUN_STEPS, c_float)
    end function back_sun

    ! Übernimmt, was ein Durchgang der Sonnensicht (light_sun.f90) für die Schicht z gerechnet hat: je Voxel die
    ! Sonnensicht der Vorderseite (0 bis 255) und der Rückseite (0 bis BACK_SUN_STEPS, nur zweiseitige); -1 lässt den
    ! Wert, wie er ist (keine Stelle gezählt). Was sich ändert, gilt als geändert (mark_dirty).
    subroutine set_surface_layer(self, z, front, back)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: z, front(:, :), back(:, :)

        integer :: x, y
        logical :: changed

        do y = 1, self%counts(2)
            do x = 1, self%counts(1)
                call set_surface_at(self, x, y, z, front(x, y), back(x, y), changed)
                if (changed) call mark_dirty(self, [x, y, z])
            end do
        end do
    end subroutine set_surface_layer

    ! Dasselbe für den Quader von low bis high auf einmal, beide Werte je Voxel in einer Zahl (pack_surface, mit den
    ! Nummern des Quaders): So übernimmt die Engine einen ganzen Satz, wenn er vollständig ist. Die Schichten
    ! laufen auf mehreren Kernen; was sich ändert, hängt nicht davon ab.
    subroutine set_surface_block(self, low, high, packed)
        class(voxel_field), intent(inout) :: self
        integer, intent(in) :: low(3), high(3)
        integer(c_int16_t), intent(in) :: packed(low(1):, low(2):, low(3):)

        integer, allocatable :: layer_low(:, :), layer_high(:, :)
        integer :: x, y, z
        logical :: changed

        if (any(high < low)) return
        allocate (layer_low(3, low(3):high(3)), layer_high(3, low(3):high(3)))
        !$omp parallel do schedule(static) private(x, y, changed) if (high(3) > low(3))
        do z = low(3), high(3)
            layer_low(:, z) = self%counts
            layer_high(:, z) = 0
            do y = low(2), high(2)
                do x = low(1), high(1)
                    if (packed(x, y, z) == 0_c_int16_t) cycle
                    call set_surface_at(self, x, y, z, modulo(int(packed(x, y, z)), 257) - 1, int(packed(x, y, z)) / 257 - 1, &
                                        changed)
                    if (changed) then
                        layer_low(:, z) = min(layer_low(:, z), [x, y, z])
                        layer_high(:, z) = max(layer_high(:, z), [x, y, z])
                    end if
                end do
            end do
        end do
        do z = low(3), high(3)
            if (any(layer_high(:, z) < layer_low(:, z))) cycle
            call mark_box(self, layer_low(:, z), layer_high(:, z))
        end do
    end subroutine set_surface_block

    ! front (-1 bis 255) und back (-1 bis BACK_SUN_STEPS) in einer Zahl für set_surface_block; 0 heißt: nichts.
    elemental integer(c_int16_t) function pack_surface(front, back) result(packed)
        integer, intent(in) :: front, back

        packed = int(front + 1 + 257 * (back + 1), c_int16_t)
    end function pack_surface

    ! Ein Voxel von set_surface_layer und set_surface_block; changed: ein Byte hat sich geändert.
    subroutine set_surface_at(self, x, y, z, front, back, changed)
        type(voxel_field), intent(inout) :: self
        integer, intent(in) :: x, y, z, front, back
        logical, intent(out) :: changed

        integer :: slot
        integer(c_int8_t) :: stored

        changed = .false.
        if (self%kind(x, y, z) == EMPTY) return
        if (front >= 0) then
            stored = int(front - 128, c_int8_t)
            if (self%sun(x, y, z) /= stored) then
                self%sun(x, y, z) = stored
                changed = .true.
            end if
        end if
        if (back >= 0 .and. self%kind(x, y, z) == TWO_SIDED) then
            slot = opposite_slot(self, cell_key(self, [x, y, z]))
            if (slot > 0) then
                stored = int(back, c_int8_t)
                if (self%opposite_sun(slot) /= stored) then
                    self%opposite_sun(slot) = stored
                    changed = .true.
                end if
            end if
        end if
    end subroutine set_surface_at

    ! Normale (Länge 1) des Dreiecks a, b, c, so wie stamp sie einträgt; kept falsch für Dreiecke ohne Fläche und
    ! Splitter (dieselbe relative Grenze wie im Vorberechner und im Kollisionsnetz).
    pure subroutine triangle_face(a, b, c, face, kept)
        real(c_float), intent(in) :: a(3), b(3), c(3)
        real(c_float), intent(out) :: face(3)
        logical, intent(out) :: kept

        real(c_float) :: length, longest

        face = [(b(2) - a(2)) * (c(3) - a(3)) - (b(3) - a(3)) * (c(2) - a(2)), &
                (b(3) - a(3)) * (c(1) - a(1)) - (b(1) - a(1)) * (c(3) - a(3)), &
                (b(1) - a(1)) * (c(2) - a(2)) - (b(2) - a(2)) * (c(1) - a(1))]
        length = norm2(face)
        longest = max(dot_product(b - a, b - a), dot_product(c - a, c - a), dot_product(c - b, c - b))
        kept = .not. (length < 1.0e-12_c_float .or. length < 1.0e-6_c_float * longest)
        if (kept) face = face / length
    end subroutine triangle_face

    ! Schritte je Kante, mit denen stamp ein Dreieck abtastet: Die Punkte liegen enger als ein halbes Voxel.
    pure integer function lattice_steps(a, b, c, size) result(steps)
        real(c_float), intent(in) :: a(3), b(3), c(3), size

        steps = max(1, ceiling(2.0_c_float * max(norm2(b - a), norm2(c - a), norm2(c - b)) / size))
    end function lattice_steps

    ! Licht des Himmels aus Richtung d (Länge 1), wie sky_gradient in shaders/lighting.glsl; ohne Himmel das
    ! gleichmäßige Umgebungslicht.
    pure function sky_radiance(sky, d) result(color)
        type(sky_light), intent(in) :: sky
        real(c_float), intent(in) :: d(3)
        real(c_float) :: color(3)

        real(c_float) :: t

        if (sky%atmosphere) then
            color=supply_radiance(sky%radiance,d)
        else if (.not. sky%sky) then
            color = sky%ambient
        else if (d(2) >= 0.0_c_float) then
            color = sky%horizon + (sky%zenith - sky%horizon) * d(2)**0.45_c_float
        else
            t = min(max(-d(2) / 0.12_c_float, 0.0_c_float), 1.0_c_float)
            t = t * t * (3.0_c_float - 2.0_c_float * t)
            color = sky%horizon + (sky%ground - sky%horizon) * t
        end if
    end function sky_radiance

    ! Orakel der Modultests für die Kerne in light_compute (relight_rays.comp, relight_gather.comp); die Engine ruft
    ! es nicht. Rechnet für die Messpunkte list (Nummern im Gitter, x am schnellsten, ab 1) eine neue Runde. light hält das
    ! Licht aller Messpunkte (Farbe, Richtung +x -x +y -y +z -z, Gitter) und wird nur gelesen; fresh (Farbe, Richtung,
    ! Stelle in list) bekommt, was die Strahlen dieser Runde ergeben.
    ! Die Strahlrichtungen sind fest: Jeder Messpunkt hat RAY_SETS Sätze von je RAYS_PER_PROBE Richtungen, jeder Satz
    ! anders gedreht und jeder Messpunkt anders als sein Nachbar. set nennt je Stelle in list, welcher Satz dran ist.
    ! Derselbe Satz ergibt bei gleichem Licht immer dasselbe; der Aufrufer mittelt über die Sätze. So steht das Bild
    ! bei stehendem Licht still und folgt wanderndem Licht stetig statt verrauscht.
    ! Ein Messpunkt, von dem aus die nächste Fläche eine Rückseite ist, steckt unter dem Boden, in einem Körper oder
    ! außerhalb eines Baus, der nur Innenseiten hat. Er sähe Licht, das an seinem Ort niemand sieht, und trüge es
    ! beim Mischen durch die Wand. buried sagt, welche Messpunkte so stecken (der Aufrufer entscheidet das über
    ! mehrere Runden, damit es nicht hin und her kippt); ein solcher übernimmt den Mittelwert seiner freien
    ! Nachbarn. now_buried meldet den Befund dieser Runde je Stelle in list. Für das Licht läuft ein Strahl durch die
    ! Rückseite eines einseitigen Voxels hindurch (trace_light); für „steckt“ zählt sie weiter als erster Treffer.
    ! Die Sonne an der getroffenen Fläche kommt aus der Sonnensicht ihres Voxels (light_sun.f90), ohne Schattenstrahl.
    ! Jeder Messpunkt für sich: Verschiedene Bereiche von list dürfen gleichzeitig laufen.
    pure subroutine relight_probes(field, sky, origin, spacing, light, buried, list, set, fresh, now_buried)
        type(voxel_field), intent(in) :: field
        type(sky_light), intent(in) :: sky
        real(c_float), intent(in) :: origin(3), spacing(3)
        real(c_float), contiguous, intent(in) :: light(:, :, :, :, :)
        logical, contiguous, intent(in) :: buried(:, :, :)
        integer, intent(in) :: list(:), set(:)
        real(c_float), intent(out) :: fresh(:, :, :)
        logical, intent(out) :: now_buried(:)

        integer, parameter :: STEPS(3, 6) = reshape([1, 0, 0, -1, 0, 0, 0, 1, 0, 0, -1, 0, 0, 0, 1, 0, 0, -1], [3, 6])
        real(c_float) :: nearest_front, nearest_behind, rotation(3, 3), first_distance, sun
        logical :: first, first_behind
        integer :: free_neighbours, side(3)

        ! Goldener Winkel: Punkte auf einer Spirale um die Kugel liegen damit gleichmäßig.
        real(c_float), parameter :: GOLDEN_ANGLE = 2.39996323_c_float
        real(c_float), parameter :: AXES(3, 6) = reshape([1.0, 0.0, 0.0, -1.0, 0.0, 0.0, 0.0, 1.0, 0.0, &
                                                           0.0, -1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, -1.0], [3, 6])
        real(c_float) :: place(3), direction(3), height, around, radius, distance, normal(3), color(3), radiance(3)
        real(c_float) :: gathered(3, 6), arriving(3), at(3), shade_distance, shade_normal(3), shade_color(3), weight
        integer :: counts(3), entry, probe, i, j, k, ray, face, near(3), axis
        logical :: hit, shaded
        integer :: lamp
        real(c_float) :: toward(3), length, squared, contribution(3)

        counts = [size(light, 3), size(light, 4), size(light, 5)]
        do entry = 1, size(list)
            probe = list(entry) - 1
            i = modulo(probe, counts(1)) + 1
            j = modulo(probe / counts(1), counts(2)) + 1
            k = probe / (counts(1) * counts(2)) + 1
            place = origin + spacing * real([i, j, k] - 1, c_float)
            rotation = ray_rotation(list(entry), max(set(entry), 0))
            gathered = 0.0_c_float
            nearest_front = huge(1.0_c_float)
            nearest_behind = huge(1.0_c_float)
            ! Ein negativer Satz heißt: nicht rechnen, nur aus den Nachbarn auffüllen (für Messpunkte, die sicher stecken).
            do ray = 1, merge(RAYS_PER_PROBE, 0, set(entry) >= 0)
                height = 1.0_c_float - 2.0_c_float * (real(ray, c_float) - 0.5_c_float) / real(RAYS_PER_PROBE, c_float)
                radius = sqrt(max(1.0_c_float - height * height, 0.0_c_float))
                around = GOLDEN_ANGLE * real(ray, c_float)
                direction = matmul(rotation, [radius * cos(around), height, radius * sin(around)])
                call field%trace_light(place, direction, first, first_distance, first_behind, hit, distance, normal, &
                                       color, sun)
                if (first .and. first_behind) nearest_behind = min(nearest_behind, first_distance)
                if (first .and. .not. first_behind) nearest_front = min(nearest_front, first_distance)
                if (hit) then
                    ! Die getroffene Fläche: Sonnenlicht nach der Sonnensicht ihres Voxels (Kosinus und Schatten, gegen
                    ! die Dreiecke gerechnet) und das Licht, das der nächste Messpunkt vor ihr aus der vorigen Runde meldet.
                    at = place + direction * distance + normal * (0.75_c_float * field%size)
                    if (field%sun_ready) then
                        arriving = sky%sun_color * sun
                    else
                        ! Noch kein ganzer Satz Sonnensicht (Anfang): Schattenstrahl durch die Voxel.
                        arriving = 0.0_c_float
                        weight = dot_product(normal, sky%sun_direction)
                        if (weight > 0.0_c_float) then
                            call field%trace(at, sky%sun_direction, shaded, shade_distance, shade_normal, shade_color)
                            if (.not. shaded) arriving = sky%sun_color * weight
                        end if
                    end if
                    do lamp = 1, sky%lamp_count
                        ! Bei einer Röhre der nächste Punkt ihrer Strecke (lamp_direction).
                        call lamp_direction(sky%lamps(:, :, lamp), at, toward, squared)
                        length = sqrt(squared)
                        if (length < 1.0e-6_c_float) cycle
                        toward = toward / length
                        contribution = relight_lamp(sky%lamps(:, :, lamp), toward, squared, normal)
                        if (.not. any(contribution > 0.0_c_float)) cycle
                        call field%trace(at, toward, shaded, shade_distance, shade_normal, shade_color)
                        if (shaded) then
                            if (shade_distance < length) cycle
                        end if
                        arriving = arriving + contribution
                    end do
                    near = nint((at + normal * (0.5_c_float * minval(spacing)) - origin) / spacing) + 1
                    near = min(max(near, 1), counts)
                    do axis = 1, 3
                        face = 2 * axis - merge(1, 0, normal(axis) >= 0.0_c_float)
                        arriving = arriving + normal(axis)**2 * light(:, face, near(1), near(2), near(3))
                    end do
                    radiance = color * arriving
                else
                    radiance = sky_radiance(sky, direction)
                end if
                do face = 1, 6
                    weight = dot_product(direction, AXES(:, face))
                    if (weight > 0.0_c_float) gathered(:, face) = gathered(:, face) + radiance * weight
                end do
            end do
            ! Gleichmäßig über die Kugel verteilte Strahlen: Der Mittelwert mit dem Kosinus zur Achse, mal vier,
            ! ist das Licht, das eine Fläche mit dieser Normale erreicht (in den Einheiten des Szenen-Shaders).
            gathered = gathered * (4.0_c_float / real(RAYS_PER_PROBE, c_float))
            now_buried(entry) = nearest_behind < nearest_front .or. set(entry) < 0
            if (buried(i, j, k)) then
                gathered = 0.0_c_float
                free_neighbours = 0
                do face = 1, 6
                    side = [i, j, k] + STEPS(:, face)
                    if (any(side < 1) .or. any(side > counts)) cycle
                    if (buried(side(1), side(2), side(3))) cycle
                    gathered = gathered + light(:, :, side(1), side(2), side(3))
                    free_neighbours = free_neighbours + 1
                end do
                ! Ohne freien Nachbarn bleibt es beim bisherigen Wert, bis die Nachbarn selbst aufgefüllt sind.
                if (free_neighbours > 0) then
                    fresh(:, :, entry) = gathered / real(free_neighbours, c_float)
                else
                    fresh(:, :, entry) = light(:, :, i, j, k)
                end if
            else
                fresh(:, :, entry) = gathered
            end if
        end do
    end subroutine relight_probes

    ! Drehung der Strahlen für den Satz set des Messpunkts probe: aus beiden Nummern fest abgeleitet, für
    ! benachbarte Messpunkte und für die Sätze eines Messpunkts möglichst verschieden.
    pure function ray_rotation(probe, set) result(rotation)
        integer, intent(in) :: probe, set
        real(c_float) :: rotation(3, 3)

        real(c_float), parameter :: FULL_TURN = 6.2831853_c_float
        real(c_float) :: angle(3)

        ! Vielfache irrationaler Zahlen, auf eine Umdrehung gefaltet: gleichmäßig verteilt und ohne Wiederholung.
        angle = FULL_TURN * modulo(real(probe, c_float) * [0.7548777_c_float, 0.5698403_c_float, 0.4301597_c_float] &
                                   + real(set, c_float) * [0.3819660_c_float, 0.6180340_c_float, 0.2360680_c_float], 1.0_c_float)
        rotation = rotation_from_angles(angle)
    end function ray_rotation

    ! Dieselbe Drehung, aber aus dem Weltindex des Messpunkts (drei Zellen) statt aus seinem Platz im Gitter: Ein
    ! Gitter, das rückt, gibt einem Punkt damit dieselben Strahlen wie ein frisch angelegtes (Tiefenfeld). Für
    ! benachbarte Zellen und die Sätze eines Punkts wieder möglichst verschieden.
    pure function ray_rotation_at(cell, set) result(rotation)
        integer, intent(in) :: cell(3), set
        real(c_float) :: rotation(3, 3)

        real(c_float), parameter :: FULL_TURN = 6.2831853_c_float
        real(c_float) :: angle(3)

        ! Je Achse getrennt: Die Funktion läuft je Messpunkt und Satz, also ohne Feldkopie.
        angle(1) = FULL_TURN * modulo(real(cell(1), c_float) * 0.7548777_c_float &
                                      + real(set, c_float) * 0.3819660_c_float, 1.0_c_float)
        angle(2) = FULL_TURN * modulo(real(cell(2), c_float) * 0.5698403_c_float &
                                      + real(set, c_float) * 0.6180340_c_float, 1.0_c_float)
        angle(3) = FULL_TURN * modulo(real(cell(3), c_float) * 0.4301597_c_float &
                                      + real(set, c_float) * 0.2360680_c_float, 1.0_c_float)
        rotation = rotation_from_angles(angle)
    end function ray_rotation_at

    pure function rotation_from_angles(angle) result(rotation)
        real(c_float), intent(in) :: angle(3)
        real(c_float) :: rotation(3, 3)

        real(c_float) :: c(3), s(3)

        c = cos(angle)
        s = sin(angle)
        rotation(:, 1) = [c(2) * c(3), c(2) * s(3), -s(2)]
        rotation(:, 2) = [s(1) * s(2) * c(3) - c(1) * s(3), s(1) * s(2) * s(3) + c(1) * c(3), s(1) * c(2)]
        rotation(:, 3) = [c(1) * s(2) * c(3) + s(1) * s(3), c(1) * s(2) * s(3) - s(1) * c(3), c(1) * c(2)]
    end function rotation_from_angles

end module light_field
