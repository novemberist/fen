! Fertige Lichtlisten: Schichtzellen, durchgehende Säulen und höchstens zwölf gemeinsame weite Lichter.
! Wörter 1..8: Unterkante (real), Datensatzanfang, Indexanfang, benutzte Wörter,
! Zahl weiter Lichter, Listenindizes, berührte Köpfe mit Modus in Bits 16..17, CPU-Verzeichnisanfang (int32-Bits).
! Wörter 9..20 enthalten gemeinsame Datensatzindizes; danach Schicht- und Säulenköpfe (Anfang, Anzahl).
! Offsets sind nullbasiert. Das CPU-Verzeichnis am Pufferende wird nicht hochgeladen.
module light_cells
    use, intrinsic :: iso_c_binding, only: c_float, c_double, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: fill_light_data, light_set_near, light_word, light_data_used, light_upload_words
    public :: light_layout, light_touched_count, light_cell_list, light_layers_listed
    public :: light_set_incidence, light_set_falloff, light_set_baked, light_baked_on, light_flags
    public :: light_set_tube, light_set_tube_off, light_tube_on, light_tube_ends
    public :: light_set_wave, light_wave_on, light_wave_values, light_wave_advance, light_wave_time
    public :: light_set_stage, light_stage_of, light_stages_clear
    public :: light_set_layers, light_layers_of

    integer, parameter, public :: MAX_LIGHTS = 1024
    integer, parameter, public :: CELLS_PER_SIDE = 64
    ! 16 Werte bis zu den Kennzeichen (darin ab Bit 8 die ausgelassenen Lichtebenen), dahinter die sechs Werte der
    ! Lichtwelle und zwei freie Plätze.
    integer, parameter, public :: LIGHT_FLOATS = 24
    ! Kantenlänge einer Zelle; das Gitter reicht damit 128 Einheiten um die Kamera.
    real(c_float), parameter, public :: CELL_SIZE = 4.0_c_float
    integer, parameter, public :: CELL_HEADER_WORDS = 2
    integer, parameter, public :: MAX_WIDE_LIGHTS = 12
    integer, parameter, public :: LIGHT_HEADER_WORDS = 8 + MAX_WIDE_LIGHTS
    ! Kameraunabhängig: erst über 104 Welteinheiten weit; Röhrenlänge ändert die Klasse nicht.
    real(c_float), parameter, public :: WIDE_LIGHT_RANGE = 104.0_c_float
    integer, parameter, public :: CELL_WORDS = CELLS_PER_SIDE * CELLS_PER_SIDE * CELL_HEADER_WORDS
    ! Acht Schichten zu drei Einheiten; offene äußere Schichten, sechs innere Stockwerke.
    integer, parameter, public :: HEIGHT_LAYERS = 8
    real(c_float), parameter, public :: LAYER_HEIGHT = 3.0_c_float
    ! Absolute Schranke: jedes Licht höchstens einmal je endgültiger Liste. Keine feste Reservierung.
    integer, parameter, public :: MAX_LIGHT_INDICES = MAX_LIGHTS * (HEIGHT_LAYERS + 1) * CELLS_PER_SIDE**2
    ! Anfangsvorrat, keine Obergrenze: Köpfe, Datensätze und 8192 Indizes.
    integer, parameter, public :: LIGHT_GPU_WORDS = LIGHT_HEADER_WORDS + (HEIGHT_LAYERS + 1) * CELL_WORDS &
                                                  + MAX_LIGHTS * LIGHT_FLOATS + 8192
    integer, parameter, public :: LIGHT_DATA_SIZE = LIGHT_GPU_WORDS + (HEIGHT_LAYERS + 1) * CELLS_PER_SIDE**2
    ! Wiederverwendbarer serieller Arbeitsraum. Nur berührte Zähler werden zurückgesetzt.
    integer, allocatable, save :: counts(:), cursor(:), touched(:), hits(:)
    real(c_float), allocatable, save :: height_distance(:)
    logical, allocatable, save :: height_inside(:)
    integer, save :: local_layers(CELLS_PER_SIDE**2) = 0

    ! Nahwert je Licht für den linearen Abfall der festen Pipeline. Er gehört nur zu dem Datensatz, den der Shader
    ! liest: Die übrigen Wege rechnen ihren Abfall ohne ihn. api_light_create und api_light_remove setzen ihn auf 0.
    real(c_float), save :: near_distance(MAX_LIGHTS) = 0.0_c_float

    ! Kennzeichen je Licht: Bit 1 Einfallswinkel aus (die Lampe beleuchtet auch Flächen, die von ihr abgewandt
    ! stehen), Bit 2 Abfallkurve smooth (1 - 3s² + 2s³ mit s = Abstand/Reichweite statt 1/(1+d²) mit weichem
    ! Fenster), Bit 4 Lichtwelle (set-light-wave), Bit 8 Röhrenlicht (set-light-tube), Bit 16 in der Lichtkarte
    ! gebacken (set-light-baked). Ohne die Angabe bleiben alle falsch.
    integer, parameter, public :: LIGHT_NO_INCIDENCE = 1, LIGHT_SMOOTH_FALLOFF = 2
    integer, parameter, public :: LIGHT_WAVE = 4, LIGHT_TUBE = 8, LIGHT_BAKED = 16
    logical, save :: no_incidence(MAX_LIGHTS) = .false.
    logical, save :: smooth_falloff(MAX_LIGHTS) = .false.
    ! Das Licht steckt schon in den Lichtkarten der Flächen. Das Bild lässt es dann auf Flächen mit Lichtkarte aus und
    ! beleuchtet nur, was keine hat (Figuren, Deko, bewegte Türen). Vorberechner und Laufzeitlicht lesen das
    ! Kennzeichen nicht.
    logical, save :: baked(MAX_LIGHTS) = .false.

    ! Röhrenlicht: Licht entlang der Strecke von tube_start nach tube_end. Ein Licht ohne
    ! die Angabe ist ein Punktlicht an seinem Ort; eine Strecke der Länge 0 rechnet genau wie dieses.
    real(c_float), save :: tube_start(3, MAX_LIGHTS) = 0.0_c_float
    real(c_float), save :: tube_end(3, MAX_LIGHTS) = 0.0_c_float
    logical, save :: is_tube(MAX_LIGHTS) = .false.

    ! Lichtwelle: sechs Werte je Licht in der Reihenfolge von WAVE_*. Ohne die Angabe 0.
    integer, parameter, public :: WAVE_DISTANCE_FREQUENCY = 1, WAVE_DISTANCE_SPEED = 2, WAVE_DISTANCE_DEPTH = 3
    integer, parameter, public :: WAVE_ANGLE_COUNT = 4, WAVE_ANGLE_SPEED = 5, WAVE_ANGLE_DEPTH = 6
    real(c_float), save :: wave_values(6, MAX_LIGHTS) = 0.0_c_float
    logical, save :: has_wave(MAX_LIGHTS) = .false.
    ! Zeit des Bildes für die Welle (Sekunden, doppelt genau aufsummiert); engine_advance_animations rückt sie vor.
    real(c_double), save :: wave_clock = 0.0_c_double

    ! Bühne je Licht (0 die Welt, 1..15 eine Bühne). fill_light_data nimmt nur die Lichter der gewünschten Bühne
    ! (Vorgabe 0); ohne Licht auf einer Bühne fragt es nicht (staged_lights == 0).
    integer, save :: lamp_stage(MAX_LIGHTS) = 0
    integer, save :: staged_lights = 0

    ! Lichtebenen. Ein Licht wirkt auf eine Entity, wenn sich ihre Masken überschneiden (Bit k-1 ist Ebene k). Vorgabe
    ! des Lichts: alle Ebenen (wie Godots light_cull_mask). Abgelegt wird die Ergänzung (die Ebenen, die das Licht
    ! auslässt), damit ohne Angabe 0 im Datensatz steht.
    integer, parameter, public :: LIGHT_LAYER_COUNT = 8  ! wie LAYER_BITS in entities.f90 und 255u in lamps.glsl
    integer, parameter, public :: ALL_LIGHT_LAYERS = 2**LIGHT_LAYER_COUNT - 1
    integer, save :: excluded_layers(MAX_LIGHTS) = 0
    ! Die ausgelassenen Ebenen stehen im Wort der Kennzeichen ab diesem Bit (lamps.glsl liest das Wort ohnehin, die
    ! Prüfung kostet so keinen weiteren Speicherzugriff); Bit LAYERED_BIT von Kopfwort 7 sagt, dass ein Licht der Reihe
    ! Ebenen auslässt (sonst überspringt mesh.frag die Prüfung, light_layers_listed).
    integer, parameter :: LAYER_FLAG_SHIFT = 8
    integer, parameter :: LAYERED_BIT = 18

contains

    ! Stellt das Licht light (ab 1) auf die Bühne stage (0 die Welt). Ein Licht auf einer Bühne leuchtet nur in deren
    ! Ansichten; die Welt (Bild, Schattenfelder, Laufzeitlicht, Vorberechnen, Flares) lässt es aus.
    subroutine light_set_stage(light, stage)
        integer, intent(in) :: light, stage

        if (light < 1 .or. light > MAX_LIGHTS) return
        if (lamp_stage(light) /= 0) staged_lights = staged_lights - 1
        lamp_stage(light) = max(stage, 0)
        if (lamp_stage(light) /= 0) staged_lights = staged_lights + 1
    end subroutine light_set_stage

    ! Bühne des Lichts light (ab 1); 0 die Welt, auch außerhalb des Bereichs.
    pure function light_stage_of(light) result(stage)
        integer, intent(in) :: light
        integer :: stage

        stage = 0
        if (light >= 1 .and. light <= MAX_LIGHTS) stage = lamp_stage(light)
    end function light_stage_of

    ! Ebenen des Lichts light (ab 1) als Maske (Bit k-1: Ebene k). Bits über LIGHT_LAYER_COUNT zählen nicht;
    ! 0 heißt: das Licht wirkt auf keine Entity.
    subroutine light_set_layers(light, mask)
        integer, intent(in) :: light, mask

        if (light < 1 .or. light > MAX_LIGHTS) return
        excluded_layers(light) = ieor(iand(mask, ALL_LIGHT_LAYERS), ALL_LIGHT_LAYERS)
    end subroutine light_set_layers

    ! Ebenen des Lichts light (ab 1) als Maske; außerhalb des Bereichs alle.
    pure function light_layers_of(light) result(mask)
        integer, intent(in) :: light
        integer :: mask

        mask = ALL_LIGHT_LAYERS
        if (light >= 1 .and. light <= MAX_LIGHTS) mask = ieor(excluded_layers(light), ALL_LIGHT_LAYERS)
    end function light_layers_of

    ! Weltleeren: alle Lichter zurück in die Welt.
    subroutine light_stages_clear()
        lamp_stage = 0
        staged_lights = 0
    end subroutine light_stages_clear


    ! Einfallswinkel des Lichts an (wahr, Vorgabe) oder aus (Nummer ab 1, wie die Reihe der Lichter der Engine).
    subroutine light_set_incidence(light, on)
        integer, intent(in) :: light
        logical, intent(in) :: on

        if (light < 1 .or. light > MAX_LIGHTS) return
        no_incidence(light) = .not. on
    end subroutine light_set_incidence

    ! Abfallkurve eines Lichts: smooth (wahr) oder die Vorgabe mit 1/(1+d²) und weichem Fenster (falsch).
    subroutine light_set_falloff(light, smooth)
        integer, intent(in) :: light
        logical, intent(in) :: smooth

        if (light < 1 .or. light > MAX_LIGHTS) return
        smooth_falloff(light) = smooth
    end subroutine light_set_falloff

    ! Das Licht ist in den Lichtkarten der Flächen schon enthalten (wahr) oder wird im Bild auf allen Flächen
    ! gerechnet (falsch, Vorgabe).
    subroutine light_set_baked(light, on)
        integer, intent(in) :: light
        logical, intent(in) :: on

        if (light < 1 .or. light > MAX_LIGHTS) return
        baked(light) = on
    end subroutine light_set_baked

    ! Ob das Licht in den Lichtkarten schon steckt.
    pure function light_baked_on(light) result(on)
        integer, intent(in) :: light
        logical :: on

        on = .false.
        if (light < 1 .or. light > MAX_LIGHTS) return
        on = baked(light)
    end function light_baked_on

    ! Die Kennzeichen eines Lichts als Zahl, wie der Shader sie liest (0: keine).
    pure function light_flags(light) result(bits)
        integer, intent(in) :: light
        real(c_float) :: bits

        bits = 0.0_c_float
        if (light < 1 .or. light > MAX_LIGHTS) return
        if (no_incidence(light)) bits = bits + real(LIGHT_NO_INCIDENCE, c_float)
        if (smooth_falloff(light)) bits = bits + real(LIGHT_SMOOTH_FALLOFF, c_float)
        if (has_wave(light)) bits = bits + real(LIGHT_WAVE, c_float)
        if (is_tube(light)) bits = bits + real(LIGHT_TUBE, c_float)
        if (baked(light)) bits = bits + real(LIGHT_BAKED, c_float)
    end function light_flags

    ! Ganzzahliger Teil nach unten für die Zellnummern; sehr große Werte (eine Strecke von 1e10 Einheiten) laufen sonst
    ! beim Umwandeln in eine ganze Zahl über, und die Röhre fiele aus allen Zellen. Im Bereich der Zellen ändert die
    ! Begrenzung nichts.
    pure function cell_floor(value) result(index)
        real(c_float), intent(in) :: value
        integer :: index

        index = floor(min(max(value, -1.0e7_c_float), 1.0e7_c_float))
    end function cell_floor

    ! Macht das Licht zur Röhre: Licht entlang der Strecke von start nach finish. Der Abstand eines Punkts
    ! ist der zu ihrem nächsten Punkt, die Einfallsrichtung zeigt dorthin. Eine Strecke der Länge 0
    ! rechnet genau wie ein Punktlicht an dieser Stelle. api_light_set_cone nimmt die Röhre wieder zurück (ein Licht
    ! ist entweder Strahler oder Röhre).
    subroutine light_set_tube(light, start, finish)
        integer, intent(in) :: light
        real(c_float), intent(in) :: start(3), finish(3)

        if (light < 1 .or. light > MAX_LIGHTS) return
        tube_start(:, light) = start
        tube_end(:, light) = finish
        is_tube(light) = .true.
    end subroutine light_set_tube

    ! Wieder ein Punktlicht am eigenen Ort (die Strecke fällt fort).
    subroutine light_set_tube_off(light)
        integer, intent(in) :: light

        if (light < 1 .or. light > MAX_LIGHTS) return
        tube_start(:, light) = 0.0_c_float
        tube_end(:, light) = 0.0_c_float
        is_tube(light) = .false.
    end subroutine light_set_tube_off

    ! Ob das Licht eine Röhre ist.
    pure function light_tube_on(light) result(on)
        integer, intent(in) :: light
        logical :: on

        on = .false.
        if (light < 1 .or. light > MAX_LIGHTS) return
        on = is_tube(light)
    end function light_tube_on

    ! Anfang und Ende der Strecke einer Röhre (ein Punktlicht liefert seinen Ort und on = falsch). Für Laufzeitlicht
    ! und Vorberechner, die die Strecke brauchen, ohne die Felder des Moduls zu kennen.
    subroutine light_tube_ends(light, start, finish, on)
        integer, intent(in) :: light
        real(c_float), intent(out) :: start(3), finish(3)
        logical, intent(out) :: on

        start = 0.0_c_float
        finish = 0.0_c_float
        on = .false.
        if (light < 1 .or. light > MAX_LIGHTS) return
        on = is_tube(light)
        if (on) then
            start = tube_start(:, light)
            finish = tube_end(:, light)
        end if
    end subroutine light_tube_ends

    ! Die Lichtwelle eines Lichts: Die Stärke schwankt um die Tiefe mal sin über den Abstand
    ! zur Lampe (Abstandsfrequenz je Meter, Abstandstempo je Sekunde) und über den Winkel um ihre Achse (Winkelzahl,
    ! Winkeltempo). Mittel ist 1; ohne Tiefen (0) ist der Faktor genau 1. Gerechnet wird nur im Bild; Lichtkarten,
    ! Vorberechner und Laufzeitlicht nehmen den Mittelwert.
    subroutine light_set_wave(light, distance_frequency, distance_speed, distance_depth, angle_count, angle_speed, angle_depth)
        integer, intent(in) :: light
        real(c_float), intent(in) :: distance_frequency, distance_speed, distance_depth
        real(c_float), intent(in) :: angle_count, angle_speed, angle_depth

        if (light < 1 .or. light > MAX_LIGHTS) return
        wave_values(:, light) = [distance_frequency, distance_speed, distance_depth, angle_count, angle_speed, angle_depth]
        ! Eine Welle ohne Tiefe ändert nichts: Dann bleibt der Zweig im Shader aus.
        has_wave(light) = distance_depth /= 0.0_c_float .or. angle_depth /= 0.0_c_float
    end subroutine light_set_wave

    ! Ob das Licht eine Welle hat.
    pure function light_wave_on(light) result(on)
        integer, intent(in) :: light
        logical :: on

        on = .false.
        if (light < 1 .or. light > MAX_LIGHTS) return
        on = has_wave(light)
    end function light_wave_on

    ! Die sechs Werte der Welle (0 ohne Angabe).
    pure subroutine light_wave_values(light, values)
        integer, intent(in) :: light
        real(c_float), intent(out) :: values(6)

        values = 0.0_c_float
        if (light < 1 .or. light > MAX_LIGHTS) return
        values = wave_values(:, light)
    end subroutine light_wave_values

    ! Rückt die Zeit der Lichtwellen um dt Sekunden vor (engine_advance_animations, nur außerhalb der Pause wie die
    ! übrigen Uhren des Bildes).
    subroutine light_wave_advance(dt)
        real(c_float), intent(in) :: dt

        wave_clock = wave_clock + real(dt, c_double)
    end subroutine light_wave_advance

    ! Die Zeit des Bildes für die Wellen in Sekunden.
    pure function light_wave_time() result(seconds)
        real(c_float) :: seconds

        seconds = real(wave_clock, c_float)
    end function light_wave_time

    ! Anfang und Ende, mit denen die Strecke eines Lichts zählt: bei einer Röhre ihre Strecke, sonst zweimal der Ort.
    pure subroutine light_extent(light, position, start, finish)
        integer, intent(in) :: light
        real(c_float), intent(in) :: position(:, :)
        real(c_float), intent(out) :: start(3), finish(3)

        start(1) = position(1, light)
        start(2) = position(2, light)
        start(3) = position(3, light)
        finish = start
        if (is_tube(light)) then
            start(1) = tube_start(1, light)
            start(2) = tube_start(2, light)
            start(3) = tube_start(3, light)
            finish(1) = tube_end(1, light)
            finish(2) = tube_end(2, light)
            finish(3) = tube_end(3, light)
        end if
    end subroutine light_extent

    ! Abstand² des Punkts p zur Strecke a-b (eine Strecke der Länge 0 wirkt wie der Punkt a). Skalare statt Felder,
    ! damit die je Licht und Zelle laufenden Schleifen keine Kopie eines Spaltenausschnitts anlegen.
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

    ! Abstand² eines Punkts im Grundriss zum Rechteck low..high (x, z).
    pure function point_rect_distance_squared(px, pz, low, high) result(d2)
        real(c_float), intent(in) :: px, pz, low(2), high(2)
        real(c_float) :: d2, dx, dz

        dx = px - min(max(px, low(1)), high(1))
        dz = pz - min(max(pz, low(2)), high(2))
        d2 = dx * dx + dz * dz
    end function point_rect_distance_squared

    ! Abstand² eines Punkts im Grundriss zur Strecke a-b.
    pure function point_segment_distance_squared_2d(px, pz, ax, az, bx, bz) result(d2)
        real(c_float), intent(in) :: px, pz, ax, az, bx, bz
        real(c_float) :: d2, abx, abz, length2, t, dx, dz

        abx = bx - ax
        abz = bz - az
        length2 = abx * abx + abz * abz
        t = 0.0_c_float
        if (length2 > 1.0e-12_c_float) then
            t = ((px - ax) * abx + (pz - az) * abz) / length2
            t = min(max(t, 0.0_c_float), 1.0_c_float)
        end if
        dx = ax + t * abx - px
        dz = az + t * abz - pz
        d2 = dx * dx + dz * dz
    end function point_segment_distance_squared_2d

    ! Abstand² zwischen der Strecke a-b und dem Rechteck low..high im Grundriss (für die Zellwahl einer Röhre: Die
    ! Zelle ist eine Säule ohne Höhe, also zählt nur der Grundriss). Schneidet die Strecke das Rechteck, ist er 0;
    ! sonst liegt das nächste Paar an einem Streckenende und dem Rechteck oder an einer Ecke und der Strecke.
    pure function segment_rect_distance_squared(ax, az, bx, bz, low, high) result(d2)
        real(c_float), intent(in) :: ax, az, bx, bz, low(2), high(2)
        real(c_float) :: d2, dx, dz, t0, t1, ta, tb, swap
        logical :: inside

        dx = bx - ax
        dz = bz - az
        inside = .true.
        t0 = 0.0_c_float
        t1 = 1.0_c_float
        if (abs(dx) < 1.0e-12_c_float) then
            if (ax < low(1) .or. ax > high(1)) inside = .false.
        else
            ta = (low(1) - ax) / dx
            tb = (high(1) - ax) / dx
            if (ta > tb) then
                swap = ta
                ta = tb
                tb = swap
            end if
            t0 = max(t0, ta)
            t1 = min(t1, tb)
            if (t0 > t1) inside = .false.
        end if
        if (inside) then
            if (abs(dz) < 1.0e-12_c_float) then
                if (az < low(2) .or. az > high(2)) inside = .false.
            else
                ta = (low(2) - az) / dz
                tb = (high(2) - az) / dz
                if (ta > tb) then
                    swap = ta
                    ta = tb
                    tb = swap
                end if
                t0 = max(t0, ta)
                t1 = min(t1, tb)
                if (t0 > t1) inside = .false.
            end if
        end if
        if (inside) then
            d2 = 0.0_c_float
            return
        end if
        d2 = min(point_rect_distance_squared(ax, az, low, high), point_rect_distance_squared(bx, bz, low, high))
        d2 = min(d2, point_segment_distance_squared_2d(low(1), low(2), ax, az, bx, bz))
        d2 = min(d2, point_segment_distance_squared_2d(high(1), low(2), ax, az, bx, bz))
        d2 = min(d2, point_segment_distance_squared_2d(low(1), high(2), ax, az, bx, bz))
        d2 = min(d2, point_segment_distance_squared_2d(high(1), high(2), ax, az, bx, bz))
    end function segment_rect_distance_squared

    ! Nahwert eines Lichts (Nummer ab 1, wie die Reihe der Lichter der Engine). Innerhalb davon ist der Abfall der
    ! festen Pipeline größer als 1; erst das Produkt mit n·l wird auf 1 begrenzt.
    subroutine light_set_near(light, value)
        integer, intent(in) :: light
        real(c_float), intent(in) :: value

        if (light < 1 .or. light > MAX_LIGHTS) return
        ! Negatives und NaN (der Vergleich ist dann falsch) werden 0.
        near_distance(light) = 0.0_c_float
        if (value > 0.0_c_float) near_distance(light) = value
    end subroutine light_set_near

    ! Geometrie einmal je Licht: Treffer merken und zählen, danach fertige Listen in Datensatzfolge schreiben.
    ! Die anlegbare Reihe wächst bei Bedarf; das Verzeichnis merkt je Ansicht deren alte Zellköpfe.
    subroutine fill_light_data(position, color, range, direction, cone, on, count, eye, data, corner, listed, shadow_slot, &
                               layers, base_height, stage)
        real(c_float), intent(in) :: position(:, :), color(:, :), range(:), direction(:, :), cone(:, :), eye(3)
        logical, intent(in) :: on(:)
        integer, intent(in) :: count
        real(c_float), allocatable, intent(inout) :: data(:)
        real(c_float), intent(out) :: corner(2)
        integer, intent(out) :: listed
        ! Je Licht das Feld der Schattenkarte, in dem sein Schatten steht (ab 1), oder 0.
        integer, intent(in), optional :: shadow_slot(:)
        integer, intent(in), optional :: layers
        real(c_float), intent(out), optional :: base_height
        ! Nur die Lichter dieser Bühne (Vorgabe 0, die Welt).
        integer, intent(in), optional :: stage

        real(c_float) :: away(MAX_LIGHTS), reach, span, bottom
        real(c_float) :: start(3), finish(3)
        integer :: order(MAX_LIGHTS), n, i, j, light, gap, held, record
        integer :: stack, cells, cell, wanted_stage, records, indices, used, previous, old_records
        integer :: x, z, h, x0, x1, z0, z1, h0, h1, head, total_touched, history, old_history
        integer :: wide, hit_room, column, heads, hit_count, hit_first(MAX_LIGHTS + 1), k, mask, entries, mode
        integer :: ix0, ix1, iz0, iz1, column_count, local_count, needed, capacity
        logical :: layered
        real(c_float), allocatable :: grown(:)
        integer :: bounds(6, MAX_LIGHTS)
        logical :: shared(MAX_LIGHTS), pillar(MAX_LIGHTS)
        real(c_float) :: dx2(0:CELLS_PER_SIDE-1), dz2(0:CELLS_PER_SIDE-1), inner_radius, radius2
        real(c_float) :: low(2), high(2), flat
        character(len=160) :: detail

        ! Die Ecke rastet auf ganze Zellen ein, damit sich die Zuordnung nicht mit jeder Bewegung der Kamera ändert.
        corner = ([real(cell_floor(eye(1) / CELL_SIZE), c_float), &
                   real(cell_floor(eye(3) / CELL_SIZE), c_float)] - 0.5_c_float * CELLS_PER_SIDE) * CELL_SIZE
        span = CELLS_PER_SIDE * CELL_SIZE
        stack = HEIGHT_LAYERS
        if (present(layers)) stack = min(max(layers, 1), HEIGHT_LAYERS)
        bottom = (real(cell_floor(eye(2) / LAYER_HEIGHT) - (stack - 1) / 2, c_float)) * LAYER_HEIGHT
        if (present(base_height)) base_height = bottom
        cells = stack * CELLS_PER_SIDE * CELLS_PER_SIDE
        heads = cells + CELLS_PER_SIDE**2
        records = LIGHT_HEADER_WORDS + heads * CELL_HEADER_WORDS
        listed = 0
        if (.not. allocated(data)) allocate(data(LIGHT_DATA_SIZE), source=0.0_c_float)
        ! Alle Köpfe sind anfangs null. Danach löschen wir nur die Köpfe des vorigen Bildes.
        previous = light_data_used(data)
        if (previous > 0) then
            old_history = light_word(data, 8)
            do i = 1, light_touched_count(data)
                cell = light_word(data, old_history + i)
                head = LIGHT_HEADER_WORDS + cell * CELL_HEADER_WORDS
                data(head + 1:head + 2) = 0.0_c_float
            end do
            if (light_touched_count(data) > 0) data(old_history + 1:old_history + light_touched_count(data)) = 0.0_c_float
            old_records = light_word(data, 2)
            if (previous > old_records) data(old_records + 1:previous) = 0.0_c_float
        end if
        data(:LIGHT_HEADER_WORDS) = 0.0_c_float

        history = size(data) - heads

        ! Die Lichter, die das Gitter erreichen, nach Abstand zur Kamera geordnet (Shellsort).
        wanted_stage = 0
        if (present(stage)) wanted_stage = stage
        n = 0
        do light = 1, min(count, size(on), MAX_LIGHTS)
            if (.not. on(light) .or. range(light) <= 0.0_c_float) cycle
            ! Ohne Licht auf einer Bühne wird nicht gefiltert (die Welt nimmt dann ohnehin alle).
            if (staged_lights > 0 .or. wanted_stage /= 0) then
                if (lamp_stage(light) /= wanted_stage) cycle
            end if
            ! Eine Röhre reicht mit ihrer ganzen Strecke ins Gitter; ein Punktlicht mit seinem Ort (Anfang und Ende
            ! sind dann beide der Ort).
            call light_extent(light, position, start, finish)
            if (.not. all(ieee_is_finite(start)) .or. .not. all(ieee_is_finite(finish))) cycle
            if (.not. ieee_is_finite(range(light))) cycle
            if (max(start(1), finish(1)) + range(light) < corner(1)) cycle
            if (min(start(1), finish(1)) - range(light) > corner(1) + span) cycle
            if (max(start(3), finish(3)) + range(light) < corner(2)) cycle
            if (min(start(3), finish(3)) - range(light) > corner(2) + span) cycle
            n = n + 1
            order(n) = light
            if (any(abs(eye) > 1.0e15_c_float)) then
                ! Außerhalb sinnvoller Weltdimensionen keine überlaufende Distanzrechnung.
                ! Gleiche Abstände behalten dort die feste Eingangsfolge.
                away(n) = huge(1.0_c_float)
            else if (is_tube(light)) then
                away(n) = segment_distance_squared(start(1), start(2), start(3), finish(1), finish(2), finish(3), &
                                                   eye(1), eye(2), eye(3))
            else
                away(n) = sum((position(:, light) - eye)**2)
            end if
        end do
        ! Shellsort nach Abstand zur Kamera.
        block
            gap = n / 2
            do while (gap > 0)
                do i = gap + 1, n
                    held = order(i)
                    reach = away(i)
                    j = i
                    do while (j > gap)
                        if (away(j - gap) <= reach) exit
                        order(j) = order(j - gap)
                        away(j) = away(j - gap)
                        j = j - gap
                    end do
                    order(j) = held
                    away(j) = reach
                end do
                gap = gap / 2
            end do
        end block

        indices = records + n * LIGHT_FLOATS
        data(1) = bottom
        data(2) = int_word(records)
        data(3) = int_word(indices)
        data(4) = int_word(LIGHT_HEADER_WORDS)
        data(8) = int_word(history)
        listed = n
        if (n == 0) return
        wide = 0
        hit_room = 0
        do i = 1, n
            light = order(i)
            call light_extent(light, position, start, finish)
            reach = range(light)
            x0 = max(0, cell_floor((min(start(1), finish(1)) - reach - corner(1)) / CELL_SIZE) - 1)
            x1 = min(CELLS_PER_SIDE - 1, cell_floor((max(start(1), finish(1)) + reach - corner(1)) / CELL_SIZE))
            z0 = max(0, cell_floor((min(start(3), finish(3)) - reach - corner(2)) / CELL_SIZE) - 1)
            z1 = min(CELLS_PER_SIDE - 1, cell_floor((max(start(3), finish(3)) + reach - corner(2)) / CELL_SIZE))
            h0 = min(max(cell_floor((min(start(2), finish(2)) - reach - bottom) / LAYER_HEIGHT) - 1, 0), stack - 1)
            h1 = min(max(cell_floor((max(start(2), finish(2)) + reach - bottom) / LAYER_HEIGHT), 0), stack - 1)
            bounds(:, i) = [x0, x1, z0, z1, h0, h1]
            shared(i) = reach > WIDE_LIGHT_RANGE
            ! Nur vollständige Höhenquader: keine zusätzliche fast-alle-Schwelle.
            pillar(i) = stack > 1 .and. min(start(2), finish(2)) - reach <= bottom + LAYER_HEIGHT &
                .and. max(start(2), finish(2)) + reach >= bottom + (stack - 1) * LAYER_HEIGHT
            if (.not. shared(i)) then
                hit_room = hit_room + max(0, x1 - x0 + 1) * max(0, z1 - z0 + 1) &
                    * merge(1, h1 - h0 + 1, pillar(i))
                cycle
            end if
            wide = wide + 1
            ! Bereits nach Kameraabstand sortiert, einschließlich der Behandlung gleicher Abstände.
            if (wide <= MAX_WIDE_LIGHTS) data(8 + wide) = int_word(i - 1)
        end do
        if (wide < n) then
            if (allocated(counts)) then
                if (size(counts) < heads) deallocate(counts, cursor, touched, height_distance, height_inside)
            end if
            if (.not. allocated(counts)) then
                allocate(counts(heads), cursor(heads), touched(heads), height_distance(stack), height_inside(stack))
                counts = 0
            end if
        end if
        if (hit_room > 0) then
            capacity = 8192
            if (allocated(hits)) capacity = size(hits)
            if (hit_room > capacity .or. .not. allocated(hits)) then
                do while (capacity < hit_room)
                    capacity = 2 * capacity
                end do
                if (allocated(hits)) deallocate(hits)
                allocate(hits(capacity))
            end if
        end if
        total_touched = 0
        hit_count = 0
        column_count = 0
        local_count = 0
        do i = 1, n
            hit_first(i) = hit_count + 1
            if (shared(i)) cycle
            light = order(i)
            call light_extent(light, position, start, finish)
            reach = range(light)
            radius2 = reach * reach
            ! Achsabstände einmal je Licht, keine Division/floor im Zelllauf.
            do x = bounds(1, i), bounds(2, i)
                low(1) = corner(1) + x * CELL_SIZE
                dx2(x) = (start(1) - min(max(start(1), low(1)), low(1) + CELL_SIZE))**2
            end do
            do z = bounds(3, i), bounds(4, i)
                low(2) = corner(2) + z * CELL_SIZE
                dz2(z) = (start(3) - min(max(start(3), low(2)), low(2) + CELL_SIZE))**2
            end do
            ix0 = 1
            ix1 = 0
            iz0 = 1
            iz1 = 0
            inner_radius = 0.0_c_float
            if (.not. is_tube(light) .and. reach >= 2 * CELL_SIZE) then
                inner_radius = reach / sqrt(3.0_c_float)
                if (pillar(i)) inner_radius = reach / sqrt(2.0_c_float)
                ! Kleiner Sicherheitsabstand gegen Rundung an der Kugeloberfläche.
                inner_radius = inner_radius * (1.0_c_float - 8 * epsilon(inner_radius))
                ix0 = cell_floor((start(1) - inner_radius - corner(1)) / CELL_SIZE) + 1
                ix1 = cell_floor((start(1) + inner_radius - corner(1)) / CELL_SIZE) - 1
                iz0 = cell_floor((start(3) - inner_radius - corner(2)) / CELL_SIZE) + 1
                iz1 = cell_floor((start(3) + inner_radius - corner(2)) / CELL_SIZE) - 1
            end if
            if (.not. pillar(i)) then
                do h = bounds(5, i), bounds(6, i)
                    height_distance(h + 1) = layer_distance(start(2), finish(2), bottom, h, stack)**2
                    height_inside(h + 1) = h > 0 .and. h < stack - 1 .and. inner_radius > 0.0_c_float &
                        .and. bottom + h * LAYER_HEIGHT >= start(2) - inner_radius &
                        .and. bottom + (h + 1) * LAYER_HEIGHT <= start(2) + inner_radius
                end do
            end if
            do z = bounds(3, i), bounds(4, i)
                do x = bounds(1, i), bounds(2, i)
                    column = z * CELLS_PER_SIDE + x + 1
                    if (is_tube(light)) then
                        low = corner + [x, z] * CELL_SIZE
                        high = low + CELL_SIZE
                        flat = segment_rect_distance_squared(start(1), start(3), finish(1), finish(3), low, high)
                    else if (x >= ix0 .and. x <= ix1 .and. z >= iz0 .and. z <= iz1) then
                        ! Sicher getroffener innerer Quader; bei Schichtlisten unten auch y prüfen.
                        flat = -1.0_c_float
                    else
                        flat = dx2(x) + dz2(z)
                    end if
                    if (pillar(i)) then
                        if (.not. (flat <= radius2)) cycle
                        cell = cells + column
                        if (counts(cell) == 0) then
                            total_touched = total_touched + 1
                            touched(total_touched) = cell
                        end if
                        counts(cell) = counts(cell) + 1
                        hit_count = hit_count + 1
                        hits(hit_count) = cell
                        column_count = column_count + 1
                    else
                        if (flat < 0.0_c_float) flat = dx2(x) + dz2(z)
                        if (.not. (flat <= radius2)) cycle
                        do h = bounds(5, i), bounds(6, i)
                            if (.not. (height_inside(h + 1) .and. x >= ix0 .and. x <= ix1 .and. z >= iz0 .and. z <= iz1)) then
                                if (.not. (flat + height_distance(h + 1) <= radius2)) cycle
                            end if
                            cell = h * CELLS_PER_SIDE**2 + column
                            if (counts(cell) == 0) then
                                total_touched = total_touched + 1
                                touched(total_touched) = cell
                            end if
                            counts(cell) = counts(cell) + 1
                            hit_count = hit_count + 1
                            hits(hit_count) = cell
                            local_layers(column) = ibset(local_layers(column), h)
                            local_count = local_count + 1
                        end do
                    end if
                end do
            end do
        end do
        hit_first(n + 1) = hit_count + 1
        mode = 0
        if (local_count > 0) mode = mode + 1
        if (column_count > 0) mode = mode + 2
        ! Ohne Säulenlisten liegt der Datensatzbereich direkt hinter den Schichtköpfen,
        ! wie im dritten Stand. Die zusätzliche Kopftabelle kostet kleinen Ansichten keinen Upload.
        if (column_count == 0) records = records - CELL_WORDS
        indices = records + n * LIGHT_FLOATS
        ! Endlängen einschließlich kopierter Säulen-/Weitlichter stehen jetzt fest.
        needed = indices
        do j = 1, total_touched
            cell = touched(j)
            entries = counts(cell) + min(wide, MAX_WIDE_LIGHTS)
            if (cell <= cells) entries = entries + counts(cells + mod(cell - 1, CELLS_PER_SIDE**2) + 1)
            needed = needed + entries
        end do
        capacity = size(data) - heads
        if (needed > capacity) then
            capacity = max(capacity, LIGHT_GPU_WORDS)
            do while (capacity < needed)
                capacity = 2 * capacity
            end do
            ! Alte Bereiche sind bereits gelöscht; nur der neue gemeinsame Kopf ist zu übernehmen.
            allocate(grown(capacity + heads), source=0.0_c_float)
            grown(:LIGHT_HEADER_WORDS) = data(:LIGHT_HEADER_WORDS)
            call move_alloc(grown, data)
            history = capacity
            data(8) = int_word(history)
        end if
        data(2) = int_word(records)
        data(3) = int_word(indices)
        layered = .false.
        do i = 1, n
            light = order(i)
            record = records + (i - 1) * LIGHT_FLOATS
            ! Röhre: Ort ist der Anfang der Strecke, das Richtungsfeld ihr Ende (Art 0, kein Strahler). Sonst
            ! Ort und Blickrichtung eines Strahlers.
            start(1) = position(1, light)
            start(2) = position(2, light)
            start(3) = position(3, light)
            finish(1) = direction(1, light)
            finish(2) = direction(2, light)
            finish(3) = direction(3, light)
            data(record + 1:record + 3) = start
            data(record + 4) = range(light)
            data(record + 5:record + 7) = color(:, light)
            data(record + 8) = merge(1.0_c_float, 0.0_c_float, cone(2, light) > 0.0_c_float .and. .not. is_tube(light))
            if (is_tube(light)) then
                start(1) = tube_start(1, light)
                start(2) = tube_start(2, light)
                start(3) = tube_start(3, light)
                finish(1) = tube_end(1, light)
                finish(2) = tube_end(2, light)
                finish(3) = tube_end(3, light)
                data(record + 1:record + 3) = start
            end if
            data(record + 9:record + 11) = finish
            data(record + 12) = cone(2, light)
            data(record + 13) = 1.0_c_float / max(cone(1, light) - cone(2, light), 1.0e-3_c_float)
            data(record + 14) = 0.0_c_float
            data(record + 15) = 0.0_c_float
            data(record + 16) = 0.0_c_float
            if (present(shadow_slot)) data(record + 14) = real(shadow_slot(light), c_float)
            data(record + 15) = near_distance(light)
            ! Dazu ab Bit 8 die Ebenen, die das Licht auslässt (0: alle Ebenen, die Vorgabe; Kennzeichen bis 16).
            data(record + 16) = light_flags(light) + real(ishft(excluded_layers(light), LAYER_FLAG_SHIFT), c_float)
            layered = layered .or. excluded_layers(light) /= 0
            ! Die sechs Werte der Lichtwelle hinter den Kennzeichen; ohne Angabe 0.
            data(record + 17) = wave_values(WAVE_DISTANCE_FREQUENCY, light)
            data(record + 18) = wave_values(WAVE_DISTANCE_SPEED, light)
            data(record + 19) = wave_values(WAVE_DISTANCE_DEPTH, light)
            data(record + 20) = wave_values(WAVE_ANGLE_COUNT, light)
            data(record + 21) = wave_values(WAVE_ANGLE_SPEED, light)
            data(record + 22) = wave_values(WAVE_ANGLE_DEPTH, light)
            data(record + 23) = 0.0_c_float
            data(record + 24) = 0.0_c_float
        end do

        used = 0
        do j = 1, total_touched
            cell = touched(j)
            entries = counts(cell) + min(wide, MAX_WIDE_LIGHTS)
            if (cell <= cells) then
                column = mod(cell - 1, CELLS_PER_SIDE**2) + 1
                entries = entries + counts(cells + column)
            end if
            head = LIGHT_HEADER_WORDS + (cell - 1) * CELL_HEADER_WORDS
            cursor(cell) = indices + used
            data(head + 1) = int_word(cursor(cell))
            data(head + 2) = int_word(entries)
            used = used + entries
            data(history + j) = int_word(cell - 1)
        end do
        ! Fertige, sortierte Listen statt einer GPU-Verschmelzung. Nur berührte lokale Zellen
        ! bekommen Säulen-/Weiteinträge zusätzlich; leere Zellen verwenden die gemeinsame Säulenliste.
        k = 0
        do i = 1, n
            if (shared(i)) then
                k = k + 1
                if (k > MAX_WIDE_LIGHTS) cycle
                do j = 1, total_touched
                    cell = touched(j)
                    cursor(cell) = cursor(cell) + 1
                    data(cursor(cell)) = int_word(i - 1)
                end do
            else
                do j = hit_first(i), hit_first(i + 1) - 1
                    cell = hits(j)
                    cursor(cell) = cursor(cell) + 1
                    data(cursor(cell)) = int_word(i - 1)
                    if (cell <= cells) cycle
                    column = cell - cells
                    mask = local_layers(column)
                    do while (mask /= 0)
                        h = trailz(mask)
                        mask = ibclr(mask, h)
                        head = h * CELLS_PER_SIDE**2 + column
                        cursor(head) = cursor(head) + 1
                        data(cursor(head)) = int_word(i - 1)
                    end do
                end do
            end if
        end do
        do j = 1, total_touched
            cell = touched(j)
            counts(cell) = 0
            if (cell <= cells) local_layers(mod(cell - 1, CELLS_PER_SIDE**2) + 1) = 0
        end do
        data(4) = int_word(indices + used)
        data(5) = int_word(min(wide, MAX_WIDE_LIGHTS))
        data(6) = int_word(used)
        data(7) = int_word(total_touched + ishft(mode, 16) + merge(ishft(1, LAYERED_BIT), 0, layered))
        if (wide > MAX_WIDE_LIGHTS) then
            write(detail, '(a,i0,a,i0)') 'weite Lichter ', wide, ', Auswahl nach Kameraabstand ', MAX_WIDE_LIGHTS
            call limit_miss('Weite Lichter', wide - MAX_WIDE_LIGHTS, MAX_WIDE_LIGHTS, trim(detail), peak=.true.)
        end if

    end subroutine fill_light_data

    ! Abstand zum Höhenintervall; äußerste Schichten sind offen. Bei Röhren ist dies zusammen mit dem
    ! Grundrissabstand eine konservative Untergrenze: zusätzliche Zellen sind erlaubt, fehlende nicht.
    pure function layer_distance(start_y, finish_y, bottom, layer, stack) result(distance)
        real(c_float), intent(in) :: start_y, finish_y, bottom
        integer, intent(in) :: layer, stack
        real(c_float) :: distance

        distance = 0.0_c_float
        if (layer > 0) distance = max(distance, bottom + layer * LAYER_HEIGHT - max(start_y, finish_y))
        if (layer < stack - 1) &
            distance = max(distance, min(start_y, finish_y) - (bottom + (layer + 1) * LAYER_HEIGHT))
    end function layer_distance


    ! Ganzzahlen reisen als Bits, nicht als gerundete Gleitkommawerte. GLSL liest floatBitsToInt.
    pure function int_word(value) result(word)
        integer, intent(in) :: value
        real(c_float) :: word
        word = transfer(int(value, c_int32_t), 0.0_c_float)
    end function int_word

    pure function light_word(data, index) result(value)
        real(c_float), intent(in) :: data(:)
        integer, intent(in) :: index
        integer :: value
        value = int(transfer(data(index), 0_c_int32_t))
    end function light_word

    ! Mit null initialisierte leere Testwelten geben 0 zurück. Der Renderer überspringt dann den Upload.
    pure function light_data_used(data) result(words)
        real(c_float), intent(in) :: data(:)
        integer :: words
        words = 0
        if (size(data) < LIGHT_HEADER_WORDS) return
        words = max(0, min(light_word(data, 4), size(data)))
    end function light_data_used

    ! Reine Säulen-/Weitlichtansichten überspringen die Schichtköpfe in zwei Teiluploads.
    pure function light_upload_words(data) result(words)
        real(c_float), intent(in) :: data(:)
        integer :: words
        words = light_data_used(data)
        if (words <= LIGHT_HEADER_WORDS) then
            words = 0
        else if (light_layout(data) == 0) then
            words = LIGHT_HEADER_WORDS + words - light_word(data, 2)
        else if (light_layout(data) == 2) then
            words = LIGHT_HEADER_WORDS + words - light_word(data, 2) + CELL_WORDS
        end if
    end function light_upload_words

    pure integer function light_layout(data) result(mode)
        real(c_float), intent(in) :: data(:)
        mode = iand(ishft(light_word(data, 7), -16), 3)
    end function light_layout

    ! Ob ein Licht der Reihe Lichtebenen auslässt; nur dann prüft mesh.frag je Licht (Uniform counts.w, Bit 6).
    pure logical function light_layers_listed(data) result(listed)
        real(c_float), intent(in) :: data(:)
        listed = btest(light_word(data, 7), LAYERED_BIT)
    end function light_layers_listed

    pure integer function light_touched_count(data) result(number)
        real(c_float), intent(in) :: data(:)
        number = iand(light_word(data, 7), 65535)
    end function light_touched_count

    ! CPU-Leser (Messwerkzeug): derselbe fertige Bereich wie im Shader, Zelle nullbasiert.
    subroutine light_cell_list(data, cell, first, number, layers)
        real(c_float), intent(in) :: data(:)
        integer, intent(in) :: cell
        integer, intent(out) :: first, number
        integer, intent(in), optional :: layers
        integer :: head, stack, mode
        stack = HEIGHT_LAYERS
        if (present(layers)) stack = min(max(layers, 1), HEIGHT_LAYERS)
        first = 8
        number = light_word(data, 5)
        mode = light_layout(data)
        if (btest(mode, 0)) then
            head = LIGHT_HEADER_WORDS + cell * CELL_HEADER_WORDS
            if (light_word(data, head + 2) > 0) then
                first = light_word(data, head + 1)
                number = light_word(data, head + 2)
                return
            end if
        end if
        if (btest(mode, 1)) then
            head = LIGHT_HEADER_WORDS + (stack * CELLS_PER_SIDE**2 + mod(cell, CELLS_PER_SIDE**2)) * CELL_HEADER_WORDS
            if (light_word(data, head + 2) > 0) then
                first = light_word(data, head + 1)
                number = light_word(data, head + 2)
            end if
        end if
    end subroutine light_cell_list

end module light_cells
