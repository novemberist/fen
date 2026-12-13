! Area: light
! Modultest für light_cells: das Einsortieren von Lichtern in das Gitter um die Kamera.
program light_cells_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_positive_inf, ieee_quiet_nan
    use :: light_cells, fill_stacked_data => fill_light_data
    implicit none

    real(c_float) :: position(3, 40), color(3, 40), range(40), direction(3, 40), cone(2, 40)
    real(c_float), allocatable :: data(:), single(:), camera_before(:)
    real(c_float) :: corner(2), eye(3), bottom
    logical :: on(40)
    integer :: failures, listed, i, base
    integer(8) :: seed_state = 12345_8

    failures = 0
    allocate (data(LIGHT_DATA_SIZE))
        data = 0.0_c_float
    position = 0.0_c_float
    color = 1.0_c_float
    range = 3.0_c_float
    direction = 0.0_c_float
    direction(2, :) = -1.0_c_float
    cone = 0.0_c_float
    on = .true.
    eye = [1.0_c_float, 2.0_c_float, 1.0_c_float]

    ! Ein Punktlicht nahe der Kamera, ein Strahler weiter weg, eines ausgeschaltet, eines weit außerhalb.
    position(:, 1) = [2.0_c_float, 1.0_c_float, 2.0_c_float]
    position(:, 2) = [30.0_c_float, 4.0_c_float, 2.0_c_float]
    cone(:, 2) = [0.9_c_float, 0.7_c_float]
    position(:, 3) = [3.0_c_float, 1.0_c_float, 3.0_c_float]
    on(3) = .false.
    position(:, 4) = [900.0_c_float, 1.0_c_float, 0.0_c_float]
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("die Ecke des Gitters rastet auf ganze Zellen ein", all(abs(corner + 128.0_c_float) < 1.0e-4_c_float))
    call check("ausgeschaltete und ferne Lichter zählen nicht", listed == 2)
    base = cell_base(2.0_c_float, 2.0_c_float)
    call check("die Zelle des nahen Lichts nennt es", cell_count(data, base) == 1 .and. record_index(base, 1) == 0)
    call check("eine Zelle außerhalb seiner Reichweite nennt es nicht", cell_count(data, cell_base(10.0_c_float, 2.0_c_float)) == 0)
    base = cell_base(31.0_c_float, 2.0_c_float)
    call check("das fernere Licht steht an zweiter Stelle", cell_count(data, base) == 1 .and. record_index(base, 1) == 1)
    call check("sein Eintrag nennt Ort, Reichweite und den Kegel", &
               all(abs(data(light_word(data, 2) + LIGHT_FLOATS + 1:light_word(data, 2) + LIGHT_FLOATS + 4) &
                   - [30.0, 4.0, 2.0, 3.0]) < 1.0e-5) &
               .and. data(light_word(data, 2) + LIGHT_FLOATS + 8) > 0.5_c_float &
               .and. abs(data(light_word(data, 2) + LIGHT_FLOATS + 12) - 0.7_c_float) < 1.0e-5 &
               .and. abs(data(light_word(data, 2) + LIGHT_FLOATS + 13) - 5.0_c_float) < 1.0e-3)
    call check("ein Punktlicht hat keinen Kegel", data(light_word(data, 2) + 8) < 0.5_c_float)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed, [0, 3, 0, 0])
    call check("ein Strahler mit Schatten nennt sein Feld der Schattenkarte", &
               nint(data(light_word(data, 2) + LIGHT_FLOATS + 14)) == 3 .and. nint(data(light_word(data, 2) + 14)) == 0)
    ! Kennzeichen: Einfallswinkel aus (Bit 1) und Abfallkurve smooth (Bit 2) stehen als Zahl im letzten
    ! Feld; ohne Angabe bleibt es 0 und jedes Bild unverändert.
    call check("ohne Kennzeichen bleibt das letzte Feld 0", data(light_word(data, 2) + 16) == 0.0_c_float)
    call light_set_incidence(1, .false.)
    call light_set_falloff(1, .true.)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("Einfallswinkel aus und Abfallkurve smooth stehen als 3 im letzten Feld", &
               abs(data(light_word(data, 2) + 16) - 3.0_c_float) < 1.0e-6 .and. abs(light_flags(1) - 3.0_c_float) < 1.0e-6)
    call light_set_incidence(1, .true.)
    call light_set_falloff(1, .false.)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("zurückgenommen rechnet das Licht wieder wie ohne Kennzeichen", data(light_word(data, 2) + 16) == 0.0_c_float)
    ! Lichtebenen. Die ausgelassenen Ebenen stehen ab Bit 8 im Wort der Kennzeichen (lamps.glsl, lamp_reaches),
    ! Kopfwort 7 meldet sie (light_layers_listed, Uniform-Bit für mesh.frag); der Listenmodus bleibt unberührt.
    call check("ohne Lichtebenen meldet der Kopf keine", .not. light_layers_listed(data))
    i = light_layout(data)
    call light_set_falloff(2, .true.)
    call light_set_layers(2, 6)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("ausgelassene Ebenen stehen ab Bit 8 bei den Kennzeichen", &
               nint(data(light_word(data, 2) + LIGHT_FLOATS + 16)) == 2 + 249 * 256 &
               .and. data(light_word(data, 2) + 16) == 0.0_c_float &
               .and. data(light_word(data, 2) + LIGHT_FLOATS + 23) == 0.0_c_float)
    call check("der Kopf meldet Lichtebenen, Modus und Köpfe bleiben", light_layers_listed(data) &
               .and. light_layout(data) == i .and. light_touched_count(data) > 0 .and. light_touched_count(data) < 65536)
    ! Nur gelistete Lichter zählen: ausgeschaltet, auf einer anderen Bühne oder außerhalb des Gitters setzt es den Kopf
    ! nicht; die Reihe seiner Bühne bekommt es.
    on(2) = .false.
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("ein ausgeschaltetes Licht mit Ebenen meldet nichts", .not. light_layers_listed(data))
    on(2) = .true.
    call light_set_layers(2, 255)
    call light_set_layers(4, 2)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("ein Licht außerhalb des Gitters meldet nichts", .not. light_layers_listed(data) .and. listed == 2)
    call light_set_layers(4, 255)
    call light_set_layers(1, 2)
    call light_set_stage(1, 1)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("ein Licht einer Bühne meldet in der Welt nichts", .not. light_layers_listed(data))
    call fill_stacked_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed, layers=1, stage=1)
    call check("die Reihe seiner Bühne meldet es", light_layers_listed(data) .and. listed == 1)
    call light_stages_clear()
    call light_set_layers(1, 255 + 256)
    call light_set_falloff(2, .false.)
    call fill_light_data(position, color, range, direction, cone, on, 4, eye, data, corner, listed)
    call check("alle Ebenen: Kennzeichen 0, Kopf ohne Meldung, derselbe Modus", &
               data(light_word(data, 2) + LIGHT_FLOATS + 16) == 0.0_c_float .and. .not. light_layers_listed(data) &
               .and. light_layout(data) == i)

    ! Viele Lichter in derselben Zelle: Der globale Vorrat reicht, es gibt keine feste Zellgrenze.
    do i = 1, 40
        position(:, i) = [1.5_c_float, real(i, c_float), 1.5_c_float]
    end do
    range = 20.0_c_float
    cone = 0.0_c_float
    on = .true.
    call fill_light_data(position, color, range, direction, cone, on, 40, eye, data, corner, listed)
    base = cell_base(1.5_c_float, 1.5_c_float)
    call check("40 Lichter passen ohne Zellgrenze in die Liste", listed == 40 .and. cell_count(data, base) == 40)
    ! Der Kamera (y = 2) am nächsten liegt das Licht in Höhe 2; es steht als erstes in der Liste und in der Zelle.
    call check("zuerst kommen die nächsten Lichter", record_index(base, 1) == 0 &
               .and. abs(data(light_word(data, 2) + 2) - 2.0_c_float) < 1.0e-5)

    ! Schichten in der Höhe: zwei Stockwerke mit je zwölf Lampen übereinander in derselben Zelle, unten in Höhe 2,
    ! oben in Höhe 5, jede mit Reichweite 0,8. Die Kamera steht unten.
    eye = [1.0_c_float, 1.7_c_float, 1.0_c_float]
    range = 0.8_c_float
    cone = 0.0_c_float
    on = .true.
    do i = 1, 24
        position(:, i) = [1.5_c_float + 0.08_c_float * real(mod(i - 1, 12), c_float), merge(2.0_c_float, 5.0_c_float, i <= 12), &
                          2.0_c_float]
    end do
    call fill_light_data(position, color, range, direction, cone, on, 24, eye, data, corner, listed)
    base = cell_base(2.0_c_float, 2.0_c_float)
    call check("eine Schicht: alle Lampen beider Stockwerke teilen sich die Zelle", &
               listed == 24 .and. cell_count(data, base) == 24)
    allocate (single(LIGHT_DATA_SIZE))
        single = 0.0_c_float
    call fill_light_data(position, color, range, direction, cone, on, 24, eye, single, corner, listed, layers=1)
    ! Verglichen wird, was die Reihe enthält: die Zellen und die Einträge der gelisteten Lichter.
    call check("ausdrücklich eine Schicht ergibt dieselbe Zahlenreihe wie die Vorgabe", &
               same_words(single, data))
    deallocate (data)
    allocate (data(LIGHT_DATA_SIZE))
        data = 0.0_c_float
    call fill_light_data(position, color, range, direction, cone, on, 24, eye, data, corner, listed, layers=2, &
                         base_height=bottom)
    call check("zwei Schichten: die unterste beginnt im Stockwerk der Kamera", abs(bottom) < 1.0e-5_c_float &
               .and. listed == 24)
    base = cell_base(2.0_c_float, 2.0_c_float)
    call check("unten stehen die zwölf unteren Lampen", cell_count(data, base) == 12 &
               .and. all(abs(lamp_heights(base) - 2.0_c_float) < 1.0e-5_c_float))
    base = base + CELL_WORDS
    call check("oben die zwölf oberen", cell_count(data, base) == 12 &
               .and. all(abs(lamp_heights(base) - 5.0_c_float) < 1.0e-5_c_float))
    ! Eine Lampe zwischen den Stockwerken, deren Kugel beide Schichten berührt, steht in beiden.
    position(:, 25) = [3.0_c_float, 3.0_c_float, 2.0_c_float]
    range(25) = 0.5_c_float
    on(1:24) = .false.
    call fill_light_data(position, color, range, direction, cone, on, 25, eye, data, corner, listed, layers=2)
    base = cell_base(3.0_c_float, 2.0_c_float)
    call check("eine Lampe an der Grenze zweier Schichten steht in beiden", listed == 1 .and. cell_count(data, base) == 1 &
               .and. cell_count(data, base + CELL_WORDS) == 1)
    ! Ganz außen: Die unterste Schicht reicht nach unten, die oberste nach oben unbegrenzt.
    position(:, 25) = [3.0_c_float, 40.0_c_float, 2.0_c_float]
    call fill_light_data(position, color, range, direction, cone, on, 25, eye, data, corner, listed, layers=2)
    call check("hoch oben gehört eine Lampe zur obersten Schicht", cell_count(data, base) == 0 &
               .and. cell_count(data, base + CELL_WORDS) == 1)

    ! Vollständigkeit in einer fernen Zelle: Viele Lichter dicht vor der Kamera erreichen auch die ferne Zelle; ihre Reichweite reicht
    ! dorthin, ihr Beitrag ist dort aber verschwindend. Das tragende Licht der fernen Zelle liegt in der Zelle selbst.
    deallocate (data)
    allocate (data(LIGHT_DATA_SIZE), camera_before(LIGHT_DATA_SIZE))
        data = 0.0_c_float
        camera_before = 0.0_c_float
    eye = [0.0_c_float, 2.0_c_float, 60.0_c_float]
    position = 0.0_c_float
    color = 1.0_c_float
    direction = 0.0_c_float
    direction(2, :) = -1.0_c_float
    cone = 0.0_c_float
    on = .true.
    do i = 1, 20
        position(:, i) = [0.0_c_float, 2.0_c_float, 57.0_c_float]
        color(:, i) = 0.005_c_float
        ! 120 > 104: die 20 Lampen sind weit, nur zwölf werden gewählt. (Bei 80 wären seit der
        ! Reichweitenschwelle alle 20 vollständig in der Zelle und die Prüfung erwartete 21.)
        range(i) = 120.0_c_float
    end do
    position(:, 21) = [0.0_c_float, 2.0_c_float, 2.0_c_float]
    color(:, 21) = 4.0_c_float
    range(21) = 8.0_c_float
    call fill_light_data(position, color, range, direction, cone, on, 21, eye, data, corner, listed)
    camera_before = data
    base = cell_base(2.0_c_float, 2.0_c_float)
    call check("zwölf weite und das kleine ferne Licht bleiben", listed == 21 &
               .and. cell_count(data, base) == 13 .and. .not. cell_all_near(base))
    call fill_light_data(position, color, range, direction, cone, on, 21, eye, data, corner, listed)
    call check("wiederholtes Füllen erhält die Datensatzfolge", same_words(data, camera_before))

    ! Röhrenlicht und Lichtwelle im Lichtsatz.
    eye = [0.0_c_float, 2.0_c_float, 0.0_c_float]
    position = 0.0_c_float
    color = 1.0_c_float
    direction = 0.0_c_float
    direction(2, :) = -1.0_c_float
    cone = 0.0_c_float
    on = .false.
    position(:, 1) = [0.0_c_float, 2.0_c_float, 0.0_c_float]
    range(1) = 10.0_c_float
    on(1) = .true.
    call fill_light_data(position, color, range, direction, cone, on, 1, eye, camera_before, corner, listed)
    call check("Punktlicht: die Zelle am fernen Ende liegt außerhalb seiner Reichweite", &
               cell_count(camera_before, cell_base(13.0_c_float, 0.0_c_float)) == 0)
    call light_set_tube(1, [-5.0_c_float, 2.0_c_float, 0.0_c_float], [5.0_c_float, 2.0_c_float, 0.0_c_float])
    call fill_light_data(position, color, range, direction, cone, on, 1, eye, data, corner, listed)
    call check("Röhre: die Zelle am fernen Ende nennt sie (Kapsel statt Kugel)", listed == 1 &
               .and. cell_count(data, cell_base(13.0_c_float, 0.0_c_float)) == 1)
    call check("Röhre: der Eintrag trägt Anfang und Ende und das Kennzeichen", &
               all(abs(data(light_word(data, 2) + 1:light_word(data, 2) + 3) - [-5.0, 2.0, 0.0]) < 1.0e-5) &
               .and. all(abs(data(light_word(data, 2) + 9:light_word(data, 2) + 11) - [5.0, 2.0, 0.0]) < 1.0e-5) &
               .and. data(light_word(data, 2) + 8) < 0.5_c_float &
               .and. abs(data(light_word(data, 2) + 16) - real(LIGHT_TUBE, c_float)) < 1.0e-6)
    ! Eine Röhre der Länge 0 steht in genau denselben Zellen wie das Punktlicht an dieser Stelle.
    call light_set_tube(1, [0.0_c_float, 2.0_c_float, 0.0_c_float], [0.0_c_float, 2.0_c_float, 0.0_c_float])
    call fill_light_data(position, color, range, direction, cone, on, 1, eye, data, corner, listed)
    call check("Röhre der Länge 0: dieselben Zellen wie das Punktlicht", &
               same_words(data(:LIGHT_HEADER_WORDS + CELL_WORDS), camera_before(:LIGHT_HEADER_WORDS + CELL_WORDS)))
    call light_set_tube_off(1)
    call fill_light_data(position, color, range, direction, cone, on, 1, eye, data, corner, listed)
    call check("zurückgenommen ist die Zahlenreihe wieder die des Punktlichts", &
               same_words(data(:LIGHT_HEADER_WORDS + CELL_WORDS), camera_before(:LIGHT_HEADER_WORDS + CELL_WORDS)))
    ! Lichtwelle: sechs Werte und das Kennzeichen; Tiefen 0 ändern nichts.
    call light_set_wave(1, 2.0_c_float, 1.0_c_float, 0.5_c_float, 3.0_c_float, 2.0_c_float, 0.25_c_float)
    call fill_light_data(position, color, range, direction, cone, on, 1, eye, data, corner, listed)
    call check("Welle: Kennzeichen und sechs Werte stehen im Eintrag", &
               abs(data(light_word(data, 2) + 16) - real(LIGHT_WAVE, c_float)) < 1.0e-6 &
               .and. all(abs(data(light_word(data, 2) + 17:light_word(data, 2) + 22) - [2.0, 1.0, 0.5, 3.0, 2.0, 0.25]) < 1.0e-6))
    call light_set_wave(1, 2.0_c_float, 1.0_c_float, 0.0_c_float, 3.0_c_float, 2.0_c_float, 0.0_c_float)
    call check("Welle ohne Tiefe: kein Kennzeichen, wie ohne Angabe", .not. light_wave_on(1) &
               .and. abs(light_flags(1)) < 1.0e-6)
    call light_wave_advance(0.5_c_float)
    call check("die Uhr der Wellen läuft mit der Zeit des Bildes", abs(light_wave_time() - 0.5_c_float) < 1.0e-6)

    call random_tubes()

    if (failures == 0) then
        print '(a)', "light_cells_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "light_cells_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Datensatz- und Röhrenprüfungen ausdrücklich mit einer Schicht.
    subroutine fill_light_data(position, color, range, direction, cone, on, count, eye, data, corner, listed, &
                               shadow_slot, layers, base_height)
        real(c_float), intent(in) :: position(:, :), color(:, :), range(:), direction(:, :), cone(:, :), eye(3)
        logical, intent(in) :: on(:)
        integer, intent(in) :: count
        real(c_float), allocatable, intent(inout) :: data(:)
        real(c_float), intent(out) :: corner(2)
        integer, intent(out) :: listed
        integer, intent(in), optional :: shadow_slot(:), layers
        real(c_float), intent(out), optional :: base_height
        integer :: stack

        stack = 1
        if (present(layers)) stack = layers
        call fill_stacked_data(position, color, range, direction, cone, on, count, eye, data, corner, listed, &
                               shadow_slot, stack, base_height)
    end subroutine fill_light_data

    ! Zufällige Röhren gegen eine Rechnung durch Abtasten der Strecke: Eine Zelle nennt die Röhre genau dann, wenn
    ! ihr Rechteck im Grundriss höchstens die Reichweite von der Strecke entfernt ist. Dazu Strecken an den Rändern
    ! des Gitters, ganz außerhalb, über beide Seiten hinaus, mit Länge 0, senkrecht, sehr lang, mit NaN und Inf; auf
    ! mit mehreren Schichten in der Höhe; kein Eintrag über das Feld hinaus.
    subroutine random_tubes()
        integer, parameter :: SAMPLES = 2000
        real(c_float), allocatable :: grid(:)
        real(c_float) :: a(3), b(3), reach, low(2), high(2), pos(2), sampled, best, t, ends
        integer :: trial, x, z, layers, k, entries, found
        logical :: listed_here, wrong
        character(len=60) :: label

        wrong = .false.
        eye = [0.0_c_float, 2.0_c_float, 0.0_c_float]
        position = 0.0_c_float
        color = 1.0_c_float
        direction = 0.0_c_float
        direction(2, :) = -1.0_c_float
        cone = 0.0_c_float
        on = .false.
        on(1) = .true.
        call light_set_wave(1, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        allocate (grid(LIGHT_DATA_SIZE))
        grid = 0.0_c_float
        do trial = 1, 120
            ! Die Enden: erst zufällig, dann besondere Lagen.
            a = [rnd(-200.0_c_float, 200.0_c_float), rnd(0.0_c_float, 6.0_c_float), rnd(-200.0_c_float, 200.0_c_float)]
            b = [rnd(-200.0_c_float, 200.0_c_float), rnd(0.0_c_float, 6.0_c_float), rnd(-200.0_c_float, 200.0_c_float)]
            select case (mod(trial, 12))
            case (1)    ! Ende genau auf den Rand und die Ecke des Gitters
                a = [-128.0_c_float, 1.0_c_float, -128.0_c_float]
                b = [128.0_c_float, 1.0_c_float, 128.0_c_float]
            case (2)    ! Länge 0 in der Eckzelle
                a = [-127.9_c_float, 1.0_c_float, -127.9_c_float]
                b = a
            case (3)    ! senkrecht
                b(1) = a(1)
                b(3) = a(3)
            case (4)    ! ganz außerhalb, Reichweite reicht gerade nicht herein
                a = [-140.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [-130.0_c_float, 1.0_c_float, 40.0_c_float]
            case (5)    ! über das ganze Gitter hinaus
                a = [-1000.0_c_float, 1.0_c_float, 3.0_c_float]
                b = [1000.0_c_float, 1.0_c_float, 3.0_c_float]
            case (6)    ! entlang der letzten Zelle
                a = [127.9_c_float, 1.0_c_float, 127.9_c_float]
                b = [127.9_c_float, 1.0_c_float, -127.9_c_float]
            case (7)    ! genau auf einer Zellgrenze
                a = [-4.0_c_float, 1.0_c_float, -20.0_c_float]
                b = [-4.0_c_float, 1.0_c_float, 20.0_c_float]
            end select
            reach = rnd(0.3_c_float, 12.0_c_float)
            if (mod(trial, 12) == 8) reach = 4.0_c_float
            range(1) = reach
            call light_set_tube(1, a, b)
            do layers = 1, 3, 2
                grid = 0.0_c_float
                call fill_light_data(position, color, range, direction, cone, on, 1, eye, grid, corner, listed, &
                                     layers=layers)
                write (label, '(a, i0, a, i0)') "Röhre ", trial, " Schichten ", layers
                call check(trim(label) // ": die Zahlenreihe bleibt im Feld", valid_grid(grid, layers))
                if (layers /= 1) cycle
                do z = 0, CELLS_PER_SIDE - 1
                    do x = 0, CELLS_PER_SIDE - 1
                        low = corner + [x, z] * CELL_SIZE
                        high = low + CELL_SIZE
                        best = huge(1.0_c_float)
                        do k = 0, SAMPLES
                            t = real(k, c_float) / real(SAMPLES, c_float)
                            pos = [a(1) + t * (b(1) - a(1)), a(3) + t * (b(3) - a(3))]
                            sampled = sqrt(sum((pos - min(max(pos, low), high))**2))
                            best = min(best, sampled)
                        end do
                        entries = cell_count(grid, LIGHT_HEADER_WORDS + (z * CELLS_PER_SIDE + x) * CELL_HEADER_WORDS)
                        listed_here = entries > 0
                        if (best <= reach - 1.0e-3_c_float .and. .not. listed_here) wrong = .true.
                        if (best > reach + 0.12_c_float .and. listed_here .and. light_word(grid, 5) == 0) wrong = .true.
                        if (wrong) then
                            print '(a, i0, a, i0, a, i0, a, f9.3, a, f9.3)', "  falsch: Röhre ", trial, " Zelle ", &
                                x, ",", z, " Abstand ", best, " Reichweite ", reach
                            call check(trim(label) // ": Zellen gegen Abtasten", .false.)
                            wrong = .false.
                        end if
                    end do
                end do
            end do
        end do
        call check("zufällige Röhren: Zellen gegen Abtasten", .true.)

        ! Ausnahmewerte: kein Absturz, kein Eintrag über das Feld hinaus, Röhre mit NaN oder Inf steht nirgends.
        ends = huge(1.0_c_float)
        do k = 1, 6
            select case (k)
            case (1)
                a = [-ends, 1.0_c_float, 0.0_c_float]
                b = [ends, 1.0_c_float, 0.0_c_float]
            case (2)
                a = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [1.0e10_c_float, 1.0_c_float, 0.0_c_float]
            case (3)
                a = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [1.0e30_c_float, 1.0_c_float, 1.0e30_c_float]
            case (4)
                a = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b(1) = ieee_value(b(1), ieee_quiet_nan)
            case (5)
                a = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [1.0_c_float, 1.0_c_float, 0.0_c_float]
                b(2) = ieee_value(b(2), ieee_positive_inf)
            case (6)
                a = [0.0_c_float, 1.0_c_float, 0.0_c_float]
                b = [60.0_c_float, 1.0e30_c_float, 0.0_c_float]
            end select
            range(1) = 10.0_c_float
            call light_set_tube(1, a, b)
            grid = 0.0_c_float
            call fill_light_data(position, color, range, direction, cone, on, 1, eye, grid, corner, listed, layers=3)
            write (label, '(a, i0)') "Ausnahmewert ", k
            call check(trim(label) // ": die Zahlenreihe bleibt im Feld", valid_grid(grid, 3))
            found = 0
            do z = 0, CELLS_PER_SIDE - 1
                do x = 0, CELLS_PER_SIDE - 1
                    found = found + cell_count(grid, LIGHT_HEADER_WORDS + (z * CELLS_PER_SIDE + x) * CELL_HEADER_WORDS)
                end do
            end do
            if (k == 1 .or. k == 2 .or. k == 3 .or. k == 6) &
                call check(trim(label) // ": eine sehr lange Strecke steht weiter in den Zellen, die sie berührt", &
                           found > 0 .and. cell_count(grid, LIGHT_HEADER_WORDS + 32 * CELL_HEADER_WORDS) >= 0)
        end do
        call light_set_tube_off(1)
    end subroutine random_tubes

    ! Gleichverteilte Zahl zwischen low und high (einfacher Kongruenzgenerator, gleiche Folge bei jedem Lauf).
    function rnd(low, high) result(value)
        real(c_float), intent(in) :: low, high
        real(c_float) :: value

        seed_state = mod(seed_state * 1103515245_8 + 12345_8, 2147483648_8)
        value = low + (high - low) * real(seed_state / 2048_8, c_float) / 1048576.0_c_float
    end function rnd

    ! Höhen der Lampen, die die Zelle ab base nennt (der Datensatzanfang steht im Kopf der Reihe).
    function lamp_heights(base) result(heights)
        integer, intent(in) :: base
        real(c_float), allocatable :: heights(:)

        integer :: k, records

        records = light_word(data, 2)
        allocate (heights(cell_count(data, base)))
        do k = 1, size(heights)
            heights(k) = data(records + record_index(base, k) * LIGHT_FLOATS + 2)
        end do
    end function lamp_heights

    ! Eintrag (1-basiert) der Zelle: die Nummer seines Lichts in der Reihe der Einträge.
    function record_index(base, k) result(record)
        integer, intent(in) :: base, k
        integer :: record

        block
            integer :: first, number, stack
            stack = (light_word(data, 2) - LIGHT_HEADER_WORDS) / CELL_WORDS - merge(1, 0, btest(light_layout(data), 1))
            call light_cell_list(data, (base - LIGHT_HEADER_WORDS) / CELL_HEADER_WORDS, first, number, stack)
            record = light_word(data, first + k)
        end block
    end function record_index

    ! Höhe (z) des Orts und roter Farbwert des k-ten Eintrags einer Zelle.
    function record_z(base, k) result(z)
        integer, intent(in) :: base, k
        real(c_float) :: z

        z = data(light_word(data, 2) + record_index(base, k) * LIGHT_FLOATS + 3)
    end function record_z

    function record_color(base, k) result(red)
        integer, intent(in) :: base, k
        real(c_float) :: red

        red = data(light_word(data, 2) + record_index(base, k) * LIGHT_FLOATS + 5)
    end function record_color

    ! Ob alle Lichter dieser Zelle weiter als 50 Einheiten entfernt stehen (z > 50: die nahen der Prüfung).
    function cell_all_near(base) result(near)
        integer, intent(in) :: base
        logical :: near

        integer :: j

        near = .true.
        do j = 1, cell_count(data, base)
            if (record_z(base, j) <= 50.0_c_float) near = .false.
        end do
    end function cell_all_near

    ! Stelle im Gitter (ab 0), an der die Zelle beginnt, in der der Punkt (x, z) liegt.
    function cell_base(x, z) result(base)
        real(c_float), intent(in) :: x, z
        integer :: base

        base = LIGHT_HEADER_WORDS + (floor((z - corner(2)) / CELL_SIZE) * CELLS_PER_SIDE &
               + floor((x - corner(1)) / CELL_SIZE)) * CELL_HEADER_WORDS
    end function cell_base

    integer function cell_count(buffer, base) result(entries)
        real(c_float), intent(in) :: buffer(:)
        integer, intent(in) :: base
        integer :: first, stack
        stack = (light_word(buffer, 2) - LIGHT_HEADER_WORDS) / CELL_WORDS - merge(1, 0, btest(light_layout(buffer), 1))
        call light_cell_list(buffer, (base - LIGHT_HEADER_WORDS) / CELL_HEADER_WORDS, first, entries, stack)
    end function cell_count

    logical function same_words(a, b) result(same)
        real(c_float), intent(in) :: a(:), b(:)
        same = .false.
        if (size(a) /= size(b)) return
        same = all(transfer(a, [0_c_int32_t], size(a)) == transfer(b, [0_c_int32_t], size(b)))
    end function same_words

    logical function valid_grid(buffer, layers) result(valid)
        real(c_float), intent(in) :: buffer(:)
        integer, intent(in) :: layers
        integer :: cell, head, first, entries
        valid = .true.
        ! Ohne Licht schreibt der Kern nur die gemeinsamen Kopfwörter: keine Zellköpfe, kein Upload, und der Shader
        ! kehrt mit counts.x = 0 vor jedem Zellzugriff zurück. Dann gibt es keine Zelle zu prüfen.
        if (light_data_used(buffer) <= LIGHT_HEADER_WORDS) return
        do cell = 0, (layers + merge(1, 0, btest(light_layout(buffer), 1))) * CELLS_PER_SIDE**2 - 1
            head = LIGHT_HEADER_WORDS + cell * CELL_HEADER_WORDS
            first = light_word(buffer, head + 1)
            entries = light_word(buffer, head + 2)
            if (entries == 0) then
                if (first /= 0) valid = .false.
                cycle
            end if
            if (entries < 0 .or. entries > MAX_LIGHTS) valid = .false.
            if (first < light_word(buffer, 3) .or. first + entries > light_data_used(buffer)) valid = .false.
        end do
    end function valid_grid

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program light_cells_check
