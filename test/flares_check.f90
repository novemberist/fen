! Area: render
! Gezielte Flares ohne GPU: Vorrat (Kennungen mit Generation, Grenzen, versiegelte Profile, gehaltene Profile, Lampe
! entfernt, Weltleeren), atomare Ablehnung (NaN, ±Inf, Bereiche), Formflächen gegen eine unabhängige Polarquadratur,
! Energie unabhängig von der Größe, Projektion gegen geschlossene Rechnung (Mitte, Rand, Tiefe der Vorderseite,
! Pixelradius mit Grenzen, hinter der Kamera, Nah-Ebene, große Koordinaten, geneigte Kamera, Sonne), Kegel einer Lampe
! wie in lamps.glsl und Lage der Elemente. Dauerblendung: Stärke atomar, Weltleeren, Abnahme mit dem Abstand zur Lampe,
! Form des Schleiers über dem Winkel, Richtungen im Raum der Kamera und Raumwinkel gegen eine unabhängige Quadratur über
! die Kugel.
program flares_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf
    use :: math3d, only: perspective, look_at, roll_axes, normalize, cross
    use :: flares
    implicit none

    type(flare_store) :: store
    type(flare_frame) :: frame
    type(flare_projection) :: seen
    type(flare_element) :: element
    integer(c_int) :: profiles(MAX_FLARE_PROFILES), sources(MAX_FLARES), extra, old, again, p, f
    integer :: i, failures, kind
    real(c_float) :: nan, inf, vp(4, 4), eye(3), center(2), half(2), a1(3), a2(3), depth, expected, solid, ray(3)
    real(c_float), parameter :: FOV = 0.9_c_float, ASPECT = 16.0_c_float / 9.0_c_float, NEAR = 0.1_c_float, &
        FAR = 200.0_c_float
    integer, parameter :: HEIGHT = 360

    failures = 0
    nan = ieee_value(nan, ieee_quiet_nan)
    inf = ieee_value(inf, ieee_positive_inf)

    ! ---- Profile: Grenze 16, Elemente höchstens 8, Ablehnung ohne Änderung -------------------------------------
    do i = 1, MAX_FLARE_PROFILES
        profiles(i) = store%create_profile()
    end do
    call require(all(profiles >= 0), '16 Profile angelegt')
    call require(store%create_profile() == -1, '17. Profil abgewiesen')
    p = profiles(1)
    call require(store%profile_size(p) == 0, 'neues Profil leer')
    do i = 1, FLARE_ELEMENTS
        call require(store%add_element(p, flare_element(axis=1.0_c_float - 0.25_c_float * i)), 'Element angenommen')
    end do
    call require(.not. store%add_element(p, flare_element()), '9. Element abgewiesen')
    call require(store%profile_size(p) == FLARE_ELEMENTS, 'acht Elemente')
    p = profiles(2)
    call refuse_element(flare_element(kind=-1), 'Art -1')
    call refuse_element(flare_element(kind=FLARE_KINDS), 'Art 5')
    call refuse_element(flare_element(axis=2.01_c_float), 'axis über 2')
    call refuse_element(flare_element(axis=nan), 'axis NaN')
    call refuse_element(flare_element(size=0.0009_c_float), 'size unter 0,001')
    call refuse_element(flare_element(size=1.01_c_float), 'size über 1')
    call refuse_element(flare_element(size=inf), 'size unendlich')
    call refuse_element(flare_element(aspect=0.12_c_float), 'aspect unter 0,125')
    call refuse_element(flare_element(aspect=8.1_c_float), 'aspect über 8')
    call refuse_element(flare_element(color=[1.0_c_float, -0.01_c_float, 1.0_c_float]), 'Farbe negativ')
    call refuse_element(flare_element(color=[16.1_c_float, 1.0_c_float, 1.0_c_float]), 'Farbe über 16')
    call refuse_element(flare_element(color=[1.0_c_float, 1.0_c_float, nan]), 'Farbe NaN')
    call refuse_element(flare_element(strength=2.01_c_float), 'Stärke über 2')
    call refuse_element(flare_element(strength=-inf), 'Stärke minus unendlich')
    call require(store%profile_size(p) == 0, 'abgewiesene Elemente ändern nichts')
    call require(store%add_element(p, flare_element(kind=FLARE_STAR4, axis=-2.0_c_float, size=1.0_c_float, &
                                                    aspect=8.0_c_float, color=16.0_c_float, strength=2.0_c_float)), &
                 'Grenzwerte angenommen')

    ! ---- Quellen: leeres Profil, Grenze 32, versiegeltes Profil, Generationen ---------------------------------
    call require(store%create(profiles(3)) == -1, 'Quelle mit leerem Profil abgewiesen')
    call require(store%create(-5) == -1 .and. store%create(12345) == -1, 'Quelle mit ungültigem Profil abgewiesen')
    do i = 1, MAX_FLARES
        sources(i) = store%create(profiles(1))
    end do
    call require(all(sources >= 0), '32 Quellen angelegt')
    call require(store%create(profiles(2)) == -1, '33. Quelle abgewiesen')
    call require(.not. store%add_element(profiles(1), flare_element()), 'gebundenes Profil versiegelt')
    call require(store%place_of(sources(1)) == PLACE_NONE, 'neue Quelle ohne Ort')
    old = sources(5)
    call store%remove(old)
    call store%remove(old)
    call require(.not. store%alive(old) .and. store%sources_used() == MAX_FLARES - 1, 'mehrfach entfernt, eine weniger')
    again = store%create(profiles(2))
    call require(again >= 0 .and. again /= old .and. mod(again, MAX_FLARES) == mod(old, MAX_FLARES), &
                 'Platz mit neuer Generation wieder belegt')
    call store%remove(old)
    call require(store%alive(again), 'alte Kennung trifft den neuen Platz nicht')
    call require(.not. store%set_strength(old, 1.0_c_float), 'alte Kennung setzt nichts')

    ! ---- Setzer atomar ---------------------------------------------------------------------------------------
    f = sources(1)
    call require(store%set_position(f, [1.0_c_float, 2.0_c_float, 3.0_c_float], 0.5_c_float), 'Ort gesetzt')
    call require(.not. store%set_position(f, [nan, 0.0_c_float, 0.0_c_float], 0.5_c_float), 'Ort NaN abgewiesen')
    call require(.not. store%set_position(f, [0.0_c_float, 0.0_c_float, 0.0_c_float], 10.01_c_float), &
                 'Radius über 10 abgewiesen')
    call require(.not. store%set_position(f, [0.0_c_float, 0.0_c_float, 0.0_c_float], -0.1_c_float), 'Radius negativ')
    call require(store%sources(1)%position(3) == 3.0_c_float .and. store%sources(1)%radius == 0.5_c_float, &
                 'Ort nach Ablehnung unverändert')
    call require(.not. store%set_radius(f, inf), 'Radius unendlich abgewiesen')
    call require(.not. store%set_strength(f, 16.01_c_float) .and. .not. store%set_strength(f, nan) &
                 .and. .not. store%set_strength(f, -0.01_c_float), 'Stärke außerhalb abgewiesen')
    call require(store%set_strength(f, 16.0_c_float) .and. store%set_strength(f, 0.0_c_float), 'Stärke 0 bis 16')
    call require(.not. store%set_color(f, [1.0_c_float, -1.0_c_float, 1.0_c_float]) &
                 .and. .not. store%set_color(f, [inf, 1.0_c_float, 1.0_c_float]), 'Farbe außerhalb abgewiesen')
    call require(.not. store%set_light(f, 7, .false.), 'tote Lampe abgewiesen')
    call require(store%place_of(f) == PLACE_WORLD, 'Ort nach abgewiesener Lampe unverändert')
    call require(store%set_light(f, 7, .true.) .and. store%place_of(f) == PLACE_LIGHT, 'an Lampe gebunden')
    call store%light_removed(6)
    call require(store%place_of(f) == PLACE_LIGHT, 'andere Lampe entfernt: Bindung bleibt')
    call store%light_removed(7)
    call require(store%place_of(f) == PLACE_NONE .and. store%sources(1)%light == -1, 'Lampe entfernt: Bindung gelöst')
    call require(store%set_sun(f, .true.) .and. store%place_of(f) == PLACE_SUN, 'Sonne')
    call require(store%set_sun(f, .false.) .and. store%place_of(f) == PLACE_NONE, 'Sonne zurückgenommen')
    call require(store%set_position(f, [0.0_c_float, 0.0_c_float, 0.0_c_float], 0.1_c_float), 'wieder ein Ort')
    call require(store%set_sun(f, .false.) .and. store%place_of(f) == PLACE_WORLD, 'Sonne aus lässt den Ort')
    call require(store%set_light(f, -1, .false.) .and. store%place_of(f) == PLACE_WORLD, '-1 lässt einen Ort')

    ! ---- Gehaltene Profile, Weltleeren -------------------------------------------------------------------------
    call store%remove_profile(profiles(1))
    call require(store%profile_size(profiles(1)) == -1, 'entferntes Profil nicht mehr auflösbar')
    call require(store%profiles_used() == MAX_FLARE_PROFILES, 'von Quellen gehaltenes Profil bleibt belegt')
    call require(store%create_profile() == -1, 'gehaltener Platz nicht neu vergeben')
    call store%clear_sources()
    call require(store%sources_used() == 0, 'Weltleeren entfernt alle Quellen')
    call require(store%profiles_used() == MAX_FLARE_PROFILES - 1, 'Weltleeren gibt das ungehaltene Profil frei')
    call require(store%profile_size(profiles(2)) == 1, 'Profile des Besitzers bleiben')
    extra = store%create_profile()
    call require(extra >= 0 .and. extra /= profiles(1), 'freier Platz mit neuer Generation')
    call store%clear_all()
    call require(store%profiles_used() == 0 .and. store%profile_size(profiles(2)) == -1, 'Ende gibt alles frei')

    ! ---- Formen: Fläche gegen Polarquadratur, Energie unabhängig von der Größe ---------------------------------
    do kind = 0, FLARE_KINDS - 1
        expected = polar_area(kind)
        call require(abs(shape_area(kind) - expected) < 2.0e-3_c_float * expected, 'Formfläche ' // char(48 + kind))
    end do
    call require(abs(shape_area(FLARE_DISC) - real(disc_area(), c_float)) < 1.0e-3_c_float, 'Scheibe analytisch')
    a1 = element_amplitude(FLARE_RING, [1.0_c_float, 2.0_c_float, 0.5_c_float], [0.05_c_float, 0.05_c_float])
    a2 = element_amplitude(FLARE_RING, [1.0_c_float, 2.0_c_float, 0.5_c_float], [0.1_c_float, 0.05_c_float])
    call require(all(abs(a2 * 2.0_c_float - a1) < 1.0e-5_c_float * a1), 'doppelte Breite, halbe Helligkeit')
    a1 = element_amplitude(FLARE_DISC, [1.0_c_float, 1.0_c_float, 1.0_c_float], [0.05_c_float, 0.05_c_float])
    call require(abs(a1(1) * 0.05_c_float**2 * shape_area(FLARE_DISC) - FLARE_REFERENCE_AREA) < 1.0e-6_c_float, &
                 'Bezugsenergie')
    call require(flare_shape(FLARE_RING, 0.8_c_float, 0.0_c_float) > 0.99_c_float &
                 .and. flare_shape(FLARE_RING, 0.0_c_float, 0.0_c_float) < 1.0e-6_c_float, 'Ring hat seine Mitte frei')
    call require(flare_shape(FLARE_DISC, 1.0_c_float, 0.0_c_float) == 0.0_c_float, 'außerhalb des Kreises null')

    ! ---- Projektion ----------------------------------------------------------------------------------------------
    eye = [0.0_c_float, 1.0_c_float, 10.0_c_float]
    vp = matmul(perspective(FOV, ASPECT, NEAR, FAR), look_at(eye, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 0.0_c_float], 0.5_c_float)
    seen = look(frame)
    depth = depth_at(9.5_real64)
    call require(seen%shown .and. all(abs(seen%ndc) < 1.0e-6_c_float), 'Mitte des Bildes')
    call require(abs(seen%depth - depth) < 2.0e-7_c_float, 'Tiefe der Vorderseite')
    call require(abs(seen%pixels - 0.5_c_float / (10.0_c_float * tan(0.5_c_float * FOV)) * 0.5_c_float * HEIGHT) &
                 < 1.0e-4_c_float, 'Pixelradius')
    call require(abs(seen%window - 1.0_c_float) < 1.0e-6_c_float, 'Randfenster in der Mitte 1')
    call world(frame, 1, [0.5_c_float * 10.0_c_float * tan(0.5_c_float * FOV) * ASPECT, 1.0_c_float, 0.0_c_float], &
               0.5_c_float)
    seen = look(frame)
    call require(abs(seen%ndc(1) - 0.5_c_float) < 1.0e-5_c_float .and. abs(seen%ndc(2)) < 1.0e-6_c_float, 'halb rechts')
    call world(frame, 1, [0.0_c_float, 1.0_c_float + 10.0_c_float * tan(0.5_c_float * FOV) * 0.99_c_float, &
                          0.0_c_float], 0.5_c_float)
    seen = look(frame)
    call require(seen%shown .and. seen%window > 0.0_c_float .and. seen%window < 1.0_c_float, 'Randfenster am Rand')
    call world(frame, 1, [0.0_c_float, 1.0_c_float + 10.0_c_float * tan(0.5_c_float * FOV) * 1.2_c_float, &
                          0.0_c_float], 0.5_c_float)
    call require(.not. look_shown(frame), 'außerhalb des Bildes nicht gezeigt')
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 20.0_c_float], 0.5_c_float)
    call require(.not. look_shown(frame), 'hinter der Kamera nicht gezeigt')
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 9.95_c_float], 0.01_c_float)
    call require(.not. look_shown(frame), 'vor der Nah-Ebene nicht gezeigt')
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 9.0_c_float], 2.0_c_float)
    seen = look(frame)
    call require(seen%shown .and. seen%depth == 0.0_c_float, 'Kamera in der Leuchtfläche: Vorderseite bei 0')
    call require(seen%pixels == FLARE_MAX_PIXELS, 'Pixelradius höchstens 32')
    call world(frame, 1, [0.0_c_float, 1.0_c_float, -150.0_c_float], 0.0_c_float)
    seen = look(frame)
    call require(seen%pixels == FLARE_MIN_PIXELS .and. abs(seen%depth - depth_at(160.0_real64)) < 2.0e-7_c_float, &
                 'Pixelradius mindestens ein halber, Radius 0')
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 0.0_c_float], 0.5_c_float)
    frame%color(:, 1) = 0.0_c_float
    call require(.not. look_shown(frame), 'schwarze Quelle nicht gezeigt')
    ! Große Koordinaten: dieselbe Lage 100 km vom Ursprung.
    eye = [1.0e5_c_float, 1.0_c_float, 1.0e5_c_float + 10.0_c_float]
    vp = matmul(perspective(FOV, ASPECT, NEAR, FAR), look_at(eye, [1.0e5_c_float, 1.0_c_float, 1.0e5_c_float], &
                                                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    call world(frame, 1, [1.0e5_c_float, 1.0_c_float, 1.0e5_c_float], 0.5_c_float)
    seen = look(frame)
    ! Die Matrix selbst ist einfach genau (wie auf der Karte): 4·10⁻⁵ in Bild und Tiefe, rund 4 cm in 10 m.
    call require(seen%shown .and. all(abs(seen%ndc) < 1.0e-4_c_float) .and. abs(seen%depth - depth) < 1.0e-4_c_float, &
                 'große Koordinaten')
    ! Geneigte Kamera: Rechts in der Welt liegt bei 90 Grad Neigung im Bild auf der Hochachse.
    eye = [0.0_c_float, 1.0_c_float, 10.0_c_float]
    vp = rolled_view(acos(0.0_c_float))
    call world(frame, 1, [0.5_c_float * 10.0_c_float * tan(0.5_c_float * FOV), 1.0_c_float, 0.0_c_float], 0.5_c_float)
    seen = look(frame)
    call require(abs(seen%ndc(1)) < 1.0e-5_c_float .and. abs(abs(seen%ndc(2)) - 0.5_c_float) < 1.0e-5_c_float, &
                 'geneigte Kamera')
    ! Sonne: Richtung, Tiefe 1, Winkelradius, Farbe auf den hellsten Kanal normiert.
    vp = matmul(perspective(FOV, ASPECT, NEAR, FAR), look_at(eye, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    frame = flare_frame(count=1)
    frame%place(1) = PLACE_SUN
    frame%color(:, 1) = [2.0_c_float, 2.0_c_float, 2.0_c_float]
    seen = project_flare(frame, 1, vp, eye, [0.0_c_float, 0.0_c_float, -1.0_c_float], SUN_DISC_RADIUS, &
                         [4.0_c_float, 2.0_c_float, 1.0_c_float], tan(0.5_c_float * FOV), HEIGHT, NEAR)
    call require(seen%shown .and. all(abs(seen%ndc) < 1.0e-6_c_float) .and. seen%depth == 1.0_c_float, 'Sonne vorn')
    call require(abs(seen%pixels - SUN_DISC_RADIUS / tan(0.5_c_float * FOV) * 0.5_c_float * HEIGHT) < 1.0e-4_c_float, &
                 'Sonnenradius')
    call require(all(abs(seen%color - [2.0_c_float, 1.0_c_float, 0.5_c_float]) < 1.0e-6_c_float), 'Sonnenfarbe')
    seen = project_flare(frame, 1, vp, eye, [0.0_c_float, 0.0_c_float, 1.0_c_float], SUN_DISC_RADIUS, &
                         [4.0_c_float, 2.0_c_float, 1.0_c_float], tan(0.5_c_float * FOV), HEIGHT, NEAR)
    call require(.not. seen%shown, 'Sonne hinten')
    seen = project_flare(frame, 1, vp, eye, [0.0_c_float, 0.0_c_float, -1.0_c_float], SUN_DISC_RADIUS, &
                         [0.0_c_float, 0.0_c_float, 0.0_c_float], tan(0.5_c_float * FOV), HEIGHT, NEAR)
    call require(.not. seen%shown, 'Sonne ohne Licht')

    ! ---- Kegel einer Lampe wie in lamps.glsl -------------------------------------------------------------------
    call require(cone_factor([0.0_c_float, 0.0_c_float, 1.0_c_float, 0.9_c_float, 0.8_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 5.0_c_float]) &
                 == 1.0_c_float, 'Kegel auf das Auge')
    call require(cone_factor([0.0_c_float, 0.0_c_float, -1.0_c_float, 0.9_c_float, 0.8_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 5.0_c_float]) &
                 == 0.0_c_float, 'Kegel abgewandt')
    expected = ((0.85_c_float - 0.8_c_float) / (0.9_c_float - 0.8_c_float))**2
    call require(abs(cone_factor([0.0_c_float, 0.0_c_float, 1.0_c_float, 0.9_c_float, 0.8_c_float], &
                                 [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                 [sqrt(1.0_c_float - 0.85_c_float**2), 0.0_c_float, 0.85_c_float]) - expected) &
                 < 1.0e-5_c_float, 'Kegel am Rand quadratisch')
    call require(cone_factor([0.0_c_float, 0.0_c_float, -1.0_c_float, 0.9_c_float, 0.0_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 5.0_c_float]) &
                 == 1.0_c_float, 'Punktlicht ohne Kegel')

    ! ---- Lage der Elemente ---------------------------------------------------------------------------------------
    element = flare_element(axis=-1.0_c_float, size=0.2_c_float, aspect=2.0_c_float)
    call place_element(element, [0.4_c_float, -0.3_c_float], ASPECT, center, half)
    call require(all(abs(center - [-0.4_c_float, 0.3_c_float]) < 1.0e-6_c_float), 'gespiegelt durch die Mitte')
    call require(all(abs(half - [0.4_c_float / ASPECT, 0.2_c_float]) < 1.0e-6_c_float), 'Größe in Bildhöhen')
    element%axis = 0.0_c_float
    call place_element(element, [0.4_c_float, -0.3_c_float], ASPECT, center, half)
    call require(all(center == 0.0_c_float), 'axis 0 in der Bildmitte')

    ! ---- Dauerblendung: Stärke, Weltleeren -------------------------------------------------------------------------
    call require(store%glare == 0.0_c_float, 'Dauerblendung anfangs aus')
    call require(store%set_glare(0.5_c_float) .and. store%glare == 0.5_c_float, 'Dauerblendung 0,5')
    call require(.not. store%set_glare(nan), 'Dauerblendung NaN abgewiesen')
    call require(.not. store%set_glare(inf), 'Dauerblendung unendlich abgewiesen')
    call require(.not. store%set_glare(-0.01_c_float), 'Dauerblendung negativ abgewiesen')
    call require(.not. store%set_glare(1.01_c_float), 'Dauerblendung über 1 abgewiesen')
    call require(store%glare == 0.5_c_float, 'Dauerblendung bleibt nach Fehlern')
    call require(store%set_glare(1.0_c_float) .and. store%glare == 1.0_c_float, 'Dauerblendung 1')
    call store%clear_sources()
    call require(store%glare == 0.0_c_float, 'Weltleeren nimmt die Dauerblendung zurück')

    ! ---- Abnahme mit dem Abstand zur Lampe: r²/(r² + d²) -------------------------------------------------------
    call require(reach_factor([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                              5.0_c_float) == 1.0_c_float, 'Abstand 0: volle Blendung')
    call require(abs(reach_factor([1.0_c_float, 2.0_c_float, 3.0_c_float], [4.0_c_float, 6.0_c_float, 3.0_c_float], &
                                  5.0_c_float) - 0.5_c_float) < 1.0e-6_c_float, 'an der Reichweite halb')
    call require(abs(reach_factor([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 10.0_c_float, 0.0_c_float], &
                                  5.0_c_float) - 0.2_c_float) < 1.0e-6_c_float, 'doppelte Reichweite ein Fünftel')
    call require(reach_factor([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0e4_c_float, 0.0_c_float], &
                              0.0_c_float) == 1.0_c_float, 'ohne Reichweite keine Abnahme')
    frame = flare_frame()
    call world(frame, 1, [0.0_c_float, 1.0_c_float, 0.0_c_float], 0.1_c_float)
    frame%reach(1) = 10.0_c_float
    seen = project_flare(frame, 1, vp, eye, [0.0_c_float, 1.0_c_float, 0.0_c_float], SUN_DISC_RADIUS, &
                         [1.0_c_float, 1.0_c_float, 1.0_c_float], tan(0.5_c_float * FOV), HEIGHT, NEAR)
    call require(abs(seen%reach - 100.0_c_float / (100.0_c_float + sum((eye - [0.0_c_float, 1.0_c_float, &
                 0.0_c_float])**2))) < 1.0e-6_c_float .and. all(seen%color == frame%color(:, 1)), &
                 'Projektion: Abstand nur für die Blendung')

    ! ---- Form des Schleiers über dem Winkel ----------------------------------------------------------------------
    call require(glare_spread(0.0_c_float) == 1.0_c_float, 'Schleier an der Quelle 1')
    call require(abs(glare_spread(GLARE_CORE) - 0.5_c_float) < 1.0e-6_c_float, 'Schleier bei 1 Grad halb')
    call require(abs(GLARE_CORE - chord_of(1.0_real64)) < 1.0e-8_c_float .and. &
                 abs(GLARE_FADE - chord_of(30.0_real64)) < 1.0e-7_c_float .and. &
                 abs(GLARE_END - chord_of(45.0_real64)) < 1.0e-7_c_float, 'Sehnen von 1, 30 und 45 Grad')
    expected = GLARE_CORE**2 / (chord_of(10.0_real64)**2 + GLARE_CORE**2)
    call require(abs(glare_spread(chord_of(10.0_real64)) - expected) < 1.0e-7_c_float, 'Schleier bei 10 Grad wie 1/θ²')
    call require(glare_spread(GLARE_END) == 0.0_c_float .and. glare_spread(1.0_c_float) == 0.0_c_float, &
                 'Schleier ab 45 Grad null')
    kind = 0
    do i = 1, 999
        if (glare_spread(real(i, c_float) * 0.001_c_float) > glare_spread(real(i - 1, c_float) * 0.001_c_float)) &
            kind = kind + 1
    end do
    call require(kind == 0, 'Schleier fällt mit dem Winkel')
    ray = glare_direction([0.0_c_float, 0.0_c_float], [0.8_c_float, 0.45_c_float])
    call require(all(ray == [0.0_c_float, 0.0_c_float, -1.0_c_float]), 'Bildmitte blickt entlang -z')
    ray = glare_direction([1.0_c_float, -1.0_c_float], [tan(0.5_c_float * FOV) * ASPECT, tan(0.5_c_float * FOV)])
    call require(abs(norm2(ray) - 1.0_c_float) < 1.0e-6_c_float .and. ray(1) > 0.0_c_float .and. ray(2) < 0.0_c_float &
                 .and. abs(ray(2) / ray(3) - tan(0.5_c_float * FOV)) < 1.0e-6_c_float, 'Ecke rechts unten')
    ! Raumwinkel: Integral über die Kugel mit u = c² (glare_solid_angle) gegen ein Raster über Polar- und Azimutwinkel
    ! mit der Sehne aus den Richtungen selbst.
    solid = glare_solid_angle()
    expected = sphere_solid_angle()
    call require(abs(solid / expected - 1.0_c_float) < 2.0e-3_c_float, 'Raumwinkel des Schleiers gegen Kugelraster')
    ! Ohne Ausblenden geschlossen π c0² ln(1 + c²/c0²) bis zur Sehne von 30 Grad; mit Ausblenden etwas mehr.
    expected = real(acos(-1.0_real64) * GLARE_CORE**2 * log(1.0_real64 + (GLARE_FADE / GLARE_CORE)**2), c_float)
    call require(solid > expected .and. solid < expected * 1.2_c_float, 'Raumwinkel über dem geschlossenen Teil')
    print '(a, es11.4, a)', 'Dauerblendung: Raumwinkel des Schleiers ', solid, ' sr'

    if (failures > 0) then
        print '(a,i0,a)', 'flares_check: ', failures, ' Prüfungen gescheitert'
        error stop 1
    end if
    print '(a)', 'flares_check: alle Prüfungen bestanden'

contains

    subroutine require(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (.not. condition) then
            print '(2a)', 'FEHLER: ', what
            failures = failures + 1
        end if
    end subroutine require

    subroutine refuse_element(candidate, what)
        type(flare_element), intent(in) :: candidate
        character(len=*), intent(in) :: what

        call require(.not. store%add_element(p, candidate), what // ' abgewiesen')
    end subroutine refuse_element

    subroutine world(frame, k, position, radius)
        type(flare_frame), intent(inout) :: frame
        integer, intent(in) :: k
        real(c_float), intent(in) :: position(3), radius

        frame%count = k
        frame%place(k) = PLACE_WORLD
        frame%position(:, k) = position
        frame%radius(k) = radius
        frame%color(:, k) = 1.0_c_float
        frame%cone(:, k) = 0.0_c_float
    end subroutine world

    function look(frame) result(seen)
        type(flare_frame), intent(in) :: frame
        type(flare_projection) :: seen

        seen = project_flare(frame, 1, vp, eye, [0.0_c_float, 1.0_c_float, 0.0_c_float], SUN_DISC_RADIUS, &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float], tan(0.5_c_float * FOV), HEIGHT, NEAR)
    end function look

    logical function look_shown(frame) result(shown)
        type(flare_frame), intent(in) :: frame
        type(flare_projection) :: seen

        seen = look(frame)
        shown = seen%shown
    end function look_shown

    ! Tiefe 0 bis 1 eines Punkts in dieser Entfernung vor der Kamera (perspective in math3d.f90).
    real(c_float) function depth_at(distance) result(depth)
        real(real64), intent(in) :: distance
        depth = real(real(FAR, real64) / (real(FAR, real64) - NEAR) * (1.0_real64 - NEAR / distance), c_float)
    end function depth_at

    function rolled_view(roll) result(m)
        real(c_float), intent(in) :: roll
        real(c_float) :: m(4, 4), forward(3), right(3), up(3)

        forward = normalize([0.0_c_float, 0.0_c_float, -1.0_c_float])
        right = normalize(cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float]))
        up = cross(right, forward)
        call roll_axes(roll, right, up)
        m = matmul(perspective(FOV, ASPECT, NEAR, FAR), look_at(eye, eye + forward, up))
    end function rolled_view

    ! Fläche der Form in Polarkoordinaten (doppelt genau, eigene Rechnung, unabhängig vom Raster in shape_area).
    real(c_float) function polar_area(kind) result(area)
        integer, intent(in) :: kind

        integer, parameter :: RINGS = 1200, SPOKES = 2400
        real(real64), parameter :: PI = acos(-1.0_real64)
        real(real64) :: total, r, angle
        integer :: i, j

        total = 0.0_real64
        do i = 1, RINGS
            r = (i - 0.5_real64) / RINGS
            do j = 1, SPOKES
                angle = 2.0_real64 * PI * (j - 0.5_real64) / SPOKES
                total = total + flare_shape(kind, real(r * cos(angle), c_float), real(r * sin(angle), c_float)) * r
            end do
        end do
        area = real(total * (1.0_real64 / RINGS) * (2.0_real64 * PI / SPOKES), c_float)
    end function polar_area

    ! Sehne zum Winkel in Grad.
    real(c_float) function chord_of(degrees) result(c)
        real(real64), intent(in) :: degrees
        c = real(2.0_real64 * sin(degrees * acos(-1.0_real64) / 360.0_real64), c_float)
    end function chord_of

    ! Raumwinkel des Schleiers um die Richtung (0, 0, −1) auf einem Raster über Polar- und Azimutwinkel: Richtung je
    ! Zelle, Sehne als Abstand der beiden Vektoren, Gewicht sin θ dθ dφ.
    real(c_float) function sphere_solid_angle() result(solid)
        integer, parameter :: POLAR = 20000, AZIMUTH = 16
        real(real64), parameter :: PI = acos(-1.0_real64)
        real(real64) :: theta, phi, d(3), total
        integer :: i, j

        total = 0.0_real64
        do i = 1, POLAR
            ! Bis 50 Grad: dahinter ist der Schleier null.
            theta = (i - 0.5_real64) * (50.0_real64 * PI / 180.0_real64) / POLAR
            do j = 1, AZIMUTH
                phi = (j - 0.5_real64) * 2.0_real64 * PI / AZIMUTH
                d = [sin(theta) * cos(phi), sin(theta) * sin(phi), -cos(theta)]
                total = total + glare_spread(real(norm2(d - [0.0_real64, 0.0_real64, -1.0_real64]), c_float)) &
                    * sin(theta)
            end do
        end do
        solid = real(total * (50.0_real64 * PI / 180.0_real64) / POLAR * 2.0_real64 * PI / AZIMUTH, c_float)
    end function sphere_solid_angle

    ! Scheibe 1 − smoothstep(0,7; 1; r) über den Einheitskreis, geschlossen: π · 0,7² + 2π ∫ (1 − s(t)) r dr.
    real(real64) function disc_area() result(area)
        real(real64), parameter :: PI = acos(-1.0_real64)
        real(real64) :: t, r, total
        integer :: i
        integer, parameter :: STEPS = 100000

        total = 0.0_real64
        do i = 1, STEPS
            t = (i - 0.5_real64) / STEPS
            r = 0.7_real64 + 0.3_real64 * t
            total = total + (1.0_real64 - t * t * (3.0_real64 - 2.0_real64 * t)) * r
        end do
        area = PI * 0.49_real64 + 2.0_real64 * PI * total * 0.3_real64 / STEPS
    end function disc_area

end program flares_check
