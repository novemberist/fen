! Area: assets
! Pfadschalter ohne Datei-, Welt- oder GPU-Zugriff: Werte, Lebensdauervertrag und Meldungswortlaut.
program model_rules_check
    use :: model_rules, only: model_rule_index, model_rule_set, RULE_FULL_MATERIALS, RULE_HANDEDNESS, &
        RULE_SKIN_WEIGHTS, RULE_MATERIAL_UVS, RULE_UV_INPUTS, RULE_SKIN_NORMALS, &
        RULE_KEEP_NODES, RULE_SOURCE_NORMALS, MODEL_RULE_KINDS
    use :: height_materials, only: height_registry
    use :: height_maps, only: height_assignment
    use :: height_import, only: height_parallax_settings
    use :: height_parallax_rules, only: parallax_registry
    use :: uv_program_rules, only: uv_program_registry, uv_assignment, uv_dependent_map
    implicit none
    type(model_rule_set) :: rules, independent
    integer, parameter :: SWITCHES(8) = [RULE_FULL_MATERIALS, RULE_HANDEDNESS, &
        RULE_SKIN_WEIGHTS, RULE_MATERIAL_UVS, RULE_UV_INPUTS, RULE_SKIN_NORMALS, RULE_KEEP_NODES, RULE_SOURCE_NORMALS]
    ! Unabhängiges Orakel für alle Werte (Zeilen 0..3, Spalten die acht Arten).
    integer, parameter :: EXPECTED(0:3, 8) = reshape([0,1,0,0, 0,1,0,0, &
        0,1,0,0, 0,1,0,0, 0,1,2,3, 0,1,0,0, 0,1,0,0, 0,1,0,0], [4,8])
    character(len=100), parameter :: NOTICES(8) = [character(len=100) :: &
        'Hinweis: Vollständige glTF-Materialien für p muss vor dem Laden gesetzt werden.', &
        'Hinweis: Tangentenhändigkeit für p muss vor dem Laden gesetzt werden.', &
        'Hinweis: Hautgewichte für p müssen vor dem Laden gesetzt werden.', &
        'Hinweis: UV-Lagen der Materialkarten für p müssen vor dem Laden gesetzt werden.', &
        'Hinweis: Eingaben der UV-Programme für p müssen vor dem Laden gesetzt werden.', &
        'Hinweis: Hautnormalen für p müssen vor dem Laden gesetzt werden.', &
        'Hinweis: Erhalt der Modellknoten für p muss vor dem Laden gesetzt werden.', &
        'Hinweis: Quellnormalen der Haut für p müssen vor dem Laden gesetzt werden.']
    character(len=:), allocatable :: message, long_path
    character(len=32) :: path
    integer :: k, n, value, chosen, failures
    logical :: ok

    failures = 0
    do k = 1, size(SWITCHES)
        call check(rules%get('unbekannt', SWITCHES(k)) == 0, 'Vorgabe ohne Eintrag')
        do value = -1, 4
            chosen = 0
            if (value >= 0 .and. value <= 3) chosen = EXPECTED(value, k)
            ok = rules%set('p', SWITCHES(k), value, .false., message)
            call check(ok .and. len(message) == 0, 'Setzen und Überschreiben vor Laden')
            call check(rules%get('p', SWITCHES(k)) == chosen, 'zulässige Werte und Rückfall')
        end do
        ok = rules%set('p', SWITCHES(k), 0, .true., message)
        call check(ok .and. len(message) == 0, 'gleicher Wert nach Laden')
        value = 1
        ok = rules%set('p', SWITCHES(k), value, .true., message)
        call check(.not. ok, 'abweichender Wert nach Laden abgewiesen')
        call check(message == trim(NOTICES(k)), 'bisheriger vollständiger Hinweistext')
        call check(len(message) == len_trim(NOTICES(k)), 'Hinweis ohne zusätzliches Leerzeichen')
        call check(rules%get('p', SWITCHES(k)) == 0, 'Abweisung erhält alten Stand')
        ! Auch nach Freigabe bleibt die Angabe; loaded kommt jeweils vom Modellcache.
        ok = rules%set('p', SWITCHES(k), value, .false., message)
        call check(ok, 'nach Freigabe wieder setzbar')
        ok = rules%set('p', SWITCHES(k), value, .true., message)
        call check(ok .and. len(message) == 0, 'expliziter gleicher Wert bleibt still')
        ok = rules%set('p', SWITCHES(k), 0, .true., message)
        call check(.not. ok, 'auch Rücknahme nach Laden abgewiesen')
        call check(rules%get('p', SWITCHES(k)) == value, 'Abweisung erhält eigenen Wert')
        call check(independent%get('p', SWITCHES(k)) == 0, 'Vorräte verschiedener Caches unabhängig')
    end do

    ! Teil zuerst, dann Dateipfad: Keine Vererbung und kein Überschreiben zwischen beiden Schlüsseln.
    ok = rules%set('scene.glb#mesh2', RULE_FULL_MATERIALS, 1, .false.)
    call check(ok, 'Teil vor Dateipfad setzen')
    call check(rules%get('scene.glb', RULE_FULL_MATERIALS) == 0, 'Teil setzt nicht Dateipfad')
    ok = rules%set('scene.glb', RULE_FULL_MATERIALS, 0, .false.)
    call check(ok, 'Dateipfad nach Teil setzen')
    call check(rules%get('scene.glb#mesh2', RULE_FULL_MATERIALS) == 1, 'Teil bleibt eigenständig')
    call check(rules%get('scene.glb#mesh1', RULE_FULL_MATERIALS) == 0, 'anderer Teil ohne Eintrag')
    ok = rules%set('scene.glb', RULE_FULL_MATERIALS, 1, .false.)
    call check(ok, 'Dateipfad ändern')
    call check(rules%get('scene.glb#mesh1', RULE_FULL_MATERIALS) == 0, 'keine Vererbung vom Dateipfad')

    ! Mehrere Vergrößerungen des gemeinsamen Hashvorrats, alle Arten am gleichen Pfad.
    do n = 1, 4096
        write(path, '(a,i0)') 'models/tafel-', n
        do k = 1, size(SWITCHES)
            ok = rules%set(trim(path), SWITCHES(k), modulo(n+k, 4), .false.)
            call check(ok, 'viele Pfade setzen')
        end do
    end do
    do n = 1, 4096
        write(path, '(a,i0)') 'models/tafel-', n
        do k = 1, size(SWITCHES)
            call check(rules%get(trim(path), SWITCHES(k)) == EXPECTED(modulo(n+k, 4), k), &
                'Pfade und Arten bleiben beim Wachsen getrennt')
        end do
    end do

    long_path = repeat('langer-pfad/', 512)//'modell.glb#mesh12345'
    ok = rules%set(long_path, RULE_UV_INPUTS, 1, .false.)
    call check(ok .and. rules%get(long_path, RULE_UV_INPUTS) == 1, 'kein festes Pfadlängenlimit')
    ok = rules%set('', RULE_UV_INPUTS, 1, .false.)
    call check(ok .and. rules%get('', RULE_UV_INPUTS) == 1, 'leerer nativer Schlüssel wie bisher')
    ok = rules%set('p ', RULE_UV_INPUTS, 0, .false.)
    call check(ok .and. rules%get('p', RULE_UV_INPUTS) == 1, 'Leerzeichen am Pfadende unterscheiden')
    do k = 1, size(SWITCHES)
        ok = rules%set('grenze', SWITCHES(k), huge(1), .false.)
        call check(ok .and. rules%get('grenze', SWITCHES(k)) == 0, 'größter Integer wird Vorgabe')
        ok = rules%set('grenze', SWITCHES(k), -huge(1)-1, .false.)
        call check(ok .and. rules%get('grenze', SWITCHES(k)) == 0, 'kleinster Integer wird Vorgabe')
    end do
    ok = rules%set('p', 0, 1, .false., message)
    call check(.not. ok .and. len(message) == 0, 'Art unter Grenze ohne Tabellenzugriff')
    ok = rules%set('p', MODEL_RULE_KINDS+1, 1, .false., message)
    call check(.not. ok .and. len(message) == 0, 'Art über Grenze ohne Tabellenzugriff')
    call check(rules%get('p', 0) == 0, 'Lesen ungültiger Art')
    call check(rules%get('p', MODEL_RULE_KINDS+1) == 0, 'Lesen oberhalb Artengrenze')
    ok = independent%set('noch-nicht-geladen', RULE_FULL_MATERIALS, 0, .true., message)
    call check(ok .and. len(message) == 0, 'geladen ohne Angabe mit Vorgabe wiederholbar')
    ok = independent%set('p', RULE_HANDEDNESS, 1, .true., message)
    call check(.not. ok .and. message == trim(NOTICES(2)), 'geladen ohne Eintrag weist Änderung ab')
    call check(independent%get('p', RULE_HANDEDNESS) == 0, 'Abweisung legt keinen eigenen Wert an')
    call check_material_index()
    call check_fixed_registries()
    if (failures > 0) error stop 1
    print '(a)', 'model_rules_check: alle Prüfungen bestanden'

contains

    subroutine check_material_index()
        type(model_rule_index) :: entries, candidate
        character(len=32) :: name
        integer :: i, slot

        call check(entries%effective('p', 'Stein') == 0, 'ohne Regel kein Parametersatz')
        call entries%put('p', 'Stein', entries%vacant())
        call entries%put('p', '', entries%vacant())
        call check(entries%effective('p', 'Stein') == 1, 'Material vor später gesetztem Modell')
        call check(entries%effective('p', 'Holz') == 2, 'unbekanntes Material erbt Modell')
        call entries%put('p', '', entries%exact('p', ''))
        call check(entries%effective('p', 'Stein') == 1, 'Überschreiben lässt Materialvorrang bestehen')
        call entries%remove('p', 'Stein')
        call check(entries%effective('p', 'Stein') == 2, 'inherit entfernt eigenen Platz')
        call check(entries%vacant() == 1, 'kleinster freier Platz wird wiederverwendet')
        call entries%put('p', 'Stein', entries%vacant())
        candidate = entries
        call candidate%remove('p', '')
        call check(entries%effective('p', 'Holz') == 2, 'Kandidatenfehler verändert Original nicht')
        call check(candidate%effective('p', 'Holz') == 0, 'Kandidat besitzt eigenen Index')
        call entries%remove('nie', '')
        call check(entries%effective('p', 'Stein') == 1, 'fehlende Rücknahme bleibt wirkungslos')
        call check(entries%exact('p ', 'Stein  ') == 1, 'Fortran-Endleerzeichen wie bisher')
        call entries%clear()

        ! Zusammensetzungen, die mit einem freien Trenner kollidieren würden; dazu echte Nullbytes.
        call entries%put('a:b', 'c', entries%vacant(), 0)
        call entries%put('a', 'b:c', entries%vacant(), 0)
        call entries%put('a:b', 'c', entries%vacant(), 1)
        call entries%put('a'//achar(0)//'b', 'c', entries%vacant(), -huge(1)-1)
        call entries%put('a', 'b'//achar(0)//'c', entries%vacant(), huge(1))
        call check(entries%exact('a:b', 'c', 0) == 1, 'Pfadgrenze eindeutig')
        call check(entries%exact('a', 'b:c', 0) == 2, 'Materialgrenze eindeutig')
        call check(entries%exact('a:b', 'c', 1) == 3, 'Kartenkanäle getrennt')
        call check(entries%exact('a'//achar(0)//'b', 'c', -huge(1)-1) == 4, 'Nullbyte und kleinster Kanal')
        call check(entries%exact('a', 'b'//achar(0)//'c', huge(1)) == 5, 'Nullbyte und größter Kanal')
        call entries%clear()
        call entries%put('scene.glb#mesh2', '', entries%vacant())
        call check(entries%effective('scene.glb', '') == 0, 'Materialregeln erben keinen Dateipfad')
        call check(entries%effective('scene.glb#mesh1', '') == 0, 'Materialregeln trennen Szenenteile')
        call entries%clear()
        do i = 1, 4096
            write(name, '(a,i0)') 'material-', i
            slot = entries%vacant()
            call entries%put('p', trim(name), slot, mod(i, 6))
        end do
        do i = 1, 4096
            write(name, '(a,i0)') 'material-', i
            call check(entries%effective('p', trim(name), mod(i, 6)) == i, 'Materialindex wächst ohne Vermischung')
        end do
        call entries%clear()
        do i = 1, 256
            write(name, '(i0)') i
            call check(entries%vacant(256) == i, '256 Plätze in unveränderter Folge')
            call entries%put(trim(name), '', entries%vacant(256))
        end do
        call check(entries%vacant(256) == 0, 'Grenze 256 bleibt bestehen')
        call entries%remove('128', '')
        call check(entries%vacant(256) == 128, 'Lücke bei vollem Vorrat nutzbar')
        call check(entries%exact('129', '') == 129, 'Entfernen verschiebt keine Parametersätze')
        call entries%clear()
        call check(entries%vacant(256) == 1, 'Abbau gibt alle Indexplätze frei')
        call entries%put('p', ' ', entries%vacant())
        call check(entries%effective('p', 'Holz') == 1, 'feste Register: Leerzeichen gelten als Modell')
        call check(entries%effective('p', 'Holz', strict_empty=.true.) == 0, &
            'alte Zweipass-Suche: nur Länge null ist Modellregel')
        call check(entries%effective('p', '', strict_empty=.true.) == 1, 'leeres Material trifft Leerzeichenregel')
    end subroutine check_material_index

    ! Die echten Hüllen prüfen die Zuordnung mit ihren eigenen Parametersätzen und unveränderten Grenzen.
    ! Vorhandene Fachtests prüfen darüber hinaus Halter, ungültige Kandidaten und Bildwerte.
    subroutine check_fixed_registries()
        type(height_registry) :: heights
        type(parallax_registry) :: parallax
        type(uv_program_registry) :: programs
        type(height_assignment) :: assignment
        type(height_parallax_settings) :: settings
        type(uv_assignment) :: uv
        type(uv_dependent_map) :: dependent
        character(len=32) :: name
        character(len=:), allocatable :: error
        integer :: i, before
        logical :: found, enabled, accepted

        dependent%image = ''
        do i = 1, 256
            write(name, '(a,i0)') 'regel-', i
            accepted = heights%set(trim(name), '', .false., .false., assignment)
            call check(accepted, 'Höhenregister: 256 Sperren')
            accepted = parallax%set(trim(name), '', .false., .false., settings)
            call check(accepted, 'Parallaxregister: 256 Sperren')
            accepted = programs%set(trim(name), '', 0, .false., uv, error)
            call check(accepted, 'UV-Register: 256 Sperren')
            accepted = programs%set_dependent(trim(name), '', .false., dependent, error)
            call check(accepted, 'Abhängigkeitsregister: 256 Sperren')
        end do
        call check(.not. heights%set('voll', '', .false., .false., assignment), '257. Höhenregel abgewiesen')
        call check(.not. parallax%set('voll', '', .false., .false., settings), '257. Parallaxregel abgewiesen')
        call check(.not. programs%set('voll', '', 0, .false., uv, error), '257. UV-Regel abgewiesen')
        call check(error == 'UV-Programm: Vorrat von 256 Regeln erschöpft.', 'UV-Grenzmeldung unverändert')
        call check(.not. programs%set_dependent('voll', '', .false., dependent, error), &
            '257. Abhängigkeitsregel abgewiesen')
        call check(error == 'Abhängigkeitskarte: Vorrat von 256 Regeln erschöpft.', &
            'Abhängigkeits-Grenzmeldung unverändert')
        accepted = heights%set('regel-128', '', .true., .false., assignment)
        call check(accepted, 'Höhenregel entfernen bei vollem Vorrat')
        accepted = heights%set('neu', 'Stein', .false., .false., assignment)
        call check(accepted, 'Höhenlücke wiederverwenden')
        call heights%get('neu', 'Stein', assignment, found, enabled)
        call check(found .and. .not. enabled, 'Höhensperre bleibt ausdrücklicher Satz')
        settings%min_steps = 6
        accepted = parallax%set('regel-128', '', .false., .true., settings)
        call check(accepted, 'Parallaxregel bei vollem Vorrat ersetzen')
        call parallax%get('regel-128', 'Stein', settings, found, enabled)
        call check(found .and. enabled .and. settings%min_steps == 6, 'letzte Parallaxangabe ersetzt Satz')
        before = parallax%changes
        call parallax%destroy()
        call parallax%get('regel-128', 'Stein', settings, found, enabled)
        call check(.not. found .and. parallax%changes > before, 'Parallaxabbau leert Regeln und meldet Änderung')
        accepted = parallax%set('nach-abbau', '', .false., .true., settings)
        call check(accepted, 'Parallaxregister nach Abbau wieder benutzbar')
        call heights%destroy()
        call heights%get('neu', 'Stein', assignment, found, enabled)
        call check(.not. found, 'Höhenabbau leert auch Index')
        call programs%destroy()
        call programs%get('regel-1', '', 0, uv, found)
        call check(.not. found, 'UV-Abbau leert auch Index')
        call programs%get_dependent('regel-1', '', dependent, found)
        call check(.not. found, 'Abhängigkeitsabbau leert auch Index')
        call check(programs%rule_count() == 0 .and. programs%dependent_count() == 0, 'Abbau leert beide Register')
    end subroutine check_fixed_registries

    subroutine check(condition, description)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: description
        if (condition) return
        failures = failures + 1
        if (failures <= 20) print '(2a)', 'FEHLER: ', description
    end subroutine check

end program model_rules_check
