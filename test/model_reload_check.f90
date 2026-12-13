! Area: assets
! Neuladen geladener Modelle ohne Grafikkarte, mit Prüfzeigern statt Texturen: Ein gescheiterter Bau (unlesbare Datei,
! fehlende oder kaputte Nebendatei) lässt jeden Zustand des alten Modells Byte für Byte stehen und wird beim nächsten
! Neuladen wieder versucht; ein gelungener hinterlässt nichts Altes und nichts doppelt.
program model_reload_check
    use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_float, c_int, c_int8_t, c_int32_t, c_loc, &
        c_null_char, c_null_ptr, c_ptr
    use :: derived_maps, only: derived_options
    use :: files, only: forget_file_signature, read_binary_file
    use :: image_sources, only: image_development
    use :: model_reader, only: forget_model_files
    use :: models, only: model_cache, model, model_part, offer_model, WISH_ON
    use :: model_source, only: source_model
    use :: primitives, only: make_cube
    use :: textures, only: texture_cache
    implicit none

    interface
        function getpid() bind(C, name='getpid') result(pid)
            import c_int
            integer(c_int) :: pid
        end function getpid
        function remove_directory(path) bind(C, name='rmdir') result(status)
            import c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function remove_directory
        function make_directory(path, mode) bind(C, name='mkdir') result(status)
            import c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
            integer(c_int) :: status
        end function make_directory
    end interface

    ! Ein Zustand als Text je Bereich: Byte für Byte, auch Zeiger und die Lage der Felder (unberührt heißt unberührt).
    type :: region
        character(len=:), allocatable :: label, content
    end type region
    type :: file_name
        character(len=:), allocatable :: path
    end type file_name

    character(len=:), allocatable :: folder, plain, pictured, tall, skin, bin, case_name
    type(file_name), allocatable :: written(:)
    type(model_cache) :: cache
    type(texture_cache) :: pictures
    integer :: changed, failures = 0, checks = 0

    image_development = .true.
    folder = 'build/tmp/model_reload_check.' // number(int(getpid()))
    call make_folder('build/tmp')
    call make_folder(folder)
    allocate (written(0))
    call put(folder // '/hoehe.png', slurp('assets/textures/heights.png'))
    plain = slurp('assets/models/derived_maps.gltf')
    pictured = swapped_image(plain)
    tall = with_height(plain, 'hoehe.png')
    skin = slurp('assets/models/reacher_skin.gltf')
    bin = slurp('assets/models/reacher_skin.bin')
    call must('Texturvorrat', pictures%init(c_null_ptr, tokens=.true.))
    call must('Modellvorrat', cache%init(c_null_ptr))

    call unreadable_cases()
    call restored_case()
    call companion_cases()
    call level_cases()
    call fallback_case()
    call rebuild_cases()
    call carry_cases()
    call picture_cases()
    call derived_cases()
    call occlusion_cases()
    call shared_cases()
    call twin_cases()
    call name_cases()
    call offered_case()
    call growth_case()

    call clean_up()
    if (failures > 0) then
        print '(a, i0, a, i0)', 'model_reload_check: ', failures, ' Fehler von ', checks
        error stop 1
    end if
    print '(a)', 'model_reload_check: alle Prüfungen bestanden'

contains

    ! Leer, abgeschnitten, falsche Kennung, fehlt, zu große Längenangabe: alt, und zwar alles; die heile Fassung danach gilt.
    subroutine unreadable_cases()
        character(len=*), parameter :: KINDS(5) = [character(len=8) :: 'leer', 'halb', 'kennung', 'fehlt', 'zugroß']
        character(len=:), allocatable :: path, whole, text
        type(region), allocatable :: before(:)
        integer :: k, slot, generation

        whole = as_glb(skin_inline())
        do k = 1, size(KINDS)
            case_name = 'unlesbar ' // trim(KINDS(k))
            path = folder // '/broken_' // trim(KINDS(k)) // '.glb'
            call put(path, whole)
            slot = cache%index_of(path, pictures)
            call dirty(slot)
            before = state_of(slot)
            text = whole
            select case (k)
            case (1)
                text = ''
            case (2)
                text = whole(:len(whole) / 2)
            case (3)
                text(1:4) = 'nein'
            case (5)
                ! Der Kopf nennt mehr Bytes, als es je geben kann.
                text(9:12) = word(huge(1_c_int32_t))
                text(13:16) = word(huge(1_c_int32_t) - 64)
            end select
            if (k == 4) then
                call remove_file(path)
            else
                call put(path, text)
            end if
            call reload()
            call check('gescheitert', changed == 0)
            call same_state(slot, before)
            call reload()
            call check('zweites Mal gescheitert', changed == 0)
            call same_state(slot, before)
            generation = cache%geometry_generation_of(slot)
            call put(path, as_glb(skin_inline() // ' '))
            call reload()
            call check('heile Fassung gilt', changed == 1 .and. cache%geometry_generation_of(slot) /= generation)
            call reload()
            call check('danach ruhig', changed == 0)
        end do
    end subroutine unreadable_cases

    ! Steht nach dem Scheitern wieder der angewandte Inhalt da, ist nichts offen: kein Neubau, kein verlorener Wert.
    subroutine restored_case()
        character(len=:), allocatable :: path
        type(region), allocatable :: before(:)
        integer :: slot

        case_name = 'zurückgestellt'
        path = folder // '/restored.gltf'
        call put(path, plain)
        slot = cache%index_of(path, pictures)
        call dirty(slot)
        before = state_of(slot)
        call put(path, 'kaputt')
        call reload()
        call put(path, plain)
        call reload()
        call check('kein Neubau', changed == 0)
        call same_state(slot, before)
    end subroutine restored_case

    ! Der Fehler liegt neben der Modelldatei: ohne Änderung an ihr holt das nächste Neuladen den Bau nach.
    subroutine companion_cases()
        character(len=:), allocatable :: path
        type(region), allocatable :: before(:)
        integer :: slot, heights

        case_name = 'fehlende .bin'
        call make_folder(folder // '/bin')
        path = folder // '/bin/skin.gltf'
        call put(path, skin)
        call put(folder // '/bin/reacher_skin.bin', bin)
        slot = cache%index_of(path, pictures)
        call dirty(slot)
        before = state_of(slot)
        call put(path, skin // ' ')
        call remove_file(folder // '/bin/reacher_skin.bin')
        call reload()
        call check('gescheitert', changed == 0)
        call same_state(slot, before)
        call put(folder // '/bin/reacher_skin.bin', bin)
        call reload()
        call check('nachgeholt', changed == 1)
        call reload()
        call check('danach ruhig', changed == 0)

        case_name = 'fehlende Höhe'
        path = folder // '/tall.gltf'
        call put(path, plain)
        slot = cache%index_of(path, pictures)
        call dirty(slot)
        heights = cache%heights%maps%count()
        before = state_of(slot)
        call put(path, with_height(plain, 'eigene.png'))
        call reload()
        call check('gescheitert', changed == 0)
        call same_state(slot, before)
        call check('keine Höhe übrig', cache%heights%maps%count() == heights)
        call put(folder // '/eigene.png', slurp('assets/textures/heights.png'))
        call reload()
        call check('nachgeholt', changed == 1)
        call check('eine Höhe', cache%heights%maps%count() == heights + 1)

        ! Die geltende Höhe wird kaputt: Das alte Modell behält seine, und auch dieser Versuch kommt wieder.
        case_name = 'kaputte Höhe'
        call dirty(slot)
        before = state_of(slot)
        call put(folder // '/eigene.png', 'keine Höhe')
        call reload()
        call check('gescheitert', changed == 0)
        call same_state(slot, before)
        call check('die alte Höhe lebt', cache%heights%maps%count() == heights + 1)
        call put(folder // '/eigene.png', slurp('assets/textures/heights.png'))
        call reload()
        call check('gleiche Höhe wieder da: kein Neubau', changed == 0)
        call same_state(slot, before)
        call put(folder // '/eigene.png', slurp('assets/textures/stripes_rough.png'))
        call reload()
        call check('andere Höhe: gebaut', changed == 1)
        call check('eine Höhe', cache%heights%maps%count() == heights + 1)
        call reload()
        call check('danach ruhig', changed == 0)
    end subroutine companion_cases

    ! Automatische Stufen: Plätze, Bereiche und Namen entstehen beim Gelingen ohne Wachstum.
    subroutine level_cases()
        character(len=:), allocatable :: path, text
        integer :: slot, levels, first, total, fresh, level, before_triangles

        case_name = 'Stufen'
        path = folder // '/levels.obj'
        text = slurp('assets/models/ball.obj')
        call put(path, text)
        call cache%set_wish(path, WISH_ON, 0.0_c_float)
        slot = cache%index_of(path, pictures)
        levels = cache%detail_count(slot)
        call check('Wächter: Stufen', levels >= 1)
        call dirty(slot)
        first = cache%detail_slot(slot, 1)
        total = cache%resident_count()
        before_triangles = cache%triangles_of(slot)
        call put(path, text // '# neu' // new_line('a'))
        call reload()
        call check('gebaut', changed == 1)
        call check('gleiche Plätze', cache%detail_slot(slot, 1) == first .and. cache%detail_count(slot) == levels .and. &
                   cache%resident_count() == total)
        ! Andere Dreiecke: Die Stufen sind die eines frischen Modells derselben Datei.
        text = text(:index(text, new_line('a') // 'f ') + 3000)
        text = text(:index(text, new_line('a'), back=.true.))
        call put(path, text)
        call put(folder // '/levels_fresh.obj', text)
        call cache%set_wish(folder // '/levels_fresh.obj', WISH_ON, 0.0_c_float)
        call reload()
        fresh = cache%index_of(folder // '/levels_fresh.obj', pictures)
        call check('Wächter: andere Stufe', cache%triangles_of(first) > 0 .and. cache%triangles_of(slot) < before_triangles)
        call check('Stufen wie frisch', cache%detail_count(slot) == cache%detail_count(fresh))
        do level = 1, cache%detail_count(fresh)
            call check('Stufe wie frisch', cache%triangles_of(cache%detail_slot(slot, level)) == &
                       cache%triangles_of(cache%detail_slot(fresh, level)))
        end do
    end subroutine level_cases

    ! Beim Laden unlesbar: Der Ersatzwürfel bleibt, bis die Datei lesbar ist, auch wenn ihr Text derselbe bleibt.
    subroutine fallback_case()
        character(len=:), allocatable :: path
        integer :: slot, generation

        case_name = 'Ersatzwürfel'
        path = folder // '/bin/fallback.gltf'
        call put(path, skin)
        call remove_file(folder // '/bin/reacher_skin.bin')
        call forget()
        slot = cache%index_of(path, pictures)
        call check('Wächter: Würfel', .not. cache%valid(path))
        generation = cache%geometry_generation_of(slot)
        call reload()
        call check('bleibt Würfel', .not. cache%valid(path) .and. cache%geometry_generation_of(slot) == generation)
        call put(folder // '/bin/reacher_skin.bin', bin)
        call reload()
        call check('die Datei ist lesbar: gebaut', cache%valid(path))
        call reload()
        call check('danach ruhig', changed == 0)
    end subroutine fallback_case

    ! rebuild (Skript, reapply) an unveränderter Datei: gebaut, ohne Textur zu verlieren oder zu verdoppeln.
    subroutine rebuild_cases()
        character(len=:), allocatable :: path
        integer :: slot, live
        logical :: ok, rebuilt

        path = folder // '/rebuild.gltf'
        call put(path, tall)
        slot = cache%index_of(path, pictures)
        call dirty(slot)
        live = pictures%live_count()
        case_name = 'rebuild gelingt'
        rebuilt = cache%rebuild(path, pictures, ok)
        call check('gebaut', rebuilt .and. ok .and. pictures%live_count() == live)
        call reload()
        call check('danach ruhig', changed == 0)
    end subroutine rebuild_cases

    ! Was ein gelungener Bau behält: die Schablone immer (auch an den Stufen).
    subroutine carry_cases()
        character(len=:), allocatable :: path
        type(model), pointer :: shown
        integer :: slot
        logical :: ok, rebuilt

        case_name = 'Schablone an neuer Datei'
        path = folder // '/carry.glb'
        call put(path, as_glb(skin_inline()))
        slot = cache%index_of(path, pictures)
        call dirty(slot)
        call put(path, as_glb(skin_inline() // '   '))
        call reload()
        shown => cache%loaded_model(slot)
        call check('gebaut', changed == 1)
        call check('Schablone bleibt', shown%stencil_volume == 3 .and. shown%stencil_gate == 5)

        case_name = 'Schablone an gleicher Datei'
        rebuilt = cache%rebuild(path, pictures, ok)
        shown => cache%loaded_model(slot)
        call check('gebaut', rebuilt .and. ok)
        call check('Schablone bleibt', shown%stencil_volume == 3 .and. shown%stencil_gate == 5)

        case_name = 'Schablone an Stufen'
        slot = cache%index_of(folder // '/levels.obj', pictures)
        shown => cache%loaded_model(slot)
        shown%stencil_volume = 0
        shown%stencil_gate = 4
        call cache%follow(slot)
        call put(folder // '/levels.obj', slurp('assets/models/ball.obj') // '# drei' // new_line('a'))
        call reload()
        shown => cache%loaded_model(cache%detail_slot(slot, 1))
        call check('bleibt', changed == 1 .and. shown%stencil_gate == 4)
    end subroutine carry_cases

    ! Eingebettete Bilder: andere Datei, anderer Inhalt, neue Textur; die alte ist frei, gleiche Datei behält ihre.
    subroutine picture_cases()
        character(len=:), allocatable :: path
        type(model), pointer :: shown
        type(c_ptr) :: old
        integer :: slot, live
        logical :: ok, rebuilt

        case_name = 'eingebettetes Bild'
        path = folder // '/picture.gltf'
        call put(path, plain)
        slot = cache%index_of(path, pictures)
        live = pictures%live_count()
        shown => cache%loaded_model(slot)
        old = shown%parts(1)%texture
        rebuilt = cache%rebuild(path, pictures, ok)
        shown => cache%loaded_model(slot)
        call check('gleiche Datei: dieselbe Textur', rebuilt .and. c_associated(shown%parts(1)%texture, old))
        call put(path, pictured)
        call reload()
        shown => cache%loaded_model(slot)
        call check('gebaut', changed == 1)
        call check('andere Textur', .not. c_associated(shown%parts(1)%texture, old))
        call check('die alte ist frei', .not. pictures%holds(old))
        call check('nichts doppelt', pictures%live_count() == live)

        ! Ein Bild, das sich nicht entpacken lässt, ist kein gescheiterter Bau: Es zeigt das Ersatzbild wie beim Laden.
        case_name = 'defektes Bild'
        call put(path, defective_image(plain))
        call reload()
        shown => cache%loaded_model(slot)
        call check('gebaut', changed == 1)
        call check('Ersatzbild', c_associated(shown%parts(1)%texture, pictures%placeholder()))
        call put(path, plain)
        call reload()
        shown => cache%loaded_model(slot)
        call check('heiles Bild wieder da', changed == 1 .and. .not. c_associated(shown%parts(1)%texture, pictures%placeholder()))
        call check('nichts doppelt', pictures%live_count() == live)

    end subroutine picture_cases

    ! Abgeleitete Karten aus einem eingebetteten Bild folgen dessen Inhalt; alte und verworfene bleiben nicht liegen.
    subroutine derived_cases()
        character(len=:), allocatable :: path
        type(derived_options) :: options
        type(model), pointer :: shown
        type(c_ptr) :: old, old_surface
        integer :: slot, live

        case_name = 'abgeleitete Karte'
        path = folder // '/derived.gltf'
        call put(path, plain)
        options%normal = .true.
        options%surface = .true.
        call cache%set_derived(path, '', options, .false., pictures)
        slot = cache%index_of(path, pictures)
        shown => cache%loaded_model(slot)
        call check('Wächter: abgeleitet', all(shown%parts(1)%derived_ids > 0))
        old = shown%parts(1)%derived_normal
        old_surface = shown%parts(1)%derived_surface
        live = pictures%live_count()
        call put(path, pictured)
        call reload()
        shown => cache%loaded_model(slot)
        call check('neue Karte', changed == 1 .and. .not. c_associated(shown%parts(1)%derived_normal, old))
        call check('die alte ist frei', .not. pictures%holds(old) .and. pictures%live_count() == live)
        call check('neue Oberfläche', .not. c_associated(shown%parts(1)%derived_surface, old_surface))
        call check('die alte Oberfläche ist frei', .not. pictures%holds(old_surface))
    end subroutine derived_cases

    ! Verdeckungskarte eingebettet: synthetisch (ohne Oberflächenkarte) und gemischt (mit ihr). Nach dem Neubau ist die
    ! Karte neu, die alte frei und nichts doppelt.
    subroutine occlusion_cases()
        character(len=*), parameter :: FILES(2) = [character(len=13) :: 'ao_no_surface', 'ao_split']
        character(len=*), parameter :: NAMES(2) = [character(len=26) :: 'synthetische Verdeckung', &
                                                   'gemischte Verdeckung']
        character(len=:), allocatable :: path, text, changed_text
        type(model), pointer :: shown
        type(c_ptr) :: old
        integer :: slot, live, k

        do k = 1, size(FILES)
            case_name = trim(NAMES(k))
            path = folder // '/' // trim(FILES(k)) // '.gltf'
            text = with_occlusion(plain, k == 2)
            ! Die Verdeckung ist das dritte Bild; es bekommt den Inhalt des ersten.
            changed_text = with_uri(text, 3, uri_of(text, 1))
            call put(path, text)
            slot = cache%index_of(path, pictures)
            shown => cache%loaded_model(slot)
            call check('Wächter: Verdeckung gebunden', shown%parts(1)%texture_ids(3) > 0 .and. shown%parts(1)%file_surface_ao)
            old = shown%parts(1)%surface_texture
            live = pictures%live_count()
            call put(path, changed_text)
            call reload()
            shown => cache%loaded_model(slot)
            call check('neue Karte', changed == 1 .and. .not. c_associated(shown%parts(1)%surface_texture, old))
            call check('die alte ist frei', .not. pictures%holds(old))
            call check('nichts doppelt', pictures%live_count() == live)
        end do
    end subroutine occlusion_cases

    ! Zwei Modelle derselben Datei und eines mit demselben Bild von außen; scheitert das eine, behält es das gemeinsame Bild.
    subroutine shared_cases()
        character(len=:), allocatable :: path, outside
        type(model), pointer :: shown
        type(c_ptr) :: old, kept
        integer :: one, two, far, live

        case_name = 'gemeinsame Textur'
        path = folder // '/shared.gltf'
        outside = folder // '/outside.gltf'
        call put(folder // '/bild.png', slurp('assets/textures/stain.png'))
        call put(path, plain)
        call put(outside, with_picture(plain, 'bild.png') // ' ')
        one = cache%index_of(path, pictures)
        two = cache%index_of(path // '#mesh0', pictures)
        far = cache%index_of(outside, pictures)
        shown => cache%loaded_model(far)
        kept = shown%parts(1)%texture
        shown => cache%loaded_model(one)
        old = shown%parts(1)%texture
        live = pictures%live_count()
        call put(path, pictured)
        call reload()
        call check('beide gebaut', changed == 2)
        call check('die alte ist frei', .not. pictures%holds(old))
        call check('nichts doppelt', pictures%live_count() == live)
        call same_texture(one, two)
        ! Ein Modell mit einer Textur von außen: Nur das Scheitern des einen darf die gemeinsame nicht nehmen.
        call put(path, with_picture(plain, 'bild.png'))
        call reload()
        call same_texture(one, far)
        live = pictures%live_count()
        call put(outside, 'kaputt')
        call reload()
        call put(path, plain)
        call reload()
        shown => cache%loaded_model(far)
        call check('das gescheiterte hält das gemeinsame Bild', pictures%holds(kept) .and. c_associated(shown%parts(1)%texture, kept))
    end subroutine shared_cases

    ! Zwei Plätze derselben Datei (zweite Schreibweise): jeder eigens gebaut.
    subroutine twin_cases()
        character(len=:), allocatable :: path, odd
        integer :: one, two

        case_name = 'zweiter Platz'
        path = folder // '/twin.gltf'
        odd = folder // '/./twin.gltf'
        call put(path, plain)
        one = cache%index_of(path, pictures)
        two = cache%index_of(odd, pictures)
        call check('Wächter: zwei Plätze', one /= two)
        call put(path, plain // ' ')
        call reload()
        call check('beide gebaut', changed == 2)
        call reload()
        call check('danach ruhig', changed == 0)
    end subroutine twin_cases

    ! Namen, die wie ein eingebettetes Bild aussehen: Decal, Datei und fremde Datei bleiben, was sie sind.
    subroutine name_cases()
        character(len=:), allocatable :: path, text
        type(c_ptr) :: decal, file, other, sets, again, foreign
        integer(c_int8_t), allocatable :: bytes(:)
        logical :: ok
        integer :: slot, decal_slot, file_slot

        case_name = 'Namen'
        path = folder // '/haus.gltf'
        text = path // '#image0.png'
        call put(text, slurp('assets/textures/stain.png'))
        call put(path, plain)
        call put(folder // '/altes_haus.gltf', plain)
        decal = pictures%get(text, decal=.true.)
        decal_slot = pictures%last
        file = pictures%get(text)
        file_slot = pictures%last
        sets = pictures%from_pixels(path // '#image0', reshape([int(1, c_int8_t), int(2, c_int8_t), int(3, c_int8_t), &
                                                               int(-1, c_int8_t)], [4, 1, 1]), of_set=.true.)
        ok = read_binary_file('assets/textures/stain.png', bytes)
        foreign = pictures%get_embedded('fremd#image0', bytes)
        slot = cache%index_of(path, pictures)
        slot = cache%index_of(folder // '/altes_haus.gltf', pictures)
        other = texture_of(slot)
        call put(path, pictured)
        call reload()
        call check('gebaut', changed == 1)
        again = pictures%get_embedded('fremd#image0', bytes)
        call check('fremdes eingebettetes Bild', ok .and. c_associated(again, foreign))
        call check('Decal lebt', pictures%live_of(decal_slot))
        again = pictures%get(text, decal=.true.)
        call check('Decal unter seinem Schlüssel', c_associated(again, decal) .and. pictures%last == decal_slot)
        again = pictures%get(text)
        call check('Datei unter ihrem Schlüssel', c_associated(again, file) .and. pictures%last == file_slot)
        again = pictures%from_pixels(path // '#image0', reshape([int(1, c_int8_t), int(2, c_int8_t), int(3, c_int8_t), &
                                                                int(-1, c_int8_t)], [4, 1, 1]), of_set=.true.)
        call check('Textursatz unter seinem Schlüssel', c_associated(again, sets))
        call check('anderes Haus unberührt', c_associated(texture_of(slot), other) .and. pictures%holds(other))
        call pictures%release_decal(decal_slot)
        call check('Decal wird frei', .not. pictures%live_of(decal_slot))
        again = pictures%get(text)
        call check('Datei danach unberührt', c_associated(again, file))
    end subroutine name_cases

    ! Erzeugte Netze haben keine Datei: Neuladen rührt sie nicht an und meldet sie nicht als gescheitert.
    subroutine offered_case()
        type(source_model) :: cube
        type(region), allocatable :: before(:)
        integer :: slot

        case_name = 'erzeugtes Netz'
        cube%mesh = make_cube()
        allocate (cube%parts(1))
        cube%parts(1)%index_count = size(cube%mesh%indices)
        call offer_model('engine/probe/cube', cube)
        slot = cache%index_of('engine/probe/cube', pictures)
        call dirty(slot)
        before = state_of(slot)
        call reload()
        call check('kein Bau', changed == 0)
        call same_state(slot, before)
    end subroutine offered_case

    ! 200 Wechsel, jeder zweite gescheitert (Höhe von außen fehlt): kein Wachstum.
    subroutine growth_case()
        character(len=:), allocatable :: path
        integer :: k, slot, live, models_before, heights, built

        case_name = '200 Wechsel'
        path = folder // '/growth.gltf'
        call put(path, tall)
        slot = cache%index_of(path, pictures)
        live = pictures%live_count()
        models_before = cache%resident_count()
        heights = cache%heights%maps%count()
        built = 0
        do k = 1, 200
            if (mod(k, 2) == 1) then
                call put(path, with_height(merge_text(mod(k, 4) == 1), 'fehlt.png') // repeat(' ', mod(k, 7)))
            else
                call put(path, with_height(merge_text(mod(k, 4) == 2), 'hoehe.png') // repeat(' ', mod(k, 7)))
            end if
            call reload()
            built = built + changed
        end do
        call check('jede Änderung einmal gebaut (' // number(built) // ')', built == 100)
        call check('Texturen (' // number(live) // ' -> ' // number(pictures%live_count()) // ')', pictures%live_count() == live)
        call check('Modellplätze', cache%resident_count() == models_before)
        call check('Höhen', cache%heights%maps%count() == heights)
        call check('gleicher Platz', cache%index_of(path, pictures) == slot)
    end subroutine growth_case

    function merge_text(other) result(text)
        logical, intent(in) :: other
        character(len=:), allocatable :: text

        text = plain
        if (other) text = pictured
    end function merge_text

    ! ---------------------------------------------------------------- Zustand

    ! Setzt alles, was ein Skript am Modell ändern kann, auf erkennbare Werte (samt Stufen).
    subroutine dirty(slot)
        integer, intent(in) :: slot
        type(model), pointer :: shown

        shown => cache%loaded_model(slot)
        shown%stencil_volume = 3
        shown%stencil_gate = 5
        shown%parts%sway = 0.5_c_float
        shown%parts(1)%base_color = [0.1_c_float, 0.2_c_float, 0.3_c_float, 0.4_c_float]
        shown%parts(1)%destination_blend = 2
        shown%parts(1)%uv_scroll = [1.0_c_float, 2.0_c_float]
        call cache%follow(slot)
    end subroutine dirty

    function state_of(slot) result(regions)
        integer, intent(in) :: slot
        type(region), allocatable :: regions(:)
        type(model), pointer :: shown
        integer :: k, level, id

        allocate (regions(0))
        shown => cache%loaded_model(slot)
        call add(regions, 'Felder des Modells', model_bytes(shown))
        call add(regions, 'Teile', parts_bytes(shown))
        call add(regions, 'Generation', number(cache%geometry_generation_of(slot)))
        call add(regions, 'Dreiecke', number(cache%triangles_of(slot)))
        call add(regions, 'Name', cache%path_of(slot) // ' ' // number(cache%index_of(cache%path_of(slot), pictures)))
        call add(regions, 'gültig', merge('ja  ', 'nein', cache%valid(cache%path_of(slot))))
        do level = 1, cache%detail_count(slot)
            shown => cache%loaded_model(cache%detail_slot(slot, level))
            call add(regions, 'Stufe ' // number(level), model_bytes(shown) // parts_bytes(shown) // &
                     number(cache%detail_slot(slot, level)) // ' ' // number(cache%triangles_of(cache%detail_slot(slot, level))) &
                     // cache%path_of(cache%detail_slot(slot, level)) // &
                     transfer(cache%detail_error(cache%detail_slot(slot, level)), 'abcd'))
        end do
        call add(regions, 'Stufenzahl', number(cache%detail_count(slot)))
        shown => cache%loaded_model(slot)
        call add(regions, 'Kollision', merge('ja  ', 'nein', allocated(shown%collision_points)))
        if (allocated(shown%collision_points)) then
            call add(regions, 'Kollisionspunkte', reals(shown%collision_points) // number(size(shown%collision_indices)))
        end if
        call add(regions, 'Abläufe', clips_text(shown))
        call add(regions, 'Nachbesserungen', number(shown%pose_size))
        do k = 1, size(shown%parts)
            do level = 1, size(shown%parts(k)%texture_ids)
                id = shown%parts(k)%texture_ids(level)
                if (id > 0) call add(regions, 'Texturhalter ' // number(level), number(id) // merge(' lebt', ' frei', pictures%live_of(id)))
            end do
            id = shown%parts(k)%file_height%id
            if (id > 0) call add(regions, 'Höhe', number(id) // merge(' lebt', ' frei', height_lives(id)))
        end do
    end function state_of

    logical function height_lives(id) result(lives)
        integer, intent(in) :: id

        lives = cache%heights%maps%resolve(id) > 0
    end function height_lives

    function clips_text(shown) result(text)
        type(model), pointer, intent(in) :: shown
        character(len=:), allocatable :: text
        integer :: k

        text = 'kein Gerüst'
        if (.not. allocated(shown%skeleton)) return
        text = 'Gerüst'
        if (.not. allocated(shown%skeleton%clips)) return
        do k = 1, size(shown%skeleton%clips)
            text = text // ' ' // shown%skeleton%clips(k)%name // transfer(shown%skeleton%clips(k)%duration, 'abcd')
        end do
    end function clips_text

    function model_bytes(shown) result(text)
        type(model), pointer, intent(in) :: shown
        character(len=:), allocatable :: text
        integer(c_int8_t), pointer :: bytes(:)

        call c_f_pointer(c_loc(shown), bytes, [storage_size(shown) / 8])
        allocate (character(len=size(bytes)) :: text)
        text = transfer(bytes, text)
    end function model_bytes

    function parts_bytes(shown) result(text)
        type(model), pointer, intent(in) :: shown
        character(len=:), allocatable :: text, whole
        type(model_part), pointer :: part
        integer(c_int8_t), pointer :: bytes(:)
        integer :: k

        whole = ''
        do k = 1, size(shown%parts)
            part => shown%parts(k)
            call c_f_pointer(c_loc(part), bytes, [storage_size(part) / 8])
            allocate (character(len=size(bytes)) :: text)
            text = transfer(bytes, text)
            whole = whole // text // part%material
            deallocate (text)
        end do
        text = whole
    end function parts_bytes

    function reals(values) result(text)
        real(c_float), intent(in) :: values(:, :)
        character(len=:), allocatable :: text

        allocate (character(len=4 * size(values)) :: text)
        text = transfer(values, text)
    end function reals

    subroutine add(regions, label, content)
        type(region), allocatable, intent(inout) :: regions(:)
        character(len=*), intent(in) :: label, content
        type(region), allocatable :: larger(:)
        integer :: k

        allocate (larger(size(regions) + 1))
        do k = 1, size(regions)
            call move_alloc(regions(k)%label, larger(k)%label)
            call move_alloc(regions(k)%content, larger(k)%content)
        end do
        larger(size(larger))%label = label
        larger(size(larger))%content = content
        call move_alloc(larger, regions)
    end subroutine add

    subroutine same_state(slot, before)
        integer, intent(in) :: slot
        type(region), intent(in) :: before(:)
        type(region), allocatable :: now(:)
        character(len=:), allocatable :: differing
        integer :: k

        now = state_of(slot)
        differing = ''
        if (size(now) /= size(before)) then
            differing = ' andere Bereiche'
        else
            do k = 1, size(now)
                if (now(k)%content /= before(k)%content) differing = differing // ' [' // now(k)%label // ']'
            end do
        end if
        call check('Zustand unverändert:' // differing, len(differing) == 0)
    end subroutine same_state

    subroutine same_texture(one, two)
        integer, intent(in) :: one, two

        call check('beide zeigen dieselbe Textur', c_associated(texture_of(one), texture_of(two)))
    end subroutine same_texture

    function texture_of(slot) result(texture)
        integer, intent(in) :: slot
        type(c_ptr) :: texture
        type(model), pointer :: shown

        shown => cache%loaded_model(slot)
        texture = shown%parts(1)%texture
    end function texture_of

    ! ---------------------------------------------------------------- Dateien

    ! Die n-te eingebettete Bildadresse im Text: erstes und letztes Zeichen zwischen den Anführungszeichen.
    subroutine find_image(text, which, first, last)
        character(len=*), intent(in) :: text
        integer, intent(in) :: which
        integer, intent(out) :: first, last
        integer :: k, at

        first = 0
        do k = 1, which
            at = index(text(first + 1:), 'data:image/png;base64,')
            first = first + at
        end do
        last = first + index(text(first:), '"') - 2
    end subroutine find_image

    function swapped_image(text) result(other)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: other
        integer :: a, b, c, d

        call find_image(text, 1, a, b)
        call find_image(text, 2, c, d)
        other = text(:a - 1) // text(c:d) // text(b + 1:)
    end function swapped_image

    function defective_image(text) result(other)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: other
        integer :: a, b

        call find_image(text, 1, a, b)
        other = text(:a - 1) // 'data:image/png;base64,AAAAAAAAAAAAAAAA' // text(b + 1:)
    end function defective_image

    ! Die n-te eingebettete Bildadresse und der Text mit einer anderen an ihrer Stelle.
    function uri_of(text, which) result(uri)
        character(len=*), intent(in) :: text
        integer, intent(in) :: which
        character(len=:), allocatable :: uri
        integer :: a, b

        call find_image(text, which, a, b)
        uri = text(a:b)
    end function uri_of

    function with_uri(text, which, uri) result(other)
        character(len=*), intent(in) :: text, uri
        integer, intent(in) :: which
        character(len=:), allocatable :: other
        integer :: a, b

        call find_image(text, which, a, b)
        other = text(:a - 1) // uri // text(b + 1:)
    end function with_uri

    function with_picture(text, file) result(other)
        character(len=*), intent(in) :: text, file
        character(len=:), allocatable :: other
        integer :: a, b

        call find_image(text, 1, a, b)
        other = text(:a - 1) // file // text(b + 1:)
    end function with_picture

    ! Verdeckung (occlusionTexture) aus dem dritten Bild am Material; surface: dazu die Oberflächenkarte aus dem zweiten,
    ! so dass die Verdeckung beim Laden in sie gemischt wird, sonst ist sie synthetisch.
    function with_occlusion(text, surface) result(other)
        character(len=*), intent(in) :: text
        logical, intent(in) :: surface
        character(len=:), allocatable :: other
        integer :: at

        at = index(text, '"pbrMetallicRoughness"')
        other = text(:at - 1) // '"occlusionTexture": {"index": 2}, ' // text(at:)
        if (.not. surface) return
        at = index(other, '"pbrMetallicRoughness"')
        at = at + index(other(at:), '{')
        other = other(:at - 1) // '"metallicRoughnessTexture": {"index": 1}, ' // other(at:)
    end function with_occlusion

    ! Höhe von außen (extras.parallax) am Material; ihr Bild ist das dritte, das Material benutzt es sonst nicht.
    function with_height(text, file) result(other)
        character(len=*), intent(in) :: text, file
        character(len=:), allocatable :: other, found
        integer :: a, b, at

        call find_image(text, 3, a, b)
        found = text(:a - 1) // file // text(b + 1:)
        at = index(found, '"pbrMetallicRoughness"')
        other = found(:at - 1) // '"extras": {"parallax": {"version": 1, "source": "file", "texture": 2, ' // &
            '"scale": 0.02, "midlevel": 1}}, ' // found(at:)
    end function with_height

    ! Das Testmodell mit Haut, sein Puffer als Datenadresse im Text.
    function skin_inline() result(text)
        character(len=:), allocatable :: text
        integer :: at

        at = index(skin, 'reacher_skin.bin')
        text = skin(:at - 1) // 'data:application/octet-stream;base64,' // base64(bin) // skin(at + len('reacher_skin.bin'):)
    end function skin_inline

    function base64(content) result(text)
        character(len=*), intent(in) :: content
        character(len=:), allocatable :: text
        character(len=*), parameter :: SIGNS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
        integer :: k, at, bits, missing

        allocate (character(len=4 * ((len(content) + 2) / 3)) :: text)
        at = 1
        do k = 1, len(content), 3
            missing = max(0, k + 2 - len(content))
            bits = iachar(content(k:k)) * 65536
            if (missing < 2) bits = bits + iachar(content(k + 1:k + 1)) * 256
            if (missing < 1) bits = bits + iachar(content(k + 2:k + 2))
            text(at:at) = SIGNS(bits / 262144 + 1:bits / 262144 + 1)
            text(at + 1:at + 1) = SIGNS(mod(bits / 4096, 64) + 1:mod(bits / 4096, 64) + 1)
            text(at + 2:at + 2) = SIGNS(mod(bits / 64, 64) + 1:mod(bits / 64, 64) + 1)
            text(at + 3:at + 3) = SIGNS(mod(bits, 64) + 1:mod(bits, 64) + 1)
            if (missing > 0) text(at + 3:at + 3) = '='
            if (missing > 1) text(at + 2:at + 2) = '='
            at = at + 4
        end do
    end function base64

    function as_glb(text) result(content)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: content
        integer :: length

        length = 4 * ((len(text) + 3) / 4)
        content = 'glTF' // word(2) // word(20 + length) // word(length) // 'JSON' // text // repeat(' ', length - len(text))
    end function as_glb

    function word(value) result(bytes)
        integer, intent(in) :: value
        character(len=4) :: bytes

        bytes = transfer(int(value, c_int32_t), bytes)
    end function word

    ! Das Neuladen von F6 am Vorrat: Gemerktes vergessen, Geändertes neu lesen.
    subroutine reload()
        call forget()
        call cache%reload_changed(pictures, changed)
    end subroutine reload

    subroutine forget()
        call forget_model_files()
        call forget_file_signature()
    end subroutine forget

    subroutine check(label, ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok

        checks = checks + 1
        if (ok) return
        failures = failures + 1
        print '(4a)', 'FEHLER: ', case_name, ': ', label
    end subroutine check

    subroutine must(label, ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok

        if (ok) return
        print '(2a)', 'FEHLER: Aufbau: ', label
        error stop 1
    end subroutine must

    function number(value) result(text_of)
        integer, intent(in) :: value
        character(len=:), allocatable :: text_of
        character(len=16) :: buffer

        write (buffer, '(i0)') value
        text_of = trim(buffer)
    end function number

    subroutine make_folder(path)
        character(len=*), intent(in) :: path
        integer(c_int) :: ignored

        ignored = make_directory(path // c_null_char, 493_c_int)
    end subroutine make_folder

    function slurp(path) result(content)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: content
        integer(c_int8_t), allocatable :: bytes(:)
        logical :: ok

        content = ''
        ok = read_binary_file(path, bytes)
        if (.not. ok .or. .not. allocated(bytes)) return
        deallocate (content)
        allocate (character(len=size(bytes)) :: content)
        if (size(bytes) > 0) content = transfer(bytes, content)
    end function slurp

    subroutine put(path, content)
        character(len=*), intent(in) :: path, content
        integer :: unit, k
        type(file_name), allocatable :: larger(:)

        open (newunit=unit, file=path, access='stream', form='unformatted', status='replace', action='write')
        if (len(content) > 0) write (unit) content
        close (unit)
        do k = 1, size(written)
            if (written(k)%path == path) return
        end do
        allocate (larger(size(written) + 1))
        larger(:size(written)) = written
        larger(size(larger))%path = path
        call move_alloc(larger, written)
    end subroutine put

    subroutine remove_file(path)
        character(len=*), intent(in) :: path
        integer :: unit, status

        open (newunit=unit, file=path, status='old', iostat=status)
        if (status == 0) close (unit, status='delete')
    end subroutine remove_file

    ! Nach bestandener Prüfung bleibt nichts liegen; nach einem Fehler bleibt alles zum Nachsehen.
    subroutine clean_up()
        integer(c_int) :: ignored
        integer :: k

        if (failures > 0) return
        do k = 1, size(written)
            call remove_file(written(k)%path)
        end do
        ignored = remove_directory(folder // '/bin' // c_null_char)
        ignored = remove_directory(folder // c_null_char)
    end subroutine clean_up
end program model_reload_check
