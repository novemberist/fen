! Skript-API für Decals: Bilder, die auf die Welt projiziert werden (src/scene/decals.f90).
! Decals folgen F6: Wer einen Decal-Platz des Texturvorrats hält (Bildplatz, Programmkarte), setzt den Rückruf
! texture_files%decal_follow (api_textures%follow_decal_slot); refresh_images hängt darüber alle Halter um.
module api_decals
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_ptr, c_null_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: decals, only: MAX_DECALS, named
    use :: api_textures, only: texture_decal_image,collect_decal_textures,texture_set_maps,decal_image_place, &
        forget_decal_place,follow_decal_slot
    use :: api_uv_programs, only: material_params_given, program_map_image
    use :: api_models, only: model_number
    use :: engine_world, only: scene_entities,model_files
    use :: engine_world, only: decal_image_count, decal_image_paths, decal_images, decal_image_slots, MAX_DECAL_IMAGES, &
        scene_decals, texture_files
    use :: project, only: asset_path
    use :: image_names, only: longest_image_name, MAX_IMAGE_NAME
    use :: uv_programs, only: uv_program, UV_OUT_NORMAL_WORLD
    use :: uv_program_rules, only: uv_map_layers
    implicit none
    private

    public :: api_decal_turn,api_decal_texture,api_decal_count,api_decal_serial,api_decal_model_entity
    public :: api_release_unused_decal_images, unheld_decal_maps
    public :: api_decal_create, api_decal_place, api_decal_remove, api_decal_set_color, api_decal_set_look
    public :: api_decal_set_material, decal_materials_clear

contains

    function known(id) result(ok)
        integer(c_int), intent(in) :: id
        logical :: ok

        ok = id >= 0 .and. id < scene_decals%highest
        if (ok) ok = scene_decals%items(id + 1)%used
    end function known

    function api_decal_create(image_path) result(id)
        character(len=*), intent(in) :: image_path
        integer(c_int) :: id

        character(len=:), allocatable :: path
        integer :: image

        id = -1
        ! Ohne Bild ein Decal für ein Material (Weiß, die Farbe kommt aus Faktor oder Programm).
        if (len_trim(image_path) == 0) then
            id = int(scene_decals%create(0) - 1, c_int)
            if (id < 0) print '(a, i0, a)', "decal_create: höchstens ", MAX_DECALS, " Decals"
            return
        end if
        ! Dieselbe Grenze wie check_map (gegen Unsinn aus Skripten).
        if (len(image_path) > MAX_IMAGE_NAME) then
            print '(a, i0, a)', "decal_create: Bildname über ", MAX_IMAGE_NAME, " Zeichen"
            return
        end if
        path = asset_path(image_path)
        ! Ein Ersatzbild bleibt (das Decal zeigt es).
        image = decal_image_place(path)
        if (image == 0) then
            print '(a, i0, a)', "decal_create: höchstens ", MAX_DECAL_IMAGES, " verschiedene Bilder"
            return
        end if
        id = int(scene_decals%create(image) - 1, c_int)
        if (id < 0) print '(a, i0, a)', "decal_create: höchstens ", MAX_DECALS, " Decals"
    end function api_decal_create

    ! Bildplätze sind intern; Skripte bekommen ausschließlich Decalnummern, keine Bildkennungen.
    function api_release_unused_decal_images() result(freed)
        integer(c_int) :: freed
        logical :: used(MAX_DECAL_IMAGES)
        integer :: i, image

        used = .false.
        freed = 0
        do i = 1, scene_decals%highest
            if (.not. scene_decals%items(i)%used) cycle
            image = scene_decals%items(i)%image
            if (image >= 1 .and. image <= MAX_DECAL_IMAGES) used(image) = .true.
        end do
        do image = 1, decal_image_count
            if (used(image)) cycle
            if (.not. named(decal_image_paths(image))) cycle
            ! Prozedurale Sätze haben einen eigenen Lebensdauerweg und bleiben unangetastet.
            if (decal_image_paths(image)%of_set) cycle
            call forget_decal_place(image)
            freed = freed + 1
        end do
        if (freed > 0) print '(a,i0)', 'Decal-Bilder freigegeben: ', freed
    end function api_release_unused_decal_images

    function api_decal_texture(texture) result(id)
        integer(c_int), intent(in) :: texture
        integer(c_int) :: id
        integer :: image
        id=-1
        image=texture_decal_image(texture)
        if(image==0) return
        id=int(scene_decals%create(image)-1,c_int)
        if(id<0) then
            print '(a,i0,a)', 'decal_texture: höchstens ',MAX_DECALS,' Decals'
            return
        end if
        scene_decals%items(id+1)%texture_id=int(texture)
    end function api_decal_texture

    ! Zusätzliche Drehung in der Bildfläche, unabhängig von der Ausrichtung der Projektion.
    subroutine api_decal_turn(id,angle)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: angle
        real(c_float) :: first(3),third(3)
        if(.not.known(id)) return
        associate(matrix=>scene_decals%items(id+1)%matrix)
            first=matrix(:3,1)
            third=matrix(:3,3)
            matrix(:3,1)=first*cos(angle)-third*sin(angle)
            matrix(:3,3)=first*sin(angle)+third*cos(angle)
        end associate
    end subroutine api_decal_turn

    function api_decal_count() result(n)
        integer(c_int) :: n
        integer :: i
        n=0
        do i=1,scene_decals%highest
            if(scene_decals%items(i)%used) n=n+1
        end do
    end function api_decal_count

    ! Nummer der Entstehung des Decals (0: gibt es nicht); ein später auf demselben Platz angelegtes hat eine andere.
    function api_decal_serial(id) result(serial)
        integer(c_int), intent(in) :: id
        integer(c_int) :: serial

        serial = 0
        if (known(id)) serial = int(scene_decals%items(id + 1)%serial, c_int)
    end function api_decal_serial

    ! Findet lebende Exemplare in Platzfolge. after ist die vorige Kennung oder -1.
    function api_decal_model_entity(path,after) result(entity_handle)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: after
        integer(c_int) :: entity_handle
        integer :: first,slot,index
        entity_handle=-1
        first=0
        if(after<-1) return
        if(after>=0) then
            first=scene_entities%resolve(int(after))
            if(first<0) return
            first=first+1
        end if
        index=model_number(path)
        if(index==0) return
        do slot=first,scene_entities%slot_count()-1
            if(.not.scene_entities%is_alive(slot)) cycle
            if(scene_entities%model_of(slot+1)/=index) cycle
            entity_handle=int(scene_entities%handle_of(slot),c_int)
            return
        end do
    end function api_decal_model_entity

    subroutine api_decal_place(id, x, y, z, rotation_x, rotation_y, rotation_z, width, depth, length)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z, rotation_x, rotation_y, rotation_z, width, depth, length

        if (known(id)) call scene_decals%place(int(id) + 1, [x, y, z], [rotation_x, rotation_y, rotation_z], [width, depth, length])
    end subroutine api_decal_place

    subroutine api_decal_set_color(id, red, green, blue, alpha)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: red, green, blue, alpha

        if (known(id)) scene_decals%items(id + 1)%color = [red, green, blue, alpha]
    end subroutine api_decal_set_color

    subroutine api_decal_set_look(id, multiply, far, least_facing_degrees)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: multiply
        real(c_float), intent(in) :: far, least_facing_degrees

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        if (.not. known(id)) return
        associate (d => scene_decals%items(id + 1))
            d%multiply = logical(multiply)
            if (far > 0.0_c_float) d%far = far
            if (least_facing_degrees > 0.0_c_float) d%least_facing = cos(min(least_facing_degrees, 89.0_c_float) * RADIANS)
            ! Ab 90 Grad ohne Grenze: auch auf Flächen, die längs der Projektion stehen.
            if (least_facing_degrees >= 90.0_c_float) d%least_facing = -1.0_c_float
        end associate
    end subroutine api_decal_set_look

    ! Das Aussehen aus einer .material. program: Kennung des
    ! Farbprogramms (0 keins); texture: gebackener Satz (0 keiner; seine Normalen- und Oberflächenkarte, die Farbe
    ! kommt über decal_texture); map_1/map_2: Programmkarten der sample-Knoten (leer: keine), numeric liest sie als
    ! Zahlen; rough, metal, Eigenleuchten; writes: Bits 1 Farbe, 2 Rauheit und Metall, 4 Normale vor dem Licht,
    ! 8 leuchtet. Parameter aus material_program_params.
    function api_decal_set_material(id, program, texture, map_1, map_1_numeric, map_2, map_2_numeric, rough, metal, &
                                    emission_red, emission_green, emission_blue, writes) result(ok)
        integer(c_int), intent(in) :: id, program, texture, writes
        character(len=*), intent(in) :: map_1, map_2
        logical(c_bool), intent(in) :: map_1_numeric, map_2_numeric
        real(c_float), intent(in) :: rough, metal, emission_red, emission_green, emission_blue
        logical(c_bool) :: ok

        type(c_ptr) :: maps(2)
        real(c_float) :: values(4, 4)
        type(uv_program) :: look
        integer :: old_slots(2)
        logical :: found
        integer :: old_program

        ok = .false.
        if (.not. known(id)) return
        values = material_params_given()
        if (longest_image_name(map_1) > MAX_IMAGE_NAME .or. longest_image_name(map_2) > MAX_IMAGE_NAME .or. &
            len(map_1) > 8 * MAX_IMAGE_NAME + 64 .or. len(map_2) > 8 * MAX_IMAGE_NAME + 64) then
            print '(a, i0, a)', "decal_set_material: Bildname über ", MAX_IMAGE_NAME, " Zeichen je Bild"
            return
        end if
        if (.not. all(ieee_is_finite([rough, metal, emission_red, emission_green, emission_blue])) .or. &
            .not. all(ieee_is_finite(values)) .or. writes < 0 .or. writes > 15 .or. program < 0) then
            print '(a)', "decal_set_material: ungültige Angaben"
            return
        end if
        ! Liest das Programm eine Schicht, die die Programmkarte nicht hat, weist das Decal ab wie das
        ! Laden eines Modells (der Shader nähme sonst still die letzte).
        if (program > 0) then
            call model_files%uv_programs%programs%fetch(int(program), look, found)
            ! Eine freigegebene (oder nie vergebene) Kennung ist kein Programm; angenommen zeichnete das Decal mit
            ! einem leeren Platz.
            if (.not. found) then
                print '(a)', "decal_set_material: das Programm gibt es nicht (mehr)"
                return
            end if
            if (found) then
                ! Rampen, Rauschen und Muster rechnet decals.frag nicht (der Code fehlt dort); still angenommen
                ! zeigte das Decal das Fehlerergebnis.
                if (look%procedural) then
                    print '(a)', "decal_set_material: Das Programm rechnet ramp, noise, pattern oder uv-frame (Stufe 2); " // &
                        "Decals können das nicht"
                    return
                end if
                ! decals.frag kennt den Ausgang normal-world nicht (Decals nehmen Tangentennormalen).
                if (any(look%output_kind(:look%outputs) == UV_OUT_NORMAL_WORLD)) then
                    print '(a)', "decal_set_material: Das Programm gibt eine Normale in der Welt aus (normal-world); " // &
                        "Decals nehmen nur die Normale im Tangentenraum"
                    return
                end if
                if (look%layers(1) > merge(uv_map_layers(program_map_image(trim(map_1))), 0, len_trim(map_1) > 0) .or. &
                    look%layers(2) > merge(uv_map_layers(program_map_image(trim(map_2))), 0, len_trim(map_2) > 0)) then
                    print '(a)', "decal_set_material: Das Programm liest eine Schicht, die die Programmkarte nicht hat"
                    return
                end if
            end if
        end if
        ! Vor jeder Änderung prüfen; die Abweisung ließe das Decal sonst ohne sein bisheriges Material.
        ! Die Karten hält nur ein Decal, das den Satz selbst trägt (decal_texture desselben Satzes).
        if (texture > 0 .and. scene_decals%items(id + 1)%texture_id /= texture) then
            print '(a)', "decal_set_material: texture nur am Decal desselben Satzes (decal_texture)"
            return
        end if
        ! Das Decal hält sein Programm im Vorrat (retain), damit es auch ohne Besitz des Skripts
        ! (remove-material-program, decal_materials.forget nach F6) lebt, bis das Decal es loslässt. Erst halten, dann
        ! das alte loslassen: Dasselbe Programm erneut gesetzt fällt so nie zwischendurch aus dem Vorrat.
        if (program > 0) then
            if (.not. model_files%uv_programs%programs%retain(int(program))) then
                print '(a)', "decal_set_material: das Programm lässt sich nicht halten"
                return
            end if
        end if
        associate (d => scene_decals%items(id + 1))
            old_program = d%program
            old_slots = d%map_slots
            d%material = .true.
            d%program = int(program)
            d%maps = c_null_ptr
            d%map_slots = 0
            ! Programmkarten 1 und 2 sind Schichtbilder (mehrere Pfade durch | getrennt: mehrere Schichten).
            ! In der Tabelle der Decals, freigegeben, sobald kein lebendes Decal den Platz mehr nennt.
            if (len_trim(map_1) > 0) then
                d%maps(1) = texture_files%get_layers(program_map_image(trim(map_1)), linear=logical(map_1_numeric), &
                                                     decal=.true.)
                d%map_slots(1) = texture_files%last
                texture_files%decal_follow => follow_decal_slot
            end if
            if (len_trim(map_2) > 0) then
                d%maps(2) = texture_files%get_layers(program_map_image(trim(map_2)), linear=logical(map_2_numeric), &
                                                     decal=.true.)
                d%map_slots(2) = texture_files%last
                texture_files%decal_follow => follow_decal_slot
            end if
            d%normal_map = c_null_ptr
            d%surface_map = c_null_ptr
            if (texture > 0) then
                call texture_set_maps(texture, maps)
                d%normal_map = maps(1)
                d%surface_map = maps(2)
            end if
            d%surface = [max(0.0_c_float, min(1.0_c_float, rough)), max(0.0_c_float, min(1.0_c_float, metal))]
            d%emission = max(0.0_c_float, [emission_red, emission_green, emission_blue])
            d%params = values
            d%writes = int(writes)
        end associate
        if (old_program > 0) call model_files%uv_programs%programs%drop(old_program)
        call release_unheld_maps(old_slots)
        ok = .true.
    end function api_decal_set_material

    subroutine api_decal_remove(id)
        integer(c_int), intent(in) :: id

        integer :: slots(2), program

        if (known(id)) then
            slots = scene_decals%items(id + 1)%map_slots
            program = scene_decals%items(id + 1)%program
            call scene_decals%remove(int(id) + 1)
            if (program > 0) call model_files%uv_programs%programs%drop(program)
            call release_unheld_maps(slots)
        end if
        call collect_decal_textures()
    end subroutine api_decal_remove

    ! Gibt jede der Programmkarten slots frei, die kein lebendes Decal mehr nennt (zwei Decals mit demselben
    ! Material teilen ein Schichtbild). Modelle und Anzeigen führen dieselbe Datei auf eigenem Platz. Verglichen werden
    ! Plätze: Nach einer geänderten Datei hält ein Decal die alte Fassung, das andere schon die neue.
    subroutine release_unheld_maps(slots)
        integer, intent(in) :: slots(2)

        integer :: k, i
        logical :: held

        do k = 1, 2
            if (slots(k) == 0) cycle
            if (k == 2 .and. slots(1) == slots(2)) cycle
            held = .false.
            do i = 1, scene_decals%highest
                if (.not. scene_decals%items(i)%used) cycle
                held = any(scene_decals%items(i)%map_slots == slots(k))
                if (held) exit
            end do
            if (.not. held) call texture_files%release_decal(slots(k))
        end do
    end subroutine release_unheld_maps

    ! Zahl der Karten, die ein Bildplatz oder ein lebendes Decal nennt und
    ! die der Texturvorrat nicht (mehr) führt; für den Abzug der Welt. Ohne Gerät 0 (dort sind alle Zeiger leer). Ein
    ! Bildplatz einer Datei und eine Programmkarte nennen dazu ihren Decal-Platz: Er muss belegt sein und dieselbe Textur
    ! führen (decal_holds), sonst fiele ein freigegebener Platz mit dem Ersatzbild nicht auf (holds kennt es immer).
    integer function unheld_decal_maps() result(count)
        integer :: i, m

        count = 0
        if (.not. texture_files%has_device()) return
        do i = 1, decal_image_count
            if (.not. named(decal_image_paths(i))) cycle
            if (decal_image_slots(i) > 0) then
                if (.not. texture_files%decal_holds(decal_image_slots(i), decal_images(i))) count = count + 1
            else if (.not. texture_files%holds(decal_images(i))) then
                count = count + 1
            end if
        end do
        do i = 1, scene_decals%highest
            if (.not. scene_decals%items(i)%used) cycle
            do m = 1, 2
                if (scene_decals%items(i)%map_slots(m) == 0) cycle
                if (.not. texture_files%decal_holds(scene_decals%items(i)%map_slots(m), scene_decals%items(i)%maps(m))) &
                    count = count + 1
            end do
        end do
    end function unheld_decal_maps

    ! Für das Weltleeren, bevor die Decals fallen (api_clear): lässt die Programme aller lebenden Decals los und
    ! gibt ihre Programmkarten frei; sonst blieben sie bis zum Ende des Laufs.
    subroutine decal_materials_clear()
        integer :: i, m

        do i = 1, scene_decals%highest
            if (.not. scene_decals%items(i)%used) cycle
            associate (d => scene_decals%items(i))
                if (d%program > 0) call model_files%uv_programs%programs%drop(d%program)
                d%program = 0
                ! Zwei Decals mit derselben Karte: Die zweite Freigabe trifft einen freien Platz und tut nichts.
                do m = 1, 2
                    call texture_files%release_decal(d%map_slots(m))
                end do
                d%map_slots = 0
            end associate
        end do
    end subroutine decal_materials_clear

end module api_decals
