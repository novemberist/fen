! Karten und Zweiseitigkeit je Modellmaterial als Regel vor dem Laden.
! Der Leser (model_reader, load_model_file) wendet die Regel an, bevor jemand die Teile sieht: Die Kartenpfade eines
! Teils werden ersetzt, die Bytes eingebetteter Bilder fallen weg, und der glTF-Lader fragt für doubleSided zuerst
! hier. So sehen Bau, Vorladen (derselbe Leser im Thread), Vergrößern, abgeleitete Karten, Sampler-Regeln, Verdeckung
! und Freigabe dieselben Bilder wie bei einer glb, die sie selbst nennt. Rangfolge wie alle Materialregeln: Material vor
! Modell (model_rule_index), ein Satz ersetzt nur die Karten, die er nennt.
! Dazu die Mischart je Modellmaterial (set_blend_rule, blend_wish). Der Bau (models.f90) setzt sie am Teil
! wie model_set_blend gleich nach dem Laden, und die Prüfungen beim Laden (:scene-depth) sehen sie; die Mischart
! der Datei (file_transparent, Leser :file-blend) bleibt die der glb.
! Eine eigene kleine Sperre (rules_lock) schützt den Vorrat: Jede öffentliche Prozedur nimmt sie kurz. Nicht die
! Sperre des Lesers (reader_lock): Die hält der Vorladethread für ganze Dateien, und ein Setzer im Hauptthread stünde
! so lange.
module model_map_rules
    use :: model_rules, only: model_rule_index
    use :: model_source, only: source_model
    use :: string_map_module, only: string_map
    use :: threads, only: mutex
    implicit none
    private

    public :: set_map_rule, set_side_rule, side_wish, set_blend_rule, blend_wish, apply_map_rules, clear_map_rules, rule_generation, share_map_rules
    public :: MAP_RULE_COLOR, MAP_RULE_NORMAL, MAP_RULE_SURFACE, MAP_RULE_EMISSION, MAP_RULE_KINDS

    ! Folge der Karten eines Satzes (wie PART_MAP_* in models.f90 für die ersten vier).
    ! Anfang eines gepackten Namens ohne Verdeckungsbild (images.f90, PACK_PREFIX und leerer erster Platz).
    character(len=*), parameter :: PACK_NO_OCCLUSION = 'pack:|'
    integer, parameter :: MAP_RULE_COLOR = 1, MAP_RULE_NORMAL = 2, MAP_RULE_SURFACE = 3, MAP_RULE_EMISSION = 4, &
        MAP_RULE_KINDS = 4

    type :: rule_text
        character(len=:), allocatable :: text
    end type rule_text

    ! Ein Satz: je Karte ein aufgelöster Pfad (auch pack:<r>|<g>|<b>); nicht angelegt heißt „die der Datei“.
    ! packed: Die Oberflächenkarte ist schon gepackt (R Verdeckung, G Rauheit, B Metall, A Emissionsmaske)
    ! wie der gebackene Satz; der Leser kennzeichnet den Teil dann als Modus 2 (packed_surface).
    type :: map_set
        type(rule_text) :: maps(MAP_RULE_KINDS)
        logical :: packed = .false.
    end type map_set

    type(model_rule_index), save :: map_index, side_index, blend_index
    type(map_set), allocatable, save :: map_sets(:)
    logical, allocatable, save :: side_sets(:)
    ! Mischart je Regel: 1 opaque, 2 alpha, 3 add, 4..7 die Zielmischungen (3 + destination_blend), wie entity_blend_mode.
    integer, allocatable, save :: blend_sets(:)
    ! Je Modellpfad die Nummer der letzten Änderung einer seiner Regeln (0: nie): Ein im Hintergrund vorher gelesenes
    ! Modell gilt dann nicht mehr (models.f90, build).
    type(string_map), save :: changed_at
    integer, save :: changes = 0
    type(mutex), save :: rules_lock

contains

    ! Ab jetzt lesen mehrere Threads (share_model_reader): legt die Sperre an. Vorher kostet sie nichts.
    subroutine share_map_rules()
        call rules_lock%create()
    end subroutine share_map_rules

    ! Setzt den Satz für path und material (leer: das ganze Modell) oder nimmt ihn zurück (inherit). Leere Texte
    ! nennen keine Karte; ein Satz ohne Karte sperrt den Satz des Modells für dieses Material.
    subroutine set_map_rule(path, material, inherit, color, normal, surface, emission, packed)
        character(len=*), intent(in) :: path, material, color, normal, surface, emission
        logical, intent(in) :: inherit, packed

        type(map_set) :: wanted
        integer :: slot

        call rules_lock%lock()
        if (inherit) then
            call map_index%remove(path, material)
        else
            if (len(color) > 0) wanted%maps(MAP_RULE_COLOR)%text = color
            if (len(normal) > 0) wanted%maps(MAP_RULE_NORMAL)%text = normal
            if (len(surface) > 0) wanted%maps(MAP_RULE_SURFACE)%text = surface
            if (len(emission) > 0) wanted%maps(MAP_RULE_EMISSION)%text = emission
            wanted%packed = packed
            slot = map_index%exact(path, material)
            if (slot == 0) slot = map_index%vacant()
            if (.not. allocated(map_sets)) allocate (map_sets(0))
            if (slot > size(map_sets)) map_sets = [map_sets, map_set()]
            map_sets(slot) = wanted
            call map_index%put(path, material, slot)
        end if
        call note_change(path)
        call rules_lock%unlock()
    end subroutine set_map_rule

    ! Zweiseitig für path und material: both wahr oder falsch, inherit nimmt die Regel zurück (dann die Datei).
    subroutine set_side_rule(path, material, inherit, both)
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit, both

        integer :: slot

        call rules_lock%lock()
        if (inherit) then
            call side_index%remove(path, material)
        else
            slot = side_index%exact(path, material)
            if (slot == 0) slot = side_index%vacant()
            if (.not. allocated(side_sets)) allocate (side_sets(0))
            if (slot > size(side_sets)) side_sets = [side_sets, .false.]
            side_sets(slot) = both
            call side_index%put(path, material, slot)
        end if
        call note_change(path)
        call rules_lock%unlock()
    end subroutine set_side_rule

    ! Was die Regel für dieses Material sagt: 1 zweiseitig, 0 einseitig, -1 keine Regel (die Datei entscheidet).
    integer function side_wish(path, material) result(wish)
        character(len=*), intent(in) :: path, material

        integer :: slot

        wish = -1
        call rules_lock%lock()
        if (allocated(side_sets)) then
            slot = side_index%effective(path, material)
            if (slot >= 1 .and. slot <= size(side_sets)) wish = merge(1, 0, side_sets(slot))
        end if
        call rules_lock%unlock()
    end function side_wish

    ! Mischart für path und material (Nummer wie blend_sets, 1..7), inherit nimmt die Regel zurück.
    subroutine set_blend_rule(path, material, inherit, mode)
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit
        integer, intent(in) :: mode

        integer :: slot

        call rules_lock%lock()
        if (inherit) then
            call blend_index%remove(path, material)
        else
            slot = blend_index%exact(path, material)
            if (slot == 0) slot = blend_index%vacant()
            if (.not. allocated(blend_sets)) allocate (blend_sets(0))
            if (slot > size(blend_sets)) blend_sets = [blend_sets, 0]
            blend_sets(slot) = mode
            call blend_index%put(path, material, slot)
        end if
        ! Kein note_change: Die Regel wirkt im Bau (models.f90), nicht im Leser; ein vorgelesenes Modell bleibt gültig.
        call rules_lock%unlock()
    end subroutine set_blend_rule

    ! Was die Regel für dieses Material sagt: 1..7 wie blend_sets, 0 keine Regel (die Datei entscheidet).
    integer function blend_wish(path, material) result(wish)
        character(len=*), intent(in) :: path, material

        integer :: slot

        wish = 0
        call rules_lock%lock()
        if (allocated(blend_sets)) then
            slot = blend_index%effective(path, material)
            if (slot >= 1 .and. slot <= size(blend_sets)) wish = blend_sets(slot)
        end if
        call rules_lock%unlock()
    end function blend_wish

    ! Ersetzt die Kartenpfade der Teile, für deren Material (oder das ganze Modell) ein Satz gilt; die Namen der Datei
    ! bleiben in source_part%file_maps (Leser model-part-file-map). Eine Oberflächenkarte aus der Regel trägt die
    ! Verdeckung in R wie glTF ORM (Godot ORMMaterial3D): Die Regel setzt das Kennzeichen wie occlusionTexture auf
    ! dasselbe Bild. Ein gepackter Satz ohne Verdeckungsbild (pack:|…) behält die Verdeckung der Datei, wenn sie eine
    ! brauchbare hat: Ihr Bild ersetzt dann R wie eine eigene occlusionTexture (occlusion_mix, derselbe Mischweg);
    ! ohne sie ist R 255 und wirkungslos. Eine Emissionskarte auf einem Material ohne
    ! Eigenleuchtfaktor (glTF emissiveFactor fehlt: 0) leuchtet mit Faktor 1, sonst bliebe sie unsichtbar; ein Faktor
    ! der Datei bleibt (der Lader liest emissiveFactor immer, auch ohne full-materials).
    subroutine apply_map_rules(path, parsed)
        character(len=*), intent(in) :: path
        type(source_model), intent(inout) :: parsed

        integer :: k, slot
        logical :: keep_occlusion
        type(map_set) :: set

        if (.not. allocated(parsed%parts)) return
        call rules_lock%lock()
        if (.not. allocated(map_sets)) then
            call rules_lock%unlock()
            return
        end if
        do k = 1, size(parsed%parts)
            if (allocated(parsed%parts(k)%material)) then
                slot = map_index%effective(path, parsed%parts(k)%material)
            else
                slot = map_index%effective(path, '')
            end if
            if (slot < 1 .or. slot > size(map_sets)) cycle
            set = map_sets(slot)
            associate (part => parsed%parts(k))
                if (allocated(set%maps(MAP_RULE_COLOR)%text)) then
                    call keep_file_name(part%texture_path, part%file_maps(MAP_RULE_COLOR)%text)
                    part%texture_path = set%maps(MAP_RULE_COLOR)%text
                    if (allocated(part%texture_bytes)) deallocate (part%texture_bytes)
                end if
                if (allocated(set%maps(MAP_RULE_NORMAL)%text)) then
                    call keep_file_name(part%normal_path, part%file_maps(MAP_RULE_NORMAL)%text)
                    part%normal_path = set%maps(MAP_RULE_NORMAL)%text
                    if (allocated(part%normal_bytes)) deallocate (part%normal_bytes)
                end if
                if (allocated(set%maps(MAP_RULE_SURFACE)%text)) then
                    call keep_file_name(part%surface_path, part%file_maps(MAP_RULE_SURFACE)%text)
                    part%surface_path = set%maps(MAP_RULE_SURFACE)%text
                    if (allocated(part%surface_bytes)) deallocate (part%surface_bytes)
                    if (set%packed) then
                        ! R der Oberflächenkarte trägt die Verdeckung schon (wie beim gebackenen Satz); der
                        ! Shader liest sie im Modus 2, und eine Verdeckung der Datei darf nicht hineinmischen.
                        part%packed_surface = .true.
                        part%occlusion_path = ''
                        if (allocated(part%occlusion_bytes)) deallocate (part%occlusion_bytes)
                        part%occlusion_orm = .false.
                        part%occlusion_mix = .false.
                    else
                        keep_occlusion = index(set%maps(MAP_RULE_SURFACE)%text, PACK_NO_OCCLUSION) == 1 .and. &
                                         (part%occlusion_orm .or. part%occlusion_mix)
                        if (keep_occlusion) keep_occlusion = allocated(part%occlusion_path)
                        if (keep_occlusion) keep_occlusion = len(part%occlusion_path) > 0
                        if (keep_occlusion) then
                            part%occlusion_orm = .false.
                            part%occlusion_mix = .true.
                        else
                            part%occlusion_path = set%maps(MAP_RULE_SURFACE)%text
                            if (allocated(part%occlusion_bytes)) deallocate (part%occlusion_bytes)
                            part%occlusion_orm = .true.
                            part%occlusion_mix = .false.
                        end if
                    end if
                end if
                if (allocated(set%maps(MAP_RULE_EMISSION)%text)) then
                    call keep_file_name(part%emissive_path, part%file_maps(MAP_RULE_EMISSION)%text)
                    part%emissive_path = set%maps(MAP_RULE_EMISSION)%text
                    if (allocated(part%emissive_bytes)) deallocate (part%emissive_bytes)
                    if (all(part%emissive == 0.0)) part%emissive = 1.0
                end if
            end associate
        end do
        call rules_lock%unlock()

    contains

        subroutine keep_file_name(name, kept)
            character(len=:), allocatable, intent(in) :: name
            character(len=:), allocatable, intent(inout) :: kept

            kept = ''
            if (allocated(name)) kept = name
        end subroutine keep_file_name
    end subroutine apply_map_rules

    ! Nummer der letzten Regeländerung für path (0: nie geändert).
    integer function rule_generation(path) result(generation)
        character(len=*), intent(in) :: path

        logical :: found

        generation = 0
        call rules_lock%lock()
        found = changed_at%find(path, generation)
        call rules_lock%unlock()
    end function rule_generation

    ! Leert alle Regeln (Cache-destroy, wie die übrigen Materialregeln).
    subroutine clear_map_rules()
        call rules_lock%lock()
        call map_index%clear()
        call side_index%clear()
        call blend_index%clear()
        if (allocated(map_sets)) deallocate (map_sets)
        if (allocated(side_sets)) deallocate (side_sets)
        if (allocated(blend_sets)) deallocate (blend_sets)
        changed_at = string_map()
        call rules_lock%unlock()
    end subroutine clear_map_rules

    subroutine note_change(path)
        character(len=*), intent(in) :: path

        changes = changes + 1
        call changed_at%set(path, changes)
    end subroutine note_change

end module model_map_rules
