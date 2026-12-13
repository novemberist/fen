! Skript-API: die Welt leeren. Ein Aufruf räumt alles ab, was Skripte angelegt haben, damit ein Spiel die nächste
! Mission ohne Neustart des Programms laden kann: Entities samt Körpern, Gelenken, Fahrzeugen, Leitern und geführten
! Ketten, Lichter, Partikelquellen, laufende Stimmen, Musik und Videos, Decals, Welttexte, Gelände, Zonen, das Gitter
! der Wegfindung, Kästen und Zeichnungen der Welt, das indirekte Licht und die Debug-Linien. Nebenansichten, ihre
! Bindungen, die Reflexionsproben, Verschwimmen, Nachbild, Vignette und Verzerrung gehen mit der Welt zurück.
! Was bleibt: geladene Modelle, Texturen, Klänge, Schriften und Szenendateien (der Vorrat; Modelle und Texturen gibt
! release_unused_models frei) und alle Einstellungen (Sonne, Himmel, Dunst, Kamera, Schwerkraft, Lautstärke,
! Debug-Ansichten), dazu der eigene Mauszeiger (api_cursor): Er gehört zum Fenster wie die Belegungen der Tasten, nicht
! zur Welt; ein Spiel setzt ihn einmal und behält ihn über alle Missionen. Kennungen von Entities aus der Zeit davor
! bleiben ungültig, weil die Generationen weiterzählen; Ansichtskennungen zählen ebenso ihre Generation weiter; übrige
! Nummern (Lichter, Quellen ...) werden neu vergeben: Wer sie über den Aufruf hinweg behält, trifft danach Fremdes.
! Die Schichten der Skripte vergessen ihren Stand in scripts/engine.fnl (clear-world).
! Wer ein neues Ding mit Nummer in die Engine baut, räumt es hier mit ab.
module api_clear
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use :: engine_camera_attach, only: forget_all_camera_attach
    use :: engine_world, only: occluder_count, occlusion_hidden, occlusion_rastered, occlusion_triangles
    use :: engine_world, only: air, contacts, CONTACT_CAPACITY, debug_held, ENTITY_CAPACITY, event_count, greenery, hud, &
        light_count, light_grid, light_on, light_window_on, light_shadow, light_used, link_count, nav_job, nav_scan, &
        nav_version, navigation, particles, physics, scatter_shown, scene_decals, scene_entities, zone_world
    use :: engine_world, only: drive_count, held_count, held_index, held_used
    use :: engine_world, only: highlight, highlight_used
    use :: engine_world, only: reach_count, reach_free, reach_head, reach_owner, reach_used, reach_watch
    use :: engine_world, only: node_mark_free, node_mark_head, node_mark_used, swap_count, swap_marks
    use :: engine_area_environment, only: area_world
    use :: api_nav, only: nav_characters_clear
    use :: api_nav_decks, only: decks_clear
    use :: api_entities, only: api_despawn
    use :: api_terrain, only: api_terrain_clear
    use :: api_views, only: api_views_clear
    use :: engine_reflection_probes, only: reflection_probes_release
    use :: api_videos, only: api_videos_clear
    use :: audio_output, only: audio_restore_output, voices
    use :: audio_music, only: close_all_music
    use :: engine_light, only: light_forget_static, light_prepare_voxels
    use :: nav_grid, only: nav_field
    use :: api_textures, only: collect_decal_textures
    use :: api_decals, only: decal_materials_clear
    use :: decals, only: decal_set
    use :: scatter, only: scatter_field
    use :: engine_world, only: view_effect
    use :: api_world_texts, only: clear_world_texts
    use :: api_ribbons, only: clear_ribbons
    use :: engine_mix, only: forget_all_mix
    use :: engine_animation_list, only: clear_animation_list
    use :: light_cells, only: light_stages_clear
    use :: api_uv_programs, only: clear_material_grids, reset_material_clocks, reset_entity_material_params, reset_entity_program_maps
    use :: api_entity_blend, only: reset_entity_blends
    use :: api_flares, only: flares_clear_world
    use :: entity_lights, only: clear_entity_lights
    use :: api_meshes, only: meshes_clear
    implicit none
    private

    public :: api_world_clear

contains

    subroutine api_world_clear()
        real(c_float), allocatable :: kept_x(:), kept_y(:), kept_z(:)
        real(c_float) :: gravity(3), threshold
        integer :: slot

        ! Das indirekte Licht zuerst: Messpunkte und die Voxel der Geometrie. So trägt das Entfernen der Entities
        ! nicht jede einzeln aus Voxeln aus, die ohnehin gehen.
        call clear_world_texts()
        call clear_ribbons()
        ! Netze aus dem Skript: CPU-Kopien und Transferpuffer fort; die Modelle bleiben im Vorrat.
        call meshes_clear()
        call clear_material_grids()
        call reset_material_clocks()
        call reset_entity_material_params()
        call reset_entity_blends()
        call reset_entity_program_maps()
        call nav_characters_clear()
        call decks_clear()
        call api_views_clear()
        ! Reflexionsproben gehören zur Welt.
        call reflection_probes_release()
        call view_effect%clear()
        call light_grid%unload()
        call light_prepare_voxels()
        call light_forget_static()
        light_window_on = .false.
        ! Gelände zuerst: Es weiß, welche Entities seine Stücke sind.
        call api_terrain_clear()
        do slot = 0, scene_entities%slot_count() - 1
            if (scene_entities%is_alive(slot)) call api_despawn(int(scene_entities%handle_of(slot), c_int))
        end do
        ! Die Liste des Animationsschritts ist danach leer (api_despawn trägt aus); hier noch einmal für alle.
        call clear_animation_list()
        ! Die Körperwelt von vorn: Gelenke, Fahrzeuge, Leitern, der aktive Bereich und alles Gemerkte der Berührungen
        ! gehen mit. Die Schwerkraft und die Rückprallschwelle sind Einstellungen und bleiben (init setzt alle
        ! Felder mit Vorgabe zurück, intent(out)).
        ! Skripte halten Zeiger auf die Geschwindigkeiten (velocity_address): Diese drei Felder behalten deshalb ihren
        ! Speicher. Mit neu angelegten schrieb ein NPC nach dem Leeren ins Leere und blieb stehen, sobald die
        ! Speicherverwaltung den Platz nicht zufällig wieder vergab (Profil sanitize).
        gravity = physics%gravity
        threshold = physics%bounce_threshold
        call move_alloc(physics%velocity_x, kept_x)
        call move_alloc(physics%velocity_y, kept_y)
        call move_alloc(physics%velocity_z, kept_z)
        call physics%init(ENTITY_CAPACITY, CONTACT_CAPACITY)
        kept_x = 0.0_c_float
        kept_y = 0.0_c_float
        kept_z = 0.0_c_float
        call move_alloc(kept_x, physics%velocity_x)
        call move_alloc(kept_y, physics%velocity_y)
        call move_alloc(kept_z, physics%velocity_z)
        physics%gravity = gravity
        physics%bounce_threshold = threshold
        physics%air = air
        occluder_count = 0
        occlusion_hidden = 0
        occlusion_rastered = 0
        occlusion_triangles = 0
        contacts = 0
        link_count = 0
        call forget_all_camera_attach()
        ! Geführte Knoten und gehaltene Posen sind mit ihren Entities gegangen; hier noch einmal für alle.
        drive_count = 0
        held_count = 0
        held_used = 0
        held_index = 0
        reach_head = 0
        reach_owner = -1
        reach_count = 0
        reach_used = 0
        reach_free = 0
        reach_watch = .false.
        ! Ebenso die ein- und ausgeblendeten Knoten.
        node_mark_head = 0
        node_mark_free = 0
        node_mark_used = 0
        call forget_all_mix()
        ! Und die je Entity getauschten Texturen (api_despawn hat sie einzeln zurückgenommen; hier steht es fest).
        swap_count = 0
        swap_marks = 0
        event_count = 0
        ! Die Markierungen der Auswahl gehören zur Welt.
        if (allocated(highlight)) highlight = 0
        highlight_used = 0

        call flares_clear_world()
        call clear_entity_lights()
        light_used = .false.
        light_on = .false.
        call light_stages_clear()
        light_shadow = .false.
        light_count = 0

        call particles%init()
        call voices%stop_all()
        ! Über die Plätze schließen, nicht über die ersten vier Kennungen: Ein wieder geöffnetes Stück trägt eine
        ! höhere Generation (Kennung 5 für Platz 1) und bliebe sonst offen.
        call close_all_music()
        ! Tiefpass und Dämpfung der Summe sind Wirkungen der Welt (Taubheit, hinter der Tür) und gehen mit ihr.
        call audio_restore_output()
        ! Videos vor den Flächen, die sie zeigen.
        call api_videos_clear()
        call hud%clear()

        ! Programme und Programmkarten der Decals vor dem Leeren loslassen (sonst ist ihr Schlüssel danach fort).
        call decal_materials_clear()
        scene_decals = decal_set()
        call collect_decal_textures()
        greenery = scatter_field()
        scatter_shown = 0
        call zone_world%clear()
        ! Mit den Zonen ihre Umgebungen.
        call area_world%clear()
        navigation = nav_field()
        nav_job = nav_scan()
        nav_version = 0

        call debug_held%clear()
    end subroutine api_world_clear

end module api_clear
