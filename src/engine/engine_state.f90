! Die Engine aus Sicht von Hauptprogramm und Skript-Schnittstelle: führt den gemeinsamen Zustand (engine_world),
! den Ablauf pro Frame (engine_frame), das Zusammenstellen der Szene (engine_scene) und die Funktionen der
! Skript-API (api_*) unter einem Namen zusammen.
module engine_state
    use :: engine_world, only: ENTITY_CAPACITY, INSTANCE_CAPACITY, KEY_COUNT, TICK, TRANSFORM_CAPACITY, camera, &
        clear_color, escape_quits, hud, keys_down, last_visible, model_files, model_sway, mouse_capture_wanted, quit_requested, scene_lines, scene_share, scene_pixels, scene_border, window_format, &
        scene_entities, text_input_wanted, text_input_mode, texture_files, fixed_steps, step_blend, &
        view_camera, viewport_active, viewport_camera, previous_viewport_camera, viewport_rect, &
        free_camera_on, time_paused, time_scale, time_steps, time_tools, window_pixels
    use :: engine_frame
    use :: engine_scene
    use :: engine_shadows
    use :: engine_limits, only: limits_report
    use :: engine_bake, only: engine_bake_light, engine_bake_lightmaps, engine_bake_reflections
    use :: api_occlusion
    use :: api_entities
    use :: api_heights
    use :: api_uv_programs
    use :: api_entity_blend
    use :: api_textures
    use :: api_text3d
    use :: api_models
    use :: api_model_maps
    use :: api_animation
    use :: api_mix, only: api_mix_input_numbers, api_mix_input_values, api_mix_program, api_mix_clear, &
        api_mix_slot, api_mix_array, api_mix_int_array, api_mix_limit
    use :: api_scenes
    use :: api_physics
    use :: api_physics_diagnostics
    use :: api_queries
    use :: api_audio
    use :: api_input
    use :: api_cursor
    use :: api_view
    use :: api_views
    use :: api_ui
    use :: api_boxes
    use :: api_light
    use :: api_reflection_probes
    use :: api_stencil
    use :: api_exposure
    use :: api_color
    use :: api_flares
    use :: api_sky_time
    use :: api_effects
    use :: api_nav
    use :: api_nav_decks
    use :: api_scatter
    use :: api_world_texts
    use :: api_ribbons
    use :: api_decals
    use :: api_videos
    use :: api_zones
    use :: api_meshes
    use :: api_pick
    use :: api_gizmo
    use :: api_terrain
    use :: api_vehicles
    use :: api_puppets
    use :: api_reaches
    use :: api_debug
    use :: api_capture
    use :: api_time
    use :: api_guards
    use :: api_report
    use :: api_saves
    use :: api_files
    use :: api_bake
    use :: api_process
    use :: api_window_frame
    use :: api_snapshot
    use :: api_far
    use :: api_clear
    use :: audio_output, only: audio_report
    implicit none
    public

end module engine_state
