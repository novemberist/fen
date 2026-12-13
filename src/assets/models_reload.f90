! Neuladen, Kandidatenmodell und Neubau eines geladenen Modells (Untermodul von src/assets/models.f90).
! Alle beim Neubau erhaltenen Modellfelder stehen gebündelt in preserve_model_state.
submodule (models) models_reload
    implicit none

contains

    module subroutine round_begin(self, texture_files)
        class(model_cache), intent(inout) :: self
        type(texture_cache), intent(inout) :: texture_files

        if (self%round_active) call self%round_end(texture_files)
        call self%close_model(.false.)
        call begin_images(.true.)
        call self%heights%maps%hold_files()
        call texture_files%refresh_images()
        call forget_file_signature()
        call forget_model_files()
        call prefetch_restart(self%restarted)
        call begin_reload_report()
        self%round_changed = 0
        self%round_active = .true.
    end subroutine round_begin

    module subroutine decide(self, path)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path

        integer :: slot

        if (.not. self%round_active) return
        if (.not. self%index_by_path%find(path, slot)) return
        self%sources(slot)%decided = .true.
    end subroutine decide

    module logical function rules_deferred(self, path)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path

        integer :: slot

        rules_deferred = .false.
        if (self%rule_slot == 0 .and. self%open_index == 0) return
        if (.not. self%index_by_path%find(path, slot)) return
        rules_deferred = slot == self%rule_slot .or. slot == self%open_index
    end function rules_deferred

    module logical function due(self, path, texture_files)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files

        integer :: slot
        integer(int64) :: signature

        due = .false.
        if (self%index_by_path%find(path, slot)) then
            due = slot_due(self, slot, signature, texture_files)
            if (self%round_active) self%sources(slot)%input_changed = due
        end if
    end function due

    logical function slot_due(self, slot, signature, texture_files) result(changed)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: slot
        integer(int64), intent(out) :: signature
        type(texture_cache), intent(in) :: texture_files

        logical :: different

        changed = .false.
        signature = self%sources(slot)%signature
        associate (source => self%sources(slot))
            if (source%owner > 0 .or. source%made) return
            different = .false.
            if (observing_images()) different = model_images_due(self%loaded(slot), texture_files)
            if (self%loaded(slot)%edit_serial /= 0) then
                if (.not. different .and. image_development) different = file_heights_changed(self%heights%maps, self%loaded(slot))
                if (different .and. .not. source%edited_image_reported) &
                    print '(2a)', source%path, ': bearbeitetes Netz behält seine Bilder.'
                if (different) source%edited_image_reported = .true.
                return
            end if
            signature = file_signature(file_of(source%path))
            changed = source%fallback .or. signature /= source%signature .or. different
            if (.not. changed .and. image_development) changed = file_heights_changed(self%heights%maps, self%loaded(slot))
            if (.not. changed) changed = self%clip_sources%sources_changed(source%path)
            if (.not. changed) changed = self%clip_sources%own_edits_changed(source%path, edits_file_of(source%path))
            if (.not. changed .and. allocated(source%failure)) deallocate(source%failure)
        end associate
    end function slot_due

    ! Liest geänderte Modelldateien neu: Jedes geladene Modell, dessen Datei seit dem Laden einen anderen Inhalt
    ! hat, wird an Ort und Stelle ersetzt; seine Nummer bleibt, Entities zeigen danach das neue. Lässt sich die neue
    ! Fassung nicht laden, bleibt die alte. changed zählt die ersetzten Modelle. Automatische Stufen entstehen mit
    ! ihrem Modell neu; hat es danach weniger, werden deren Plätze frei.
    module subroutine reload_changed(self, texture_files, changed)
        class(model_cache), intent(inout) :: self
        type(texture_cache), intent(inout) :: texture_files
        integer, intent(out) :: changed

        integer(int64) :: signature
        integer :: i, count, freed, restarted
        logical :: ok, attempted

        restarted = self%restarted
        changed = self%round_changed
        attempted = .false.
        if (.not. self%round_active) then
            ! Ohne Materialvorhaken räumt die native Runde auch einen vom Skript verlassenen Kandidaten ab.
            attempted = self%open_index > 0
            if (attempted) call self%close_model(.false.)
            call begin_images(.true.)
            call self%heights%maps%hold_files()
            call texture_files%refresh_images()
            call prefetch_restart(restarted)
            call begin_reload_report()
            changed = 0
        end if
        count = self%loaded_count
        do i = 1, count
            if (.not. allocated(self%sources(i)%path)) cycle
            if (i == self%open_index) cycle
            if (self%sources(i)%decided) cycle
            if (.not. slot_due(self, i, signature, texture_files)) cycle
            attempted = .true.
            call renew(self, i, texture_files, signature, .true., ok)
            if (ok) changed = changed + 1
        end do
        if (.not. self%round_active) call finish_reload_report()
        ! Ein ersetztes oder verworfenes Modell lässt seinen zugeordneten Satz und seine Texturen zurück.
        if (attempted) call self%prune_clip_sets()
        if (.not. self%round_active) call texture_files%finish_images(attempted)
        if (attempted .or. restarted > 0) call self%release_unused_textures(texture_files, freed)
        if (.not. self%round_active) then
            call self%heights%maps%release_files()
            call end_images()
        end if
    end subroutine reload_changed

    ! Baut ein geladenes Modell an Ort und Stelle neu, ohne dass sich seine Datei geändert hat (Regeln des
    ! Entwicklungsmodus: Programme, Karten, Sampler; Nachbesserungen im Editor). Nummer und Entities bleiben, das
    ! alte Netz geht; die neue Fassung ersetzt es. Ist der Pfad nicht geladen oder eine Detailstufe, geschieht nichts.
    module function rebuild(self, path, texture_files, ok) result(rebuilt)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files
        logical, intent(out) :: ok
        logical :: rebuilt

        integer :: index, freed
        integer(int64) :: signature
        logical :: differing

        rebuilt = .false.
        ok = .false.
        if (self%open_index /= 0) return
        if (.not. self%index_by_path%find(path, index)) return
        if (self%sources(index)%owner > 0) return
        ! Nur diese Datei, und nur wenn sie überschrieben wurde: Viele Modelle einer großen Datei bauen nacheinander neu.
        call forget_file_signature(file_of(path))
        signature = file_signature(file_of(path))
        call renew(self, index, texture_files, signature, .false., ok, differing)
        call self%prune_clip_sets()
        if (differing) call self%release_unused_textures(texture_files, freed)
        rebuilt = ok
    end function rebuild

    ! Ob ein neu gebautes Modell andere Texturen hält als das alte (andere Teilzahl oder andere Cachenummern).
    pure logical function textures_differ(old, new) result(differ)
        type(model), intent(in) :: old, new

        integer :: k

        differ = .true.
        if (.not. allocated(old%parts) .or. .not. allocated(new%parts)) return
        if (size(old%parts) /= size(new%parts)) return
        do k = 1, size(old%parts)
            if (any(old%parts(k)%texture_ids /= new%parts(k)%texture_ids)) return
            if (any(old%parts(k)%derived_ids /= new%parts(k)%derived_ids)) return
            if (any(old%parts(k)%map_ids /= new%parts(k)%map_ids)) return
            if (old%parts(k)%environment_id /= new%parts(k)%environment_id) return
            if (old%parts(k)%environment_file_id /= new%parts(k)%environment_file_id) return
        end do
        differ = .false.
    end function textures_differ

    ! Meldet einen gescheiterten Bau, einmal je Modell, Kennzahl und Grund.
    module subroutine note_failure(source, signature, error)
        type(loaded_source), intent(inout) :: source
        integer(int64), intent(in) :: signature
        character(len=*), intent(in) :: error

        if (allocated(source%failure)) then
            if (source%failure_signature == signature .and. source%failure == error) return
        end if
        source%failure = error
        source%failure_signature = signature
        print '(4a)', "Modell nicht ladbar (", source%path, "): ", error
    end subroutine note_failure

    ! Die eine Liste dessen, was einen Neubau übersteht: die Schablonen-Marken.
    subroutine preserve_model_state(old, item)
        type(model), intent(in) :: old
        type(model), intent(inout) :: item

        item%stencil_volume = old%stencil_volume
        item%stencil_gate = old%stencil_gate
    end subroutine preserve_model_state

    ! Der eine Weg, auf dem ein geladenes Modell sein neues bekommt (reload_changed, rebuild): erst ganz bauen,
    ! dann tauschen. Scheitert der Bau, ist am alten nichts anders und nur der Grund gemerkt.
    subroutine renew(self, slot, texture_files, signature, detail, ok, differing)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: slot
        type(texture_cache), intent(inout) :: texture_files
        integer(int64), intent(in) :: signature
        logical, intent(in) :: detail
        logical, intent(out) :: ok
        logical, intent(out), optional :: differing

        type(model) :: item
        type(built_level), allocatable :: levels(:)
        character(len=:), allocatable :: error
        logical :: made

        if (present(differing)) differing = .true.
        associate (source => self%sources(slot), old => self%loaded(slot))
            call build(self, source%path, texture_files, item, ok, levels, made, error, detail)
            if (.not. ok) then
                call note_failure(source, signature, error)
                return
            end if
            if (present(differing)) differing = textures_differ(old, item)
        end associate
        call accept_model(self, slot, item, levels, made, signature)
    end subroutine renew

    subroutine accept_model(self, slot, item, levels, made, signature)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: slot
        type(model), intent(inout) :: item
        type(built_level), intent(in) :: levels(:)
        logical, intent(in) :: made
        integer(int64), intent(in) :: signature

        associate (source => self%sources(slot), old => self%loaded(slot))
            call preserve_model_state(old, item)
            call release_file_heights(self, old)
            if (.not. source%fallback) call release_model_mesh(self%device, old)
            if (source%fallback) self%fallbacks = self%fallbacks - 1
            if (allocated(source%failure)) deallocate(source%failure)
            source%fallback = .false.
            source%made = made
            source%signature = merge(-1_int64, signature, made)
            self%built = self%built + 1
            source%geometry_generation = self%built
            source%triangles = sum(item%parts%index_count) / 3
            call move_model(item, old)
        end associate
        call install_lods(self, slot, levels)
    end subroutine accept_model

    module logical function open_model(self, path, building, texture_files, reported) result(ok)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: building
        type(texture_cache), intent(inout) :: texture_files
        logical, optional, intent(out) :: reported

        type(model) :: item
        type(built_level), allocatable :: levels(:)
        character(len=:), allocatable :: error
        integer :: slot
        logical :: made

        ok = .false.
        if (present(reported)) reported = .false.
        if (self%open_index /= 0) return
        if (.not. self%index_by_path%find(path, slot)) return
        if (self%sources(slot)%owner > 0) return
        self%round_used = .true.
        if (building) then
            if (self%loaded(slot)%edit_serial /= 0) return
            if (.not. self%round_active) call forget_file_signature(file_of(path))
            self%open_signature = file_signature(file_of(path))
            call build(self, path, texture_files, item, ok, levels, made, error, &
                       self%round_active .and. self%sources(slot)%input_changed, deferred=.true.)
            if (.not. ok) then
                if (present(reported)) reported = .true.
                call note_failure(self%sources(slot), self%open_signature, error)
                return
            end if
            call move_alloc(levels, self%open_levels)
            self%open_made = made
        else
            if (self%sources(slot)%fallback) return
            item%parts = self%loaded(slot)%parts
            call reset_parts(self, path, item)
        end if
        item%stencil_volume = self%loaded(slot)%stencil_volume
        item%stencil_gate = self%loaded(slot)%stencil_gate
        call move_model(item, self%candidate)
        self%open_index = slot
        ok = .true.
    end function open_model

    subroutine reset_parts(self, path, item)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        type(model), intent(inout) :: item

        type(derived_options) :: derived
        integer :: k

        do k = 1, size(item%parts)
            associate (part => item%parts(k))
                part%swap_textures = c_null_ptr
                part%map_ids = 0
                part%texture_swapped = .false.
                derived = self%derived_for(path, part%material)
                call clear_part_procedural(part)
                part%base_color = part%file_base_color
                part%surface(1:2) = part%file_surface(1:2)
                if (part%derived_ids(2) > 0 .and. derived%surface) part%surface(1:2) = 1
                part%emissive = part%file_emissive
                part%surface(4) = part%file_surface(4)
                part%occlusion_strength = part%file_occlusion_strength
                part%normal_scale = part%file_normal_scale
                part%scatter = part%file_scatter
                part%coat = part%file_coat
                part%sheen = part%file_sheen
                part%specular = [part%file_specular, merge(1., 0., part%file_unlit), -1.]
                part%sway = 0
                part%uv_scroll = part%file_uv_scroll
                part%environment = part%file_environment
                part%environment_mode = part%file_environment_mode
                part%environment_strength = part%file_environment_strength
                ! Die Materialschicht setzt ihre Umgebung danach erneut; bis dahin hält der Teil keine.
                part%environment_id = 0
                part%environment_file_id = 0
                if (allocated(part%environment_built)) deallocate(part%environment_built)
                part%emissive_texture = part%file_emissive_texture
                part%emissive_mapped = part%file_emissive_mapped
                part%transparent = part%file_transparent
                part%additive = part%file_additive
                part%destination_blend = 0
                call set_part_blend(part, blend_wish(plain_model_path(path), part%material))
                call set_lightmap_relief(part, derived)
                if (allocated(part%built_params)) part%uv_program(UV_PART_PARAMS:UV_PART_PARAMS+15) = part%built_params
                call compose_part(part)
            end associate
        end do
        item%has_transparent_part = any(item%parts%transparent)
    end subroutine reset_parts

    module subroutine close_model(self, keep)
        class(model_cache), intent(inout) :: self
        logical, intent(in) :: keep

        integer :: slot, k
        type(built_level), allocatable :: levels(:)

        slot = self%open_index
        if (slot == 0) return
        self%open_index = 0
        call move_alloc(self%open_levels, levels)
        associate (item => self%candidate, old => self%loaded(slot), source => self%sources(slot))
            if (keep) then
                do k = 1, size(item%parts)
                    associate (part => item%parts(k))
                        if (allocated(part%built_params)) call self%uv_programs%accept_part_params( &
                            source%path, part%material, part%uv_program(UV_PART_PARAMS:UV_PART_PARAMS+15))
                    end associate
                end do
            end if
            if (keep .and. allocated(levels)) then
                if (allocated(self%open_edits)) call self%clip_sources%publish_edits(edits_file_of(source%path), self%open_edits)
                call self%clip_sources%note_built(source%path, edits_file_of(source%path))
                call self%clip_sources%note_sources(source%path)
                self%uv_programs%built = self%uv_programs%built + self%open_programs
                call accept_model(self, slot, item, levels, self%open_made, self%open_signature)
            else if (keep) then
                call move_alloc(item%parts, old%parts)
                old%has_transparent_part = item%has_transparent_part
                old%stencil_volume = item%stencil_volume
                old%stencil_gate = item%stencil_gate
                call self%follow(slot)
            else if (allocated(levels)) then
                call release_file_heights(self, item)
                call release_model_mesh(self%device, item)
            end if
        end associate
        if (allocated(self%open_message)) then
            if (keep) then
                call report_reloaded(self%open_message, self%open_triangles, self%open_seconds)
                self%round_changed = self%round_changed + 1
            end if
            deallocate(self%open_message)
        end if
        if (allocated(self%open_edits)) deallocate(self%open_edits)
        self%candidate = model()
    end subroutine close_model

    module subroutine round_end(self, texture_files)
        class(model_cache), intent(inout) :: self
        type(texture_cache), intent(inout) :: texture_files

        integer :: freed

        self%rule_slot = 0
        if (self%round_active) then
            call texture_files%finish_images(self%round_used)
            call end_images()
            call self%heights%maps%release_files()
            call finish_reload_report()
        end if
        self%round_active = .false.
        self%round_changed = 0
        if (allocated(self%sources)) then
            self%sources(:self%loaded_count)%decided = .false.
            self%sources(:self%loaded_count)%input_changed = .false.
        end if
        if (self%restarted > 0) self%round_used = .true.
        self%restarted = 0
        if (.not. self%round_used) return
        call self%close_model(.false.)
        call self%prune_clip_sets()
        call self%release_unused_textures(texture_files, freed)
        self%round_used = .false.
    end subroutine round_end

end submodule models_reload
