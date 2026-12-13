! Spezialisierte Pipelines der UV-Programme: je Programmkombination eines Teils (Vierer der Plätze und Uhren)
! und Variante (Mischart, Luftbild, Tangenten, Glanz- und Emissionskarte) eine Pipeline aus den *_uvspec-Shadern, deren
! Spezialisierungskonstanten die Programme tragen (uv_specialization, spirv_patch). Angelegt wird vor dem Zeichnen:
! für alle Teile geladener Modelle mit Programm, sobald ein solches Modell gebaut ist (scene%uv_prepare, auch außerhalb
! des Bildes), und für Aufträge, deren Kombination erst später entsteht (Mischart geändert, Luftbild umgeschaltet).
! Was nicht spezialisiert werden kann (zu lang, Grenze der Pipelines erreicht, Anlegen gescheitert), zeichnet mit dem
! Interpreter, der Orakel und Rückfall bleibt. Dieselbe Pipeline trägt auch die Eckpunktprogramme des Teils
! (*_uvspec-Eckpunktshader, eigener Strom) und das Lichtprogramm (dritter Strom; ohne spezialisierte Pipeline zeichnet
! ein solcher Teil mit dem Licht der Engine). Ein Teil mit Rampe (Wort 9 Bit 27) nimmt die Familie *_uvspecproc,
! ebenso jeder Teil mit mehr als 64 Schritten. Die Familie bestimmt specialize_uv_programs, sie reist mit der Pipeline
! (uv_special_pipeline%family) bis create_pipeline. shadow_special_of legt im selben Pool die Schattenpipelines der
! Materialmaske an (Variante SHADOW_SPECIAL_VARIANT, starr oder Haut; Fragment shadow_mask_uvspec*).
submodule (renderer) renderer_uv_special
    use :: uv_specialization, only: specialize_uv_programs, UV_SPECIAL_OK, UV_SPECIAL_TOO_LONG, UV_SPECIAL_STEPS, &
                                    MAX_UV_PROC_STEPS, UV_SPECIAL_VALUES, UV_VERTEX_SPECIAL_STEPS, &
                                    UV_VERTEX_WIDE_CONSTANTS, UV_VERTEX_WIDE_STEPS, UV_FAMILY_LIT
    use :: runtime_limits, only: limit_miss
    implicit none
    ! Variante der Schattenpipelines der Maske (variant(1); Bildvarianten sind nie negativ).
    integer, parameter :: SHADOW_SPECIAL_VARIANT = -8

contains

    module subroutine prepare_uv_specials(self, scene, use_air, depth_copy)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        logical, intent(in) :: use_air, depth_copy

        integer :: i, made
        integer(int64) :: started, finished, rate
        real(c_double) :: seconds, longest

        if (.not. associated(scene%uv_program_words)) return
        ! Neuer Vorrat: Plätze und Konstanten können gewandert sein, die Wahl je Teil gilt nicht mehr (die Pipelines
        ! bleiben; gleiche Werte finden dieselbe wieder).
        if (self%uv_choice_version /= scene%uv_program_version) then
            self%uv_choice_version = scene%uv_program_version
            self%uv_choice_count = 0
            self%uv_prepared_version = -1
        end if
        made = 0
        seconds = 0.0_c_double
        longest = 0.0_c_double
        if (associated(scene%uv_prepare) .and. (self%uv_prepared_version /= scene%uv_prepare_version .or. &
                                                (self%uv_prepared_air .neqv. use_air))) then
            self%uv_prepared_version = scene%uv_prepare_version
            self%uv_prepared_air = use_air
            do i = 1, size(scene%uv_prepare)
                call choose(scene%uv_prepare(i))
            end do
        end if
        do i = 1, size(scene%batches)
            if (.not. uv_programmed(scene%batches(i))) cycle
            call choose(scene%batches(i))
        end do
        if (made > 0) print '(a, i0, a, f0.1, a, f0.1, a, i0, a)', 'UV-Programme: ', made, &
            ' spezialisierte Pipelines angelegt (', 1000 * seconds, ' ms, längste ', 1000 * longest, ' ms; zusammen ', &
            self%uv_special_count, ')'

    contains

        ! Sucht die Wahl des Teils; ohne eine legt sie sie an (und dabei, wenn nötig und möglich, die Pipeline).
        subroutine choose(batch)
            type(draw_batch), intent(in) :: batch
            integer(c_int32_t) :: values(0:UV_SPECIAL_VALUES - 1)
            integer(c_int32_t) :: vertex_values(0:UV_VERTEX_WIDE_CONSTANTS - 1)
            logical :: wide, gleich, depth
            integer :: variant(5), k, status, special, family
            type(uv_special_choice), allocatable :: grown_choices(:)
            type(uv_special_pipeline), allocatable :: grown_specials(:)
            type(c_ptr) :: pipeline

            variant = variant_of(batch, use_air)
            ! Nur mit vorliegender Tiefenkopie entsteht die Variante mit dem Tiefensampler; sonst zeichnet der Teil
            ! mit der gewöhnlichen Pipeline, und seine Operationen liefern das Fehlerergebnis.
            depth = depth_copy .and. scene_depth_active(batch)
            if (find_choice(self, batch%uv_program(:PIPELINE_WORDS), variant, depth) > 0) return
            special = 0
            if (self%uv_special_limit > 0) then
                call specialize_uv_programs(scene%uv_program_words, batch%uv_program, values, status, vertex_values, &
                                            wide, family)
                if (status == UV_SPECIAL_TOO_LONG .and. .not. self%uv_special_long_said) then
                    self%uv_special_long_said = .true.
                    print '(a, i0, a, i0, a, i0, a)', 'UV-Programme: Die Programme eines Teils brauchen zusammen mehr ' // &
                        'als ', MAX_UV_PROC_STEPS, ' Schritte im Fragment (mit Lichtprogramm ', UV_SPECIAL_STEPS, &
                        ') oder ', UV_VERTEX_WIDE_STEPS, ' im Eckpunkt (Anweisungen und je Ausgang einer); solche ' // &
                        'Teile rechnen mit dem Interpreter.'
                end if
                if (status == UV_SPECIAL_OK) then
                    ! Die Tiefenkopie gehört zur Pipeline (Fassung *_scenedepth); eine vorher ohne sie
                    ! angelegte (Modell außerhalb des Bildes vorbereitet) gälte sonst auch mit Kopie und zeichnete
                    ! das Fehlerergebnis.
                    do k = 1, self%uv_special_count
                        gleich = (self%uv_specials(k)%wide .eqv. wide) .and. &
                                 self%uv_specials(k)%family == family .and. &
                                 (self%uv_specials(k)%scene_depth .eqv. depth) .and. &
                                 all(self%uv_specials(k)%variant == variant) .and. &
                                 all(self%uv_specials(k)%values == values) .and. &
                                 all(self%uv_specials(k)%vertex_values == vertex_values)
                        if (gleich) then
                            special = k
                            exit
                        end if
                    end do
                    ! Die Schattenpipelines (shadow_special_of) zählen hier nicht mit; das Bild hat
                    ! seine Grenze für sich.
                    if (special == 0 .and. &
                        self%uv_special_count - self%uv_shadow_special_count >= self%uv_special_limit) then
                        if (.not. self%uv_special_full_said) then
                            self%uv_special_full_said = .true.
                            print '(a, i0, a)', 'UV-Programme: Grenze von ', self%uv_special_limit, &
                                ' spezialisierten Pipelines erreicht; weitere ' // &
                                'Programmkombinationen rechnen mit dem Interpreter.'
                        end if
                        call limit_miss('Spezialisierte Pipelines der UV-Programme', 1, self%uv_special_limit)
                    else if (special == 0) then
                        call system_clock(started, rate)
                        ! Ohne Eckpunktprogramm der Eckpunkt-Shader des Interpreters, dessen Schleife leer läuft: Der
                        ! Strom von 32 Schritten mit lauter Nullen kostet den Treiber kalt rund 0,1 s mehr.
                        if (any(batch%uv_program(5:8) /= 0)) then
                            pipeline = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                                batch%transparent, batch%skinned, additive=batch%additive, atmosphere=use_air, &
                                destination_blend=batch%destination_blend, &
                                multiply=variant(1) == 7 .or. variant(1) == 11, tangents=batch%mesh%tangented, &
                                specular_maps=variant(4) == 2, emissive_map=batch%emissive_mapped, &
                                interpolated_handedness=batch%mesh%tangent_interpolated, uv_programs=.true., &
                                uv_special=values, uv_special_family=family, uv_special_vertex=vertex_values, &
                                uv_special_vertex_wide=wide, weighted_skin_normals=batch%mesh%weighted_skin_normals, &
                                scene_depth=depth)
                        else
                            pipeline = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                                batch%transparent, batch%skinned, additive=batch%additive, atmosphere=use_air, &
                                destination_blend=batch%destination_blend, &
                                multiply=variant(1) == 7 .or. variant(1) == 11, tangents=batch%mesh%tangented, &
                                specular_maps=variant(4) == 2, emissive_map=batch%emissive_mapped, &
                                interpolated_handedness=batch%mesh%tangent_interpolated, uv_programs=.true., &
                                uv_special=values, uv_special_family=family, &
                                weighted_skin_normals=batch%mesh%weighted_skin_normals, scene_depth=depth)
                        end if
                        call system_clock(finished)
                        seconds = seconds + real(finished - started, c_double) / real(rate, c_double)
                        longest = max(longest, real(finished - started, c_double) / real(rate, c_double))
                        if (c_associated(pipeline)) then
                            if (.not. allocated(self%uv_specials)) allocate (self%uv_specials(8))
                            if (self%uv_special_count == size(self%uv_specials)) then
                                allocate (grown_specials(2 * self%uv_special_count))
                                grown_specials(:self%uv_special_count) = self%uv_specials(:self%uv_special_count)
                                call move_alloc(grown_specials, self%uv_specials)
                            end if
                            self%uv_special_count = self%uv_special_count + 1
                            self%uv_specials(self%uv_special_count) = uv_special_pipeline(variant, values, &
                                                                                          vertex_values, wide, pipeline)
                            self%uv_specials(self%uv_special_count)%scene_depth = depth
                            self%uv_specials(self%uv_special_count)%family = family
                            special = self%uv_special_count
                            made = made + 1
                        else
                            print '(a)', 'Renderer: spezialisierte Pipeline der UV-Programme fehlt; der Teil ' // &
                                'rechnet mit dem Interpreter.'
                        end if
                    end if
                end if
            end if
            ! Ein Lichtprogramm gibt es nur spezialisiert; ohne Pipeline zeichnet der Teil im Interpreter mit dem
            ! Licht der Engine. Der Ladeweg weist zu lange Kombinationen ab, hier bleiben die Grenze der Pipelines, der
            ! Schalter und ein gescheitertes Anlegen.
            if (special == 0 .and. batch%uv_program(10) /= 0 .and. .not. self%uv_special_light_said) then
                self%uv_special_light_said = .true.
                print '(a)', 'Materialprogramme: Ein Teil mit Lichtprogramm bekommt keine spezialisierte Pipeline ' // &
                    '(Grenze oder Anlegen gescheitert); er zeichnet mit dem Licht der ' // &
                    'Engine statt seines Lichtprogramms (Lichtprogramme gibt es nur spezialisiert).'
            end if
            ! Rampen (Stufe 2) rechnet der Interpreter nur im Rückfall; das kostet bildfüllend Millisekunden.
            if (special == 0 .and. btest(batch%uv_program(9), PROCEDURAL_BIT) .and. &
                .not. self%uv_special_procedural_said) then
                self%uv_special_procedural_said = .true.
                print '(a)', 'Materialprogramme: Ein Teil mit ramp, noise oder pattern (live) bekommt keine ' // &
                    'spezialisierte Pipeline (Grenze, zu lang oder Anlegen gescheitert); er rechnet mit der ' // &
                    'Stufe 2 des Interpreters (langsam).'
            end if
            if (.not. allocated(self%uv_choices)) allocate (self%uv_choices(16))
            if (self%uv_choice_count == size(self%uv_choices)) then
                allocate (grown_choices(2 * self%uv_choice_count))
                grown_choices(:self%uv_choice_count) = self%uv_choices(:self%uv_choice_count)
                call move_alloc(grown_choices, self%uv_choices)
            end if
            self%uv_choice_count = self%uv_choice_count + 1
            self%uv_choices(self%uv_choice_count) = uv_special_choice(batch%uv_program(:PIPELINE_WORDS), variant, special)
            self%uv_choices(self%uv_choice_count)%scene_depth = depth
        end subroutine choose
    end subroutine prepare_uv_specials

    ! Schattenpipeline für das Programm der Maske. Die Wörter des Schattenauftrags (Wort 9 das Programm der Maske, ohne
    ! Eckpunkt- und Lichtprogramm, engine_scene shadow_mask_batch) ergeben den Strom; gleiche Struktur findet dieselbe
    ! Pipeline. Sie zählt gegen eine eigene Grenze gleicher Höhe (uv_shadow_special_count: der Schatten zeichnet vor dem
    ! Bild und nähme ihm sonst Plätze); darüber, bei einem zu langen Strom oder gescheitertem Anlegen rechnet der
    ! Auftrag mit dem Interpreter.
    module function shadow_special_of(self, scene, batch) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        type(draw_batch), intent(in) :: batch
        type(c_ptr) :: pipeline

        integer(c_int32_t) :: values(0:UV_SPECIAL_VALUES - 1)
        integer(c_int32_t) :: vertex_values(0:UV_VERTEX_WIDE_CONSTANTS - 1)
        logical :: wide
        integer :: variant(5), k, status, special, family
        type(uv_special_choice), allocatable :: grown_choices(:)
        type(uv_special_pipeline), allocatable :: grown_specials(:)

        pipeline = c_null_ptr
        if (.not. associated(scene%uv_program_words)) return
        if (self%uv_choice_version /= scene%uv_program_version) then
            self%uv_choice_version = scene%uv_program_version
            self%uv_choice_count = 0
            self%uv_prepared_version = -1
        end if
        variant = [SHADOW_SPECIAL_VARIANT, merge(2, 1, batch%skinned), 0, 0, 0]
        k = find_choice(self, batch%uv_program(:PIPELINE_WORDS), variant, .false.)
        if (k > 0) then
            if (self%uv_choices(k)%special > 0) pipeline = self%uv_specials(self%uv_choices(k)%special)%pipeline
            return
        end if
        special = 0
        if (self%uv_special_limit > 0) then
            call specialize_uv_programs(scene%uv_program_words, batch%uv_program, values, status, vertex_values, wide, &
                                        family)
            ! Die Eckpunktprogramme rechnet im Schatten der Interpreter (shadow.vert); wide zählt hier nicht.
            if (status == UV_SPECIAL_OK .and. family /= UV_FAMILY_LIT) then
                do k = 1, self%uv_special_count
                    if (self%uv_specials(k)%family == family .and. all(self%uv_specials(k)%variant == variant) .and. &
                        all(self%uv_specials(k)%values == values)) then
                        special = k
                        exit
                    end if
                end do
                if (special == 0 .and. self%uv_shadow_special_count >= self%uv_special_limit) then
                    if (.not. self%uv_shadow_full_said) then
                        self%uv_shadow_full_said = .true.
                        print '(a, i0, a)', 'Schatten: Grenze von ', self%uv_special_limit, &
                            ' spezialisierten Pipelines der Maske erreicht; weitere ' // &
                            'Masken rechnen im Schatten mit dem Interpreter.'
                    end if
                    call limit_miss('Spezialisierte Schattenpipelines der Maske', 1, self%uv_special_limit)
                else if (special == 0) then
                    pipeline = create_shadow_pipeline(self%device, self%shadow_format, skinned=batch%skinned, &
                                                      cutout=.false., mask=.true., uv_special=values, &
                                                      uv_special_family=family)
                    if (c_associated(pipeline)) then
                        if (.not. allocated(self%uv_specials)) allocate (self%uv_specials(8))
                        if (self%uv_special_count == size(self%uv_specials)) then
                            allocate (grown_specials(2 * self%uv_special_count))
                            grown_specials(:self%uv_special_count) = self%uv_specials(:self%uv_special_count)
                            call move_alloc(grown_specials, self%uv_specials)
                        end if
                        self%uv_special_count = self%uv_special_count + 1
                        self%uv_shadow_special_count = self%uv_shadow_special_count + 1
                        self%uv_specials(self%uv_special_count) = uv_special_pipeline(variant, values, &
                                                                                      vertex_values, .false., pipeline)
                        self%uv_specials(self%uv_special_count)%family = family
                        special = self%uv_special_count
                    else
                        print '(a)', 'Renderer: spezialisierte Schattenpipeline der Maske fehlt; der Teil rechnet ' // &
                            'im Schatten mit dem Interpreter.'
                    end if
                end if
            end if
        end if
        if (.not. allocated(self%uv_choices)) allocate (self%uv_choices(16))
        if (self%uv_choice_count == size(self%uv_choices)) then
            allocate (grown_choices(2 * self%uv_choice_count))
            grown_choices(:self%uv_choice_count) = self%uv_choices(:self%uv_choice_count)
            call move_alloc(grown_choices, self%uv_choices)
        end if
        self%uv_choice_count = self%uv_choice_count + 1
        self%uv_choices(self%uv_choice_count) = uv_special_choice(batch%uv_program(:PIPELINE_WORDS), variant, special)
        pipeline = c_null_ptr
        if (special > 0) pipeline = self%uv_specials(special)%pipeline
    end function shadow_special_of

    module function uv_special_of(self, batch, use_air, depth_copy) result(pipeline)
        class(scene_renderer), intent(in) :: self
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air, depth_copy
        type(c_ptr) :: pipeline
        integer :: k

        pipeline = c_null_ptr
        k = find_choice(self, batch%uv_program(:PIPELINE_WORDS), variant_of(batch, use_air), &
                        depth_copy .and. scene_depth_active(batch))
        if (k == 0) return
        if (self%uv_choices(k)%special > 0) pipeline = self%uv_specials(self%uv_choices(k)%special)%pipeline
    end function uv_special_of

    ! Mehrfachabtastung: dieselbe spezialisierte Pipeline mit mehreren Abtastungen (*_msaa-Shader, gleiche Werte),
    ! angelegt beim ersten deckenden Auftrag damit; sie zählt nicht gegen die Grenze der spezialisierten Pipelines.
    module function uv_special_msaa(self, batch, use_air) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air
        type(c_ptr) :: pipeline
        integer :: k, special, variant(5)

        pipeline = c_null_ptr
        variant = variant_of(batch, use_air)
        k = find_choice(self, batch%uv_program(:PIPELINE_WORDS), variant, .false.)
        if (k == 0) return
        special = self%uv_choices(k)%special
        if (special <= 0) return
        associate (chosen => self%uv_specials(special))
            if (.not. chosen%msaa_tried) then
                chosen%msaa_tried = .true.
                if (any(batch%uv_program(5:8) /= 0)) then
                    chosen%msaa_pipeline = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                        .false., batch%skinned, atmosphere=use_air, multiply=variant(1) == 7 .or. variant(1) == 11, &
                        tangents=batch%mesh%tangented, specular_maps=variant(4) == 2, emissive_map=batch%emissive_mapped, &
                        interpolated_handedness=batch%mesh%tangent_interpolated, uv_programs=.true., &
                        uv_special=chosen%values, uv_special_family=chosen%family, &
                        uv_special_vertex=chosen%vertex_values, uv_special_vertex_wide=chosen%wide, &
                        weighted_skin_normals=batch%mesh%weighted_skin_normals, samples=self%target_samples, &
                        coverage=.true.)
                else
                    chosen%msaa_pipeline = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                        .false., batch%skinned, atmosphere=use_air, multiply=variant(1) == 7 .or. variant(1) == 11, &
                        tangents=batch%mesh%tangented, specular_maps=variant(4) == 2, emissive_map=batch%emissive_mapped, &
                        interpolated_handedness=batch%mesh%tangent_interpolated, uv_programs=.true., &
                        uv_special=chosen%values, uv_special_family=chosen%family, &
                        weighted_skin_normals=batch%mesh%weighted_skin_normals, samples=self%target_samples, &
                        coverage=.true.)
                end if
                if (.not. c_associated(chosen%msaa_pipeline)) print '(a)', 'Mehrfachabtastung: spezialisierte ' // &
                    'Pipeline der UV-Programme fehlt; der Teil rechnet mit dem Interpreter.'
            end if
            pipeline = chosen%msaa_pipeline
        end associate
    end function uv_special_msaa

    module subroutine release_uv_specials(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer :: k

        do k = 1, self%uv_special_count
            if (c_associated(self%uv_specials(k)%pipeline)) &
                call sdl_release_gpu_graphics_pipeline(device, self%uv_specials(k)%pipeline)
            if (c_associated(self%uv_specials(k)%msaa_pipeline)) &
                call sdl_release_gpu_graphics_pipeline(device, self%uv_specials(k)%msaa_pipeline)
            if (c_associated(self%uv_specials(k)%stage_pipeline)) &
                call sdl_release_gpu_graphics_pipeline(device, self%uv_specials(k)%stage_pipeline)
        end do
        self%uv_special_count = 0
        self%uv_shadow_special_count = 0
        self%uv_choice_count = 0
        self%uv_choice_version = -1
        self%uv_prepared_version = -1
    end subroutine release_uv_specials

    ! Platz eines Auftrags in material_pipelines ohne die UV-Achse: Mischart, Luftbild, Tangenten, Glanz, Emission.
    pure function variant_of(batch, use_air) result(variant)
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air
        integer :: variant(5)

        variant = [material_slot_of(batch), merge(2, 1, use_air), tangent_slot(batch%mesh), &
                   merge(2, 1, batch%specular_mapped .or. batch%specular_color_mapped), &
                   merge(2, 1, batch%emissive_mapped)]
    end function variant_of

    ! Nummer der Wahl für diese Wörter (die ersten zwölf des Teils: Programme, Uhren, Farbprogramm; die Parameter
    ! reisen im Auftrag) und diese Variante, 0 ohne.
    pure integer function find_choice(self, maps, variant, depth) result(found)
        class(scene_renderer), intent(in) :: self
        integer(c_int32_t), intent(in) :: maps(PIPELINE_WORDS)
        integer, intent(in) :: variant(5)
        logical, intent(in) :: depth
        integer :: k

        found = 0
        do k = 1, self%uv_choice_count
            if (all(self%uv_choices(k)%maps == maps) .and. all(self%uv_choices(k)%variant == variant) .and. &
                (self%uv_choices(k)%scene_depth .eqv. depth)) then
                found = k
                return
            end if
        end do
    end function find_choice

end submodule renderer_uv_special
