! Zusammenfassung ausschließlich benachbarter Kameraaufträge mit unveränderter Dreiecks-/Exemplarfolge.
! Kein Umbau logischer Modellteile: Texturwechsel, Materialien und Detailstufen gelten im selben Bild.
submodule (renderer) renderer_batches
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
contains
    module pure function camera_drawable(batch, capacity) result(valid)
        type(draw_batch), intent(in) :: batch
        integer, intent(in) :: capacity
        logical :: valid
        ! Genau die Ausschlüsse in draw_scene, auch ohne GPU prüfbar.
        valid = .false.
        if (batch%index_count == 0 .or. batch%instance_count == 0) return
        if (batch%first_instance + batch%instance_count > capacity) return
        if (batch%skinned .and. .not. c_associated(batch%mesh%skin_buffer)) return
        valid = .true.
    end function camera_drawable

    module pure function camera_continues(a, b) result(joins)
        type(draw_batch), intent(in) :: a, b
        logical :: joins
        joins = .false.
        if (a%destination_blend /= b%destination_blend) return
        if (a%transparent .or. b%transparent .or. a%additive .or. b%additive) return
        if (a%separate_camera .or. b%separate_camera .or. a%skinned .or. b%skinned) return
        if (a%mesh%morph_count /= 0 .or. b%mesh%morph_count /= 0) return
        if (a%weights_offset /= 0 .or. b%weights_offset /= 0) return
        ! Mehrere Exemplare änderten die Folge von Teil/Exemplar zu Exemplar/Teil, auch bei Tiefengleichstand.
        if (a%instance_count /= 1 .or. b%instance_count /= 1) return
        if (a%first_instance /= b%first_instance .or. a%model_index /= b%model_index) return
        if (a%index_count <= 0 .or. b%index_count <= 0) return
        if (a%first_index + a%index_count /= b%first_index) return
        ! Kein neuer Dreiecksverband über eine Teilgrenze eines unvollständigen Dreiecks.
        if (mod(a%index_count, 3) /= 0 .or. mod(b%index_count, 3) /= 0) return
        if (.not. same_pointer(a%mesh%vertex_buffer, b%mesh%vertex_buffer)) return
        if (.not. same_pointer(a%mesh%index_buffer, b%mesh%index_buffer)) return
        if (.not. same_pointer(a%mesh%skin_buffer, b%mesh%skin_buffer)) return
        if (.not. same_pointer(a%mesh%extras_buffer, b%mesh%extras_buffer)) return
        if ((a%mesh%colored .neqv. b%mesh%colored) .or. (a%mesh%mapped .neqv. b%mesh%mapped)) return
        if (a%mesh%vertex_count /= b%mesh%vertex_count .or. a%mesh%index_count /= b%mesh%index_count) return
        if (a%mesh%tangented .neqv. b%mesh%tangented) return
        if (a%mesh%tangent_interpolated .neqv. b%mesh%tangent_interpolated) return
        if (a%mesh%uv_maps .neqv. b%mesh%uv_maps) return
        if (a%mesh%uv_inputs .neqv. b%mesh%uv_inputs) return
        if (a%mesh%attributes .neqv. b%mesh%attributes) return
        if (any(a%uv_program /= b%uv_program)) return
        if (any(a%uv_clock_route /= b%uv_clock_route)) return
        if (.not. same_pointer(a%parallax%height, b%parallax%height)) return
        if (.not. same_values(a%parallax%values, b%parallax%values)) return
        if (any(a%dependent%part_anisotropy /= b%dependent%part_anisotropy)) return
        if (.not. same_pointer(a%dependent%texture, b%dependent%texture)) return
        if (any(a%dependent%wrap /= b%dependent%wrap)) return
        if (a%dependent%anisotropy /= b%dependent%anisotropy) return
        if ((a%dependent%nearest .neqv. b%dependent%nearest) .or. (a%dependent%mips .neqv. b%dependent%mips)) return
        if (a%dependent%mip_nearest .neqv. b%dependent%mip_nearest) return
        ! Programmkarten 1 und 2.
        if (.not. same_pointer(a%dependent%program_texture(1), b%dependent%program_texture(1))) return
        if (.not. same_pointer(a%dependent%program_texture(2), b%dependent%program_texture(2))) return
        if (any(a%dependent%program_wrap /= b%dependent%program_wrap)) return
        if (any(a%dependent%program_anisotropy /= b%dependent%program_anisotropy)) return
        if (any(a%dependent%program_nearest .neqv. b%dependent%program_nearest)) return
        if (any(a%dependent%program_mips .neqv. b%dependent%program_mips)) return
        if (any(a%dependent%program_mip_nearest .neqv. b%dependent%program_mip_nearest)) return
        ! Der Würfel.
        if (.not. same_pointer(a%dependent%cube_texture, b%dependent%cube_texture)) return
        if (a%dependent%cube_anisotropy /= b%dependent%cube_anisotropy) return
        if ((a%dependent%cube_nearest .neqv. b%dependent%cube_nearest) .or. &
            (a%dependent%cube_mips .neqv. b%dependent%cube_mips) .or. &
            (a%dependent%cube_mip_nearest .neqv. b%dependent%cube_mip_nearest)) return
        if (.not. same_values([a%normal_scale], [b%normal_scale])) return
        if (.not. same_values([a%occlusion_strength], [b%occlusion_strength])) return
        if (a%surface_ao .neqv. b%surface_ao) return
        if (.not. same_pointer(a%specular_texture, b%specular_texture)) return
        if (.not. same_pointer(a%specular_color_texture, b%specular_color_texture)) return
        if (.not. same_pointer(a%emissive_texture, b%emissive_texture)) return
        if (a%emissive_mapped .neqv. b%emissive_mapped) return
        ! POV-Modelle zeichnen in einem eigenen Durchgang und werden nie mit der Welt zusammengefasst.
        if (a%view_model .neqv. b%view_model) return
        ! Himmelsmodelle ebenso (eigene Blickmatrix vor der Szene).
        if (a%sky_model .neqv. b%sky_model) return
        if (a%specular_mapped .neqv. b%specular_mapped) return
        if (a%specular_color_mapped .neqv. b%specular_color_mapped) return
        if (.not. same_pointer(a%texture, b%texture)) return
        if (.not. same_pointer(a%normal_texture, b%normal_texture)) return
        if (.not. same_pointer(a%surface_texture, b%surface_texture)) return
        if (.not. same_pointer(a%lightmap, b%lightmap)) return
        if (.not. same_pointer(a%environment, b%environment)) return
        if (a%environment_double .neqv. b%environment_double) return
        ! Alle Werte von Draw, Material und Morph; center dient nur der Transparenzsortierung.
        ! Bitvergleich unterscheidet auch +0/-0, keine Toleranz; nichtendliche Werte bleiben getrennt.
        if (.not. same_values(a%base_color, b%base_color)) return
        if (.not. same_values(a%surface, b%surface)) return
        if (.not. same_values(a%emissive, b%emissive)) return
        if (.not. same_values(a%scatter, b%scatter)) return
        if (.not. same_values(a%coat, b%coat)) return
        if (.not. same_values(a%sheen, b%sheen)) return
        ! Einschließlich specular(5): unlit reist in diesem zusätzlichen Wert mit.
        if (.not. same_values(a%specular, b%specular)) return
        if (.not. same_values(a%uv_shift, b%uv_shift)) return
        if (.not. same_values(a%nature, b%nature)) return
        if (.not. same_values([a%lightmap_scale, a%environment_strength, a%sway, a%sway_height, a%fade_far, a%fade_full], &
                             [b%lightmap_scale, b%environment_strength, b%sway, b%sway_height, b%fade_far, b%fade_full])) return
        joins = .true.
    end function camera_continues

    pure logical function same_pointer(a, b) result(same)
        type(c_ptr), intent(in) :: a, b
        same = c_associated(a, b)
        if (.not. c_associated(a) .and. .not. c_associated(b)) same = .true.
    end function same_pointer

    pure logical function same_values(a, b) result(same)
        real(c_float), intent(in) :: a(:), b(:)
        integer :: i
        same = .false.
        if (.not. all(ieee_is_finite(a)) .or. .not. all(ieee_is_finite(b))) return
        do i = 1, size(a)
            if (transfer(a(i), 0_c_int32_t) /= transfer(b(i), 0_c_int32_t)) return
        end do
        same = .true.
    end function same_values

    module pure function camera_run_last(batches, first, capacity) result(last)
        type(draw_batch), intent(in) :: batches(:)
        integer, intent(in) :: first, capacity
        integer :: last
        last = first
        do while (last < size(batches))
            if (.not. camera_drawable(batches(last + 1), capacity)) exit
            if (.not. camera_continues(batches(last), batches(last + 1))) exit
            last = last + 1
        end do
    end function camera_run_last

    module pure subroutine camera_batch_counts(scene, capacity, before, possible)
        type(frame_scene), intent(in) :: scene
        integer, intent(in) :: capacity
        integer, intent(out) :: before, possible
        integer :: i, last
        before = 0
        possible = 0
        if (.not. associated(scene%order) .or. .not. associated(scene%transforms) .or. &
            .not. associated(scene%batches)) return
        if (size(scene%order) == 0 .or. size(scene%transforms, 3) == 0) return
        i = 1
        do while (i <= size(scene%batches))
            if (.not. camera_drawable(scene%batches(i), capacity)) then
                i = i + 1
                cycle
            end if
            last = camera_run_last(scene%batches, i, capacity)
            before = before + last - i + 1
            possible = possible + last - i
            i = last + 1
        end do
    end subroutine camera_batch_counts

    module subroutine camera_report()
        integer :: view
        character(len=12) :: label
        do view = 1, 2
            if (camera_frames(view) == 0_int64) cycle
            label = 'Kamera'
            if (view == 2) label = 'Nebenansicht'
            print '(a, a, i0, a, i0, a, i0, a, i0, a)', trim(label), ': Netzaufrufe ', camera_sums(1, view), &
                ', vorher ', camera_sums(2, view), ', zusammenfassbar ', camera_sums(3, view), &
                ' in ', camera_frames(view), ' Bildern (Summen)'
        end do
    end subroutine camera_report
end submodule renderer_batches
