! Gruppen der Decals eines Bildes für den Renderer (Haupt- und Nebenansicht gemeinsam): Bild, Mischart und das Material
! der Gruppe mit seinen Karten und dem Block DecalLook. Die Uhren trägt der Renderer je Bild ein.
module engine_decals
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_int32_t
    use :: decals, only: decal_group
    use :: renderer, only: decal_draw
    use :: engine_world, only: decal_images, MAX_DECAL_IMAGES, model_files, scene_decals, texture_files
    implicit none
    private

    public :: settle_decal_draws

contains

    subroutine settle_decal_draws(listed, count, draws)
        type(decal_group), intent(in) :: listed(:)
        integer, intent(in) :: count
        type(decal_draw), intent(inout) :: draws(:)

        integer :: part, bits

        do part = 1, count
            associate (g => listed(part), out => draws(part))
                out = decal_draw()
                if (g%image >= 1 .and. g%image <= MAX_DECAL_IMAGES) then
                    out%texture = decal_images(g%image)
                else
                    ! Ein Material ohne Bild und ohne Satz: Weiß, die Farbe kommt aus Faktor oder Programm.
                    out%texture = texture_files%white()
                end if
                out%multiply = g%multiply
                out%first = g%first
                out%count = g%count
                if (g%lead < 1 .or. g%lead > scene_decals%highest) cycle
                associate (d => scene_decals%items(g%lead))
                    if (.not. d%material) cycle
                    out%material = .true.
                    out%layers = iand(d%writes, 6) /= 0
                    out%glow = iand(d%writes, 8) /= 0
                    out%normal_texture = texture_files%flat_normal()
                    out%surface_texture = texture_files%white()
                    bits = iand(d%writes, 7)
                    if (c_associated(d%normal_map)) then
                        out%normal_texture = d%normal_map
                        bits = bits + 16
                    end if
                    if (c_associated(d%surface_map)) then
                        out%surface_texture = d%surface_map
                        bits = bits + 32
                    end if
                    out%maps = d%maps
                    out%look%program = [int(model_files%uv_programs%programs%resolve(d%program), c_int32_t), 0_c_int32_t, &
                                        0_c_int32_t, int(bits, c_int32_t)]
                    out%look%params = reshape(d%params, [16])
                    out%look%surface = [d%surface, 0.0_c_float, 0.0_c_float]
                    out%look%emission = [d%emission, 0.0_c_float]
                end associate
            end associate
        end do
    end subroutine settle_decal_draws

end module engine_decals
