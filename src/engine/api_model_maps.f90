! Skript-API: die Karten eines Modellteils, wie die Datei sie nennt, und Kleinbilder beliebiger Bilder (auch
! eingebetteter Bilder einer glb). Für Werkzeuge: Der Materialeditor zeigt damit die Karten eines glb-Materials,
! ohne dass ein Skript die Bytes kennen muss. Zeichnen und Tauschen bleiben bei api_models (set_model_texture).
module api_model_maps
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_int8_t, c_ptr
    use :: api_models, only: model_number
    use :: engine_world, only: model_bounds, model_centers, model_files, shared_text
    use :: gltf_images, only: embedded_image_name, gltf_image_bytes
    use :: image_scale, only: scale_image
    use :: images, only: decoded_image, decode_bytes, decode_file, write_png
    use :: models, only: model, PART_MAP_COLOR, PART_MAP_NORMAL, PART_MAP_SURFACE, PART_MAP_EMISSION, &
        PART_MAP_SPECULAR, PART_MAP_SPECULAR_COLOR
    use :: project, only: asset_path, write_root_rest
    implicit none
    private

    public :: api_model_part_map, api_image_preview, api_model_extent

    ! Größte Kante eines Kleinbilds.
    integer, parameter :: PREVIEW_MOST = 512

contains

    ! Der Name des Bilds der Karte channel (color, normal, surface, emission, specular, specular-color) am Teil number
    ! (ab 1) des Modells, wie die Datei es nennt: Dateipfad oder `<Datei>#image<N>`; leer ohne Karte, ohne Teil oder
    ! bei unbekannter Karte. Ein vom Skript getauschtes Bild ändert die Antwort nicht.
    function api_model_part_map(path, number, channel) result(name)
        character(len=*), intent(in) :: path, channel
        integer(c_int), intent(in) :: number
        type(c_ptr) :: name

        type(model), pointer :: shape
        integer :: model_index, slot

        name = shared_text("")
        select case (channel)
        case ("color")
            slot = PART_MAP_COLOR
        case ("normal")
            slot = PART_MAP_NORMAL
        case ("surface")
            slot = PART_MAP_SURFACE
        case ("emission")
            slot = PART_MAP_EMISSION
        case ("specular")
            slot = PART_MAP_SPECULAR
        case ("specular-color")
            slot = PART_MAP_SPECULAR_COLOR
        case default
            return
        end select
        model_index = model_number(path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (number < 1 .or. number > size(shape%parts)) return
        if (.not. allocated(shape%parts(number)%file_maps(slot)%text)) return
        name = shared_text(shape%parts(number)%file_maps(slot)%text)
    end function api_model_part_map

    ! Mitte (x, y, z im Raum des Modells) und Radius der Hüllkugel eines geladenen Modells, für Werkzeuge, die es ins
    ! Bild rücken (Vorschau des Materialeditors). which 1..3 die Mitte, 4 der Radius; 0 ohne geladenes Modell.
    function api_model_extent(path, which) result(value)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: which
        real(c_float) :: value

        integer :: model_index

        value = 0.0_c_float
        model_index = model_number(path)
        if (model_index == 0) return
        select case (which)
        case (1:3)
            value = model_centers(which, model_index)
        case (4)
            value = model_bounds(model_index)
        end select
    end function api_model_extent

    ! Schreibt ein verkleinertes Bild von source nach target (build/<Name>.png oder W/<Name>.png unter der
    ! Schreibwurzel, Buchstaben, Ziffern, _ und -): eine
    ! Bilddatei (wie ein Asset aufgelöst) oder ein eingebettetes Bild `<glTF-Datei>#image<N>`. Die längere Kante wird
    ! size (1 bis 512), kleinere Bilder bleiben, wie sie sind; das Seitenverhältnis bleibt. Liefert false bei Fehlern
    ! (mit einer Zeile Meldung).
    function api_image_preview(source, target, size_wanted) result(ok)
        character(len=*), intent(in) :: source, target
        integer(c_int), intent(in) :: size_wanted
        logical :: ok

        type(decoded_image) :: image
        integer(c_int8_t), allocatable :: bytes(:), pixels(:, :, :), scaled(:, :, :)
        character(len=:), allocatable :: file, linked, error
        integer :: number, edge, width, height

        ok = .false.
        if (.not. preview_target(target)) then
            print '(3a)', "image_preview: Ziel ", target, " geht nicht (build/<Name>.png oder unter der Schreibwurzel)"
            return
        end if
        if (size_wanted < 1 .or. size_wanted > PREVIEW_MOST) return
        if (embedded_image_name(source, file, number)) then
            ! Der Name kommt als aufgelöster Pfad (model_part_map) oder als Pfad im Projekt: erst wie genannt, scheitert
            ! das, wie ein Asset aufgelöst.
            call gltf_image_bytes(file, number, bytes, linked, error)
            if (len(error) > 0) then
                call gltf_image_bytes(asset_path(file), number, bytes, linked, error)
            end if
            if (len(error) > 0) then
                print '(4a)', "image_preview: ", source, ": ", error
                return
            end if
            if (len(linked) > 0) then
                image = decode_file(linked)
            else
                image = decode_bytes(source, bytes)
            end if
        else
            image = decode_file(asset_path(source))
        end if
        if (.not. image%valid()) return
        pixels = reshape(image%rows(:4 * image%width, :image%height), [4, image%width, image%height])
        call image%release()
        edge = int(size_wanted)
        width = size(pixels, 2)
        height = size(pixels, 3)
        if (max(width, height) > edge) then
            if (width >= height) then
                allocate (scaled(4, edge, max(1, nint(real(height) * edge / width))))
            else
                allocate (scaled(4, max(1, nint(real(width) * edge / height)), edge))
            end if
            call scale_image(pixels, scaled)
            ok = write_png(target, scaled)
        else
            ok = write_png(target, pixels)
        end if
    end function api_image_preview

    ! Ziel eines Kleinbilds: build/<Name>.png oder W/<Name>.png unter der Schreibwurzel, nur
    ! Buchstaben, Ziffern, _ und - im Namen (wie texture_save).
    function preview_target(path) result(ok)
        character(len=*), intent(in) :: path
        logical :: ok

        character(len=:), allocatable :: name

        ok = .false.
        if (len(path) > 1024) return
        name = write_root_rest(path)
        if (len(name) < 5 .or. len(name) > 174) return
        if (name(len(name) - 3:) /= ".png") return
        ok = verify(name(:len(name) - 4), &
                    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-") == 0
    end function preview_target

end module api_model_maps
