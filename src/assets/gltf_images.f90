! Bilder einer glTF-Datei einzeln lesen, ohne das Modell zu laden: für Kleinbilder der Karten eines Teils
! (Materialeditor, glb-Material) und alles, was ein Bild unter dem Namen kennt, den der Lader eingebetteten Bildern
! gibt (`<Datei>#image<N>`, siehe gltf_loader%read_texture_number). Liest die Datei selbst und hält nichts fest: Der
! Vorrat des Laders (kept_document) gehört dem Ladeweg und darf nur unter dessen Sperre benutzt werden.
module gltf_images
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: gltf_file, only: decode_data_uri, gltf_content, read_gltf_file
    use :: project, only: asset_dependency_path, asset_source_directory
    use :: json
    use :: model_reader, only: hold_model_reader, release_model_reader
    implicit none
    private

    public :: gltf_image_bytes, embedded_image_name

    character(len=*), parameter :: IMAGE_MARKER = "#image"

contains

    ! Zerlegt einen Bildnamen der Form `<Datei>#image<N>` in Datei und Nummer (ab 0). false für jeden anderen Namen.
    function embedded_image_name(name, file, number) result(ok)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: file
        integer, intent(out) :: number
        logical :: ok

        integer :: marker, status, k

        ok = .false.
        number = -1
        file = ""
        marker = index(name, IMAGE_MARKER, back=.true.)
        if (marker <= 1) return
        if (marker + len(IMAGE_MARKER) > len(name)) return
        do k = marker + len(IMAGE_MARKER), len(name)
            if (verify(name(k:k), "0123456789") /= 0) return
        end do
        read (name(marker + len(IMAGE_MARKER):), *, iostat=status) number
        if (status /= 0 .or. number < 0) return
        file = name(:marker - 1)
        ok = .true.
    end function embedded_image_name

    ! Die Bytes des Bilds mit der Nummer number (ab 0, Liste images) der glTF-Datei path: aus dem Binärabschnitt, einem
    ! ausgelagerten Puffer oder einer data:-URI. Verweist das Bild auf eine eigene Datei, ist es kein eingebettetes;
    ! dann liefert file_path deren Pfad und bytes bleibt leer. Bei Fehlern steht die Ursache in error.
    ! Unter der Sperre des Modelllesers: gltf_file und asset_source_directory teilt es mit dem Vorladethread.
    subroutine gltf_image_bytes(path, number, bytes, file_path, error)
        character(len=*), intent(in) :: path
        integer, intent(in) :: number
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        character(len=:), allocatable, intent(out) :: file_path, error

        call hold_model_reader()
        call read_image_bytes(path, number, bytes, file_path, error)
        call release_model_reader()
    end subroutine gltf_image_bytes

    subroutine read_image_bytes(path, number, bytes, file_path, error)
        character(len=*), intent(in) :: path
        integer, intent(in) :: number
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        character(len=:), allocatable, intent(out) :: file_path, error

        type(json_document), target :: document
        type(gltf_content) :: content
        character(len=:), allocatable :: json_text, uri, directory
        logical :: engine_assets_only
        integer(c_int8_t), allocatable, target :: binary(:)
        integer :: image, view, buffer, offset, length

        file_path = ""
        allocate (bytes(0))
        call read_gltf_file(path, json_text, binary, error)
        if (len(error) > 0) return
        call document%parse(json_text, error)
        if (len(error) > 0) return
        content%document => document
        content%root = document%root()
        if (document%kind(content%root) /= JSON_OBJECT) then
            error = "glTF: Dokument ist kein JSON-Objekt"
            return
        end if
        directory = asset_source_directory(path, engine_assets_only)
        image = document%element(document%member(content%root, "images"), number)
        if (image == 0) then
            error = "glTF: kein Bild mit dieser Nummer"
            return
        end if
        uri = document%string(document%member(image, "uri"))
        if (len(uri) > 0) then
            if (index(uri, "data:") == 1) then
                deallocate (bytes)
                if (.not. decode_data_uri(uri, bytes)) error = "glTF: eingebettetes Bild ist kein lesbares Base64"
            else
                file_path = asset_dependency_path(directory, uri, keep_name=.true., engine_assets_only=engine_assets_only)
                if (len(file_path) == 0) error = "glTF: externes Bild nicht lesbar oder außerhalb der Projektwurzel: " // uri
            end if
            return
        end if
        call content%load_buffers(binary, directory, error, engine_assets_only)
        if (len(error) > 0) return
        view = content%view_entry(document%integer_value(document%member(image, "bufferView"), -1))
        if (view == 0) then
            error = "glTF: Bild ohne bufferView"
            return
        end if
        buffer = document%integer_value(document%member(view, "buffer"), -1)
        offset = document%integer_value(document%member(view, "byteOffset"), 0)
        length = document%integer_value(document%member(view, "byteLength"), 0)
        if (buffer < 0 .or. buffer > ubound(content%buffers, 1)) then
            error = "glTF: Puffer des Bilds fehlt"
            return
        end if
        if (.not. associated(content%buffers(buffer)%view)) then
            error = "glTF: Puffer des Bilds fehlt"
            return
        end if
        if (offset < 0 .or. length <= 0) then
            error = "glTF: Lage des Bilds ungültig"
            return
        end if
        if (int(offset, int64) + int(length, int64) > size(content%buffers(buffer)%view, kind=int64)) then
            error = "glTF: Bild reicht über das Ende des Puffers"
            return
        end if
        deallocate (bytes)
        bytes = content%buffers(buffer)%view(offset + 1:offset + length)
    end subroutine read_image_bytes

end module gltf_images
