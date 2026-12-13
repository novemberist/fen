! Unveränderliche PNG-Bytes und Dateistände je Projekt. Nur der Hauptthread besitzt
! diese Beobachtungen. Vorladeaufträge lesen weiterhin ohne Zugriff auf diesen Vorrat.
module material_png
    use, intrinsic :: iso_c_binding, only: c_int, c_int8_t, c_int64_t
    use :: convert_files, only: scoped_open, close_fd, fd_path, file_identity, canonical
    use :: image_sources, only: image_source, supply_snapshot, observing_images
    use :: convert_hashes, only: sha256
    use :: images, only: decoded_image, decode_bytes, decode_plain_file, checked_png, png_dimensions
    implicit none
    private
    public :: observe_png, observed_image, contains_source, clear_png_sources, is_watched

    type :: source
        type(image_source) :: content
        character(:), allocatable :: name, identity, digest, error
        integer :: extent(2) = 0
        logical :: size_only = .false.
        integer(c_int8_t), allocatable :: bytes(:)
        type(source), pointer :: next => null()
    end type
    type(source), pointer, save :: first => null()
    character(:), allocatable, save :: project_root

contains

    ! Ein Verweis im Projekt darf auf eine andere Projektdatei zeigen. Die sichere
    ! Öffnung der aufgelösten Komponenten hält die physische Grenze auch beim Austausch ein.
    function open_image(root, relative) result(fd)
        character(*), intent(in) :: root, relative
        integer(c_int) :: fd
        character(:), allocatable :: base, target
        fd = scoped_open(root,relative,.false.)
        if (fd >= 0) return
        base = canonical(root)
        if (base == '') return
        target = canonical(root//'/'//relative)
        if (index(target,base//'/') /= 1) return
        fd = scoped_open(base,target(len(base)+2:),.false.)
    end function

    logical function is_watched(path)
        character(*), intent(in) :: path
        type(source), pointer :: item
        item => first
        is_watched = .true.
        do while (associated(item))
            if (contains_source(path,item%name) .or. contains_source(path,item%name//'#linear')) return
            item => item%next
        end do
        is_watched = .false.
    end function

    subroutine clear_png_sources()
        type(source), pointer :: old
        do while (associated(first))
            old => first
            first => first%next
            deallocate(old)
        end do
        if (allocated(project_root)) deallocate(project_root)
    end subroutine

    logical function contains_source(path, name)
        character(*), intent(in) :: path, name
        integer :: at, bar
        contains_source = path == name
        if (contains_source) return
        if (index(path,'layers:') == 1) then
            at = 8
        else if (index(path,'pack:') == 1) then
            at = 6
        else
            return
        end if
        do while (at <= len(path))
            bar = index(path(at:),'|') + at - 1
            if (bar < at) bar = len(path)+1
            if (path(at:bar-1) == name) then
                contains_source = .true.
                return
            end if
            at = bar+1
        end do
    end function

    function observed_image(path) result(image)
        character(*), intent(in) :: path
        type(decoded_image) :: image
        type(source), pointer :: item
        item => first
        do while (associated(item))
            if (path == item%name .and. allocated(item%bytes)) then
                image = decode_bytes(path,item%bytes)
                if (allocated(item%content%path)) image%origin%files=[item%content]
                return
            end if
            item => item%next
        end do
        ! Die gewöhnlichen Halter dürfen etwa eine durchscheinende oder größere Datei lesen.
        image = decode_plain_file(path)
    end function

    subroutine observe_png(root, relative, path, expected, force, changed, result, project)
        character(*), intent(in) :: root, relative, path
        character(*), optional, intent(in) :: project
        integer, intent(in) :: expected
        logical, intent(in) :: force
        logical, intent(out) :: changed
        character(:), allocatable, intent(out) :: result
        type(source), pointer :: item
        integer(c_int) :: fd, again
        integer(c_int64_t) :: byte_count
        integer(c_int8_t), allocatable :: bytes(:)
        character(:), allocatable :: identity, digest, error, active_root
        character(80) :: dimensions
        integer :: extent(2), verified_side
        logical :: fresh, verify
        active_root = root
        if (present(project)) active_root = project
        if (allocated(project_root)) then
            if (project_root /= active_root) call clear_png_sources()
        end if
        project_root = active_root
        item => first
        do while (associated(item))
            if (item%name == path) exit
            item => item%next
        end do
        if (.not.associated(item)) then
            allocate(item)
            item%name = path
            item%identity = ''
            item%digest = ''
            item%error = 'ungeprüft'
            item%next => first
            first => item
        end if
        fd = open_image(root, relative)
        identity = file_identity(fd, fresh, byte_count)
        changed = .false.
        verify = identity /= item%identity .or. force .or. fresh .or. (item%size_only .and. all(item%extent == expected))
        if (verify) then
            extent = 0
            digest = ''
            error = 'keine reguläre, lesbare PNG-Datei im Projekt'
            if (identity /= '') then
                ! Eine zweite Sollgröße darf den bestätigten Bestand desselben Stands
                ! weiter prüfen. Entscheidend sind immer die Maße des frisch gelesenen Kopfes.
                verified_side = 0
                if (identity == item%identity .and. allocated(item%bytes)) verified_side = item%extent(1)
                call read_png(fd, byte_count, expected, verified_side, extent, bytes, error)
                if (allocated(bytes)) then
                    digest = sha256(bytes)
                    if (digest /= item%digest) then
                        error = checked_png(path,bytes)
                    else
                        error = item%error
                    end if
                end if
                again = open_image(root, relative)
                if (identity /= file_identity(again, fresh)) then
                    digest = ''
                    identity = ''
                    error = 'Datei während des Lesens geändert'
                end if
                call close_fd(again)
            end if
            changed = digest /= item%digest .or. error /= item%error .or. any(extent /= item%extent) &
                .or. (identity /= item%identity .and. digest == '')
            if (changed) then
                if (allocated(item%bytes)) deallocate(item%bytes)
                if (error == '') call move_alloc(bytes,item%bytes)
                item%size_only = error == 'Maß'
                item%extent = extent
                item%digest = digest
                item%error = error
            end if
            if (changed.and.allocated(item%bytes).and.observing_images()) &
                call supply_snapshot(path,fd,item%bytes,item%content)
            item%identity = identity
        end if
        call close_fd(fd)
        if (item%size_only) then
            result = dimension_error()
        else if (item%error /= '') then
            result = relative//': '//item%error
        else if (any(item%extent /= expected)) then
            result = dimension_error()
        else
            result = item%digest
        end if
    contains
        function dimension_error() result(message)
            character(:), allocatable :: message
            write(dimensions,'(i0,a,i0,a,i0,a,i0)') item%extent(1),'×',item%extent(2),', erwartet ',expected,'×',expected
            message = relative//': '//trim(dimensions)
        end function
    end subroutine

    subroutine read_png(fd, byte_count, expected, verified_side, extent, bytes, error)
        integer, intent(in) :: expected, verified_side
        integer(c_int), intent(in) :: fd
        integer(c_int64_t), intent(in) :: byte_count
        integer, intent(out) :: extent(2)
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        character(:), allocatable, intent(out) :: error
        integer :: unit, status
        integer(c_int8_t) :: head(33)
        extent = 0
        error = 'PNG-Dateilänge außerhalb der Speichergrenze'
        if (byte_count < 45 .or. byte_count > 48*1024*1024) return
        error = 'PNG nicht vollständig lesbar'
        open(newunit=unit,file=fd_path(fd),access='stream',form='unformatted',action='read',status='old',iostat=status)
        if (status /= 0) return
        read(unit,iostat=status) head
        if (status == 0) then
            error = png_dimensions(head,extent)
            if (error == '' .and. any(extent /= expected) .and. any(extent /= verified_side)) error = 'Maß'
            if (error == '') then
                allocate(bytes(byte_count),stat=status)
                if (status == 0) read(unit,pos=1,iostat=status) bytes
                if (status /= 0) then
                    if (allocated(bytes)) deallocate(bytes)
                    error = 'PNG-Datei unvollständig oder zu wenig Speicher'
                end if
            end if
        end if
        close(unit)
    end subroutine
end module
