! Dateistand und unveränderliche Bytes für einen Bau oder eine Neuladerunde.
! Außerhalb dieser Spanne bleiben beim Verwender nur Pfad, Dateistempel und Inhalt.
module image_sources
    use, intrinsic :: iso_c_binding
    use :: convert_files, only: posix_open, O_CLOEXEC, O_DIRECTORY, O_RDONLY, close_fd
    use :: project, only: find_dependency_path, workspace_directory
    use :: string_map_module, only: string_map
    implicit none
    private
    public :: image_hash, watch_source, supply_snapshot
    public :: image_source, image_content, source_list, compared_source, snapshot, source_name
    public :: observing_images, image_development, begin_images, end_images, image_round
    public :: read_snapshot, image_bytes
    logical, save :: image_development=.false.
    type :: image_content
        integer(c_int64_t) :: hash=0, length=-1
    end type
    type :: image_source
        character(:), allocatable :: path
        type(image_content) :: content
        integer(c_int64_t) :: stamp(7)=-1
    end type
    type :: source_list
        type(image_source), allocatable :: files(:)
    end type
    type :: image_bytes
        type(image_source) :: source
        integer(c_int8_t), allocatable :: data(:)
    end type
    type(image_bytes), allocatable, target, save :: entries(:)
    type(string_map), save :: by_path
    integer, save :: count=0, depth=0
    logical, save :: image_round=.false.
    integer(c_int), parameter :: O_PATH=int(o'10000000',c_int), AT_FDCWD=-100
    integer(c_int), save :: stamp_dir=-1
    character(:), allocatable :: stamp_directory
    interface
        integer(c_int) function path_stat(directory,name,fields,flags) bind(C,name='fstatat')
            import
            integer(c_int), value :: directory, flags
            character(c_char), intent(in) :: name(*)
            integer(c_int64_t), intent(out) :: fields(18)
        end function
        integer(c_int) function fd_stat(fd,fields) bind(C,name='fstat')
            import
            integer(c_int), value :: fd
            integer(c_int64_t), intent(out) :: fields(18)
        end function
        integer(c_long) function image_read(fd,bytes,n,offset) bind(C,name='pread')
            import
            integer(c_int), value :: fd
            integer(c_int8_t), intent(out) :: bytes(*)
            integer(c_size_t), value :: n
            integer(c_long), value :: offset
        end function
        integer(c_int64_t) function system_time(address) bind(C,name='time')
            import
            type(c_ptr), value :: address
        end function
    end interface
contains
    function image_hash(bytes) result(hash)
        use, intrinsic :: iso_fortran_env, only: int32,int64
        integer(c_int8_t), intent(in), target, contiguous :: bytes(:)
        integer(int64) :: hash
        integer(int64), parameter :: PRIME = 16777619_int64, MASK = 4294967295_int64, BASIS = 2166136261_int64
        integer(int32), pointer :: words(:)
        integer(int32), allocatable, target :: aligned(:)
        integer(int64) :: lane(8), high, low
        integer :: i, n

        n = size(bytes) / 4
        lane = BASIS
        if (n > 0) then
            if (mod(transfer(c_loc(bytes), 0_c_intptr_t), 4_c_intptr_t) == 0) then
                call c_f_pointer(c_loc(bytes), words, [n])
            else
                aligned = transfer(bytes(:4 * n), 0_int32, n)
                words => aligned
            end if
            do i = 1, n - 7, 8
                lane = iand(ieor(lane, iand(int(words(i:i + 7), int64), MASK)) * PRIME, MASK)
                lane = ieor(lane, shiftr(lane, 15))
            end do
            do i = n - mod(n, 8) + 1, n
                lane(1) = iand(ieor(lane(1), iand(int(words(i), int64), MASK)) * PRIME, MASK)
                lane(1) = ieor(lane(1), shiftr(lane(1), 15))
            end do
        end if
        do i = 4 * n + 1, size(bytes)
            lane(2) = iand(ieor(lane(2), iand(int(bytes(i), int64), 255_int64)) * PRIME, MASK)
            lane(2) = ieor(lane(2), shiftr(lane(2), 15))
        end do
        high = BASIS
        low = BASIS
        do i = 1, 4
            high = iand(ieor(high, lane(i)) * PRIME, MASK)
            high = ieor(high, shiftr(high, 15))
            low = iand(ieor(low, lane(i + 4)) * PRIME, MASK)
            low = ieor(low, shiftr(low, 15))
        end do
        hash=ior(shiftl(high,32),low)
    end function

    logical function observing_images()
        observing_images=image_development
        if(observing_images) observing_images=workspace_directory()==''
    end function

    function source_stamp(path) result(stamp)
        character(*), intent(in) :: path
        integer(c_int64_t) :: stamp(7), fields(18)
        integer :: slash, status
        stamp=-1
        slash=index(path,'/',back=.true.)
        if(depth>0.and.slash>0) then
            if(allocated(stamp_directory)) then
                if(stamp_directory/=path(:slash).or.len(stamp_directory)/=slash) then
                    call close_fd(stamp_dir)
                    deallocate(stamp_directory)
                end if
            end if
            if(.not.allocated(stamp_directory)) then
                stamp_directory=path(:slash)
                stamp_dir=posix_open(stamp_directory//c_null_char,O_PATH+O_DIRECTORY+O_CLOEXEC,0_c_int)
            end if
            if(stamp_dir<0) return
            status=path_stat(stamp_dir,path(slash+1:)//c_null_char,fields,0_c_int)
        else
            status=path_stat(AT_FDCWD,path//c_null_char,fields,0_c_int)
        end if
        if(status/=0) return
        if(iand(fields(4),61440_c_int64_t)/=32768) return
        stamp=fields([1,2,7,12,13,14,15])
    end function

    ! Dieselbe physische Wurzel gilt vor und nach dem Auflösen eines Verweises.
    ! Hauptprogramm und Vorladethread (worker_image) rufen das gleichzeitig: hier keine Funktion mit deferred-length
    ! character als Ergebnis, deren Länge gfortran statisch je Aufrufstelle hält (find_dependency_path in project.f90).
    subroutine read_snapshot(path,item)
        character(*), intent(in) :: path
        type(image_bytes), intent(out) :: item
        character(:), allocatable :: target
        character(32) :: descriptor
        integer(c_int64_t) :: fields(18), after(18), n, got, offset
        integer :: fd, held, status, attempt, slash
        item%source%path=path
        slash=index(path,'/',back=.true.)
        if(slash==len(path)) return
        do attempt=1,2
            ! Erst den Inode binden, ohne ein Gerät oder FIFO zum Lesen zu öffnen. Die Pfadprüfung
            ! benutzt das Ziel dieses Deskriptors; der Lesedeskriptor öffnet denselben Inode.
            held=posix_open(path//c_null_char,O_PATH+O_CLOEXEC,0_c_int)
            if(held<0) return
            write(descriptor,'(a,i0)') '/proc/self/fd/',held
            call find_dependency_path(path(:slash),'./'//path(slash+1:),target,descriptor=trim(descriptor))
            fd=-1
            status=fd_stat(held,fields)
            if(status==0.and.target/='') then
                if(iand(fields(4),61440_c_int64_t)==32768) fd=posix_open(trim(descriptor)//c_null_char,O_RDONLY+O_CLOEXEC,0_c_int)
            end if
            call close_fd(held)
            if(fd<0) return
            if(status==0) then
                item%source%stamp=fields([1,2,7,12,13,14,15])
                n=fields(7)
                if(n<=0.or.n>512_c_int64_t*1024*1024) status=1
            end if
            if(status==0) allocate(item%data(n),stat=status)
            if(status==0) then
                offset=0
                do while(offset<n)
                    got=image_read(fd,item%data(offset+1:),n-offset,offset)
                    if(got<=0) exit
                    offset=offset+got
                end do
                status=fd_stat(fd,after)
                if(status==0) then
                    if(any(after([1,2,7,12,13,14,15])/=item%source%stamp) .or. offset/=n) status=1
                end if
            end if
            call close_fd(fd)
            if(status==0) then
                item%source%content=image_content(image_hash(item%data),n)
                return
            end if
            if(.not.allocated(item%data)) return
            deallocate(item%data)
        end do
    end subroutine

    subroutine begin_images(round)
        logical, optional, intent(in) :: round
        depth=depth+1
        if(present(round)) image_round=round
    end subroutine

    subroutine end_images()
        depth=max(depth-1,0)
        if(depth/=0) return
        call close_fd(stamp_dir)
        stamp_dir=-1
        if(allocated(stamp_directory)) deallocate(stamp_directory)
        if(allocated(entries)) deallocate(entries)
        by_path=string_map()
        count=0
        image_round=.false.
    end subroutine

    function entry_for(path,existing) result(item)
        character(*), intent(in) :: path
        logical, intent(out) :: existing
        type(image_bytes), pointer :: item
        type(image_bytes), allocatable :: larger(:)
        integer :: slot,i
        existing=by_path%find(path,slot)
        if(.not.existing) then
            if(.not.allocated(entries)) allocate(entries(16))
            if(count==size(entries)) then
                allocate(larger(2*count))
                do i=1,count
                    larger(i)%source=entries(i)%source
                    call move_alloc(entries(i)%data,larger(i)%data)
                end do
                call move_alloc(larger,entries)
            end if
            count=count+1
            slot=count
            call by_path%set(path,slot)
        end if
        item=>entries(slot)
    end function

    ! Der Kanalprüfer hat diese Bytes am sicheren Deskriptor bereits bestätigt.
    ! Eine früher in derselben Runde festgehaltene Fassung bleibt maßgeblich.
    subroutine supply_snapshot(path,fd,bytes,source)
        character(*), intent(in) :: path
        integer(c_int), intent(in) :: fd
        integer(c_int8_t), contiguous, target, intent(in) :: bytes(:)
        type(image_source), intent(out) :: source
        type(image_bytes), pointer :: item
        integer(c_int64_t) :: fields(18)
        logical :: existing
        source%path=path
        if(fd_stat(fd,fields)/=0) return
        source%stamp=fields([1,2,7,12,13,14,15])
        source%content=image_content(image_hash(bytes),size(bytes,kind=c_int64_t))
        if(depth==0) return
        item=>entry_for(path,existing)
        if(existing) then
            if(item%source%content%hash/=source%content%hash.or.item%source%content%length/=source%content%length) return
        end if
        item%source=source
        if(.not.allocated(item%data)) item%data=bytes
    end subroutine

    function snapshot(path,prior,need_bytes) result(item)
        character(*), intent(in) :: path
        type(image_source), optional, intent(in) :: prior
        logical, optional, intent(in) :: need_bytes
        type(image_bytes), pointer :: item
        logical :: read_it,existing
        item=>entry_for(path,existing)
        if(existing) then
            if(.not.present(need_bytes)) return
            if(.not.need_bytes.or.allocated(item%data).or.item%source%content%length<0) return
        else if(present(prior)) then
            read_it=any(source_stamp(path)/=prior%stamp)
            if(.not.read_it.and.prior%stamp(3)>=0) &
                read_it=max(prior%stamp(4),prior%stamp(6))>=system_time(c_null_ptr)-2
            if(.not.read_it) then
                item%source=prior
                return
            end if
        end if
        call read_snapshot(path,item)
    end function

    logical function compared_source(prior,keep_missing)
        logical, optional, intent(in) :: keep_missing
        type(image_source), intent(in) :: prior
        type(image_bytes), pointer :: item
        item=>snapshot(prior%path,prior)
        compared_source=item%source%content%hash/=prior%content%hash.or.item%source%content%length/=prior%content%length
        ! Ein fertig vorgelesenes Bild gehört dem Erstlader auch nach dem Entfernen der Datei.
        if(present(keep_missing)) then
            if(keep_missing.and.item%source%stamp(3)<0) compared_source=.false.
        end if
    end function

    logical function watch_source(observed) result(changed)
        type(image_source), intent(inout) :: observed
        type(image_bytes), pointer :: bytes
        integer(c_int64_t) :: stamp(7)
        changed=.false.
        stamp=source_stamp(observed%path)
        if(all(stamp==observed%stamp)) then
            if(stamp(3)<0.or.max(stamp(4),stamp(6))<system_time(c_null_ptr)-2) return
        end if
        bytes=>snapshot(observed%path,observed)
        changed=bytes%source%content%hash/=observed%content%hash.or.bytes%source%content%length/=observed%content%length
        observed=bytes%source
    end function

    function source_name(path) result(key)
        character(*), intent(in) :: path
        character(:), allocatable :: key
        character(48) :: text
        type(image_bytes), pointer :: item
        key=path
        if(.not.observing_images().or.index(path,'recipe:')==1.or.path=='') return
        item=>snapshot(path)
        write(text,'(z16.16,a,i0)') item%source%content%hash,':',item%source%content%length
        key=path//'#'//trim(text)
    end function
end module
