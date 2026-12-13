! Linux-Dateizugriff ohne Shell. Unterhalb der gewählten Wurzel werden keine Symlinks verfolgt.
module convert_files
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long, c_null_char, c_ptr, c_associated, c_int8_t, c_size_t, &
        c_int64_t, c_loc, c_f_pointer, c_null_ptr
    use :: convert_zip, only: safe_member_name
    implicit none
    private
    public :: scoped_open, close_fd, make_output_root, fd_path, output_separate, canonical
    public :: posix_open, posix_openat, posix_close, O_RDONLY, O_DIRECTORY, O_NOFOLLOW, O_CLOEXEC
    public :: write_all, same_content, file_identity
    public :: posix_rename, posix_unlink, posix_fsync, posix_getpid
    integer(c_int), parameter :: O_RDONLY=0, O_WRONLY=1, O_CREAT=64, O_EXCL=128
    integer(c_int), parameter :: O_DIRECTORY=65536, O_NOFOLLOW=131072, O_CLOEXEC=524288
    integer(c_int), parameter :: EINTR=4
    ! Eine Dateiidentität gilt erst, wenn mtime und ctime so alt sind, dass eine weitere Änderung im selben Takt
    ! der groben Kernuhr (Millisekunden) ausgeschlossen ist; jüngere Dateien werden stattdessen gehasht.
    integer(c_int64_t), parameter :: IDENTITY_SETTLE_SECONDS=2
    interface
        function posix_write(fd,buffer,count) bind(C,name='write') result(written)
            import :: c_int,c_ptr,c_size_t,c_long
            integer(c_int), value, intent(in) :: fd
            type(c_ptr), value, intent(in) :: buffer
            integer(c_size_t), value, intent(in) :: count
            integer(c_long) :: written
        end function
        function posix_pread(fd,buffer,count,offset) bind(C,name='pread') result(read_count)
            import :: c_int,c_int8_t,c_size_t,c_long
            integer(c_int), value, intent(in) :: fd
            integer(c_int8_t), intent(out) :: buffer(*)
            integer(c_size_t), value, intent(in) :: count
            integer(c_long), value, intent(in) :: offset
            integer(c_long) :: read_count
        end function
        ! glibc Linux x86-64: struct stat als 18 Achtbytewörter (dev, ino, nlink, mode|uid, gid, rdev, size,
        ! blksize, blocks, atime s/ns, mtime s/ns, ctime s/ns, Reserve).
        function posix_fstat(fd,fields) bind(C,name='fstat') result(status)
            import :: c_int,c_int64_t
            integer(c_int), value, intent(in) :: fd
            integer(c_int64_t), intent(out) :: fields(18)
            integer(c_int) :: status
        end function
        function posix_time(address) bind(C,name='time') result(seconds)
            import :: c_ptr,c_int64_t
            type(c_ptr), value, intent(in) :: address
            integer(c_int64_t) :: seconds
        end function
        function errno_location() bind(C,name='__errno_location') result(address)
            import :: c_ptr
            type(c_ptr) :: address
        end function
        function posix_read(fd,buffer,count) bind(C,name='read') result(read_count)
            import :: c_int,c_int8_t,c_size_t,c_long
            integer(c_int), value, intent(in) :: fd
            integer(c_size_t), value, intent(in) :: count
            integer(c_int8_t), intent(out) :: buffer(*)
            integer(c_long) :: read_count
        end function
        function posix_realpath(path,buffer) bind(C,name='realpath') result(address)
            import :: c_char,c_ptr
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(out) :: buffer(*)
            type(c_ptr) :: address
        end function
        function posix_open(path,flags,mode) bind(C,name='open') result(fd)
            import :: c_char,c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value, intent(in) :: flags,mode
            integer(c_int) :: fd
        end function
        function posix_openat(parent,path,flags,mode) bind(C,name='openat') result(fd)
            import :: c_char,c_int
            integer(c_int), value, intent(in) :: parent,flags,mode
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: fd
        end function
        function posix_mkdirat(parent,path,mode) bind(C,name='mkdirat') result(status)
            import :: c_char,c_int
            integer(c_int), value, intent(in) :: parent,mode
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function
        function posix_close(fd) bind(C,name='close') result(status)
            import :: c_int
            integer(c_int), value, intent(in) :: fd
            integer(c_int) :: status
        end function
        function posix_seek(fd,offset,whence) bind(C,name='lseek') result(position)
            import :: c_int,c_long
            integer(c_int), value, intent(in) :: fd,whence
            integer(c_long), value, intent(in) :: offset
            integer(c_long) :: position
        end function
        function posix_rename(old_path,new_path) bind(C,name='rename') result(status)
            import :: c_char,c_int
            character(kind=c_char), intent(in) :: old_path(*),new_path(*)
            integer(c_int) :: status
        end function
        function posix_unlink(path) bind(C,name='unlink') result(status)
            import :: c_char,c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function
        function posix_fsync(fd) bind(C,name='fsync') result(status)
            import :: c_int
            integer(c_int), value, intent(in) :: fd
            integer(c_int) :: status
        end function
        function posix_getpid() bind(C,name='getpid') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function
    end interface
contains
    ! Schreibt count Bytes in einem write(2)-Aufruf je Gigabyte, mit Wiederholung nach EINTR und Teilschreiben.
    function write_all(fd,address,count) result(ok)
        integer(c_int), intent(in) :: fd
        type(c_ptr), intent(in) :: address
        integer(c_int64_t), intent(in) :: count
        logical :: ok
        integer(c_int8_t), pointer :: bytes(:)
        integer(c_int), pointer :: errno_value
        integer(c_int64_t) :: done
        integer(c_long) :: written
        ok=.false.
        if(count<0) return
        ok=.true.
        if(count==0) return
        call c_f_pointer(address,bytes,[count])
        done=0
        do while(done<count)
            written=posix_write(fd,c_loc(bytes(done+1)),int(min(count-done,1073741824_c_int64_t),c_size_t))
            if(written<0) then
                call c_f_pointer(errno_location(),errno_value)
                if(errno_value==EINTR) cycle
            end if
            if(written<=0) then
                ok=.false.
                return
            end if
            done=done+written
        end do
    end function
    ! Vergleicht eine geöffnete Datei mit den erwarteten Bytes: gleiche Größe und gleicher Inhalt, in Stücken gelesen.
    function same_content(fd,address,count) result(same)
        integer(c_int), intent(in) :: fd
        type(c_ptr), intent(in) :: address
        integer(c_int64_t), intent(in) :: count
        logical :: same
        integer(c_int8_t), pointer :: bytes(:)
        integer(c_int8_t) :: block(65536)
        integer(c_int64_t) :: fields(18),offset
        integer(c_long) :: got
        integer :: take,filled,i
        same=.false.
        if(count<0) return
        if(posix_fstat(fd,fields)/=0) return
        if(fields(7)/=count) return
        call c_f_pointer(address,bytes,[max(count,1_c_int64_t)])
        offset=0
        do while(offset<count)
            take=int(min(65536_c_int64_t,count-offset))
            filled=0
            do while(filled<take)
                got=posix_pread(fd,block(filled+1:),int(take-filled,c_size_t),int(offset+filled,c_long))
                if(got<=0) return
                filled=filled+int(got)
            end do
            do i=1,take
                if(block(i)/=bytes(offset+i)) return
            end do
            offset=offset+take
        end do
        same=.true.
    end function
    ! Identität einer geöffneten gewöhnlichen Datei als Text Gerät:Inode:Größe:mtime:ctime (Nanosekunden); leer, wenn
    ! fstat scheitert oder die Datei keine gewöhnliche ist. Ohne fresh fallen auch frische Stempel weg.
    ! Mit fresh erhält der Aufrufer den Stempel zum Vergleich vor/nach dem Lesen und prüft frische Inhalte selbst.
    function file_identity(fd, fresh, byte_count) result(identity)
        integer(c_int), intent(in) :: fd
        character(len=:), allocatable :: identity
        integer(c_int64_t) :: fields(18),now,newest,mode
        character(len=160) :: text
        logical, optional, intent(out) :: fresh
        integer(c_int64_t), optional, intent(out) :: byte_count
        identity=''
        if (present(fresh)) fresh=.true.
        if (present(byte_count)) byte_count=-1
        if(posix_fstat(fd,fields)/=0) return
        mode=iand(fields(4),4294967295_c_int64_t)
        if(iand(mode,61440_c_int64_t)/=32768_c_int64_t) return ! S_IFMT, S_IFREG
        now=posix_time(c_null_ptr)
        newest=max(fields(12),fields(14))
        if (present(byte_count)) byte_count=fields(7)
        if (present(fresh)) then
            fresh=now<0.or.newest>now-IDENTITY_SETTLE_SECONDS
        else if(now<0.or.newest>now-IDENTITY_SETTLE_SECONDS) then
            return
        end if
        write(text,'(i0,":",i0,":",i0,":",i0,".",i9.9,":",i0,".",i9.9)') fields(1),fields(2),fields(7), &
            fields(12),fields(13),fields(14),fields(15)
        identity=trim(text)
    end function
    function canonical(path) result(resolved)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: resolved
        character(kind=c_char) :: buffer(4096)
        type(c_ptr) :: address
        integer :: i
        resolved=''
        if(len(path)>4095.or.index(path,achar(0))/=0) return
        address=posix_realpath(path//c_null_char,buffer)
        if(.not.c_associated(address)) return
        do i=1,size(buffer)
            if(buffer(i)==c_null_char) exit
            resolved=resolved//buffer(i)
        end do
    end function
    function output_separate(source,target) result(ok)
        character(len=*), intent(in) :: source,target
        logical :: ok
        character(len=:), allocatable :: root,cursor,suffix,resolved
        integer :: split
        ok=.false.
        root=canonical(source)
        if(len(root)==0.or.len(target)==0) return
        cursor=target; suffix=''
        do
            resolved=canonical(cursor)
            if(len(resolved)>0) exit
            if(cursor=='.') return
            split=index(cursor,'/',back=.true.)
            if(split==0) then
                suffix='/'//cursor//suffix
                cursor='.'
            else
                suffix=cursor(split:)//suffix
                cursor=cursor(:max(1,split-1))
            end if
            if(cursor=='/') then
                resolved='/'
                exit
            end if
        end do
        if(resolved=='/') resolved=''
        resolved=resolved//suffix
        if(root=='/') return
        ok=.true.
        if(resolved==root) ok=.false.
        if(len(resolved)>len(root)) then
            if(resolved(:len(root)+1)==root//'/') ok=.false.
        end if
    end function
    subroutine close_fd(fd)
        integer(c_int), intent(in) :: fd
        integer(c_int) :: ignored
        if(fd>=0) ignored=posix_close(fd)
    end subroutine
    function fd_path(fd) result(path)
        integer(c_int), intent(in) :: fd
        character(len=:), allocatable :: path
        character(len=32) :: number
        write(number,'(i0)') fd
        path='/proc/self/fd/'//trim(number)
    end function
    function scoped_open(root,relative,writing) result(fd)
        character(len=*), intent(in) :: root,relative
        logical, intent(in) :: writing
        integer(c_int) :: fd,parent,next,ignored
        integer(c_int8_t) :: probe(1)
        integer(c_long) :: read_count
        integer :: start,i
        character(len=:), allocatable :: name,part
        fd=-1
        name=safe_member_name(relative)
        if(name/=relative.or.len(name)==0.or.len(root)==0.or.index(root,achar(0))/=0) return
        parent=posix_open(root//c_null_char,O_RDONLY+O_DIRECTORY+O_CLOEXEC,0_c_int)
        if(parent<0) return
        start=1
        do i=1,len(name)+1
            if(i<=len(name)) then
                if(name(i:i)/='/') cycle
            end if
            part=name(start:i-1)
            if(i>len(name)) then
                if(writing) then
                    fd=posix_openat(parent,part//c_null_char,O_WRONLY+O_CREAT+O_EXCL+O_NOFOLLOW+O_CLOEXEC,384_c_int)
                else
                    fd=posix_openat(parent,part//c_null_char,O_RDONLY+O_NOFOLLOW+O_CLOEXEC+2048_c_int,0_c_int)
                    if(fd>=0) then
                        ! Ein Einbyte-Leseversuch weist Verzeichnisse ab; NONBLOCK schützt vor FIFOs.
                        read_count=posix_read(fd,probe,1_c_size_t)
                        if(read_count<0) then
                            call close_fd(fd)
                            fd=-1
                        else if(posix_seek(fd,0_c_long,2_c_int)<0) then
                            call close_fd(fd)
                            fd=-1
                        end if
                    end if
                end if
                exit
            end if
            if(writing) ignored=posix_mkdirat(parent,part//c_null_char,448_c_int)
            next=posix_openat(parent,part//c_null_char,O_RDONLY+O_DIRECTORY+O_NOFOLLOW+O_CLOEXEC,0_c_int)
            call close_fd(parent)
            parent=next
            if(parent<0) return
            start=i+1
        end do
        call close_fd(parent)
    end function
    ! Ohne reuse muss das letzte Verzeichnis neu sein; reuse prüft auch dieses mit O_NOFOLLOW.
    function make_output_root(path,reuse) result(ok)
        character(len=*), intent(in) :: path
        logical, optional, intent(in) :: reuse
        logical :: ok
        integer(c_int) :: parent,next,status
        integer :: start,i
        character(len=:), allocatable :: name,part
        ok=.false.
        if(len(path)==0.or.index(path,achar(0))/=0) return
        name=path
        start=1
        if(name(1:1)=='/') then
            parent=posix_open('/'//c_null_char,O_RDONLY+O_DIRECTORY+O_CLOEXEC,0_c_int)
            start=2
            name=safe_member_name(path(2:))
            if(name/=path(2:)) then
                call close_fd(parent)
                return
            end if
            name='/'//name
        else
            name=safe_member_name(path)
            if(name/=path) return
            parent=posix_open('.'//c_null_char,O_RDONLY+O_DIRECTORY+O_CLOEXEC,0_c_int)
        end if
        if(parent<0) return
        do i=start,len(name)+1
            if(i<=len(name)) then
                if(name(i:i)/='/') cycle
            end if
            part=name(start:i-1)
            status=posix_mkdirat(parent,part//c_null_char,448_c_int)
            if(i>len(name)) then
                ok=status==0
                if(present(reuse)) then
                    if(reuse) then
                        next=posix_openat(parent,part//c_null_char, &
                            O_RDONLY+O_DIRECTORY+O_NOFOLLOW+O_CLOEXEC,0_c_int)
                        ok=next>=0
                        call close_fd(next)
                    end if
                end if
                exit
            end if
            next=posix_openat(parent,part//c_null_char,O_RDONLY+O_DIRECTORY+O_NOFOLLOW+O_CLOEXEC,0_c_int)
            call close_fd(parent)
            parent=next
            if(parent<0) return
            start=i+1
        end do
        call close_fd(parent)
    end function
end module convert_files
