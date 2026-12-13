! ZIP ohne ZIP64, Verschlüsselung oder Mehrplattenarchive; Mitglieder werden einzeln gelesen.
module convert_zip
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int64_t
    use :: convert_hashes, only: crc32
    use :: convert_inflate, only: inflate
    implicit none
    private
    public :: zip_archive, zip_member, zip_open, zip_open_memory, zip_read, zip_read_packed, safe_member_name
    integer, parameter :: MAX_ENTRIES = 4096
    ! Je Mitglied; die Summe des Verzeichnisses wird nicht geprüft, weil nur wirklich gelesene Mitglieder zählen
    ! (das Entpackbudget der Skriptschicht führt `unpacked` mit).
    integer(c_int64_t), parameter :: MAX_MEMBER = 268435456_c_int64_t
    type :: zip_member
        character(len=:), allocatable :: name
        integer :: method = 0, flags = 0
        integer(c_int64_t) :: offset = 0, packed = 0, unpacked = 0, checksum = 0, data = 0, finish = 0
    end type
    type :: zip_archive
        integer :: unit = 0
        logical :: opened = .false.
        type(zip_member), allocatable :: members(:)
        integer(c_int8_t), allocatable, private :: memory(:)
    contains
        procedure :: close => zip_close
    end type
contains
    pure function le(bytes,pos,n) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: pos,n
        integer(c_int64_t) :: value
        integer :: i
        value=0
        do i=0,n-1
            value=ior(value,shiftl(iand(int(bytes(pos+i),c_int64_t),255_c_int64_t),8*i))
        end do
    end function
    ! Backslashes werden zuerst normalisiert. Absolute, leere und Punkt-Pfadteile sind Fehler.
    function safe_member_name(raw) result(name)
        character(len=*), intent(in) :: raw
        character(len=:), allocatable :: name,part
        integer :: i,start
        name=raw
        if(len(name)==0.or.len(name)>1024) then
            name=''
            return
        end if
        do i=1,len(name)
            if(iachar(name(i:i))==92) name(i:i)='/'
            if(iachar(name(i:i))<32.or.iachar(name(i:i))==127.or.name(i:i)==':') then
                name=''
                return
            end if
        end do
        if(name(1:1)=='/') then
            name=''
            return
        end if
        ! Ein abschließender Schrägstrich bezeichnet ein Verzeichnis; kein Schreibziel.
        if(name(len(name):)=='/') name=name(:len(name)-1)
        if(len(name)==0) return
        start=1
        do i=1,len(name)+1
            if(i<=len(name)) then
                if(name(i:i)/='/') cycle
            end if
            part=name(start:i-1)
            if(part==''.or.part=='.'.or.part=='..') then
                name=''
                return
            end if
            start=i+1
        end do
    end function
    function folded(name) result(lower)
        character(len=*), intent(in) :: name
        character(len=len(name)) :: lower
        integer :: i,n
        lower=name
        do i=1,len(name)
            n=iachar(name(i:i))
            if(n>=65.and.n<=90) lower(i:i)=achar(n+32)
        end do
    end function
    subroutine zip_close(self)
        class(zip_archive), intent(inout) :: self
        integer :: ignored
        if(self%opened.and.self%unit/=0) close(self%unit,iostat=ignored)
        self%unit=0
        if(allocated(self%memory)) deallocate(self%memory)
        self%opened=.false.
        if(allocated(self%members)) deallocate(self%members)
    end subroutine
    ! Ein einziger Leseweg für Dateistream und unveränderliche eigene Speicherkopie.
    subroutine read_at(archive,offset,bytes,io)
        type(zip_archive), intent(in) :: archive
        integer(c_int64_t), intent(in) :: offset
        integer(c_int8_t), intent(out) :: bytes(:)
        integer, intent(out) :: io
        integer(c_int64_t) :: length
        io=1
        if(.not.archive%opened.or.offset<1) return
        if(allocated(archive%memory)) then
            length=size(archive%memory,kind=c_int64_t)
            if(offset>length+1) return
            if(size(bytes,kind=c_int64_t)>length-offset+1) return
            if(size(bytes)>0) bytes=archive%memory(int(offset):int(offset)+size(bytes)-1)
            io=0
        else
            read(archive%unit,pos=offset,iostat=io) bytes
        end if
    end subroutine
    ! status 1: Struktur/I/O; 2: Grenze; 3: Pfad/Kollision; 4: nicht unterstützte ZIP-Fähigkeit.
    subroutine zip_open(path,archive,status,inventory_only,entry_budget)
        character(len=*), intent(in) :: path
        type(zip_archive), intent(inout) :: archive
        integer, intent(out) :: status
        logical, optional, intent(in) :: inventory_only
        integer, optional, intent(in) :: entry_budget
        integer(c_int64_t) :: file_size
        integer :: io
        call archive%close()
        status=1
        open(newunit=archive%unit,file=path,access='stream',form='unformatted',status='old',action='read',iostat=io)
        if(io/=0) return
        archive%opened=.true.;file_size=-1
        inquire(unit=archive%unit,size=file_size,iostat=io)
        if(io/=0) then
            call archive%close();return
        end if
        call zip_index(archive,file_size,status,inventory_only,entry_budget)
    end subroutine
    subroutine zip_open_memory(bytes,archive,status,entry_budget)
        integer(c_int8_t), intent(in) :: bytes(:)
        type(zip_archive), intent(inout) :: archive
        integer, intent(out) :: status
        integer, optional, intent(in) :: entry_budget
        integer :: io,i
        call archive%close()
        status=1
        if(size(bytes,kind=c_int64_t)<22) return
        status=2
        if(size(bytes,kind=c_int64_t)>MAX_MEMBER) return
        allocate(archive%memory(size(bytes)),stat=io)
        if(io/=0) return
        ! Explizite Kopie ohne versteckte zweite Allokation aus einem fremden FFI-Zeiger.
        do i=1,size(bytes)
            archive%memory(i)=bytes(i)
        end do
        archive%opened=.true.
        call zip_index(archive,size(bytes,kind=c_int64_t),status,entry_budget=entry_budget)
    end subroutine
    subroutine zip_index(archive,file_size,status,inventory_only,entry_budget)
        type(zip_archive), intent(inout) :: archive
        integer(c_int64_t), intent(in) :: file_size
        integer, intent(out) :: status
        logical, optional, intent(in) :: inventory_only
        integer, optional, intent(in) :: entry_budget
        logical :: inventory
        integer :: entries_limit
        integer, allocatable :: name_slots(:),order(:),scratch(:)
        integer :: bucket,width,left,middle,right,a,b,k
        integer(c_int64_t) :: name_hash
        integer(c_int8_t), allocatable :: tail(:),names(:),extra(:)
        integer(c_int8_t) :: header(46),local(30),descriptor(16)
        integer(c_int64_t) :: central,central_size,cursor,past,tail_start,mode
        integer :: io,n,eocd,i,j,name_size,extra_size,comment_size,flags,local_name_size,local_extra_size,at,id
        character(len=:), allocatable :: raw,local_raw
        inventory=.false.
        if(present(inventory_only)) inventory=inventory_only
        entries_limit=MAX_ENTRIES
        if(present(entry_budget)) then
            status=2
            if(entry_budget<1.or.entry_budget>65534) goto 900
            entries_limit=entry_budget
        end if
        status=1
        if(file_size<22) goto 900
        allocate(tail(int(min(file_size,65557_c_int64_t))))
        tail_start=file_size-size(tail)+1
        call read_at(archive,tail_start,tail,io)
        if(io/=0) goto 900
        eocd=0
        do i=size(tail)-21,1,-1
            if(le(tail,i,4)/=int(z'06054b50',c_int64_t)) cycle
            if(i+21+le(tail,i+20,2)/=size(tail)) cycle
            eocd=i
            exit
        end do
        if(eocd==0) goto 900
        if(le(tail,eocd+4,2)/=0.or.le(tail,eocd+6,2)/=0) then
            status=4
            goto 900
        end if
        n=int(le(tail,eocd+10,2))
        if(n==65535.or.le(tail,eocd+12,4)==int(z'ffffffff',c_int64_t).or. &
            le(tail,eocd+16,4)==int(z'ffffffff',c_int64_t)) then
            status=4
            goto 900
        end if
        if(le(tail,eocd+8,2)/=n) goto 900
        if(n>entries_limit) then
            status=2
            goto 900
        end if
        central=le(tail,eocd+16,4); central_size=le(tail,eocd+12,4)
        if(central+central_size/=tail_start+eocd-2) goto 900
        allocate(archive%members(n),name_slots(2*n+1),order(n),scratch(n),stat=io)
        if(io/=0) then
            status=2
            goto 900
        end if
        name_slots=0
        cursor=central
        do i=1,n
            if(cursor>central+central_size-46) goto 900
            call read_at(archive,cursor+1,header,io)
            if(io/=0) goto 900
            if(le(header,1,4)/=int(z'02014b50',c_int64_t)) goto 900
            flags=int(le(header,9,2))
            ! Nur Datenbeschreiber, UTF-8 und die beiden deflate-Hinweisbits.
            if(iand(flags,not(2062))/=0.or.le(header,35,2)/=0.or.le(header,7,2)>20) then
                status=4
                goto 900
            end if
            archive%members(i)%flags=flags
            archive%members(i)%method=int(le(header,11,2))
            if(archive%members(i)%method/=0.and.archive%members(i)%method/=8) then
                status=4
                goto 900
            end if
            mode=shiftr(le(header,39,4),16)
            if(iand(mode,int(z'f000',c_int64_t))==int(z'a000',c_int64_t)) then
                status=4
                goto 900
            end if
            archive%members(i)%checksum=le(header,17,4)
            archive%members(i)%packed=le(header,21,4)
            archive%members(i)%unpacked=le(header,25,4)
            archive%members(i)%offset=le(header,43,4)
            if(archive%members(i)%packed==int(z'ffffffff',c_int64_t).or. &
                archive%members(i)%unpacked==int(z'ffffffff',c_int64_t).or. &
                archive%members(i)%offset==int(z'ffffffff',c_int64_t)) then
                status=4
                goto 900
            end if
            if(.not.inventory.and. &
                (archive%members(i)%packed>MAX_MEMBER.or.archive%members(i)%unpacked>MAX_MEMBER)) then
                status=2
                goto 900
            end if
            ! Die Verhältnisgrenze je Mitglied bleibt der Schutz gegen Zip-Bomben; die Gesamtsumme des
            ! Verzeichnisses sagt nichts über den Speicher, weil das Rezept nur einzelne Mitglieder liest.
            if(archive%members(i)%unpacked>max(1_c_int64_t,archive%members(i)%packed)*1024) then
                status=2
                goto 900
            end if
            if(archive%members(i)%method==0) then
                if(archive%members(i)%packed/=archive%members(i)%unpacked) goto 900
            end if
            name_size=int(le(header,29,2)); extra_size=int(le(header,31,2)); comment_size=int(le(header,33,2))
            past=cursor+46+name_size+extra_size+comment_size
            if(past>central+central_size) goto 900
            if(name_size<1.or.name_size>1024) then
                status=3
                goto 900
            end if
            if(allocated(names)) deallocate(names)
            allocate(names(name_size))
            call read_at(archive,cursor+47,names,io)
            if(io/=0) goto 900
            raw=''
            do j=1,name_size
                raw=raw//achar(iand(int(names(j)),255))
            end do
            archive%members(i)%name=safe_member_name(raw)
            if(len(archive%members(i)%name)==0) then
                status=3
                goto 900
            end if
            ! Begrenzter Namensindex statt quadratischem Paarvergleich für große Verzeichnisse.
            local_raw=folded(archive%members(i)%name)
            name_hash=0
            do j=1,len(local_raw)
                name_hash=modulo(name_hash*33+iachar(local_raw(j:j)),2147483647_c_int64_t)
            end do
            bucket=int(modulo(name_hash,int(size(name_slots),c_int64_t)))+1
            do while(name_slots(bucket)/=0)
                if(folded(archive%members(name_slots(bucket))%name)==local_raw) then
                    status=3
                    goto 900
                end if
                bucket=modulo(bucket,size(name_slots))+1
            end do
            name_slots(bucket)=i
            order(i)=i
            if(allocated(extra)) deallocate(extra)
            allocate(extra(extra_size))
            if(extra_size>0) then
                call read_at(archive,cursor+47+name_size,extra,io)
                if(io/=0) goto 900
            end if
            at=1
            do while(at<=extra_size)
                if(at>extra_size-3) goto 900
                id=int(le(extra,at,2)); j=int(le(extra,at+2,2))
                if(j>extra_size-at-3) goto 900
                if(id==1) then
                    status=4
                    goto 900
                end if
                at=at+4+j
            end do
            ! Namen und Grenzen aus lokalem und zentralem Header müssen zusammenpassen.
            if(archive%members(i)%offset>central-30) goto 900
            call read_at(archive,archive%members(i)%offset+1,local,io)
            if(io/=0) goto 900
            if(le(local,1,4)/=int(z'04034b50',c_int64_t)) goto 900
            if(le(local,7,2)/=flags.or.le(local,9,2)/=archive%members(i)%method.or.le(local,5,2)>20) goto 900
            local_name_size=int(le(local,27,2)); local_extra_size=int(le(local,29,2))
            if(local_name_size/=name_size) goto 900
            archive%members(i)%data=archive%members(i)%offset+30+local_name_size+local_extra_size
            archive%members(i)%finish=archive%members(i)%data+archive%members(i)%packed
            if(archive%members(i)%finish>central) goto 900
            call read_at(archive,archive%members(i)%offset+31,names,io)
            if(io/=0) goto 900
            local_raw=''
            do j=1,name_size
                local_raw=local_raw//achar(iand(int(names(j)),255))
            end do
            if(local_raw/=raw) goto 900
            if(.not.btest(flags,3)) then
                if(le(local,15,4)/=archive%members(i)%checksum.or.le(local,19,4)/=archive%members(i)%packed.or. &
                    le(local,23,4)/=archive%members(i)%unpacked) goto 900
            else
                if(archive%members(i)%finish>central-12) goto 900
                descriptor=0
                call read_at(archive,archive%members(i)%finish+1,descriptor(:12),io)
                if(io/=0) goto 900
                at=1
                ! CRC kann selbst den Signaturwert haben: Zuerst den signaturlosen Fall prüfen.
                if(le(descriptor,1,4)/=archive%members(i)%checksum.or. &
                    le(descriptor,5,4)/=archive%members(i)%packed.or. &
                    le(descriptor,9,4)/=archive%members(i)%unpacked) then
                    if(le(descriptor,1,4)/=int(z'08074b50',c_int64_t)) goto 900
                    if(archive%members(i)%finish>central-16) goto 900
                    call read_at(archive,archive%members(i)%finish+13,descriptor(13:16),io)
                    if(io/=0) goto 900
                    at=5
                end if
                if(le(descriptor,at,4)/=archive%members(i)%checksum.or. &
                    le(descriptor,at+4,4)/=archive%members(i)%packed.or. &
                    le(descriptor,at+8,4)/=archive%members(i)%unpacked) goto 900
                archive%members(i)%finish=archive%members(i)%finish+at+11
            end if
            cursor=past
        end do
        if(cursor/=central+central_size) goto 900
        ! Stabile iterative Sortierung der Bereiche; danach reicht der Nachbarvergleich.
        width=1
        do while(width<n)
            do left=1,n,2*width
                middle=min(left+width,n+1); right=min(left+2*width,n+1)
                a=left; b=middle
                do k=left,right-1
                    if(a>=middle) then
                        scratch(k)=order(b); b=b+1
                    else if(b>=right) then
                        scratch(k)=order(a); a=a+1
                    else if(archive%members(order(a))%offset<=archive%members(order(b))%offset) then
                        scratch(k)=order(a); a=a+1
                    else
                        scratch(k)=order(b); b=b+1
                    end if
                end do
            end do
            order=scratch
            width=2*width
        end do
        do i=2,n
            if(archive%members(order(i))%offset<archive%members(order(i-1))%finish) goto 900
        end do
        status=0
        return
900     call archive%close()
    end subroutine
    ! Lesen aus dem bereits geöffneten Deskriptor; keine erneute Pfadauflösung zwischen Index und Nutzlast.
    subroutine zip_read(archive,index,out,status)
        type(zip_archive), intent(in) :: archive
        integer, intent(in) :: index
        integer(c_int8_t), intent(out) :: out(:)
        integer, intent(out) :: status
        integer(c_int8_t), allocatable :: packed(:)
        integer :: io
        status=1
        if(.not.archive%opened) return
        if(index<1.or.index>size(archive%members)) return
        ! Der Inventarmodus erlaubt keine größeren Entpackpuffer.
        if(archive%members(index)%packed>MAX_MEMBER.or.archive%members(index)%unpacked>MAX_MEMBER) then
            status=2
            return
        end if
        if(size(out,kind=c_int64_t)/=archive%members(index)%unpacked) then
            status=2
            return
        end if
        if(archive%members(index)%method==0) then
            if(archive%members(index)%packed/=size(out,kind=c_int64_t)) return
            if(size(out)>0) call read_at(archive,archive%members(index)%data+1,out,io)
            if(size(out)==0) io=0
            if(io/=0) return
        else
            allocate(packed(int(archive%members(index)%packed)),stat=io)
            if(io/=0) then
                status=2
                return
            end if
            call read_at(archive,archive%members(index)%data+1,packed,io)
            if(io/=0) return
            call inflate(packed,out,.false.,status)
            if(status/=0) return
        end if
        status=3
        if(crc32(out)/=archive%members(index)%checksum) return
        status=0
    end subroutine
    ! Liest die gepackten Bytes eines Mitglieds, ohne sie zu entpacken: für das Laden im Hintergrund, wo der
    ! Hauptthread nur die Datei liest und ein anderer Thread entpackt. out muss genau die gepackte Größe haben;
    ! Methode und Prüfsumme nennt der Aufrufer über zip_member. status 0 Erfolg, 1 Struktur/I-O, 2 Grenze.
    subroutine zip_read_packed(archive,index,out,status)
        type(zip_archive), intent(in) :: archive
        integer, intent(in) :: index
        integer(c_int8_t), intent(out) :: out(:)
        integer, intent(out) :: status
        integer :: io
        status=1
        if(.not.archive%opened) return
        if(index<1.or.index>size(archive%members)) return
        if(archive%members(index)%packed>MAX_MEMBER) then
            status=2
            return
        end if
        if(size(out,kind=c_int64_t)/=archive%members(index)%packed) then
            status=2
            return
        end if
        if(size(out)>0) call read_at(archive,archive%members(index)%data+1,out,io)
        if(size(out)==0) io=0
        if(io/=0) return
        status=0
    end subroutine
end module convert_zip
