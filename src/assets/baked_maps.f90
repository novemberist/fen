! Allgemeine PNG-/FMIP-Kartensätze mit geprüftem JSON-Manifest; ohne GPU und Rezeptabhängigkeit.
module baked_maps
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: images, only: write_png, decode_file, decoded_image
    use :: mip_format, only: mip_layout,mip_header,mip_payload,MIP_MAX_PAYLOAD,MIP_MAX_HEADER
    use :: json, only: json_document, JSON_OBJECT, JSON_ARRAY
    implicit none
    private
    public :: baked_map, baked_set, write_baked_set, read_baked_set, baked_path, byte_hash, text_hash, json_quote, baked_link
    public :: baked_diagnostic, begin_baked_read
    integer, parameter :: MAX_BAKED_MAPS=32, MAX_BAKED_SIDE=4096 ! Ablehnung bei mehr Karten oder größeren Achsen.
    type :: baked_map
        character(len=:), allocatable :: role,format
        integer(c_int8_t), allocatable :: pixels(:,:,:)
        integer(c_int8_t), allocatable :: file_bytes(:)
    end type
    type :: baked_set
        character(len=:), allocatable :: kind,source,algorithm,metadata
        integer :: width=0,height=0,columns=1,rows=1
        type(baked_map), allocatable :: maps(:)
    end type
    ! Nur auf ausdrückliche Nachfrage ausgeben; gewöhnliche Cachemisses bleiben still.
    type :: baked_diagnostic
        character(len=:), allocatable :: path,expected_key,read_key,reason,image_path
        integer(int64) :: manifest_bytes=-1,image_bytes=-1
        integer :: png_bit_depth=-1,png_color_type=-1
    contains
        procedure :: report => report_baked_diagnostic
    end type
contains
    subroutine begin_baked_read(details,path,expected)
        type(baked_diagnostic), intent(out) :: details
        character(len=*), intent(in) :: path
        character(len=*), optional, intent(in) :: expected
        details%path=path
        details%expected_key='(kein Schlüsselvergleich verlangt)'
        if(present(expected)) details%expected_key=expected
        details%read_key='(noch nicht gelesen)'
        details%reason='Lesen noch nicht begonnen'
        details%image_path='(noch keine Karte)'
    end subroutine

    subroutine report_baked_diagnostic(self)
        class(baked_diagnostic), intent(in) :: self
        character(len=4096) :: directory
        integer :: status
        call getcwd(directory,status)
        if(status==0) print '(2a)', 'Arbeitsverzeichnis: ',trim(directory)
        if(allocated(self%path)) print '(2a)', 'Satzpfad: ',self%path
        if(allocated(self%expected_key)) print '(2a)', 'Erwarteter Schlüssel: ',self%expected_key
        if(allocated(self%read_key)) print '(2a)', 'Gelesener Schlüssel: ',self%read_key
        print '(a,i0)', 'Dateigröße Manifest (Bytes, -1 unbekannt): ',self%manifest_bytes
        if(allocated(self%image_path)) print '(2a)', 'Kartenpfad: ',self%image_path
        print '(a,i0)', 'Dateigröße Karte (Bytes, -1 unbekannt): ',self%image_bytes
        print '(a,i0,a,i0)', 'PNG-Bittiefe: ',self%png_bit_depth,', Farbtyp (6=RGBA): ',self%png_color_type
        if(allocated(self%reason)) print '(2a)', 'Grund des Lesefehlers: ',self%reason
    end subroutine

    ! Relative Pfade im Projekt, keine Punktteile, Shellzeichen oder symbolischen Verweise.
    ! Auch das letzte Ziel wird geprüft; Verzeichnisse werden erst beim ausdrücklichen Schreiben angelegt.
    function baked_path(path) result(ok)
        character(len=*), intent(in) :: path
        logical :: ok
        integer :: i,start,n
        ok=.false.
        n=len_trim(path)
        if(n<1.or.n>220) return
        start=1
        do i=1,n
            if(index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-/ ',path(i:i))==0) return
            if(path(i:i)==' ') return
            if(path(i:i)/='/') cycle
            if(i==start) return
            start=i+1
        end do
        if(start>n) return
        do i=1,n
            if(path(i:i)/='/'.and.i/=n) cycle
            if(path(i:i)=='/') then
                if(baked_link(path(:i-1))) return
            else
                if(baked_link(path(:i))) return
            end if
        end do
        ok=.true.
    end function

    function baked_link(path) result(linked)
        character(len=*), intent(in) :: path
        logical :: linked
        integer :: info(13),status
        call lstat(path,info,status)
        linked=.false.
        if(status==0) linked=iand(info(3),61440)==40960
    end function

    pure function json_quote(value) result(quoted)
        character(len=*), intent(in) :: value
        character(len=:), allocatable :: quoted
        character(len=6) :: escaped
        integer :: i,n
        quoted='"'
        do i=1,len(value)
            n=iachar(value(i:i))
            if(n<32.or.n==34.or.n==92) then
                write(escaped,'(a,z4.4)') achar(92)//'u',n
                quoted=quoted//escaped
            else
                quoted=quoted//value(i:i)
            end if
        end do
        quoted=quoted//'"'
    end function

    pure function text_hash(value) result(label)
        character(len=*), intent(in) :: value
        character(len=16) :: label
        integer(int64) :: lanes(2)
        integer :: i,j
        lanes=[2166136261_int64,2246822519_int64]
        do i=1,len(value)
            j=modulo(i,2)+1
            lanes(j)=iand(ieor(lanes(j),int(iachar(value(i:i)),int64))*16777619_int64,4294967295_int64)
        end do
        write(label,'(2z8.8)') lanes
    end function

    pure function byte_hash(pixels) result(label)
        integer(c_int8_t), intent(in) :: pixels(:,:,:)
        character(len=16) :: label
        integer(int64) :: lanes(2)
        integer :: x,y,c,j
        lanes=[2166136261_int64,2246822519_int64]
        do y=1,size(pixels,3)
            do x=1,size(pixels,2)
                do c=1,size(pixels,1)
                    j=modulo(c+x+y,2)+1
                    lanes(j)=iand(ieor(lanes(j),int(iand(int(pixels(c,x,y)),255),int64))*16777619_int64,4294967295_int64)
                end do
            end do
        end do
        write(label,'(2z8.8)') lanes
    end function

    ! Derselbe Wert wie byte_hash(reshape(bytes,[4,size(bytes)/4,1])), ohne Zwischenkopie: Im Pixel x gehen die
    ! Bytes 1 und 3 bei ungeradem x in Bahn 2, sonst in Bahn 1 (modulo(c+x+1,2)+1).
    pure function bytes_hash(bytes) result(label)
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=16) :: label
        integer(int64) :: first,second
        integer :: x,k
        first=2166136261_int64;second=2246822519_int64
        do x=1,size(bytes)/4
            k=4*(x-1)
            if(iand(x,1)==1) then
                second=fnv_step(second,bytes(k+1));first=fnv_step(first,bytes(k+2))
                second=fnv_step(second,bytes(k+3));first=fnv_step(first,bytes(k+4))
            else
                first=fnv_step(first,bytes(k+1));second=fnv_step(second,bytes(k+2))
                first=fnv_step(first,bytes(k+3));second=fnv_step(second,bytes(k+4))
            end if
        end do
        write(label,'(2z8.8)') first,second
    end function

    pure integer(int64) function fnv_step(lane,byte) result(next)
        integer(int64), intent(in) :: lane
        integer(c_int8_t), intent(in) :: byte
        next=iand(ieor(lane,iand(int(byte,int64),255_int64))*16777619_int64,4294967295_int64)
    end function

    ! Kopie als schlichtes Feld für die Stromausgabe (siehe write_baked_set).
    pure function plain_bytes(bytes) result(copy)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer(c_int8_t) :: copy(size(bytes))
        copy=bytes
    end function

    ! FMIP bleibt ein einzelnes versioniertes Kartenprodukt; keine PNG-Rolle pro Ebene.
    logical function valid_mip(bytes,width,height) result(ok)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: width,height
        type(mip_layout) :: layout
        integer :: status
        call mip_header(bytes,int(size(bytes),int64),layout,status)
        ok=.false.
        if(status/=0) return
        if(layout%width/=width.or.layout%height/=height) return
        call mip_payload(bytes(layout%header_bytes+1:),layout,status)
        ok=status==0
    end function

    function number(n) result(value)
        integer, intent(in) :: n
        character(len=:), allocatable :: value
        character(len=32) :: buffer
        write(buffer,'(i0)') n
        value=trim(buffer)
    end function

    function png_matches(path,width,height,bit_depth,color_type) result(ok)
        character(len=*), intent(in) :: path
        integer, intent(in) :: width,height
        logical :: ok
        integer, intent(out) :: bit_depth,color_type
        integer(c_int8_t) :: header(26)
        integer :: u,status,i
        integer(int64) :: bytes,w,h
        ok=.false.
        bit_depth=-1
        color_type=-1
        open(newunit=u,file=path,access='stream',form='unformatted',status='old',action='read',iostat=status)
        if(status/=0) return
        inquire(unit=u,size=bytes)
        if(bytes<26.or.bytes>8_int64*width*height+1048576_int64) then
            close(u)
            return
        end if
        read(u,iostat=status) header
        close(u)
        if(status/=0) return
        if(any(iand(int(header(:8)),255)/=[137,80,78,71,13,10,26,10])) return
        if(any(iand(int(header(13:16)),255)/=[73,72,68,82])) return
        bit_depth=iand(int(header(25)),255)
        color_type=iand(int(header(26)),255)
        w=0; h=0
        do i=1,4
            w=256*w+int(iand(int(header(16+i)),255),int64)
            h=256*h+int(iand(int(header(20+i)),255),int64)
        end do
        ok=w==width.and.h==height
    end function

    function write_baked_set(path,s) result(ok)
        character(len=*), intent(in) :: path
        type(baked_set), intent(in) :: s
        logical :: ok
        type(json_document) :: doc
        character(len=:), allocatable :: error,line,filename,temporary
        character(len=32) :: stamp
        integer(int64) :: tick
        integer :: i,u,status,closing,version,binary_unit
        integer(int64) :: total
        character(len=16) :: hash
        ok=.false.
        if(.not.baked_path(path)) return
        if(.not.allocated(s%maps)) return
        if(.not.allocated(s%kind).or..not.allocated(s%source).or..not.allocated(s%algorithm)) return
        if(.not.allocated(s%metadata)) return
        if(len_trim(s%kind)==0.or.len_trim(s%source)==0.or.len_trim(s%algorithm)==0) return
        if(s%width<1.or.s%height<1.or.s%width>MAX_BAKED_SIDE.or.s%height>MAX_BAKED_SIDE) return
        if(s%columns<1.or.s%rows<1.or.s%columns>s%width.or.s%rows>s%height) return
        if(mod(s%width,s%columns)/=0.or.mod(s%height,s%rows)/=0) return
        if(size(s%maps)<1.or.size(s%maps)>MAX_BAKED_MAPS) return
        if(4_int64*s%width*s%height*size(s%maps)>268435456_int64) return
        call doc%parse(s%metadata,error)
        if(len(error)>0) return
        version=1;total=0
        do i=1,size(s%maps)
            if(.not.allocated(s%maps(i)%role).or..not.allocated(s%maps(i)%format)) return
            if(allocated(s%maps(i)%file_bytes)) then
                if(allocated(s%maps(i)%pixels)) return
                if(.not.valid_mip(s%maps(i)%file_bytes,s%width,s%height)) return
                total=total+size(s%maps(i)%file_bytes,kind=int64);version=2
            else
                if(.not.allocated(s%maps(i)%pixels)) return
                if(any(shape(s%maps(i)%pixels)/=[4,s%width,s%height])) return
                total=total+size(s%maps(i)%pixels,kind=int64)
            end if
            if(total>268435456_int64) return
        end do
        call execute_command_line('mkdir -p -- '//path,exitstat=status)
        if(status/=0) return
        if(.not.baked_path(path)) return
        call system_clock(tick)
        write(stamp,'(z16.16)') tick
        temporary=path//'/'//trim(stamp)//'.json.tmp'
        open(newunit=u,file=temporary,status='new',action='write',iostat=status)
        if(status/=0) return
        line='{"version":'//number(version)//',"kind":'//json_quote(s%kind)//',"source":'//json_quote(s%source)// &
            ',"algorithm":'//json_quote(s%algorithm)//',"metadata_json":'//json_quote(s%metadata)// &
            ',"width":'//number(s%width)//',"height":'//number(s%height)// &
            ',"columns":'//number(s%columns)//',"rows":'//number(s%rows)//',"maps":['
        do i=1,size(s%maps)
            if(allocated(s%maps(i)%file_bytes)) then
                filename=trim(stamp)//'-'//number(i)//'.fmip'
                open(newunit=binary_unit,file=path//'/'//filename,status='new',access='stream', &
                    form='unformatted',action='write',iostat=status)
                if(status==0) then
                    ! Schlichtes Feld statt Komponente: siehe Lesen unten (Übertragung Element für Element).
                    write(binary_unit,iostat=status) plain_bytes(s%maps(i)%file_bytes)
                    close(binary_unit,iostat=closing)
                    if(closing/=0) status=closing
                end if
                hash=bytes_hash(s%maps(i)%file_bytes)
            else
                filename=trim(stamp)//'-'//number(i)//'.png'
                status=1
                if(write_png(path//'/'//filename,s%maps(i)%pixels)) status=0
                hash=byte_hash(s%maps(i)%pixels)
            end if
            if(status/=0) then
                close(u,status='delete');return
            end if
            if(i>1) line=line//','
            line=line//'{"role":'//json_quote(s%maps(i)%role)//',"format":'//json_quote(s%maps(i)%format)// &
                ',"file":'//json_quote(filename)//',"hash":'//json_quote(hash)//'}'
        end do
        if(len(line)>262141) then
            close(u,status='delete')
            return
        end if
        write(u,'(a)',iostat=status) line//']}'
        close(u,iostat=closing)
        if(status/=0.or.closing/=0) return
        ! Unveränderliche PNG-Generation, erst das vollständige Manifest veröffentlicht den Satz.
        if(baked_link(path//'/set.json')) return
        call rename(temporary,path//'/set.json',status)
        ok=status==0
    end function

    subroutine read_baked_set(path,s,ok,expected,diagnostic)
        character(len=*), intent(in) :: path
        type(baked_set), intent(out) :: s
        logical, intent(out) :: ok
        character(len=*), optional, intent(in) :: expected
        type(baked_diagnostic), optional, intent(out) :: diagnostic
        type(baked_diagnostic) :: details
        type(baked_set) :: candidate
        type(json_document) :: doc,meta
        type(decoded_image) :: image
        character(len=:), allocatable :: text,error,filename,hash
        integer :: u,status,root,list,item,i,y,n,version
        integer(int64) :: total
        integer(int64) :: bytes
        integer(c_int8_t), allocatable :: stream_bytes(:)
        logical :: exists
        call begin_baked_read(details,path,expected)
        call read_content()
        if(present(diagnostic)) diagnostic=details
    contains
        subroutine read_content()
            ok=.false.
            details%reason='Satzpfad ist ungültig oder enthält einen Symlink'
            if(.not.baked_path(path)) return
            bytes=-1
            inquire(file=path//'/set.json',exist=exists,size=bytes)
            details%manifest_bytes=bytes
            details%reason='Manifest fehlt oder Dateigröße liegt außerhalb 2..262144 Bytes'
            if(.not.exists.or.bytes<2.or.bytes>262144) return
            details%reason='Manifest ist ein Symlink'
            if(baked_link(path//'/set.json')) return
            allocate(character(len=int(bytes)) :: text)
            open(newunit=u,file=path//'/set.json',access='stream',form='unformatted',status='old',iostat=status)
            details%reason='Manifest lässt sich nicht öffnen'
            if(status/=0) return
            read(u,iostat=status) text
            close(u)
            details%reason='Manifest ließ sich nicht vollständig lesen'
            if(status/=0) return
            call doc%parse(text,error)
            details%reason='JSON-Manifest ungültig: '//error
            if(len(error)>0) return
            root=doc%root()
            details%reason='Manifestwurzel ist kein JSON-Objekt'
            if(doc%kind(root)/=JSON_OBJECT) return
            details%reason='Manifestversion fehlt oder wird nicht unterstützt'
            version=doc%integer_value(doc%member(root,'version'),0)
            if(version/=1.and.version/=2) return
            candidate%width=doc%integer_value(doc%member(root,'width'),0)
            candidate%height=doc%integer_value(doc%member(root,'height'),0)
            candidate%columns=doc%integer_value(doc%member(root,'columns'),0)
            candidate%rows=doc%integer_value(doc%member(root,'rows'),0)
            details%reason='Bildmaße oder Atlasraster sind ungültig'
            if(candidate%width<1.or.candidate%height<1) return
            if(candidate%width>MAX_BAKED_SIDE.or.candidate%height>MAX_BAKED_SIDE) return
            if(candidate%columns<1.or.candidate%rows<1) return
            if(candidate%columns>candidate%width.or.candidate%rows>candidate%height) return
            if(mod(candidate%width,candidate%columns)/=0.or.mod(candidate%height,candidate%rows)/=0) return
            candidate%kind=doc%string(doc%member(root,'kind'))
            candidate%source=doc%string(doc%member(root,'source'))
            details%read_key=candidate%source
            details%reason='Quellschlüssel stimmt nicht mit der Anfrage überein'
            if(present(expected)) then
                if(candidate%source/=expected) return
            end if
            candidate%algorithm=doc%string(doc%member(root,'algorithm'))
            details%reason='Art, Quelle oder Algorithmusfassung fehlt'
            if(len_trim(candidate%kind)==0.or.len_trim(candidate%source)==0.or.len_trim(candidate%algorithm)==0) return
            candidate%metadata=doc%string(doc%member(root,'metadata_json'))
            call meta%parse(candidate%metadata,error)
            details%reason='Freie Metadaten sind kein gültiges JSON: '//error
            if(len(error)>0) return
            list=doc%member(root,'maps')
            details%reason='Kartenliste fehlt oder ist kein JSON-Array'
            if(doc%kind(list)/=JSON_ARRAY) return
            n=doc%count(list)
            details%reason='Kartenanzahl oder dekodierte Kartengröße überschreitet die Grenze'
            if(n<1.or.n>MAX_BAKED_MAPS) return
            if(4_int64*candidate%width*candidate%height*n>268435456_int64) return
            allocate(candidate%maps(n));total=0
            do i=1,n
                ! JSON-Elemente zählen ab 0, Fortran-Karten ab 1.
                item=doc%element(list,i-1)
                candidate%maps(i)%role=doc%string(doc%member(item,'role'))
                candidate%maps(i)%format=doc%string(doc%member(item,'format'))
                filename=doc%string(doc%member(item,'file'))
                hash=doc%string(doc%member(item,'hash'))
                details%image_path=path//'/'//filename
                details%image_bytes=-1
                details%png_bit_depth=-1
                details%png_color_type=-1
                inquire(file=details%image_path,size=details%image_bytes)
                details%reason='Karten-Dateiname fehlt oder ist ungültig'
                if(len(filename)<5.or.len(filename)>80) return
                if(version==2.and.len(filename)>=6) then
                    if(filename(len(filename)-4:)=='.fmip') then
                        if(verify(filename(:len(filename)-5),'0123456789ABCDEF-')/=0) return
                        details%reason='FMIP fehlt, ist ein Symlink oder überschreitet die Kartengrenze'
                        if(baked_link(details%image_path)) return
                        bytes=details%image_bytes
                        if(bytes<56.or.bytes>MIP_MAX_PAYLOAD+MIP_MAX_HEADER) return
                        total=total+bytes
                        if(total>268435456_int64) return
                        ! Erst in ein schlichtes Feld lesen: gfortran überträgt eine Komponente eines Felds abgeleiteten
                        ! Typs Element für Element (1,4 MB: 14 statt 1 ms), danach ohne Kopie umhängen.
                        allocate(stream_bytes(int(bytes)))
                        open(newunit=u,file=details%image_path,status='old',access='stream', &
                            form='unformatted',action='read',iostat=status)
                        if(status/=0) return
                        read(u,iostat=status) stream_bytes
                        close(u)
                        if(status/=0) return
                        call move_alloc(stream_bytes,candidate%maps(i)%file_bytes)
                        details%reason='FMIP-Maße, Prüfsummen oder Ebenen sind ungültig'
                        if(.not.valid_mip(candidate%maps(i)%file_bytes,candidate%width,candidate%height)) return
                        if(bytes_hash(candidate%maps(i)%file_bytes)/=hash) return
                        cycle
                    end if
                end if
                if(filename(len(filename)-3:)/='.png') return
                if(verify(filename(:len(filename)-4),'0123456789ABCDEF-')/=0) return
                total=total+4_int64*candidate%width*candidate%height
                if(total>268435456_int64) return
                details%reason='Kartendatei ist ein Symlink'
                if(baked_link(path//'/'//filename)) return
                details%reason='PNG fehlt oder Signatur, IHDR-Maße bzw. Dateigröße passen nicht zum Manifest'
                if(.not.png_matches(path//'/'//filename,candidate%width,candidate%height, &
                    details%png_bit_depth,details%png_color_type)) return
                image=decode_file(path//'/'//filename)
                details%reason='SDL konnte PNG nicht als RGBA-Bild dekodieren'
                if(.not.image%valid()) return
                details%reason='Dekodierte PNG-Maße passen nicht zum Manifest'
                if(image%width/=candidate%width.or.image%height/=candidate%height) then
                    call image%release()
                    return
                end if
                allocate(candidate%maps(i)%pixels(4,candidate%width,candidate%height))
                do y=1,candidate%height
                    candidate%maps(i)%pixels(:,:,y)=reshape(image%rows(:4*candidate%width,y),[4,candidate%width])
                end do
                call image%release()
                details%reason='Prüfsumme der dekodierten RGBA-Bytes stimmt nicht: erwartet '//hash// &
                    ', gelesen '//byte_hash(candidate%maps(i)%pixels)
                if(byte_hash(candidate%maps(i)%pixels)/=hash) return
            end do
            s=candidate
            ok=.true.
            details%reason='kein Lesefehler'
        end subroutine read_content
    end subroutine read_baked_set
end module baked_maps
