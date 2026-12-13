! Area: assets
! Containergrenzen und CRC unabhängig vom Bildlader; eigene feste RGBA-Ebenen.
program mip_format_check
    use, intrinsic :: iso_c_binding, only: c_int8_t,c_int16_t,c_int64_t,c_float,c_null_ptr,c_ptr
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use :: images, only: decoded_image,decode_bytes,decode_file
    use :: textures, only: texture_cache,resident_texture_bytes,resident_textures
    use :: byte_crc32, only: crc32
    use :: mip_format
    implicit none
    integer(c_int8_t) :: bytes(424),broken(424),known(9),sequence(4096)
    type(mip_layout) :: layout
    integer :: status,i,j,at,w,count
    integer(c_int64_t) :: payload
    known=int([49,50,51,52,53,54,55,56,57],c_int8_t)
    if(crc32(known)/=int(z'cbf43926',c_int64_t)) error stop 'CRC-32 bekanntes Orakel'
    do i=1,size(sequence)
        j=modulo(i-1,256)
        sequence(i)=int(merge(j,j-256,j<128),c_int8_t)
    end do
    ! Python/zlib-Orakel für sechzehn Wiederholungen der Bytes0..255.
    if(crc32(sequence)/=int(z'a2912082',c_int64_t)) error stop 'CRC-32 Tabellenweg'
    bytes=0
    bytes(:8)=int([70,77,73,80,82,71,66,65],c_int8_t)
    call put(bytes,8,1_c_int64_t); call put(bytes,12,1_c_int64_t)
    call put(bytes,16,8_c_int64_t); call put(bytes,20,8_c_int64_t)
    call put(bytes,24,3_c_int64_t); call put(bytes,28,336_c_int64_t)
    payload=0; w=8
    do i=1,3
        at=40+16*(i-1); count=4*w*w
        call put(bytes,at,int(w,c_int64_t)); call put(bytes,at+4,int(w,c_int64_t))
        call put(bytes,at+8,payload); call put(bytes,at+12,int(count,c_int64_t))
        do j=0,w*w-1
            bytes(88+payload+4*j+i)=-1
            bytes(88+payload+4*j+4)=-1
        end do
        payload=payload+count; w=w/2
    end do
    call put(bytes,36,crc32(bytes(89:)))
    call header_crc(bytes)
    call mip_header(bytes,int(size(bytes),c_int64_t),layout,status)
    if(status/=0.or..not.layout%valid) error stop 'Mipkopf'
    if(layout%width/=8.or.layout%height/=8.or.layout%levels/=3.or.layout%color_space/=1) error stop 'Mipprofil'
    if(any(layout%dimensions(:,3)/=2).or.layout%payload_bytes/=336) error stop 'Endliche Mipkette'
    call mip_payload(bytes(89:),layout,status)
    if(status/=0) error stop 'Mipnutzdaten'
    do i=0,87
        call mip_header(bytes(:i),424_c_int64_t,layout,status)
        if(status==0) error stop 'Abgeschnittener Mipkopf'
    end do
    call mip_header(bytes,huge(1_c_int64_t),layout,status)
    if(status/=2) error stop 'Mip-Dateigrößengrenze'
    do i=1,6
        broken=bytes
        select case(i)
        case(1); call put(broken,48,4_c_int64_t) ! Lücke vor erster Ebene.
        case(2); call put(broken,64,0_c_int64_t) ! Zweite Ebene überlappt erste.
        case(3); call put(broken,56,5_c_int64_t) ! Falsche zweite Breite.
        case(4); call put(broken,40,int(z'ffffffff',c_int64_t))
        case(5); call put(broken,12,int(z'ffffffff',c_int64_t))
        case(6); call put(broken,24,5_c_int64_t) ! Mehr Ebenen als physisch möglich.
        end select
        call header_crc(broken)
        call mip_header(broken,424_c_int64_t,layout,status)
        if(status==0) error stop 'Manipulierte Mipbereiche akzeptiert'
    end do
    broken=bytes; broken(17)=ieor(broken(17),1_c_int8_t)
    call mip_header(broken,424_c_int64_t,layout,status)
    if(status/=3) error stop 'Header-CRC fehlt'
    call mip_header(bytes,424_c_int64_t,layout,status)
    broken=bytes; broken(89)=0
    call mip_payload(broken(89:),layout,status)
    if(status/=3) error stop 'Payload-CRC fehlt'
    call format_cases()
    call runtime_case()
    if(command_argument_count()>0) call external_case()
    ! Ohne Argument fehlt der äußere Teil; die Gruppen verlangen deshalb die längere Zeile.
    if(command_argument_count()>0) then
        print '(a)', 'mip_format_check: alle Prüfungen bestanden (mit eigenem Prüfstein)'
    else
        print '(a)', 'mip_format_check: alle Prüfungen bestanden'
    end if
contains
    ! RGBA16F und Würfelform als Erweiterung des FMIP-Containers; Halbwerte und Grenzen.
    subroutine format_cases()
        integer(c_int8_t), allocatable :: data(:)
        integer(c_int64_t) :: total
        real(real64) :: x
        type(decoded_image) :: image
        total=mip_file_bytes_ext(4,4,2,MIP_FORMAT_RGBA16F,.false.)
        if(total/=232) error stop 'Größe RGBA16F 2D'
        allocate(data(total)); data=0
        do i=1,int(total,kind=4)
            data(i)=int(modulo(i,251)-125,c_int8_t)
        end do
        call mip_write_header_ext(4,4,2,0,MIP_FORMAT_RGBA16F,.false.,data,status)
        if(status/=0) error stop 'RGBA16F-Kopf'
        if(.not.all(data(:8)==int([70,77,73,80,82,71,49,54],c_int8_t))) error stop 'RGBA16F-Signatur'
        call mip_header(data,int(size(data),c_int64_t),layout,status)
        if(status/=0.or.layout%format/=MIP_FORMAT_RGBA16F.or.layout%cube) error stop 'RGBA16F gelesen'
        if(layout%width/=4.or.layout%levels/=2.or.layout%lengths(1)/=128.or.layout%lengths(2)/=32) &
            error stop 'RGBA16F-Ebenen'
        call mip_payload(data(layout%header_bytes+1:),layout,status)
        if(status/=0) error stop 'RGBA16F-Nutzdaten'
        image=decode_bytes('Halb 2D',data)
        if(.not.image%valid().or.image%mip_format/=MIP_FORMAT_RGBA16F.or.image%mip_cube) &
            error stop 'RGBA16F-Bild gelesen'
        call image%release()
        deallocate(data)
        total=mip_file_bytes_ext(4,4,2,MIP_FORMAT_RGBA8,.true.)
        if(total/=552) error stop 'Größe RGBA8-Würfel'
        allocate(data(total)); data=0
        do i=1,int(total,kind=4)
            data(i)=int(modulo(3*i,251)-125,c_int8_t)
        end do
        call mip_write_header_ext(4,4,2,2,MIP_FORMAT_RGBA8,.true.,data,status)
        if(status/=0) error stop 'RGBA8-Würfelkopf'
        if(.not.all(data(:8)==int([70,77,73,80,67,85,66,65],c_int8_t))) error stop 'Würfelsignatur'
        call mip_header(data,int(size(data),c_int64_t),layout,status)
        if(status/=0.or..not.layout%cube.or.layout%format/=MIP_FORMAT_RGBA8) error stop 'Würfel gelesen'
        if(layout%lengths(1)/=384.or.layout%lengths(2)/=96) error stop 'Würfelebenen'
        call mip_payload(data(layout%header_bytes+1:),layout,status)
        if(status/=0) error stop 'Würfelnutzdaten'
        image=decode_bytes('Würfel 8',data)
        if(.not.image%valid().or..not.image%mip_cube.or.image%mip_format/=MIP_FORMAT_RGBA8) &
            error stop 'Würfelbild gelesen'
        call image%release()
        ! Eine zweidimensionale Länge an einer Würfeldatei wird abgewiesen.
        deallocate(data)
        total=mip_file_bytes_ext(4,4,1,MIP_FORMAT_RGBA8,.true.)
        allocate(data(total)); data=0
        call mip_write_header_ext(4,4,1,2,MIP_FORMAT_RGBA8,.false.,data,status)
        if(status==0) error stop 'Würfel mit Flächenlänge angenommen'
        deallocate(data)
        ! Würfelflächen sind quadratisch; Schreiber und Leser weisen 4 × 2 ab.
        if(mip_file_bytes_ext(4,2,1,MIP_FORMAT_RGBA8,.true.)/=-1) error stop 'nicht quadratischer Würfel bemessen'
        total=mip_file_bytes_ext(4,2,1,MIP_FORMAT_RGBA8,.false.)
        allocate(data(total+4*4*2*5)); data=0
        call mip_write_header_ext(4,2,1,2,MIP_FORMAT_RGBA8,.true.,data,status)
        if(status==0) error stop 'nicht quadratischer Würfel geschrieben'
        ! Kopf eines gültigen 2D-Bilds 4 × 2 mit Würfelsignatur und sechsfacher Länge: der Leser weist ab.
        call mip_write_header_ext(4,2,1,2,MIP_FORMAT_RGBA8,.false.,data(:total),status)
        if(status/=0) error stop '2D-Kopf 4 × 2'
        data(5:8)=int([67,85,66,65],c_int8_t)
        call mip_header(data,int(size(data),c_int64_t),layout,status)
        if(status==0) error stop 'nicht quadratischer Würfel gelesen'
        deallocate(data)
        ! RGBA16F-Würfel 2 × 2, eine Ebene: 8 · 2 · 2 · 6 = 192 Nutzdaten.
        total=mip_file_bytes_ext(2,2,1,MIP_FORMAT_RGBA16F,.true.)
        if(total/=248) error stop 'Größe RGBA16F-Würfel'
        allocate(data(total)); data=0
        do i=1,int(total,kind=4)
            data(i)=int(modulo(i,127)-63,c_int8_t)
        end do
        call mip_write_header_ext(2,2,1,0,MIP_FORMAT_RGBA16F,.true.,data,status)
        if(status/=0) error stop 'RGBA16F-Würfelkopf'
        call mip_header(data,int(size(data),c_int64_t),layout,status)
        if(status/=0.or..not.layout%cube.or.layout%format/=MIP_FORMAT_RGBA16F.or.layout%lengths(1)/=192) &
            error stop 'RGBA16F-Würfel gelesen'
        image=decode_bytes('Würfel 16',data)
        if(.not.image%valid().or..not.image%mip_cube.or.image%mip_format/=MIP_FORMAT_RGBA16F) &
            error stop 'RGBA16F-Würfelbild gelesen'
        call image%release()
        ! Farbraum: RGBA16F verlangt 0, RGBA8 nur 1/2.
        call mip_write_header_ext(2,2,1,1,MIP_FORMAT_RGBA16F,.true.,data,status)
        if(status==0) error stop 'Halbwürfel mit Farbraum angenommen'
        ! Halbwerte: 1, kleinste Subnormale, ±Unendlich, NaN.
        if(half_value(int(z'3c00',c_int16_t))/=1.0_real64) error stop 'Halbwert 1'
        if(half_value(int(z'0001',c_int16_t))/=2.0_real64**(-24)) error stop 'Halbwert Subnormale'
        if(half_value(int(z'c000',c_int16_t))/=-2.0_real64) error stop 'Halbwert −2'
        x=half_value(int(z'7c00',c_int16_t))
        if(x<1.0e300_real64) error stop 'Halbwert Unendlich'
        x=half_value(int(z'7e00',c_int16_t))
        if(.not.ieee_is_nan(x)) error stop 'Halbwert NaN'
        deallocate(data)
    end subroutine

    subroutine runtime_case()
        type(decoded_image) :: image,moved
        integer(c_int8_t) :: damaged(424)
        image=decode_bytes('eigene Mipkette',bytes)
        call check_image(image)
        ! Dasselbe Besitzermuster wie bei der Übergabe aus dem Vorlader.
        moved=image
        image=decoded_image()
        call image%release()
        call check_image(moved)
        call moved%release()
        call moved%release()
        if(moved%valid().or.associated(moved%mip_pixels)) error stop 'Mipfreigabe'
        damaged=bytes; damaged(89)=0
        image=decode_bytes('absichtlich falsche Nutzdaten-CRC',damaged)
        if(image%valid().or.associated(image%mip_pixels)) error stop 'Defekte Mipnutzdaten behalten'
        if(image%bytes()/=0) error stop 'Defekte Mipnutzdaten gezählt'
        call image%release()
        image=decode_bytes('abgeschnittener Mipkopf',bytes(:40))
        if(image%valid().or.associated(image%mip_pixels)) error stop 'Defekter Mipkopf behalten'
        call image%release()
    end subroutine runtime_case

    subroutine check_image(image)
        type(decoded_image), intent(in) :: image
        if(.not.image%valid()) error stop 'Mipbild ungültig'
        if(image%width/=8.or.image%height/=8.or.image%bytes()/=336) error stop 'Mipbildmaße oder Speicher'
        if(image%translucent) error stop 'IR-freie RGBA-Deckung'
        if(any(abs(image%mean-[1.0_c_float,0.0_c_float,0.0_c_float])>1e-6_c_float)) error stop 'Mipbasismittel'
        if(any(image%rows(1::4,:)/=-1_c_int8_t)) error stop 'Rote Mipbasis'
        if(any(image%mip_pixels/=bytes(89:))) error stop 'Mipnutzdaten verändert'
    end subroutine check_image

    subroutine cache_case(path)
        character(len=*), intent(in) :: path
        type(texture_cache) :: cache
        type(c_ptr) :: texture
        integer(c_int64_t) :: baseline
        integer :: count,freed,i
        logical :: ok
        ok=cache%init(c_null_ptr)
        if(.not.ok) error stop 'Geräteloser Texturvorrat'
        baseline=resident_texture_bytes; count=resident_textures
        cache%for_models=.true.
        do i=1,2
            texture=cache%get(path)
            if(resident_texture_bytes/=baseline+336.or.resident_textures/=count+1) error stop 'Mipresidenz'
        end do
        call cache%begin_marking()
        call cache%release_unmarked(freed)
        if(freed/=1.or.resident_texture_bytes/=baseline.or.resident_textures/=count) error stop 'Mipresidenzfreigabe'
        texture=cache%get(path)
        if(resident_texture_bytes/=baseline+336) error stop 'Mip erneut geladen'
        call cache%begin_marking()
        call cache%release_unmarked(freed)
        if(freed/=1.or.resident_texture_bytes/=baseline) error stop 'Mip erneut freigegeben'
        call cache%destroy()
    end subroutine cache_case

    subroutine put(buffer,offset,value)
        integer(c_int8_t), intent(inout) :: buffer(:)
        integer, intent(in) :: offset
        integer(c_int64_t), intent(in) :: value
        integer :: k,v
        do k=0,3
            v=int(iand(shiftr(value,8*k),255_c_int64_t))
            buffer(offset+k+1)=int(merge(v,v-256,v<128),c_int8_t)
        end do
    end subroutine
    subroutine header_crc(buffer)
        integer(c_int8_t), intent(inout) :: buffer(:)
        call put(buffer,32,0_c_int64_t)
        call put(buffer,32,crc32(buffer(:88)))
    end subroutine
    subroutine external_case()
        character(len=512) :: root
        integer(c_int8_t) :: reference(424)
        type(mip_layout) :: info
        integer :: unit,checked
        call get_command_argument(1,root)
        open(newunit=unit,file=trim(root)//'/red-green-blue.fmip', &
             access='stream',form='unformatted',status='old',action='read')
        read(unit) reference
        close(unit)
        if(any(reference/=bytes)) error stop 'Unabhängiger Mipcontainer'
        call mip_header(reference,424_c_int64_t,info,checked)
        if(checked/=0) error stop 'Externer Mipkopf'
        call mip_payload(reference(89:),info,checked)
        if(checked/=0) error stop 'Externe Mipnutzdaten'
        block
            type(decoded_image) :: image
            image=decode_file(trim(root)//'/red-green-blue.fmip')
            call check_image(image)
            call image%release()
        end block
        call cache_case(trim(root)//'/red-green-blue.fmip')
    end subroutine
end program mip_format_check
