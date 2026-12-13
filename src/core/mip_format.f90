! Privater Mipcontainer: feste Little-Endian-Felder, exakte Ebenen und CRC-32.
! Prüfung und der eine CPU-Schreiber (auch für den Umwandler); keine Dateipfade oder GPU-Objekte.
! Neben FMIPRGBA (RGBA8, zweidimensional) drei weitere Formen: FMIPRG16 (RGBA16F),
! FMIPCUBA (RGBA8, Würfel) und FMIPCU16 (RGBA16F, Würfel). Ein Würfel hat je Ebene sechs gleich große Flächen
! +X −X +Y −Y +Z −Z hintereinander; Maße und Deskriptoren gelten je Fläche, die Länge je Ebene ist
! sechsmal die einer Fläche. Halbwerte sind IEEE-754-Binary16 little endian, ohne Farbraum (color_space 0).
module mip_format
    use, intrinsic :: iso_c_binding, only: c_int8_t,c_int16_t,c_int64_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_positive_inf,ieee_negative_inf
    use :: byte_crc32, only: crc32
    implicit none
    private
    public :: mip_layout,mip_prefix,mip_header,mip_payload,mip_signature,mip_encode,mip_encode_ext,mip_write_header, &
        mip_write_header_ext,mip_file_bytes,mip_file_bytes_ext,half_value
    public :: MIP_HEADER_SIZE,MIP_MAX_HEADER,MIP_MAX_PAYLOAD
    integer, parameter :: MIP_HEADER_SIZE=40,MIP_MAX_LEVELS=16,MIP_MAX_HEADER=40+16*MIP_MAX_LEVELS
    integer(c_int64_t), parameter :: MIP_MAX_PAYLOAD=67108864
    ! Texelformat im Kopf; 0 RGBA8 (Farbraum 1 sRGB oder 2 linear), 1 RGBA16F (kein Farbraum).
    integer, parameter, public :: MIP_FORMAT_RGBA8=0,MIP_FORMAT_RGBA16F=1
    integer(c_int8_t), parameter :: MAGIC_RGBA(8)=int([70,77,73,80,82,71,66,65],c_int8_t) ! FMIPRGBA
    integer(c_int8_t), parameter :: MAGIC_RG16(8)=int([70,77,73,80,82,71,49,54],c_int8_t) ! FMIPRG16
    integer(c_int8_t), parameter :: MAGIC_CUBA(8)=int([70,77,73,80,67,85,66,65],c_int8_t) ! FMIPCUBA
    integer(c_int8_t), parameter :: MAGIC_CU16(8)=int([70,77,73,80,67,85,49,54],c_int8_t) ! FMIPCU16
    type :: mip_layout
        integer :: width=0,height=0,levels=0,color_space=0,header_bytes=0
        ! Texelformat (MIP_FORMAT_*) und Würfelform (sechs Flächen je Ebene).
        integer :: format=MIP_FORMAT_RGBA8
        logical :: cube=.false.
        integer :: dimensions(2,MIP_MAX_LEVELS)=0
        integer(c_int64_t) :: offsets(MIP_MAX_LEVELS)=0,lengths(MIP_MAX_LEVELS)=0
        integer(c_int64_t) :: payload_bytes=0,payload_crc=0
        logical :: valid=.false.
    end type
contains
    ! Der eine FMIP-Schreiber für bereits gefilterte CPU-Ebenen (Vegetation, Texturbacken und über
    ! api_convert_mip_file der Umwandler); niemals GPU-Mips nacherzeugen.
    ! Gesamtgröße Kopf plus Nutzdaten für eine Halbierungskette, -1 außerhalb des Formats.
    pure function mip_file_bytes(width,height,levels) result(total)
        integer, intent(in) :: width,height,levels
        integer(c_int64_t) :: total
        total=mip_file_bytes_ext(width,height,levels,MIP_FORMAT_RGBA8,.false.)
    end function
    ! Wie mip_file_bytes, dazu Texelformat und Würfelform.
    pure function mip_file_bytes_ext(width,height,levels,format,cube) result(total)
        integer, intent(in) :: width,height,levels,format
        logical, intent(in) :: cube
        integer(c_int64_t) :: total,bytes_per_row
        integer :: w,h,i
        total=-1
        if(min(width,height)<1.or.max(width,height)>8192.or.levels<1.or.levels>MIP_MAX_LEVELS) return
        if(format/=MIP_FORMAT_RGBA8.and.format/=MIP_FORMAT_RGBA16F) return
        ! Würfelflächen sind quadratisch (Vulkan verlangt es für Cube-Texturen).
        if(cube.and.width/=height) return
        if(levels>bit_size(0)-leadz(max(width,height))) return
        bytes_per_row=4_c_int64_t
        if(format==MIP_FORMAT_RGBA16F) bytes_per_row=8_c_int64_t
        if(cube) bytes_per_row=bytes_per_row*6
        total=0;w=width;h=height
        do i=1,levels
            total=total+bytes_per_row*w*h;w=max(1,w/2);h=max(1,h/2)
        end do
        if(total>MIP_MAX_PAYLOAD) then
            total=-1
            return
        end if
        total=total+MIP_HEADER_SIZE+16*levels
    end function
    ! Schreibt Kopf, Ebenendeskriptoren und beide CRC vor die schon dicht abgelegten Nutzdaten
    ! (bytes(MIP_HEADER_SIZE+16*levels+1:)). Status 0, sonst 1 (Form, Farbraum oder Länge), bytes unverändert.
    subroutine mip_write_header(width,height,levels,color_space,bytes,status)
        integer, intent(in) :: width,height,levels,color_space
        integer(c_int8_t), intent(inout) :: bytes(:)
        integer, intent(out) :: status
        call mip_write_header_ext(width,height,levels,color_space,MIP_FORMAT_RGBA8,.false.,bytes,status)
    end subroutine
    ! Wie mip_write_header, dazu Texelformat und Würfelform. RGBA16F verlangt color_space 0 (kein Farbraum),
    ! RGBA8 verlangt 1 (sRGB) oder 2 (linear).
    subroutine mip_write_header_ext(width,height,levels,color_space,format,cube,bytes,status)
        integer, intent(in) :: width,height,levels,color_space,format
        logical, intent(in) :: cube
        integer(c_int8_t), intent(inout) :: bytes(:)
        integer, intent(out) :: status
        integer(c_int64_t) :: total,offset,length
        integer :: w,h,i,header,entry,faces
        status=1
        total=mip_file_bytes_ext(width,height,levels,format,cube)
        if(total<0.or.total/=size(bytes,kind=c_int64_t)) return
        if(format==MIP_FORMAT_RGBA16F) then
            if(color_space/=0) return
        else if(format==MIP_FORMAT_RGBA8) then
            if(color_space/=1.and.color_space/=2) return
        else
            return
        end if
        header=MIP_HEADER_SIZE+16*levels
        total=total-header
        bytes(:header)=0;bytes(:8)=signature_of(format,cube)
        call put(8,1_c_int64_t);call put(12,int(color_space,c_int64_t))
        call put(16,int(width,c_int64_t));call put(20,int(height,c_int64_t))
        call put(24,int(levels,c_int64_t));call put(28,total)
        faces=1
        if(cube) faces=6
        length=int(faces,c_int64_t)
        if(format==MIP_FORMAT_RGBA16F) length=length*8_c_int64_t
        if(format==MIP_FORMAT_RGBA8) length=length*4_c_int64_t
        offset=0;w=width;h=height
        do i=1,levels
            entry=MIP_HEADER_SIZE+16*(i-1)
            call put(entry,int(w,c_int64_t));call put(entry+4,int(h,c_int64_t))
            call put(entry+8,offset);call put(entry+12,length*w*h)
            offset=offset+length*w*h;w=max(1,w/2);h=max(1,h/2)
        end do
        call put(36,crc32(bytes(header+1:)));call put(32,crc32(bytes(:header)))
        status=0
    contains
        subroutine put(at,value)
            integer, intent(in) :: at
            integer(c_int64_t), intent(in) :: value
            integer :: j,v
            do j=0,3
                v=int(ibits(value,8*j,8));bytes(at+j+1)=int(modulo(v+128,256)-128,c_int8_t)
            end do
        end subroutine
    end subroutine
    ! Wie mip_write_header mit eigener Allokation; bei Status 1 bleibt bytes nicht allokiert.
    subroutine mip_encode(width,height,levels,color_space,payload,bytes,status)
        integer, intent(in) :: width,height,levels,color_space
        integer(c_int8_t), intent(in) :: payload(:)
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        integer, intent(out) :: status
        call mip_encode_ext(width,height,levels,color_space,MIP_FORMAT_RGBA8,.false.,payload,bytes,status)
    end subroutine
    ! Wie mip_encode, dazu Texelformat und Würfelform.
    subroutine mip_encode_ext(width,height,levels,color_space,format,cube,payload,bytes,status)
        integer, intent(in) :: width,height,levels,color_space,format
        logical, intent(in) :: cube
        integer(c_int8_t), intent(in) :: payload(:)
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        integer, intent(out) :: status
        integer(c_int64_t) :: total
        status=1
        total=mip_file_bytes_ext(width,height,levels,format,cube)
        if(total<0) return
        if(total-MIP_HEADER_SIZE-16*levels/=size(payload,kind=c_int64_t)) return
        allocate(bytes(total))
        bytes(MIP_HEADER_SIZE+16*levels+1:)=payload
        call mip_write_header_ext(width,height,levels,color_space,format,cube,bytes,status)
        if(status/=0) deallocate(bytes)
    end subroutine
    ! Signatur der Form.
    pure function signature_of(format,cube) result(signature)
        integer, intent(in) :: format
        logical, intent(in) :: cube
        integer(c_int8_t) :: signature(8)
        if(format==MIP_FORMAT_RGBA16F) then
            if(cube) then
                signature=MAGIC_CU16
            else
                signature=MAGIC_RG16
            end if
        else if(cube) then
            signature=MAGIC_CUBA
        else
            signature=MAGIC_RGBA
        end if
    end function
    pure logical function mip_signature(bytes)
        integer(c_int8_t), intent(in) :: bytes(:)
        mip_signature=.false.
        if(size(bytes)<8) return
        mip_signature=all(bytes(:8)==MAGIC_RGBA).or.all(bytes(:8)==MAGIC_RG16).or. &
                     all(bytes(:8)==MAGIC_CUBA).or.all(bytes(:8)==MAGIC_CU16)
    end function
    pure function u32(bytes,offset) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: offset
        integer(c_int64_t) :: value
        integer :: i
        value=0
        do i=3,0,-1
            value=ior(ishft(value,8),iand(int(bytes(offset+i+1),c_int64_t),255_c_int64_t))
        end do
    end function
    ! Kopfprüfung ohne Nutzdaten: header_bytes, format, cube und Status (0, 1 Form, 2 Größe).
    pure subroutine mip_prefix_ext(bytes,header_bytes,format,cube,status)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(out) :: header_bytes,format,status
        logical, intent(out) :: cube
        integer(c_int64_t) :: w,h,levels,total
        header_bytes=0; format=MIP_FORMAT_RGBA8; cube=.false.; status=1
        if(size(bytes)<MIP_HEADER_SIZE) return
        if(all(bytes(:8)==MAGIC_RGBA)) then
            format=MIP_FORMAT_RGBA8; cube=.false.
        else if(all(bytes(:8)==MAGIC_RG16)) then
            format=MIP_FORMAT_RGBA16F; cube=.false.
        else if(all(bytes(:8)==MAGIC_CUBA)) then
            format=MIP_FORMAT_RGBA8; cube=.true.
        else if(all(bytes(:8)==MAGIC_CU16)) then
            format=MIP_FORMAT_RGBA16F; cube=.true.
        else
            return
        end if
        if(u32(bytes,8)/=1) return
        w=u32(bytes,16); h=u32(bytes,20); levels=u32(bytes,24)
        if(min(w,h)<1.or.max(w,h)>8192.or.levels<1.or.levels>MIP_MAX_LEVELS) return
        if(cube.and.w/=h) return
        if(levels>bit_size(0)-leadz(int(max(w,h)))) return
        if(format==MIP_FORMAT_RGBA16F) then
            if(u32(bytes,12)/=0) return
        else if(u32(bytes,12)/=1.and.u32(bytes,12)/=2) then
            return
        end if
        total=u32(bytes,28)
        if(total<4.or.total>MIP_MAX_PAYLOAD) then
            status=2
            return
        end if
        header_bytes=MIP_HEADER_SIZE+16*int(levels)
        status=0
    end subroutine
    pure subroutine mip_prefix(bytes,header_bytes,status)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(out) :: header_bytes,status
        integer :: format
        logical :: cube
        call mip_prefix_ext(bytes,header_bytes,format,cube,status)
    end subroutine
    pure subroutine mip_header(bytes,file_bytes,layout,status)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer(c_int64_t), intent(in) :: file_bytes
        type(mip_layout), intent(out) :: layout
        integer, intent(out) :: status
        integer(c_int8_t) :: checked(MIP_MAX_HEADER)
        integer(c_int64_t) :: w,h,levels,total,expected,offset,length,header_crc,length_per_texel
        integer :: i,entry,format
        logical :: cube
        call mip_prefix_ext(bytes,layout%header_bytes,format,cube,status)
        if(status/=0) return
        status=1
        if(file_bytes<MIP_HEADER_SIZE.or.file_bytes>MIP_MAX_PAYLOAD+MIP_MAX_HEADER) then
            status=2
            return
        end if
        w=u32(bytes,16); h=u32(bytes,20); levels=u32(bytes,24)
        if(size(bytes)<layout%header_bytes) return
        layout%color_space=int(u32(bytes,12)); layout%format=format; layout%cube=cube
        total=u32(bytes,28)
        if(total<4.or.total>MIP_MAX_PAYLOAD) then
            status=2
            return
        end if
        if(file_bytes/=layout%header_bytes+total) return
        checked(:layout%header_bytes)=bytes(:layout%header_bytes)
        header_crc=u32(bytes,32); checked(33:36)=0
        if(crc32(checked(:layout%header_bytes))/=header_crc) then
            status=3
            return
        end if
        layout%width=int(w); layout%height=int(h); layout%levels=int(levels)
        layout%payload_bytes=total; layout%payload_crc=u32(bytes,36)
        length_per_texel=4_c_int64_t
        if(format==MIP_FORMAT_RGBA16F) length_per_texel=8_c_int64_t
        if(cube) length_per_texel=length_per_texel*6
        expected=0
        do i=1,layout%levels
            entry=MIP_HEADER_SIZE+16*(i-1)
            if(u32(bytes,entry)/=w.or.u32(bytes,entry+4)/=h) return
            offset=u32(bytes,entry+8); length=u32(bytes,entry+12)
            if(offset/=expected.or.length/=length_per_texel*w*h) return
            if(length>total-expected) return
            layout%offsets(i)=offset; layout%lengths(i)=length
            layout%dimensions(:,i)=[int(w),int(h)]
            expected=expected+length
            w=max(1_c_int64_t,w/2); h=max(1_c_int64_t,h/2)
        end do
        if(expected/=total) return
        layout%valid=.true.
        status=0
    end subroutine
    pure subroutine mip_payload(bytes,layout,status)
        integer(c_int8_t), intent(in) :: bytes(:)
        type(mip_layout), intent(in) :: layout
        integer, intent(out) :: status
        status=1
        if(.not.layout%valid) return
        if(size(bytes,kind=c_int64_t)/=layout%payload_bytes) return
        status=3
        if(crc32(bytes)==layout%payload_crc) status=0
    end subroutine
    ! IEEE-754-Binary16 little endian nach real64: endliche Werte, Unendlich und NaN.
    pure real(real64) function half_value(word) result(x)
        integer(c_int16_t), intent(in) :: word
        integer :: sign_bit,exponent,fraction
        sign_bit=ibits(int(word),15,1); exponent=ibits(int(word),10,5); fraction=ibits(int(word),0,10)
        if(exponent==31) then
            ! Das Vorzeichen setzt die letzte Zeile genau einmal (vorher wurde −∞ dort zu +∞).
            if(fraction==0) then
                x=ieee_value(0.0_real64,ieee_positive_inf)
            else
                x=ieee_value(0.0_real64,ieee_quiet_nan)
            end if
        else if(exponent==0) then
            x=real(fraction,real64)*2.0_real64**(-24)
        else
            x=(1024.0_real64+real(fraction,real64))*2.0_real64**(exponent-25)
        end if
        if(sign_bit==1) x=-x
    end function
end module mip_format
