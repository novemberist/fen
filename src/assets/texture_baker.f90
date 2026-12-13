! Rezeptadapter auf der allgemeinen PNG-Dateischicht. Exakte GPU-Bytes bleiben neben den Austauschbildern.
module texture_baker
    use, intrinsic :: iso_c_binding, only: c_float,c_int8_t,c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64,real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: procedural_recipe, only: texture_recipe,recipe_key,valid_recipe,MAX_TEXTURE_SIDE
    use :: procedural_maps, only: texture_maps,make_maps,map_byte
    use :: mip_format, only: mip_layout,mip_header,mip_encode
    use :: json, only: json_document
    use :: baked_maps
    implicit none
    private
    public :: bake_recipe,load_baked_texture,cached_texture_maps
contains
    subroutine pack_recipe(r,width,height,m,s)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width,height
        type(texture_maps), intent(in) :: m
        type(baked_set), intent(out) :: s
        integer :: x,y,k,n,count,status
        integer(c_int8_t), allocatable :: raw(:)
        integer(c_int32_t) :: bits
        real(c_float) :: v
        s%kind='procedural-pbr'
        s%source=recipe_key(r,width,height)
        s%algorithm='procedural-v1'
        s%metadata='{"emission":['//float_text(r%emission(1))//','//float_text(r%emission(2))// &
            ','//float_text(r%emission(3))//']}'
        s%width=width
        s%height=height
        if(allocated(m%albedo_mips).and.allocated(m%normal_mips).and.allocated(m%surface_mips)) then
            ! Fünf verlustfreie Rollen statt sechs PNG-Kopien plus Mips; auch bei 2048² unter 256 MiB temporär.
            s%kind='procedural-pbr-mips'
            allocate(s%maps(5))
            s%maps(1)%role='albedo-linear';s%maps(1)%format='fmip-linear'
            call mip_encode(width,height,1,2,reshape(m%albedo,[4*width*height]),s%maps(1)%file_bytes,status)
            s%maps(2)%role='height-exact';s%maps(2)%format='fmip-f32-le'
            allocate(raw(4*width*height))
            n=0
            do y=1,height
                do x=1,width
                    bits=transfer(m%height(x,y),bits)
                    do k=1,4
                        n=n+1;raw(n)=int(modulo(int(ibits(bits,8*(k-1),8))+128,256)-128,c_int8_t)
                    end do
                end do
            end do
            if(status==0) call mip_encode(width,height,1,2,raw,s%maps(2)%file_bytes,status)
            deallocate(raw)
            if(status==0) then
                s%maps(3)%role='albedo-mips';s%maps(3)%format='fmip-srgb';s%maps(3)%file_bytes=m%albedo_mips
                s%maps(4)%role='normal-mips';s%maps(4)%format='fmip-linear';s%maps(4)%file_bytes=m%normal_mips
                s%maps(5)%role='surface-mips';s%maps(5)%format='fmip-linear';s%maps(5)%file_bytes=m%surface_mips
                return
            end if
            ! Außerhalb des FMIP-Formats (über 8192 je Achse): derselbe Weg wie ohne Mips.
            deallocate(s%maps)
            s%kind='procedural-pbr'
        end if
        allocate(s%maps(6+merge(1,0,allocated(m%emission))))
        s%maps(1)=baked_map('albedo-linear','rgba8-linear',m%albedo)
        s%maps(2)=baked_map('normal','rgba8-unorm',m%normal)
        s%maps(3)=baked_map('surface','rgba8-ao-rough-metal-emission',m%surface)
        s%maps(4)%role='height'
        s%maps(4)%format='rg8-u16be'
        allocate(s%maps(4)%pixels(4,width,height))
        s%maps(4)%pixels=-1_c_int8_t
        s%maps(5)%role='height-exact'
        s%maps(5)%format='rgba8-f32-le'
        allocate(s%maps(5)%pixels(4,width,height))
        do y=1,height
            do x=1,width
                n=nint(m%height(x,y)*65535)
                s%maps(4)%pixels(1,x,y)=int(modulo(n/256+128,256)-128,c_int8_t)
                s%maps(4)%pixels(2,x,y)=int(modulo(n+128,256)-128,c_int8_t)
                s%maps(4)%pixels(3,x,y)=0
                bits=transfer(m%height(x,y),bits)
                do k=1,4
                    n=int(ibits(bits,8*(k-1),8))
                    s%maps(5)%pixels(k,x,y)=int(modulo(n+128,256)-128,c_int8_t)
                end do
            end do
        end do
        s%maps(6)=baked_map('albedo','rgba8-srgb',m%albedo)
        do y=1,height
            do x=1,width
                do k=1,3
                    v=real(iand(int(m%albedo(k,x,y)),255),c_float)/255
                    if(v<=0.0031308_c_float) then
                        v=12.92_c_float*v
                    else
                        v=1.055_c_float*v**(1.0_c_float/2.4_c_float)-0.055_c_float
                    end if
                    s%maps(6)%pixels(k,x,y)=map_byte(v)
                end do
            end do
        end do
        if(allocated(m%emission)) s%maps(7)=baked_map('emission','rgba8-linear',m%emission)
    end subroutine

    function float_text(v) result(text)
        real(c_float), intent(in) :: v
        character(len=:), allocatable :: text
        character(len=32) :: buffer
        write(buffer,'(es24.16e3)') v
        text=trim(adjustl(buffer))
    end function

    function bake_recipe(r,width,height,path) result(ok)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width,height
        character(len=*), intent(in) :: path
        logical :: ok
        type(texture_maps) :: m
        type(baked_set) :: s
        ok=.false.
        if(.not.valid_recipe(r).or..not.baked_path(path)) return
        call make_maps(r,width,height,m)
        if(.not.allocated(m%height)) return
        call pack_recipe(r,width,height,m,s)
        ok=write_baked_set(path,s)
    end function

    subroutine load_baked_texture(path,m,emission,key,ok,diagnostic)
        use :: json, only: json_document
        character(len=*), intent(in) :: path
        type(texture_maps), intent(out) :: m
        real(c_float), intent(out) :: emission(3)
        character(len=:), allocatable, intent(out) :: key
        logical, intent(out) :: ok
        type(baked_diagnostic), optional, intent(out) :: diagnostic
        type(baked_diagnostic) :: details
        type(baked_set) :: s
        type(json_document) :: doc
        character(len=:), allocatable :: error
        type(mip_layout) :: layout
        integer :: i,item,x,y,k,count,status,levels
        integer(c_int32_t) :: bits
        call read_baked_set(path,s,ok,diagnostic=details)
        emission=0
        key=''
        if(ok) call unpack_content()
        if(present(diagnostic)) diagnostic=details
    contains
        subroutine unpack_content()
            ok=.false.
            details%reason='Satzart ist nicht procedural-pbr'
            if(s%kind/='procedural-pbr'.and.s%kind/='procedural-pbr-mips') return
            details%reason='Größe, Atlasraster oder Kartenanzahl passt nicht zum PBR-Satz'
            if(s%width>MAX_TEXTURE_SIDE.or.s%height>MAX_TEXTURE_SIDE.or.s%width<2.or.s%height<2) return
            if(s%columns/=1.or.s%rows/=1) return
            if(s%kind=='procedural-pbr-mips') then
                call unpack_mip_content(s,m,emission,key,ok)
                if(ok) details%reason='kein Lesefehler'
                return
            end if
            count=size(s%maps)
            if(count<6.or.count>7) return
            do i=1,count
                if(.not.allocated(s%maps(i)%pixels)) return
            end do
            details%reason='Kartenrollen oder Formate passen nicht zum PBR-Vertrag'
            if(s%maps(1)%role/='albedo-linear'.or.s%maps(1)%format/='rgba8-linear') return
            if(s%maps(2)%role/='normal'.or.s%maps(2)%format/='rgba8-unorm') return
            if(s%maps(3)%role/='surface'.or.s%maps(3)%format/='rgba8-ao-rough-metal-emission') return
            if(s%maps(4)%role/='height'.or.s%maps(4)%format/='rg8-u16be') return
            if(s%maps(5)%role/='height-exact'.or.s%maps(5)%format/='rgba8-f32-le') return
            if(s%maps(6)%role/='albedo'.or.s%maps(6)%format/='rgba8-srgb') return
            call doc%parse(s%metadata,error)
            details%reason='Emissionsmetadaten sind kein gültiges JSON: '//error
            if(len(error)>0) return
            item=doc%member(doc%root(),'emission')
            details%reason='Emissionsfarbe braucht genau drei Werte im Bereich 0..1'
            if(doc%count(item)/=3) return
            do i=1,3
                emission(i)=real(doc%number(doc%element(item,i-1),-1.0_real64),c_float)
            end do
            if(.not.all(ieee_is_finite(emission))) return
            if(any(emission<0).or.any(emission>1)) return
            allocate(m%height(s%width,s%height))
            do y=1,s%height
                do x=1,s%width
                    bits=0_c_int32_t
                    do k=1,4
                        bits=ior(bits,shiftl(iand(int(s%maps(5)%pixels(k,x,y),c_int32_t),255_c_int32_t),8*(k-1)))
                    end do
                    m%height(x,y)=transfer(bits,0.0_c_float)
                end do
            end do
            details%reason='Exakte Höhe enthält ungültige Floatwerte oder Werte außerhalb 0..1'
            if(.not.all(ieee_is_finite(m%height))) return
            if(any(m%height<0).or.any(m%height>1)) return
            call move_alloc(s%maps(1)%pixels,m%albedo)
            call move_alloc(s%maps(2)%pixels,m%normal)
            call move_alloc(s%maps(3)%pixels,m%surface)
            if(count==7) then
                details%reason='Emissionskarte hat eine falsche Rolle oder ein falsches Format'
                if(s%maps(7)%role/='emission'.or.s%maps(7)%format/='rgba8-linear') return
                call move_alloc(s%maps(7)%pixels,m%emission)
            end if
            key=s%source
            ok=.true.
            details%reason='kein Lesefehler'
        end subroutine unpack_content
    end subroutine load_baked_texture

    subroutine unpack_mip_content(s,m,emission,key,ok)
        type(baked_set), intent(inout) :: s
        type(texture_maps), intent(out) :: m
        real(c_float), intent(out) :: emission(3)
        character(len=:), allocatable, intent(out) :: key
        logical, intent(out) :: ok
        type(mip_layout) :: layout
        type(json_document) :: doc
        character(len=:), allocatable :: error
        integer :: i,k,x,y,at,status,levels,item,header(5)
        integer(c_int32_t) :: bits
        character(len=16), parameter :: roles(5)=[character(len=16):: &
            'albedo-linear','height-exact','albedo-mips','normal-mips','surface-mips']
        character(len=16), parameter :: formats(5)=[character(len=16):: &
            'fmip-linear','fmip-f32-le','fmip-srgb','fmip-linear','fmip-linear']
        ok=.false.;key='';emission=0;levels=0
        if(size(s%maps)/=5) return
        do i=1,5
            if(s%maps(i)%role/=trim(roles(i)).or.s%maps(i)%format/=trim(formats(i))) return
            if(.not.allocated(s%maps(i)%file_bytes)) return
            call mip_header(s%maps(i)%file_bytes,int(size(s%maps(i)%file_bytes),int64),layout,status)
            if(status/=0.or.layout%width/=s%width.or.layout%height/=s%height) return
            if(layout%color_space/=merge(1,2,i==3)) return
            if(i<=2.and.layout%levels/=1) return
            if(i==3) levels=layout%levels
            if(i>3.and.layout%levels/=levels) return
            header(i)=layout%header_bytes
        end do
        call doc%parse(s%metadata,error)
        if(len(error)>0) return
        item=doc%member(doc%root(),'emission')
        if(doc%count(item)/=3) return
        do i=1,3
            emission(i)=real(doc%number(doc%element(item,i-1),-1.0_real64),c_float)
        end do
        if(.not.all(ieee_is_finite(emission)).or.any(emission<0).or.any(emission>1)) return
        allocate(m%height(s%width,s%height),m%albedo(4,s%width,s%height))
        allocate(m%normal(4,s%width,s%height),m%surface(4,s%width,s%height))
        m%albedo=reshape(s%maps(1)%file_bytes(header(1)+1:),[4,s%width,s%height])
        m%normal=reshape(s%maps(4)%file_bytes(header(4)+1:header(4)+4*s%width*s%height),[4,s%width,s%height])
        m%surface=reshape(s%maps(5)%file_bytes(header(5)+1:header(5)+4*s%width*s%height),[4,s%width,s%height])
        at=header(2)
        do y=1,s%height
            do x=1,s%width
                bits=0
                do k=1,4
                    at=at+1;bits=ior(bits,shiftl(iand(int(s%maps(2)%file_bytes(at),c_int32_t),255_c_int32_t),8*(k-1)))
                end do
                m%height(x,y)=transfer(bits,0.0_c_float)
            end do
        end do
        if(.not.all(ieee_is_finite(m%height)).or.any(m%height<0).or.any(m%height>1)) return
        call move_alloc(s%maps(3)%file_bytes,m%albedo_mips)
        call move_alloc(s%maps(4)%file_bytes,m%normal_mips);call move_alloc(s%maps(5)%file_bytes,m%surface_mips)
        key=s%source;ok=.true.
    end subroutine

    ! Backt die Karten eines Rezepts.
    subroutine cached_texture_maps(r,width,height,m)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width,height
        type(texture_maps), intent(out) :: m
        call make_maps(r,width,height,m)
    end subroutine
end module texture_baker
