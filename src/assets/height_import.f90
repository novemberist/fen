! Enger extras-Vertrag, keine erfundene glTF-Erweiterung und keine automatische Verfahrenswahl.
module height_import
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: json
    use :: height_maps
    implicit none
    private
    type, public :: height_parallax_settings
        integer :: min_steps=8,max_steps=32
        real(c_float) :: fade_start=8,fade_end=15
    end type
    public :: read_height_extras
contains
    subroutine read_height_extras(doc,node,p,encoding,wrap,path,texture,error,settings)
        type(json_document), intent(in) :: doc
        integer, intent(in) :: node
        type(height_assignment), intent(out) :: p
        integer, intent(out) :: encoding,texture
        logical, intent(out) :: wrap
        character(len=:), allocatable, intent(out) :: path,error
        type(height_parallax_settings), optional, intent(out) :: settings
        type(height_parallax_settings) :: selected
        character(len=:), allocatable :: name,text
        real(real64) :: value
        integer :: child,item,i
        p=height_assignment(); p%midlevel=1
        encoding=HEIGHT_R8; wrap=.true.; texture=-1; path=''
        error='Höhe: ungültige oder unbekannte parallax-extras (Version 1).'
        if(doc%kind(node)/=JSON_OBJECT) return
        child=doc%member(node,'version')
        if(doc%kind(child)/=JSON_NUMBER) return
        if(doc%number(child,-1.0_real64)/=1.0_real64) return
        child=doc%member(node,'source')
        if(doc%kind(child)/=JSON_STRING) return
        if(doc%string(child)/='file') return
        child=doc%first(node)
        do while(child/=0)
            name=doc%key(child)
            select case(name)
            case('version','source')
            case('path')
                if(doc%kind(child)/=JSON_STRING) return
                path=doc%string(child)
                if(len(path)==0.or.len(path)>1024) return
            case('texture')
                if(doc%kind(child)/=JSON_NUMBER) return
                value=doc%number(child,-1.0_real64)
                if(.not.ieee_is_finite(value)) return
                if(value<0.or.value>2147483646.0_real64) return
                if(value/=real(int(value),real64)) return
                texture=int(value)
            case('encoding')
                if(doc%kind(child)/=JSON_STRING) return
                text=doc%string(child)
                select case(text)
                case('r8'); encoding=HEIGHT_R8
                case('rg16'); encoding=HEIGHT_RG16
                case default; return
                end select
            case('wrap')
                if(doc%kind(child)/=JSON_TRUE.and.doc%kind(child)/=JSON_FALSE) return
                wrap=doc%kind(child)==JSON_TRUE
            case('scale','midlevel','depth','reference','min_steps','max_steps','fade_start','fade_end')
                if(doc%kind(child)/=JSON_NUMBER) return
                value=doc%number(child,-1.0_real64)
                if(.not.ieee_is_finite(value)) return
                select case(name)
                case('scale','depth')
                    if(value<0.or.value>1) return
                    p%scale=real(value,c_float)
                case('midlevel','reference')
                    if(value<0.or.value>1) return
                    p%midlevel=real(value,c_float)
                case('min_steps','max_steps')
                    if(value<4.or.value>32) return
                    if(value/=real(int(value),real64)) return
                    if(name=='min_steps') selected%min_steps=int(value)
                    if(name=='max_steps') selected%max_steps=int(value)
                case default
                    if(value<0.or.value>1000) return
                    if(name=='fade_start') selected%fade_start=real(value,c_float)
                    if(name=='fade_end') selected%fade_end=real(value,c_float)
                end select
            case('uv_scale','uv_offset')
                if(doc%kind(child)/=JSON_ARRAY.or.doc%count(child)/=2) return
                do i=1,2
                    item=doc%element(child,i-1)
                    if(doc%kind(item)/=JSON_NUMBER) return
                    value=doc%number(item,-1.0_real64)
                    if(.not.ieee_is_finite(value)) return
                    if(abs(value)>1024) return
                    if(name=='uv_scale') then
                        if(value<0.001_real64) return
                        p%uv_scale(i)=real(value,c_float)
                    else
                        p%uv_offset(i)=real(value,c_float)
                    end if
                end do
            case default
                return
            end select
            child=doc%next(child)
        end do
        if((len(path)>0).eqv.(texture>=0)) return
        ! Alte Schreibweisen bleiben ausschließlich Importalias; nicht doppelt angeben.
        if(doc%member(node,'scale')/=0.and.doc%member(node,'depth')/=0) return
        if(doc%member(node,'midlevel')/=0.and.doc%member(node,'reference')/=0) return
        if(doc%number(doc%member(node,'min_steps'),8.0_real64)> &
            doc%number(doc%member(node,'max_steps'),32.0_real64)) return
        if(doc%number(doc%member(node,'fade_start'),8.0_real64)>= &
            doc%number(doc%member(node,'fade_end'),15.0_real64)) return
        if(.not.valid_assignment(p)) return
        if(present(settings)) settings=selected
        error=''
    end subroutine
end module height_import
