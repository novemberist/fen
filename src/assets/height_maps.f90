! Gemeinsame lineare Höhe, ohne GPU-Ressource und ohne Bildwirkung.
module height_maps
    use :: image_sources
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: images, only: decoded_image, decode_bytes
    implicit none
    private
    integer, parameter, public :: MAX_HEIGHT_SIDE = 2048, MAX_HEIGHT_SLOTS = 32
    integer(int64), parameter, public :: MAX_HEIGHT_CPU_BYTES = 134217728_int64 ! Fehler vor Anlage bei mehr als 128 MiB.
    integer, parameter, public :: HEIGHT_R8 = 0, HEIGHT_RG16 = 1, HEIGHT_FLOAT = 2
    integer, parameter, public :: HEIGHT_VERSION = 1
    integer(int64), parameter :: MAX_HEIGHT_FILE_BYTES = 34603008_int64 ! Begrenztes PNG einschließlich Metadaten.
    type, public :: height_data
        private
        real(c_float), allocatable :: values(:,:)
        character(len=:), allocatable :: source
        integer :: encoding = HEIGHT_FLOAT
        logical :: wrap = .true., approximate = .false.
    contains
        procedure :: valid => data_valid
        procedure :: width => data_width
        procedure :: rows => data_rows
        procedure :: key => data_key
        procedure :: sample64
        procedure :: sample32
    end type
    type, public :: height_assignment
        integer :: id = 0
        real(c_float) :: scale = 0, midlevel = 0.5_c_float
        real(c_float) :: uv_scale(2) = 1, uv_offset(2) = 0
    end type
    type :: height_slot
        type(height_data) :: data
        type(image_source) :: file
        integer :: generation = 0, holders = 0
        logical :: owner = .false.
    end type
    type, public :: height_pool
        private
        type(height_slot) :: slots(MAX_HEIGHT_SLOTS)
        ! Zählt jedes Veröffentlichen und Freigeben: Daran erkennt Parallax, dass es seine Stände neu bestimmen muss.
        integer :: change_count = 0
    contains
        procedure :: destroy => pool_destroy
        procedure :: publish, material_file, hold_files, release_files
        procedure :: resolve
        procedure :: retain
        procedure :: drop
        procedure :: remove
        procedure :: bytes => pool_bytes
        procedure :: count => pool_count
        procedure :: sample => pool_sample
        procedure :: copy => pool_copy
        procedure :: changes => pool_changes
        procedure :: wraps => pool_wraps
        procedure :: field => pool_field
    end type
    public :: evaluate_height64, evaluate_height32
    public :: height_from_float, height_from_png, height_from_file, valid_assignment, displacement64, displacement32
contains
    pure logical function data_valid(self) result(ok)
        class(height_data), intent(in) :: self
        ok = allocated(self%values)
    end function
    pure integer function data_width(self) result(n)
        class(height_data), intent(in) :: self
        n=0
        if(allocated(self%values)) n=size(self%values,1)
    end function
    pure integer function data_rows(self) result(n)
        class(height_data), intent(in) :: self
        n=0
        if(allocated(self%values)) n=size(self%values,2)
    end function
    ! Versionierter Schlüssel. Kein Plattenvorrat; künftige Treffer müssen zusätzlich die Daten vergleichen.
    function data_key(self) result(key)
        class(height_data), intent(in) :: self
        character(len=:), allocatable :: key
        character(len=100) :: label
        integer(int64) :: a,b
        integer :: x,y,n
        a=1; b=7
        if(self%valid()) then
            do y=1,self%rows()
                do x=1,self%width()
                    n=transfer(self%values(x,y),0_c_int32_t)
                    a=modulo(a*65599_int64+int(n,int64),2147483647_int64)
                    b=modulo(b*65521_int64+int(n,int64),2147483629_int64)
                end do
            end do
        end if
        write(label,'(3(i0,":"),2l1,2(":",z16.16))') self%width(),self%rows(),self%encoding, &
            self%wrap,self%approximate,a,b
        key='height-v1:'//trim(label)
        if(allocated(self%source)) key=key//':'//self%source
    end function
    subroutine height_from_float(input,source,wrap,data,error,approximate)
        real(c_float), intent(in) :: input(:,:)
        character(len=*), intent(in) :: source
        logical, intent(in) :: wrap
        type(height_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        logical, optional, intent(in) :: approximate
        integer :: status
        error='Höhe: Größe außerhalb 2..2048.'
        if(any(shape(input)<2).or.any(shape(input)>MAX_HEIGHT_SIDE)) return
        error='Höhe: nicht endliche Zahl.'
        if(.not.all(ieee_is_finite(input))) return
        error='Höhe: Werte außerhalb 0..1.'
        if(any(input<0).or.any(input>1)) return
        allocate(data%values(size(input,1),size(input,2)),stat=status)
        error='Höhe: Speicher nicht verfügbar.'
        if(status/=0) return
        data%values=input
        data%source=source
        data%wrap=wrap
        if(present(approximate)) data%approximate=approximate
        error=''
    end subroutine
    subroutine height_from_file(path,encoding,wrap,data,error)
        character(len=*), intent(in) :: path
        integer, intent(in) :: encoding
        logical, intent(in) :: wrap
        type(height_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        integer(c_int8_t), allocatable :: content(:)
        integer(int64) :: length
        integer :: u,status
        error='Höhe: PNG nicht lesbar.'
        open(newunit=u,file=path,access='stream',form='unformatted',status='old',action='read',iostat=status)
        if(status/=0) return
        inquire(unit=u,size=length)
        if(length<33.or.length>MAX_HEIGHT_FILE_BYTES) then
            close(u)
            error='Höhe: PNG-Dateigröße außerhalb des Budgets.'
            return
        end if
        allocate(content(int(length)),stat=status)
        if(status==0) read(u,iostat=status) content
        close(u)
        if(status/=0) return
        call height_from_png(content,path,encoding,wrap,data,error)
    end subroutine
    subroutine height_from_png(content,source,encoding,wrap,data,error)
        integer(c_int8_t), target, intent(in) :: content(:)
        character(len=*), intent(in) :: source
        integer, intent(in) :: encoding
        logical, intent(in) :: wrap
        type(height_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        type(decoded_image) :: image
        real(c_float), allocatable :: field(:,:)
        integer(int64) :: w,h
        integer :: i,x,y,status,kind
        error='Höhe: unbekannte Dekodierung.'
        if(encoding/=HEIGHT_R8.and.encoding/=HEIGHT_RG16) return
        error='Höhe: ungültiger PNG-Kopf oder Dateigröße.'
        if(size(content)<33.or.size(content,kind=int64)>MAX_HEIGHT_FILE_BYTES) return
        if(any(iand(int(content(:8)),255)/=[137,80,78,71,13,10,26,10])) return
        if(any(iand(int(content(9:16)),255)/=[0,0,0,13,73,72,68,82])) return
        if(iand(int(content(25)),255)/=8) return
        kind=iand(int(content(26)),255)
        if(kind/=0.and.kind/=2.and.kind/=4.and.kind/=6) return
        if(encoding==HEIGHT_RG16.and.kind/=2.and.kind/=6) return
        w=0; h=0
        do i=1,4
            w=256*w+int(iand(int(content(16+i)),255),int64)
            h=256*h+int(iand(int(content(20+i)),255),int64)
        end do
        error='Höhe: Größe außerhalb 2..2048.'
        if(w<2.or.h<2.or.w>MAX_HEIGHT_SIDE.or.h>MAX_HEIGHT_SIDE) return
        ! SDL liest die Zahlenbytes; keine Farbprofil- oder Gammaanwendung in diesem Adapter.
        image=decode_bytes(source,content)
        error='Höhe: PNG nicht dekodierbar.'
        if(.not.image%valid()) return
        if(image%width/=w.or.image%height/=h) then
            call image%release()
            return
        end if
        allocate(field(int(w),int(h)),stat=status)
        if(status/=0) then
            call image%release()
            error='Höhe: Speicher nicht verfügbar.'
            return
        end if
        do concurrent(y=1:int(h),x=1:int(w))
            block
                integer :: red,green
                red=iand(int(image%rows(4*(x-1)+1,y)),255)
                green=iand(int(image%rows(4*(x-1)+2,y)),255)
                if(encoding==HEIGHT_R8) then
                    field(x,y)=real(red,c_float)/255.0_c_float
                else
                    field(x,y)=real(256*red+green,c_float)/65535.0_c_float
                end if
            end block
        end do
        call image%release()
        call height_from_float(field,source,wrap,data,error)
        if(len(error)==0) data%encoding=encoding
    end subroutine
    pure logical function valid_assignment(p) result(ok)
        type(height_assignment), intent(in) :: p
        ok=.false.
        if(.not.all(ieee_is_finite([p%scale,p%midlevel,p%uv_scale,p%uv_offset]))) return
        if(p%scale<0.or.p%scale>1.or.p%midlevel<0.or.p%midlevel>1) return
        if(any(p%uv_scale<0.001_c_float).or.any(p%uv_scale>1024)) return
        if(any(abs(p%uv_offset)>1024)) return
        ok=.true.
    end function
    pure subroutine evaluate_height64(data,p,uv,h,d,d_min,d_max)
        type(height_data), intent(in) :: data
        type(height_assignment), intent(in) :: p
        real(real64), intent(in) :: uv(2)
        real(real64), intent(out) :: h,d,d_min,d_max
        h=data%sample64(uv*real(p%uv_scale,real64)+real(p%uv_offset,real64))
        call displacement64(h,p,d,d_min,d_max)
    end subroutine
    pure subroutine evaluate_height32(data,p,uv,h,d,d_min,d_max)
        type(height_data), intent(in) :: data
        type(height_assignment), intent(in) :: p
        real(c_float), intent(in) :: uv(2)
        real(c_float), intent(out) :: h,d,d_min,d_max
        h=data%sample32(uv*p%uv_scale+p%uv_offset)
        call displacement32(h,p,d,d_min,d_max)
    end subroutine
    pure subroutine displacement64(h,p,d,d_min,d_max)
        real(real64), intent(in) :: h
        type(height_assignment), intent(in) :: p
        real(real64), intent(out) :: d,d_min,d_max
        d=(h-real(p%midlevel,real64))*real(p%scale,real64)
        d_min=-real(p%midlevel,real64)*real(p%scale,real64)
        d_max=(1.0_real64-real(p%midlevel,real64))*real(p%scale,real64)
    end subroutine
    pure subroutine displacement32(h,p,d,d_min,d_max)
        real(c_float), intent(in) :: h
        type(height_assignment), intent(in) :: p
        real(c_float), intent(out) :: d,d_min,d_max
        d=(h-p%midlevel)*p%scale
        d_min=-p%midlevel*p%scale
        d_max=(1.0_c_float-p%midlevel)*p%scale
    end subroutine
    ! Normierte Texelmitten; Koordinaten vor Integerumwandlung begrenzen.
    pure function sample64(self,uv) result(h)
        class(height_data), intent(in) :: self
        real(real64), intent(in) :: uv(2)
        real(real64) :: h,q(2),pos(2),t(2),a,b
        integer :: base(2),ix(2),iy(2),extent(2)
        h=-1.0_real64
        if(.not.self%valid()) return
        if(.not.all(ieee_is_finite(uv))) return
        extent=shape(self%values)
        if(self%wrap) then
            q=modulo(uv,1.0_real64)
        else
            q=min(1.0_real64,max(0.0_real64,uv))
        end if
        pos=q*real(extent,real64)-0.5_real64
        base=floor(pos)
        t=pos-real(base,real64)
        ix=[base(1),base(1)+1]; iy=[base(2),base(2)+1]
        if(self%wrap) then
            ix=modulo(ix,extent(1))+1; iy=modulo(iy,extent(2))+1
        else
            ix=min(extent(1),max(1,ix+1)); iy=min(extent(2),max(1,iy+1))
        end if
        a=real(self%values(ix(1),iy(1)),real64)*(1.0_real64-t(1)) &
            +real(self%values(ix(2),iy(1)),real64)*t(1)
        b=real(self%values(ix(1),iy(2)),real64)*(1.0_real64-t(1)) &
            +real(self%values(ix(2),iy(2)),real64)*t(1)
        h=a*(1.0_real64-t(2))+b*t(2)
    end function
    ! Normierte Texelmitten; Koordinaten vor Integerumwandlung begrenzen.
    pure function sample32(self,uv) result(h)
        class(height_data), intent(in) :: self
        real(c_float), intent(in) :: uv(2)
        real(c_float) :: h,q(2),pos(2),t(2),a,b
        integer :: base(2),ix(2),iy(2),extent(2)
        h=-1.0_c_float
        if(.not.self%valid()) return
        if(.not.all(ieee_is_finite(uv))) return
        extent=shape(self%values)
        if(self%wrap) then
            q=modulo(uv,1.0_c_float)
        else
            q=min(1.0_c_float,max(0.0_c_float,uv))
        end if
        pos=q*real(extent,c_float)-0.5_c_float
        base=floor(pos)
        t=pos-real(base,c_float)
        ix=[base(1),base(1)+1]; iy=[base(2),base(2)+1]
        if(self%wrap) then
            ix=modulo(ix,extent(1))+1; iy=modulo(iy,extent(2))+1
        else
            ix=min(extent(1),max(1,ix+1)); iy=min(extent(2),max(1,iy+1))
        end if
        a=real(self%values(ix(1),iy(1)),c_float)*(1.0_c_float-t(1)) &
            +real(self%values(ix(2),iy(1)),c_float)*t(1)
        b=real(self%values(ix(1),iy(2)),c_float)*(1.0_c_float-t(1)) &
            +real(self%values(ix(2),iy(2)),c_float)*t(1)
        h=a*(1.0_c_float-t(2))+b*t(2)
    end function
    pure integer function resolve(self,id) result(slot)
        class(height_pool), intent(in) :: self
        integer, intent(in) :: id
        slot=0
        if(id<=0) return
        slot=modulo(id-1,MAX_HEIGHT_SLOTS)+1
        if(.not.self%slots(slot)%data%valid()) then
            slot=0
            return
        end if
        if((id-1)/MAX_HEIGHT_SLOTS/=self%slots(slot)%generation) slot=0
    end function
    pure function pool_bytes(self) result(n)
        class(height_pool), intent(in) :: self
        integer(int64) :: n
        integer :: i
        n=0
        do i=1,MAX_HEIGHT_SLOTS
            n=n+4_int64*self%slots(i)%data%width()*self%slots(i)%data%rows()
        end do
    end function
    pure integer function pool_count(self) result(n)
        class(height_pool), intent(in) :: self
        integer :: i
        n=0
        do i=1,MAX_HEIGHT_SLOTS
            if(self%slots(i)%data%valid()) n=n+1
        end do
    end function
    ! Die Fassung einer Materialhöhe bleibt unveränderlich, solange eine Regel
    ! oder die Rücknahme der laufenden Runde sie hält. Skripthöhen liegen getrennt.
    integer function material_file(self,path,old,observed,encoding,wrap) result(id)
        integer, intent(in) :: encoding
        logical, intent(in) :: wrap
        class(height_pool), intent(inout) :: self
        character(*), intent(in) :: path
        integer, intent(in) :: old
        type(image_source), intent(out) :: observed
        type(image_bytes), pointer :: bytes
        type(height_data) :: data
        character(:), allocatable :: error
        integer :: i,s
        s=self%resolve(old)
        if(s>0) then
            if(.not.allocated(self%slots(s)%file%path)) s=0
        end if
        if(s>0) then
            if(self%slots(s)%file%path/=path.or.self%slots(s)%data%encoding/=encoding.or. &
               (self%slots(s)%data%wrap.neqv.wrap)) s=0
        end if
        if(s>0) then
            bytes=>snapshot(path,self%slots(s)%file)
        else
            bytes=>snapshot(path)
        end if
        observed=bytes%source
        do i=1,MAX_HEIGHT_SLOTS
            associate(slot=>self%slots(i))
                if(.not.allocated(slot%file%path)) cycle
                if(slot%file%path/=path.or.slot%data%encoding/=encoding.or.(slot%data%wrap.neqv.wrap)) cycle
                if(slot%file%content%hash/=observed%content%hash.or.slot%file%content%length/=observed%content%length) cycle
                id=slot%generation*MAX_HEIGHT_SLOTS+i
                return
            end associate
        end do
        bytes=>snapshot(path,need_bytes=.true.)
        error='keine lesbare Höhenkarte'
        if(allocated(bytes%data)) call height_from_png(bytes%data,path,encoding,wrap,data,error)
        id=-1
        if(error=='') id=self%publish(data,error)
        if(id>0) then
            self%slots(self%resolve(id))%file=bytes%source
        else
            print '(3a)',path,': ',error
            if(s>0) id=old
        end if
    end function

    subroutine hold_files(self)
        class(height_pool), intent(inout) :: self
        integer :: i
        do i=1,MAX_HEIGHT_SLOTS
            if(allocated(self%slots(i)%file%path)) self%slots(i)%owner=.true.
        end do
    end subroutine

    subroutine release_files(self)
        class(height_pool), intent(inout) :: self
        integer :: i
        do i=1,MAX_HEIGHT_SLOTS
            if(.not.allocated(self%slots(i)%file%path)) cycle
            self%slots(i)%owner=.false.
            call collect(self,i)
        end do
    end subroutine

    integer function publish(self,data,error) result(id)
        class(height_pool), intent(inout) :: self
        type(height_data), intent(in) :: data
        character(len=:), allocatable, intent(out) :: error
        integer :: i,s,status
        id=-1; s=0
        error='Höhe: ungültiger Datensatz.'
        if(.not.data%valid()) return
        do i=1,MAX_HEIGHT_SLOTS
            if(self%slots(i)%data%valid()) cycle
            if(self%slots(i)%generation>(huge(id)-MAX_HEIGHT_SLOTS)/MAX_HEIGHT_SLOTS) cycle
            s=i
            exit
        end do
        error='Höhe: Vorrat oder 128-MiB-Grenze erreicht.'
        if(s==0) return
        if(self%bytes()+4_int64*data%width()*data%rows()>MAX_HEIGHT_CPU_BYTES) return
        allocate(self%slots(s)%data%values(data%width(),data%rows()),stat=status)
        error='Höhe: Speicher nicht verfügbar.'
        if(status/=0) return
        self%slots(s)%data%values=data%values
        self%slots(s)%data%source=data%source
        self%slots(s)%data%encoding=data%encoding
        self%slots(s)%data%wrap=data%wrap
        self%slots(s)%data%approximate=data%approximate
        self%slots(s)%owner=.true.
        self%slots(s)%holders=0
        id=self%slots(s)%generation*MAX_HEIGHT_SLOTS+s
        self%change_count=self%change_count+1
        error=''
    end function
    logical function retain(self,id) result(ok)
        class(height_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s=self%resolve(id); ok=.false.
        if(s==0) return
        if(self%slots(s)%holders==huge(0)) return
        self%slots(s)%holders=self%slots(s)%holders+1
        ok=.true.
    end function
    subroutine collect(self,s)
        class(height_pool), intent(inout) :: self
        integer, intent(in) :: s
        if(self%slots(s)%owner.or.self%slots(s)%holders>0) return
        self%slots(s)%data=height_data()
        self%slots(s)%file=image_source()
        self%slots(s)%generation=self%slots(s)%generation+1
        self%change_count=self%change_count+1
    end subroutine
    subroutine drop(self,id)
        class(height_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s=self%resolve(id)
        if(s==0) return
        self%slots(s)%holders=max(0,self%slots(s)%holders-1)
        call collect(self,s)
    end subroutine
    subroutine remove(self,id)
        class(height_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s=self%resolve(id)
        if(s==0) return
        self%slots(s)%owner=.false.
        call collect(self,s)
    end subroutine
    pure function pool_sample(self,id,uv) result(h)
        class(height_pool), intent(in) :: self
        integer, intent(in) :: id
        real(real64), intent(in) :: uv(2)
        real(real64) :: h
        integer :: s
        h=-1.0_real64
        s=self%resolve(id)
        if(s>0) h=self%slots(s)%data%sample64(uv)
    end function
    subroutine pool_destroy(self)
        class(height_pool), intent(inout) :: self
        integer :: i
        do i=1,MAX_HEIGHT_SLOTS
            if(.not.self%slots(i)%data%valid()) cycle
            self%slots(i)%owner=.false.
            self%slots(i)%holders=0
            call collect(self,i)
        end do
    end subroutine
    subroutine pool_copy(self,id,data)
        class(height_pool), intent(in) :: self
        integer, intent(in) :: id
        type(height_data), intent(out) :: data
        integer :: s
        s=self%resolve(id)
        if(s>0) data=self%slots(s)%data
    end subroutine
    pure integer function pool_changes(self) result(n)
        class(height_pool), intent(in) :: self
        n=self%change_count
    end function
    ! Ob die Höhe wiederholt (sonst Rand); falsch für ungültige Kennungen.
    pure logical function pool_wraps(self,id) result(wrap)
        class(height_pool), intent(in) :: self
        integer, intent(in) :: id
        integer :: s
        wrap=.false.
        s=self%resolve(id)
        if(s>0) wrap=self%slots(s)%data%wrap
    end function
    ! Kopie der Floattexel (Spalte, Zeile; oberste Zeile zuerst) für einen Upload; leer bei ungültiger Kennung.
    subroutine pool_field(self,id,values)
        class(height_pool), intent(in) :: self
        integer, intent(in) :: id
        real(c_float), allocatable, intent(out) :: values(:,:)
        integer :: s,status
        s=self%resolve(id)
        if(s==0) return
        allocate(values(self%slots(s)%data%width(),self%slots(s)%data%rows()),stat=status)
        if(status==0) values=self%slots(s)%data%values
    end subroutine
end module height_maps
