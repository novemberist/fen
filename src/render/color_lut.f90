! Besitzer der SDR-Look-Texturen. Nur beim Laden Transferarbeit, kein Eingriff in den Bildweg.
module color_lut
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_associated
    use, intrinsic :: iso_fortran_env, only: int64
    use :: color_lut_data, only: lut_data, read_lut
    use :: compute, only: storage_texture, upload_volume
    use :: sdl3_gpu, only: sdl_gpu_sampler_create_info, sdl_create_gpu_sampler, sdl_release_gpu_sampler, &
        sdl_release_gpu_texture, SDL_GPU_FILTER_LINEAR, SDL_GPU_FILTER_NEAREST, SDL_GPU_SAMPLERMIPMAPMODE_NEAREST, &
        SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
    implicit none
    private
    public :: lut_store, lut_binding
    integer, parameter, public :: MAX_COLOR_LUTS = 16 ! Voller Vorrat: Laden mit Fehler ablehnen.
    integer(int64), parameter, public :: COLOR_LUT_CPU_BYTES = 32_int64*1024*1024 ! Residente Rasterdaten.
    integer(int64), parameter, public :: COLOR_LUT_GPU_BYTES = 32_int64*1024*1024 ! Residente RGBA32F-Texel.
    ! Nur hold/release besitzt Referenzen. Wertkopien sind geliehene Bindungen, etwa im Fotoabschluss.
    type :: lut_binding
        logical :: indexed(2) = .false.
        integer :: handles(2) = -1, sizes(2) = 0
        type(c_ptr) :: textures(2) = c_null_ptr, samplers(2) = c_null_ptr
    contains
        procedure :: hold => hold_binding
        procedure :: release => release_binding
    end type
    type :: lut_entry
        type(lut_data) :: data
        character(len=:), allocatable :: path
        type(c_ptr) :: texture = c_null_ptr, sampler = c_null_ptr, device = c_null_ptr
        integer :: generation = 0, references = 0
        logical :: owner = .false.
    end type
    ! Nicht kopieren: dieser Typ besitzt GPU-Zeiger. Aufträge halten nur Kennungen samt retain/drop.
    type :: lut_store
        private
        type(lut_entry) :: entries(MAX_COLOR_LUTS)
    contains
        procedure :: load
        procedure :: remove
        procedure :: retain
        procedure :: drop
        procedure :: resolve
        procedure :: path_of
        procedure :: binding
        procedure :: usage
        procedure :: destroy
    end type
contains
    subroutine hold_binding(self, store, handles)
        class(lut_binding), intent(inout) :: self
        type(lut_store), intent(inout) :: store
        integer, intent(in) :: handles(2)
        integer :: i
        call self%release(store)
        do i = 1,2
            if (handles(i) == -1) cycle
            if (.not. store%retain(handles(i))) error stop "Farblook: ungültige Auftragsreferenz"
            self%handles(i) = handles(i)
            call store%binding(handles(i),self%textures(i),self%samplers(i),self%sizes(i),self%indexed(i))
        end do
    end subroutine

    subroutine release_binding(self, store)
        class(lut_binding), intent(inout) :: self
        type(lut_store), intent(inout) :: store
        integer :: i
        do i = 1,2
            call store%drop(self%handles(i))
        end do
        self%handles = -1; self%sizes = 0; self%indexed = .false.
        self%textures = c_null_ptr; self%samplers = c_null_ptr
    end subroutine

    integer function resolve(self, handle) result(slot)
        class(lut_store), intent(in) :: self
        integer, intent(in) :: handle
        slot = 0
        if (handle < 1) return
        slot = mod(handle-1,MAX_COLOR_LUTS)+1
        if (self%entries(slot)%generation /= (handle-1)/MAX_COLOR_LUTS+1 .or. &
            self%entries(slot)%references == 0) slot = 0
    end function

    subroutine usage(self, count, cpu_bytes, gpu_bytes)
        class(lut_store), intent(in) :: self
        integer, intent(out) :: count
        integer(int64), intent(out) :: cpu_bytes, gpu_bytes
        integer :: i
        count = 0; cpu_bytes = 0; gpu_bytes = 0
        do i = 1, MAX_COLOR_LUTS
            if (self%entries(i)%references == 0) cycle
            count = count+1
            cpu_bytes = cpu_bytes+self%entries(i)%data%bytes()
            if (c_associated(self%entries(i)%texture)) gpu_bytes = gpu_bytes+self%entries(i)%data%bytes()
        end do
    end subroutine

    ! Ohne Gerät nur CPU-Daten, wie andere Assetvorräte im Headless-Betrieb. Keine Kennung bei Fehlern.
    integer function load(self, device, path, error) result(handle)
        class(lut_store), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error
        type(lut_data) :: candidate
        type(c_ptr) :: texture, sampler
        type(sdl_gpu_sampler_create_info) :: info
        integer :: i, slot, count, n
        integer(int64) :: cpu_bytes, gpu_bytes, needed
        logical :: ok
        handle = -1; error = ''; slot = 0
        do i = 1, MAX_COLOR_LUTS
            if (self%entries(i)%references /= 0) cycle
            ! Generationen niemals umbrechen lassen: erschöpfte Plätze bleiben stillgelegt.
            if (self%entries(i)%generation >= (huge(handle)-MAX_COLOR_LUTS)/MAX_COLOR_LUTS) cycle
            slot = i; exit
        end do
        if (slot == 0) then
            error = 'LUT-Vorrat voll (höchstens 16, einschließlich gehaltener Aufträge)'; return
        end if
        call self%usage(count,cpu_bytes,gpu_bytes)
        call read_lut(path, candidate, error, COLOR_LUT_CPU_BYTES-cpu_bytes)
        if (len(error) /= 0) return
        needed = candidate%bytes()
        if (cpu_bytes+needed > COLOR_LUT_CPU_BYTES) then
            error = 'LUT-CPU-Vorrat überschreitet 32 MiB'; return
        end if
        if (c_associated(device)) then
            if (gpu_bytes+needed > COLOR_LUT_GPU_BYTES) then
                error = 'LUT-GPU-Vorrat überschreitet 32 MiB'; return
            end if
        end if
        texture = c_null_ptr; sampler = c_null_ptr
        if (c_associated(device)) then
            n = size(candidate%values,2)
            texture = storage_texture(device,[n,n,n])
            if (.not. c_associated(texture)) then
                error = 'LUT-3D-Textur konnte nicht angelegt werden'; return
            end if
            call upload_volume(device,texture,candidate%values,ok)
            if (.not. ok) then
                call sdl_release_gpu_texture(device,texture)
                error = 'LUT-Upload fehlgeschlagen'; return
            end if
            info%min_filter = merge(SDL_GPU_FILTER_NEAREST, SDL_GPU_FILTER_LINEAR, candidate%indexed)
            info%mag_filter = info%min_filter
            info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
            info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
            info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
            info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
            sampler = sdl_create_gpu_sampler(device,info)
            if (.not. c_associated(sampler)) then
                call sdl_release_gpu_texture(device,texture)
                error = 'LUT-Sampler konnte nicht angelegt werden'; return
            end if
        end if
        associate(entry => self%entries(slot))
            entry%data%indexed = candidate%indexed
            call move_alloc(candidate%values,entry%data%values)
            entry%generation = entry%generation+1
            entry%path = path
            entry%references = 1; entry%owner = .true.
            entry%device = device; entry%texture = texture; entry%sampler = sampler
            handle = (entry%generation-1)*MAX_COLOR_LUTS+slot
        end associate
    end function

    ! Besitzerreferenz genau einmal zurückgeben. Noch gehaltene Aufträge bleiben auflösbar.
    subroutine remove(self, handle)
        class(lut_store), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: slot
        slot = self%resolve(handle)
        if (slot == 0) return
        if (.not. self%entries(slot)%owner) return
        self%entries(slot)%owner = .false.
        call self%drop(handle)
    end subroutine

    logical function retain(self, handle) result(ok)
        class(lut_store), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: slot
        ok = .false.; slot = self%resolve(handle)
        if (slot == 0) return
        if (self%entries(slot)%references == huge(slot)) return
        self%entries(slot)%references = self%entries(slot)%references+1
        ok = .true.
    end function

    ! Jede erfolgreiche retain-Referenz genau einmal zurückgeben; owner wird nur über remove gelöst.
    subroutine drop(self, handle)
        class(lut_store), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: slot
        slot = self%resolve(handle)
        if (slot == 0) return
        associate(entry => self%entries(slot))
            if (entry%owner .and. entry%references == 1) return
            entry%references = entry%references-1
            if (entry%references > 0) return
            call release_entry(entry)
        end associate
    end subroutine

    function path_of(self, handle) result(path)
        class(lut_store), intent(in) :: self
        integer, intent(in) :: handle
        character(len=:), allocatable :: path
        integer :: slot
        path = ''; slot = self%resolve(handle)
        if (slot > 0) path = self%entries(slot)%path
    end function

    subroutine binding(self, handle, texture, sampler, n, indexed)
        class(lut_store), intent(in) :: self
        integer, intent(in) :: handle
        type(c_ptr), intent(out) :: texture, sampler
        integer, intent(out) :: n
        logical, optional, intent(out) :: indexed
        integer :: slot
        if (present(indexed)) indexed = .false.
        texture = c_null_ptr; sampler = c_null_ptr; n = 0
        slot = self%resolve(handle)
        if (slot == 0) return
        texture = self%entries(slot)%texture; sampler = self%entries(slot)%sampler
        n = size(self%entries(slot)%data%values,2)
        if (present(indexed)) indexed = self%entries(slot)%data%indexed
    end subroutine

    subroutine release_entry(entry)
        type(lut_entry), intent(inout) :: entry
        if (c_associated(entry%texture)) call sdl_release_gpu_texture(entry%device,entry%texture)
        if (c_associated(entry%sampler)) call sdl_release_gpu_sampler(entry%device,entry%sampler)
        call entry%data%clear()
        if (allocated(entry%path)) deallocate(entry%path)
        entry%texture = c_null_ptr; entry%sampler = c_null_ptr; entry%device = c_null_ptr
        entry%references = 0; entry%owner = .false.
    end subroutine

    ! Erst aufrufen, wenn keine Aufträge mehr leben; Generationen auch bei wiederholtem destroy erhalten.
    subroutine destroy(self)
        class(lut_store), intent(inout) :: self
        integer :: i
        do i = 1, MAX_COLOR_LUTS
            call release_entry(self%entries(i))
        end do
    end subroutine
end module color_lut
