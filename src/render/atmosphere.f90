! Ressourcenbesitzer des zuschaltbaren Atmosphärenwegs. Ohne Atmosphäre wird nichts angelegt.
module atmosphere
    use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_associated, c_float, c_loc, c_sizeof
    use :: compute, only: compute_kernel, compute_bindings, storage_texture, storage_buffer, upload_floats
    use :: pipelines, only: create_pipeline, create_screen_pipeline, create_sprite_pipeline, create_decal_pipeline
    use :: sdl3_gpu, only: sdl_release_gpu_texture, sdl_release_gpu_graphics_pipeline, sdl_release_gpu_buffer
    implicit none
    private
    public :: atmosphere_state, atmosphere_uniforms
    type, bind(C) :: atmosphere_uniforms
        real(c_float) :: sun(4), source(4), eye(4), forward(4), right(4), up(4)
        real(c_float) :: sky_diffuse(4,6)=0, cloud_base(4)=0
    end type
    type :: atmosphere_state
        type(compute_kernel) :: trans_kernel, multi_kernel, view_kernel, air_kernel
        type(c_ptr) :: transmission = c_null_ptr, multiple = c_null_ptr
        type(c_ptr) :: world_sky = c_null_ptr
        ! Haupt-/Fotoweg und Nebenansicht besitzen eigene kamerabezogene Tabellen.
        type(c_ptr) :: views(3,2) = c_null_ptr
        ! Deckend, Haut, Alpha, Haut-Alpha, addierend, Haut-addierend, Himmel, Partikel, Decal, Multiplikation.
        type(c_ptr) :: graphics(10) = c_null_ptr
        real(c_float) :: aerosol = -1.0_c_float
        logical :: failed = .false.
    contains
        procedure :: prepare
        procedure :: prepare_resources
        procedure :: release
    end type
contains
    subroutine prepare(self, device, command_buffer, sampler, color_format, depth_format, index, parameters, ok, radiance)
        class(atmosphere_state), intent(inout) :: self
        type(c_ptr), intent(in) :: device, command_buffer, sampler
        integer, intent(in) :: color_format, depth_format, index
        type(atmosphere_uniforms), intent(in), target :: parameters
        logical, intent(out) :: ok
        real(c_float), intent(in), optional :: radiance(4,512)
        type(compute_bindings) :: bindings
        call self%prepare_resources(device, color_format, depth_format, index, ok)
        if (.not. ok) return
        if(present(radiance)) call upload_floats(device,self%world_sky,reshape(radiance,[4*512]),command_buffer)
        bindings%samplers = sampler
        if (parameters%sun(4) /= self%aerosol) then
            bindings%write_textures(1)=self%transmission
            call self%trans_kernel%run(command_buffer,bindings,[32,8,1],c_loc(parameters),int(c_sizeof(parameters)))
            bindings%sampled(1)=self%transmission
            bindings%write_textures(1)=self%multiple
            call self%multi_kernel%run(command_buffer,bindings,[4,4,1],c_loc(parameters),int(c_sizeof(parameters)))
            self%aerosol=parameters%sun(4)
        end if
        bindings%sampled(1:2)=[self%transmission,self%multiple]
        bindings%write_textures(1)=self%views(1,index)
        call self%view_kernel%run(command_buffer,bindings,[24,14,1],c_loc(parameters),int(c_sizeof(parameters)))
        bindings%write_textures(1:2)=self%views(2:3,index)
        call self%air_kernel%run(command_buffer,bindings,[4,4,1],c_loc(parameters),int(c_sizeof(parameters)))
    end subroutine

    ! Kernels, Tabellen und Pipelines beim ersten Gebrauch, dazu die Tabellen der Ansicht index; ohne Befehlspuffer,
    ! damit sie auch vor dem Holen der Swapchain-Textur entstehen können (renderer, prepare_frame).
    subroutine prepare_resources(self, device, color_format, depth_format, index, ok)
        class(atmosphere_state), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: color_format, depth_format, index
        logical, intent(out) :: ok
        integer :: i
        ok = .false.
        if (self%failed) return
        if (.not. c_associated(self%transmission)) then
            call self%trans_kernel%load(device,'build/shaders/atmosphere_trans.comp.spv',[8,8,1],ok, &
                                       write_textures=1,uniforms=1)
            if (.not. ok) goto 900
            call self%multi_kernel%load(device,'build/shaders/atmosphere_multi.comp.spv',[8,8,1],ok, &
                                       samplers=1,write_textures=1,uniforms=1)
            if (.not. ok) goto 900
            call self%view_kernel%load(device,'build/shaders/atmosphere_view.comp.spv',[8,8,1],ok, &
                                       samplers=2,write_textures=1,uniforms=1)
            if (.not. ok) goto 900
            call self%air_kernel%load(device,'build/shaders/atmosphere_air.comp.spv',[8,8,1],ok, &
                                      samplers=2,write_textures=2,uniforms=1)
            if (.not. ok) goto 900
            self%world_sky=storage_buffer(device,4*512,drawable=.true.)
            if (.not. c_associated(self%world_sky)) goto 900
            self%transmission=storage_texture(device,[256,64,1])
            self%multiple=storage_texture(device,[32,32,1])
            if (.not. c_associated(self%transmission) .or. .not. c_associated(self%multiple)) goto 900
            self%graphics(1)=create_pipeline(device,color_format,color_format,depth_format,.false.,.false.,atmosphere=.true.)
            self%graphics(2)=create_pipeline(device,color_format,color_format,depth_format,.false.,.true.,atmosphere=.true.)
            self%graphics(3)=create_pipeline(device,color_format,color_format,depth_format,.true.,.false.,atmosphere=.true.)
            self%graphics(4)=create_pipeline(device,color_format,color_format,depth_format,.true.,.true.,atmosphere=.true.)
            self%graphics(5)=create_pipeline(device,color_format,color_format,depth_format,.true.,.false.,.true.,.true.)
            self%graphics(6)=create_pipeline(device,color_format,color_format,depth_format,.true.,.true.,.true.,.true.)
            self%graphics(7)=create_screen_pipeline(device,'build/shaders/atmosphere_sky.frag.spv',color_format, &
                                                  depth_format,samplers=4,uniform_buffers=2,storage_buffers=1,untouched_format=color_format)
            self%graphics(8)=create_sprite_pipeline(device,color_format,color_format,depth_format,atmosphere=.true.)
            self%graphics(9)=create_decal_pipeline(device,color_format,.false.,atmosphere=.true.)
            self%graphics(10)=create_decal_pipeline(device,color_format,.true.,atmosphere=.true.)
            do i=1,10
                if (.not. c_associated(self%graphics(i))) goto 900
            end do
        end if
        if (.not. c_associated(self%views(1,index))) then
            self%views(1,index)=storage_texture(device,[192,108,1])
            self%views(2,index)=storage_texture(device,[32,32,32])
            self%views(3,index)=storage_texture(device,[32,32,32])
            do i=1,3
                if (.not. c_associated(self%views(i,index))) goto 900
            end do
        end if
        ok=.true.
        return
900     continue
        call self%release(device)
        self%failed=.true.
        ok=.false.
        print '(a)', 'Atmosphäre nicht verfügbar: Compute/Texturen/Pipelines fehlen; bisheriger Himmel bleibt aktiv.'
    end subroutine

    subroutine release(self,device)
        class(atmosphere_state), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer :: i,j
        call self%trans_kernel%release(device)
        call self%multi_kernel%release(device)
        call self%view_kernel%release(device)
        call self%air_kernel%release(device)
        if(c_associated(self%transmission)) call sdl_release_gpu_texture(device,self%transmission)
        if(c_associated(self%multiple)) call sdl_release_gpu_texture(device,self%multiple)
        do j=1,2
            do i=1,3
                if(c_associated(self%views(i,j))) call sdl_release_gpu_texture(device,self%views(i,j))
            end do
        end do
        do i=1,10
            if(c_associated(self%graphics(i))) call sdl_release_gpu_graphics_pipeline(device,self%graphics(i))
        end do
        if(c_associated(self%world_sky)) call sdl_release_gpu_buffer(device,self%world_sky)
        self%world_sky=c_null_ptr
        self%transmission=c_null_ptr
        self%multiple=c_null_ptr
        self%views=c_null_ptr
        self%graphics=c_null_ptr
        self%aerosol=-1.0_c_float
        self%failed=.false.
    end subroutine
end module
