! Area: sky
! GPU-Tabellen gegen direkte Double-Integration; kein Renderer-/Spielzustand als Orakel.
program atmosphere_gpu_check
    use, intrinsic :: iso_c_binding, only: c_associated,c_bool,c_float,c_double,c_ptr,c_loc,c_sizeof
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: atmosphere, only: atmosphere_state,atmosphere_uniforms
    use :: atmosphere_reference, only: earth_transmission,earth_single_scattering,earth_multiple_scattering
    use :: compute, only: compute_bindings,download_volume,storage_texture
    use :: pipelines, only: create_sampler,supported_depth_format
    use :: sdl3_gpu
    use :: sdl3_init, only: SDL_INIT_VIDEO,sdl_init,sdl_quit
    use :: sdl3_stdinc, only: f_c_str
    implicit none
    type(atmosphere_state) :: air
    type(atmosphere_uniforms), target :: parameters
    type(compute_bindings) :: bindings
    type(c_ptr) :: device,commands,sampler,refined,refined_trans
    real(c_float), allocatable :: dense(:,:,:,:)
    real(c_float), allocatable :: trans(:,:,:,:),view(:,:,:,:),fine(:,:,:,:),volume(:,:,:,:)
    real(c_double) :: expected(3),d(3),sun(3),mu,h,v,e,az,error,worst,convergence
    logical :: ok
    logical(c_bool) :: submitted
    integer :: failures,x,y,i,case_number,depth_format
    failures=0
    if(.not.sdl_init(SDL_INIT_VIDEO)) stop 1
    device=sdl_create_gpu_device(SDL_GPU_SHADERFORMAT_SPIRV,.true._c_bool,f_c_str('vulkan'))
    if(.not.c_associated(device)) stop 1
    sampler=create_sampler(device)
    depth_format=supported_depth_format(device)
    allocate(trans(4,256,64,1),view(4,192,108,1),fine(4,192,108,1),volume(4,32,32,32))
    parameters%sun=[1.0_c_float,0.0_c_float,0.0_c_float,1.0_c_float]
    parameters%source=[1.0_c_float,1.0_c_float,1.0_c_float,1.0_c_float]
    ! Ohne Bodenrückwurf/Mehrfachquelle für das unabhängige Einzelstreuungsorakel.
    parameters%eye=[0.001_c_float,32.0_c_float,0.0_c_float,0.0_c_float]
    parameters%forward=[0.0_c_float,0.0_c_float,-1.0_c_float,0.0_c_float]
    parameters%right=[1.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float]
    parameters%up=[0.0_c_float,1.0_c_float,0.0_c_float,0.0_c_float]
    commands=sdl_acquire_gpu_command_buffer(device)
    call air%prepare(device,commands,sampler,SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT,depth_format,1,parameters,ok)
    call check(ok,'Anlage aller Atmosphärenressourcen und Varianten')
    if(.not.ok) stop 1
    submitted=sdl_submit_gpu_command_buffer(commands)
    call check(logical(submitted),'Abgabe der Tabellen')
    call download_volume(device,air%transmission,trans)
    worst=0
    do y=1,64,9
        h=max(1.0_c_double,100000.0_c_double*((y-1)/63.0_c_double)**2)
        do x=130,256,9
            v=2*(x-1)/255.0_c_double-1
            mu=v*v
            expected=earth_transmission(h,mu,1.0_c_double,8192)
            worst=max(worst,maxval(abs(real(trans(:3,x,y,1),c_double)-expected)))
        end do
    end do
    print '(a,f10.6)', 'Atmosphäre: größter Transmissionsfehler ',worst
    call check(worst<0.025_c_double,'T gegen direktes CPU-Säulenintegral')
    ! Doppeltes Raster minus eins enthält die alten Texelorte exakt; vierfache Quadratur.
    refined=storage_texture(device,[511,127,1])
    allocate(dense(4,511,127,1))
    bindings%write_textures(1)=refined
    parameters%source(4)=4
    commands=sdl_acquire_gpu_command_buffer(device)
    call air%trans_kernel%run(commands,bindings,[64,16,1],c_loc(parameters),int(c_sizeof(parameters)))
    submitted=sdl_submit_gpu_command_buffer(commands)
    call download_volume(device,refined,dense)
    convergence=0
    do y=1,64
        do x=130,256
            convergence=max(convergence,maxval(abs(real(trans(:3,x,y,1)-dense(:3,2*x-1,2*y-1,1),c_double))))
        end do
    end do
    print '(a,f10.6)', 'Atmosphäre: T-Raster/Quadraturänderung ',convergence
    call check(convergence<0.025_c_double,'Transmission bei doppeltem Raster und vierfacher Quadratur')
    call sdl_release_gpu_texture(device,refined)
    deallocate(dense)
    call check(all(ieee_is_finite(trans)) .and. all(trans>=0) .and. all(trans<=1),'T endlich im Einheitsintervall')
    call download_volume(device,air%multiple,volume(:,:,:,1:1))
    call check(all(ieee_is_finite(volume(:,:,:,1:1))) .and. all(volume(:,:,:,1:1)>=0),'Mehrfachstreuung endlich und nicht negativ')
    worst=0
    do i=1,3
        x=17+5*(i-1)
        y=2+2*(i-1)
        h=max(1.0_c_double,100000.0_c_double*((y-1)/31.0_c_double)**2)
        mu=2*(x-1)/31.0_c_double-1
        expected=earth_multiple_scattering(h,mu,1.0_c_double,0.0_c_double)
        worst=max(worst,maxval(abs(real(volume(:3,x,y,1),c_double)-expected))/max(0.002_c_double,maxval(expected)))
    end do
    print '(a,f10.6)', 'Atmosphäre: Mehrfachquelle gegen CPU ',worst
    call check(worst<0.25_c_double,'Mehrfachquelle gegen feinere unabhängige CPU-Quadratur')
    bindings%samplers=sampler
    bindings%sampled(1:2)=[air%transmission,air%multiple]
    worst=0
    convergence=0
    do case_number=1,3
        e=real(case_number-1,c_double)*0.4_c_double-0.035_c_double
        sun=[cos(e),sin(e),0.0_c_double]
        parameters%sun(:3)=real(sun,c_float)
        parameters%source(4)=1
        commands=sdl_acquire_gpu_command_buffer(device)
        bindings%write_textures(1)=air%views(1,1)
        call air%view_kernel%run(commands,bindings,[24,14,1],c_loc(parameters),int(c_sizeof(parameters)))
        submitted=sdl_submit_gpu_command_buffer(commands)
        call download_volume(device,air%views(1,1),view)
        parameters%source(4)=4
        commands=sdl_acquire_gpu_command_buffer(device)
        call air%view_kernel%run(commands,bindings,[24,14,1],c_loc(parameters),int(c_sizeof(parameters)))
        submitted=sdl_submit_gpu_command_buffer(commands)
        call download_volume(device,air%views(1,1),fine)
        call check(all(ieee_is_finite(view)) .and. all(view>=0),'Himmelsansicht endlich und positiv')
        do i=1,4
            x=1+(i-1)*48
            y=65+(i-1)*12
            az=((x-1)/191.0_c_double*2-1)*acos(-1.0_c_double)
            v=(y-1)/107.0_c_double*2-1
            e=v*v*acos(-1.0_c_double)*0.5_c_double
            d=[cos(e)*cos(az),sin(e),cos(e)*sin(az)]
            expected=acos(-1.0_c_double)*earth_single_scattering(1.0_c_double,d,sun,1.0_c_double,1024)
            error=maxval(abs(real(view(:3,x,y,1),c_double)-expected))/max(0.01_c_double,maxval(expected))
            worst=max(worst,error)
            convergence=max(convergence,maxval(abs(real(view(:3,x,y,1)-fine(:3,x,y,1),c_double)))/ &
                max(0.01_c_double,maxval(expected)))
        end do
    end do
    print '(a,f10.6,a,f10.6)', 'Atmosphäre: Himmelsfehler ',worst,', Quadraturänderung ',convergence
    call check(worst<0.15_c_double,'Himmel gegen unabhängige CPU-Integration')
    call check(convergence<0.08_c_double,'48/192 Himmelsproben konvergieren')
    call download_volume(device,air%views(3,1),volume)
    call check(all(abs(volume(:,:,:,1)-1)<1e-6_c_float),'Luft-T bei Entfernung null ist eins')
    call check(all(ieee_is_finite(volume)) .and. all(volume>=0) .and. all(volume<=1),'Luft-T endlich und begrenzt')
    call check(all(volume(:,:,:,2:32)<=volume(:,:,:,1:31)+1e-5_c_float),'Luft-T fällt monoton mit Entfernung')
    call download_volume(device,air%views(2,1),volume)
    call check(all(abs(volume(:,:,:,1))<1e-6_c_float),'Luft-L bei Entfernung null ist null')
    ! Luft: gleichzeitige Verdopplung des Winkelrasters und vierfache Segmentquadratur.
    parameters%sun(:3)=[1.0_c_float,0.0_c_float,0.0_c_float]
    parameters%source(4)=1
    commands=sdl_acquire_gpu_command_buffer(device)
    bindings%write_textures(1:2)=air%views(2:3,1)
    call air%air_kernel%run(commands,bindings,[4,4,1],c_loc(parameters),int(c_sizeof(parameters)))
    submitted=sdl_submit_gpu_command_buffer(commands)
    call download_volume(device,air%views(2,1),volume)
    refined=storage_texture(device,[63,63,32])
    refined_trans=storage_texture(device,[63,63,32])
    allocate(dense(4,63,63,32))
    parameters%source(4)=4
    commands=sdl_acquire_gpu_command_buffer(device)
    bindings%write_textures(1:2)=[refined,refined_trans]
    call air%air_kernel%run(commands,bindings,[8,8,1],c_loc(parameters),int(c_sizeof(parameters)))
    submitted=sdl_submit_gpu_command_buffer(commands)
    call download_volume(device,refined,dense)
    convergence=0
    do y=1,32
        do x=1,32
            convergence=max(convergence,maxval(abs(real(volume(:3,x,y,:)-dense(:3,2*x-1,2*y-1,:),c_double))))
        end do
    end do
    print '(a,f10.6)', 'Atmosphäre: Luft-Raster/Quadraturänderung ',convergence
    call check(convergence<0.02_c_double,'Luft bei doppeltem Winkelraster und vierfacher Quadratur')
    call sdl_release_gpu_texture(device,refined)
    call sdl_release_gpu_texture(device,refined_trans)
    deallocate(dense)
    call air%release(device)
    call air%release(device)
    call sdl_release_gpu_sampler(device,sampler)
    call sdl_destroy_gpu_device(device)
    call sdl_quit()
    if(failures>0) stop 1
    print '(a)', 'atmosphere_gpu_check: alle Prüfungen bestanden'
contains
    subroutine check(condition,label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if(condition) return
        failures=failures+1
        print '(2a)', 'FEHLER: ',label
    end subroutine
end program
