! Area: render
! Echte Nachbearbeitung: erste Foto-Messung, Dunkelzeit, Impuls-Freeze, Methodenwechsel, EV-Grenzen, Messfenster.
program exposure_renderer_check
    use, intrinsic :: iso_c_binding, only: c_float,c_double,c_int8_t,c_int32_t
    use :: renderer, only: scene_renderer,camera_view,frame_scene,draw_batch
    use :: exposure_control, only: configure_exposure, configure_metering
    use :: platform, only: game_window
    use :: textures, only: texture_cache
    use :: light_probes, only: probe_grid
    use :: text_overlay, only: text_layer
    use :: images, only: decoded_image,decode_file
    use :: edge_filters, only: EDGE_OFF
    use :: sdl3_hints, only: sdl_set_hint, SDL_HINT_VIDEO_DRIVER
    implicit none
    type(game_window) :: window
    type(scene_renderer) :: painter
    type(texture_cache) :: textures
    type(probe_grid) :: probes
    type(text_layer) :: overlay
    type(frame_scene) :: scene
    type(camera_view) :: camera
    type(draw_batch), target :: empty_batches(0)
    real(c_float), target :: transforms(4,4,0)
    integer(c_int32_t), target :: order(0)
    real(c_double) :: expected,measured
    character(len=160) :: prefix
    character(len=20) :: pid
    integer :: frame
    logical :: ok
    write(pid,'(i0)') getpid()
    prefix='build/tmp/exposure_renderer_'//trim(pid)
    ! Ohne Fenster: Die Bilder sind dieselben, und kein Fenster erscheint auf dem Bildschirm.
    ok=sdl_set_hint(SDL_HINT_VIDEO_DRIVER,'offscreen')
    ok=window%open('Belichtungsabschluss prüfen',320,180,.true.,.true.)
    call require(ok,'Fenster/GPU')
    ok=painter%init(window,1,1)
    call require(ok,'Renderer')
    ok=textures%init(window%gpu_device())
    call require(ok,'Ersatztexturen')
    ok=probes%init(window%gpu_device())
    call require(ok,'Messpunktersatz')
    ok=overlay%init(window%gpu_device(),painter%color_target_format(),painter%depth_target_format(),textures%white())
    call require(ok,'Leere Textschicht')
    scene%batches=>empty_batches
    scene%transforms=>transforms
    scene%order=>order
    scene%probe_texture=probes%texture;scene%probe_field_texture=probes%field_texture
    scene%probe_sampler=probes%sampler
    scene%lights%sky=.false.
    scene%lights%ambient=0
    scene%lights%bloom_strength=0
    scene%lights%occlusion_strength=0
    scene%lights%edge_filter=EDGE_OFF
    scene%lights%reflection_strength=0
    scene%lights%volume_density=0
    scene%lights%tone_mapping=0
    scene%lights%auto_exposure=.true.
    scene%lights%exposure_least=2.0_c_float**(-12)
    scene%lights%exposure_most=2.0_c_float**20
    ok=configure_exposure(scene%lights%exposure_adaptation,[0.5_c_double,3.0_c_double,-12.0_c_double,20.0_c_double])
    call require(ok,'Neue Adaption aktivieren')
    call require(scene%lights%exposure_adaptation%metering==1,'Vorgabe nutzt Messfenster')
    call require(scene%lights%exposure_adaptation%low_share==0.3_c_float .and. &
        scene%lights%exposure_adaptation%high_share==0.9_c_float,'Vorgabefenster 0,3/0,9')
    call shot(1.0_c_float,'_first',320,180)
    measured=mean_of('_first')
    call require(abs(measured-0.09_c_double)<0.002_c_double,'Erstes Foto misst ohne vorhandene History')
    call shot(0.001_c_float,'_frozen',320,180)
    call require(mean_of('_frozen')<0.0002_c_double,'Zweites Foto hält die erste Belichtung')
    do frame=1,180
        ok=painter%draw(window,camera,scene,[0.001_c_float,0.001_c_float,0.001_c_float],overlay)
        call require(ok,'Bewegtes Bild')
    end do
    call shot(0.001_c_float,'_dark',320,180)
    expected=0.001_c_double*0.09_c_double/exp(log(0.001_c_double)*(1-exp(-1.0_c_double)))
    measured=mean_of('_dark')
    print '(a,2f12.8)', 'Belichtung nach 3 s Dunkelheit: Bild/Soll ',measured,expected
    call require(abs(measured-expected)<0.0005_c_double,'Echter Renderer folgt der Dunkelzeit')
    call shot(1.0_c_float,'_flash',160,90)
    call shot(0.001_c_float,'_after_flash',320,180)
    call same('_dark','_after_flash')
    scene%lights%exposure_adaptation%enabled=.false.
    call shot(0.001_c_float,'_legacy_photo',320,180)
    call same('_dark','_legacy_photo')
    scene%lights%exposure_adaptation%enabled=.true.
    scene%frame_seconds=0
    ok=painter%draw(window,camera,scene,[1.0_c_float,1.0_c_float,1.0_c_float],overlay)
    call require(ok,'Bewegtes Bild mit Dauer null')
    call shot(0.001_c_float,'_zero_time',320,180)
    call same('_dark','_zero_time')
    scene%lights%exposure_adaptation%maximum_ev=1
    call shot(0.001_c_float,'_bounded',320,180)
    call require(abs(mean_of('_bounded')-0.002_c_double)<0.0003_c_double,'EV-Obergrenze begrenzt den Automatikfaktor')
    ! Messfenster im echten Abschluss: Bei gleichmäßiger Fläche ist es das Mittel; Zeiten null übernehmen sofort.
    ok=configure_exposure(scene%lights%exposure_adaptation,[0.0_c_double,0.0_c_double,-12.0_c_double,20.0_c_double])
    call require(ok,'Sofortige Adaption')
    ok=configure_metering(scene%lights%exposure_adaptation,1.0_c_double,0.5_c_double,0.95_c_double)
    call require(ok,'Messfenster wählen')
    scene%frame_seconds=1.0_c_float/60
    ok=painter%draw(window,camera,scene,[0.01_c_float,0.01_c_float,0.01_c_float],overlay)
    call require(ok,'Bewegtes Bild mit Messfenster')
    call shot(0.01_c_float,'_window',320,180)
    call require(abs(mean_of('_window')-0.09_c_double)<0.002_c_double,'Messfenster einer gleichmäßigen Fläche')
    ! Ausdrückliches Mittel bleibt im neuen Weg verfügbar; dieselbe Fläche liefert dasselbe Zielgrau.
    ok=configure_metering(scene%lights%exposure_adaptation,0.0_c_double,0.3_c_double,0.9_c_double)
    call require(ok,'Mittel ausdrücklich wählen')
    ok=painter%draw(window,camera,scene,[0.01_c_float,0.01_c_float,0.01_c_float],overlay)
    call require(ok,'Bewegtes Bild mit Mittel')
    call shot(0.01_c_float,'_mean',320,180)
    call require(abs(mean_of('_mean')-0.09_c_double)<0.002_c_double,'Mittel einer gleichmäßigen Fläche')
    call painter%destroy(window)
    call overlay%destroy()
    call probes%destroy()
    call textures%destroy()
    call window%close()
    print '(a)', 'exposure_renderer_check: alle Prüfungen bestanden'
contains
    subroutine shot(value,suffix,width,height)
        real(c_float), intent(in) :: value
        character(len=*), intent(in) :: suffix
        integer, intent(in) :: width,height
        logical :: written
        written=painter%screenshot(window,camera,scene,[value,value,value],overlay,width,height,trim(prefix)//suffix//'.png')
        call require(written,'Foto '//suffix)
    end subroutine
    function mean_of(suffix) result(value)
        character(len=*), intent(in) :: suffix
        real(c_double) :: value
        type(decoded_image) :: image
        integer :: x,y,channel,level
        real(c_double) :: encoded,linear
        image=decode_file(trim(prefix)//suffix//'.png')
        call require(image%valid(),'Foto dekodieren')
        ! Assetmittel verwenden eine 2,2-Näherung; das Bildorakel dekodiert die tatsächliche sRGB-Kurve.
        value=0
        do y=1,image%height
            do x=1,image%width
                do channel=1,3
                    level=iand(int(image%rows(4*(x-1)+channel,y)),255)
                    encoded=real(level,c_double)/255
                    if(encoded<=0.04045_c_double) then
                        linear=encoded/12.92_c_double
                    else
                        linear=((encoded+0.055_c_double)/1.055_c_double)**2.4_c_double
                    end if
                    value=value+linear
                end do
            end do
        end do
        value=value/real(3*image%width*image%height,c_double)
        call image%release()
    end function
    subroutine same(first,second)
        character(len=*), intent(in) :: first,second
        integer(c_int8_t), allocatable :: a(:),b(:)
        integer :: unit,na,nb
        open(newunit=unit,file=trim(prefix)//first//'.png',access='stream',form='unformatted',status='old')
        inquire(unit=unit,size=na);allocate(a(na));read(unit) a;close(unit)
        open(newunit=unit,file=trim(prefix)//second//'.png',access='stream',form='unformatted',status='old')
        inquire(unit=unit,size=nb);allocate(b(nb));read(unit) b;close(unit)
        call require(na==nb,'Fotogröße gleich')
        call require(all(a==b),'History unverändert: '//first//' gegen '//second)
    end subroutine
    subroutine require(condition,label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if(condition) return
        print '(2a)', 'FEHLER: ',label
        error stop 1
    end subroutine
end program
