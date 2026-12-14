! Area: materials
! Ausrechenbare Bilder, periodische Ränder, Grenzwerte und echte Stücke auf 1/4 Threads.
program derived_maps_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: derived_maps, only: derived_options, bounded_options, derive_maps, derived_key
    use :: parallel, only: set_thread_count, chunk_count
    implicit none
    type(derived_options) :: p, bounded
    integer(c_int8_t), allocatable :: pixels(:, :, :), normal(:, :, :), surface(:, :, :), &
                                                other_normal(:, :, :), other_surface(:, :, :)
    integer :: x, y, level, failures
    real(c_float) :: slope, length
    failures = 0
    allocate (pixels(4,16,16))
    pixels = 76_c_int8_t
    pixels(4,:,:) = -1_c_int8_t
    p%normal = .true.
    p%surface = .true.
    call derive_maps(pixels,p,normal,surface)
    call check('flach: x/y=128, z=255 (Quantisierung von 0,0,1)', &
               all(normal(1:2,:,:) == int(-128,c_int8_t)) .and. all(normal(3,:,:) == -1_c_int8_t))
    call check('Metall standardmäßig null',all(surface(3,:,:) == 0_c_int8_t))
    call check('Deckkraft der Karte immer voll, auch bei transparentem Quellbild',all(surface(4,:,:) == -1_c_int8_t))
    call check('ohne Verdeckung Oberfläche R exakt weiß',all(surface(1,:,:)==-1_c_int8_t))
    p%lightmap_occlusion = .true.
    call derive_maps(pixels,p,other_normal,other_surface)
    call check('flache Höhe bleibt ohne Verdeckung',all(other_surface(1,:,:)==-1_c_int8_t))
    call check('Verdeckung ändert keine Normalen/Rauheit/Metall',all(normal==other_normal) &
        .and. all(surface(2:4,:,:)==other_surface(2:4,:,:)))
    pixels(1:3,8,8) = 0_c_int8_t
    call derive_maps(pixels,p,other_normal,other_surface)
    call check('Vertiefung trägt Verdeckung, mindestens ein Viertel', &
        iand(int(other_surface(1,8,8)),255)<255 .and. all(iand(int(other_surface(1,:,:)),255)>=64))
    p%lightmap_relief = 1.0_c_float
    bounded = p
    bounded%lightmap_relief = 0.0_c_float
    call check('Relief allein teilt dieselben Kartenbytes/Keys',derived_key('image',p)==derived_key('image',bounded))
    bounded%lightmap_occlusion = .false.
    call check('Verdeckung hat eigenen Cachekey',derived_key('image',p)/=derived_key('image',bounded))
    bounded%lightmap_relief = ieee_value(0.0_c_float,ieee_quiet_nan)
    bounded = bounded_options(bounded)
    call check('Relief NaN schaltet aus',bounded%lightmap_relief==0.0_c_float)
    bounded%lightmap_relief = 3.0_c_float
    bounded = bounded_options(bounded)
    call check('Relief auf eins begrenzt',bounded%lightmap_relief==1.0_c_float)
    p%lightmap_occlusion = .false.
    ! Linearer Verlauf: innen dh/dx=8/255, dh/dy=0; ohne Wrap und ohne Filter.
    do x=1,16
        pixels(1:3,x,:) = int(8*(x-1),c_int8_t)
    end do
    p%wrap = .false.
    p%strength = 4.0_c_float
    call derive_maps(pixels,p,normal,surface)
    slope = -4.0_c_float*8.0_c_float/255.0_c_float
    length = sqrt(1.0_c_float+slope*slope)
    level = nint(255.0_c_float*(0.5_c_float+0.5_c_float*slope/length))
    call check('linear: bekannte und gleichmäßige Neigung im Inneren', &
        all(iand(int(normal(1,2:15,:)),255)==level) .and. all(normal(2,2:15,:)==int(-128,c_int8_t)) &
        .and. all(iand(int(normal(3,2:15,:)),255)==nint(255.0_c_float*(0.5_c_float+0.5_c_float/length))))
    p%invert_height = .true.
    call derive_maps(pixels,p,other_normal,other_surface)
    call check('Umkehr der Höhe kehrt die Neigung um',all(iand(int(other_normal(1,2:15,:)),255)>128))
    p%invert_height = .false.
    do y=1,16
        pixels(1:3,:,y) = int(8*(y-1),c_int8_t)
    end do
    call derive_maps(pixels,p,normal,surface)
    call check('glTF: nach unten steigende Höhe neigt die Normale nach Bild-oben', &
        all(iand(int(normal(2,:,2:15)),255)==255-level) &
        .and. all(normal(1,:,2:15)==int(-128,c_int8_t)))
    p%invert_height = .true.
    call derive_maps(pixels,p,other_normal,other_surface)
    call check('Höhenumkehr kehrt auch die grüne Achse um',all(iand(int(other_normal(2,:,2:15)),255)<128))
    ! Kachel wiederholt sich alle vier Bildpunkte. Rand muss derselben Phase innen gleichen.
    do y=1,16
        do x=1,16
            pixels(1:3,x,y) = signed(30+30*mod(x-1,4)+7*mod(y-1,4))
        end do
    end do
    p%wrap = .true.
    p%blur = 1
    p%highpass = 3
    call derive_maps(pixels,p,normal,surface)
    call check('periodischer linker/rechter Rand gleich derselben Phase innen', &
        all(normal(:,1,:)==normal(:,5,:)) .and. all(normal(:,16,:)==normal(:,12,:)))
    call check('periodischer oberer/unterer Rand gleich innen', &
        all(normal(:,:,1)==normal(:,:,5)) .and. all(normal(:,:,16)==normal(:,:,12)))
    p%rough_min = 0.2_c_float
    p%rough_max = 0.8_c_float
    p%contrast = 5.0_c_float
    p%variance = 0.6_c_float
    p%invert_roughness = .true.
    call derive_maps(pixels,p,normal,surface)
    call check('Rauheit in quantisiertem min/max',all(iand(int(surface(2,:,:)),255)>=51) &
                                                .and. all(iand(int(surface(2,:,:)),255)<=204))
    p%metal_rule = 1
    p%metal = 1.0_c_float
    p%threshold = 0.7_c_float
    pixels(1:3,:,:) = -1_c_int8_t
    pixels(1,2,:) = -1_c_int8_t
    pixels(2:3,2,:) = 0_c_int8_t
    call derive_maps(pixels,p,normal,surface)
    call check('Metallregel: helles Grau ja, gesättigtes Rot nein', &
               all(surface(3,1,:)==-1_c_int8_t) .and. all(surface(3,2,:)==0_c_int8_t))
    p%metal_rule = 0
    p%metal = 0.5_c_float
    call derive_maps(pixels,p,normal,surface)
    call check('fester Metallwert',all(surface(3,:,:)==int(-128,c_int8_t)))
    bounded = p
    bounded%strength = ieee_value(0.0_c_float,ieee_quiet_nan)
    bounded%blur = -1
    bounded%highpass = 100
    bounded%rough_max = -1.0_c_float
    bounded = bounded_options(bounded)
    call check('NaN und Grenzen',bounded%strength==2.0_c_float .and. bounded%blur==0 &
         .and. bounded%highpass==32 .and. bounded%rough_max==bounded%rough_min)
    bounded = p
    bounded%strength = nearest(p%strength,1.0_c_float)
    call check('Cachekey trennt benachbarte Floatwerte',derived_key('image',p)/=derived_key('image',bounded))
    ! 512² überschreitet vier Stücke; Wrap, Filter, Hochpass, Varianz und Metallregel zusammen.
    deallocate(pixels)
    allocate(pixels(4,512,512))
    do y=1,512
        do x=1,512
            level = mod(17*x+31*y,256)
            pixels(:,x,y) = [signed(level),signed(mod(7*x+13*y,256)),signed(mod(x*y,256)),0_c_int8_t]
        end do
    end do
    p%metal_rule = 1
    p%lightmap_occlusion = .true.
    call set_thread_count(1)
    call derive_maps(pixels,p,normal,surface)
    call set_thread_count(4)
    call check('großes Bild läuft wirklich in vier Stücken',chunk_count(512*512,65536)==4)
    call derive_maps(pixels,p,other_normal,other_surface)
    call check('1/4 Threads: beide Karten Byte für Byte gleich', &
               all(normal==other_normal) .and. all(surface==other_surface))
    call set_thread_count(1)
    if(failures>0) error stop 1
    print '(a)', 'derived_maps_check: alle Prüfungen bestanden'
contains
    pure function signed(value) result(answer)
        integer,intent(in) :: value
        integer(c_int8_t) :: answer
        answer=int(merge(value-256,value,value>127),c_int8_t)
    end function signed
    subroutine check(label,ok)
        character(len=*),intent(in) :: label
        logical,intent(in) :: ok
        if(ok) return
        print '(2a)', 'FEHLER: ',label
        failures=failures+1
    end subroutine check
end program derived_maps_check
