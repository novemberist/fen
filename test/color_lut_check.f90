! Area: render
! Eigene analytische LUTs, Parsergrenzen und Double-Orakel; ohne GPU-Gerät.
program color_lut_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_null_ptr
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: color_lut_data, only: lut_data, read_lut, sample_lut, sample_lut_reference, LUT_FILE_BYTES
    use :: color_lut, only: lut_store
    use :: images, only: write_png
    implicit none
    type(lut_data) :: data, png_data
    type(lut_store) :: store
    character(len=:), allocatable :: directory, path, error, png_path
    character(len=32) :: pid
    integer, parameter :: SIZES(3) = [16,32,64]
    integer :: n, mode, i, j, k, r, g, b, unit, handle, next_handle, count, ids(16)
    integer(int64) :: cpu_bytes, gpu_bytes
    real(c_float) :: rgb(3), actual(3), expected(3)
    real(real64) :: reference(3)
    integer(c_int8_t), allocatable :: pixels(:,:,:)
    logical :: ok

    ! Getpid vermeidet Kollisionen mit gleichzeitig laufenden Prüfungen.
    write(pid,'(i0)') getpid()
    directory = 'build/tmp/color_lut_check_' // trim(pid)
    call execute_command_line('mkdir -p ' // directory)
    path = directory // '/test.cube'; png_path = directory // '/test.png'
    do k = 1, 3
        n = SIZES(k)
        do mode = 1, 3
            call make_cube(n,mode,.false.)
            call read_lut(path,data,error)
            call require(len(error) == 0,'Analytische Cube: ' // error)
            call require(all(data%values(4,:,:,:) == 1),'Alpha')
            ! Alle Gitterstellen prüfen: getrennte Kanäle und nichtlineare Kreuzterme entdecken Achsentausch.
            do b = 0, n-1
                do g = 0, n-1
                    do r = 0, n-1
                        reference = formula(real([r,g,b],real64)/real(n-1,real64),mode)
                        call require(maxval(abs(real(data%values(1:3,r+1,g+1,b+1),real64)-reference)) &
                                     < 8e-8_real64,'Raster/Achsen')
                    end do
                end do
            end do
            do i = 0, 7
                rgb = real([ibits(i,0,1),ibits(i,1,1),ibits(i,2,1)],c_float)
                expected = real(formula(real(rgb,real64),mode),c_float)
                call require(maxval(abs(sample_lut(data,rgb)-expected)) < 1e-7_c_float,'Acht Ecken')
            end do
            do i = 0, 149
                rgb = real([mod(i*17,151),mod(i*31,151),mod(i*61,151)],c_float)/150
                actual = sample_lut(data,rgb)
                reference = sample_lut_reference(data,rgb)
                call require(maxval(abs(real(actual,real64)-reference)) < 3e-7_real64,'Double-Trilinear')
                if (mode == 1) call require(maxval(abs(actual-rgb)) < 2e-7_c_float,'Identität')
            end do
            rgb = [-1.0_c_float,0.4_c_float,2.0_c_float]
            call require(maxval(abs(real(sample_lut(data,rgb),real64)-sample_lut_reference(data,rgb))) < 3e-7_real64,'Clamp')
        end do
        ! Dasselbe quantisierte Raster über PNG8 und Float-Cube, genau gleiche Float-Ergebnisse.
        call make_cube(n,3,.true.)
        call read_lut(path,data,error)
        call require(len(error) == 0,'Quantisierte Cube')
        allocate(pixels(4,n*n,n)); pixels = -1_c_int8_t
        do b = 0, n-1
            do g = 0, n-1
                do r = 0, n-1
                    do j = 1, 3
                        i = nint(data%values(j,r+1,g+1,b+1)*255)
                        if (i > 127) i = i-256
                        pixels(j,r+b*n+1,g+1) = int(i,c_int8_t)
                    end do
                end do
            end do
        end do
        ok = write_png(png_path,pixels)
        call require(ok,'Eigene PNG schreiben')
        call read_lut(png_path,png_data,error)
        call require(len(error) == 0,'PNG lesen: ' // error)
        call require(all(data%values == png_data%values),'Cube/PNG gleiche Rasterbytes')
        if (n == 64) then
            ok = write_png(directory // '/budget.png',pixels)
            call require(ok,'Budget-PNG schreiben')
        end if
        pixels(4,1,1) = 0
        ok = write_png(png_path,pixels)
        call require(ok,'Alpha-PNG schreiben')
        call reject(png_path,'Deckkraft')
        deallocate(pixels)
    end do
    call bad('LUT_3D_SIZE 17','Größe')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'LUT_3D_SIZE 16','Doppelte Größe')
    call bad('LUT_1D_SIZE 16','1D')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'DOMAIN_MIN 0.1 0 0','Domain min')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'DOMAIN_MAX 1 1 0','Domain max')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'DOMAIN_MAX 0.9999999999 1 1','Domain gerundet')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'DOMAIN_MIN 1e-50 0 0','Domain winzig')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'DOMAIN_MIN 0 0 0' // achar(10) // 'DOMAIN_MIN 0 0 0','Doppelte Domain')
    call bad('LUT_3D_SIZE 16' // achar(10) // '0 0','Fehlender Wert')
    call bad('LUT_3D_SIZE 16' // achar(10) // '0 0 0 0','Zusätzlicher Wert')
    call bad('0 0 0','Fehlende Größe')
    call bad('LUT_3D_SIZE 16','Fehlende Tripel')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'NaN 0 0','NaN')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'Inf 0 0','Inf')
    call bad('LUT_3D_SIZE 16' // achar(10) // '1e9999 0 0','Überlauf')
    call bad('LUT_3D_SIZE 16' // achar(10) // '-0.1 0 0','Negativ')
    call bad('LUT_3D_SIZE 16' // achar(10) // '1.1 0 0','Über eins')
    call bad('LUT_3D_SIZE 16' // achar(10) // '1.00000000000000000000001 0 0','Über eins gerundet')
    call bad('LUT_3D_SIZE 16' // achar(10) // '0,5 0 0','Komma')
    call bad('LUT_3D_SIZE 16' // achar(10) // '3*0','Wiederholung')
    call bad('LUT_3D_SIZE 16' // achar(10) // '0 / 0','Slash')
    call bad('LUT_3D_SIZE 16' // achar(10) // 'OTHER 0 0','Unbekannte Direktive')
    call bad('TITLE ohne Anführungszeichen','TITLE')
    call bad('#' // repeat('x',4096),'Überlange Zeile')
    call make_cube(16,1,.false.)
    open(newunit=unit,file=path,status='old',position='append',access='stream',form='unformatted')
    write(unit) '#' // repeat('x',4095) // achar(10) // '# CRLF' // achar(13) // achar(10) // '# EOF'
    close(unit)
    call read_lut(path,data,error)
    call require(len(error) == 0,'4096-Byte-Zeile, CRLF und EOF: ' // error)
    open(newunit=unit,file=path,status='old',position='append')
    write(unit,'(a)') ''
    write(unit,'(a)') '0 0 0'
    close(unit)
    call reject(path,'Zusätzliches Tripel')
    open(newunit=unit,file=path,status='replace',form='unformatted',access='stream')
    write(unit,pos=LUT_FILE_BYTES+1) 'x'
    close(unit)
    call reject(path,'Datei über 32 MiB')
    ! PNG-Kopfablehnungen vor dem Decoder, einschließlich Größenüberlauf/PNG16/Palette.
    call bad_png(256,16,16,2,'PNG16')
    call bad_png(256,16,8,3,'Palette')
    call bad_png(256,16,8,0,'Graustufen')
    call bad_png(16,256,8,2,'Vertikal')
    call bad_png(256,15,8,2,'Falsches N')
    call bad_png(2147483647,16,8,2,'Riesiges PNG')
    ! Besitz und Generation ohne Gerät: wiederholtes remove/destroy darf gehaltene Aufträge nicht verlieren.
    call make_cube(16,1,.false.)
    handle = store%load(c_null_ptr,path,error)
    call require(handle > 0,'Vorrat laden: ' // error)
    ok = store%retain(handle)
    call require(ok,'Auftrag halten')
    call store%remove(handle); call store%remove(handle)
    call require(store%resolve(handle) > 0,'Auftrag nach remove gültig')
    call store%drop(handle); call store%drop(handle)
    call require(store%resolve(handle) == 0,'Letzte Referenz frei')
    next_handle = store%load(c_null_ptr,path,error)
    call require(next_handle /= handle .and. next_handle > 0,'Neue Generation')
    call store%remove(handle)
    call require(store%resolve(next_handle) > 0,'Alte Generation kann neue nicht entfernen')
    call store%destroy(); call store%destroy()
    do i = 1, 16
        ids(i) = store%load(c_null_ptr,path,error)
        call require(ids(i) > 0,'16 Plätze')
    end do
    handle = store%load(c_null_ptr,path,error)
    call require(handle == -1 .and. len(error) > 0,'17. Platz abgelehnt')
    call store%usage(count,cpu_bytes,gpu_bytes)
    call require(count == 16 .and. cpu_bytes == 16_int64*16**3*16 .and. gpu_bytes == 0,'Vorratszähler')
    call store%destroy()
    path = directory // '/budget.png'
    do i = 1, 8
        ids(i) = store%load(c_null_ptr,path,error)
        call require(ids(i) > 0,'32 MiB CPU zulässig')
    end do
    handle = store%load(c_null_ptr,path,error)
    call require(handle == -1 .and. len(error) > 0,'CPU-Budget abgelehnt')
    call store%usage(count,cpu_bytes,gpu_bytes)
    call require(count == 8 .and. cpu_bytes == 32_int64*1024*1024,'Budgetfehler atomar')
    call store%destroy()
    call execute_command_line('rm -rf ' // directory)
    print '(a)', 'color_lut_check: alle Prüfungen bestanden'
contains
    subroutine require(condition,label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if (.not. condition) then
            print '(2a)', 'FEHLER: ', label
            error stop 1
        end if
    end subroutine

    pure function formula(p,kind) result(value)
        real(real64), intent(in) :: p(3)
        integer, intent(in) :: kind
        real(real64) :: value(3)
        select case(kind)
        case(1); value = p
        case(2); value = p([3,1,2])
        case default; value = [p(1)**2,p(2)*p(3),sqrt(p(3))]
        end select
    end function

    subroutine make_cube(side,kind,quantized)
        integer, intent(in) :: side,kind
        logical, intent(in) :: quantized
        integer :: out, x, y, z
        real(real64) :: value(3)
        open(newunit=out,file=path,status='replace',decimal='point')
        write(out,'(a)') '# Eigene Prüfdaten', 'TITLE' // achar(9) // '"R # G B"' // achar(9) // '# Kommentar'
        write(out,'(a,i0)') 'LUT_3D_SIZE ', side
        write(out,'(a)') 'DOMAIN_MIN 0 0e0 +0.0', 'DOMAIN_MAX 1 1e0 1.0'
        do z = 0, side-1
            do y = 0, side-1
                do x = 0, side-1
                    value = formula(real([x,y,z],real64)/real(side-1,real64),kind)
                    if (quantized) value = real(nint(value*255),real64)/255
                    write(out,'(3(es24.16e3,1x))') value
                end do
            end do
        end do
        close(out)
    end subroutine

    subroutine bad(content,label)
        character(len=*), intent(in) :: content,label
        integer :: out
        open(newunit=out,file=path,status='replace',access='stream',form='unformatted')
        write(out) content // achar(10)
        close(out)
        call reject(path,label)
    end subroutine

    subroutine reject(file,label)
        character(len=*), intent(in) :: file,label
        type(lut_data) :: rejected
        character(len=:), allocatable :: message
        call read_lut(file,rejected,message)
        call require(len(message) > 0,label // ' muss fehlschlagen')
        call require(.not. allocated(rejected%values),label // ' ohne halbe Daten')
    end subroutine

    subroutine bad_png(width,height,depth,kind,label)
        integer, intent(in) :: width,height,depth,kind
        character(len=*), intent(in) :: label
        integer :: out, h(33), at, value
        integer(c_int8_t) :: raw(33)
        h = 0; h(:16) = [137,80,78,71,13,10,26,10,0,0,0,13,73,72,68,82]
        do at = 0, 3
            h(20-at) = ibits(width,8*at,8); h(24-at) = ibits(height,8*at,8)
        end do
        h(25) = depth; h(26) = kind
        do at = 1, 33
            value = h(at)
            if (value > 127) value = value-256
            raw(at) = int(value,c_int8_t)
        end do
        open(newunit=out,file=png_path,status='replace',access='stream',form='unformatted')
        write(out) raw
        close(out)
        call reject(png_path,label)
    end subroutine
end program color_lut_check
