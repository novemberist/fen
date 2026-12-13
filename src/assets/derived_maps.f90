! Künstlerische Näherung aus einer Farbtextur, keine Rekonstruktion echter Werkstoffe oder Geometrie.
module derived_maps
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: parallel, only: chunk_count, chunk_range
    implicit none
    private
    public :: height_normal, derive_scalar_height
    public :: derived_options, bounded_options, derive_maps, derived_key, derive_height_maps, map_byte, srgb_byte

    ! Vorläufige Schwelle; vor Abnahme mit 1/4 Threads an 256², 1024² und 4096² messen.
    integer, parameter :: MAP_CHUNK = 65536
    type :: derived_options
        logical :: normal = .false., surface = .false., wrap = .true.
        logical :: invert_height = .false., invert_roughness = .false.
        logical :: lightmap_occlusion = .false.
        real(c_float) :: lightmap_relief = 0.0_c_float
        integer :: blur = 0, highpass = 0, metal_rule = 0
        real(c_float) :: strength = 2.0_c_float
        real(c_float) :: rough_min = 0.35_c_float, rough_max = 0.9_c_float, contrast = 1.0_c_float
        real(c_float) :: variance = 0.0_c_float, metal = 0.0_c_float, threshold = 0.7_c_float
    end type derived_options
contains
    ! Gemeinsamer Bytepacker für weitere Karten, ohne Kopie der Umrechnung.
    elemental function map_byte(value) result(packed)
        real(c_float), intent(in) :: value
        integer(c_int8_t) :: packed
        packed=byte(value)
    end function map_byte

    ! Lineare 0..1 in einen Bildschirmwert (sRGB); dieselbe Formel für Farbe und Eigenleuchten (aus api_textures,
    ! auch für Farbbilder aus Bildnamen recipe:…, images.decode_recipe_name).
    elemental function srgb_byte(value) result(packed)
        real(c_float), intent(in) :: value
        integer(c_int8_t) :: packed
        real(c_float) :: encoded
        encoded=value
        if(value>0.0031308_c_float) encoded=1.055_c_float*value**(1.0_c_float/2.4_c_float)-0.055_c_float
        if(value<=0.0031308_c_float) encoded=value*12.92_c_float
        packed=map_byte(encoded)
    end function srgb_byte

    ! Vorgegebene Höhe und absolute Materialwerte: derselbe Sobel- und Bytepfad wie bei Farbableitungen.
    ! fields: RGB, Höhe, Rauheit, Metall, Emissionsmaske; AO separat aus dem Rezeptkern.
    subroutine derive_height_maps(fields, ao, width, rows, strength, normals, surface)
        real(c_float), contiguous, intent(in) :: fields(:,:), ao(:)
        integer, intent(in) :: width, rows
        real(c_float), intent(in) :: strength
        integer(c_int8_t), allocatable, intent(out) :: normals(:,:,:), surface(:,:,:)
        real(c_float), allocatable :: height(:)
        integer(c_int8_t), allocatable :: pixels(:,:,:)
        type(derived_options) :: p
        integer :: chunks, chunk, first, last
        if(width<1.or.rows<1) then
            allocate(normals(4,0,0),surface(4,0,0))
            return
        end if
        if(size(fields,1)/=7.or.size(fields,2)/=width*rows.or.size(ao)/=width*rows) then
            allocate(normals(4,0,0),surface(4,0,0))
            return
        end if
        allocate(height(width*rows),pixels(4,width,rows),normals(4,width,rows),surface(4,width,rows))
        height=fields(4,:)
        pixels=0
        p%strength=strength
        p=bounded_options(p)
        chunks=chunk_count(width*rows,MAP_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
            call chunk_range(width*rows,chunks,chunk,first,last)
            call pack_maps(pixels,height,height,p,normals,surface,first,last,width,rows)
            call pack_given_surface(fields,ao,surface,first,last,width)
        end do
        !$omp end parallel do
    end subroutine derive_height_maps

    pure subroutine pack_given_surface(fields,ao,surface,first,last,width)
        real(c_float), intent(in) :: fields(:,:),ao(:)
        integer(c_int8_t), intent(inout) :: surface(:,:,:)
        integer, intent(in) :: first,last,width
        integer :: i
        do concurrent(i=first:last)
            surface(:,modulo(i-1,width)+1,(i-1)/width+1)=[byte(ao(i)),byte(fields(5,i)),byte(fields(6,i)),byte(fields(7,i))]
        end do
    end subroutine pack_given_surface

    pure function finite(value, fallback, low, high) result(answer)
        real(c_float), intent(in) :: value, fallback, low, high
        real(c_float) :: answer
        answer = fallback
        if (ieee_is_finite(value)) answer = min(high, max(low, value))
    end function finite

    pure function bounded_options(options) result(answer)
        type(derived_options), intent(in) :: options
        type(derived_options) :: answer
        answer = options
        answer%lightmap_relief = finite(options%lightmap_relief, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        answer%blur = min(32, max(0, options%blur))
        answer%highpass = min(32, max(0, options%highpass))
        answer%metal_rule = min(1, max(0, options%metal_rule))
        answer%strength = finite(options%strength, 2.0_c_float, 0.0_c_float, 128.0_c_float)
        answer%rough_min = finite(options%rough_min, 0.35_c_float, 0.05_c_float, 1.0_c_float)
        answer%rough_max = finite(options%rough_max, 0.9_c_float, answer%rough_min, 1.0_c_float)
        answer%contrast = finite(options%contrast, 1.0_c_float, 0.0_c_float, 16.0_c_float)
        answer%variance = finite(options%variance, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        answer%metal = finite(options%metal, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        answer%threshold = finite(options%threshold, 0.7_c_float, 0.0_c_float, 1.0_c_float)
    end function bounded_options

    ! Vollständige Float-Bits statt gerundeter Dezimalzahlen: nahe Einstellungen kollidieren nicht.
    function derived_key(source, options) result(key)
        character(len=*), intent(in) :: source
        type(derived_options), intent(in) :: options
        character(len=:), allocatable :: key
        character(len=256) :: suffix
        type(derived_options) :: p
        p = bounded_options(options)
        write (suffix, '(5l1,3(":",i0),7(":",z8.8))') p%normal, p%surface, p%wrap, p%invert_height, &
            p%invert_roughness, p%blur, p%highpass, p%metal_rule, &
            transfer(p%strength, 0_c_int32_t), transfer(p%rough_min, 0_c_int32_t), &
            transfer(p%rough_max, 0_c_int32_t), transfer(p%contrast, 0_c_int32_t), &
            transfer(p%variance, 0_c_int32_t), transfer(p%metal, 0_c_int32_t), transfer(p%threshold, 0_c_int32_t)
        key = source // '#derived-v1:' // trim(suffix)
        ! Relief ändert nur den Shaderwert; Verdeckung dagegen die Kartenbytes. Alte Keys bleiben erhalten.
        if (p%lightmap_occlusion) key = key // ':occlusion-v1'
    end function derived_key

    ! RGBA-Bytes (Kanal, Spalte, Zeile). Ausgänge ebenfalls RGBA; Oberfläche R=Verdeckung (ohne Option 255), A=255, G=Rauheit, B=Metall.
    ! Jede Stufe ist abgeschlossen, bevor die nächste Nachbarn liest. Keine Thread-abhängige Reduktion.
    subroutine derive_maps(pixels, options, normals, surface)
        integer(c_int8_t), contiguous, intent(in) :: pixels(:, :, :)
        type(derived_options), intent(in) :: options
        integer(c_int8_t), allocatable, intent(out) :: normals(:, :, :), surface(:, :, :)
        real(c_float), allocatable :: height(:), smooth(:), broad(:), scratch(:)
        type(derived_options) :: p
        integer :: width, rows, count, chunks, chunk, first, last
        p = bounded_options(options)
        width = size(pixels, 2)
        rows = size(pixels, 3)
        if (size(pixels, 1) /= 4 .or. width < 1 .or. rows < 1) then
            allocate (normals(4, 0, 0), surface(4, 0, 0))
            return
        end if
        count = width * rows
        allocate (height(count), smooth(count), scratch(count))
        allocate (normals(4, width, rows), surface(4, width, rows))
        chunks = chunk_count(count, MAP_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk = 1, chunks
            call chunk_range(count, chunks, chunk, first, last)
            call heights(pixels, p, height(first:last), first, width)
        end do
        !$omp end parallel do
        call blur_image(height, scratch, smooth, width, rows, p%blur, p%wrap)
        if (p%highpass > 0) then
            allocate (broad(count))
            call blur_image(smooth, scratch, broad, width, rows, p%highpass, p%wrap)
            !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
            do chunk = 1, chunks
                call chunk_range(count, chunks, chunk, first, last)
                call subtract_kernel(smooth(first:last), broad(first:last))
            end do
            !$omp end parallel do
        end if
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk = 1, chunks
            call chunk_range(count, chunks, chunk, first, last)
            call pack_maps(pixels, height, smooth, p, normals, surface, first, last, width, rows)
        end do
        !$omp end parallel do
    end subroutine derive_maps

    ! Derselbe gefilterte Sobel-Eingang, ausdrücklich als Näherung für den Höhenvertrag.
    ! Der alte Kartenweg bleibt unverändert; Hochpass wird fest aus -1..1 auf 0..1 abgebildet.
    subroutine derive_scalar_height(pixels,options,output)
        integer(c_int8_t), contiguous, intent(in) :: pixels(:,:,:)
        type(derived_options), intent(in) :: options
        real(c_float), allocatable, intent(out) :: output(:,:)
        real(c_float), allocatable :: height(:),smooth(:),scratch(:),broad(:)
        type(derived_options) :: p
        integer :: width,rows,count,status
        width=size(pixels,2); rows=size(pixels,3)
        if(size(pixels,1)/=4.or.width<2.or.rows<2.or.width>2048.or.rows>2048) return
        count=width*rows
        allocate(height(count),smooth(count),scratch(count),output(width,rows),stat=status)
        if(status/=0) return
        p=bounded_options(options)
        call heights(pixels,p,height,1,width)
        call blur_image(height,scratch,smooth,width,rows,p%blur,p%wrap)
        if(p%highpass>0) then
            allocate(broad(count),stat=status)
            if(status/=0) then
                deallocate(output)
                return
            end if
            call blur_image(smooth,scratch,broad,width,rows,p%highpass,p%wrap)
            call subtract_kernel(smooth,broad)
            smooth=0.5_c_float+0.5_c_float*smooth
        end if
        output=reshape(min(1.0_c_float,max(0.0_c_float,smooth)),[width,rows])
    end subroutine derive_scalar_height

    pure subroutine subtract_kernel(height, broad)
        real(c_float), contiguous, intent(inout) :: height(:)
        real(c_float), contiguous, intent(in) :: broad(:)
        integer :: i
        do concurrent(i=1:size(height))
            height(i) = height(i) - broad(i)
        end do
    end subroutine subtract_kernel

    pure subroutine heights(pixels, p, output, first, width)
        integer(c_int8_t), contiguous, intent(in) :: pixels(:, :, :)
        type(derived_options), intent(in) :: p
        real(c_float), contiguous, intent(out) :: output(:)
        integer, intent(in) :: first, width
        integer :: i
        do concurrent(i=1:size(output))
            output(i) = luminance(pixels(:, mod(first+i-2,width)+1, (first+i-2)/width+1))
            if (p%invert_height) output(i) = 1.0_c_float - output(i)
        end do
    end subroutine heights

    pure function luminance(pixel) result(level)
        integer(c_int8_t), intent(in) :: pixel(4)
        real(c_float) :: level
        level = (0.2126_c_float * iand(int(pixel(1)),255) + 0.7152_c_float * iand(int(pixel(2)),255) &
                 + 0.0722_c_float * iand(int(pixel(3)),255)) / 255.0_c_float
    end function luminance

    pure function at(x, y, width, rows, wrap) result(i)
        integer, intent(in) :: x, y, width, rows
        logical, intent(in) :: wrap
        integer :: i
        if (wrap) then
            i = modulo(y-1,rows)*width + modulo(x-1,width) + 1
        else
            i = (min(rows,max(1,y))-1)*width + min(width,max(1,x))
        end if
    end function at

    subroutine blur_image(input, scratch, output, width, rows, radius, wrap)
        real(c_float), contiguous, intent(in) :: input(:)
        real(c_float), contiguous, intent(out) :: scratch(:), output(:)
        integer, intent(in) :: width, rows, radius
        logical, intent(in) :: wrap
        integer :: axis, chunk, chunks, first, last
        chunks = chunk_count(size(input), MAP_CHUNK)
        do axis = 1, 2
            !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
            do chunk = 1, chunks
                call chunk_range(size(input), chunks, chunk, first, last)
                if (axis == 1) then
                    call blur_kernel(input, scratch(first:last), first, width, rows, radius, wrap, axis)
                else
                    call blur_kernel(scratch, output(first:last), first, width, rows, radius, wrap, axis)
                end if
            end do
            !$omp end parallel do
        end do
    end subroutine blur_image

    pure subroutine blur_kernel(input, output, first, width, rows, radius, wrap, axis)
        real(c_float), contiguous, intent(in) :: input(:)
        real(c_float), contiguous, intent(out) :: output(:)
        integer, intent(in) :: first, width, rows, radius, axis
        logical, intent(in) :: wrap
        integer :: i
        do concurrent(i=1:size(output))
            output(i) = box_value(input, first+i-1, width, rows, radius, wrap, axis)
        end do
    end subroutine blur_kernel

    pure function box_value(input, i, width, rows, radius, wrap, axis) result(value)
        real(c_float), intent(in) :: input(:)
        integer, intent(in) :: i, width, rows, radius, axis
        logical, intent(in) :: wrap
        real(c_float) :: value
        integer :: x, y, offset
        x = mod(i-1,width)+1
        y = (i-1)/width+1
        value = 0.0_c_float
        do offset = -radius, radius
            value = value + input(at(x+merge(offset,0,axis==1), y+merge(offset,0,axis==2), width,rows,wrap))
        end do
        value = value / real(2*radius+1,c_float)
    end function box_value

    pure function byte(value) result(packed)
        real(c_float), intent(in) :: value
        integer(c_int8_t) :: packed
        integer :: level
        level = nint(min(1.0_c_float,max(0.0_c_float,value))*255.0_c_float)
        packed = int(merge(level-256,level,level>127),c_int8_t)
    end function byte

    pure subroutine pack_maps(pixels, height, smooth, p, normals, surface, first, last, width, rows)
        integer(c_int8_t), contiguous, intent(in) :: pixels(:, :, :)
        real(c_float), contiguous, intent(in) :: height(:), smooth(:)
        type(derived_options), intent(in) :: p
        integer(c_int8_t), contiguous, intent(inout) :: normals(:, :, :), surface(:, :, :)
        integer, intent(in) :: first, last, width, rows
        integer :: i
        do concurrent(i=first:last)
            call pack_pixel(pixels, height, smooth, p, normals, surface, i, width, rows)
        end do
    end subroutine pack_maps

    ! Dieselbe Sobel-Normale für Materialkarte und zeilenweise Anzeige des fertigen Höhenfelds.
    pure function height_normal(smooth, x, y, width, rows, strength, wrap) result(rgba)
        real(c_float), intent(in) :: smooth(:), strength
        integer, intent(in) :: x, y, width, rows
        logical, intent(in) :: wrap
        integer(c_int8_t) :: rgba(4)
        integer :: dx, dy
        real(c_float) :: gx, gy, length
        gx = 0.0_c_float
        gy = 0.0_c_float
        do dy = -1, 1
            gx = gx + real(merge(2,1,dy==0),c_float) * &
                (smooth(at(x+1,y+dy,width,rows,wrap))-smooth(at(x-1,y+dy,width,rows,wrap)))
        end do
        do dx = -1, 1
            gy = gy + real(merge(2,1,dx==0),c_float) * &
                (smooth(at(x+dx,y+1,width,rows,wrap))-smooth(at(x+dx,y-1,width,rows,wrap)))
        end do
        gx = -strength * gx / 8.0_c_float
        ! Zeilen wachsen nach unten, +Y der glTF-Normalenkarte nach oben: +dh/dZeile im Grünkanal.
        gy = strength * gy / 8.0_c_float
        length = sqrt(1.0_c_float + gx*gx + gy*gy)
        rgba = [byte(0.5_c_float+0.5_c_float*gx/length), &
                          byte(0.5_c_float+0.5_c_float*gy/length), byte(0.5_c_float+0.5_c_float/length), -1_c_int8_t]
    end function height_normal

    pure subroutine pack_pixel(pixels, height, smooth, p, normals, surface, i, width, rows)
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        real(c_float), intent(in) :: height(:), smooth(:)
        type(derived_options), intent(in) :: p
        integer(c_int8_t), intent(inout) :: normals(:, :, :), surface(:, :, :)
        integer, intent(in) :: i, width, rows
        integer :: x, y, dx, dy
        real(c_float) :: mean, square, sample, rough, metal, rgb(3), saturation, occlusion
        x = mod(i-1,width)+1
        y = (i-1)/width+1
        mean = 0.0_c_float
        square = 0.0_c_float
        do dy = -1, 1
            do dx = -1, 1
                sample = height(at(x+dx,y+dy,width,rows,p%wrap))
                mean = mean + sample
                square = square + sample*sample
            end do
        end do
        normals(:,x,y) = height_normal(smooth, x, y, width, rows, p%strength, p%wrap)
        rough = (1.0_c_float-p%variance)*luminance(pixels(:,x,y)) &
                + p%variance*min(1.0_c_float,4.0_c_float*sqrt(max(0.0_c_float,square/9.0_c_float-(mean/9.0_c_float)**2)))
        if (p%invert_roughness) rough = 1.0_c_float-rough
        rough = min(1.0_c_float,max(0.0_c_float,0.5_c_float+p%contrast*(rough-0.5_c_float)))
        rough = p%rough_min + (p%rough_max-p%rough_min)*rough
        metal = p%metal
        if (p%metal_rule == 1) then
            rgb = real(iand(int(pixels(1:3,x,y)),255),c_float)/255.0_c_float
            saturation = (maxval(rgb)-minval(rgb))/max(maxval(rgb),1.0e-6_c_float)
            metal = 0.0_c_float
            if (luminance(pixels(:,x,y)) >= p%threshold .and. saturation <= 0.2_c_float) metal = p%metal
        end if
        occlusion = 1.0_c_float
        if (p%lightmap_occlusion) then
            ! Kleine Vertiefungen gegenüber dem Mittel der 3 × 3 Umgebung, aus derselben gefilterten Höhe
            ! wie die Normale. Flache Höhen bleiben exakt weiß; nie weniger als ein Viertel Grundlicht.
            mean = 0.0_c_float
            do dy = -1, 1
                do dx = -1, 1
                    mean = mean + smooth(at(x+dx,y+dy,width,rows,p%wrap))
                end do
            end do
            occlusion = max(0.25_c_float, 1.0_c_float - 4.0_c_float * max(0.0_c_float, &
                mean/9.0_c_float - smooth(i)))
        end if
        surface(:,x,y) = [byte(occlusion),byte(rough),byte(metal),-1_c_int8_t]
        ! Bei reiner Höhenverdeckung bleiben die Multiplikatoren des Originalmaterials wirksam.
        if (.not. p%surface .and. p%lightmap_occlusion) surface(2:3,x,y) = -1_c_int8_t
    end subroutine pack_pixel
end module derived_maps
