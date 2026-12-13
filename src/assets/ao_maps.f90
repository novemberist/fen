! Verdeckungskarte aus glTF in R der Oberflächenkarte.
! Rechenkerne ohne Grafik: Zielraster ist das größere der beiden Bilder; verkleinert wird mit dem Mittelwert über
! die Fläche, vergrößert bilinear. R ersetzt die Verdeckung (kein Produkt: R der metallicRoughnessTexture ist nach
! glTF undefiniert, wenn eine eigene occlusionTexture genannt ist), G/B/A kommen von der Oberflächenkarte.
! Jeder Bildpunkt rechnet für sich, damit das Ergebnis nicht von der Threadzahl abhängt.
module ao_maps
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int16_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use :: images, only: decoded_image
    use :: mip_format, only: half_value, MIP_FORMAT_RGBA8, MIP_FORMAT_RGBA16F
    implicit none
    private

    public :: mix_occlusion, blend_occlusion, occlusion_key, occlusion_target, half_texels, image_pixels

    ! Bildbudget des Zielrasters: so viele Bildpunkte wie ein entpacktes Bild höchstens haben darf (images.f90,
    ! MAX_DECODE_PIXELS, 16384²), und höchstens das Vierfache des größeren der beiden Bilder. Breite und Höhe werden je
    ! Achse maximiert; zwei Bilder mit gekreuzten Seiten (32768 × 1 und 1 × 32768) ergäben sonst 4 GiB.
    integer(int64), parameter :: MAX_TARGET_PIXELS = 268435456_int64

contains

    ! Schlüssel der gemischten Karte im Textur-Cache: der Name der Oberflächenkarte, dann die Verdeckungskarte.
    ! Die Version steht am Ende, wie bei den abgeleiteten Karten (:occlusion-v1).
    pure function occlusion_key(surface_name, occlusion_name) result(key)
        character(len=*), intent(in) :: surface_name, occlusion_name
        character(len=:), allocatable :: key

        key = surface_name // "|ao:" // occlusion_name // ":v1"
    end function occlusion_key

    ! Legt die gemischte Karte an: R = Verdeckung (auf das Zielraster gebracht), G/B/A = Oberflächenkarte. Ohne
    ! Oberflächenkarte (width 0) sind G/B/A 1. Rueckgabe: RGBA-Bytes, 4 x Breite x Höhe; leer bei unbrauchbaren Bildern.
    subroutine mix_occlusion(ao, ao_width, ao_height, surface, surface_width, surface_height, pixels)
        integer(c_int8_t), intent(in) :: ao(:, :, :)
        integer, intent(in) :: ao_width, ao_height, surface_width, surface_height
        integer(c_int8_t), intent(in) :: surface(:, :, :)
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)

        integer :: width, height, count, status
        logical :: reduced

        if (ao_width < 1 .or. ao_height < 1) then
            allocate (pixels(4, 0, 0))
            return
        end if
        if (size(ao, 1) < 4 .or. size(ao, 2) < ao_width .or. size(ao, 3) < ao_height) then
            allocate (pixels(4, 0, 0))
            return
        end if
        ! Zielraster ist das größere der beiden Bilder (ein 4K-AO auf 1K-Rauheit soll nicht flimmern), begrenzt auf das
        ! Bildbudget (occlusion_target); gerechnet in int64, bevor etwas angelegt wird.
        call occlusion_target(ao_width, ao_height, max(surface_width, 0), max(surface_height, 0), width, height, reduced)
        if (reduced) print '(a, 4(i0, a))', "Verdeckungskarte: Zielraster aus ", max(ao_width, surface_width), " x ", &
            max(ao_height, surface_height), " Bildpunkten über dem Bildbudget, verkleinert auf ", width, " x ", height, ""
        count = width * height
        allocate (pixels(4, width, height), stat=status)
        if (status /= 0) then
            print '(a, i0, a, i0, a)', "Verdeckungskarte: ", width, " x ", height, " Bildpunkte nicht anlegbar, bleibt ungenutzt"
            allocate (pixels(4, 0, 0))
            return
        end if
        if (surface_width < 1 .or. surface_height < 1) then
            call fill_from_ao(ao, ao_width, ao_height, pixels, width, height, count)
        else if (size(surface, 1) < 4 .or. size(surface, 2) < surface_width .or. size(surface, 3) < surface_height) then
            deallocate (pixels)
            allocate (pixels(4, 0, 0))
        else
            call fill_mixed(ao, ao_width, ao_height, surface, surface_width, surface_height, pixels, width, height, count)
        end if
    end subroutine mix_occlusion

    ! Zielraster der gemischten Karte: je Achse das größere Bild, aber höchstens MAX_TARGET_PIXELS und höchstens das
    ! Vierfache der Bildpunkte des größeren Bildes. Darüber werden beide Achsen im selben Verhältnis verkleinert
    ! (reduced). Alles in int64: Breite mal Höhe läuft in default integer schon bei 46341² über.
    pure subroutine occlusion_target(ao_width, ao_height, surface_width, surface_height, width, height, reduced)
        integer, intent(in) :: ao_width, ao_height, surface_width, surface_height
        integer, intent(out) :: width, height
        logical, intent(out) :: reduced

        integer(int64) :: wide, high, limit
        real(real64) :: scale

        wide = max(int(ao_width, int64), int(surface_width, int64), 1_int64)
        high = max(int(ao_height, int64), int(surface_height, int64), 1_int64)
        limit = min(MAX_TARGET_PIXELS, 4_int64 * max(int(ao_width, int64) * int(ao_height, int64), &
                                                     int(surface_width, int64) * int(surface_height, int64), 1_int64))
        reduced = wide * high > limit
        if (reduced) then
            scale = sqrt(real(limit, real64) / (real(wide, real64) * real(high, real64)))
            wide = max(1_int64, int(real(wide, real64) * scale, int64))
            high = max(1_int64, int(real(high, real64) * scale, int64))
            ! Rundung des Faktors: nie über die Grenze.
            do while (wide * high > limit)
                if (wide >= high) then
                    wide = wide - 1
                else
                    high = high - 1
                end if
            end do
        end if
        width = int(wide)
        height = int(high)
    end subroutine occlusion_target

    ! Bildpunkte eines entpackten Bildes als RGBA-Bytes (4 x Breite x Höhe) für das Mischen. Gewöhnliche Bilder und
    ! .fmip mit RGBA8 kommen unverändert; .fmip mit RGBA16F (Halbwerte, ohne Farbraum) wird numerisch umgerechnet
    ! (half_texels). Würfelkarten sind keine Verdeckungs- oder Oberflächenkarten: abgelehnt mit Meldung (ok falsch).
    subroutine image_pixels(image, name, pixels, ok)
        type(decoded_image), intent(in) :: image
        character(len=*), intent(in) :: name
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)
        logical, intent(out) :: ok

        ok = .false.
        if (.not. associated(image%rows) .or. image%width < 1 .or. image%height < 1) return
        if (image%mip_cube) then
            print '(3a)', "Verdeckungskarte: ", name, " ist eine Würfelkarte, wird nicht gemischt"
            return
        end if
        select case (image%mip_format)
        case (MIP_FORMAT_RGBA8)
            pixels = reshape(image%rows(:4 * image%width, :image%height), [4, image%width, image%height])
        case (MIP_FORMAT_RGBA16F)
            call half_texels(image%rows(:8 * image%width, :image%height), image%width, image%height, pixels)
        case default
            print '(3a)', "Verdeckungskarte: ", name, " hat ein unbekanntes Texelformat, wird nicht gemischt"
            return
        end select
        ok = .true.
    end subroutine image_pixels

    ! RGBA16F-Texel (8 Bytes je Bildpunkt, Halbwerte in der Byte-Folge der Datei) als RGBA-Bytes: auf 0..1 begrenzt,
    ! mal 255 gerundet; NaN wird 0. Jeder Bildpunkt rechnet für sich (threadzahlunabhängig).
    pure subroutine half_texels(rows, width, height, pixels)
        integer(c_int8_t), intent(in) :: rows(:, :)
        integer, intent(in) :: width, height
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)

        integer :: x, y, channel

        allocate (pixels(4, width, height))
        do concurrent(y=1:height, x=1:width, channel=1:4)
            block
                integer(c_int16_t) :: word
                real(real64) :: value
                word = transfer([rows(8 * (x - 1) + 2 * channel - 1, y), rows(8 * (x - 1) + 2 * channel, y)], &
                                0_c_int16_t)
                value = half_value(word)
                if (ieee_is_nan(value)) value = 0.0_real64
                pixels(channel, x, y) = to_byte(255.0_real64 * min(max(value, 0.0_real64), 1.0_real64))
            end block
        end do
    end subroutine half_texels

    ! Ersetzt R einer vorhandenen Oberflächenkarte (abgeleitete Karte) durch die auf ihr Raster gebrachte Verdeckung.
    ! G/B/A bleiben, wie sie sind; das Zielraster ist das der Karte selbst.
    subroutine blend_occlusion(ao, ao_width, ao_height, pixels)
        integer(c_int8_t), intent(in) :: ao(:, :, :)
        integer, intent(in) :: ao_width, ao_height
        integer(c_int8_t), intent(inout) :: pixels(:, :, :)

        integer :: x, y, width, height

        width = size(pixels, 2)
        height = size(pixels, 3)
        if (ao_width < 1 .or. ao_height < 1 .or. width < 1 .or. height < 1) return
        if (size(ao, 1) < 4 .or. size(pixels, 1) < 4) return
        do concurrent(y=1:height, x=1:width)
            pixels(1, x, y) = to_byte(sample_channel(ao, 1, ao_width, ao_height, x, y, width, height))
        end do
    end subroutine blend_occlusion

    subroutine fill_from_ao(ao, ao_width, ao_height, pixels, width, height, count)
        integer(c_int8_t), intent(in) :: ao(:, :, :)
        integer, intent(in) :: ao_width, ao_height, width, height, count

        integer(c_int8_t), intent(inout) :: pixels(:, :, :)
        integer :: at

        do concurrent(at=0:count - 1)
            block
            integer :: x, y
            x = modulo(at, width) + 1
            y = at / width + 1
            pixels(1, x, y) = to_byte(sample_channel(ao, 1, ao_width, ao_height, x, y, width, height))
            pixels(2, x, y) = -1_c_int8_t
            pixels(3, x, y) = -1_c_int8_t
            pixels(4, x, y) = -1_c_int8_t
            end block
        end do
    end subroutine fill_from_ao

    subroutine fill_mixed(ao, ao_width, ao_height, surface, surface_width, surface_height, pixels, width, height, count)
        integer(c_int8_t), intent(in) :: ao(:, :, :), surface(:, :, :)
        integer, intent(in) :: ao_width, ao_height, surface_width, surface_height, width, height, count

        integer(c_int8_t), intent(inout) :: pixels(:, :, :)
        integer :: at

        do concurrent(at=0:count - 1)
            block
            integer :: x, y
            x = modulo(at, width) + 1
            y = at / width + 1
            pixels(1, x, y) = to_byte(sample_channel(ao, 1, ao_width, ao_height, x, y, width, height))
            pixels(2, x, y) = to_byte(sample_channel(surface, 2, surface_width, surface_height, x, y, width, height))
            pixels(3, x, y) = to_byte(sample_channel(surface, 3, surface_width, surface_height, x, y, width, height))
            pixels(4, x, y) = to_byte(sample_channel(surface, 4, surface_width, surface_height, x, y, width, height))
            end block
        end do
    end subroutine fill_mixed

    ! Ein Kanal eines Bildes am Zielbildpunkt, je Achse für sich gefiltert: Wird die Achse verkleinert, Mittelwert über
    ! die Fläche (jede Quellspalte/-zeile mit ihrem Überlappungsanteil), sonst (auch gleich groß) bilinear an der Mitte
    ! des Zielbildpunkts mit geklemmten Rändern. So zeigt eine wachsende Achse keine Stufen, wenn die andere schrumpft.
    ! Rechnet doppelt genau und in fester Folge, damit jede Threadzahl dieselben Bytes liefert.
    pure function sample_channel(pixels, channel, width, height, x, y, target_width, target_height) result(value)
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        integer, intent(in) :: channel, width, height, x, y, target_width, target_height
        real(real64) :: value

        real(real64) :: total, weight, weight_x, weight_y, left_x, right_x, top_y, bottom_y, fx, fy
        integer :: px, py, first_x, last_x, first_y, last_y

        value = 0.0_real64
        if (width < 1 .or. height < 1 .or. target_width < 1 .or. target_height < 1) return
        call axis_span(x, width, target_width, first_x, last_x, left_x, right_x, fx)
        call axis_span(y, height, target_height, first_y, last_y, top_y, bottom_y, fy)
        total = 0.0_real64
        weight = 0.0_real64
        do py = first_y, last_y
            weight_y = axis_weight(py, height, target_height, first_y, last_y, top_y, bottom_y, fy)
            if (weight_y <= 0.0_real64) cycle
            do px = first_x, last_x
                weight_x = axis_weight(px, width, target_width, first_x, last_x, left_x, right_x, fx)
                if (weight_x <= 0.0_real64) cycle
                total = total + real(iand(int(pixels(channel, px, py)), 255), real64) * (weight_x * weight_y)
                weight = weight + weight_x * weight_y
            end do
        end do
        ! Bilinear auf beiden Achsen summieren die Gewichte zu 1 (bis auf Rundung): dann ohne Teilung, wie vor dem
        ! Filter je Achse (gleiche Bytes für alle Bilder, die auf beiden Achsen wachsen oder gleich bleiben).
        if (width > target_width .or. height > target_height) then
            if (weight > 0.0_real64) value = total / weight
        else
            value = total
        end if
    end function sample_channel

    ! Quellbereich einer Achse für den Zielindex at (1..target): verkleinert die Spalten/Zeilen unter [low, high],
    ! sonst die beiden Nachbarn des bilinearen Abtastpunkts, frac sein Anteil am zweiten.
    pure subroutine axis_span(at, size_of, target, first, last, low, high, frac)
        integer, intent(in) :: at, size_of, target
        integer, intent(out) :: first, last
        real(real64), intent(out) :: low, high, frac

        real(real64) :: f

        low = real(at - 1, real64) * real(size_of, real64) / real(target, real64)
        high = real(at, real64) * real(size_of, real64) / real(target, real64)
        frac = 0.0_real64
        if (size_of > target) then
            first = max(1, int(floor(low)) + 1)
            last = min(size_of, int(ceiling(high)))
        else
            f = (real(at - 1, real64) + 0.5_real64) * real(size_of, real64) / real(target, real64) - 0.5_real64
            f = min(max(f, 0.0_real64), real(size_of - 1, real64))
            first = int(floor(f)) + 1
            last = min(first + 1, size_of)
            frac = f - real(first - 1, real64)
        end if
    end subroutine axis_span

    ! Gewicht der Quellspalte/-zeile p in der Achse (aus axis_span).
    pure function axis_weight(p, size_of, target, first, last, low, high, frac) result(weight)
        integer, intent(in) :: p, size_of, target, first, last
        real(real64), intent(in) :: low, high, frac
        real(real64) :: weight

        if (size_of > target) then
            weight = min(high, real(p, real64)) - max(low, real(p - 1, real64))
        else if (first == last) then
            weight = 1.0_real64
        else if (p == first) then
            weight = 1.0_real64 - frac
        else
            weight = frac
        end if
    end function axis_weight

    ! Bytes wie in Bilderpuffern: -1 ist 255 (c_int8_t ist vorzeichenbehaftet).
    pure function to_byte(value) result(byte)
        real(real64), intent(in) :: value
        integer(c_int8_t) :: byte

        integer :: whole

        whole = nint(min(max(value, 0.0_real64), 255.0_real64))
        byte = int(whole - merge(256, 0, whole >= 128), c_int8_t)
    end function to_byte

end module ao_maps
