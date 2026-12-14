! Area: materials
! Prüft die Rechenkerne der Verdeckung aus dem Material (ao_maps): Zielraster ist das größere der beiden Bilder,
! bilineares Vergrößern, Mittelwert über die Fläche beim Verkleinern (in eine vorhandene Karte), R ersetzt (kein
! Produkt), G/B/A der Oberflächenkarte, Cache-Schlüssel; Filter je Achse (4 x 2 -> 2 x 4), Bildbudget des
! Zielrasters (gekreuzte Seiten 32768 x 1 und 1 x 32768), Halbwerte einer .fmip mit RGBA16F.
program ao_maps_check
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int16_t, c_int64_t
    use :: ao_maps, only: blend_occlusion, mix_occlusion, occlusion_key, occlusion_target, half_texels, image_pixels
    use :: images, only: decoded_image, decode_bytes
    use :: mip_format, only: mip_file_bytes_ext, mip_write_header_ext, half_value, MIP_FORMAT_RGBA16F
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_is_nan, ieee_is_negative
    implicit none

    integer(c_int8_t), allocatable :: ao(:, :, :), surface(:, :, :), pixels(:, :, :), rows(:, :), file(:)
    integer :: failures, width, height, status, header
    logical :: reduced, ok
    type(decoded_image) :: image

    failures = 0
    call check("Schlüssel aus Oberflächen- und Verdeckungsname", &
               occlusion_key("rough.png", "ao.png") == "rough.png|ao:ao.png:v1")
    call check("Schlüssel ohne Oberflächenkarte", occlusion_key("", "ao.png") == "|ao:ao.png:v1")

    ! Gleiche Größe: R = Verdeckung, G/B/A = Oberflächenkarte; 255 steht als -1 in den Bytes.
    allocate (ao(4, 2, 2))
    ao(1, :, :) = byte(64)
    ao(2:4, :, :) = byte(255)
    allocate (surface(4, 2, 2))
    surface(1, :, :) = byte(0)
    surface(2, :, :) = byte(255)
    surface(3, :, :) = byte(7)
    surface(4, :, :) = byte(200)
    call mix_occlusion(ao, 2, 2, surface, 2, 2, pixels)
    call check("gleiches Raster: R ersetzt, G/B/A übernommen", size(pixels, 2) == 2 .and. size(pixels, 3) == 2 &
               .and. all(unsigned(pixels(1, :, :)) == 64) .and. all(unsigned(pixels(2, :, :)) == 255) &
               .and. all(unsigned(pixels(3, :, :)) == 7) .and. all(unsigned(pixels(4, :, :)) == 200))

    ! Ohne Oberflächenkarte: G/B/A weiß.
    call mix_occlusion(ao, 2, 2, surface(:, :, :0), 0, 0, pixels)
    call check("ohne Oberflächenkarte: G/B/A 1", size(pixels, 2) == 2 .and. all(unsigned(pixels(2:4, :, :)) == 255) &
               .and. all(unsigned(pixels(1, :, :)) == 64))

    ! Zielraster ist das größere Bild: AO 2 x 2, Oberfläche 4 x 4. Bilinear an den Zielmitten: 0,25 · 255 = 64,
    ! 0,75 · 255 = 191, danach 255.
    deallocate (surface)
    allocate (surface(4, 4, 4))
    surface(:, :, :) = byte(9)
    ao(1, 1, :) = byte(0)
    ao(1, 2, :) = byte(255)
    call mix_occlusion(ao, 2, 2, surface, 4, 4, pixels)
    call check("größere Oberflächenkarte gibt das Zielraster", size(pixels, 2) == 4 .and. size(pixels, 3) == 4)
    call check("Vergrößern bilinear", unsigned(pixels(1, 1, 1)) == 0 .and. unsigned(pixels(1, 2, 1)) == 64 &
               .and. unsigned(pixels(1, 3, 1)) == 191 .and. unsigned(pixels(1, 4, 1)) == 255)
    call check("G/B/A aus der größeren Oberflächenkarte", all(unsigned(pixels(2:4, :, :)) == 9))

    ! Verkleinern über die Fläche (in eine vorhandene Karte): AO 4 x 4, Spalten 0,0,255,255, Ziel 2 x 2.
    deallocate (ao)
    allocate (ao(4, 4, 4))
    ao(1, 1:2, :) = byte(0)
    ao(1, 3:4, :) = byte(255)
    ao(2:4, :, :) = byte(1)
    deallocate (surface)
    allocate (surface(4, 2, 2))
    surface(1, :, :) = byte(0)
    surface(2, :, :) = byte(11)
    surface(3, :, :) = byte(12)
    surface(4, :, :) = byte(13)
    call blend_occlusion(ao, 4, 4, surface)
    call check("Verkleinern mit Mittelwert über die Fläche", unsigned(surface(1, 1, 1)) == 0 &
               .and. unsigned(surface(1, 2, 1)) == 255)
    call check("blend_occlusion ersetzt nur R", all(unsigned(surface(2, :, :)) == 11) &
               .and. all(unsigned(surface(3, :, :)) == 12) .and. all(unsigned(surface(4, :, :)) == 13))

    ! Filter je Achse: AO 4 x 2 in eine Karte 2 x 4. x verkleinert (Mittelwert), y vergrößert (bilinear). Mit einem
    ! Filter über beide Achsen zugleich zeigte die wachsende Achse Stufen 0, 0, 255, 255.
    deallocate (ao, surface)
    allocate (ao(4, 4, 2), surface(4, 2, 4))
    ao(1, :, 1) = byte(0)
    ao(1, :, 2) = byte(255)
    ao(2:4, :, :) = byte(1)
    surface(:, :, :) = byte(5)
    call blend_occlusion(ao, 4, 2, surface)
    call check("Filter je Achse: wachsende Achse bilinear (0, 64, 191, 255)", &
               all(unsigned(surface(1, 1, :)) == [0, 64, 191, 255]) .and. all(unsigned(surface(1, 2, :)) == [0, 64, 191, 255]))
    ! Schrumpfende Achse mit verschiedenen Werten in jedem Spaltenpaar: (0 + 100) / 2 und (200 + 250) / 2.
    ao(1, 1, :) = byte(0)
    ao(1, 2, :) = byte(100)
    ao(1, 3, :) = byte(200)
    ao(1, 4, :) = byte(250)
    surface(:, :, :) = byte(5)
    call blend_occlusion(ao, 4, 2, surface)
    call check("Filter je Achse: schrumpfende Achse über die Fläche (50, 225)", &
               all(unsigned(surface(1, 1, :)) == 50) .and. all(unsigned(surface(1, 2, :)) == 225))

    ! Bildbudget: Breite und Höhe je Achse maximiert ergäben aus 32768 x 1 und 1 x 32768 ein Raster 32768² (4 GiB).
    call occlusion_target(4, 4, 2, 2, width, height, reduced)
    call check("Zielraster im Budget bleibt das größere Bild", width == 4 .and. height == 4 .and. .not. reduced)
    call occlusion_target(32768, 1, 1, 32768, width, height, reduced)
    ok = reduced .and. int(width, c_int64_t) * height <= 4_c_int64_t * 32768
    call check("gekreuzte Seiten 32768 x 1 und 1 x 32768: Zielraster begrenzt", ok)
    call check("gekreuzte Seiten: Zielraster genau 362 x 362", width == 362 .and. height == 362)
    call occlusion_target(1, 32768, 32768, 1, width, height, reduced)
    call check("gekreuzte Seiten 1 x 32768 und 32768 x 1: Zielraster begrenzt", &
               reduced .and. int(width, c_int64_t) * height <= 4_c_int64_t * 32768)
    call check("gekreuzte Seiten umgekehrt: Zielraster genau 362 x 362", width == 362 .and. height == 362)
    ! Absolute Grenze 16384² auch dort, wo das Vierfache des größeren Bildes mehr erlaubte: AO 16384², Oberfläche
    ! 32768 x 8192 (je 2^28 Bildpunkte, das Vierfache 2^30), je Achse maximiert 32768 x 16384 = 2^29.
    call occlusion_target(16384, 16384, 32768, 8192, width, height, reduced)
    call check("absolute Grenze: begrenzt", reduced)
    call check("absolute Grenze: höchstens 16384² Bildpunkte", int(width, c_int64_t) * height <= 268435456_c_int64_t)
    call check("absolute Grenze: Seitenverhältnis 2 : 1 erhalten", abs(width - 2 * height) <= 2)
    ! Erst mischen, wenn das Raster begrenzt ist (sonst legte der Test selbst 4 GiB an).
    if (ok) then
        deallocate (ao, surface)
        allocate (ao(4, 32768, 1), surface(4, 1, 32768))
        ao(:, :, :) = byte(100)
        surface(:, :, :) = byte(7)
        call mix_occlusion(ao, 32768, 1, surface, 1, 32768, pixels)
        call check("gekreuzte Seiten: gemischte Karte 362 x 362", size(pixels, 2) == 362 .and. size(pixels, 3) == 362)
        if (size(pixels, 2) > 0 .and. size(pixels, 3) > 0) then
            call check("gekreuzte Seiten: R und G/B/A richtig", all(unsigned(pixels(1, :, :)) == 100) &
                       .and. all(unsigned(pixels(2:4, :, :)) == 7))
        end if
    end if

    ! Halbwerte (RGBA16F) als Bytes: 0,25 -> 64, 1 -> 255, 2 -> 255 (begrenzt), -1 -> 0, NaN -> 0, Unendlich -> 255.
    allocate (rows(16, 1))
    rows(:, 1) = int([0, 52, 0, 60, 0, 64, 0, -68, 0, 60, 0, 126, 0, 124, 0, 56], c_int8_t)
    call half_texels(rows, 2, 1, pixels)
    call check("Halbwerte: begrenzt, gerundet, NaN 0", all(unsigned(pixels(:, 1, 1)) == [64, 255, 255, 0]) &
               .and. all(unsigned(pixels(:, 2, 1)) == [255, 0, 255, 128]))

    ! Halbwerte als feste Bitmuster (half_value, Vorzeichen genau einmal): 0xFC00 −∞, 0x7C00 +∞, 0x8000 −0,
    ! 0x0001 kleinster Subnormalwert 2^-24, 0x8001 sein Negatives, 0x03FF größter Subnormalwert 1023 · 2^-24.
    call check("Halbwert 0xFC00 ist −∞", is_inf(half_value(-1024_c_int16_t), .true.))
    call check("Halbwert 0x7C00 ist +∞", is_inf(half_value(31744_c_int16_t), .false.))
    call check("Halbwert 0x8000 ist −0", half_value(int(-32768, c_int16_t)) == 0.0_real64 .and. &
               ieee_is_negative(half_value(int(-32768, c_int16_t))))
    call check("Halbwert 0x0001 ist 2^-24", half_value(1_c_int16_t) == 2.0_real64**(-24))
    call check("Halbwert 0x8001 ist −2^-24", half_value(int(-32767, c_int16_t)) == -2.0_real64**(-24))
    call check("Halbwert 0x03FF ist 1023 · 2^-24", half_value(1023_c_int16_t) == 1023.0_real64 * 2.0_real64**(-24))
    ! Als Bytes: −∞ und −0 werden 0, +∞ 255.
    rows(:, 1) = int([0, -4, 0, -128, 0, 124, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0], c_int8_t)
    call half_texels(rows, 2, 1, pixels)
    call check("Halbwerte −∞, −0, +∞, Subnormal als Bytes", all(unsigned(pixels(:, 1, 1)) == [0, 0, 255, 0]))

    ! Eine .fmip mit RGBA16F (2 x 1): image_pixels rechnet Halbwerte um, statt die Bytes als RGBA8 zu lesen.
    header = int(mip_file_bytes_ext(2, 1, 1, MIP_FORMAT_RGBA16F, .false.)) - 16
    allocate (file(header + 16))
    file(:) = 0_c_int8_t
    file(header + 1:) = int([0, 52, 0, 60, 0, 60, 0, 60, 0, 60, 0, 56, 0, 0, 0, 60], c_int8_t)
    call mip_write_header_ext(2, 1, 1, 0, MIP_FORMAT_RGBA16F, .false., file, status)
    call check(".fmip RGBA16F angelegt", status == 0)
    image = decode_bytes("ao_check.fmip", file)
    call check(".fmip RGBA16F gelesen", image%valid())
    if (image%valid()) then
        call image_pixels(image, "ao_check.fmip", pixels, ok)
        ! Nacheinander (Fortran wertet .and. nicht verkürzt aus): erst Erfolg, dann Form, dann Werte.
        call check(".fmip RGBA16F: angenommen", ok)
        if (ok) then
            call check(".fmip RGBA16F: Form 4 x 2 x 1", size(pixels, 1) == 4 .and. size(pixels, 2) == 2 &
                       .and. size(pixels, 3) == 1)
            if (size(pixels, 1) == 4 .and. size(pixels, 2) == 2 .and. size(pixels, 3) == 1) then
                call check(".fmip RGBA16F: Verdeckung numerisch umgerechnet", &
                           all(unsigned(pixels(:, 1, 1)) == [64, 255, 255, 255]) .and. &
                           all(unsigned(pixels(:, 2, 1)) == [255, 128, 0, 255]))
            end if
        end if
    end if
    call image%release()

    ! Unbrauchbare Bilder: leer, ohne Abbruch.
    call mix_occlusion(ao(:, :, :0), 0, 0, surface(:, :, :0), 0, 0, pixels)
    call check("leere Verdeckung ergibt eine leere Karte", size(pixels, 2) == 0)

    if (failures > 0) then
        print '(a, i0, a)', "ao_maps_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "ao_maps_check: alle Prüfungen bestanden"
contains
    ! Bytes als Zahlen 0..255 (c_int8_t ist vorzeichenbehaftet, -1 ist 255).
    elemental function unsigned(value) result(number)
        integer(c_int8_t), intent(in) :: value
        integer :: number

        number = iand(int(value), 255)
    end function unsigned

    pure function byte(value) result(stored)
        integer, intent(in) :: value
        integer(c_int8_t) :: stored

        stored = int(value - merge(256, 0, value >= 128), c_int8_t)
    end function byte

    ! Unendlich mit dem verlangten Vorzeichen.
    function is_inf(value, negative) result(matches)
        real(real64), intent(in) :: value
        logical, intent(in) :: negative
        logical :: matches

        matches = .false.
        if (ieee_is_finite(value) .or. ieee_is_nan(value)) return
        matches = ieee_is_negative(value) .eqv. negative
    end function is_inf

    subroutine check(label, ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok
        if (ok) return
        print '(2a)', "FEHLER: ", label
        failures = failures + 1
    end subroutine check
end program ao_maps_check
