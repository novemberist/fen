! Area: assets
! Modultest für images: die mittlere Farbe eines Bildes (image%mean, linear) an Bildern mit periodischem Muster, deren
! Mittel sich ausrechnen lässt, und an der eingecheckten uv_grid.png. Ein Raster von Stichproben, das mit dem Muster
! zusammenfällt, trifft immer dieselbe Stelle; kleine Bilder zählen deshalb ganz, große mit Stichproben, die durch
! alle Zeilen und Spalten wandern. Die Musterbilder schreibt der Test als PNG nach build/tmp/.
! Dazu die Bildformate: PNG am Inhalt erkannt, gleich unter welcher Endung; BMP, TGA und GIF abgelehnt, keine Bytes
! abgelehnt.
program images_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: files, only: read_binary_file
    use :: images, only: decode_bytes, decode_file, decoded_image, write_png
    implicit none

    ! Farbe der Flächen zwischen den Linien des Musters (rot, grün, blau), die Linien sind schwarz.
    integer, parameter :: FILL(3) = [255, 128, 64]
    ! EXACT für Bilder, deren Bildpunkte alle zählen (bis 65.536), SAMPLED für größere.
    real(c_float), parameter :: EXACT = 2.0e-4_c_float, SAMPLED = 2.0e-3_c_float
    ! Ein gültiges GIF mit einem Bildpunkt; es darf auch unter der Endung .png nicht gelesen werden.
    integer, parameter :: GIF(35) = [71, 73, 70, 56, 57, 97, 1, 0, 1, 0, 128, 0, 0, 255, 0, 0, 0, 0, 255, 44, 0, 0, &
                                     0, 0, 1, 0, 1, 0, 0, 2, 2, 68, 1, 0, 59]
    ! Ein gültiges BMP mit einem Bildpunkt (24 Bit, unkomprimiert, Zeile auf vier Bytes aufgefüllt).
    integer, parameter :: BMP(58) = [66, 77, 58, 0, 0, 0, 0, 0, 0, 0, 54, 0, 0, 0, &
                                     40, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 24, 0, 0, 0, 0, 0, 4, 0, 0, 0, &
                                     0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 255, 0]
    character(len=*), parameter :: GRID_FILE = "build/tmp/images_check_grid.png"
    type(decoded_image) :: image
    real(c_float) :: share
    integer :: failures

    failures = 0

    ! Linien alle 16 Bildpunkte in beiden Richtungen, die erste in Zeile und Spalte 1: Ein Raster mit Schrittweite 16
    ! träfe bei 512 x 512 nur Linien und ergäbe schwarz.
    image = decode_bytes("Gitter 16", grid_png(512, 512, 16))
    call check("das Bild mit Gitter ist lesbar", image%valid())
    share = (15.0_c_float / 16.0_c_float)**2
    call check("Gitter im Abstand 16, 512 x 512: Mittel des ganzen Bildes", close_to(image%mean, share * linear(FILL), SAMPLED))
    call check("das Gitter deckt überall", .not. image%translucent)
    call image%release()

    ! Dasselbe größer und nicht quadratisch, mit einer Periode, die nur die Breite teilt.
    image = decode_bytes("Gitter 32", grid_png(2048, 1000, 32))
    call check("das große Bild ist lesbar", image%valid())
    share = real((2048 - 64) * (1000 - 32), c_float) / real(2048 * 1000, c_float)
    call check("Gitter im Abstand 32, 2048 x 1000", close_to(image%mean, share * linear(FILL), SAMPLED))
    call image%release()

    ! Abstand 7 teilt weder Breite noch Höhe; mit 60.000 Bildpunkten zählen alle.
    image = decode_bytes("Gitter 7", grid_png(300, 200, 7))
    call check("das schiefe Bild ist lesbar", image%valid())
    share = real((300 - 43) * (200 - 29), c_float) / real(300 * 200, c_float)
    call check("Gitter im Abstand 7, 300 x 200", close_to(image%mean, share * linear(FILL), EXACT))
    call image%release()

    ! Ein einzelner Bildpunkt und eine einzelne Zeile.
    image = decode_bytes("Punkt", grid_png(1, 1, 2))
    call check("ein Bildpunkt: schwarz", image%valid() .and. close_to(image%mean, [0.0_c_float, 0.0_c_float, 0.0_c_float], EXACT))
    call image%release()
    image = decode_bytes("Zeile", grid_png(4, 2, 4))
    call check("vier mal zwei Bildpunkte", close_to(image%mean, 3.0_c_float / 8.0_c_float * linear(FILL), EXACT))
    call image%release()

    ! Die Textur der Testszenen; Sollwert mit Python über alle Bildpunkte gerechnet.
    image = decode_file("assets/textures/uv_grid.png")
    call check("uv_grid.png ist lesbar", image%valid())
    call check("uv_grid.png: Mittel des ganzen Bildes", &
               close_to(image%mean, [0.264923_c_float, 0.264759_c_float, 0.123491_c_float], SAMPLED))
    call image%release()

    ! Bildformate: nur PNG und JPEG (und eigene Mipketten), erkannt am Inhalt; jedes andere Format lehnt die Engine
    ! ab, bevor SDL3_image es sieht.
    image = decode_bytes("gitter.tga", grid_png(4, 2, 4))
    call check("PNG unter .tga am Inhalt erkannt und gelesen", image%valid() .and. image%width == 4)
    call image%release()
    image = decode_bytes("klein.tga", tga_bytes())
    call check("TGA unter .tga abgelehnt", .not. image%valid())
    image = decode_bytes("klein.bmp", bytes_of(BMP))
    call check("BMP unter .bmp abgelehnt", .not. image%valid())
    image = decode_bytes("klein.png", bytes_of(GIF))
    call check("GIF unter .png abgelehnt", .not. image%valid())
    image = decode_bytes("leer.png", [integer(c_int8_t) ::])
    call check("keine Bytes: abgelehnt", .not. image%valid())

    if (failures == 0) then
        print '(a)', "images_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "images_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Die Bytes einer PNG-Datei: FILL, mit schwarzen Linien in jeder Zeile und Spalte, deren Nummer (ab 0, von oben
    ! und links) sich durch spacing teilen lässt. Geschrieben mit write_png nach GRID_FILE und zurückgelesen.
    function grid_png(width, height, spacing) result(content)
        integer, intent(in) :: width, height, spacing
        integer(c_int8_t), allocatable :: content(:)

        integer(c_int8_t), allocatable :: pixels(:, :, :)
        integer :: row, column, unit, status

        allocate (pixels(4, width, height))
        pixels = 0_c_int8_t
        pixels(4, :, :) = signed(255)
        do row = 0, height - 1
            do column = 0, width - 1
                if (mod(row, spacing) == 0 .or. mod(column, spacing) == 0) cycle
                pixels(1:3, column + 1, row + 1) = bytes_of(FILL)
            end do
        end do
        if (.not. write_png(GRID_FILE, pixels)) error stop "images_check: Musterbild nicht schreibbar"
        if (.not. read_binary_file(GRID_FILE, content)) error stop "images_check: Musterbild nicht lesbar"
        open (newunit=unit, file=GRID_FILE, status="old", iostat=status)
        if (status == 0) close (unit, status="delete")
    end function grid_png

    ! TGA 2 x 1, Art 2 (Farbe, ungepackt), 32 Bit, oberste Zeile zuerst; je Bildpunkt blau, grün, rot, Deckkraft.
    function tga_bytes() result(content)
        integer(c_int8_t), allocatable :: content(:)

        content = bytes_of([0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 1, 0, 32, 40, 10, 20, 30, 255, 40, 50, 60, 255])
    end function tga_bytes

    ! Werte von 0 bis 255 als Bytes.
    pure function bytes_of(levels) result(content)
        integer, intent(in) :: levels(:)
        integer(c_int8_t) :: content(size(levels))

        integer :: i

        content = [(signed(levels(i)), i = 1, size(levels))]
    end function bytes_of

    ! Ein Wert von 0 bis 255 als vorzeichenbehaftetes Byte.
    pure function signed(level) result(byte)
        integer, intent(in) :: level
        integer(c_int8_t) :: byte

        byte = int(merge(level - 256, level, level > 127), c_int8_t)
    end function signed

    ! Farbe aus Werten von 0 bis 255, von sRGB nach linear wie in images (Exponent 2,2).
    pure function linear(levels) result(color)
        integer, intent(in) :: levels(3)
        real(c_float) :: color(3)

        color = (real(levels, c_float) / 255.0_c_float)**2.2_c_float
    end function linear

    pure function close_to(color, expected, tolerance) result(is_close)
        real(c_float), intent(in) :: color(3), expected(3), tolerance
        logical :: is_close

        is_close = all(abs(color - expected) < tolerance)
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program images_check
