! Rechenkern: ein Bild aus Bytes (rot, grün, blau, Deckkraft) auf andere Maße bringen, ohne Grafik und ohne SDL.
! Gebraucht für den eigenen Mauszeiger (api_cursor.f90), dessen Bild in der Größe des Fensters entstehen muss.
!
! Verfahren: Flächenmittel. Jeder Bildpunkt des Ziels deckt ein Rechteck im Ausgangsbild; sein Wert ist das Mittel
! der Bildpunkte darunter, jeder gewichtet mit dem Anteil seiner Fläche, der im Rechteck liegt. Beim Verkleinern
! geht so kein Bildpunkt verloren (ein Zeiger mit dünnem Rand behält ihn als blassen Rand), beim Vergrößern um eine
! ganze Zahl bleibt jeder Bildpunkt ein scharfes Quadrat. Farben zählen mit ihrer Deckkraft: Ein durchsichtiger
! Bildpunkt färbt seinen Nachbarn nicht (sonst bekäme ein Zeiger auf durchsichtigem Schwarz einen dunklen Saum).
! Gemittelt werden die Bytes, wie sie sind (sRGB), nicht lineare Farbwerte: So bleibt ein Bild bei gleichen Maßen
! Byte für Byte gleich, und für die wenigen Bildpunkte eines Zeigers ist der Unterschied nicht zu sehen.
module image_scale
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private

    public :: scale_image, scale_point

contains

    ! Bringt source (4 Bytes je Bildpunkt, Spalte, Zeile) auf die Maße von scaled. Beide müssen mindestens einen
    ! Bildpunkt haben.
    pure subroutine scale_image(source, scaled)
        integer(c_int8_t), intent(in) :: source(:, :, :)
        integer(c_int8_t), intent(out) :: scaled(:, :, :)

        real(real64) :: step_x, step_y, low_x, high_x, low_y, high_y, share, opacity, covered, color(3), weight
        integer :: column, row, x, y, first_x, last_x, first_y, last_y, width, height, channel, level

        width = size(source, 2)
        height = size(source, 3)
        scaled = 0_c_int8_t
        if (width < 1 .or. height < 1 .or. size(scaled, 2) < 1 .or. size(scaled, 3) < 1) return
        step_x = real(width, real64) / real(size(scaled, 2), real64)
        step_y = real(height, real64) / real(size(scaled, 3), real64)
        do row = 1, size(scaled, 3)
            low_y = (row - 1) * step_y
            high_y = row * step_y
            first_y = min(int(low_y) + 1, height)
            last_y = min(max(ceiling(high_y), first_y), height)
            do column = 1, size(scaled, 2)
                low_x = (column - 1) * step_x
                high_x = column * step_x
                first_x = min(int(low_x) + 1, width)
                last_x = min(max(ceiling(high_x), first_x), width)
                opacity = 0.0_real64
                covered = 0.0_real64
                color = 0.0_real64
                do y = first_y, last_y
                    do x = first_x, last_x
                        ! Der Anteil der Fläche dieses Bildpunkts, der unter dem Bildpunkt des Ziels liegt.
                        share = max(min(real(x, real64), high_x) - max(real(x - 1, real64), low_x), 0.0_real64) &
                                * max(min(real(y, real64), high_y) - max(real(y - 1, real64), low_y), 0.0_real64)
                        weight = share * byte(source(4, x, y))
                        covered = covered + share
                        opacity = opacity + weight
                        do channel = 1, 3
                            color(channel) = color(channel) + weight * byte(source(channel, x, y))
                        end do
                    end do
                end do
                if (covered <= 0.0_real64 .or. opacity <= 0.0_real64) cycle
                do channel = 1, 3
                    level = nint(color(channel) / opacity)
                    scaled(channel, column, row) = signed(level)
                end do
                level = nint(opacity / covered)
                scaled(4, column, row) = signed(level)
            end do
        end do
    end subroutine scale_image

    ! Wohin ein Bildpunkt (ab 0) eines Bilds der Länge length nach dem Skalieren auf scaled_length fällt: der
    ! Bildpunkt des Ziels, der seine linke obere Ecke enthält. Für die Spitze eines Zeigers.
    pure function scale_point(point, length, scaled_length) result(scaled)
        integer, intent(in) :: point, length, scaled_length
        integer :: scaled

        scaled = 0
        if (length < 1 .or. scaled_length < 1) return
        scaled = int(real(point, real64) * real(scaled_length, real64) / real(length, real64))
        scaled = min(max(scaled, 0), scaled_length - 1)
    end function scale_point

    ! Ein Byte als Zahl von 0 bis 255 (Fortran kennt nur Bytes mit Vorzeichen).
    pure elemental function byte(value) result(level)
        integer(c_int8_t), intent(in) :: value
        real(real64) :: level

        level = real(iand(int(value), 255), real64)
    end function byte

    pure elemental function signed(level) result(value)
        integer, intent(in) :: level
        integer(c_int8_t) :: value

        integer :: bounded

        bounded = min(max(level, 0), 255)
        if (bounded > 127) bounded = bounded - 256
        value = int(bounded, c_int8_t)
    end function signed
end module image_scale
