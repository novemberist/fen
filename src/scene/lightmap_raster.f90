! Lichtkarten vorberechnen, der Teil ohne Strahlen: welche Bildpunkte einer Karte auf welchen Stellen der Flächen
! liegen (Dreiecke im Raum der zweiten Texturkoordinate abtasten), und was danach mit dem gerechneten Bild geschieht
! (glätten, Ränder auffüllen, als Bytes ablegen). Das Licht selbst rechnet bake_texels in light_bake.f90.
! Bildpunkte zählen wie Texturen: (0, 0) der Texturkoordinate ist links oben, die erste Zeile die oberste.
module lightmap_raster
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    implicit none
    private

    public :: texel_spots, soften, spread_borders, to_srgb_byte

    ! Die Stellen, an denen Bildpunkte auf Flächen liegen: Spalte und Zeile im Bild, Ort und Normale in der Welt.
    type :: texel_spots
        integer :: count = 0
        integer, allocatable :: pixel(:, :)             ! (Spalte und Zeile ab 1, Stelle)
        real(c_float), allocatable :: position(:, :)    ! (3, Stelle)
        real(c_float), allocatable :: normal(:, :)      ! (3, Stelle), Länge 1
    contains
        procedure :: add_triangle
    end type texel_spots

contains

    ! Tastet ein Dreieck ab: uv (Koordinate, Ecke) sind seine zweiten Texturkoordinaten, corner und normals seine
    ! Ecken und deren Normalen in der Welt. Jeder Bildpunkt eines Bilds von width mal height, dessen Mitte im Dreieck
    ! liegt und den noch kein Dreieck hat (claimed, Spalte und Zeile), wird eine Stelle. Liegt das Dreieck auch
    ! außerhalb des Bilds, zählt nur der Teil darin.
    subroutine add_triangle(self, width, height, uv, corner, normals, claimed)
        class(texel_spots), intent(inout) :: self
        integer, intent(in) :: width, height
        real(c_float), intent(in) :: uv(2, 3), corner(3, 3), normals(3, 3)
        logical, intent(inout) :: claimed(:, :)

        ! Eine Mitte genau auf einer Kante gehört dazu: Sonst bliebe zwischen zwei Dreiecken eine Reihe leer.
        real(c_float), parameter :: SLACK = 1.0e-4_c_float
        real(c_float) :: a(2), b(2), c(2), area, at(2), w(3), normal(3), length, face(3), longest
        integer, allocatable :: pixels(:, :)
        real(c_float), allocatable :: positions(:, :), spot_normals(:, :)
        integer :: low(2), high(2), column, row, room

        a = uv(:, 1) * real([width, height], c_float)
        b = uv(:, 2) * real([width, height], c_float)
        c = uv(:, 3) * real([width, height], c_float)
        area = (b(1) - a(1)) * (c(2) - a(2)) - (b(2) - a(2)) * (c(1) - a(1))
        ! Auch im Texelraum kann ein fast flächenloses Dreieck eine Fläche allein aus Rundung bekommen.
        longest = max(sum((b - a)**2), sum((c - a)**2), sum((c - b)**2))
        if (abs(area) < 1.0e-12_c_float .or. abs(area) < 1.0e-6_c_float * longest) return
        face = [(corner(2, 2) - corner(2, 1)) * (corner(3, 3) - corner(3, 1)) - (corner(3, 2) - corner(3, 1)) * (corner(2, 3) - corner(2, 1)), &
                (corner(3, 2) - corner(3, 1)) * (corner(1, 3) - corner(1, 1)) - (corner(1, 2) - corner(1, 1)) * (corner(3, 3) - corner(3, 1)), &
                (corner(1, 2) - corner(1, 1)) * (corner(2, 3) - corner(2, 1)) - (corner(2, 2) - corner(2, 1)) * (corner(1, 3) - corner(1, 1))]
        longest = max(sum((corner(:, 2) - corner(:, 1))**2), sum((corner(:, 3) - corner(:, 1))**2), &
                      sum((corner(:, 3) - corner(:, 2))**2))
        if (norm2(face) < 1.0e-20_c_float .or. norm2(face) < 1.0e-6_c_float * longest) return
        face = face / norm2(face)
        low = max(1, floor(min(a, b, c)) + 1)
        high = min([width, height], floor(max(a, b, c)) + 1)
        do row = low(2), high(2)
            do column = low(1), high(1)
                if (claimed(column, row)) cycle
                at = real([column, row], c_float) - 0.5_c_float
                w(2) = ((at(1) - a(1)) * (c(2) - a(2)) - (at(2) - a(2)) * (c(1) - a(1))) / area
                w(3) = ((b(1) - a(1)) * (at(2) - a(2)) - (b(2) - a(2)) * (at(1) - a(1))) / area
                w(1) = 1.0_c_float - w(2) - w(3)
                if (any(w < -SLACK)) cycle
                claimed(column, row) = .true.
                room = 0
                if (allocated(self%pixel)) room = size(self%pixel, 2)
                if (self%count == room) then
                    room = max(4096, 2 * room)
                    allocate (pixels(2, room), positions(3, room), spot_normals(3, room))
                    if (self%count > 0) then
                        pixels(:, :self%count) = self%pixel(:, :self%count)
                        positions(:, :self%count) = self%position(:, :self%count)
                        spot_normals(:, :self%count) = self%normal(:, :self%count)
                    end if
                    call move_alloc(pixels, self%pixel)
                    call move_alloc(positions, self%position)
                    call move_alloc(spot_normals, self%normal)
                end if
                self%count = self%count + 1
                self%pixel(:, self%count) = [column, row]
                self%position(:, self%count) = matmul(corner, w)
                ! Die gemittelte Normale der Ecken, solange sie zur Vorderseite des Dreiecks zeigt.
                normal = matmul(normals, w)
                length = norm2(normal)
                if (length > 1.0e-6_c_float) normal = normal / length
                if (length <= 1.0e-6_c_float .or. dot_product(normal, face) <= 0.1_c_float) normal = face
                self%normal(:, self%count) = normal
            end do
        end do
    end subroutine add_triangle

    ! Glättet ein Bild (Farbe, Spalte, Zeile) über die Nachbarn jedes Bildpunkts, Mitte doppelt so schwer wie die
    ! Seiten, die Ecken halb so schwer; nur gültige Bildpunkte zählen und nur gültige ändern sich. Für den
    ! verrauschten Anteil einer Lichtkarte (das zurückgeworfene Licht); scharfe Schatten bleiben in dem anderen.
    pure subroutine soften(values, valid)
        real(c_float), intent(inout) :: values(:, :, :)
        logical, intent(in) :: valid(:, :)

        real(c_float), parameter :: WEIGHTS(-1:1, -1:1) = reshape([1.0, 2.0, 1.0, 2.0, 4.0, 2.0, 1.0, 2.0, 1.0], [3, 3])
        real(c_float), allocatable :: source(:, :, :)
        real(c_float) :: total(3), weight
        integer :: column, row, dx, dy, x, y

        source = values
        do row = 1, size(valid, 2)
            do column = 1, size(valid, 1)
                if (.not. valid(column, row)) cycle
                total = 0.0_c_float
                weight = 0.0_c_float
                do dy = -1, 1
                    do dx = -1, 1
                        x = column + dx
                        y = row + dy
                        if (x < 1 .or. y < 1 .or. x > size(valid, 1) .or. y > size(valid, 2)) cycle
                        if (.not. valid(x, y)) cycle
                        total = total + WEIGHTS(dx, dy) * source(:, x, y)
                        weight = weight + WEIGHTS(dx, dy)
                    end do
                end do
                values(:, column, row) = total / weight
            end do
        end do
    end subroutine soften

    ! Füllt ungültige Bildpunkte neben gültigen mit dem Mittel ihrer gültigen Nachbarn, rounds Reihen weit nach außen:
    ! Der Rand jeder Insel der Karte wächst, damit das Mischen beim Lesen dort kein Schwarz hereinzieht. valid nennt
    ! danach auch die gefüllten.
    pure subroutine spread_borders(values, valid, rounds)
        real(c_float), intent(inout) :: values(:, :, :)
        logical, intent(inout) :: valid(:, :)
        integer, intent(in) :: rounds

        logical, allocatable :: next_valid(:, :)
        real(c_float) :: total(3)
        integer :: round, column, row, dx, dy, x, y, neighbours

        do round = 1, rounds
            next_valid = valid
            do row = 1, size(valid, 2)
                do column = 1, size(valid, 1)
                    if (valid(column, row)) cycle
                    total = 0.0_c_float
                    neighbours = 0
                    do dy = -1, 1
                        do dx = -1, 1
                            x = column + dx
                            y = row + dy
                            if (x < 1 .or. y < 1 .or. x > size(valid, 1) .or. y > size(valid, 2)) cycle
                            if (.not. valid(x, y)) cycle
                            total = total + values(:, x, y)
                            neighbours = neighbours + 1
                        end do
                    end do
                    if (neighbours == 0) cycle
                    values(:, column, row) = total / real(neighbours, c_float)
                    next_valid(column, row) = .true.
                end do
            end do
            if (all(next_valid .eqv. valid)) exit
            valid = next_valid
        end do
    end subroutine spread_borders

    ! Ein linearer Wert von 0 bis 1 als Byte einer sRGB-Textur (die Grafikkarte rechnet beim Lesen zurück).
    elemental function to_srgb_byte(value) result(byte)
        real(c_float), intent(in) :: value
        integer(c_int8_t) :: byte

        real(c_float) :: bounded, encoded
        integer :: level

        bounded = min(max(value, 0.0_c_float), 1.0_c_float)
        if (bounded <= 0.0031308_c_float) then
            encoded = 12.92_c_float * bounded
        else
            encoded = 1.055_c_float * bounded**(1.0_c_float / 2.4_c_float) - 0.055_c_float
        end if
        level = min(max(nint(255.0_c_float * encoded), 0), 255)
        ! Bytes sind vorzeichenbehaftet: 128 bis 255 liegen als -128 bis -1.
        byte = int(merge(level - 256, level, level > 127), c_int8_t)
    end function to_srgb_byte

end module lightmap_raster
