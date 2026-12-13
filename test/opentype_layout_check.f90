! Area: gui
! Modultest für opentype_layout (über truetype): Unterschneidung aus GPOS und einzelne Ersetzungen aus GSUB an
! Adwaita Sans (Inter). Bezugswerte: test/reference/font_kerning_adwaita.txt (mit fontTools nach den Regeln von
! HarfBuzz gerechnet, mit hb-shape gegengeprüft). Verglichen wird jedes Paar der Zeichen der
! Oberfläche, auch die ohne Unterschneidung; dazu bekannte Paare, Liberation Sans (Tabelle kern und GPOS gleich),
! tnum und cv05 und eine Zufallsprüfung mit verdorbenen Bytes.
program opentype_layout_check
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use :: files, only: read_binary_file
    use :: truetype
    implicit none

    character(len=*), parameter :: FONT = "assets/fonts/AdwaitaSans-Regular.ttf"
    character(len=*), parameter :: REFERENCE = "test/reference/font_kerning_adwaita.txt"
    type(font_file) :: sans, liberation, mono
    character(len=:), allocatable :: error
    integer :: failures

    failures = 0
    call sans%load(FONT, error)
    if (.not. sans%ready) then
        print '(2a)', "opentype_layout_check: ", error
        error stop 1
    end if
    call check("Adwaita Sans: Paare kommen aus GPOS", sans%kerning_source == 2)
    ! Werte aus der Datei selbst (Bezugswerkzeug); in Einheiten der Schrift (2048 je Geviert).
    call check("A und V rücken um 140 zusammen", pair(sans, "A", "V") == -140)
    call check("V und A rücken um 140 zusammen", pair(sans, "V", "A") == -140)
    call check("T und o rücken um 160 zusammen", pair(sans, "T", "o") == -160)
    call check("T und y rücken um 128 zusammen", pair(sans, "T", "y") == -128)
    call check("H und H bleiben", pair(sans, "H", "H") == 0)
    call compare_reference()

    call liberation%load("assets/fonts/LiberationSans-Regular.ttf", error)
    call check("Liberation Sans: GPOS gilt vor kern, A/V wie bisher", liberation%kerning_source == 2 .and. &
               pair(liberation, "A", "V") == -152)
    call mono%load("assets/fonts/AdwaitaMono-Regular.ttf", error)
    call check("Adwaita Mono hat keine Paare", mono%kerning_source == 0 .and. pair(mono, "A", "V") == 0)

    call check_features()
    call check_corrupt()

    if (failures > 0) then
        print '(a, i0, a)', "opentype_layout_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "opentype_layout_check: alle Prüfungen bestanden"

contains

    integer function pair(font, left, right) result(shift)
        type(font_file), intent(in) :: font
        character(len=1), intent(in) :: left, right

        shift = font%kerning(font%glyph_of(iachar(left)), font%glyph_of(iachar(right)))
    end function pair

    ! Jedes Paar der Zeichen aus der Bezugsdatei: Paare ungleich 0 stehen dort, alle anderen sind 0.
    subroutine compare_reference()
        integer :: unit, status, count, i, j, left, right, value, wrong, pairs, nonzero
        integer, allocatable :: codes(:), expected(:, :)
        character(len=16) :: word
        character(len=4096) :: line

        open (newunit=unit, file=REFERENCE, status="old", action="read", iostat=status)
        call check("Bezugsdatei lesbar", status == 0)
        if (status /= 0) return
        allocate (codes(0), expected(0, 0))
        pairs = 0
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line(1:6) == "codes ") then
                read (line(7:), *) count
                deallocate (codes, expected)
                allocate (codes(count), expected(count, count))
                read (line(7:), *) count, codes
                expected = 0
            else if (line(1:5) == "pair ") then
                read (line(6:), *) left, right, value
                i = findloc(codes, left, dim=1)
                j = findloc(codes, right, dim=1)
                if (i > 0 .and. j > 0) then
                    expected(i, j) = value
                    pairs = pairs + 1
                end if
            end if
        end do
        close (unit)
        word = ""
        wrong = 0
        nonzero = 0
        do i = 1, size(codes)
            do j = 1, size(codes)
                value = sans%kerning(sans%glyph_of(codes(i)), sans%glyph_of(codes(j)))
                if (value /= 0) nonzero = nonzero + 1
                if (value /= expected(i, j)) then
                    wrong = wrong + 1
                    if (wrong <= 5) print '(a, 2(i0, 1x), a, i0, a, i0)', "  Paar ", codes(i), codes(j), &
                        "erwartet ", expected(i, j), ", gelesen ", value
                end if
            end do
        end do
        print '(a, i0, a, i0, a, i0, a)', "opentype_layout_check: ", size(codes)**2, " Paare aus ", size(codes), &
            " Zeichen verglichen, ", nonzero, " ungleich 0"
        call check("Paare der Bezugsdatei gelesen (über 1.500)", pairs > 1500)
        call check("jedes Paar gleich dem Bezugswert", wrong == 0 .and. nonzero == pairs)
    end subroutine compare_reference

    ! tnum und cv05: Nummern wie in der Bezugsdatei, Ziffern gleich breit, abschaltbar, Fehler für Unbekanntes.
    subroutine check_features()
        integer :: unit, status, code, before, after, wrong, seen, i
        integer :: plain_l, widths(10)
        character(len=4) :: tag
        character(len=256) :: line
        character(len=4), allocatable :: none(:)

        plain_l = sans%glyph_of(iachar("l"))
        do i = 0, 9
            widths(i + 1) = sans%advance_of(sans%glyph_of(48 + i))
        end do
        call check("ohne tnum sind die Ziffern verschieden breit", any(widths /= widths(1)))
        wrong = 0
        seen = 0
        do i = 1, 2
            tag = merge("tnum", "cv05", i == 1)
            call sans%set_features([tag], error)
            call check("Merkmal " // tag // " gefunden", len(error) == 0)
            open (newunit=unit, file=REFERENCE, status="old", action="read", iostat=status)
            if (status /= 0) return
            do
                read (unit, '(a)', iostat=status) line
                if (status /= 0) exit
                if (line(1:11) /= "subst " // tag) cycle
                read (line(12:), *) code, before, after
                seen = seen + 1
                if (sans%glyph_of(code) /= after) wrong = wrong + 1
            end do
            close (unit)
        end do
        call check("Ersetzungen der Bezugsdatei gelesen (tnum)", seen > 20)
        call check("jede Ersetzung gleich dem Bezugswert", wrong == 0)
        ! Adwaita Sans bildet das l schon in cmap auf l.ss02 ab (Nummer 751, mit Fuß); cv05 ersetzt nur das
        ! unerreichbare l (736) und ändert deshalb kein Zeichen, gleich wie hb-shape --features=cv05.
        call check("cv05 lässt das l (schon l.ss02 = 751)", sans%glyph_of(iachar("l")) == plain_l .and. plain_l == 751)

        call sans%set_features(["tnum", "cv05"], error)
        do i = 0, 9
            widths(i + 1) = sans%advance_of(sans%glyph_of(48 + i))
        end do
        call check("mit tnum sind alle Ziffern gleich breit", all(widths == widths(1)) .and. len(error) == 0)
        call check("beide Merkmale zugleich", sans%glyph_of(iachar("l")) == plain_l .and. len(error) == 0)
        call sans%set_features(["tnum", "xyzw"], error)
        call check("unbekanntes Merkmal gemeldet, bekanntes gilt", index(error, "xyzw") > 0 .and. &
                   sans%glyph_of(48) /= sans%glyph_of(48 + 1) .and. sans%advance_of(sans%glyph_of(49)) == widths(1))
        allocate (none(0))
        call sans%set_features(none, error)
        call check("leere Liste schaltet ab", sans%glyph_of(48) /= sans%glyph_of(49) .and. &
                   sans%advance_of(sans%glyph_of(49)) /= widths(1) .and. len(error) == 0)
        call check("Unterschneidung nach dem Abschalten wie vorher", pair(sans, "A", "V") == -140)
        call liberation%set_features(["tnum"], error)
        call check("Liberation Sans ohne tnum: gemeldet, Ziffern unverändert", len(error) > 0 .and. &
                   liberation%glyph_of(48) > 0)
    end subroutine check_features

    ! Verdorbene Bytes (zufällig, auch in GPOS und GSUB): Lesen und Fragen enden, Ergebnisse bleiben im Bereich.
    subroutine check_corrupt()
        integer(c_int8_t), allocatable :: original(:), bytes(:)
        type(font_file) :: broken
        integer :: round, k, at, shift, glyph, rounds, seed_size
        integer, allocatable :: seed(:)
        real :: random
        logical :: sane

        if (.not. read_binary_file(FONT, original)) then
            call check("Schrift für die Zufallsprüfung lesbar", .false.)
            return
        end if
        call random_seed(size=seed_size)
        allocate (seed(seed_size))
        seed = 20261107
        call random_seed(put=seed)
        rounds = 60
        sane = .true.
        do round = 1, rounds
            bytes = original
            do k = 1, 2000
                call random_number(random)
                at = 1 + int(random * real(size(bytes) - 1))
                call random_number(random)
                bytes(at) = int(int(random * 256.0) - 128, c_int8_t)
            end do
            call broken%load_bytes(bytes, error)
            if (.not. broken%ready) cycle
            call broken%set_features(["tnum", "cv05", "kern"], error)
            do k = 65, 122
                glyph = broken%glyph_of(k)
                if (glyph < 0 .or. glyph >= broken%glyph_count) sane = .false.
                shift = broken%kerning(glyph, broken%glyph_of(k + 1))
                if (abs(shift) > 32768) sane = .false.
            end do
        end do
        call check("verdorbene Bytes: Nummern im Bereich, Werte in 16 Bit", sane)
    end subroutine check_corrupt

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program opentype_layout_check
