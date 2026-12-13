! Abhängigkeitskarte als Daten für das CPU-Orakel der UV-Programme:
! Texel, wie der Shader sie nach dem Dekodieren liest, Rand je Achse und Filter. evaluate_uv64/32 (uv_programs.f90)
! tasten damit `sample 0` ab wie die Grafikkarte die Stufe 0 der Karte: nächster Nachbar an floor(u · Breite), linear
! zwischen den vier Nachbarn um u · Breite − 0,5, Rand nach den Regeln von Vulkan. Mips kennt das Orakel nicht (nur
! Stufe 0). Dazu der Würfel (Programmkarte 3) als Daten für `cube`: sechs Flächen +X −X +Y −Y +Z −Z, Fläche und
! Lage nach der Tabelle von Vulkan.
module uv_program_maps
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    ! Rand je Achse; dieselben Nummern wie dependent_sampler im Renderer.
    integer, parameter, public :: UV_WRAP_REPEAT = 1, UV_WRAP_CLAMP = 2, UV_WRAP_MIRROR = 3, UV_WRAP_BORDER = 4
    ! Farbraum der gespeicherten Werte: Zahlen (ohne Kurve, UNORM) oder Farbe (rgb nach IEC 61966-2-1 dekodiert wie
    ! ein sRGB-Format, Alpha linear).
    integer, parameter, public :: UV_COLOR_NUMERIC = 0, UV_COLOR_SRGB = 1
    ! Mipfilter je Kartenbindung: 0 folgt dem Filter (nächster Nachbar oder linear), 1 wählt die
    ! nächste Mipstufe, 2 mischt linear zwischen zwei Stufen; unabhängig vom Filter innerhalb einer Stufe.
    integer, parameter, public :: UV_MIP_FOLLOW = 0, UV_MIP_NEAREST = 1, UV_MIP_LINEAR = 2
    ! Größte Karte des Orakels je Achse (der Arbeitsbereich der Skript-API fasst 256 × 256 Texel).
    integer, parameter, public :: MAX_UV_MAP_SIDE = 256

    type, public :: uv_sample_map
        integer :: width = 0, height = 0
        ! (Kanal, Spalte, Zeile), oberste Zeile zuerst; schon dekodiert.
        real(real64), allocatable :: texels(:, :, :)
        integer :: wrap(2) = UV_WRAP_REPEAT
        logical :: nearest = .false.
    contains
        procedure :: valid => map_valid
    end type

    ! Würfel als Daten (Programmkarte 3), je Fläche side × side Texel, schon dekodiert. Nächster Nachbar ist exakt
    ! vergleichbar; linear filtert das Orakel nur innerhalb einer Fläche (Vulkan filtert über Flächenkanten nahtlos,
    ! dort weicht es bis einen halben Texel vor der Kante ab).
    type, public :: uv_cube_texels
        integer :: side = 0
        ! (Kanal, Spalte, Zeile, Fläche 0..5), oberste Zeile jeder Fläche zuerst.
        real(real64), allocatable :: texels(:, :, :, :)
        logical :: nearest = .false.
    contains
        procedure :: valid => cube_valid
    end type

    ! Quellentabelle des Bildexports. Jede Angabe von `sample` (Platz + 4 · Schicht, 0..31) nennt den Index
    ! ihrer Quelle in sources oder 0 (nicht gebunden: die Auswertung scheitert).
    type, public :: uv_byte_source
        integer(c_int8_t), allocatable :: bytes(:, :, :)
        logical :: srgb = .false., nearest = .false.
    end type
    type, public :: uv_sample_table
        type(uv_byte_source), allocatable :: sources(:)
        integer :: of(0:31) = 0
    end type

    public :: make_uv_sample_map, uv_srgb_decode, sample_map64, sample_map32, sample_bytes32, sample_table32
    public :: make_uv_cube_texels, uv_cube_face, sample_cube64, sample_cube32
contains
    pure logical function map_valid(self) result(ok)
        class(uv_sample_map), intent(in) :: self
        ok = allocated(self%texels) .and. self%width > 0 .and. self%height > 0
    end function

    pure logical function cube_valid(self) result(ok)
        class(uv_cube_texels), intent(in) :: self
        ok = allocated(self%texels) .and. self%side > 0
    end function

    ! sRGB nach linear (IEC 61966-2-1), in Double.
    elemental real(real64) function uv_srgb_decode(c) result(x)
        real(real64), intent(in) :: c
        if (c <= 0.04045_real64) then
            x = c / 12.92_real64
        else
            x = ((c + 0.055_real64) / 1.055_real64)**2.4_real64
        end if
    end function

    ! Legt die Karte aus gespeicherten Werten 0..1 an (stored(4, Breite, Höhe), wie sie in der Datei stehen, etwa
    ! Byte/255). color_space wählt die Dekodierung, wrap je Achse den Rand, nearest den Filter. Atomar: Bei Fehler bleibt
    ! map leer und error nennt den Grund.
    subroutine make_uv_sample_map(stored, color_space, wrap, nearest, map, error)
        real(real64), intent(in) :: stored(:, :, :)
        integer, intent(in) :: color_space, wrap(2)
        logical, intent(in) :: nearest
        type(uv_sample_map), intent(out) :: map
        character(len=:), allocatable, intent(out) :: error
        error = 'Abhängigkeitskarte: vier Kanäle, je Achse 1..256 Texel.'
        if (size(stored, 1) /= 4 .or. size(stored, 2) < 1 .or. size(stored, 3) < 1) return
        if (size(stored, 2) > MAX_UV_MAP_SIDE .or. size(stored, 3) > MAX_UV_MAP_SIDE) return
        error = 'Abhängigkeitskarte: Farbraum 0 (Zahlen) oder 1 (Farbe).'
        if (color_space /= UV_COLOR_NUMERIC .and. color_space /= UV_COLOR_SRGB) return
        error = 'Abhängigkeitskarte: Rand 1 (wiederholen), 2 (Rand), 3 (spiegeln) oder 4 (transparent schwarz) je Achse.'
        if (any(wrap < UV_WRAP_REPEAT) .or. any(wrap > UV_WRAP_BORDER)) return
        error = 'Abhängigkeitskarte: Werte endlich in 0..1.'
        if (.not. all(ieee_is_finite(stored))) return
        if (any(stored < 0) .or. any(stored > 1)) return
        map%width = size(stored, 2); map%height = size(stored, 3)
        map%texels = stored
        if (color_space == UV_COLOR_SRGB) map%texels(1:3, :, :) = uv_srgb_decode(stored(1:3, :, :))
        map%wrap = wrap; map%nearest = nearest
        error = ''
    end subroutine make_uv_sample_map

    ! Ganzzahlige Texelnummer (ab 0, als Gleitkommazahl schon reduziert, damit nichts überläuft) nach dem Rand.
    pure integer function wrapped(i, n, mode) result(k)
        real(real64), intent(in) :: i
        integer, intent(in) :: n, mode
        real(real64) :: m
        select case (mode)
        case (UV_WRAP_BORDER)
            k = -1
            if (i >= 0 .and. i < n) k = int(i)
        case (UV_WRAP_CLAMP)
            k = int(min(max(i, 0.0_real64), real(n - 1, real64)))
        case (UV_WRAP_MIRROR)
            ! Vulkan: (n − 1) − spiegel((i mod 2n) − n), spiegel(a) = a für a ≥ 0, sonst −(1 + a).
            m = modulo(i, real(2 * n, real64)) - n
            if (m < 0) m = -(1 + m)
            k = n - 1 - int(m)
        case default
            k = int(modulo(i, real(n, real64)))
        end select
    end function

    ! Der negative Platz ist ein Randtexel, niemals ein Arrayindex.
    pure function map_texel(map, i, j) result(rgba)
        type(uv_sample_map), intent(in) :: map
        integer, intent(in) :: i, j
        real(real64) :: rgba(4)
        rgba = 0
        if (i < 0 .or. j < 0) return
        rgba = map%texels(:, i + 1, j + 1)
    end function map_texel

    ! Abtastung an uv in Double: nächster Nachbar oder bilinear mit Gewichten aus u · Breite − 0,5.
    function sample_map64(map, uv) result(rgba)
        type(uv_sample_map), intent(in) :: map
        real(real64), intent(in) :: uv(2)
        real(real64) :: rgba(4), x, y, fx, fy
        integer :: i0, i1, j0, j1
        rgba = 0
        if (.not. map%valid()) return
        if (map%nearest) then
            i0 = wrapped(floor_real(uv(1) * map%width), map%width, map%wrap(1))
            j0 = wrapped(floor_real(uv(2) * map%height), map%height, map%wrap(2))
            rgba = map_texel(map, i0, j0)
            return
        end if
        x = uv(1) * map%width - 0.5_real64; y = uv(2) * map%height - 0.5_real64
        fx = x - floor_real(x); fy = y - floor_real(y)
        i0 = wrapped(floor_real(x), map%width, map%wrap(1)); i1 = wrapped(floor_real(x) + 1, map%width, map%wrap(1))
        j0 = wrapped(floor_real(y), map%height, map%wrap(2)); j1 = wrapped(floor_real(y) + 1, map%height, map%wrap(2))
        rgba = ((1 - fx) * map_texel(map, i0, j0) + fx * map_texel(map, i1, j0)) * (1 - fy) &
             + ((1 - fx) * map_texel(map, i0, j1) + fx * map_texel(map, i1, j1)) * fy
    end function sample_map64

    ! Dieselbe Abtastung in Float32 Schritt für Schritt (Koordinate, Gewichte, Mischung je Stufe gerundet). Die
    ! Grafikkarte rechnet die Gewichte linearer Filter in Festkomma (meist 8 Bit): Nur der nächste Nachbar ist exakt
    ! vergleichbar. Die Koordinaten und die Mischung teilt sie mit sample_bytes32.
    function sample_map32(map, uv) result(rgba)
        type(uv_sample_map), intent(in) :: map
        real(real64), intent(in) :: uv(2)
        real(real64) :: rgba(4)
        real(c_float) :: fx, fy
        integer :: i0, i1, j0, j1
        rgba = 0
        if (.not. map%valid()) return
        call texel_places32(real(uv, c_float), map%width, map%height, map%wrap, map%nearest, i0, i1, j0, j1, fx, fy)
        if (map%nearest) then
            rgba = real(real(map_texel(map, i0, j0), c_float), real64)
            return
        end if
        rgba = mix32(map_texel(map, i0, j0), map_texel(map, i1, j0), map_texel(map, i0, j1), map_texel(map, i1, j1), &
                     fx, fy)
    end function sample_map32

    ! Plätze und Gewichte einer Abtastung in Float32: beim nächsten Nachbarn floor(u · Breite), sonst die vier
    ! Nachbarn um u · Breite − 0,5 nach dem Rand (negativ: Randtexel).
    subroutine texel_places32(u32, width, height, wrap, nearest, i0, i1, j0, j1, fx, fy)
        real(c_float), intent(in) :: u32(2)
        integer, intent(in) :: width, height, wrap(2)
        logical, intent(in) :: nearest
        integer, intent(out) :: i0, i1, j0, j1
        real(c_float), intent(out) :: fx, fy
        real(c_float), volatile :: x, y
        if (nearest) then
            x = u32(1) * real(width, c_float); y = u32(2) * real(height, c_float)
            i0 = wrapped(floor_real(real(x, real64)), width, wrap(1))
            j0 = wrapped(floor_real(real(y, real64)), height, wrap(2))
            i1 = i0; j1 = j0; fx = 0; fy = 0
            return
        end if
        x = u32(1) * real(width, c_float); x = x - 0.5_c_float
        y = u32(2) * real(height, c_float); y = y - 0.5_c_float
        fx = x - real(floor_real(real(x, real64)), c_float); fy = y - real(floor_real(real(y, real64)), c_float)
        i0 = wrapped(floor_real(real(x, real64)), width, wrap(1))
        i1 = wrapped(floor_real(real(x, real64)) + 1, width, wrap(1))
        j0 = wrapped(floor_real(real(y, real64)), height, wrap(2))
        j1 = wrapped(floor_real(real(y, real64)) + 1, height, wrap(2))
    end subroutine texel_places32

    ! Bilineare Mischung der vier dekodierten Nachbarn in Float32, jede Stufe einzeln gerundet.
    function mix32(t00, t10, t01, t11, fx, fy) result(rgba)
        real(real64), intent(in) :: t00(4), t10(4), t01(4), t11(4)
        real(c_float), intent(in) :: fx, fy
        real(real64) :: rgba(4)
        real(c_float), volatile :: t(4), lower(4), upper(4)
        integer :: k
        do k = 1, 4
            lower(k) = (1 - fx) * real(t00(k), c_float)
            t(k) = fx * real(t10(k), c_float)
            lower(k) = lower(k) + t(k)
            upper(k) = (1 - fx) * real(t01(k), c_float)
            t(k) = fx * real(t11(k), c_float)
            upper(k) = upper(k) + t(k)
            lower(k) = lower(k) * (1 - fy)
            t(k) = upper(k) * fy
            t(k) = lower(k) + t(k)
        end do
        rgba = real(t, real64)
    end function mix32

    ! Gespeicherte RGBA8-Bytes eines gebundenen Bildes (Spalte, Zeile, oberste Zeile zuerst), bis 2048 je Achse,
    ! wie die Grafikkarte die Basisstufe liest: Farbe (srgb) dekodiert je Nachbar vor dem Mischen, sonst linear
    ! Byte/255. Wiederholen auf beiden Achsen, Filter linear oder nächster Nachbar.
    pure function byte_texel(source, i, j) result(rgba)
        type(uv_byte_source), intent(in) :: source
        integer, intent(in) :: i, j
        real(real64) :: rgba(4)
        integer :: k
        rgba = 0
        if (i < 0 .or. j < 0) return
        do k = 1, 4
            rgba(k) = real(iand(int(source%bytes(k, i + 1, j + 1)), 255), real64) / 255.0_real64
        end do
        if (source%srgb) rgba(1:3) = uv_srgb_decode(rgba(1:3))
    end function byte_texel

    function sample_bytes32(source, uv) result(rgba)
        type(uv_byte_source), intent(in) :: source
        real(real64), intent(in) :: uv(2)
        real(real64) :: rgba(4)
        real(c_float) :: fx, fy
        integer :: i0, i1, j0, j1, w, h
        rgba = 0
        w = size(source%bytes, 2); h = size(source%bytes, 3)
        call texel_places32(real(uv, c_float), w, h, [UV_WRAP_REPEAT, UV_WRAP_REPEAT], source%nearest, &
                            i0, i1, j0, j1, fx, fy)
        if (source%nearest) then
            rgba = real(real(byte_texel(source, i0, j0), c_float), real64)
            return
        end if
        rgba = mix32(byte_texel(source, i0, j0), byte_texel(source, i1, j0), byte_texel(source, i0, j1), &
                     byte_texel(source, i1, j1), fx, fy)
    end function sample_bytes32

    ! Die Quelle der Angabe p von `sample` (Platz + 4 · Schicht): ok falsch, wenn keine gebunden ist.
    subroutine sample_table32(table, p, uv, rgba, ok)
        type(uv_sample_table), intent(in) :: table
        integer, intent(in) :: p
        real(real64), intent(in) :: uv(2)
        real(real64), intent(out) :: rgba(4)
        logical, intent(out) :: ok
        integer :: k
        rgba = 0
        ok = .false.
        if (p < 0 .or. p > ubound(table%of, 1)) return
        k = table%of(p)
        if (k < 1) return
        if (.not. allocated(table%sources)) return
        if (k > size(table%sources)) return
        if (.not. allocated(table%sources(k)%bytes)) return
        rgba = sample_bytes32(table%sources(k), uv)
        ok = .true.
    end subroutine sample_table32

    ! Würfel aus den gespeicherten Werten 0..1 eines Bilds mit sechs Flächen untereinander (stored(4, Seite,
    ! 6 · Seite), oberste Zeile zuerst, Folge +X −X +Y −Y +Z −Z), wie die Engine Programmkarte 3 lädt. Atomar.
    subroutine make_uv_cube_texels(stored, color_space, nearest, cube, error)
        real(real64), intent(in) :: stored(:, :, :)
        integer, intent(in) :: color_space
        logical, intent(in) :: nearest
        type(uv_cube_texels), intent(out) :: cube
        character(len=:), allocatable, intent(out) :: error
        integer :: side, face
        error = 'Würfel: vier Kanäle, Höhe sechsmal die Breite, Seite 1..256.'
        side = size(stored, 2)
        if (size(stored, 1) /= 4 .or. side < 1 .or. side > MAX_UV_MAP_SIDE .or. size(stored, 3) /= 6 * side) return
        error = 'Würfel: Farbraum 0 (Zahlen) oder 1 (Farbe).'
        if (color_space /= UV_COLOR_NUMERIC .and. color_space /= UV_COLOR_SRGB) return
        error = 'Würfel: Werte endlich (Farbe in 0..1).'
        if (.not. all(ieee_is_finite(stored))) return
        ! Zahlen (auch RGBA16F) sind unbegrenzt, Farbe bleibt der RGBA8-Bereich 0..1.
        if (color_space == UV_COLOR_SRGB) then
            if (any(stored < 0) .or. any(stored > 1)) return
        end if
        allocate (cube%texels(4, side, side, 0:5))
        do face = 0, 5
            cube%texels(:, :, :, face) = stored(:, :, face * side + 1:(face + 1) * side)
        end do
        if (color_space == UV_COLOR_SRGB) cube%texels(1:3, :, :, :) = uv_srgb_decode(cube%texels(1:3, :, :, :))
        cube%side = side; cube%nearest = nearest
        error = ''
    end subroutine make_uv_cube_texels

    ! Fläche (0..5: +X −X +Y −Y +Z −Z) und Flächenkoordinaten s, t (0..1, t nach unten im Bild der Fläche) der Richtung
    ! d (nicht null) nach der Tabelle von Vulkan („Cube Map Face Selection“): Hauptachse ist die Komponente mit dem
    ! größten Betrag (bei Gleichstand x vor y vor z; Vulkan legt den Gleichstand nicht fest), dann
    ! +X: (−z, −y), −X: (z, −y), +Y: (x, z), −Y: (x, −z), +Z: (x, −y), −Z: (−x, −y) als (sc, tc) und
    ! s = (sc / |Hauptachse| + 1) / 2, t = (tc / |Hauptachse| + 1) / 2.
    pure subroutine uv_cube_face(d, face, s, t)
        real(real64), intent(in) :: d(3)
        integer, intent(out) :: face
        real(real64), intent(out) :: s, t
        real(real64) :: sc, tc, ma
        call cube_axes(d, face, sc, tc, ma)
        s = 0.5_real64 * (sc / ma + 1); t = 0.5_real64 * (tc / ma + 1)
    end subroutine uv_cube_face

    ! Fläche, sc, tc und |Hauptachse| nach der Tabelle oben (alles Komponenten von d, ohne Rechnung).
    pure subroutine cube_axes(d, face, sc, tc, ma)
        real(real64), intent(in) :: d(3)
        integer, intent(out) :: face
        real(real64), intent(out) :: sc, tc, ma
        if (abs(d(1)) >= abs(d(2)) .and. abs(d(1)) >= abs(d(3))) then
            ma = abs(d(1))
            if (d(1) >= 0) then
                face = 0; sc = -d(3); tc = -d(2)
            else
                face = 1; sc = d(3); tc = -d(2)
            end if
        else if (abs(d(2)) >= abs(d(3))) then
            ma = abs(d(2))
            if (d(2) >= 0) then
                face = 2; sc = d(1); tc = d(3)
            else
                face = 3; sc = d(1); tc = -d(3)
            end if
        else
            ma = abs(d(3))
            if (d(3) >= 0) then
                face = 4; sc = d(1); tc = -d(2)
            else
                face = 5; sc = -d(1); tc = -d(2)
            end if
        end if
    end subroutine cube_axes

    ! Abtastung des Würfels in Richtung d (endlich, nicht null) in Double: nächster Nachbar an floor(s · Seite) oder
    ! bilinear in der Fläche um s · Seite − 0,5, am Flächenrand begrenzt.
    function sample_cube64(cube, d) result(rgba)
        type(uv_cube_texels), intent(in) :: cube
        real(real64), intent(in) :: d(3)
        real(real64) :: rgba(4)
        real(real64) :: s, t
        integer :: face
        rgba = 0
        if (.not. cube%valid()) return
        call uv_cube_face(d, face, s, t)
        rgba = face_texel(cube, face, s * cube%side, t * cube%side)
    end function sample_cube64

    ! Dieselbe Abtastung mit der Flächenrechnung in Float32 (Richtung einmal gerundet, dann sc / |Hauptachse|, + 1,
    ! · 0,5, · Seite je Schritt gerundet): Nur der nächste Nachbar ist mit der Grafikkarte exakt vergleichbar (abseits
    ! der Texelgrenzen; wie genau die Karte teilt, legt Vulkan nicht fest).
    function sample_cube32(cube, d) result(rgba)
        type(uv_cube_texels), intent(in) :: cube
        real(real64), intent(in) :: d(3)
        real(real64) :: rgba(4), sc, tc, ma
        real(c_float), volatile :: s, t
        integer :: face
        rgba = 0
        if (.not. cube%valid()) return
        call cube_axes(real(real(d, c_float), real64), face, sc, tc, ma)
        s = real(sc, c_float) / real(ma, c_float); s = s + 1.0_c_float; s = s * 0.5_c_float
        s = s * real(cube%side, c_float)
        t = real(tc, c_float) / real(ma, c_float); t = t + 1.0_c_float; t = t * 0.5_c_float
        t = t * real(cube%side, c_float)
        rgba = real(real(face_texel(cube, face, real(s, real64), real(t, real64)), c_float), real64)
    end function sample_cube32

    ! Texel der Fläche an (x, y) in Texeln der Fläche (0 .. Seite): nächster Nachbar oder bilinear, begrenzt.
    pure function face_texel(cube, face, x, y) result(rgba)
        type(uv_cube_texels), intent(in) :: cube
        integer, intent(in) :: face
        real(real64), intent(in) :: x, y
        real(real64) :: rgba(4), fx, fy, xs, ys
        integer :: i0, i1, j0, j1, n
        n = cube%side
        if (cube%nearest) then
            i0 = min(max(int(floor_real(x)), 0), n - 1); j0 = min(max(int(floor_real(y)), 0), n - 1)
            rgba = cube%texels(:, i0 + 1, j0 + 1, face)
            return
        end if
        xs = x - 0.5_real64; ys = y - 0.5_real64
        fx = xs - floor_real(xs); fy = ys - floor_real(ys)
        i0 = min(max(int(floor_real(xs)), 0), n - 1); i1 = min(max(int(floor_real(xs)) + 1, 0), n - 1)
        j0 = min(max(int(floor_real(ys)), 0), n - 1); j1 = min(max(int(floor_real(ys)) + 1, 0), n - 1)
        rgba = ((1 - fx) * cube%texels(:, i0 + 1, j0 + 1, face) + fx * cube%texels(:, i1 + 1, j0 + 1, face)) * (1 - fy) &
             + ((1 - fx) * cube%texels(:, i0 + 1, j1 + 1, face) + fx * cube%texels(:, i1 + 1, j1 + 1, face)) * fy
    end function face_texel

    ! floor ohne Umweg über eine Ganzzahl.
    elemental real(real64) function floor_real(x) result(y)
        real(real64), intent(in) :: x
        y = aint(x)
        if (y > x) y = y - 1
    end function
end module uv_program_maps
