! Vorberechnetes indirektes Licht an einem Gitter von Messpunkten (light_bake): je Punkt das Licht aus
! sechs Richtungen entlang der Achsen. Die Datei wird in eine Textur mit drei Dimensionen geladen, in der die sechs
! Richtungen als Blöcke nebeneinander liegen; der Szenen-Shader liest daraus für jeden Bildpunkt das Licht, das
! seine Fläche aus ihrer Halbkugel erreicht.
! Fassung FPRB4: Das Kennzeichen hinter dem Gitterkopf meldet das optionale Tiefenfeld
! (probe_depth.f90, als Byte relativ zur Grenze) und das Kennzeichen „steckt“. In die Textur kommt nur das Feld und nur
! auf ausdrückliche Angabe (show_field): je Messpunkt eine Kachel mit Rand (Atlas) in einer eigenen Textur R16G16F;
! Mittel und Wurzel des Quadratmittels, „steckt“ als Vorzeichen des Mittels. Das Licht behält seine Textur und die
! bisherigen Texel. Die Kacheln liegen nach laufender Nummer i = x + nx·(y + ny·z) in Zeilen bis zur Breite
! FIELD_ATLAS_SIDE und über Schichten: Jedes Gitter bis zur Speichergrenze FIELD_ATLAS_LIMIT passt damit, gleich wie
! viele Messpunkte eine Achse hat. Das Feld ist ein Ring: Platz = Weltindex modulo der Maße, der Shader bekommt
! den Versatz über den Uniform-Block lighting (probe_ring); ein Rücken kopiert nichts und lädt nur die neuen Kacheln.
module light_probes
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int8_t, c_int16_t, &
                                           c_int32_t, c_int64_t, c_null_ptr, c_ptr
    use :: files, only: read_binary_file
    use :: scratch_files, only: scratch_claim, scratch_discard, scratch_finish
    use :: probe_depth, only: DEPTH_REACH_CELLS, DEPTH_SIDE, DEPTH_TEXELS, DEPTH_VALUES, depth_reach
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    public :: probe_grid, to_half, write_probes, field_tile, probe_points_fit, MAX_PROBE_POINTS
    public :: field_tile_index, field_tile_slot, field_tile_origin, field_atlas_shape, field_atlas_bytes, &
              probe_field_fits, field_problem, depth_mean_byte, depth_spread_byte, depth_mean_value, depth_spread_value, &
              field_tile_place, FIELD_ATLAS_SIDE, FIELD_SIDE, FIELD_ATLAS_LIMIT, FIELD_MAX_POINTS
    public :: ring_slot, field_run, pack_dirty_tiles

    integer, parameter :: DIRECTIONS = 6
    ! Gesamtdeckel aller Messpunkte eines Gitters, vor jeder Belegung geprüft: 1001 × 1001 × 1001 wären 1,0 Milliarden
    ! Punkte und 72 GB. 1.048.576 Punkte kosten hier rund 200 MB; das größte bestehende Gitter bleibt darunter.
    integer, parameter :: MAX_PROBE_POINTS = 1048576
    character(len=*), parameter :: MAGIC = "FPRB4" // achar(10)
    integer, parameter :: HEADER_BYTES = len(MAGIC) + 3 * 4 + 6 * 4
    ! Ein Flagswort hinter den Gitterdaten, dann Licht. Bit 0 kündigt Seite, Grenze und Tiefenblock an.
    integer, parameter :: LIGHT_HEADER = HEADER_BYTES + 4
    ! Atlas: je Messpunkt eine Kachel FIELD_SIDE × FIELD_SIDE (16 × 16 und ein Texel Rand aus der Naht) in
    ! einer eigenen Textur R16G16F. Die Kacheln liegen nach laufender Nummer in Zeilen der Breite FIELD_ATLAS_SIDE und
    ! über Schichten; die Kachelseite ist DEPTH_SIDE + 2. Die Schranke je Texturachse (2048) ist die der Karte.
    integer, parameter :: FIELD_SIDE = DEPTH_SIDE + 2
    integer, parameter :: FIELD_ATLAS_SIDE = 2048
    integer, parameter :: FIELD_ATLAS_COLUMNS = FIELD_ATLAS_SIDE / FIELD_SIDE
    integer, parameter :: FIELD_ATLAS_ROWS = FIELD_ATLAS_SIDE / FIELD_SIDE
    integer, parameter :: FIELD_ATLAS_PER_LAYER = FIELD_ATLAS_COLUMNS * FIELD_ATLAS_ROWS
    ! Speichergrenze des Atlas, gemessen an dem, was die Textur wirklich belegt (Breite mal Höhe mal Schichten mal vier
    ! Byte je Texel; field_atlas_bytes). Ein Gitter darüber ist ein Fehler beim Anlegen, keine stille Umschaltung auf
    ! weniger Sichtbarkeit. Eine volle Schicht kostet FIELD_ATLAS_COLUMNS · FIELD_ATLAS_ROWS Messpunkte; in die Grenze
    ! passen sieben, also 89.383 Messpunkte.
    integer(c_int64_t), parameter :: FIELD_ATLAS_LIMIT = 128000000_c_int64_t
    integer(c_int64_t), parameter :: FIELD_ATLAS_BYTES_PER_PROBE = 2_c_int64_t * 2_c_int64_t * FIELD_SIDE * FIELD_SIDE
    integer(c_int64_t), parameter :: FIELD_ATLAS_LAYER_BYTES = &
        int(FIELD_ATLAS_COLUMNS, c_int64_t) * FIELD_ATLAS_ROWS * FIELD_ATLAS_BYTES_PER_PROBE
    integer(c_int64_t), parameter :: FIELD_MAX_POINTS = int(FIELD_ATLAS_COLUMNS, c_int64_t) * FIELD_ATLAS_ROWS * &
        (FIELD_ATLAS_LIMIT / FIELD_ATLAS_LAYER_BYTES)
    ! Byte je Wert in Hauptspeicher und Datei; 255 entspricht der Grenze des Abstands.
    integer, parameter :: DEPTH_BYTE_MAX = 255

    type :: probe_grid
        type(c_ptr) :: device = c_null_ptr
        ! Die geladene Textur oder, ohne Messpunkte, eine winzige Ersatztextur: Der Shader braucht immer eine.
        type(c_ptr) :: texture = c_null_ptr
        type(c_ptr) :: fallback = c_null_ptr
        type(c_ptr) :: sampler = c_null_ptr
        logical :: loaded = .false.
        integer :: counts(3) = 1                       ! Messpunkte entlang x, y, z
        real(c_float) :: origin(3) = 0.0_c_float       ! Ort des ersten Messpunkts
        real(c_float) :: spacing(3) = 1.0_c_float      ! Abstand je Achse
        ! Das Licht aller Messpunkte im Hauptspeicher (Farbe, Richtung +x -x +y -y +z -z, Gitter x, y, z), für das
        ! Neu-Beleuchten zur Laufzeit, und dasselbe so, wie es in der Textur steht.
        real(c_float), allocatable :: values(:, :, :, :, :)
        ! Was die Grafikkarte zeigt: gleitet auf values zu, damit neu Gerechnetes nicht springt.
        real(c_float), allocatable :: shown(:, :, :, :, :)
        integer(c_int16_t), allocatable :: pixels(:, :, :, :)
        ! Tiefenfeld (zwei Werte je Texel als Byte relativ zur Grenze, Texel, x, y, z) und „steckt“; nicht angelegt, wenn es
        ! keines gibt. depth_baked: aus der Datei, es gilt und wird nicht nachgerechnet. depth_pending: noch zu rechnen
        ! (Laufzeit), depth_left: wie viele davon.
        ! Ring: Der Platz im Feld ist der Weltindex modulo der Maße, nicht der Platz im Fenster. Beim Rücken
        ! bleibt jede Zelle an ihrem Platz; neu eintretende Zellen bekommen den Platz, den die ausgetretenen hatten.
        ! ring_offset ist der Platz von Fensterindex 1 je Achse (0 bis counts - 1), depth_whole merkt an, dass das Feld
        ! als Ganzes ansteht (erstes Feld beim Laden und nach einem Sprung).
        integer(c_int8_t), allocatable :: depth(:, :, :, :, :)
        logical, allocatable :: stuck(:, :, :), depth_pending(:, :, :)
        ! Nur während der laufenden Sichtbarkeit auf einem Dateigitter liegt das Original beiseite.
        integer(c_int8_t), allocatable :: baked_depth(:, :, :, :, :)
        logical, allocatable :: baked_stuck(:, :, :)
        real(c_float) :: baked_limit
        integer :: ring_offset(3) = 0
        logical :: depth_whole = .false.
        real(c_float) :: depth_limit = 0.0_c_float
        logical :: depth_baked = .false.
        integer :: depth_left = 0
        ! Wie oft start_depth das Feld abgelehnt hat. Die Meldung kommt nur beim ersten Mal (Zählerstand 1); ohne den
        ! Merker stünde sie in jedem Bild.
        integer :: depth_refusals = 0
        ! Atlas: field_wanted ist die Angabe des Skripts, field_shown sagt, ob es die eigene Textur gerade gibt; was sich
        ! danach am Feld ändert, steht in field_dirty und kommt mit settle_field in die Textur.
        character(len=:), allocatable :: plain_source
        logical :: plain_notified = .false.
        logical :: field_wanted = .false.
        logical :: field_shown = .false.
        logical, allocatable :: field_dirty(:, :, :)
        ! Die eigene Atlastextur oder, ohne Atlas, eine winzige Ersatztextur gleicher Art: Die Fassungen mit Feld binden
        ! sie immer (auch der Rückfall im Reflexionsweg, wenn gerade kein Feld gezeigt wird).
        type(c_ptr) :: field_texture = c_null_ptr
        type(c_ptr) :: field_fallback = c_null_ptr
    contains
        procedure :: init
        procedure :: load
        procedure :: create
        procedure :: flush
        procedure :: move_origin
        procedure :: shift
        procedure :: use_runtime_depth, restore_baked_depth
        procedure :: start_depth
        procedure :: store_depth
        procedure :: touch_depth
        procedure :: field_change_due
        procedure :: settle_field
        procedure :: mark_field
        procedure :: unload
        procedure :: destroy
    end type probe_grid

    ! Ein Lauf der Übergabe an den Atlas: aufeinanderfolgende x eines Fensters, deren Kacheln
    ! in derselben Atlaszeile liegen; sie gehen als ein Rechteck hoch. first ist der Platz des ersten Messpunkts im
    ! Fenster (x, y, z), first_entry seine laufende Nummer im Übergabepuffer (ab 1), tiles seine Länge.
    type :: field_run
        integer :: first(3) = 0
        integer :: first_entry = 0
        integer :: tiles = 0
        integer :: at(3) = 0
    end type field_run

contains

    ! Platz eines Fensterindex im Ring des Tiefenfelds: Der Platz ist der Weltindex modulo der Maße. at ist
    ! ein Fensterindex (ab 1), das Ergebnis ebenso.
    pure function ring_slot(grid, at) result(slot)
        class(probe_grid), intent(in) :: grid
        integer, intent(in) :: at(3)
        integer :: slot(3)

        slot = ring_place(at, grid%ring_offset, grid%counts)
    end function ring_slot

    ! Dieselbe Abbildung aus Zahlen, für Stellen ohne Gitter (write_probes schreibt ein Feld in Fensterordnung). Sie
    ! muss mit probe_field.glsl übereinstimmen: (Fensterindex + Versatz) % Maße, Versatz und Index nicht negativ.
    pure function ring_place(at, offset, counts) result(slot)
        integer, intent(in) :: at(3), offset(3), counts(3)
        integer :: slot(3)

        slot(1) = modulo(at(1) - 1 + offset(1), counts(1)) + 1
        slot(2) = modulo(at(2) - 1 + offset(2), counts(2)) + 1
        slot(3) = modulo(at(3) - 1 + offset(3), counts(3)) + 1
    end function ring_place

    ! Ob ein Gitter dieser Maße belegt werden darf: jede Achse 1 bis 4096 und zusammen höchstens MAX_PROBE_POINTS.
    ! Rein rechnend, damit eine Prüfung den Riesenfall beurteilen kann, ohne ihn anzulegen.
    pure function probe_points_fit(counts) result(ok)
        integer, intent(in) :: counts(3)
        logical :: ok

        ok = all(counts >= 1) .and. all(counts <= 4096) &
             .and. product(int(counts, c_int64_t)) <= int(MAX_PROBE_POINTS, c_int64_t)
    end function probe_points_fit

    ! Ob der Atlas des Tiefenfelds ein Gitter dieser Größe trägt: die Bytes, die seine Textur wirklich belegt
    ! (field_atlas_bytes, beschnitten auf die nötige Breite und Höhe), höchstens FIELD_ATLAS_LIMIT. Rein rechnend, wie
    ! probe_points_fit.
    pure function probe_field_fits(counts) result(ok)
        integer, intent(in) :: counts(3)
        logical :: ok

        ok = field_atlas_bytes(counts) <= FIELD_ATLAS_LIMIT
    end function probe_field_fits

    ! Die Meldung zu einem Gitter über der Grenze (leer, wenn es passt): ein Fehler beim Anlegen mit Text
    ! statt einer stillen Umschaltung auf weniger Sichtbarkeit. Kein pure: Sie schreibt in eine Zeichenkette.
    function field_problem(counts) result(message)
        integer, intent(in) :: counts(3)
        character(len=:), allocatable :: message

        integer(c_int64_t) :: megabytes
        character(len=64) :: points_text, mega_text

        if (probe_field_fits(counts)) then
            message = ""
            return
        end if
        megabytes = field_atlas_bytes(counts) / 1000000_c_int64_t
        write (points_text, '(i0)') product(int(counts, c_int64_t))
        write (mega_text, '(i0)') megabytes
        message = "Gitter zu groß für die Sichtbarkeit (" // trim(points_text) // " Messpunkte, Atlas " // &
                  trim(mega_text) // " MB über 128 MB): Abstand vergrößern oder light-window"
    end function field_problem

    ! Laufende Nummer einer Kachel im Atlas: x am schnellsten, dann y, dann z (je ab 1 übergeben).
    pure function field_tile_index(counts, x, y, z) result(number)
        integer, intent(in) :: counts(3), x, y, z
        integer :: number

        number = (x - 1) + counts(1) * ((y - 1) + counts(2) * (z - 1))
    end function field_tile_index

    ! Wohin eine laufende Nummer im Atlas fällt: Spalte, Zeile und Schicht (je ab 0); Umbruch an FIELD_ATLAS_COLUMNS,
    ! darunter die nächste Zeile, nach FIELD_ATLAS_ROWS Zeilen die nächste Schicht.
    pure function field_tile_slot(number) result(slot)
        integer, intent(in) :: number
        integer :: slot(3)

        slot(1) = modulo(number, FIELD_ATLAS_COLUMNS)
        slot(2) = modulo(number / FIELD_ATLAS_COLUMNS, FIELD_ATLAS_ROWS)
        slot(3) = number / FIELD_ATLAS_PER_LAYER
    end function field_tile_slot

    ! Die linke untere Ecke der Kachel eines Messpunkts im Atlas: Spalte und Zeile in Texeln, die Schicht als sie selbst
    ! (jede Schicht ist eine eigene Texelebene).
    pure function field_tile_origin(counts, x, y, z) result(at)
        integer, intent(in) :: counts(3), x, y, z
        integer :: at(3)

        integer :: slot(3)

        slot = field_tile_slot(field_tile_index(counts, x, y, z))
        at(1) = slot(1) * FIELD_SIDE
        at(2) = slot(2) * FIELD_SIDE
        at(3) = slot(3)
    end function field_tile_origin

    ! Maße der Atlastextur für ein Gitter: Breite, Höhe, Schichten. Breite und Höhe nur so weit, wie das Gitter Kacheln
    ! braucht: eine Schicht ist min(Messpunkte, Spalten) Kacheln breit und so viele Zeilen hoch, wie ihre laufenden
    ! Nummern brauchen; bei mehreren Schichten sind die früheren voll, also 2034 × 2034. Der Shader adressiert über
    ! FIELD_ATLAS_SIDE (Spalten und Zeilen), nicht über die Texturmaße; volle Auffüllung kostete kleine Gitter 16,8 MB
    ! statt 0,13 MB.
    pure function field_atlas_shape(counts) result(extent)
        integer, intent(in) :: counts(3)
        integer :: extent(3)

        integer(c_int64_t) :: total, layers

        total = max(1_c_int64_t, product(int(counts, c_int64_t)))
        layers = max(1_c_int64_t, (total + FIELD_ATLAS_PER_LAYER - 1) / FIELD_ATLAS_PER_LAYER)
        extent(3) = int(layers)
        if (layers > 1) then
            extent(1) = FIELD_ATLAS_COLUMNS * FIELD_SIDE
            extent(2) = FIELD_ATLAS_ROWS * FIELD_SIDE
        else
            extent(1) = int(min(total, int(FIELD_ATLAS_COLUMNS, c_int64_t))) * FIELD_SIDE
            extent(2) = int((total + FIELD_ATLAS_COLUMNS - 1) / FIELD_ATLAS_COLUMNS) * FIELD_SIDE
        end if
    end function field_atlas_shape

    ! Was die Atlastextur wirklich belegt (Breite mal Höhe mal Schichten mal vier Byte je Texel): Die Grenze gilt für diese Zahl,
    ! nicht Byte je Messpunkt mal Messpunkte, denn die Auffüllung der letzten Schicht zählt mit.
    pure function field_atlas_bytes(counts) result(bytes)
        integer, intent(in) :: counts(3)
        integer(c_int64_t) :: bytes

        integer :: extent(3)

        extent = field_atlas_shape(counts)
        bytes = 4_c_int64_t * extent(1) * extent(2) * extent(3)
    end function field_atlas_bytes

    ! Das Mittel eines Werts des Tiefenfelds als Byte relativ zur Grenze (0 bis 255).
    pure elemental function depth_mean_byte(value, limit) result(byte)
        real(c_float), intent(in) :: value, limit
        integer(c_int8_t) :: byte

        byte = byte_of(nint(share_of(value, limit) * real(DEPTH_BYTE_MAX, c_float)))
    end function depth_mean_byte

    ! Das Mittel des Quadrats als Byte: Gespeichert wird die Wurzel, relativ zur Grenze, der Shader quadriert wieder. So
    ! sättigt die Ablage nicht schon beim Quadrat der Grenze.
    pure elemental function depth_spread_byte(value, limit) result(byte)
        real(c_float), intent(in) :: value, limit
        integer(c_int8_t) :: byte

        byte = byte_of(nint(share_of(sqrt(max(value, 0.0_c_float)), limit) * real(DEPTH_BYTE_MAX, c_float)))
    end function depth_spread_byte

    pure elemental function share_of(value, limit) result(share)
        real(c_float), intent(in) :: value, limit
        real(c_float) :: share

        if (limit > 0.0_c_float) then
            share = value / limit
        else
            share = 1.0_c_float
        end if
        share = min(max(share, 0.0_c_float), 1.0_c_float)
    end function share_of

    ! Ein Byte 0 bis 255 als c_int8_t. Werte über 127 liegen außerhalb des Wertebereichs von c_int8_t; die Umwandlung
    ! allein gilt als Überlauf (gfortran wickelt zur Laufzeit um, zugesichert ist das nicht). Darum erst in den Bereich
    ! 0 bis 255 begrenzen und dann 256 abziehen, wo das Bitmuster über 127 liegt (wie in signed_half und to_half).
    ! Gelesen wird es über iand als 0 bis 255.
    pure elemental function byte_of(value) result(byte)
        integer, intent(in) :: value
        integer(c_int8_t) :: byte

        integer :: bits

        bits = min(max(value, 0), DEPTH_BYTE_MAX)
        byte = int(bits - merge(256, 0, bits > 127), c_int8_t)
    end function byte_of

    ! Aus dem Byte zurück das Mittel; iand liest auch das Bitmuster eines negativen c_int8_t als 0 bis 255.
    pure elemental function depth_mean_value(byte, limit) result(value)
        integer(c_int8_t), intent(in) :: byte
        real(c_float), intent(in) :: limit
        real(c_float) :: value

        value = byte_share(byte) * limit
    end function depth_mean_value

    ! Aus dem Byte die Wurzel des Mittels des Quadrats.
    pure elemental function depth_spread_value(byte, limit) result(value)
        integer(c_int8_t), intent(in) :: byte
        real(c_float), intent(in) :: limit
        real(c_float) :: value

        value = byte_share(byte) * limit
    end function depth_spread_value

    pure elemental function byte_share(byte) result(share)
        integer(c_int8_t), intent(in) :: byte
        real(c_float) :: share

        share = real(iand(int(byte, c_int32_t), DEPTH_BYTE_MAX), c_float) / real(DEPTH_BYTE_MAX, c_float)
    end function byte_share

    function init(self, device) result(ok)
        class(probe_grid), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical :: ok

        type(sdl_gpu_sampler_create_info) :: info
        integer(c_int16_t) :: nothing(4, DIRECTIONS, 1, 1)
        integer(c_int16_t) :: no_field(2, 1, 1, 1)

        self%device = device
        ! Ohne Gerät (--headless) führt das Gitter seine Werte wie sonst, nur ohne Textur.
        ok = .true.
        if (.not. c_associated(device)) return
        info%min_filter = SDL_GPU_FILTER_LINEAR
        info%mag_filter = SDL_GPU_FILTER_LINEAR
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        self%sampler = sdl_create_gpu_sampler(device, info)
        nothing = 0_c_int16_t
        self%fallback = upload(device, nothing)
        self%texture = self%fallback
        no_field = 0_c_int16_t
        self%field_fallback = upload_field(device, no_field)
        self%field_texture = self%field_fallback
        ok = c_associated(self%sampler) .and. c_associated(self%fallback) .and. c_associated(self%field_fallback)
        if (.not. ok) print '(2a)', "Messpunkte: ", sdl_get_error()
    end function init

    ! Lädt die Datei path; danach gelten ihre Messpunkte. Bei Fehlern bleibt es beim vorigen Stand, und error nennt
    ! die Ursache (leer bei Erfolg).
    subroutine load(self, path, error)
        class(probe_grid), intent(inout) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        integer(c_int8_t), allocatable :: bytes(:)
        real(c_float), allocatable :: values(:), light(:, :, :, :, :)
        integer(c_int32_t) :: counts(3)
        real(c_float) :: placement(6)
        integer(c_int8_t), allocatable :: depth(:, :, :, :, :)
        logical, allocatable :: stuck(:, :, :)
        real(c_float) :: limit
        integer :: direction, x, y, z, first
        character(len=len(MAGIC)) :: signature

        error = ""
        if (.not. read_binary_file(path, bytes, max(LIGHT_HEADER + 72_c_int64_t * MAX_PROBE_POINTS, &
                                                  LIGHT_HEADER + 8 + 585_c_int64_t * FIELD_MAX_POINTS))) then
            error = "Datei nicht lesbar"
            return
        end if
        if (size(bytes) < len(MAGIC)) then
            error = "Datei zu kurz"
            return
        end if
        signature = transfer(bytes(:len(MAGIC)), signature)
        if (signature /= MAGIC) then
            select case (signature)
            case ("FPRB1" // achar(10), "FPRB2" // achar(10), "FPRB3" // achar(10))
                error = "Alte Messpunktdatei (" // signature(:5) // "): neu backen mit dem Werkzeug, das die Datei " // &
                    "erzeugt hat"
            case default
                error = "keine Datei mit Messpunkten (Kennung fehlt)"
            end select
            return
        end if
        call read_probe_file(bytes, counts, placement, values, depth, stuck, limit, error)
        if (len(error) > 0) return
        ! Die Datei ordnet je Richtung nach z, y, x; im Speicher steht die Richtung vorn.
        allocate (light(3, DIRECTIONS, counts(1), counts(2), counts(3)))
        do direction = 0, DIRECTIONS - 1
            do z = 1, counts(3)
                do y = 1, counts(2)
                    do x = 1, counts(1)
                        first = 3 * (((direction * counts(3) + z - 1) * counts(2) + y - 1) * counts(1) + x - 1)
                        light(:, direction + 1, x, y, z) = values(first + 1:first + 3)
                    end do
                end do
            end do
        end do
        call adopt(self, light, placement(1:3), placement(4:6), error)
        if (len(error) /= 0) return
        if (allocated(depth)) then
            call move_alloc(depth, self%depth)
            call move_alloc(stuck, self%stuck)
            self%depth_limit = limit
            self%depth_baked = .true.
            ! Ein Feld aus der Datei steht an den Plätzen, an denen es geschrieben wurde: kein Ringversatz.
            self%ring_offset = 0
            self%depth_whole = .false.
        else
            self%plain_source = path
        end if
    end subroutine load

    ! Prüft den vollständigen Satz, bevor die Szene das neue Gitter übernimmt.
    subroutine read_probe_file(bytes, counts, placement, values, depth, stuck, limit, error)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer(c_int32_t), intent(out) :: counts(3)
        real(c_float), intent(out) :: placement(6)
        real(c_float), allocatable, intent(out) :: values(:)
        integer(c_int8_t), allocatable, intent(out) :: depth(:, :, :, :, :)
        logical, allocatable, intent(out) :: stuck(:, :, :)
        real(c_float), intent(out) :: limit
        character(len=:), allocatable, intent(inout) :: error

        integer(c_int32_t) :: flags, side
        integer(c_int64_t) :: total, light_end, stuck_end, depth_end
        character(len=160) :: message

        limit = 0.0_c_float
        if (size(bytes) < LIGHT_HEADER) then
            error = "Datei zu kurz"
            return
        end if
        counts = transfer(bytes(len(MAGIC) + 1:len(MAGIC) + 12), counts)
        placement = transfer(bytes(len(MAGIC) + 13:HEADER_BYTES), placement)
        flags = transfer(bytes(HEADER_BYTES + 1:LIGHT_HEADER), flags)
        if (flags /= 0 .and. flags /= 1) then
            error = "Messpunktdatei mit unbekannten Flags"
            return
        end if
        if (any(counts < 1) .or. any(counts > 4096)) then
            error = "Größe passt nicht zur Zahl der Messpunkte"
            return
        end if
        if (.not. probe_points_fit(int(counts))) then
            write (message, '(a, i0, a, i0, a, i0, a, i0, a)') "zu viele Messpunkte (", int(counts(1)), " × ", &
                int(counts(2)), " × ", int(counts(3)), ", höchstens ", MAX_PROBE_POINTS, ")"
            error = trim(message)
            return
        end if
        if (.not. all(ieee_is_finite(placement)) .or. any(placement(4:6) <= 0)) then
            error = "Lage oder Abstand des Gitters ungültig"
            return
        end if
        total = product(int(counts, c_int64_t))
        light_end = LIGHT_HEADER + 12_c_int64_t * DIRECTIONS * total
        depth_end = light_end
        if (flags == 1) then
            if (.not. probe_field_fits(int(counts))) then
                error = field_problem(int(counts))
                return
            end if
            stuck_end = light_end + 8 + total
            depth_end = stuck_end + 2_c_int64_t * DEPTH_TEXELS * total
        end if
        if (size(bytes, kind=c_int64_t) /= depth_end) then
            error = "Größe passt nicht zur Zahl der Messpunkte"
            return
        end if
        allocate (values(3 * DIRECTIONS * total))
        values = transfer(bytes(LIGHT_HEADER + 1:light_end), values)
        if (.not. all(ieee_is_finite(values))) then
            error = "Licht mit ungültigen Werten"
            return
        end if
        if (flags == 0) return
        side = transfer(bytes(light_end + 1:light_end + 4), side)
        limit = transfer(bytes(light_end + 5:light_end + 8), limit)
        if (side /= DEPTH_SIDE) then
            error = "Tiefenfeld in unbekannter Größe"
            return
        end if
        if (.not. ieee_is_finite(limit) .or. limit <= 0 .or. limit > 4.0_c_float * depth_reach(placement(4:6)) + 1.0_c_float) then
            error = "Grenze des Abstands ungültig"
            return
        end if
        light_end = light_end + 8
        if (any(bytes(light_end + 1:stuck_end) /= 0_c_int8_t .and. bytes(light_end + 1:stuck_end) /= 1_c_int8_t)) then
            error = "Kennzeichen „steckt“ ungültig"
            return
        end if
        depth = reshape(bytes(stuck_end + 1:depth_end), [DEPTH_VALUES, DEPTH_TEXELS, counts(1), counts(2), counts(3)])
        stuck = reshape(bytes(light_end + 1:stuck_end) == 1_c_int8_t, counts)
    end subroutine read_probe_file

    ! Schreibt Messpunkte als Datei, wie load sie liest: light hält Farbe, Richtung und Gitter x, y, z. error nennt die
    ! Ursache, wenn es nicht geht (leer bei Erfolg). Mit depth (Byte relativ zur Grenze) und stuck den optionalen Tiefenblock,
    ! ohne sie nur die Lichtwerte. ring_offset ordnet ein Ringfeld vor dem Schreiben in Fensterordnung:
    ! Die Datei hält das Feld wie das Licht (Platz im Fenster), nicht an den Plätzen des Rings.
    subroutine write_probes(path, light, origin, spacing, error, depth, stuck, limit, ring_offset)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: light(:, :, :, :, :), origin(3), spacing(3)
        character(len=:), allocatable, intent(out) :: error
        integer(c_int8_t), intent(in), optional :: depth(:, :, :, :, :)
        real(c_float), intent(in), optional :: limit
        logical, intent(in), optional :: stuck(:, :, :)
        integer, intent(in), optional :: ring_offset(3)

        real(c_float), allocatable :: values(:)
        integer(c_int8_t), allocatable :: ordered(:, :, :, :, :)
        logical, allocatable :: ordered_stuck(:, :, :)
        integer :: counts(3), unit, status, direction, x, y, z, first, slot(3)
        character(len=:), allocatable :: temporary
        logical :: claimed

        error = ""
        counts = [size(light, 3), size(light, 4), size(light, 5)]
        ! Die Datei ordnet je Richtung nach z, y, x.
        allocate (values(3 * DIRECTIONS * product(counts)))
        do direction = 0, DIRECTIONS - 1
            do z = 1, counts(3)
                do y = 1, counts(2)
                    do x = 1, counts(1)
                        first = 3 * (((direction * counts(3) + z - 1) * counts(2) + y - 1) * counts(1) + x - 1)
                        values(first + 1:first + 3) = light(:, direction + 1, x, y, z)
                    end do
                end do
            end do
        end do
        ! Erst in eine eigene Nebendatei, dann umbenannt (scratch_files.f90): Ein Abbruch oder eine volle Platte
        ! mitten im Schreiben lässt die alte Datei stehen, statt sie halb zu hinterlassen.
        call scratch_claim(path, temporary, claimed)
        if (.not. claimed) then
            error = "Datei nicht schreibbar"
            return
        end if
        open (newunit=unit, file=temporary, access="stream", form="unformatted", status="old", action="write", &
              iostat=status)
        if (status /= 0) then
            call scratch_discard(temporary)
            error = "Datei nicht schreibbar"
            return
        end if
        if (present(depth) .and. present(stuck) .and. present(limit)) then
            if (present(ring_offset)) then
                ! Mit Versatz in Fensterordnung umsortieren; ohne schreibt write_probes die Felder direkt (kein
                ! doppelter Speicher beim Backen).
                allocate (ordered, mold=depth)
                allocate (ordered_stuck, mold=stuck)
                do z = 1, counts(3)
                    do y = 1, counts(2)
                        do x = 1, counts(1)
                            slot = ring_place([x, y, z], ring_offset, counts)
                            ordered(:, :, x, y, z) = depth(:, :, slot(1), slot(2), slot(3))
                            ordered_stuck(x, y, z) = stuck(slot(1), slot(2), slot(3))
                        end do
                    end do
                end do
                write (unit, iostat=status) MAGIC, int(counts, c_int32_t), origin, spacing, 1_c_int32_t, values, &
                    int(DEPTH_SIDE, c_int32_t), limit, merge(1_c_int8_t, 0_c_int8_t, ordered_stuck), ordered
            else
                write (unit, iostat=status) MAGIC, int(counts, c_int32_t), origin, spacing, 1_c_int32_t, values, &
                    int(DEPTH_SIDE, c_int32_t), limit, merge(1_c_int8_t, 0_c_int8_t, stuck), depth
            end if
        else
            write (unit, iostat=status) MAGIC, int(counts, c_int32_t), origin, spacing, 0_c_int32_t, values
        end if
        ! Schließen, Größe prüfen (gfortran meldet eine volle Platte nicht), umbenennen.
        if (.not. scratch_finish(unit, temporary, path, status == 0)) status = 1
        if (status /= 0) error = "Datei nicht schreibbar"
    end subroutine write_probes

    ! Legt ein Gitter ohne Datei an, für Licht, das zur Laufzeit gerechnet wird: counts Messpunkte je Achse ab origin
    ! im Abstand spacing, alle mit dem Licht start (Farbe, Richtung) als Anfangswert.
    subroutine create(self, counts, origin, spacing, start, error)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: counts(3)
        real(c_float), intent(in) :: origin(3), spacing(3), start(3, DIRECTIONS)
        character(len=:), allocatable, intent(out) :: error

        real(c_float), allocatable :: light(:, :, :, :, :)
        integer :: x, y, z
        character(len=160) :: message

        error = ""
        if (.not. probe_points_fit(counts)) then
            write (message, '(a, i0, a, i0, a, i0, a, i0, a)') "zu viele Messpunkte (", counts(1), " × ", &
                counts(2), " × ", counts(3), ", höchstens ", MAX_PROBE_POINTS, ")"
            error = trim(message)
            return
        end if
        allocate (light(3, DIRECTIONS, counts(1), counts(2), counts(3)))
        do z = 1, counts(3)
            do y = 1, counts(2)
                do x = 1, counts(1)
                    light(:, :, x, y, z) = start
                end do
            end do
        end do
        call adopt(self, light, origin, spacing, error)
    end subroutine create

    ! Übernimmt das Licht light als neues Gitter und legt die Textur dazu an.
    subroutine adopt(self, light, origin, spacing, error)
        class(probe_grid), intent(inout) :: self
        real(c_float), allocatable, intent(inout) :: light(:, :, :, :, :)
        real(c_float), intent(in) :: origin(3), spacing(3)
        character(len=:), allocatable, intent(inout) :: error

        integer(c_int16_t), allocatable :: pixels(:, :, :, :)
        type(c_ptr) :: texture
        integer :: counts(3), direction, x

        counts = [size(light, 3), size(light, 4), size(light, 5)]
        ! Die sechs Richtungen liegen in der Textur als Blöcke entlang x nebeneinander.
        allocate (pixels(4, DIRECTIONS * counts(1), counts(2), counts(3)))
        do direction = 0, DIRECTIONS - 1
            do x = 1, counts(1)
                pixels(1:3, direction * counts(1) + x, :, :) = to_half(light(:, direction + 1, x, :, :))
            end do
        end do
        pixels(4, :, :, :) = to_half(1.0_c_float)
        texture = c_null_ptr
        if (c_associated(self%device)) texture = upload(self%device, pixels)
        if (.not. c_associated(texture) .and. c_associated(self%device)) then
            error = "Textur nicht anlegbar: " // sdl_get_error()
            return
        end if
        call self%unload()
        self%texture = texture
        self%loaded = .true.
        self%counts = counts
        self%origin = origin
        self%spacing = spacing
        self%shown = light
        call move_alloc(light, self%values)
        call move_alloc(pixels, self%pixels)
    end subroutine adopt

    ! Rückt nur den Ursprung um move Messpunkte und den Ring des Tiefenfelds: Auf der Karte bleiben Werte,
    ! Gezeigtes und Pixel stehen; wer sie liest, holt vorher den Stand der Karte (fetch). Der Atlas der Karte muss
    ! dafür nicht neu geschrieben werden, das tut settle_field.
    subroutine move_origin(self, move)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: move(3)

        if (.not. self%loaded .or. all(move == 0)) return
        self%origin = self%origin + real(move, c_float) * self%spacing
        ! Das Tiefenfeld rückt als Ring: keine Kopie, nur neue Plätze und Bänder.
        if (allocated(self%depth_pending)) call shift_depth(self, move)
    end subroutine move_origin

    ! Im Hauptspeicher, wenn das Rücken auf der Karte scheitert: Rückt Werte und Gezeigtes um move Messpunkte je Achse
    ! (ein Fenster, das der Kamera folgt): Der Ursprung wandert mit, values sind die schon gerückten gerechneten Werte,
    ! und das Gezeigte rückt ebenso; neue Messpunkte zeigen start. Danach steht die ganze Textur neu.
    subroutine shift(self, move, values, start)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: move(3)
        real(c_float), allocatable, intent(inout) :: values(:, :, :, :, :)
        real(c_float), intent(in) :: start(3, DIRECTIONS)

        real(c_float), allocatable :: shown(:, :, :, :, :)
        integer :: from_low(3), from_high(3), to_low(3), to_high(3), x, y, z, direction

        if (.not. self%loaded) return
        from_low = max(1, 1 + move)
        from_high = min(self%counts, self%counts + move)
        to_low = from_low - move
        to_high = from_high - move
        allocate (shown, mold=self%shown)
        do z = 1, self%counts(3)
            do y = 1, self%counts(2)
                do x = 1, self%counts(1)
                    shown(:, :, x, y, z) = start
                end do
            end do
        end do
        if (all(from_high >= from_low)) then
            shown(:, :, to_low(1):to_high(1), to_low(2):to_high(2), to_low(3):to_high(3)) = &
                self%shown(:, :, from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
        end if
        call move_alloc(shown, self%shown)
        call move_alloc(values, self%values)
        ! Ursprung und Tiefenring rücken wie auf der Karte; den Atlas füllt nur, was sich wirklich ändert (die
        ! „offen“-Kachel neuer Plätze und später ihr gerechnetes Feld).
        call self%move_origin(move)
        !$omp parallel do schedule(static) private(x, y, direction)
        do z = 1, self%counts(3)
            do y = 1, self%counts(2)
                do x = 1, self%counts(1)
                    do direction = 0, DIRECTIONS - 1
                        self%pixels(1:3, direction * self%counts(1) + x, y, z) = to_half(self%shown(:, direction + 1, x, y, z))
                    end do
                end do
            end do
        end do
        call self%flush([1, 1, 1], self%counts)
    end subroutine shift

    ! Das Tiefenfeld rückt als Ring mit (nur das zur Laufzeit gerechnete). Der Platz einer Zelle ist der Weltindex
    ! modulo der Maße und bleibt darum beim Rücken stehen; der Ringversatz wandert mit. Neu zu rechnen ist, was neu
    ! eintritt (es bekommt die „offen“-Kachel auf den Platz der ausgetretenen Zelle) und, in Reichweite der alten und
    ! der neuen Grenze entlang der gerückten Achse, was dort über den Rand der Voxel hinaussah oder Voxel sah, die
    ! jetzt fort sind. So gleicht das Ergebnis dem eines frisch angelegten Gitters; kopiert wird nichts.
    subroutine shift_depth(self, move)
        type(probe_grid), intent(inout) :: self
        integer, intent(in) :: move(3)

        integer :: axis, margin, last, near_old

        do axis = 1, 3
            if (move(axis) == 0) cycle
            last = self%counts(axis)
            ! Der Platz von Fensterindex 1 wandert um denselben Schritt; alles Weitere rechnet sich daraus.
            self%ring_offset(axis) = modulo(self%ring_offset(axis) + move(axis), last)
            margin = DEPTH_REACH_CELLS + 1
            if (move(axis) > 0) then
                ! Die neue Zelle tritt am hohen Ende ein, die alte vordere Grenze liegt bei last - move.
                call open_index_band(self, axis, last - move(axis) + 1, last)
                near_old = last - move(axis)
                call mark_index_band(self, axis, 1, margin)
                call mark_index_band(self, axis, near_old - margin, near_old)
            else
                ! Die neue Zelle tritt am niedrigen Ende ein, die alte vordere Grenze liegt bei 1 - move.
                call open_index_band(self, axis, 1, -move(axis))
                near_old = 1 - move(axis)
                call mark_index_band(self, axis, near_old, near_old + margin)
                call mark_index_band(self, axis, last - margin + 1, last)
            end if
        end do
        self%depth_left = count(self%depth_pending)
        ! Kopiert wird nichts.
    end subroutine shift_depth

    ! Fensterindizes first bis last (einschließlich) einer Achse als Plätze im Ring und dort als offen merken: Das Feld
    ! ist unbekannt, die „offen“-Kachel gilt (Abstand bis zur Grenze, nicht steckend), und sie kommt in den Atlas.
    subroutine open_index_band(self, axis, first, last)
        type(probe_grid), intent(inout) :: self
        integer, intent(in) :: axis, first, last

        integer :: low, high, i, slot, place(3), slot_at(3)

        low = max(first, 1)
        high = min(last, self%counts(axis))
        do i = low, high
            place = 1
            place(axis) = i
            slot_at = ring_slot(self, place)
            slot = slot_at(axis)
            select case (axis)
            case (1)
                self%depth(1, :, slot, :, :) = byte_of(DEPTH_BYTE_MAX)
                self%depth(2, :, slot, :, :) = byte_of(DEPTH_BYTE_MAX)
                self%stuck(slot, :, :) = .false.
                self%depth_pending(slot, :, :) = .true.
                if (allocated(self%field_dirty)) self%field_dirty(slot, :, :) = .true.
            case (2)
                self%depth(1, :, :, slot, :) = byte_of(DEPTH_BYTE_MAX)
                self%depth(2, :, :, slot, :) = byte_of(DEPTH_BYTE_MAX)
                self%stuck(:, slot, :) = .false.
                self%depth_pending(:, slot, :) = .true.
                if (allocated(self%field_dirty)) self%field_dirty(:, slot, :) = .true.
            case (3)
                self%depth(1, :, :, :, slot) = byte_of(DEPTH_BYTE_MAX)
                self%depth(2, :, :, :, slot) = byte_of(DEPTH_BYTE_MAX)
                self%stuck(:, :, slot) = .false.
                self%depth_pending(:, :, slot) = .true.
                if (allocated(self%field_dirty)) self%field_dirty(:, :, slot) = .true.
            end select
        end do
    end subroutine open_index_band

    ! Dieselben Fensterindizes als Plätze im Ring: nur neu rechnen, das Feld bleibt stehen (eine bestehende Zelle an
    ! der alten vorderen oder der neuen hinteren Grenze).
    subroutine mark_index_band(self, axis, first, last)
        type(probe_grid), intent(inout) :: self
        integer, intent(in) :: axis, first, last

        integer :: low, high, i, slot, place(3), slot_at(3)

        low = max(first, 1)
        high = min(last, self%counts(axis))
        do i = low, high
            place = 1
            place(axis) = i
            slot_at = ring_slot(self, place)
            slot = slot_at(axis)
            select case (axis)
            case (1)
                self%depth_pending(slot, :, :) = .true.
            case (2)
                self%depth_pending(:, slot, :) = .true.
            case (3)
                self%depth_pending(:, :, slot) = .true.
            end select
        end do
    end subroutine mark_index_band

    subroutine use_runtime_depth(self)
        class(probe_grid), intent(inout) :: self

        if (.not. self%depth_baked) return
        call move_alloc(self%depth, self%baked_depth)
        call move_alloc(self%stuck, self%baked_stuck)
        self%baked_limit = self%depth_limit
        self%depth_baked = .false.
    end subroutine use_runtime_depth

    subroutine restore_baked_depth(self)
        class(probe_grid), intent(inout) :: self

        if (allocated(self%baked_depth)) then
            call move_alloc(self%baked_depth, self%depth)
            call move_alloc(self%baked_stuck, self%stuck)
            self%depth_limit = self%baked_limit
            self%depth_baked = .true.
        else if (allocated(self%plain_source) .and. allocated(self%depth)) then
            deallocate (self%depth, self%stuck)
        else
            return
        end if
        if (allocated(self%depth_pending)) deallocate (self%depth_pending)
        self%depth_left = 0
        self%depth_whole = .false.
        self%ring_offset = 0
        if (allocated(self%field_dirty)) self%field_dirty = .true.
    end subroutine restore_baked_depth

    ! Das Tiefenfeld wird ab jetzt zur Laufzeit gerechnet: legt es an, alles noch zu rechnen. Ein Feld aus der Datei bleibt.
    ! Ein Gitter über der Speichergrenze bekommt keines; die Meldung nennt den Grund, statt still ohne Atlas zu bleiben.
    subroutine start_depth(self)
        class(probe_grid), intent(inout) :: self

        if (.not. self%loaded .or. allocated(self%depth)) return
        if (.not. probe_field_fits(self%counts)) then
            ! Einmal sagen, nicht in jedem Bild: update_depth ruft start_depth je Bild, solange die Angabe an ist.
            self%depth_refusals = self%depth_refusals + 1
            if (self%depth_refusals == 1) print '(2a)', "Messpunkte: ", field_problem(self%counts)
            return
        end if
        self%depth_limit = depth_reach(self%spacing)
        allocate (self%depth(DEPTH_VALUES, DEPTH_TEXELS, self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%stuck(self%counts(1), self%counts(2), self%counts(3)))
        allocate (self%depth_pending(self%counts(1), self%counts(2), self%counts(3)))
        self%depth = byte_of(DEPTH_BYTE_MAX)
        self%stuck = .false.
        self%depth_pending = .true.
        self%depth_left = product(self%counts)
        ! Ring ab dem Platz des Fensters; das erste Feld rechnet engine_light ganz.
        self%ring_offset = 0
        self%depth_whole = .true.
    end subroutine start_depth

    ! Ein Messpunkt hat sein Feld erhalten (als Gleitkomma, wie voxel_depth es liefert): als Byte relativ zur Grenze ablegen
    ! und für den Atlas vormerken. Rechnet in fester Folge, also unabhängig von Threads.
    subroutine store_depth(self, x, y, z, values, stuck)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: x, y, z
        real(c_float), intent(in) :: values(DEPTH_VALUES, DEPTH_TEXELS)
        logical, intent(in) :: stuck

        if (.not. allocated(self%depth)) return
        self%depth(1, :, x, y, z) = depth_mean_byte(values(1, :), self%depth_limit)
        self%depth(2, :, x, y, z) = depth_spread_byte(values(2, :), self%depth_limit)
        self%stuck(x, y, z) = stuck
        call self%mark_field(x, y, z)
    end subroutine store_depth

    ! Die feste Geometrie hat sich in der Kugel um center mit Radius radius geändert: Messpunkte, die sie sehen können,
    ! sind neu zu rechnen. Der Quader ist in Fensterindizes gerechnet und wird auf die Plätze im Ring abgebildet.
    subroutine touch_depth(self, center, radius)
        class(probe_grid), intent(inout) :: self
        real(c_float), intent(in) :: center(3), radius

        integer :: low(3), high(3), x, y, z, slot(3), place(3)
        real(c_float) :: span

        if (.not. allocated(self%depth_pending)) return
        span = radius + self%depth_limit
        low = max(1, floor((center - span - self%origin) / self%spacing) + 1)
        high = min(self%counts, ceiling((center + span - self%origin) / self%spacing) + 1)
        if (any(high < low)) return
        do z = low(3), high(3)
            do y = low(2), high(2)
                do x = low(1), high(1)
                    place = [x, y, z]
                    slot = ring_slot(self, place)
                    self%depth_pending(slot(1), slot(2), slot(3)) = .true.
                end do
            end do
        end do
        self%depth_left = count(self%depth_pending)
    end subroutine touch_depth

    ! Ein Messpunkt hat ein neues Feld: Es kommt mit dem nächsten settle_field in die Textur.
    subroutine mark_field(self, x, y, z)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: x, y, z

        if (allocated(self%field_dirty)) self%field_dirty(x, y, z) = .true.
    end subroutine mark_field

    ! Muss die Textur für den Atlas getauscht werden? Rechnet die Karte das Licht, holt der Aufrufer vorher ihren Stand.
    pure function field_change_due(self) result(due)
        class(probe_grid), intent(in) :: self
        logical :: due

        due = .false.
        if (.not. c_associated(self%device)) return
        due = (self%field_wanted .and. self%loaded .and. allocated(self%depth)) .neqv. self%field_shown
    end function field_change_due

    ! Bringt die eigene Atlastextur auf den Stand der Angabe: mit Feld, wenn es gewünscht ist und es eines gibt, sonst
    ! keine; ist sie schon da, nur die geänderten Kacheln. Passt sie nicht in die Textur, bleibt es ohne Atlas, mit
    ! Meldung. Die Textur des Lichts bleibt in jedem Fall unberührt (flush, shift, relight_gather).
    subroutine settle_field(self)
        class(probe_grid), intent(inout) :: self

        integer(c_int16_t), allocatable :: whole(:, :, :, :)
        type(c_ptr) :: texture

        if (.not. c_associated(self%device) .or. .not. self%loaded) return
        if (self%field_change_due()) then
            if (.not. self%field_shown) then
                whole = field_atlas_pixels(self)
                texture = upload_field(self%device, whole)
                if (.not. c_associated(texture)) then
                    print '(2a)', "Messpunkte: Atlas des Tiefenfelds passt nicht in die Textur: ", sdl_get_error()
                    self%field_wanted = .false.
                    return
                end if
                if (c_associated(self%field_texture) .and. .not. c_associated(self%field_texture, self%field_fallback)) &
                    call sdl_release_gpu_texture(self%device, self%field_texture)
                self%field_texture = texture
                self%field_shown = .true.
                if (allocated(self%field_dirty)) deallocate (self%field_dirty)
                allocate (self%field_dirty(self%counts(1), self%counts(2), self%counts(3)))
                self%field_dirty = .false.
            else
                if (c_associated(self%field_texture) .and. .not. c_associated(self%field_texture, self%field_fallback)) &
                    call sdl_release_gpu_texture(self%device, self%field_texture)
                self%field_texture = self%field_fallback
                self%field_shown = .false.
                if (allocated(self%field_dirty)) deallocate (self%field_dirty)
            end if
        else if (self%field_shown) then
            if (any(self%field_dirty)) call send_tiles(self)
        end if
    end subroutine settle_field

    ! Die ganze Atlastextur im Hauptspeicher: je Messpunkt seine Kachel an der Stelle der laufenden Nummer, alles Übrige
    ! null. Sie ist R16G16F, zwei Kanäle halber Genauigkeit; das ist die Speichergrenze (Byte je Messpunkt).
    function field_atlas_pixels(self) result(pixels)
        class(probe_grid), intent(in) :: self
        integer(c_int16_t), allocatable :: pixels(:, :, :, :)

        integer :: extent(3), x, y, z

        extent = field_atlas_shape(self%counts)
        allocate (pixels(2, extent(1), extent(2), extent(3)))
        pixels = 0_c_int16_t
        !$omp parallel do schedule(static) private(y, z) if (product(self%counts) > 256)
        do x = 1, self%counts(1)
            do z = 1, self%counts(3)
                do y = 1, self%counts(2)
                    call field_tile_place(pixels, self, x, y, z)
                end do
            end do
        end do
    end function field_atlas_pixels

    ! Eine Kachel an ihre Stelle im Atlas (nach field_tile_origin).
    subroutine field_tile_place(pixels, self, x, y, z)
        integer(c_int16_t), intent(inout) :: pixels(:, :, :, :)
        class(probe_grid), intent(in) :: self
        integer, intent(in) :: x, y, z

        integer :: at(3), side

        side = FIELD_SIDE
        at = field_tile_origin(self%counts, x, y, z)
        call field_tile(self%depth(:, :, x, y, z), self%stuck(x, y, z), self%depth_limit, &
                        pixels(:, at(1) + 1:at(1) + side, at(2) + 1:at(2) + side, at(3) + 1))
    end subroutine field_tile_place

    ! Eine Kachel des Atlas: Mittel, Wurzel des Mittels des Quadrats, dazu der Rand aus der Naht der Oktaderkarte. Das
    ! Vorzeichen des Mittels sagt „steckt“ (Bit 15 des Halbwerts); steckende Messpunkte bekommen als Betrag fest 1,
    ! nicht ihren Abstand, der ohnehin meist 0 ist: Ein Treiber darf das Vorzeichen der Null fallen lassen, und das
    ! Kennzeichen wäre fort. Den Abstand liest der Shader für sie nicht. Außen an einer Kante liegt derselbe Kreis der
    ! Unterseite gespiegelt, also dieselbe Kante in umgekehrter Folge. Die Wurzel statt des Quadratmittels: Ein Mittel
    ! von 300 mit Quadratmittel 90000 sättigte in halber Genauigkeit bei 65504 und erfände Streuung; der Shader
    ! quadriert wieder.
    pure subroutine field_tile(depth, stuck, limit, tile)
        integer(c_int8_t), intent(in) :: depth(DEPTH_VALUES, DEPTH_TEXELS)
        logical, intent(in) :: stuck
        real(c_float), intent(in) :: limit
        integer(c_int16_t), intent(out) :: tile(2, FIELD_SIDE, FIELD_SIDE)

        integer :: i, j, a, b, texel

        do j = 0, FIELD_SIDE - 1
            do i = 0, FIELD_SIDE - 1
                ! Spalte i und Zeile j zählen ab dem Rand; 1 bis DEPTH_SIDE ist das Innere.
                a = i
                b = j
                if (a < 1) then
                    a = 1
                    b = DEPTH_SIDE + 1 - b
                else if (a > DEPTH_SIDE) then
                    a = DEPTH_SIDE
                    b = DEPTH_SIDE + 1 - b
                end if
                if (b < 1) then
                    b = 1
                    a = DEPTH_SIDE + 1 - a
                else if (b > DEPTH_SIDE) then
                    b = DEPTH_SIDE
                    a = DEPTH_SIDE + 1 - a
                end if
                texel = a + DEPTH_SIDE * (b - 1)
                if (stuck) then
                    tile(1, i + 1, j + 1) = signed_half(1.0_c_float, .true.)
                else
                    tile(1, i + 1, j + 1) = signed_half(depth_mean_value(depth(1, texel), limit), .false.)
                end if
                tile(2, i + 1, j + 1) = to_half(depth_spread_value(depth(2, texel), limit))
            end do
        end do
    end subroutine field_tile

    ! Halbe Genauigkeit; ist stuck, wird das Vorzeichenbit gesetzt (der Shader liest es als „steckt“). Negative Null
    ! schiede aus, darum immer den Betrag plus das Bit; für „steckt“ gibt field_tile den Betrag 1, damit Bit 15 auch dann
    ! etwas bedeutet, wenn der Abstand 0 ist.
    elemental function signed_half(value, stuck) result(half)
        real(c_float), intent(in) :: value
        logical, intent(in) :: stuck
        integer(c_int16_t) :: half

        integer :: bits

        bits = to_half(abs(value))
        if (stuck) bits = ior(bits, 32768)
        half = int(bits - merge(65536, 0, bits > 32767), c_int16_t)
    end function signed_half

    ! Die geänderten Kacheln in die eigene Atlastextur, als Rechtecke: aufeinanderfolgende x einer Atlaszeile gehen in
    ! einem Durchgang hoch. Die Byte je Kachel sind dieselben wie Kachel für Kachel; die
    ! „offen“-Kachel wird einmal gerechnet und kopiert.
    subroutine send_tiles(self)
        type(probe_grid), intent(inout) :: self

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int16_t), pointer, contiguous :: mapped(:)
        type(field_run), allocatable :: runs(:)
        integer :: total, run, width
        logical :: submitted

        total = count(self%field_dirty)
        if (total == 0) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(2 * 2 * FIELD_SIDE * FIELD_SIDE * total, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
        mapped_address = c_null_ptr
        if (c_associated(transfer_buffer)) then
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, transfer_buffer, .false._c_bool)
        end if
        if (.not. c_associated(mapped_address)) then
            print '(2a)', "Messpunkte, Tiefenfeld erneuern: ", sdl_get_error()
            if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
            return
        end if
        call c_f_pointer(mapped_address, mapped, [2 * FIELD_SIDE**2 * total])
        call pack_dirty_tiles(self, mapped, runs)
        call sdl_unmap_gpu_transfer_buffer(self%device, transfer_buffer)
        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        copy_pass = c_null_ptr
        if (c_associated(command_buffer)) copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        if (.not. c_associated(copy_pass)) then
            print '(2a)', "Messpunkte, Tiefenfeld erneuern: ", sdl_get_error()
            if (c_associated(command_buffer)) then
                if (sdl_cancel_gpu_command_buffer(command_buffer)) continue
            end if
            call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
            return
        end if
        source%transfer_buffer = transfer_buffer
        source%rows_per_layer = int(FIELD_SIDE, uint32)
        destination%texture = self%field_texture
        destination%h = int(FIELD_SIDE, uint32)
        destination%d = 1_uint32
        do run = 1, size(runs)
            width = runs(run)%tiles * FIELD_SIDE
            source%pixels_per_row = int(width, uint32)
            source%offset = int((runs(run)%first_entry - 1) * 2 * 2 * FIELD_SIDE * FIELD_SIDE, uint32)
            destination%w = int(width, uint32)
            destination%x = int(runs(run)%at(1), uint32)
            destination%y = int(runs(run)%at(2), uint32)
            destination%z = int(runs(run)%at(3), uint32)
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        submitted = sdl_submit_gpu_command_buffer(command_buffer)
        if (.not. submitted) print '(2a)', "Messpunkte, Tiefenfeld erneuern: ", sdl_get_error()
        call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
        if (.not. submitted) return
        self%field_dirty = .false.
    end subroutine send_tiles

    ! Packt die geänderten Kacheln in den Übergabepuffer (Folge z, y, x) und nennt die Rechtecke, in denen sie
    ! hochgehen: aufeinanderfolgende x einer Atlaszeile. Die Byte je Kachel sind die von field_tile (rein und
    ! unverändert); die „offen“-Kachel — Abstand bis zur Grenze, nicht steckend — wird einmal gerechnet und für alle
    ! gleichen kopiert. In jedem Rechteck folgen die Kacheln einer Texelzeile nebeneinander.
    subroutine pack_dirty_tiles(self, pixels, runs)
        type(probe_grid), intent(in) :: self
        integer(c_int16_t), contiguous, target, intent(out) :: pixels(:)
        type(field_run), allocatable, intent(out) :: runs(:)

        type(field_run), allocatable :: found(:)
        integer(c_int16_t) :: open_tile(2, FIELD_SIDE, FIELD_SIDE), tile(2, FIELD_SIDE, FIELD_SIDE)
        integer(c_int16_t), pointer :: rectangle(:, :, :)
        integer :: x, y, z, i, entry, run_count, length, at(3), next_at(3), first_pixel, first_column
        integer, parameter :: TILE_VALUES = 2 * FIELD_SIDE**2

        entry = 0
        run_count = 0
        allocate (found(max(count(self%field_dirty), 1)))
        call open_field_tile(self%depth_limit, open_tile)
        do z = 1, self%counts(3)
            do y = 1, self%counts(2)
                x = 1
                do while (x <= self%counts(1))
                    if (.not. self%field_dirty(x, y, z)) then
                        x = x + 1
                        cycle
                    end if
                    at = field_tile_origin(self%counts, x, y, z)
                    length = 1
                    do while (x + length <= self%counts(1))
                        if (.not. self%field_dirty(x + length, y, z)) exit
                        next_at = field_tile_origin(self%counts, x + length, y, z)
                        if (next_at(3) /= at(3) .or. next_at(2) /= at(2) .or. &
                            next_at(1) /= at(1) + length * FIELD_SIDE) exit
                        length = length + 1
                    end do
                    run_count = run_count + 1
                    found(run_count)%first = [x, y, z]
                    found(run_count)%first_entry = entry + 1
                    found(run_count)%tiles = length
                    found(run_count)%at = at
                    first_pixel = entry * TILE_VALUES + 1
                    rectangle(1:2, 1:FIELD_SIDE * length, 1:FIELD_SIDE) => &
                        pixels(first_pixel:first_pixel + TILE_VALUES * length - 1)
                    do i = 0, length - 1
                        first_column = i * FIELD_SIDE + 1
                        if (tile_is_open(self, x + i, y, z)) then
                            rectangle(:, first_column:first_column + FIELD_SIDE - 1, :) = open_tile
                        else
                            call field_tile(self%depth(:, :, x + i, y, z), self%stuck(x + i, y, z), self%depth_limit, tile)
                            rectangle(:, first_column:first_column + FIELD_SIDE - 1, :) = tile
                        end if
                    end do
                    entry = entry + length
                    x = x + length
                end do
            end do
        end do
        if (run_count == 0) then
            allocate (runs(0))
        else
            allocate (runs(run_count))
            runs = found(1:run_count)
        end if
    end subroutine pack_dirty_tiles

    ! Die Kachel eines Messpunkts, der noch offen ist: das Feld der Grenze, nicht steckend.
    pure subroutine open_field_tile(limit, tile)
        real(c_float), intent(in) :: limit
        integer(c_int16_t), intent(out) :: tile(2, FIELD_SIDE, FIELD_SIDE)

        integer(c_int8_t) :: depth(DEPTH_VALUES, DEPTH_TEXELS)

        depth = byte_of(DEPTH_BYTE_MAX)
        call field_tile(depth, .false., limit, tile)
    end subroutine open_field_tile

    ! Trägt dieser Messpunkt noch die „offen“-Kachel?
    pure function tile_is_open(self, x, y, z) result(open)
        type(probe_grid), intent(in) :: self
        integer, intent(in) :: x, y, z
        logical :: open

        open = .not. self%stuck(x, y, z) .and. all(self%depth(:, :, x, y, z) == byte_of(DEPTH_BYTE_MAX))
    end function tile_is_open


    ! Bringt geänderte Messpunkte in die Textur: die im Quader von low bis high (Nummern je Achse ab 1), je
    ! Richtung ein Ausschnitt. Bei großen Gittern ist das ein kleiner Teil der Textur.
    subroutine flush(self, low, high)
        class(probe_grid), intent(inout) :: self
        integer, intent(in) :: low(3), high(3)

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int16_t), pointer :: mapped(:, :, :, :, :)
        integer :: span(3), direction, first

        if (.not. self%loaded .or. .not. c_associated(self%device)) return
        span = high - low + 1
        if (any(span < 1)) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(2 * 4 * product(span) * DIRECTIONS, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
        mapped_address = c_null_ptr
        if (c_associated(transfer_buffer)) then
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, transfer_buffer, .false._c_bool)
        end if
        if (.not. c_associated(mapped_address)) then
            print '(2a)', "Messpunkte, Textur erneuern: ", sdl_get_error()
            if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
            return
        end if
        call c_f_pointer(mapped_address, mapped, [4, span(1), span(2), span(3), DIRECTIONS])
        do direction = 1, DIRECTIONS
            first = (direction - 1) * self%counts(1) + low(1)
            mapped(:, :, :, :, direction) = self%pixels(:, first:first + span(1) - 1, low(2):high(2), low(3):high(3))
        end do
        call sdl_unmap_gpu_transfer_buffer(self%device, transfer_buffer)

        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%transfer_buffer = transfer_buffer
        source%pixels_per_row = int(span(1), uint32)
        source%rows_per_layer = int(span(2), uint32)
        destination%texture = self%texture
        destination%y = int(low(2) - 1, uint32)
        destination%z = int(low(3) - 1, uint32)
        destination%w = int(span(1), uint32)
        destination%h = int(span(2), uint32)
        destination%d = int(span(3), uint32)
        do direction = 1, DIRECTIONS
            source%offset = int((direction - 1) * 2 * 4 * product(span), uint32)
            destination%x = int((direction - 1) * self%counts(1) + low(1) - 1, uint32)
            ! Kein frischer Speicher für die Textur: Der Rest ihres Inhalts soll stehen bleiben.
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        if (.not. sdl_submit_gpu_command_buffer(command_buffer)) print '(2a)', "Messpunkte, Textur erneuern: ", sdl_get_error()
        call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
    end subroutine flush

    ! Danach gibt es keine Messpunkte mehr; Flächen bekommen wieder das Licht des offenen Himmels.
    subroutine unload(self)
        class(probe_grid), intent(inout) :: self

        if (self%loaded .and. c_associated(self%texture)) call sdl_release_gpu_texture(self%device, self%texture)
        if (c_associated(self%field_texture) .and. .not. c_associated(self%field_texture, self%field_fallback)) &
            call sdl_release_gpu_texture(self%device, self%field_texture)
        self%texture = self%fallback
        self%field_texture = self%field_fallback
        self%loaded = .false.
        if (allocated(self%baked_depth)) deallocate (self%baked_depth, self%baked_stuck)
        if (allocated(self%plain_source)) deallocate (self%plain_source)
        self%plain_notified = .false.
        self%field_shown = .false.
        if (allocated(self%field_dirty)) deallocate (self%field_dirty)
        self%counts = 1
        if (allocated(self%values)) deallocate (self%values)
        if (allocated(self%shown)) deallocate (self%shown)
        if (allocated(self%pixels)) deallocate (self%pixels)
        if (allocated(self%depth)) deallocate (self%depth)
        if (allocated(self%stuck)) deallocate (self%stuck)
        if (allocated(self%depth_pending)) deallocate (self%depth_pending)
        self%depth_baked = .false.
        self%depth_left = 0
        self%depth_refusals = 0
        self%ring_offset = 0
        self%depth_whole = .false.
    end subroutine unload

    subroutine destroy(self)
        class(probe_grid), intent(inout) :: self

        if (.not. c_associated(self%device)) return
        call self%unload()
        if (c_associated(self%fallback)) call sdl_release_gpu_texture(self%device, self%fallback)
        if (c_associated(self%field_fallback)) call sdl_release_gpu_texture(self%device, self%field_fallback)
        if (c_associated(self%sampler)) call sdl_release_gpu_sampler(self%device, self%sampler)
        self%fallback = c_null_ptr
        self%field_fallback = c_null_ptr
        self%texture = c_null_ptr
        self%field_texture = c_null_ptr
        self%sampler = c_null_ptr
        self%device = c_null_ptr
    end subroutine destroy

    ! Legt eine Textur mit drei Dimensionen aus Gleitkommazahlen halber Genauigkeit an (rot, grün, blau, frei).
    function upload(device, pixels) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: texture_info

        texture_info%type = SDL_GPU_TEXTURETYPE_3D
        texture_info%format = SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
        ! Auch ein Compute-Shader liest und schreibt sie (light_compute führt darin das Gezeigte nach).
        texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_SIMULTANEOUS_READ_WRITE)
        texture_info%width = int(size(pixels, 2), uint32)
        texture_info%height = int(size(pixels, 3), uint32)
        texture_info%layer_count_or_depth = int(size(pixels, 4), uint32)
        texture_info%num_levels = 1
        texture = sdl_create_gpu_texture(device, texture_info)
        if (.not. c_associated(texture)) return
        if (.not. send(device, texture, pixels, replace=.false.)) then
            call sdl_release_gpu_texture(device, texture)
            texture = c_null_ptr
        end if
    end function upload

    ! Legt die eigene Atlastextur des Tiefenfelds an: drei Dimensionen, zwei Kanäle halber Genauigkeit, nur zum Lesen
    ! hinter den Samplern (GRAPHICS_STORAGE_READ; als texture3D ohne Sampler gelesen). SDL erlaubt je Stufe höchstens 16
    ! Sampler, und die größten Fassungen von mesh.frag brauchen alle (Luft, Materialprogramme); darum ein eigener Platz
    ! im Speicher-Texturbereich statt eines 17. Samplers.
    function upload_field(device, pixels) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: texture_info

        texture_info%type = SDL_GPU_TEXTURETYPE_3D
        texture_info%format = SDL_GPU_TEXTUREFORMAT_R16G16_FLOAT
        texture_info%usage = SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ
        texture_info%width = int(size(pixels, 2), uint32)
        texture_info%height = int(size(pixels, 3), uint32)
        texture_info%layer_count_or_depth = int(size(pixels, 4), uint32)
        texture_info%num_levels = 1
        texture = sdl_create_gpu_texture(device, texture_info)
        if (.not. c_associated(texture)) return
        if (.not. send_field(device, texture, pixels)) then
            call sdl_release_gpu_texture(device, texture)
            texture = c_null_ptr
        end if
    end function upload_field

    ! Schickt die Atlasbytes in die eigene Textur des Tiefenfelds (R16G16F, zwei Kanäle).
    function send_field(device, texture, pixels) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int16_t), pointer :: mapped(:, :, :, :)

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(2 * size(pixels), uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        mapped_address = c_null_ptr
        if (c_associated(transfer_buffer)) mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        ok = c_associated(mapped_address)
        if (ok) then
            call c_f_pointer(mapped_address, mapped, shape(pixels))
            mapped = pixels
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
            source%transfer_buffer = transfer_buffer
            source%pixels_per_row = int(size(pixels, 2), uint32)
            source%rows_per_layer = int(size(pixels, 3), uint32)
            destination%texture = texture
            destination%w = int(size(pixels, 2), uint32)
            destination%h = int(size(pixels, 3), uint32)
            destination%d = int(size(pixels, 4), uint32)
            command_buffer = sdl_acquire_gpu_command_buffer(device)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
            call sdl_end_gpu_copy_pass(copy_pass)
            ok = sdl_submit_gpu_command_buffer(command_buffer)
        end if
        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
    end function send_field

    ! Schickt pixels in die Textur. replace: Sie wurde schon benutzt; die Grafikkarte bekommt dann einen frischen
    ! Speicher dafür, statt auf laufende Bilder zu warten.
    function send(device, texture, pixels, replace) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        logical, intent(in) :: replace
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int16_t), pointer :: mapped(:, :, :, :)

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(2 * size(pixels), uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        mapped_address = c_null_ptr
        if (c_associated(transfer_buffer)) mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        ok = c_associated(mapped_address)
        if (ok) then
            call c_f_pointer(mapped_address, mapped, shape(pixels))
            mapped = pixels
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
            source%transfer_buffer = transfer_buffer
            source%pixels_per_row = int(size(pixels, 2), uint32)
            source%rows_per_layer = int(size(pixels, 3), uint32)
            destination%texture = texture
            destination%w = int(size(pixels, 2), uint32)
            destination%h = int(size(pixels, 3), uint32)
            destination%d = int(size(pixels, 4), uint32)
            command_buffer = sdl_acquire_gpu_command_buffer(device)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, logical(replace, c_bool))
            call sdl_end_gpu_copy_pass(copy_pass)
            ok = sdl_submit_gpu_command_buffer(command_buffer)
        end if
        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
    end function send

    ! Gleitkommazahl halber Genauigkeit (16 Bit) für eine nicht negative Zahl; Größeres als darstellbar wird zum
    ! größten Wert, Negatives zu null.
    elemental function to_half(value) result(half)
        real(c_float), intent(in) :: value
        integer(c_int16_t) :: half

        real(c_float), parameter :: LARGEST = 65504.0_c_float
        integer :: power, bits

        if (.not. value > 0.0_c_float) then
            bits = 0
        else if (value >= LARGEST) then
            bits = int(z'7BFF')
        else
            ! value = Mantisse mal 2 hoch power mit Mantisse in [1, 2).
            power = exponent(value) - 1
            if (power < -14) then
                ! Unterhalb der kleinsten normalen Zahl: Vielfache von 2 hoch -24.
                bits = nint(scale(value, 24))
            else
                ! Rundet die Mantisse auf 1024 auf, läuft der Übertrag richtig in den Exponenten.
                bits = ishft(power + 15, 10) + nint((scale(value, -power) - 1.0_c_float) * 1024.0_c_float)
            end if
        end if
        half = int(merge(bits - 65536, bits, bits > 32767), c_int16_t)
    end function to_half

end module light_probes
