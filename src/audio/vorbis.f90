! Ogg Vorbis entpacken, ohne fremde Bibliothek: aus den Bytes einer .ogg-Datei Stück für Stück Abtastwerte.
! Reine Rechnung; wer sie abspielt, steht in audio_output.
!
! Eigenbau statt libvorbis: Das Format (Vorbis I) ist seit 2004 festgeschrieben und ändert sich nicht mehr; der
! Decoder folgt der Spezifikation von Xiph.org. Auslöser für den Wechsel zu einer Bibliothek: Dateien, die er nicht
! oder falsch spielt und die sich nicht mit vertretbarem Aufwand nachrüsten lassen.
!
! Aufbau einer Datei: Ogg-Seiten tragen Pakete (ein Paket kann über Seiten laufen). Die ersten drei Pakete sind
! Kopfdaten (Kennung, Kommentare, Einrichtung mit Codebüchern, Floors, Residuen, Mappings und Modi), jedes weitere
! ist ein Block Ton: je Kanal eine grobe Hüllkurve des Spektrums (Floor) und die Feinheiten dazu (Residuum),
! beides malgenommen und mit der inversen MDCT in die Zeit gebracht, mit Fenster und Überlappung zum vorigen Block.
!
! Was nicht gelesen wird: Floors vom Typ 0 (nur in Dateien von vor 2002), mehrere Tonströme in einer Datei (es gilt
! der erste), verkettete Ströme. Die Prüfsummen der Seiten werden nicht geprüft.
module vorbis
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: files, only: read_binary_file
    implicit none
    private

    public :: vorbis_stream, open_vorbis_limited

    integer, parameter :: MAX_CHANNELS = 8
    integer, parameter :: MAX_FLOOR_VALUES = 65
    ! Wie viele Pakete höchstens übergangen werden, bevor read aufgibt (kaputte Datei).
    integer, parameter :: MAX_BAD_PACKETS = 4096
    integer(int64), parameter :: CODEBOOK_BUDGET = 64_int64 * 1024 * 1024
    integer(int64), parameter :: OGG_FILE_LIMIT = 256_int64 * 1024 * 1024
    integer(int64), parameter :: INTEGER_BYTES = storage_size(0) / 8
    integer(int64), parameter :: FLOAT_BYTES = storage_size(0.0_c_float) / 8
    real(c_float), parameter :: PI = 3.14159265358979_c_float
    ! Abtastwerte liegen um -1 bis 1; was diesen Betrag erreicht, ist kein Ton mehr.
    real(c_float), parameter :: WILD = 1.0e4_c_float

    ! Vorbis ordnet die Kanäle anders als WAV-Dateien und SDL (bei 5.1: links, Mitte, rechts, hinten links, hinten
    ! rechts, Bass statt links, rechts, Mitte, Bass, hinten links, hinten rechts). STANDARD_PLACE(k, n) ist der
    ! Platz, an den der Kanal k eines Stroms mit n Kanälen in der üblichen Ordnung gehört.
    integer, parameter :: STANDARD_PLACE(MAX_CHANNELS, MAX_CHANNELS) = reshape([ &
        1, 2, 3, 4, 5, 6, 7, 8, &
        1, 2, 3, 4, 5, 6, 7, 8, &
        1, 3, 2, 4, 5, 6, 7, 8, &
        1, 2, 3, 4, 5, 6, 7, 8, &
        1, 3, 2, 4, 5, 6, 7, 8, &
        1, 3, 2, 5, 6, 4, 7, 8, &
        1, 3, 2, 6, 7, 5, 4, 8, &
        1, 3, 2, 7, 8, 5, 6, 4], [MAX_CHANNELS, MAX_CHANNELS])

    type :: codebook
        integer :: dimensions = 0
        integer :: entries = 0
        ! Baum der Codewörter: tree(bit + 1, knoten) ist der nächste Knoten (positiv), ein Eintrag (negativ, seine
        ! Nummer ab 1) oder 0 (kein gültiges Codewort). Knoten 1 ist die Wurzel.
        integer, allocatable :: tree(:, :)
        ! Vektoren je Eintrag, wenn das Buch welche führt.
        real(c_float), allocatable :: vectors(:, :)
    end type codebook

    type :: floor_setup
        integer :: partitions = 0
        integer :: partition_class(32) = 0
        integer :: class_dimensions(16) = 0, class_subclasses(16) = 0, class_masterbook(16) = 0
        integer :: subclass_books(8, 16) = 0          ! Nummer des Buchs ab 1; 0: keines
        integer :: multiplier = 1
        integer :: values = 0
        integer :: x(MAX_FLOOR_VALUES) = 0
        integer :: order(MAX_FLOOR_VALUES) = 0        ! Stellen von x, nach x aufsteigend
        integer :: low(MAX_FLOOR_VALUES) = 0, high(MAX_FLOOR_VALUES) = 0
    end type floor_setup

    type :: residue_setup
        integer :: kind = 0
        integer :: begin = 0, finish = 0, partition_size = 1, classifications = 1, classbook = 0
        integer :: books(8, 64) = 0                   ! Nummer des Buchs ab 1; 0: keines
    end type residue_setup

    type :: mapping_setup
        integer :: submaps = 1
        integer :: coupling_steps = 0
        integer :: magnitude(256) = 0, angle(256) = 0  ! Kanäle ab 1
        integer :: mux(MAX_CHANNELS) = 1
        integer :: submap_floor(16) = 0, submap_residue(16) = 0
    end type mapping_setup

    type :: mode_setup
        logical :: long = .false.
        integer :: mapping = 0
    end type mode_setup

    ! Eine Ogg-Seite des Tonstroms: wo ihre Tabelle der Abschnitte und ihre Daten stehen (ab 1) und bis zu welchem
    ! Abtastwert der Strom mit ihr reicht (-1: Auf der Seite endet kein Paket).
    type :: ogg_page
        integer :: table = 0, segments = 0, data = 0
        integer(int64) :: granule = -1
    end type ogg_page

    type :: vorbis_stream
        private
        integer(c_int8_t), allocatable :: bytes(:)
        type(ogg_page), allocatable :: pages(:)
        integer :: page_count = 0
        ! Wo das nächste Paket beginnt: Seite und Abschnitt (ab 1), und wo der Ton beginnt.
        integer :: page = 1, segment = 1
        integer :: audio_page = 1, audio_segment = 1
        ! Das Paket, das gerade gelesen wird, und die Stelle darin in Bits.
        integer(c_int8_t), allocatable :: packet(:)
        integer :: packet_bytes = 0
        integer :: bit = 0
        logical :: past_end = .false.
        ! Steht nach einem Paket, das als letztes auf seiner Seite endet, deren Stand.
        integer(int64) :: page_granule = -1

        type(codebook), allocatable :: books(:)
        type(floor_setup), allocatable :: floors(:)
        type(residue_setup), allocatable :: residues(:)
        type(mapping_setup), allocatable :: mappings(:)
        type(mode_setup), allocatable :: modes(:)
        integer :: blocksize(2) = 0
        ! Je Blockgröße: Flanke des Fensters und die Drehfaktoren der inversen MDCT.
        real(c_float), allocatable :: slope(:, :)
        complex(c_float), allocatable :: before(:, :), after(:, :), roots(:, :)
        ! Rechte Hälfte des vorigen Blocks je Kanal, schon mit Fenster, und ihre Länge (0: noch kein Block).
        real(c_float), allocatable :: overlap(:, :)
        integer :: overlap_length = 0

        logical, public :: ready = .false.
        integer, public :: channels = 0
        integer, public :: rate = 0
        ! Länge in Abtastwerten je Kanal (-1: unbekannt) und wie viele davon schon geliefert sind.
        integer(int64), public :: total = -1
        integer(int64), public :: position = 0
    contains
        procedure :: open => open_stream
        procedure :: open_file
        procedure :: read => read_block
        procedure :: rewind => rewind_stream
        procedure :: close => close_stream
        procedure :: largest_block
    end type vorbis_stream

contains

    ! Liest die Datei path und öffnet sie als Strom.
    subroutine open_file(self, path, error)
        class(vorbis_stream), intent(inout) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        integer(c_int8_t), allocatable :: bytes(:)

        self%ready = .false.
        if (.not. read_binary_file(path, bytes, OGG_FILE_LIMIT)) then
            error = "Datei nicht lesbar"
            return
        end if
        call self%open(bytes, error)
    end subroutine open_file

    ! Gibt Datei, Kopfdaten und Rechenfelder frei; der Strom ist danach geschlossen (ready falsch).
    subroutine close_stream(self)
        class(vorbis_stream), intent(inout) :: self

        if (allocated(self%bytes)) deallocate (self%bytes)
        if (allocated(self%pages)) deallocate (self%pages)
        if (allocated(self%packet)) deallocate (self%packet)
        if (allocated(self%books)) deallocate (self%books)
        if (allocated(self%floors)) deallocate (self%floors)
        if (allocated(self%residues)) deallocate (self%residues)
        if (allocated(self%mappings)) deallocate (self%mappings)
        if (allocated(self%modes)) deallocate (self%modes)
        if (allocated(self%slope)) deallocate (self%slope, self%before, self%after, self%roots)
        if (allocated(self%overlap)) deallocate (self%overlap)
        self%ready = .false.
        self%channels = 0
        self%rate = 0
        self%total = -1
        self%position = 0
        self%page_count = 0
        self%packet_bytes = 0
        self%bit = 0
        self%past_end = .false.
        self%page_granule = -1
        self%overlap_length = 0
    end subroutine close_stream

    ! Übernimmt den Inhalt einer .ogg-Datei und liest die Kopfdaten. error nennt die Ursache, wenn es nicht geht
    ! (leer bei Erfolg).
    subroutine open_stream(self, bytes, error)
        class(vorbis_stream), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=:), allocatable, intent(out) :: error

        call open_vorbis_limited(self, bytes, error, CODEBOOK_BUDGET)
    end subroutine open_stream

    subroutine open_vorbis_limited(self, bytes, error, codebook_bytes)
        class(vorbis_stream), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=:), allocatable, intent(out) :: error
        integer(int64), intent(in) :: codebook_bytes

        logical :: got
        integer :: k
        integer(int64) :: budget

        error = ""
        self%ready = .false.
        self%bytes = bytes
        call find_pages(self)
        if (self%page_count == 0) then
            error = "keine Ogg-Datei"
            return
        end if
        self%page = 1
        self%segment = 1
        if (allocated(self%packet)) deallocate (self%packet)
        allocate (self%packet(4096))

        call next_packet(self, got)
        if (got) call read_identification(self, error)
        if (.not. got .and. len(error) == 0) error = "Kopfdaten fehlen"
        if (len(error) > 0) return
        ! Die Kommentare überspringen; dahinter die Einrichtung.
        call next_packet(self, got)
        if (got) call next_packet(self, got)
        if (.not. got) then
            error = "Kopfdaten unvollständig"
            return
        end if
        budget = max(0_int64, min(CODEBOOK_BUDGET, codebook_bytes))
        call read_setup(self, error, budget)
        if (len(error) > 0) then
            call self%close()
            return
        end if
        self%audio_page = self%page
        self%audio_segment = self%segment

        if (allocated(self%overlap)) deallocate (self%overlap)
        allocate (self%overlap(self%blocksize(2) / 2, self%channels))
        call prepare_transforms(self)
        self%total = -1
        do k = self%page_count, 1, -1
            if (self%pages(k)%granule >= 0) then
                self%total = self%pages(k)%granule
                exit
            end if
        end do
        self%ready = .true.
        call self%rewind()
    end subroutine open_vorbis_limited

    ! Beginnt wieder beim ersten Block.
    subroutine rewind_stream(self)
        class(vorbis_stream), intent(inout) :: self

        if (.not. self%ready) return
        self%page = self%audio_page
        self%segment = self%audio_segment
        self%overlap_length = 0
        self%position = 0
        self%page_granule = -1
    end subroutine rewind_stream

    ! So viele Abtastwerte je Kanal liefert ein Aufruf von read höchstens.
    pure function largest_block(self) result(count)
        class(vorbis_stream), intent(in) :: self
        integer :: count

        count = max(self%blocksize(2) / 2, 1)
    end function largest_block

    ! Entpackt den nächsten Block: pcm(kanal, 1:count) mit Werten um -1 bis 1, die Kanäle in der üblichen Ordnung
    ! (siehe STANDARD_PLACE). count ist 0 am Ende des Stroms
    ! (finished) oder, wenn pcm zu klein ist (mindestens Kanäle mal largest_block).
    subroutine read_block(self, pcm, count, finished)
        class(vorbis_stream), intent(inout) :: self
        real(c_float), intent(out) :: pcm(:, :)
        integer, intent(out) :: count
        logical, intent(out) :: finished

        logical :: got
        integer :: bad
        integer(int64) :: excess

        count = 0
        finished = .true.
        if (.not. self%ready) return
        if (size(pcm, 1) < self%channels .or. size(pcm, 2) < self%largest_block()) return
        finished = .false.
        bad = 0
        do
            call next_packet(self, got)
            if (.not. got) then
                finished = .true.
                return
            end if
            call decode_packet(self, pcm, count)
            if (count < 0) then
                ! Ein Paket, das sich nicht lesen ließ: übergehen; der nächste Block setzt neu an.
                count = 0
                self%overlap_length = 0
                bad = bad + 1
                if (bad > MAX_BAD_PACKETS) then
                    finished = .true.
                    return
                end if
            end if
            self%position = self%position + count
            if (self%page_granule >= 0) then
                ! Die Seite nennt den Stand des Stroms: Am Ende schneidet er ab, was über die Länge hinausgeht.
                excess = self%position - self%page_granule
                if (excess > 0 .and. excess <= count .and. self%page_granule == self%total) count = count - int(excess)
                self%position = self%page_granule
            end if
            if (count > 0) return
        end do
    end subroutine read_block

    ! --- Ogg: Seiten und Pakete ---

    ! Sucht alle Seiten des ersten Stroms der Datei.
    subroutine find_pages(self)
        type(vorbis_stream), intent(inout) :: self

        type(ogg_page), allocatable :: more(:)
        integer :: at, segments, length, s, serial, wanted
        logical :: first

        if (allocated(self%pages)) deallocate (self%pages)
        allocate (self%pages(256))
        self%page_count = 0
        first = .true.
        wanted = 0
        at = 1
        do while (at + 27 <= size(self%bytes))
            if (.not. (byte(self, at) == 79 .and. byte(self, at + 1) == 103 .and. byte(self, at + 2) == 103 &
                       .and. byte(self, at + 3) == 83)) then
                ! Keine Seite an dieser Stelle: weitersuchen (Müll zwischen Seiten kommt vor).
                at = at + 1
                cycle
            end if
            segments = byte(self, at + 26)
            if (at + 27 + segments - 1 > size(self%bytes)) exit
            length = 0
            do s = 0, segments - 1
                length = length + byte(self, at + 27 + s)
            end do
            if (at + 27 + segments + length - 1 > size(self%bytes)) exit
            serial = byte(self, at + 14) + 256 * (byte(self, at + 15) + 256 * (byte(self, at + 16) + 256 * byte(self, at + 17)))
            if (first) then
                wanted = serial
                first = .false.
            end if
            if (serial == wanted) then
                if (self%page_count == size(self%pages)) then
                    allocate (more(2 * self%page_count))
                    more(:self%page_count) = self%pages
                    call move_alloc(more, self%pages)
                end if
                self%page_count = self%page_count + 1
                associate (page => self%pages(self%page_count))
                    page%table = at + 27
                    page%segments = segments
                    page%data = at + 27 + segments
                    page%granule = 0
                    do s = 7, 0, -1
                        page%granule = ior(shiftl(page%granule, 8), int(byte(self, at + 6 + s), int64))
                    end do
                end associate
            end if
            at = at + 27 + segments + length
        end do
    end subroutine find_pages

    ! Holt das nächste Paket nach self%packet. got falsch: Es gibt keines mehr.
    subroutine next_packet(self, got)
        type(vorbis_stream), intent(inout) :: self
        logical, intent(out) :: got

        integer(c_int8_t), allocatable :: more(:)
        integer :: length, from, s, later
        logical :: last_on_page

        got = .false.
        self%packet_bytes = 0
        self%bit = 0
        self%past_end = .false.
        self%page_granule = -1
        do
            if (self%page > self%page_count) return
            associate (page => self%pages(self%page))
                if (self%segment > page%segments) then
                    self%page = self%page + 1
                    self%segment = 1
                    cycle
                end if
                length = byte(self, page%table + self%segment - 1)
                from = page%data
                do s = 1, self%segment - 1
                    from = from + byte(self, page%table + s - 1)
                end do
                if (self%packet_bytes + length > size(self%packet)) then
                    allocate (more(2 * (self%packet_bytes + length)))
                    more(:self%packet_bytes) = self%packet(:self%packet_bytes)
                    call move_alloc(more, self%packet)
                end if
                self%packet(self%packet_bytes + 1:self%packet_bytes + length) = self%bytes(from:from + length - 1)
                self%packet_bytes = self%packet_bytes + length
                self%segment = self%segment + 1
                if (length < 255) then
                    ! Das Paket ist zu Ende. Endet auf dieser Seite kein weiteres, gilt ihr Stand ab hier.
                    last_on_page = .true.
                    do later = self%segment, page%segments
                        if (byte(self, page%table + later - 1) < 255) last_on_page = .false.
                    end do
                    if (last_on_page) self%page_granule = page%granule
                    got = .true.
                    return
                end if
            end associate
        end do
    end subroutine next_packet

    pure function byte(self, at) result(value)
        type(vorbis_stream), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = iand(int(self%bytes(at)), 255)
    end function byte

    ! Die nächsten count Bits des Pakets (höchstens 32) als Zahl, niederwertiges zuerst. Hinter dem Ende des Pakets
    ! kommt 0, und past_end ist gesetzt.
    function bits(self, count) result(value)
        type(vorbis_stream), intent(inout) :: self
        integer, intent(in) :: count
        integer :: value

        integer(int64) :: wide
        integer :: at, taken, shift, part

        value = 0
        if (count <= 0) return
        if (self%bit + count > 8 * self%packet_bytes) then
            self%past_end = .true.
            self%bit = 8 * self%packet_bytes
            return
        end if
        wide = 0
        taken = 0
        do while (taken < count)
            at = self%bit / 8 + 1
            shift = mod(self%bit, 8)
            part = min(8 - shift, count - taken)
            wide = ior(wide, shiftl(int(iand(shiftr(iand(int(self%packet(at)), 255), shift), 2**part - 1), int64), taken))
            taken = taken + part
            self%bit = self%bit + part
        end do
        ! 32 Bits füllen eine vorzeichenbehaftete Zahl ganz aus.
        if (wide >= 2147483648_int64) wide = wide - 4294967296_int64
        value = int(wide)
    end function bits

    ! Zahl der Bits, die eine Zahl braucht: 0 für 0, 1 für 1, 3 für 7, 4 für 8.
    pure function ilog(value) result(count)
        integer, intent(in) :: value
        integer :: count

        count = 0
        if (value > 0) count = bit_size(value) - leadz(value)
    end function ilog

    ! --- Kopfdaten ---

    ! Ob das Paket mit dieser Kennzahl und dem Wort „vorbis" beginnt; die Lesestelle steht danach dahinter.
    function header_of(self, kind) result(yes)
        type(vorbis_stream), intent(inout) :: self
        integer, intent(in) :: kind
        logical :: yes

        integer, parameter :: WORD(6) = [118, 111, 114, 98, 105, 115]
        integer :: i

        yes = bits(self, 8) == kind
        do i = 1, 6
            if (bits(self, 8) /= WORD(i)) yes = .false.
        end do
        if (self%past_end) yes = .false.
    end function header_of

    subroutine read_identification(self, error)
        type(vorbis_stream), intent(inout) :: self
        character(len=:), allocatable, intent(inout) :: error

        integer :: version, unused, small, large

        if (.not. header_of(self, 1)) then
            error = "kein Vorbis-Strom (andere Kompression in der Ogg-Datei?)"
            return
        end if
        version = bits(self, 32)
        self%channels = bits(self, 8)
        self%rate = bits(self, 32)
        ! Drei Angaben zur Bitrate, die der Decoder nicht braucht.
        unused = bits(self, 32)
        unused = bits(self, 32)
        unused = bits(self, 32)
        small = bits(self, 4)
        large = bits(self, 4)
        if (version /= 0 .or. self%channels < 1 .or. self%channels > MAX_CHANNELS .or. self%rate < 1 .or. small < 6 &
            .or. large > 13 .or. small > large .or. bits(self, 1) /= 1 .or. self%past_end) then
            error = "Kennung des Vorbis-Stroms ungültig oder mehr als acht Kanäle"
            return
        end if
        self%blocksize = [2**small, 2**large]
    end subroutine read_identification

    subroutine read_setup(self, error, budget)
        type(vorbis_stream), intent(inout) :: self
        character(len=:), allocatable, intent(inout) :: error
        integer(int64), intent(in) :: budget

        integer :: count, i, j, k, kind, classes, range_bits, cascade(64), low_bits, flag
        integer :: status
        integer(int64) :: remaining
        type(codebook) :: book_shape

        if (.not. header_of(self, 5)) then
            error = "Einrichtung des Vorbis-Stroms fehlt"
            return
        end if

        count = bits(self, 8) + 1
        if (allocated(self%books)) deallocate (self%books)
        remaining = budget - int(count, int64) * (storage_size(book_shape) / 8)
        if (remaining < 0) then
            error = "Speichergrenze für Vorbis-Codebücher erreicht"
            return
        end if
        allocate (self%books(count), stat=status)
        if (status /= 0) then
            error = "Kein Speicher für Vorbis-Codebücher"
            return
        end if
        do i = 1, count
            call read_codebook(self, self%books(i), remaining, error)
            if (len(error) > 0) return
        end do

        ! Zeitbereichs-Transformationen: nur Platzhalter, alle 0.
        count = bits(self, 6) + 1
        do i = 1, count
            if (bits(self, 16) /= 0) error = "Einrichtung ungültig (Transformation)"
        end do
        if (len(error) > 0) return

        count = bits(self, 6) + 1
        if (allocated(self%floors)) deallocate (self%floors)
        allocate (self%floors(count))
        do i = 1, count
            kind = bits(self, 16)
            if (kind == 0) then
                error = "Floor vom Typ 0 (Dateien von vor 2002) wird nicht gelesen"
                return
            else if (kind /= 1) then
                error = "Einrichtung ungültig (Floor)"
                return
            end if
            associate (f => self%floors(i))
                f%partitions = bits(self, 5)
                classes = 0
                do j = 1, f%partitions
                    f%partition_class(j) = bits(self, 4) + 1
                    classes = max(classes, f%partition_class(j))
                end do
                do j = 1, classes
                    f%class_dimensions(j) = bits(self, 3) + 1
                    f%class_subclasses(j) = bits(self, 2)
                    if (f%class_subclasses(j) > 0) f%class_masterbook(j) = bits(self, 8) + 1
                    do k = 1, 2**f%class_subclasses(j)
                        f%subclass_books(k, j) = bits(self, 8)
                    end do
                    if (f%class_masterbook(j) > size(self%books) .or. any(f%subclass_books(:, j) > size(self%books))) then
                        error = "Einrichtung ungültig (Buch eines Floors)"
                        return
                    end if
                end do
                f%multiplier = bits(self, 2) + 1
                range_bits = bits(self, 4)
                f%x(1) = 0
                f%x(2) = 2**range_bits
                f%values = 2
                do j = 1, f%partitions
                    do k = 1, f%class_dimensions(f%partition_class(j))
                        if (f%values >= MAX_FLOOR_VALUES) then
                            error = "Einrichtung ungültig (Floor mit zu vielen Stützstellen)"
                            return
                        end if
                        f%values = f%values + 1
                        f%x(f%values) = bits(self, range_bits)
                    end do
                end do
                call arrange_floor(f)
                ! Keine Stützstelle darf doppelt vorkommen.
                do j = 2, f%values
                    if (f%x(f%order(j)) == f%x(f%order(j - 1))) error = "Einrichtung ungültig (Floor mit doppelter Stützstelle)"
                end do
            end associate
            if (len(error) > 0 .or. self%past_end) exit
        end do
        if (self%past_end .and. len(error) == 0) error = "Einrichtung abgeschnitten"
        if (len(error) > 0) return

        count = bits(self, 6) + 1
        if (allocated(self%residues)) deallocate (self%residues)
        allocate (self%residues(count))
        do i = 1, count
            associate (r => self%residues(i))
                r%kind = bits(self, 16)
                r%begin = bits(self, 24)
                r%finish = bits(self, 24)
                r%partition_size = bits(self, 24) + 1
                r%classifications = bits(self, 6) + 1
                r%classbook = bits(self, 8) + 1
                if (r%kind < 0 .or. r%kind > 2 .or. r%classbook > size(self%books) .or. r%begin < 0 .or. r%finish < r%begin) then
                    error = "Einrichtung ungültig (Residuum)"
                    return
                end if
                do j = 1, r%classifications
                    low_bits = bits(self, 3)
                    flag = bits(self, 1)
                    cascade(j) = low_bits
                    if (flag == 1) cascade(j) = cascade(j) + 8 * bits(self, 5)
                end do
                do j = 1, r%classifications
                    do k = 1, 8
                        if (btest(cascade(j), k - 1)) then
                            r%books(k, j) = bits(self, 8) + 1
                            if (r%books(k, j) > size(self%books)) then
                                error = "Einrichtung ungültig (Buch eines Residuums)"
                                return
                            end if
                            if (.not. allocated(self%books(r%books(k, j))%vectors)) then
                                error = "Einrichtung ungültig (Buch eines Residuums ohne Vektoren)"
                                return
                            end if
                        end if
                    end do
                end do
                if (self%books(r%classbook)%dimensions < 1) error = "Einrichtung ungültig (Klassenbuch)"
            end associate
            if (len(error) > 0) return
        end do

        count = bits(self, 6) + 1
        if (allocated(self%mappings)) deallocate (self%mappings)
        allocate (self%mappings(count))
        do i = 1, count
            associate (m => self%mappings(i))
                if (bits(self, 16) /= 0) error = "Einrichtung ungültig (Mapping)"
                m%submaps = 1
                if (bits(self, 1) == 1) m%submaps = bits(self, 4) + 1
                m%coupling_steps = 0
                if (bits(self, 1) == 1) then
                    m%coupling_steps = bits(self, 8) + 1
                    do j = 1, m%coupling_steps
                        m%magnitude(j) = bits(self, ilog(self%channels - 1)) + 1
                        m%angle(j) = bits(self, ilog(self%channels - 1)) + 1
                        if (m%magnitude(j) == m%angle(j) .or. m%magnitude(j) > self%channels .or. m%angle(j) > self%channels) then
                            error = "Einrichtung ungültig (Kopplung der Kanäle)"
                        end if
                    end do
                end if
                if (bits(self, 2) /= 0) error = "Einrichtung ungültig (Mapping)"
                m%mux = 1
                if (m%submaps > 1) then
                    do j = 1, self%channels
                        m%mux(j) = bits(self, 4) + 1
                        if (m%mux(j) > m%submaps) error = "Einrichtung ungültig (Mapping)"
                    end do
                end if
                do j = 1, m%submaps
                    k = bits(self, 8)
                    m%submap_floor(j) = bits(self, 8) + 1
                    m%submap_residue(j) = bits(self, 8) + 1
                    if (m%submap_floor(j) > size(self%floors) .or. m%submap_residue(j) > size(self%residues)) then
                        error = "Einrichtung ungültig (Mapping)"
                    end if
                end do
            end associate
            if (len(error) > 0) return
        end do

        count = bits(self, 6) + 1
        if (allocated(self%modes)) deallocate (self%modes)
        allocate (self%modes(count))
        do i = 1, count
            self%modes(i)%long = bits(self, 1) == 1
            if (bits(self, 16) /= 0 .or. bits(self, 16) /= 0) error = "Einrichtung ungültig (Modus)"
            self%modes(i)%mapping = bits(self, 8) + 1
            if (self%modes(i)%mapping > size(self%mappings)) error = "Einrichtung ungültig (Modus)"
        end do
        if (bits(self, 1) /= 1 .or. self%past_end) error = "Einrichtung abgeschnitten"
    end subroutine read_setup

    ! Ordnet die Stützstellen eines Floors nach x und sucht zu jeder ihre Nachbarn unter den früheren: die
    ! nächstkleinere und die nächstgrößere.
    pure subroutine arrange_floor(f)
        type(floor_setup), intent(inout) :: f

        integer :: i, j, keep

        do i = 1, f%values
            f%order(i) = i
        end do
        do i = 2, f%values
            keep = f%order(i)
            j = i - 1
            do while (j >= 1)
                if (f%x(f%order(j)) <= f%x(keep)) exit
                f%order(j + 1) = f%order(j)
                j = j - 1
            end do
            f%order(j + 1) = keep
        end do
        do i = 3, f%values
            f%low(i) = 1
            f%high(i) = 2
            do j = 1, i - 1
                if (f%x(j) < f%x(i) .and. f%x(j) > f%x(f%low(i))) f%low(i) = j
                if (f%x(j) > f%x(i) .and. f%x(j) < f%x(f%high(i))) f%high(i) = j
            end do
        end do
    end subroutine arrange_floor

    subroutine read_codebook(self, book, remaining, error)
        type(vorbis_stream), intent(inout) :: self
        type(codebook), intent(out) :: book
        integer(int64), intent(inout) :: remaining
        character(len=:), allocatable, intent(inout) :: error

        integer, allocatable :: lengths(:), multiplicands(:)
        integer :: i, j, current, length, run, lookup, value_bits, lookup_values, divisor, offset
        integer :: status
        integer(int64) :: work_bytes, vector_bytes
        real(c_float) :: minimum, delta, last
        logical :: sparse, sequence

        if (bits(self, 24) /= 5653314) then
            error = "Einrichtung ungültig (Kennung eines Codebuchs)"
            return
        end if
        book%dimensions = bits(self, 16)
        book%entries = bits(self, 24)
        if (book%entries < 1 .or. book%entries > 1048576 .or. self%past_end) then
            error = "Einrichtung ungültig (leeres oder übergroßes Codebuch)"
            return
        end if
        work_bytes = INTEGER_BYTES * book%entries
        if (work_bytes > remaining) then
            error = "Speichergrenze für Vorbis-Codebücher erreicht"
            return
        end if
        allocate (lengths(book%entries), stat=status)
        if (status /= 0) then
            error = "Kein Speicher für Vorbis-Codebücher"
            return
        end if
        lengths = 0
        if (bits(self, 1) == 0) then
            sparse = bits(self, 1) == 1
            do i = 1, book%entries
                if (sparse) then
                    if (bits(self, 1) == 1) lengths(i) = bits(self, 5) + 1
                else
                    lengths(i) = bits(self, 5) + 1
                end if
            end do
        else
            ! Geordnet: Längen steigen, je Länge steht die Zahl der Einträge da.
            current = 0
            length = bits(self, 5) + 1
            do while (current < book%entries)
                run = bits(self, ilog(book%entries - current))
                if (run < 0 .or. current + run > book%entries .or. length > 32 .or. self%past_end) then
                    error = "Einrichtung ungültig (Längen eines Codebuchs)"
                    return
                end if
                lengths(current + 1:current + run) = length
                current = current + run
                length = length + 1
            end do
        end if
        if (self%past_end) then
            error = "Einrichtung abgeschnitten"
            return
        end if
        call build_tree(book, lengths, remaining - work_bytes, error)
        if (len(error) > 0) return
        remaining = remaining - size(book%tree, kind=int64) * INTEGER_BYTES
        deallocate (lengths)

        lookup = bits(self, 4)
        if (lookup == 0) return
        if (lookup > 2 .or. book%dimensions < 1) then
            error = "Einrichtung ungültig (Art der Vektoren eines Codebuchs)"
            return
        end if
        minimum = unpack_float(bits(self, 32))
        delta = unpack_float(bits(self, 32))
        value_bits = bits(self, 4) + 1
        sequence = bits(self, 1) == 1
        if (lookup == 1) then
            ! Die größte Zahl, deren Potenz mit der Dimension noch in die Zahl der Einträge passt.
            lookup_values = int(real(book%entries)**(1.0 / real(book%dimensions)))
            do while (real(lookup_values + 1, kind(1.0d0))**book%dimensions <= real(book%entries, kind(1.0d0)))
                lookup_values = lookup_values + 1
            end do
            do while (lookup_values > 1 .and. real(lookup_values, kind(1.0d0))**book%dimensions > real(book%entries, kind(1.0d0)))
                lookup_values = lookup_values - 1
            end do
        else
            if (int(book%entries, int64) * book%dimensions > 4194304_int64) then
                error = "Einrichtung ungültig (Codebuch zu groß)"
                return
            end if
            lookup_values = book%entries * book%dimensions
        end if
        if (int(book%entries, int64) * book%dimensions > 4194304_int64) then
            error = "Einrichtung ungültig (Codebuch zu groß)"
            return
        end if
        vector_bytes = FLOAT_BYTES * book%dimensions * book%entries
        if (INTEGER_BYTES * lookup_values + vector_bytes > remaining) then
            error = "Speichergrenze für Vorbis-Codebücher erreicht"
            return
        end if
        allocate (multiplicands(lookup_values), stat=status)
        if (status /= 0) then
            error = "Kein Speicher für Vorbis-Codebücher"
            return
        end if
        do i = 1, lookup_values
            multiplicands(i) = bits(self, value_bits)
        end do
        if (self%past_end) then
            error = "Einrichtung abgeschnitten"
            return
        end if
        allocate (book%vectors(book%dimensions, book%entries), stat=status)
        if (status /= 0) then
            error = "Kein Speicher für Vorbis-Codebücher"
            return
        end if
        remaining = remaining - vector_bytes
        do i = 1, book%entries
            last = 0.0_c_float
            divisor = 1
            do j = 1, book%dimensions
                if (lookup == 1) then
                    offset = mod((i - 1) / divisor, lookup_values)
                    ! Der Teiler wächst nur, solange er in eine Zahl passt; danach ist der Quotient ohnehin 0.
                    if (divisor <= huge(divisor) / max(lookup_values, 1)) then
                        divisor = divisor * lookup_values
                    else
                        divisor = huge(divisor)
                    end if
                else
                    offset = (i - 1) * book%dimensions + j - 1
                end if
                book%vectors(j, i) = real(multiplicands(offset + 1), c_float) * delta + minimum + last
                if (sequence) last = book%vectors(j, i)
            end do
        end do
    end subroutine read_codebook

    ! Baut aus den Längen der Codewörter den Baum: Jeder Eintrag bekommt in seiner Reihenfolge das kleinste noch
    ! freie Codewort seiner Länge, wie die Spezifikation es festlegt.
    subroutine build_tree(book, lengths, budget, error)
        type(codebook), intent(inout) :: book
        integer, intent(in) :: lengths(:)
        integer(int64), intent(in) :: budget
        character(len=:), allocatable, intent(inout) :: error

        integer(int64) :: available(32), code
        integer, allocatable :: more(:, :)
        integer :: i, z, y, nodes, node, position, branch, used, status

        if (128 * INTEGER_BYTES > budget) then
            error = "Speichergrenze für Vorbis-Codebücher erreicht"
            return
        end if
        allocate (book%tree(2, 64), stat=status)
        if (status /= 0) then
            error = "Kein Speicher für Vorbis-Codebücher"
            return
        end if
        book%tree = 0
        nodes = 1
        available = 0
        used = 0
        do i = 1, size(lengths)
            if (lengths(i) == 0) cycle
            used = used + 1
            if (used == 1) then
                code = 0
                do y = 1, lengths(i)
                    available(y) = shiftl(1_int64, 32 - y)
                end do
            else
                z = lengths(i)
                do while (z > 0)
                    if (available(z) /= 0) exit
                    z = z - 1
                end do
                if (z == 0) then
                    error = "Einrichtung ungültig (Codebuch mit zu vielen Codewörtern)"
                    return
                end if
                code = available(z)
                available(z) = 0
                do y = lengths(i), z + 1, -1
                    available(y) = code + shiftl(1_int64, 32 - y)
                end do
            end if
            ! Das Codewort sind die obersten Bits von code, das höchste zuerst gelesen.
            node = 1
            do position = 1, lengths(i)
                branch = merge(2, 1, btest(code, 32 - position))
                if (position == lengths(i)) then
                    book%tree(branch, node) = -i
                else
                    if (book%tree(branch, node) <= 0) then
                        if (nodes == size(book%tree, 2)) then
                            if (6_int64 * nodes * INTEGER_BYTES > budget) then
                                error = "Speichergrenze für Vorbis-Codebücher erreicht"
                                return
                            end if
                            allocate (more(2, 2 * nodes), stat=status)
                            if (status /= 0) then
                                error = "Kein Speicher für Vorbis-Codebücher"
                                return
                            end if
                            more = 0
                            more(:, :nodes) = book%tree
                            call move_alloc(more, book%tree)
                        end if
                        nodes = nodes + 1
                        book%tree(branch, node) = nodes
                    end if
                    node = book%tree(branch, node)
                end if
            end do
        end do
    end subroutine build_tree

    ! Gleitkommazahl im Format der Vorbis-Codebücher: 21 Bit Mantisse, 10 Bit Exponent, Vorzeichen.
    pure function unpack_float(raw) result(value)
        integer, intent(in) :: raw
        real(c_float) :: value

        integer :: mantissa, exponent

        mantissa = iand(raw, 2097151)
        exponent = iand(shiftr(raw, 21), 1023)
        if (raw < 0) mantissa = -mantissa
        value = real(real(mantissa, kind(1.0d0)) * 2.0d0**(exponent - 788), c_float)
    end function unpack_float

    ! Liest ein Codewort des Buchs und liefert die Nummer seines Eintrags ab 1; 0, wenn das Paket endet oder die
    ! Bits kein Codewort sind.
    function decode_entry(self, book) result(entry)
        type(vorbis_stream), intent(inout) :: self
        type(codebook), intent(in) :: book
        integer :: entry

        integer :: node, step

        entry = 0
        node = 1
        do step = 1, 33
            node = book%tree(bits(self, 1) + 1, node)
            if (self%past_end .or. node == 0) return
            if (node < 0) then
                entry = -node
                return
            end if
        end do
    end function decode_entry

    ! --- Ton ---

    ! Rechnet Fensterflanken und die Tabellen der inversen MDCT für beide Blockgrößen.
    subroutine prepare_transforms(self)
        type(vorbis_stream), intent(inout) :: self

        integer :: which, half, quarter, i
        real(c_float) :: inner

        half = self%blocksize(2) / 2
        if (allocated(self%slope)) deallocate (self%slope, self%before, self%after, self%roots)
        allocate (self%slope(half, 2), self%before(half / 2, 2), self%after(half / 2, 2), self%roots(half / 4, 2))
        do which = 1, 2
            half = self%blocksize(which) / 2
            quarter = half / 2
            do i = 1, half
                inner = sin((real(i, c_float) - 0.5_c_float) / real(half, c_float) * 0.5_c_float * PI)
                self%slope(i, which) = sin(0.5_c_float * PI * inner * inner)
            end do
            do i = 0, quarter - 1
                self%before(i + 1, which) = exp(cmplx(0.0_c_float, -PI * real(4 * i + 1, c_float) / real(4 * half, c_float), c_float))
                self%after(i + 1, which) = exp(cmplx(0.0_c_float, -PI * real(i, c_float) / real(half, c_float), c_float))
            end do
            do i = 0, quarter / 2 - 1
                self%roots(i + 1, which) = exp(cmplx(0.0_c_float, -2.0_c_float * PI * real(i, c_float) / real(quarter, c_float), c_float))
            end do
        end do
    end subroutine prepare_transforms

    ! Entpackt das Paket in self%packet. count: Abtastwerte je Kanal in pcm (0 beim ersten Block eines Stroms),
    ! oder -1, wenn das Paket kein gültiger Block ist.
    subroutine decode_packet(self, pcm, count)
        type(vorbis_stream), intent(inout) :: self
        real(c_float), intent(inout) :: pcm(:, :)
        integer, intent(out) :: count

        real(c_float), allocatable :: spectrum(:, :), curve(:, :), block(:)
        logical :: silent(MAX_CHANNELS), skip(MAX_CHANNELS), long, previous_long, next_long
        integer :: mode, which, n, half, channel, step, submap, members(MAX_CHANNELS), member_count
        integer :: left_start, left_length, right_start, right_length, left_kind, right_kind, i, old, offset, place
        real(c_float) :: magnitude, angle

        count = -1
        if (bits(self, 1) /= 0) return
        mode = bits(self, ilog(size(self%modes) - 1)) + 1
        if (mode > size(self%modes) .or. self%past_end) return
        long = self%modes(mode)%long
        which = merge(2, 1, long)
        n = self%blocksize(which)
        half = n / 2
        previous_long = .true.
        next_long = .true.
        if (long) then
            previous_long = bits(self, 1) == 1
            next_long = bits(self, 1) == 1
        end if
        if (self%past_end) return

        allocate (spectrum(half, self%channels), curve(half, self%channels), block(n))
        spectrum = 0.0_c_float
        associate (map => self%mappings(self%modes(mode)%mapping))
            ! Je Kanal die Hüllkurve.
            do channel = 1, self%channels
                call decode_floor(self, self%floors(map%submap_floor(map%mux(channel))), half, curve(:, channel), silent(channel))
            end do
            ! Gekoppelte Kanäle brauchen beide ihr Residuum, sobald einer nicht stumm ist.
            skip = silent
            do step = 1, map%coupling_steps
                if (.not. (skip(map%magnitude(step)) .and. skip(map%angle(step)))) then
                    skip(map%magnitude(step)) = .false.
                    skip(map%angle(step)) = .false.
                end if
            end do
            do submap = 1, map%submaps
                member_count = 0
                do channel = 1, self%channels
                    if (map%mux(channel) /= submap) cycle
                    member_count = member_count + 1
                    members(member_count) = channel
                end do
                if (member_count > 0) call decode_residue(self, self%residues(map%submap_residue(submap)), half, &
                                                          members(:member_count), skip, spectrum)
            end do
            ! Kopplung auflösen: aus Betrag und Winkel wieder zwei Kanäle.
            do step = map%coupling_steps, 1, -1
                do i = 1, half
                    magnitude = spectrum(i, map%magnitude(step))
                    angle = spectrum(i, map%angle(step))
                    if (magnitude > 0.0_c_float) then
                        if (angle > 0.0_c_float) then
                            spectrum(i, map%angle(step)) = magnitude - angle
                        else
                            spectrum(i, map%angle(step)) = magnitude
                            spectrum(i, map%magnitude(step)) = magnitude + angle
                        end if
                    else
                        if (angle > 0.0_c_float) then
                            spectrum(i, map%angle(step)) = magnitude + angle
                        else
                            spectrum(i, map%angle(step)) = magnitude
                            spectrum(i, map%magnitude(step)) = magnitude - angle
                        end if
                    end if
                end do
            end do
        end associate

        ! Fenster: Neben einem kurzen Block hat ein langer eine kurze Flanke in der Mitte seiner Hälfte.
        left_kind = merge(2, 1, long .and. previous_long)
        right_kind = merge(2, 1, long .and. next_long)
        left_length = self%blocksize(left_kind) / 2
        right_length = self%blocksize(right_kind) / 2
        left_start = n / 4 - left_length / 2
        right_start = 3 * n / 4 - right_length / 2

        old = self%overlap_length
        count = 0
        if (old > 0) count = old / 2 + half / 2
        do channel = 1, self%channels
            if (silent(channel)) then
                block = 0.0_c_float
            else
                spectrum(:, channel) = spectrum(:, channel) * curve(:, channel)
                call inverse_mdct(self, which, spectrum(:, channel), block)
                block(:left_start) = 0.0_c_float
                block(left_start + 1:left_start + left_length) = block(left_start + 1:left_start + left_length) &
                                                                 * self%slope(:left_length, left_kind)
                block(right_start + 1:right_start + right_length) = block(right_start + 1:right_start + right_length) &
                                                                    * self%slope(right_length:1:-1, right_kind)
                block(right_start + right_length + 1:) = 0.0_c_float
                ! Eine kaputte Datei kann Unsinn ergeben (Werte ohne Ende oder weit über jedem Pegel): dann Stille.
                if (.not. all(abs(block) < WILD)) block = 0.0_c_float
            end if
            ! Vom Mittelpunkt des vorigen Blocks bis zum Mittelpunkt dieses: Die Hälften überlappen so, dass ihre
            ! Flanken aufeinanderliegen.
            place = STANDARD_PLACE(channel, self%channels)
            if (old > 0) then
                if (old >= half) then
                    offset = old / 2 - half / 2
                    pcm(place, :offset) = self%overlap(:offset, channel)
                    pcm(place, offset + 1:offset + half) = self%overlap(offset + 1:offset + half, channel) + block(:half)
                else
                    offset = half / 2 - old / 2
                    pcm(place, :old) = self%overlap(:old, channel) + block(offset + 1:offset + old)
                    pcm(place, old + 1:count) = block(offset + old + 1:half)
                end if
            end if
            self%overlap(:half, channel) = block(half + 1:)
        end do
        self%overlap_length = half
    end subroutine decode_packet

    ! Hüllkurve eines Kanals (Floor vom Typ 1): Stützstellen aus dem Paket, dazwischen Geraden, alles in Dezibel;
    ! curve bekommt die Faktoren für die ersten half Frequenzen. silent: Der Kanal hat in diesem Block keinen Ton.
    subroutine decode_floor(self, f, half, curve, silent)
        type(vorbis_stream), intent(inout) :: self
        type(floor_setup), intent(in) :: f
        integer, intent(in) :: half
        real(c_float), intent(out) :: curve(:)
        logical, intent(out) :: silent

        integer, parameter :: RANGES(4) = [256, 128, 86, 64]
        integer :: y(MAX_FLOOR_VALUES), final(MAX_FLOOR_VALUES), heights(half)
        logical :: used(MAX_FLOOR_VALUES)
        integer :: range, offset, partition, class, dimensions, class_bits, selector, book, j, i, predicted, value
        integer :: high_room, low_room, room, at, low_x, low_y, high_x, high_y, entry

        curve = 0.0_c_float
        silent = .true.
        if (bits(self, 1) == 0 .or. self%past_end) return
        range = RANGES(f%multiplier)
        y = 0
        y(1) = bits(self, ilog(range - 1))
        y(2) = bits(self, ilog(range - 1))
        offset = 2
        do partition = 1, f%partitions
            class = f%partition_class(partition)
            dimensions = f%class_dimensions(class)
            class_bits = f%class_subclasses(class)
            selector = 0
            if (class_bits > 0) then
                entry = decode_entry(self, self%books(f%class_masterbook(class)))
                if (entry == 0) return
                selector = entry - 1
            end if
            do j = 1, dimensions
                book = f%subclass_books(iand(selector, 2**class_bits - 1) + 1, class)
                selector = shiftr(selector, class_bits)
                if (book > 0) then
                    entry = decode_entry(self, self%books(book))
                    if (entry == 0) return
                    y(offset + j) = entry - 1
                end if
            end do
            offset = offset + dimensions
        end do
        if (self%past_end) return

        ! Jede Stützstelle steht als Abweichung von der Geraden zwischen ihren Nachbarn.
        used = .false.
        used(1:2) = .true.
        final(1:2) = y(1:2)
        do i = 3, f%values
            predicted = point_on_line(f%x(f%low(i)), final(f%low(i)), f%x(f%high(i)), final(f%high(i)), f%x(i))
            value = y(i)
            high_room = range - predicted
            low_room = predicted
            room = 2 * min(high_room, low_room)
            if (value /= 0) then
                used(f%low(i)) = .true.
                used(f%high(i)) = .true.
                used(i) = .true.
                if (value >= room) then
                    if (high_room > low_room) then
                        final(i) = value - low_room + predicted
                    else
                        final(i) = predicted - value + high_room - 1
                    end if
                else if (mod(value, 2) == 1) then
                    final(i) = predicted - (value + 1) / 2
                else
                    final(i) = predicted + value / 2
                end if
            else
                final(i) = predicted
            end if
        end do

        ! Geraden von Stützstelle zu Stützstelle, nach x geordnet.
        heights = 0
        low_x = 0
        low_y = final(f%order(1)) * f%multiplier
        high_x = 0
        high_y = low_y
        do i = 2, f%values
            at = f%order(i)
            if (.not. used(at)) cycle
            high_y = final(at) * f%multiplier
            high_x = f%x(at)
            call draw_line(low_x, low_y, high_x, high_y, heights)
            low_x = high_x
            low_y = high_y
        end do
        if (high_x < half) call draw_line(high_x, high_y, half, high_y, heights)
        do i = 1, half
            ! Höhe in Schritten von 140/256 Dezibel unter dem vollen Pegel.
            curve(i) = 10.0_c_float**(0.05_c_float * 0.546875_c_float * real(min(max(heights(i), 0), 255) - 255, c_float))
        end do
        silent = .false.
    end subroutine decode_floor

    pure function point_on_line(x0, y0, x1, y1, x) result(y)
        integer, intent(in) :: x0, y0, x1, y1, x
        integer :: y

        integer(int64) :: dy, adx, offset

        ! In 64 Bit: Kaputte Dateien bringen Höhen, deren Produkt mit dem Abstand sonst überläuft.
        dy = int(y1, int64) - int(y0, int64)
        adx = max(x1 - x0, 1)
        offset = abs(dy) * int(x - x0, int64) / adx
        y = int(min(max(merge(y0 - offset, y0 + offset, dy < 0), -1000000_int64), 1000000_int64))
    end function point_on_line

    ! Trägt die Gerade von (x0, y0) bis vor (x1, y1) in heights ein (Stelle x steht in heights(x + 1)), in ganzen
    ! Schritten, wie die Spezifikation sie vorgibt.
    pure subroutine draw_line(x0, y0, x1, y1, heights)
        integer, intent(in) :: x0, y0, x1, y1
        integer, intent(inout) :: heights(:)

        integer :: dy, adx, ady, base, x, y, err, sy

        if (x1 <= x0) return
        dy = y1 - y0
        adx = x1 - x0
        base = dy / adx
        ady = abs(dy) - abs(base) * adx
        sy = merge(base - 1, base + 1, dy < 0)
        y = y0
        err = 0
        if (x0 < size(heights)) heights(x0 + 1) = y
        do x = x0 + 1, min(x1, size(heights)) - 1
            err = err + ady
            if (err >= adx) then
                err = err - adx
                y = y + sy
            else
                y = y + base
            end if
            heights(x + 1) = y
        end do
    end subroutine draw_line

    ! Residuum der Kanäle members: Vektoren aus Codebüchern, in Abschnitten und bis zu acht Durchgängen, addiert in
    ! spectrum. skip: Kanäle, die nichts bekommen. Beim Typ 2 stehen alle Kanäle verschränkt in einem Vektor.
    subroutine decode_residue(self, r, half, members, skip, spectrum)
        type(vorbis_stream), intent(inout) :: self
        type(residue_setup), intent(in) :: r
        integer, intent(in) :: half, members(:)
        logical, intent(in) :: skip(:)
        real(c_float), intent(inout) :: spectrum(:, :)

        real(c_float), allocatable :: mixed(:, :)
        integer, allocatable :: classes(:, :)
        logical :: quiet(size(members))
        integer :: vectors, length, first, last, words, partitions, pass, partition, v, i, value, book, entry, at, k, m
        integer :: per_word

        do v = 1, size(members)
            quiet(v) = skip(members(v))
        end do
        if (r%kind == 2) then
            ! Ein gemeinsamer Vektor; er entfällt nur, wenn alle Kanäle stumm sind.
            if (all(quiet)) return
            vectors = 1
            length = half * size(members)
            allocate (mixed(length, 1))
            mixed = 0.0_c_float
            quiet(1) = .false.
        else
            vectors = size(members)
            length = half
        end if
        first = min(r%begin, length)
        last = min(r%finish, length)
        words = self%books(r%classbook)%dimensions
        partitions = (last - first) / r%partition_size
        if (partitions <= 0) return
        allocate (classes(partitions + words, vectors))
        classes = 1

        passes: do pass = 1, 8
            partition = 0
            do while (partition < partitions)
                if (pass == 1) then
                    ! Welche Klasse jeder Abschnitt hat: mehrere je Codewort, als Ziffern einer Zahl.
                    do v = 1, vectors
                        if (quiet(v)) cycle
                        entry = decode_entry(self, self%books(r%classbook))
                        if (entry == 0) exit passes
                        value = entry - 1
                        do i = words, 1, -1
                            classes(partition + i, v) = mod(value, r%classifications) + 1
                            value = value / r%classifications
                        end do
                    end do
                end if
                per_word = 0
                do while (per_word < words .and. partition < partitions)
                    do v = 1, vectors
                        if (quiet(v)) cycle
                        book = r%books(pass, classes(partition + 1, v))
                        if (book == 0) cycle
                        at = first + partition * r%partition_size
                        associate (table => self%books(book))
                            if (r%kind == 0) then
                                ! Die Zahlen eines Vektors liegen im Abschnitt verteilt, nicht hintereinander.
                                m = r%partition_size / table%dimensions
                                do i = 1, m
                                    entry = decode_entry(self, table)
                                    if (entry == 0) exit passes
                                    do k = 1, table%dimensions
                                        call add(v, at + i + (k - 1) * m, table%vectors(k, entry))
                                    end do
                                end do
                            else
                                i = 0
                                do while (i < r%partition_size)
                                    entry = decode_entry(self, table)
                                    if (entry == 0) exit passes
                                    do k = 1, table%dimensions
                                        if (i + k > r%partition_size) exit
                                        call add(v, at + i + k, table%vectors(k, entry))
                                    end do
                                    i = i + table%dimensions
                                end do
                            end if
                        end associate
                    end do
                    partition = partition + 1
                    per_word = per_word + 1
                end do
            end do
        end do passes

        if (r%kind == 2) then
            do v = 1, size(members)
                spectrum(:, members(v)) = spectrum(:, members(v)) + mixed(v::size(members), 1)
            end do
        end if

    contains

        subroutine add(vector, place, amount)
            integer, intent(in) :: vector, place
            real(c_float), intent(in) :: amount

            if (place < 1 .or. place > length) return
            if (r%kind == 2) then
                mixed(place, 1) = mixed(place, 1) + amount
            else
                spectrum(place, members(vector)) = spectrum(place, members(vector)) + amount
            end if
        end subroutine add

    end subroutine decode_residue

    ! Inverse MDCT: aus den n/2 Frequenzen in spectrum die n Abtastwerte in block, über eine schnelle
    ! Fourier-Transformation mit n/4 Punkten (erst die DCT vom Typ 4, deren Ergebnis die MDCT gespiegelt enthält).
    subroutine inverse_mdct(self, which, spectrum, block)
        type(vorbis_stream), intent(in) :: self
        integer, intent(in) :: which
        real(c_float), intent(in) :: spectrum(:)
        real(c_float), intent(out) :: block(:)

        complex(c_float) :: work(size(spectrum) / 2), swap, twist
        real(c_float) :: turned(size(spectrum))
        integer :: half, quarter, i, j, k, span, step

        half = size(spectrum)
        quarter = half / 2
        do i = 0, quarter - 1
            work(i + 1) = cmplx(spectrum(2 * i + 1), spectrum(half - 2 * i), c_float) * self%before(i + 1, which)
        end do
        ! Fourier-Transformation an Ort und Stelle: erst die Plätze nach gespiegelten Bits tauschen.
        j = 0
        do i = 0, quarter - 2
            if (i < j) then
                swap = work(i + 1)
                work(i + 1) = work(j + 1)
                work(j + 1) = swap
            end if
            k = quarter / 2
            do while (k >= 1 .and. j >= k)
                j = j - k
                k = k / 2
            end do
            j = j + k
        end do
        span = 1
        do while (span < quarter)
            step = quarter / (2 * span)
            do i = 0, quarter - 1, 2 * span
                do k = 0, span - 1
                    twist = self%roots(k * step + 1, which) * work(i + k + span + 1)
                    work(i + k + span + 1) = work(i + k + 1) - twist
                    work(i + k + 1) = work(i + k + 1) + twist
                end do
            end do
            span = 2 * span
        end do
        do i = 0, quarter - 1
            work(i + 1) = work(i + 1) * self%after(i + 1, which)
            turned(2 * i + 1) = real(work(i + 1))
            turned(half - 2 * i) = -aimag(work(i + 1))
        end do
        ! Die n Werte der MDCT sind die halb so vielen der DCT, verschoben und gespiegelt.
        block(:quarter) = turned(quarter + 1:)
        block(quarter + 1:quarter + half) = -turned(half:1:-1)
        block(quarter + half + 1:) = -turned(:quarter)
    end subroutine inverse_mdct

end module vorbis
