! Vorrat der Animationsbibliotheken. Eine Ablaufquelle (eine glb, die Abläufe für viele Modelle trägt) wird je
! Lauf einmal gelesen: nur Gerüst, Abläufe und Ereignisse, kein Netz, keine Textur (glTF-Lader mit clips_only). Das
! Gerüst bleibt hier; beim Bau eines Modells legt merge_source (src/scene/clip_sources.f90) Kopien der passenden Abläufe
! auf dessen Knoten. So teilen viele Modelle das Lesen, aber nicht die Kanäle: Hülle, Scharniere, Spielstand und Abzug
! sehen gewöhnliche Abläufe des Modells.
!
! Zuordnung: model_cache%set_clip_sources (aus den Modellregeln des Skripts, vor dem Laden).
module clip_library
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: animation, only: clip, rig, NODE_NAME_LENGTH
    use :: clip_sources, only: clip_report, map_source, source_name_of, source_motion_root
    use :: clip_edits, only: clip_edit, clip_edit_event, clip_edit_report, apply_clip_edits, mirror_rule, clip_edit_offset, &
        clip_edit_curve
    use :: files, only: file_signature
    use :: model_reader, only: load_model_file
    use :: model_source, only: source_model
    implicit none
    private

    public :: clip_library_cache, CLIP_SOURCE_LIMIT, rig_signature, hash_int

    ! So viele Quellen nennt eine .model höchstens (jede Zeile eine; mehr ist ein Fehler des Lesers).
    integer, parameter :: CLIP_SOURCE_LIMIT = 64
    ! So viele Zeilen meldet der Vorrat je Lauf; danach steht eine Summe.
    integer, parameter :: TOLD_LIMIT = 20

    ! Eine Quelle, wie sie eine .model nennt: Pfad, Name (Dateiname ohne Endung, vom Leser) und ob alle Orte gelten.
    type :: clip_source_spec
        character(len=:), allocatable :: path
        character(len=:), allocatable :: name
        logical :: positions_all = .false.
    end type clip_source_spec

    ! Eine gelesene Quelle: das Gerüst mit Abläufen und Ereignissen, oder der Grund, warum es nicht ging.
    type :: clip_library_entry
        character(len=:), allocatable :: path
        type(rig), allocatable :: skeleton
        integer(int64) :: signature = -1
        logical :: failed = .false.
        character(len=:), allocatable :: error
        logical :: told = .false.
        ! Kennzahl der Nachbesserungen (<Quelle>.clips), mit denen das Gerüst gelesen wurde; 0 ohne.
        integer(int64) :: edit_hash = 0
        ! Wurzel der Bewegung nach den Nachbesserungen ohne Kanäle aus der Ruhelage (−1: nicht bestimmt).
        integer :: motion_root = -1
    end type clip_library_entry

    ! Die Nachbesserungen einer Datei mit Abläufen (aus <Quelle>.clips, vom Skript vor dem Laden gemeldet) und
    ! ihre Kennzahl; ein neuer Stand hat eine andere Kennzahl, daran erkennen Vorrat und Neuladen ihn.
    type :: clip_edit_list
        character(len=:), allocatable :: path
        type(clip_edit), allocatable :: edits(:)
        integer(int64) :: hash = 0
        integer(int64) :: told_hash = 0
        ! Namensregeln der Zeile mirror-names (leer: die eingebauten) und der Bericht des letzten Anwendens (für
        ! den Editor: abgelehnte Paare in der Statuszeile; leer, wenn alles passte).
        type(mirror_rule), allocatable :: mirror_rules(:)
        character(len=:), allocatable :: last_report
    end type clip_edit_list

    type :: clip_source_list
        character(len=:), allocatable :: model
        type(clip_source_spec), allocatable :: sources(:)
        ! Kennzahl der eigenen Nachbesserungen, mit der das Modell zuletzt gebaut wurde.
        integer(int64) :: built_edits = 0
        ! Kennzahl der Quellen (Datei und Nachbesserungen), mit denen das Modell zuletzt gebaut wurde. Teilen zwei
        ! Modelle eine Quelle, liest das erste Neubauen sie neu; das zweite erkennt den neuen Stand hieran.
        integer(int64) :: built_sources = 0
    end type clip_source_list

    ! Ein einmal zugeordneter Satz Abläufe für eine Quelle und ein Gerüst (Signature): Kanäle, Ereignisse und Dauer
    ! gehören hier und werden von allen Modellen mit demselben Gerüst geteilt.
    type :: clip_mapped_set
        character(len=:), allocatable :: path
        ! Kennung für die Freigabe: Jeder Ablauf, der diesen Satz teilt, trägt sie (clip%shared_set).
        integer :: id = 0
        integer(int64) :: signature = 0
        integer(int64) :: source_signature = -1
        integer(int64) :: edit_hash = 0
        integer(int64) :: generation = 0
        logical :: positions_all = .false.
        type(clip), allocatable :: clips(:)
        type(clip_report) :: report
        logical :: report_told = .false.
    end type clip_mapped_set

    ! Ein Platz in der Zuordnungstabelle; der Zeiger bleibt gültig, wenn die Tabelle wächst (move_alloc bewegt nur die
    ! Verweise, nicht die Ziele).
    type :: mapped_slot
        type(clip_mapped_set), pointer :: data => null()
    end type mapped_slot

    type :: clip_library_cache
        private
        type(clip_library_entry), allocatable :: entries(:)
        type(clip_source_list), allocatable :: models(:)
        type(mapped_slot), allocatable :: mapped(:)
        type(clip_edit_list), allocatable :: edit_lists(:)
        integer :: reads = 0
        integer :: next_id = 0
        integer :: hits = 0
        integer :: applied = 0
        integer :: failed = 0
        integer :: told_lines = 0
        ! Kennzahlen der schon gesagten Berichte (Quelle, Modell, Text): Ein Neubau ordnet die Quelle neu zu, sagt aber
        ! nichts Neues; der Editor baut nach jedem Schritt neu (sonst eine Zeile je Neubau).
        integer(int64), allocatable :: told_reports(:)
        ! Zählt Weltleeren und Projektwechsel. Alte Sätze bleiben für Modelle, die noch auf sie zeigen, werden aber
        ! nicht mehr neu zugeordnet (ein anderes Projekt kann dieselben relativen Pfade meinen).
        integer(int64) :: generation = 0
        logical :: limit_noted = .false.
        ! Ob der Vorrat je etwas gelesen oder zugeordnet hat: Der Bericht bleibt dann auch leer stehen (0 Sätze),
        ! statt ganz zu schweigen; das zeigt, dass Weltleeren den Speicher wirklich freigegeben hat.
        logical :: used = .false.
    contains
        procedure :: set_sources
        procedure :: add_source
        procedure :: clear_sources
        procedure :: merge_into
        procedure :: has_sources
        procedure :: forget_all
        procedure :: release_unused_sources
        procedure :: sources_changed
        procedure :: summary
        procedure :: entry_count
        procedure :: read_count
        procedure :: set_count
        procedure :: max_set_id
        procedure :: prune
        procedure :: clear_edits
        procedure :: add_edit
        procedure :: add_edit_event
        procedure :: add_edit_root
        procedure :: add_edit_pace
        procedure :: add_edit_mirror
        procedure :: add_edit_offset
        procedure :: add_edit_curve
        procedure :: set_mirror_names
        procedure :: edit_report
        procedure :: edit_hash
        procedure :: publish_edits
        procedure :: apply_edits
        procedure :: note_built
        procedure :: note_sources
        procedure :: own_edits_changed
    end type clip_library_cache

contains

    ! Ersetzt die Quellen eines Modells (Pfade, Namen, positions_all). Leere Pfade fallen weg; doppelte Pfade werden
    ! einmal genannt und danach übergangen (der Leser der .model lässt sie gar nicht erst zu).
    subroutine set_sources(self, model, paths, names, positions)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model
        character(len=*), intent(in) :: paths(:), names(:)
        logical, intent(in) :: positions(:)

        type(clip_source_spec), allocatable :: built(:)
        type(clip_source_spec), allocatable :: grown(:)
        integer :: i, kept, at

        if (len_trim(model) == 0) return
        at = model_index(self, model, .true.)
        if (at == 0) return
        allocate (built(0))
        do i = 1, size(paths)
            if (len_trim(paths(i)) == 0) cycle
            if (size(built) > 0 .and. duplicate(built, paths(i))) cycle
            allocate (grown(size(built) + 1))
            if (size(built) > 0) grown(:size(built)) = built
            kept = size(built) + 1
            grown(kept)%path = paths(i)
            if (i <= size(names)) then
                if (len_trim(names(i)) > 0) then
                    grown(kept)%name = names(i)
                else
                    grown(kept)%name = source_name_of(paths(i))
                end if
            else
                grown(kept)%name = source_name_of(paths(i))
            end if
            if (i <= size(positions)) then
                grown(kept)%positions_all = positions(i)
            else
                grown(kept)%positions_all = .false.
            end if
            call move_alloc(grown, built)
        end do
        call move_alloc(built, self%models(at)%sources)
    end subroutine set_sources

    ! Eine Quelle an ein Modell anhängen (Reihenfolge = Vorrang). Dieselbe Quelle noch einmal: nichts, sie steht schon.
    subroutine add_source(self, model, path, name, positions_all)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model, path, name
        logical, intent(in) :: positions_all

        integer :: at, count
        type(clip_source_spec), allocatable :: grown(:)

        if (len_trim(model) == 0) return
        if (len_trim(path) == 0) return
        at = model_index(self, model, .true.)
        if (at == 0) return
        if (allocated(self%models(at)%sources)) then
            if (duplicate(self%models(at)%sources, path)) return
        end if
        if (allocated(self%models(at)%sources)) then
            count = size(self%models(at)%sources)
        else
            count = 0
        end if
        if (count >= CLIP_SOURCE_LIMIT) then
            if (.not. self%limit_noted) then
                print '(a, i0, a)', "Animationsquellen: mehr als ", CLIP_SOURCE_LIMIT, &
                    " Quellen an einem Modell; weitere entfallen."
                self%limit_noted = .true.
            end if
            return
        end if
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%models(at)%sources
        grown(count + 1)%path = path
        if (len_trim(name) > 0) then
            grown(count + 1)%name = name
        else
            grown(count + 1)%name = source_name_of(path)
        end if
        grown(count + 1)%positions_all = positions_all
        call move_alloc(grown, self%models(at)%sources)
    end subroutine add_source

    ! Nimmt die Quellen eines Modells heraus (etwa wenn seine .model keine Zeile clips mehr hat).
    subroutine clear_sources(self, model)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model

        integer :: i

        if (.not. allocated(self%models)) return
        do i = 1, size(self%models)
            if (self%models(i)%model == model) then
                if (allocated(self%models(i)%sources)) deallocate (self%models(i)%sources)
                return
            end if
        end do
    end subroutine clear_sources

    ! Legt die Abläufe aller Quellen des Modells auf target: zugeordnet wird je Quelle und Gerüst einmal, die Modelle
    ! bekommen nur Verweise (type(clip)%shared). Gemeldet wird je Quelle einmal, was nicht passte.
    subroutine merge_into(self, model, target, remember)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model
        type(rig), intent(inout) :: target
        logical, intent(in), optional :: remember

        integer :: at, i, entry, added, dropped
        type(clip_mapped_set), pointer :: data
        logical :: first

        ! Hat eine .model ihre Quelle gewechselt, nennt die alte kein Modell mehr; sie geht beim nächsten Bau frei,
        ! nicht erst beim Weltleeren. Nicht schon in clear_sources: Das Skript nimmt dort die Liste heraus und trägt sie
        ! gleich wieder ein, eine Quelle mit nur einem Modell würde sonst bei jedem Anwenden neu gelesen.
        call self%release_unused_sources()
        at = model_index(self, model, .false.)
        if (at == 0) return
        if (.not. allocated(self%models(at)%sources)) return
        do i = 1, size(self%models(at)%sources)
            entry = library_entry(self, self%models(at)%sources(i)%path)
            if (entry == 0) cycle
            if (self%entries(entry)%failed) then
                self%failed = self%failed + 1
                if (.not. self%entries(entry)%told) then
                    call tell(self, self%entries(entry)%path, "nicht lesbar (" // self%entries(entry)%error // ")")
                    self%entries(entry)%told = .true.
                end if
                cycle
            end if
            data => mapped_for(self, self%models(at)%sources(i), target, first)
            if (.not. associated(data)) cycle
            call append_shared(target, data%clips, data%id, added, dropped)
            self%applied = self%applied + added
            if (dropped > 0) data%report%dropped_clips = data%report%dropped_clips + dropped
            if (.not. data%report_told) then
                call tell_report(self, data%path, model, data%report)
                data%report_told = .true.
            end if
        end do
        if (present(remember)) then
            if (.not. remember) return
        end if
        self%models(at)%built_sources = sources_hash(self, at)
    end subroutine merge_into

    ! Kennzahl der Quellen eines Modells aus Dateikennzahl und Nachbesserungen je Quelle.
    function sources_hash(self, at) result(hash)
        class(clip_library_cache), intent(in) :: self
        integer, intent(in) :: at
        integer(int64) :: hash

        integer :: i

        hash = -3750763034362895579_int64
        if (.not. allocated(self%models(at)%sources)) return
        do i = 1, size(self%models(at)%sources)
            associate (path => self%models(at)%sources(i)%path)
                hash = hash_text(hash, path)
                hash = multiply_64(ieor(hash, file_signature(path)), 1099511628211_int64)
                hash = multiply_64(ieor(hash, self%edit_hash(path)), 1099511628211_int64)
            end associate
        end do
    end function sources_hash

    ! Die zugeordneten Abläufe einer Quelle für dieses Gerüst; beim ersten Mal zuordnen. first sagt, ob der Satz neu
    ! ist (dann wird die Meldung ausgegeben).
    function mapped_for(self, spec, target, first) result(data)
        class(clip_library_cache), intent(inout) :: self
        type(clip_source_spec), intent(in) :: spec
        type(rig), intent(in) :: target
        logical, intent(out) :: first
        type(clip_mapped_set), pointer :: data

        integer :: i, entry, at
        integer(int64) :: signature, source_signature
        type(mapped_slot), allocatable :: grown(:)
        integer :: count

        data => null()
        first = .false.
        entry = library_entry(self, spec%path)
        if (entry == 0) return
        if (self%entries(entry)%failed) return
        signature = rig_signature(target)
        source_signature = self%entries(entry)%signature
        if (allocated(self%mapped)) then
            do i = 1, size(self%mapped)
                if (self%mapped(i)%data%path == spec%path .and. self%mapped(i)%data%signature == signature) then
                    if (self%mapped(i)%data%generation == self%generation) then
                        if (self%mapped(i)%data%source_signature == source_signature .and. &
                            self%mapped(i)%data%edit_hash == self%entries(entry)%edit_hash) then
                            if (self%mapped(i)%data%positions_all .eqv. spec%positions_all) then
                                data => self%mapped(i)%data
                                return
                            end if
                        end if
                    end if
                end if
            end do
            count = size(self%mapped)
        else
            count = 0
        end if
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%mapped
        call move_alloc(grown, self%mapped)
        at = count + 1
        allocate (self%mapped(at)%data)
        data => self%mapped(at)%data
        self%next_id = self%next_id + 1
        self%used = .true.
        data%id = self%next_id
        data%path = spec%path
        data%signature = signature
        data%source_signature = source_signature
        data%edit_hash = self%entries(entry)%edit_hash
        data%generation = self%generation
        data%positions_all = spec%positions_all
        call map_source(self%entries(entry)%skeleton, target, spec%name, spec%positions_all, data%clips, data%report, &
                        self%entries(entry)%motion_root)
        if (.not. spec%positions_all) call note_lost_offsets(self, spec%path, self%entries(entry), data%report)
        first = .true.
    end function mapped_for

    ! Ortsversätze (offset/key mit position) der Nachbesserungen der Quelle an Knoten, die nicht
    ! die Wurzel der Bewegung sind: Mit positions=root übernimmt die Zuordnung ihren Ortskanal nicht; gemeldet statt still.
    subroutine note_lost_offsets(self, path, entry, report)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(clip_library_entry), intent(in) :: entry
        type(clip_report), intent(inout) :: report

        integer :: at, e, k, i
        logical :: seen

        at = edit_index(self, path, .false.)
        if (at == 0) return
        if (.not. allocated(self%edit_lists(at)%edits)) return
        if (.not. allocated(entry%skeleton)) return
        if (.not. allocated(entry%skeleton%names)) return
        do e = 1, size(self%edit_lists(at)%edits)
            associate (edit => self%edit_lists(at)%edits(e))
                if (.not. allocated(edit%offsets)) cycle
                do k = 1, size(edit%offsets)
                    if (all(edit%offsets(k)%position == 0.0_c_float)) cycle
                    if (entry%motion_root > 0) then
                        if (trim(entry%skeleton%names(entry%motion_root)) == edit%offsets(k)%node) cycle
                    end if
                    seen = .false.
                    do i = 1, size(report%lost_names)
                        if (trim(report%lost_names(i)) == edit%offsets(k)%node) seen = .true.
                    end do
                    if (seen) cycle
                    report%lost_offsets = report%lost_offsets + 1
                    do i = 1, size(report%lost_names)
                        if (len_trim(report%lost_names(i)) == 0) then
                            report%lost_names(i) = edit%offsets(k)%node
                            exit
                        end if
                    end do
                end do
            end associate
        end do
        ! Auch im Bericht der Nachbesserungen (model-clip-edits-report, Editor), einmal je Stand.
        if (report%lost_offsets > 0) then
            if (.not. allocated(self%edit_lists(at)%last_report)) self%edit_lists(at)%last_report = ""
            if (index(self%edit_lists(at)%last_report, "positions=all") == 0) then
                if (len(self%edit_lists(at)%last_report) > 0) &
                    self%edit_lists(at)%last_report = self%edit_lists(at)%last_report // "; "
                self%edit_lists(at)%last_report = self%edit_lists(at)%last_report // &
                    integer_text(report%lost_offsets) // " Ortsversätze wirken in der Bibliothek nur mit positions=all" // &
                    names_text(report%lost_names, report%lost_offsets)
            end if
        end if
    end subroutine note_lost_offsets

    ! Hängt die Verweise auf die geteilten Abläufe an das Modell; eigene Abläufe bleiben vorn. Ein Name, den das Modell
    ! schon hat, wird nicht doppelt angelegt.
    subroutine append_shared(target, clips, set_id, added, dropped)
        type(rig), intent(inout) :: target
        type(clip), allocatable, target, intent(in) :: clips(:)
        integer, intent(in) :: set_id
        integer, intent(out) :: added, dropped

        type(clip), allocatable :: grown(:)
        type(clip) :: proxy
        integer :: own, i, at, total

        added = 0
        dropped = 0
        own = 0
        if (allocated(target%clips)) own = size(target%clips)
        total = own
        do i = 1, size(clips)
            if (own > 0) then
                if (taken(target%clips, clips(i)%name)) then
                    dropped = dropped + 1
                    cycle
                end if
            end if
            total = total + 1
        end do
        if (total == own) return
        allocate (grown(total))
        if (own > 0) grown(:own) = target%clips
        at = own
        do i = 1, size(clips)
            if (own > 0) then
                if (taken(target%clips, clips(i)%name)) cycle
            end if
            if (taken(grown(:at), clips(i)%name)) cycle
            at = at + 1
            proxy%name = clips(i)%name
            proxy%source = clips(i)%source
            proxy%duration = clips(i)%duration
            proxy%shared => clips(i)
            proxy%shared_set = set_id
            grown(at) = proxy
            added = added + 1
        end do
        if (at < total) grown = grown(:at)
        call move_alloc(grown, target%clips)
    end subroutine append_shared

    pure function taken(clips, name) result(found)
        type(clip), intent(in) :: clips(:)
        character(len=*), intent(in) :: name
        logical :: found

        integer :: i

        found = .false.
        do i = 1, size(clips)
            if (allocated(clips(i)%name)) then
                if (clips(i)%name == name) then
                    found = .true.
                    return
                end if
            end if
        end do
    end function taken

    ! Eine Signatur des Gerüsts (Namen, Eltern, Ruhelage), damit Modelle mit demselben Knochensatz die Zuordnung teilen.
    ! 64 Bit FNV-1a über die Feldwerte; gleiche Gerüste ergeben gleiche Werte, verschiedene fast sicher nicht.
    pure function rig_signature(given) result(hash)
        type(rig), intent(in) :: given
        integer(int64) :: hash

        integer :: i, k
        character(len=:), allocatable :: name

        hash = -3750763034362895579_int64   ! FNV-Offsetbasis 14695981039346656037 als vorzeichenbehaftete 64 Bit
        hash = hash_int(hash, size(given%parent))
        do i = 1, size(given%parent)
            hash = hash_int(hash, given%parent(i))
        end do
        if (allocated(given%names)) then
            do i = 1, size(given%names)
                name = trim(given%names(i))
                hash = hash_int(hash, len(name))
                do k = 1, len(name)
                    hash = hash_int(hash, iachar(name(k:k)))
                end do
            end do
        end if
        if (allocated(given%translation)) then
            do k = 1, size(given%translation, 2)
                do i = 1, size(given%translation, 1)
                    hash = hash_int(hash, transfer(given%translation(i, k), 0))
                end do
            end do
        end if
        if (allocated(given%rotation)) then
            do k = 1, size(given%rotation, 2)
                do i = 1, size(given%rotation, 1)
                    hash = hash_int(hash, transfer(given%rotation(i, k), 0))
                end do
            end do
        end if
        if (allocated(given%scale)) then
            do k = 1, size(given%scale, 2)
                do i = 1, size(given%scale, 1)
                    hash = hash_int(hash, transfer(given%scale(i, k), 0))
                end do
            end do
        end if
    end function rig_signature

    pure function hash_int(hash, value) result(next)
        integer(int64), intent(in) :: hash
        integer, intent(in) :: value
        integer(int64) :: next

        integer(int64), parameter :: PRIME = 1099511628211_int64

        next = multiply_64(ieor(hash, int(value, int64)), PRIME)
    end function hash_int

    ! FNV-1a rechnet vorzeichenlos modulo 2**64; Fortran kennt keine vorzeichenlose Ganzzahl, und ein Produkt zweier
    ! 64-Bit-Werte verlässt hier jede Zwischengröße (Sanitize meldete „signed integer overflow“ in hash_int). Deshalb
    ! aus vier 16-Bit-Gliedern zusammengesetzt: Jede Stelle summiert höchstens vier Produkte zu je unter 2**32, das
    ! passt in 64 Bit; die Glieder werden mit ior in getrennte Bitfelder gesetzt. Das Ergebnis ist bitgleich zu einer
    ! vorzeichenlosen 64-Bit-Multiplikation.
    pure function multiply_64(a, b) result(product)
        integer(int64), intent(in) :: a, b
        integer(int64) :: product

        integer(int64), parameter :: MASK16 = 65535_int64
        integer(int64) :: limbs_a(4), limbs_b(4), sums(4), limbs(4)

        integer :: i

        do i = 1, 4
            limbs_a(i) = iand(shiftr(a, 16 * (i - 1)), MASK16)
            limbs_b(i) = iand(shiftr(b, 16 * (i - 1)), MASK16)
        end do
        sums(1) = limbs_a(1) * limbs_b(1)
        sums(2) = limbs_a(1) * limbs_b(2) + limbs_a(2) * limbs_b(1)
        sums(3) = limbs_a(1) * limbs_b(3) + limbs_a(2) * limbs_b(2) + limbs_a(3) * limbs_b(1)
        sums(4) = limbs_a(1) * limbs_b(4) + limbs_a(2) * limbs_b(3) + limbs_a(3) * limbs_b(2) + &
                  limbs_a(4) * limbs_b(1)
        do i = 1, 3
            limbs(i) = iand(sums(i), MASK16)
            sums(i + 1) = sums(i + 1) + shiftr(sums(i), 16)
        end do
        limbs(4) = iand(sums(4), MASK16)
        product = ior(ior(limbs(1), shiftl(limbs(2), 16)), ior(shiftl(limbs(3), 32), shiftl(limbs(4), 48)))
    end function multiply_64

    ! Ob ein Modell Quellen nennt (für die Meldung eines Modells ohne Gerüst).
    function has_sources(self, model) result(found)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: model
        logical :: found

        integer :: i

        found = .false.
        if (.not. allocated(self%models)) return
        do i = 1, size(self%models)
            if (self%models(i)%model == model) then
                found = allocated(self%models(i)%sources)
                if (found) found = size(self%models(i)%sources) > 0
                return
            end if
        end do
    end function has_sources

    ! Sucht oder liest eine Quelle. Der Treffer zählt für die Messung; eine fehlende Datei bleibt als Fehler stehen und
    ! wird nicht bei jedem Modell neu versucht.
    function library_entry(self, path) result(at)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer :: at

        integer(int64) :: signature
        integer :: i

        at = 0
        if (len_trim(path) == 0) return
        signature = file_signature(path)
        if (allocated(self%entries)) then
            do i = 1, size(self%entries)
                if (self%entries(i)%path == path) then
                    if (self%entries(i)%signature == signature .and. &
                        self%entries(i)%edit_hash == self%edit_hash(path)) then
                        self%hits = self%hits + 1
                        at = i
                        return
                    end if
                    ! Die Datei hat sich geändert (oder ist neu da): neu lesen.
                    if (allocated(self%entries(i)%skeleton)) deallocate (self%entries(i)%skeleton)
                    self%entries(i)%failed = .false.
                    self%entries(i)%error = ""
                    self%entries(i)%told = .false.
                    call read_entry(self, i, path, signature)
                    at = i
                    return
                end if
            end do
        end if
        call grow_entries(self)
        at = size(self%entries)
        self%entries(at)%path = path
        call read_entry(self, at, path, signature)
    end function library_entry

    ! Liest eine Quelle (nur Gerüst, Abläufe, Ereignisse) in den Platz at und merkt ihre Dateikennzahl.
    subroutine read_entry(self, at, path, signature)
        class(clip_library_cache), intent(inout) :: self
        integer, intent(in) :: at
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: signature

        type(source_model) :: parsed
        character(len=:), allocatable :: error
        logical :: ok

        self%reads = self%reads + 1
        self%used = .true.
        self%entries(at)%signature = signature
        ! Auch ein gescheiterter Eintrag gilt für den Stand der Nachbesserungen, mit dem er gelesen wurde: Sonst sähe
        ! jedes Modell und jedes F6 neben einer .clips die fehlende Quelle als geändert und läse sie neu.
        self%entries(at)%edit_hash = self%edit_hash(path)
        ok = load_model_file(path, parsed, error, clips_only=.true.)
        if (.not. ok) then
            self%entries(at)%failed = .true.
            self%entries(at)%error = error
            return
        end if
        if (.not. allocated(parsed%skeleton)) then
            self%entries(at)%failed = .true.
            self%entries(at)%error = "kein Gerüst mit Abläufen"
            return
        end if
        if (.not. allocated(parsed%skeleton%clips)) then
            self%entries(at)%failed = .true.
            self%entries(at)%error = "keine Abläufe"
            return
        end if
        allocate (self%entries(at)%skeleton, source=parsed%skeleton)
        ! Nachbesserungen gelten an der Quelle, bevor ihre Abläufe einem Modell zugeordnet werden.
        call self%apply_edits(path, self%entries(at)%skeleton)
        ! Wurzel der Bewegung nach den Nachbesserungen (gespiegelte Abläufe zählen mit ihren Partnerknoten), ohne die
        ! Kanäle, die ein Versatz aus der Ruhelage anlegt (from_rest).
        self%entries(at)%motion_root = source_motion_root(self%entries(at)%skeleton)
    end subroutine read_entry

    subroutine grow_entries(self)
        class(clip_library_cache), intent(inout) :: self
        type(clip_library_entry), allocatable :: grown(:)
        integer :: count

        if (allocated(self%entries)) then
            count = size(self%entries)
        else
            count = 0
        end if
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%entries
        call move_alloc(grown, self%entries)
    end subroutine grow_entries

    ! Der Platz eines Modells in der Quellenliste; create legt ihn an.
    function model_index(self, model, create) result(at)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model
        logical, intent(in) :: create
        integer :: at

        type(clip_source_list), allocatable :: grown(:)
        integer :: i, count

        at = 0
        if (allocated(self%models)) then
            do i = 1, size(self%models)
                if (self%models(i)%model == model) then
                    at = i
                    return
                end if
            end do
        end if
        if (.not. create) return
        if (allocated(self%models)) then
            count = size(self%models)
        else
            count = 0
        end if
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%models
        call move_alloc(grown, self%models)
        at = count + 1
        self%models(at)%model = model
    end function model_index

    pure function duplicate(sources, path) result(found)
        type(clip_source_spec), intent(in) :: sources(:)
        character(len=*), intent(in) :: path
        logical :: found

        integer :: i

        found = .false.
        do i = 1, size(sources)
            if (allocated(sources(i)%path)) then
                if (sources(i)%path == path) then
                    found = .true.
                    return
                end if
            end if
        end do
    end function duplicate

    ! Eine Meldung je Quelle, höchstens TOLD_LIMIT Zeilen je Lauf; danach zählt nur noch die Summe.
    subroutine tell_report(self, path, model, report)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, model
        type(clip_report), intent(in) :: report

        character(len=:), allocatable :: text
        integer(int64) :: key

        text = ""
        if (report%clips > 0) then
            text = integer_text(report%clips) // " Abläufe, " // integer_text(report%channels) // " Kanäle übernommen"
        else
            text = "kein Ablauf passte"
        end if
        if (report%missing_nodes > 0) then
            text = text // "; " // integer_text(report%missing_nodes) // " Knochen ohne Gegenstück"
            text = text // names_text(report%missing_names, report%missing_nodes)
        end if
        if (report%duplicate_nodes > 0) then
            text = text // "; " // integer_text(report%duplicate_nodes) // " doppelte Namen"
            text = text // names_text(report%duplicate_names, report%duplicate_nodes)
        end if
        if (report%dropped_clips > 0) text = text // "; " // integer_text(report%dropped_clips) // " Abläufe ausgelassen"
        if (report%rotation_offsets > 0) then
            text = text // "; " // integer_text(report%rotation_offsets) // " Ruhelagen weichen um mehr als 1 Grad ab"
            text = text // names_text(report%offset_names, report%rotation_offsets)
        end if
        if (report%lost_offsets > 0) then
            text = text // "; " // integer_text(report%lost_offsets) // &
                " Ortsversätze der .clips wirken nur mit positions=all (nicht die Wurzel der Bewegung)"
            text = text // names_text(report%lost_names, report%lost_offsets)
        end if
        key = hash_text(hash_text(hash_text(-3750763034362895579_int64, path), model), text)
        if (allocated(self%told_reports)) then
            if (any(self%told_reports == key)) return
            self%told_reports = [self%told_reports, key]
        else
            self%told_reports = [key]
        end if
        call tell(self, path, text, model)
    end subroutine tell_report

    ! Der Anfang der Namen einer Meldung, in Klammern, höchstens vier.
    pure function names_text(names, count) result(text)
        character(len=NODE_NAME_LENGTH), intent(in) :: names(:)
        integer, intent(in) :: count
        character(len=:), allocatable :: text

        integer :: i, shown

        text = ""
        shown = 0
        do i = 1, size(names)
            if (len_trim(names(i)) == 0) cycle
            if (shown == 0) then
                text = " ("
            else
                text = text // ", "
            end if
            text = text // trim(names(i))
            shown = shown + 1
            if (shown == 4) exit
        end do
        if (shown > 0) then
            if (count > shown) text = text // ", ..."
            text = text // ")"
        end if
    end function names_text

    ! Eine Zeile, höchstens TOLD_LIMIT je Lauf; wer einmal melden will, merkt sich das beim Aufrufer.
    subroutine tell(self, path, text, model)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, text
        character(len=*), intent(in), optional :: model

        self%told_lines = self%told_lines + 1
        if (self%told_lines <= TOLD_LIMIT) then
            if (present(model)) then
                print '(a)', "Animationsquelle " // path // " (für " // model // "): " // text
            else
                print '(a)', "Animationsquelle " // path // ": " // text
            end if
        else if (self%told_lines == TOLD_LIMIT + 1) then
            print '(a)', "Animationsquelle: weitere Meldungen unterdrückt."
        end if
    end subroutine tell

    ! Weltleeren und Projektwechsel: Quellen und gelesene Gerüste gelten nicht mehr. Die einmal zugeordneten Sätze
    ! bleiben: Modelle, die noch auf sie zeigen, verlieren so nicht ihren Speicher; sie kosten nur einmal je Lauf.
    ! Die gelesenen Quellen gehen mit, sobald kein Modell mehr eine nennt (release_unused_sources): Sonst wüchse der
    ! Vorrat beim Wechsel durch Projekte mit verschiedenen Quellpfaden für immer.
    subroutine forget_all(self)
        class(clip_library_cache), intent(inout) :: self

        if (allocated(self%models)) deallocate (self%models)
        if (allocated(self%edit_lists)) deallocate (self%edit_lists)
        self%generation = self%generation + 1
        self%reads = 0
        self%hits = 0
        self%applied = 0
        self%failed = 0
        self%told_lines = 0
        if (allocated(self%told_reports)) deallocate (self%told_reports)
        self%limit_noted = .false.
        call self%release_unused_sources()
    end subroutine forget_all

    ! Gibt gelesene Quellen frei, die kein Modell mehr in seiner Quellenliste nennt. Die zugeordneten Sätze bleiben
    ! unangetastet: Sie sind Kopien und gehören den Gerüsten der geladenen Modelle; prune gibt sie frei, wenn kein
    ! Modell sie mehr teilt. Kein Modell zeigt dabei auf das Gerüst eines Eintrags, deshalb hängt hier nichts.
    subroutine release_unused_sources(self)
        class(clip_library_cache), intent(inout) :: self

        type(clip_library_entry), allocatable :: kept(:)
        integer :: i, kept_count, live

        if (.not. allocated(self%entries)) return
        live = 0
        do i = 1, size(self%entries)
            if (named_by_model(self, self%entries(i)%path)) live = live + 1
        end do
        if (live == size(self%entries)) return
        if (live == 0) then
            deallocate (self%entries)
            return
        end if
        allocate (kept(live))
        kept_count = 0
        do i = 1, size(self%entries)
            if (.not. named_by_model(self, self%entries(i)%path)) cycle
            kept_count = kept_count + 1
            kept(kept_count)%path = self%entries(i)%path
            kept(kept_count)%signature = self%entries(i)%signature
            kept(kept_count)%failed = self%entries(i)%failed
            kept(kept_count)%error = self%entries(i)%error
            kept(kept_count)%told = self%entries(i)%told
            kept(kept_count)%edit_hash = self%entries(i)%edit_hash
            kept(kept_count)%motion_root = self%entries(i)%motion_root
            if (allocated(self%entries(i)%skeleton)) then
                call move_alloc(self%entries(i)%skeleton, kept(kept_count)%skeleton)
            end if
        end do
        call move_alloc(kept, self%entries)
    end subroutine release_unused_sources

    ! Ob ein Modell diese Quelle in seiner Quellenliste nennt.
    pure function named_by_model(self, path) result(named)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: named

        integer :: i, k

        named = .false.
        if (len_trim(path) == 0) return
        if (.not. allocated(self%models)) return
        do i = 1, size(self%models)
            if (.not. allocated(self%models(i)%sources)) cycle
            do k = 1, size(self%models(i)%sources)
                if (.not. allocated(self%models(i)%sources(k)%path)) cycle
                if (self%models(i)%sources(k)%path == path) then
                    named = .true.
                    return
                end if
            end do
        end do
    end function named_by_model

    ! Ob sich eine Ablaufquelle eines Modells (Datei oder Nachbesserungen) seit seinem Bau geändert hat. F6 und das
    ! Neuladen der Assets bauen ein Modell auch dann neu, wenn nur eine Quelle anders ist. Verglichen wird mit dem
    ! gebauten Stand, nicht mit dem zuletzt gelesenen: Eine zurückgestellte Quelle baut nichts.
    function sources_changed(self, model) result(changed)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: model
        logical :: changed

        integer :: i, at

        changed = .false.
        if (.not. allocated(self%models)) return
        at = 0
        do i = 1, size(self%models)
            if (self%models(i)%model == model) then
                at = i
                exit
            end if
        end do
        if (at == 0) return
        if (.not. allocated(self%models(at)%sources)) return
        changed = size(self%models(at)%sources) > 0 .and. sources_hash(self, at) /= self%models(at)%built_sources
    end function sources_changed

    ! So viele Quellen sind gerade gelesen (0, wenn keine mehr genannt wird).
    pure integer function entry_count(self) result(count)
        class(clip_library_cache), intent(in) :: self

        if (allocated(self%entries)) then
            count = size(self%entries)
        else
            count = 0
        end if
    end function entry_count

    ! So oft hat der Vorrat eine Quelle gelesen (auch gescheiterte Versuche), seit dem letzten Weltleeren.
    pure integer function read_count(self) result(count)
        class(clip_library_cache), intent(in) :: self

        count = self%reads
    end function read_count

    ! So viele zugeordnete Sätze gibt es (über alle Generationen); 0, wenn noch keiner entstand.
    pure integer function set_count(self) result(count)
        class(clip_library_cache), intent(in) :: self

        if (allocated(self%mapped)) then
            count = size(self%mapped)
        else
            count = 0
        end if
    end function set_count

    ! Die höchste vergebene Satzkennung (0 vor dem ersten Satz); models%prune_clip_sets baut danach seine Marken.
    pure integer function max_set_id(self) result(top)
        class(clip_library_cache), intent(in) :: self

        top = self%next_id
    end function max_set_id

    ! Gibt zugeordnete Sätze frei, die kein geladenes Modell mehr hält: live(i) ist wahr, wenn ein Gerüst im
    ! Modellvorrat noch einen Ablauf mit der Kennung i teilt (models%prune_clip_sets). Ein Satz, dessen Kanäle kein
    ! Gerüst mehr teilt, kostet sonst je Weltleeren seinen Speicher; gelesen wird er dabei nicht neu (der Eintrag bleibt).
    subroutine prune(self, live)
        class(clip_library_cache), intent(inout) :: self
        logical, intent(in) :: live(:)

        type(mapped_slot), allocatable :: kept(:), shrunk(:)
        integer :: i, kept_count
        logical :: used

        if (.not. allocated(self%mapped)) return
        allocate (kept(size(self%mapped)))
        kept_count = 0
        do i = 1, size(self%mapped)
            if (.not. associated(self%mapped(i)%data)) cycle
            used = .false.
            if (self%mapped(i)%data%id >= 1) then
                if (self%mapped(i)%data%id <= size(live)) used = live(self%mapped(i)%data%id)
            end if
            if (used) then
                kept_count = kept_count + 1
                kept(kept_count)%data => self%mapped(i)%data
            else
                deallocate (self%mapped(i)%data)
            end if
        end do
        if (kept_count == 0) then
            deallocate (self%mapped)
        else
            allocate (shrunk(kept_count))
            do i = 1, kept_count
                shrunk(i)%data => kept(i)%data
            end do
            call move_alloc(shrunk, self%mapped)
        end if
        deallocate (kept)
    end subroutine prune

    ! Eine Zeile für den Bericht am Laufende (Messung: eine gelesene Quelle, viele Treffer, Speicher des Vorrats).
    function summary(self) result(text)
        class(clip_library_cache), intent(in) :: self
        character(len=:), allocatable :: text

        integer :: i

        if (.not. self%used) then
            text = ""
            return
        end if
        text = "Animationsquellen: " // integer_text(self%entry_count()) // " gelesen, " // integer_text(self%hits) // &
            " Treffer, " // integer_text(self%applied) // " Abläufe übernommen, " // integer_text(self%failed) // &
            " Ladefehler, " // library_bytes(self) // " MB"
        ! Die Zahl der zugeordneten Sätze über alle Generationen: Daran sieht man, ob Weltleeren welche behält.
        text = text // ", " // integer_text(self%set_count()) // " Sätze"
        if (.not. allocated(self%entries)) return
        do i = 1, size(self%entries)
            if (self%entries(i)%failed) then
                text = text // "; " // self%entries(i)%path // " nicht lesbar"
                exit
            end if
        end do
    end function summary

    ! Speicher des Vorrats (Gerüste, Abläufe, Ereignisse), grob in MB mit einer Nachkommastelle.
    function library_bytes(self) result(text)
        class(clip_library_cache), intent(in) :: self
        character(len=:), allocatable :: text

        integer(int64) :: bytes
        integer :: i

        bytes = 0
        if (allocated(self%entries)) then
            do i = 1, size(self%entries)
                if (allocated(self%entries(i)%skeleton)) bytes = bytes + rig_bytes(self%entries(i)%skeleton)
            end do
        end if
        if (allocated(self%mapped)) then
            do i = 1, size(self%mapped)
                if (associated(self%mapped(i)%data)) then
                    if (self%mapped(i)%data%generation == self%generation) &
                        bytes = bytes + clips_bytes(self%mapped(i)%data%clips)
                end if
            end do
        end if
        text = format_mb(bytes)
    end function library_bytes

    ! Bytes eines Gerüsts samt Abläufen; eine Abschätzung aus den Feldgrößen (vier Bytes je Zahl).
    function rig_bytes(given) result(bytes)
        type(rig), intent(in) :: given
        integer(int64) :: bytes

        bytes = 0
        if (allocated(given%parent)) bytes = bytes + 4_int64 * size(given%parent)
        if (allocated(given%names)) bytes = bytes + int(NODE_NAME_LENGTH, int64) * size(given%names)
        if (allocated(given%translation)) bytes = bytes + 4_int64 * size(given%translation)
        if (allocated(given%rotation)) bytes = bytes + 4_int64 * size(given%rotation)
        if (allocated(given%scale)) bytes = bytes + 4_int64 * size(given%scale)
        bytes = bytes + clips_bytes(given%clips)
    end function rig_bytes

    ! Bytes der zugeordneten Abläufe (Kanäle, Zeiten, Werte, Ereignisse); geteilte Daten zählen einmal.
    function clips_bytes(clips) result(bytes)
        type(clip), allocatable, intent(in) :: clips(:)
        integer(int64) :: bytes

        integer :: i, c

        bytes = 0
        if (.not. allocated(clips)) return
        do i = 1, size(clips)
            bytes = bytes + 4_int64 + 8_int64
            if (allocated(clips(i)%name)) bytes = bytes + len(clips(i)%name)
            if (allocated(clips(i)%source)) bytes = bytes + len(clips(i)%source)
            if (allocated(clips(i)%event_times)) bytes = bytes + 4_int64 * size(clips(i)%event_times)
            if (allocated(clips(i)%event_names)) bytes = bytes + int(NODE_NAME_LENGTH, int64) * size(clips(i)%event_names)
            if (.not. allocated(clips(i)%channels)) cycle
            do c = 1, size(clips(i)%channels)
                bytes = bytes + 16_int64
                if (allocated(clips(i)%channels(c)%times)) bytes = bytes + 4_int64 * size(clips(i)%channels(c)%times)
                if (allocated(clips(i)%channels(c)%values)) bytes = bytes + 4_int64 * size(clips(i)%channels(c)%values)
            end do
        end do
    end function clips_bytes

    pure function format_mb(bytes) result(text)
        integer(int64), intent(in) :: bytes
        character(len=:), allocatable :: text

        character(len=32) :: buffer
        real(real64) :: mb

        mb = real(bytes, real64) / (1024.0_real64 * 1024.0_real64)
        write (buffer, '(f0.1)') mb
        text = trim(buffer)
    end function format_mb

    pure function integer_text(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text

        character(len=32) :: buffer

        write (buffer, '(i0)') value
        text = trim(buffer)
    end function integer_text

    ! Nimmt die Nachbesserungen einer Datei zurück (keine oder eine entfernte <Quelle>.clips).
    subroutine clear_edits(self, path)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path

        integer :: at

        at = edit_index(self, path, .false.)
        if (at == 0) return
        if (allocated(self%edit_lists(at)%edits)) deallocate (self%edit_lists(at)%edits)
        if (allocated(self%edit_lists(at)%mirror_rules)) deallocate (self%edit_lists(at)%mirror_rules)
        ! Sonst nennte der Bericht nach dem Entfernen der letzten Zeile noch den alten Befund.
        if (allocated(self%edit_lists(at)%last_report)) deallocate (self%edit_lists(at)%last_report)
        self%edit_lists(at)%hash = 0
    end subroutine clear_edits

    ! Hängt die Nachbesserung eines Ablaufs an (Reihenfolge der Datei). derived: ein neuer Ablauf name aus base.
    ! trim_end < 0 heißt bis zum Ende, seam 0 keine Naht, speed 1 unverändert.
    subroutine add_edit(self, path, name, base, derived, has_trim, trim_start, trim_end, seam, speed)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, name, base
        logical, intent(in) :: derived, has_trim
        real(c_float), intent(in) :: trim_start, trim_end, seam, speed

        type(clip_edit), allocatable :: grown(:)
        integer :: at, count

        if (len_trim(path) == 0 .or. len_trim(name) == 0) return
        at = edit_index(self, path, .true.)
        count = 0
        if (allocated(self%edit_lists(at)%edits)) count = size(self%edit_lists(at)%edits)
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%edit_lists(at)%edits
        grown(count + 1)%name = name
        grown(count + 1)%base = name
        if (derived .and. len_trim(base) > 0) grown(count + 1)%base = base
        grown(count + 1)%derived = derived
        grown(count + 1)%has_trim = has_trim
        grown(count + 1)%trim_start = trim_start
        grown(count + 1)%trim_end = trim_end
        grown(count + 1)%seam = max(seam, 0.0_c_float)
        grown(count + 1)%speed = speed
        if (.not. speed > 0.0_c_float) grown(count + 1)%speed = 1.0_c_float
        call move_alloc(grown, self%edit_lists(at)%edits)
        associate (hash => self%edit_lists(at)%hash)
            if (hash == 0) hash = -3750763034362895579_int64
            hash = hash_text(hash, name)
            hash = hash_text(hash, base)
            hash = hash_int(hash, merge(1, 0, derived) + merge(2, 0, has_trim))
            hash = hash_int(hash, transfer(trim_start, 0))
            hash = hash_int(hash, transfer(trim_end, 0))
            hash = hash_int(hash, transfer(seam, 0))
            hash = hash_int(hash, transfer(speed, 0))
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit

    ! Ein Ereignis der zuletzt angehängten Nachbesserung des Ablaufs clip_name: ordinal 0 neu (at Pflicht), sonst
    ! das n-te gleichnamige der Datei, verschoben (has_at) oder abgeschaltet (off).
    subroutine add_edit_event(self, path, clip_name, event, ordinal, has_at, at_time, off)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name, event
        integer, intent(in) :: ordinal
        logical, intent(in) :: has_at, off
        real(c_float), intent(in) :: at_time

        type(clip_edit_event), allocatable :: grown(:)
        integer :: at, e, count

        if (len_trim(event) == 0) return
        at = edit_index(self, path, .false.)
        if (at == 0) return
        if (.not. allocated(self%edit_lists(at)%edits)) return
        do e = size(self%edit_lists(at)%edits), 1, -1
            if (self%edit_lists(at)%edits(e)%name == clip_name) exit
        end do
        if (e < 1) return
        associate (edit => self%edit_lists(at)%edits(e))
            count = 0
            if (allocated(edit%events)) count = size(edit%events)
            allocate (grown(count + 1))
            if (count > 0) grown(:count) = edit%events
            grown(count + 1)%name = event
            grown(count + 1)%ordinal = max(ordinal, 0)
            grown(count + 1)%has_at = has_at
            grown(count + 1)%at = at_time
            grown(count + 1)%off = off
            call move_alloc(grown, edit%events)
        end associate
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, event)
            hash = hash_int(hash, ordinal)
            hash = hash_int(hash, merge(1, 0, has_at) + merge(2, 0, off))
            hash = hash_int(hash, transfer(at_time, 0))
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_event

    ! Zeile root der zuletzt angehängten Nachbesserung des Ablaufs clip_name: Knoten, Bits der Achsen und der
    ! Gier (clip_edits: ROOT_X, ROOT_Y, ROOT_Z, ROOT_TURN; 0 nur die Spur).
    subroutine add_edit_root(self, path, clip_name, node, mask)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name, node
        integer, intent(in) :: mask

        integer :: at, e

        at = last_edit(self, path, clip_name, e)
        if (at == 0) return
        associate (edit => self%edit_lists(at)%edits(e))
            edit%has_root = .true.
            edit%root_node = node
            edit%root_mask = iand(max(mask, 0), 15)
        end associate
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, "root")
            hash = hash_text(hash, node)
            hash = hash_int(hash, mask)
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_root

    ! Zeile pace (m/s) der zuletzt angehängten Nachbesserung des Ablaufs clip_name.
    subroutine add_edit_pace(self, path, clip_name, natural)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name
        real(c_float), intent(in) :: natural

        integer :: at, e

        if (.not. natural > 0.0_c_float) return
        at = last_edit(self, path, clip_name, e)
        if (at == 0) return
        self%edit_lists(at)%edits(e)%pace = natural
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, "pace")
            hash = hash_int(hash, transfer(natural, 0))
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_pace

    ! Zeile mirror der zuletzt angehängten Nachbesserung des Ablaufs clip_name (axis 1: x; andere Achsen gibt
    ! es nicht).
    subroutine add_edit_mirror(self, path, clip_name, axis)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name
        integer, intent(in) :: axis

        integer :: at, e

        if (axis /= 1) return
        at = last_edit(self, path, clip_name, e)
        if (at == 0) return
        self%edit_lists(at)%edits(e)%mirror = .true.
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, "mirror")
            hash = hash_int(hash, axis)
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_mirror

    ! Zeile offset (has_at falsch) oder key der zuletzt angehängten Nachbesserung des Ablaufs clip_name: Knoten,
    ! Drehung in Grad (x, y, z wie transform.rotation), Ort in Metern; before: vor dem Spiegeln (geerbt in einem
    ! gespiegelten Ablauf).
    subroutine add_edit_offset(self, path, clip_name, node, has_at, at_time, rotation, position, before)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name, node
        logical, intent(in) :: has_at, before
        real(c_float), intent(in) :: at_time, rotation(3), position(3)

        type(clip_edit_offset), allocatable :: grown(:)
        integer :: at, e, count, k

        if (len_trim(node) == 0) return
        at = last_edit(self, path, clip_name, e)
        if (at == 0) return
        associate (edit => self%edit_lists(at)%edits(e))
            count = 0
            if (allocated(edit%offsets)) count = size(edit%offsets)
            allocate (grown(count + 1))
            if (count > 0) grown(:count) = edit%offsets
            grown(count + 1)%node = node
            grown(count + 1)%has_at = has_at
            grown(count + 1)%at = at_time
            grown(count + 1)%rotation = rotation
            grown(count + 1)%position = position
            grown(count + 1)%before = before
            call move_alloc(grown, edit%offsets)
        end associate
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, "offset")
            hash = hash_text(hash, node)
            hash = hash_int(hash, merge(1, 0, has_at) + merge(2, 0, before))
            hash = hash_int(hash, transfer(at_time, 0))
            do k = 1, 3
                hash = hash_int(hash, transfer(rotation(k), 0))
                hash = hash_int(hash, transfer(position(k), 0))
            end do
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_offset

    ! Schlüssel einer Wertkurve (Zeile curve) der zuletzt angehängten Nachbesserung des Ablaufs clip_name: Name,
    ! Zeit (Sekunden des geschnittenen Ablaufs bei Tempo 1), Wert; before: geerbt in einem gespiegelten Ablauf (Schicht vor
    ! dem Spiegeln); inherited: aus der Quelle geerbt (zählt nicht für die Meldung „hinter dem Ende“).
    ! tangent (clip_edits TANGENT_*), slope_in/slope_out in Werteinheiten je Sekunde (bei FREE gilt
    ! slope_in für beide Seiten).
    subroutine add_edit_curve(self, path, clip_name, name, at_time, value, before, inherited, tangent, slope_in, slope_out)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name, name
        real(c_float), intent(in) :: at_time, value
        logical, intent(in) :: before, inherited
        integer, intent(in) :: tangent
        real(c_float), intent(in) :: slope_in, slope_out

        type(clip_edit_curve), allocatable :: grown(:)
        integer :: at, e, count

        if (len_trim(name) == 0) return
        at = last_edit(self, path, clip_name, e)
        if (at == 0) return
        associate (edit => self%edit_lists(at)%edits(e))
            count = 0
            if (allocated(edit%curves)) count = size(edit%curves)
            allocate (grown(count + 1))
            if (count > 0) grown(:count) = edit%curves
            grown(count + 1)%name = name
            grown(count + 1)%at = at_time
            grown(count + 1)%value = value
            grown(count + 1)%before = before
            grown(count + 1)%inherited = inherited
            grown(count + 1)%tangent = tangent
            grown(count + 1)%slope_in = slope_in
            grown(count + 1)%slope_out = slope_out
            call move_alloc(grown, edit%curves)
        end associate
        associate (hash => self%edit_lists(at)%hash)
            hash = hash_text(hash, clip_name)
            hash = hash_text(hash, "curve")
            hash = hash_text(hash, name)
            hash = hash_int(hash, merge(1, 0, before) + merge(2, 0, inherited))
            hash = hash_int(hash, transfer(at_time, 0))
            hash = hash_int(hash, transfer(value, 0))
            hash = hash_int(hash, tangent)
            hash = hash_int(hash, transfer(slope_in, 0))
            hash = hash_int(hash, transfer(slope_out, 0))
            if (hash == 0) hash = 1
        end associate
    end subroutine add_edit_curve

    ! Namensregeln der Datei path (Zeile mirror-names): Stücke im Wechsel links, rechts, durch Tabulator getrennt;
    ! leer gelten die eingebauten. Ein Paar mit leerem Stück fällt weg.
    subroutine set_mirror_names(self, path, text)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, text

        type(mirror_rule), allocatable :: rules(:), grown(:)
        character(len=:), allocatable :: left, right
        integer :: at, k, n, count

        if (len_trim(path) == 0) return
        at = edit_index(self, path, .true.)
        allocate (rules(0))
        n = 0
        count = 1
        do k = 1, len(text)
            if (text(k:k) == achar(9)) count = count + 1
        end do
        k = 1
        do while (k + 1 <= count)
            left = piece_text(text, k)
            right = piece_text(text, k + 1)
            if (len(left) > 0 .and. len(right) > 0) then
                n = n + 1
                allocate (grown(n))
                if (n > 1) grown(:n - 1) = rules
                grown(n)%left = left
                grown(n)%right = right
                call move_alloc(grown, rules)
            end if
            k = k + 2
        end do
        call move_alloc(rules, self%edit_lists(at)%mirror_rules)
        associate (hash => self%edit_lists(at)%hash)
            if (hash == 0) hash = -3750763034362895579_int64
            hash = hash_text(hash, "mirror-names")
            hash = hash_text(hash, text)
            if (hash == 0) hash = 1
        end associate
    end subroutine set_mirror_names

    ! Das Stück number (ab 1) eines Texts mit Tabulatoren als Trenner, ohne Kürzen (Leerzeichen gehören zum Stück).
    pure function piece_text(text, number) result(piece)
        character(len=*), intent(in) :: text
        integer, intent(in) :: number
        character(len=:), allocatable :: piece

        integer :: k, start, seen

        piece = ""
        start = 1
        seen = 1
        do k = 1, len(text) + 1
            if (k > len(text)) then
                if (seen == number) piece = text(start:)
                return
            end if
            if (text(k:k) == achar(9)) then
                if (seen == number) then
                    piece = text(start:k - 1)
                    return
                end if
                seen = seen + 1
                start = k + 1
            end if
        end do
    end function piece_text

    ! Bericht des letzten Anwendens der Nachbesserungen von path ("" ohne Befund).
    function edit_report(self, path) result(text)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: text

        integer :: i

        text = ""
        if (.not. allocated(self%edit_lists)) return
        do i = 1, size(self%edit_lists)
            if (self%edit_lists(i)%path == path) then
                if (allocated(self%edit_lists(i)%last_report)) text = self%edit_lists(i)%last_report
                return
            end if
        end do
    end function edit_report

    ! Liste der Datei path und darin die letzte Nachbesserung des Ablaufs clip_name (e); 0, wenn es sie nicht gibt.
    function last_edit(self, path, clip_name, e) result(at)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, clip_name
        integer, intent(out) :: e
        integer :: at

        e = 0
        at = edit_index(self, path, .false.)
        if (at == 0) return
        if (.not. allocated(self%edit_lists(at)%edits)) then
            at = 0
            return
        end if
        do e = size(self%edit_lists(at)%edits), 1, -1
            if (self%edit_lists(at)%edits(e)%name == clip_name) return
        end do
        e = 0
        at = 0
    end function last_edit

    ! Kennzahl der Nachbesserungen einer Datei; 0 ohne.
    function edit_hash(self, path) result(hash)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        integer(int64) :: hash

        integer :: i

        hash = 0
        if (.not. allocated(self%edit_lists)) return
        do i = 1, size(self%edit_lists)
            if (self%edit_lists(i)%path == path) then
                hash = self%edit_lists(i)%hash
                return
            end if
        end do
    end function edit_hash

    ! Wendet die Nachbesserungen der Datei path auf die Abläufe des Gerüsts an (eigene Abläufe eines Modells oder
    ! eine gelesene Quelle) und meldet einmal je Stand, was nicht passte. Ohne Nachbesserung geschieht nichts. Mit
    ! pending bleibt der Vorrat unberührt: Der Aufrufer veröffentlicht den Bericht selbst (publish_edits), wenn der Bau
    ! gelungen ist; nicht angelegt heißt, dass es nichts zu melden gibt.
    subroutine apply_edits(self, path, skeleton, pending)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(rig), intent(inout) :: skeleton
        type(clip_edit_report), allocatable, optional, intent(out) :: pending

        type(clip_edit_report) :: report
        type(mirror_rule), allocatable :: rules(:)
        integer :: at

        at = edit_index(self, path, .false.)
        if (at == 0) return
        if (.not. allocated(self%edit_lists(at)%edits)) return
        if (size(self%edit_lists(at)%edits) == 0) return
        if (allocated(self%edit_lists(at)%mirror_rules)) then
            rules = self%edit_lists(at)%mirror_rules
        else
            allocate (rules(0))
        end if
        if (allocated(skeleton%names) .and. allocated(skeleton%parent) .and. allocated(skeleton%rotation) .and. &
            allocated(skeleton%scale) .and. allocated(skeleton%translation)) then
            call apply_clip_edits(skeleton%clips, self%edit_lists(at)%edits, report, skeleton%names, skeleton%parent, &
                                  skeleton%rotation, skeleton%scale, skeleton%translation, rules)
        else
            call apply_clip_edits(skeleton%clips, self%edit_lists(at)%edits, report, rules=rules)
        end if
        if (present(pending)) then
            pending = report
        else
            call self%publish_edits(path, report)
        end if
    end subroutine apply_edits

    ! Der Bericht eines gelungenen Baus: ab jetzt der letzte (edit_report), gemeldet einmal je Stand.
    subroutine publish_edits(self, path, report)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(clip_edit_report), intent(in) :: report

        integer :: at

        at = edit_index(self, path, .false.)
        if (at == 0) return
        self%used = .true.
        self%edit_lists(at)%last_report = report_text(report)
        if (self%edit_lists(at)%told_hash /= self%edit_lists(at)%hash) then
            self%edit_lists(at)%told_hash = self%edit_lists(at)%hash
            call tell_edits(self, path, report)
        end if
    end subroutine publish_edits

    ! Merkt, mit welchen eigenen Nachbesserungen (Datei file) das Modell model gebaut wurde.
    subroutine note_built(self, model, file)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model, file

        integer :: at
        integer(int64) :: hash

        hash = self%edit_hash(file)
        at = model_index(self, model, hash /= 0)
        if (at == 0) return
        self%models(at)%built_edits = hash
    end subroutine note_built

    ! Merkt den Stand der Ablaufquellen eines Modells ohne Gerüst, auf das sie nicht wirken.
    subroutine note_sources(self, model)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: model

        integer :: at

        at = model_index(self, model, .false.)
        if (at > 0) self%models(at)%built_sources = sources_hash(self, at)
    end subroutine note_sources

    ! Ob sich die eigenen Nachbesserungen eines Modells seit seinem Bau geändert haben (F6 baut es dann neu).
    function own_edits_changed(self, model, file) result(changed)
        class(clip_library_cache), intent(in) :: self
        character(len=*), intent(in) :: model, file
        logical :: changed

        integer :: i
        integer(int64) :: built

        built = 0
        if (allocated(self%models)) then
            do i = 1, size(self%models)
                if (self%models(i)%model == model) then
                    built = self%models(i)%built_edits
                    exit
                end if
            end do
        end if
        changed = built /= self%edit_hash(file)
    end function own_edits_changed

    function edit_index(self, path, create) result(at)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: create
        integer :: at

        type(clip_edit_list), allocatable :: grown(:)
        integer :: i, count

        at = 0
        count = 0
        if (allocated(self%edit_lists)) then
            count = size(self%edit_lists)
            do i = 1, count
                if (self%edit_lists(i)%path == path) then
                    at = i
                    return
                end if
            end do
        end if
        if (.not. create) return
        allocate (grown(count + 1))
        if (count > 0) grown(:count) = self%edit_lists
        call move_alloc(grown, self%edit_lists)
        at = count + 1
        self%edit_lists(at)%path = path
    end function edit_index

    ! Eine Zeile je Datei und Stand, nur wenn etwas nicht passte.
    subroutine tell_edits(self, path, report)
        class(clip_library_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(clip_edit_report), intent(in) :: report

        character(len=:), allocatable :: text

        text = report_text(report)
        if (len(text) == 0) return
        self%told_lines = self%told_lines + 1
        if (self%told_lines <= TOLD_LIMIT) then
            print '(a)', "Nachbesserungen für " // path // ": " // text
        else if (self%told_lines == TOLD_LIMIT + 1) then
            print '(a)', "Animationsquelle: weitere Meldungen unterdrückt."
        end if
    end subroutine tell_edits

    ! Was beim Anwenden nicht passte, als eine Zeile (Teile durch „; “ getrennt), "" ohne Befund.
    function report_text(report) result(out)
        type(clip_edit_report), intent(in) :: report
        character(len=:), allocatable :: out

        character(len=:), allocatable :: text

        text = ""
        if (report%missing > 0) text = text // "; " // integer_text(report%missing) // " Abläufe gibt es nicht" // &
            names_text(report%missing_names, report%missing)
        if (report%taken > 0) text = text // "; " // integer_text(report%taken) // " abgeleitete Namen gibt es schon"
        if (report%unknown_events > 0) text = text // "; " // integer_text(report%unknown_events) // &
            " Ereignisse gibt es nicht" // names_text(report%event_names, report%unknown_events)
        if (report%outside_events > 0) text = text // "; " // integer_text(report%outside_events) // &
            " Ereignisse hinter dem Ende fallen weg"
        if (report%bad_trims > 0) text = text // "; " // integer_text(report%bad_trims) // &
            " Ausschnitte ohne Länge wirken nicht"
        if (report%end_events > 0) text = text // "; " // integer_text(report%end_events) // &
            " Ereignisse genau am Ende feuern in einer Schleife nie (loop seam= legt sie an den Anfang)"
        if (report%bad_roots > 0) text = text // "; " // integer_text(report%bad_roots) // &
            " Zeilen root nennen einen Knoten, den das Gerüst nicht hat oder der im Ablauf weder Ort noch Drehung trägt" // names_text(report%root_names, report%bad_roots)
        ! Versatz an einem Knoten, den das Gerüst nicht hat; Schlüssel außerhalb des Ablaufs.
        if (report%bad_offsets > 0) text = text // "; " // integer_text(report%bad_offsets) // &
            " Knoten in Zeilen offset/key gibt es im Gerüst nicht" // names_text(report%offset_names, report%bad_offsets)
        if (report%outside_keys > 0) text = text // "; " // integer_text(report%outside_keys) // &
            " Schlüssel key liegen vor dem Anfang oder hinter dem Ende (sie wirken gehalten)"
        if (report%wide_keys > 0) text = text // "; " // integer_text(report%wide_keys) // &
            " benachbarte Schlüssel key liegen mehr als 180 Grad auseinander (dazwischen gilt der kurze Weg)"
        if (report%root_offsets > 0) text = text // "; " // integer_text(report%root_offsets) // &
            " Versätze am Wurzelknoten einer Zeile root wirken nur in der Pose, nicht im Weg" // &
            names_text(report%root_offset_names, report%root_offsets)
        ! Schlüssel einer Wertkurve außerhalb des Ablaufs.
        if (report%outside_curves > 0) text = text // "; " // integer_text(report%outside_curves) // &
            " Schlüssel curve liegen vor dem Anfang oder hinter dem Ende" // &
            names_text(report%curve_names, report%outside_curves)
        ! Schlüssel einer Wertkurve, die nach dem Tempo auf dieselbe Laufzeitzeit fallen.
        if (report%curve_speed_collisions > 0) text = text // "; " // integer_text(report%curve_speed_collisions) // &
            " Schlüssel curve fallen nach dem Tempo auf dieselbe Zeit (der spätere entfällt, einfache Genauigkeit)" // &
            names_text(report%collision_names, report%curve_speed_collisions)
        ! Ablehnung statt Retargeting.
        if (report%bad_mirrors > 0) then
            if (allocated(report%mirror_reason)) then
                text = text // "; " // integer_text(report%bad_mirrors) // " Abläufe bleiben ungespiegelt: " // &
                    report%mirror_reason
            else
                text = text // "; " // integer_text(report%bad_mirrors) // " Abläufe bleiben ungespiegelt"
            end if
        end if
        if (allocated(report%followers)) then
            if (len(report%followers) > 0) text = text // "; ohne Partner folgen der Seite ihres Elternknotens: " // &
                report%followers
        end if
        if (report%doubled_mirrors > 0) text = text // "; " // integer_text(report%doubled_mirrors) // &
            " Knoten ohne Spiegelpartner, weil ein Name doppelt ist (" // trim(report%doubled_name) // ")"
        out = ""
        if (len(text) > 2) out = text(3:)
    end function report_text

    pure function hash_text(hash, text) result(next)
        integer(int64), intent(in) :: hash
        character(len=*), intent(in) :: text
        integer(int64) :: next

        integer :: k

        next = hash_int(hash, len(text))
        do k = 1, len(text)
            next = hash_int(next, iachar(text(k:k)))
        end do
    end function hash_text

end module clip_library
