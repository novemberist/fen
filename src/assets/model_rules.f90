! Kleine Angaben je exaktem Modellpfad, einschließlich eines optionalen #meshN.
! Keine Vererbung vom Dateipfad: Szenenteile sind eigenständige Schlüssel.
module model_rules
    use :: string_map_module, only: string_map
    implicit none
    private
    public :: model_map_samplers, model_rule_index, model_rule_set, RULE_FULL_MATERIALS, RULE_HANDEDNESS, &
        RULE_SKIN_WEIGHTS, RULE_MATERIAL_UVS, RULE_UV_INPUTS, RULE_SKIN_NORMALS, RULE_KEEP_NODES, &
        RULE_SOURCE_NORMALS, MODEL_RULE_KINDS

    integer, parameter :: RULE_FULL_MATERIALS = 1, RULE_HANDEDNESS = 2, &
        RULE_SKIN_WEIGHTS = 3, RULE_MATERIAL_UVS = 4, RULE_UV_INPUTS = 5, RULE_SKIN_NORMALS = 6, &
        RULE_KEEP_NODES = 7, RULE_SOURCE_NORMALS = 8, MODEL_RULE_KINDS = 8

    type :: rule_kind
        ! Bit n erlaubt den Wert n; unbekannte Werte werden zur Vorgabe 0.
        integer :: allowed
        character(len=48) :: label
        logical :: plural
    end type rule_kind
    type(rule_kind), parameter :: KINDS(MODEL_RULE_KINDS) = [ &
        rule_kind(3, 'Vollständige glTF-Materialien', .false.), &
        rule_kind(3, 'Tangentenhändigkeit', .false.), &
        rule_kind(3, 'Hautgewichte', .true.), &
        rule_kind(3, 'UV-Lagen der Materialkarten', .true.), &
        ! Bit 0: _UV_COLOR und _UV_NORMAL, Bit 1: rohe Attribute _MP_0.._MP_3.
        rule_kind(15, 'Eingaben der UV-Programme', .true.), &
        rule_kind(3, 'Hautnormalen', .true.), &
        rule_kind(3, 'Erhalt der Modellknoten', .false.), &
        rule_kind(3, 'Quellnormalen der Haut', .true.)]

    ! Zuordnung vollständiger Fachsätze zu stabilen Plätzen. Der Fachvorrat besitzt die Werte und Halter.
    ! Begrenzte Vorräte übergeben beim Suchen eines freien Platzes ihren unveränderten Deckel.
    type :: model_rule_index
        private
        type(string_map) :: entries
        logical, allocatable :: occupied(:), model_wide(:)
    contains
        procedure :: exact => index_exact
        procedure :: effective => index_effective
        procedure :: vacant => index_vacant
        procedure :: put => index_put
        procedure :: remove => index_remove
        procedure :: clear => index_clear
    end type model_rule_index

    ! vollständige Samplerregel je Teilkarte, Material vor Modell; 0 sperrt eine Modellregel.
    type :: model_map_samplers
        private
        type(model_rule_index) :: index
        integer, allocatable :: amounts(:)
    contains
        procedure :: set => sampler_set
        procedure :: get => sampler_get
        procedure :: clear => sampler_clear
    end type model_map_samplers

    type :: model_rule_set
        private
        ! Ein Artbyte vor dem unveränderten Pfad macht auch Pfade mit Trennzeichen eindeutig.
        type(string_map) :: values
    contains
        procedure :: get
        procedure :: set
    end type model_rule_set

contains

    logical function sampler_set(self, path, material, channel, inherit, amount) result(ok)
        class(model_map_samplers), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: channel, amount
        logical, intent(in) :: inherit
        integer :: slot
        ok = .false.
        if (len_trim(path) == 0 .or. channel < 0 .or. channel > 5) return
        if (.not. any(amount == [0, 2, 4, 8, 16])) return
        if (inherit) then
            call self%index%remove(path, material, channel)
        else
            slot = self%index%exact(path, material, channel)
            if (slot == 0) slot = self%index%vacant()
            if (.not. allocated(self%amounts)) allocate(self%amounts(0))
            if (slot > size(self%amounts)) self%amounts = [self%amounts, 0]
            self%amounts(slot) = amount
            call self%index%put(path, material, slot, channel)
        end if
        ok = .true.
    end function sampler_set

    integer function sampler_get(self, path, material, channel) result(amount)
        class(model_map_samplers), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: channel
        integer :: slot
        amount = 0
        slot = self%index%effective(path, material, channel)
        if (slot > 0) amount = self%amounts(slot)
    end function sampler_get

    subroutine sampler_clear(self)
        class(model_map_samplers), intent(inout) :: self
        call self%index%clear()
        if (allocated(self%amounts)) deallocate(self%amounts)
    end subroutine sampler_clear

    ! Texte zählen wie beim Vergleich mit == in Fortran ohne Endleerzeichen.
    ! Längenpräfixe trennen Pfad, Material und Kartenkanal auch bei Doppelpunkten oder eingebetteten Nullbytes.
    function material_key(path, material, channel) result(key)
        character(len=*), intent(in) :: path, material
        integer, optional, intent(in) :: channel
        character(len=:), allocatable :: key
        character(len=32) :: path_length, material_length, map_number
        integer :: map
        map = 0
        if (present(channel)) map = channel
        write(path_length, '(i0)') len_trim(path)
        write(material_length, '(i0)') len_trim(material)
        write(map_number, '(i0)') map
        key = trim(path_length)//':'//trim(path)//trim(material_length)//':'//trim(material)//trim(map_number)
    end function material_key

    integer function index_exact(self, path, material, channel) result(slot)
        class(model_rule_index), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, optional, intent(in) :: channel
        slot = lookup(self%entries, material_key(path, material, channel))
    end function index_exact

    ! Eine gemeinsame Rangfolge: Material vor Modell. Ein ausdrücklicher Aus-Satz bleibt ein eigener Platz.
    integer function index_effective(self, path, material, channel, strict_empty) result(slot)
        class(model_rule_index), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, optional, intent(in) :: channel
        logical, optional, intent(in) :: strict_empty
        slot = self%exact(path, material, channel)
        if (slot /= 0 .or. len_trim(material) == 0) return
        slot = self%exact(path, '', channel)
        ! Mit strict_empty zählt nur ein Text der Länge 0 als Modellregel, sonst jeder, der == '' ist.
        if (slot > 0) then
            if (present(strict_empty)) then
                if (strict_empty) then
                    if (.not. self%model_wide(slot)) slot = 0
                end if
            end if
        end if
    end function index_effective

    ! Ohne Änderung reservieren: Erst nach erfolgreicher Fachprüfung und Halterübernahme put aufrufen.
    integer function index_vacant(self, limit) result(slot)
        class(model_rule_index), intent(in) :: self
        integer, optional, intent(in) :: limit
        integer :: i, capacity
        capacity = 0
        if (allocated(self%occupied)) capacity = size(self%occupied)
        do i = 1, capacity
            if (self%occupied(i)) cycle
            slot = i
            return
        end do
        slot = capacity + 1
        if (present(limit)) then
            if (slot > limit) slot = 0
        end if
    end function index_vacant

    subroutine index_put(self, path, material, slot, channel)
        class(model_rule_index), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: slot
        integer, optional, intent(in) :: channel
        if (.not. allocated(self%occupied)) allocate(self%occupied(0), self%model_wide(0))
        if (slot > size(self%occupied)) then
            self%occupied = [self%occupied, .false.]
            self%model_wide = [self%model_wide, .false.]
        end if
        self%model_wide(slot) = len(material) == 0
        self%occupied(slot) = .true.
        call self%entries%set(material_key(path, material, channel), slot)
    end subroutine index_put

    subroutine index_remove(self, path, material, channel)
        class(model_rule_index), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, optional, intent(in) :: channel
        integer :: slot
        logical :: removed
        slot = self%exact(path, material, channel)
        if (slot == 0) return
        removed = self%entries%remove(material_key(path, material, channel))
        self%occupied(slot) = .false.
    end subroutine index_remove

    subroutine index_clear(self)
        class(model_rule_index), intent(inout) :: self
        self%entries = string_map()
        if (allocated(self%occupied)) deallocate(self%occupied, self%model_wide)
    end subroutine index_clear

    integer function lookup(values, key) result(value)
        type(string_map), intent(in) :: values
        character(len=*), intent(in) :: key
        logical :: found
        found = values%find(key, value)
    end function lookup

    integer function get(self, path, kind) result(value)
        class(model_rule_set), intent(in) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind
        value = 0
        if (kind < 1 .or. kind > MODEL_RULE_KINDS) return
        value = lookup(self%values, achar(kind)//path)
    end function get

    ! loaded bezeichnet den aktuellen Cachezustand, kein dauerhaftes Ladesiegel: Nach Freigabe darf wieder
    ! gesetzt werden. Gleiche geladene Werte gelingen still; andere bleiben mit einem Hinweis stehen.
    ! Mit message geht der Hinweis an den Aufrufer (Modultest), sonst auf die Standardausgabe.
    logical function set(self, path, kind, value, loaded, message) result(ok)
        class(model_rule_set), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind, value
        logical, intent(in) :: loaded
        character(len=:), allocatable, optional, intent(out) :: message
        integer :: chosen
        character(len=:), allocatable :: notice

        ok = .false.
        if (present(message)) message = ''
        if (kind < 1 .or. kind > MODEL_RULE_KINDS) return
        chosen = 0
        if (value >= 0 .and. value <= 3) then
            if (btest(KINDS(kind)%allowed, value)) chosen = value
        end if
        if (loaded) then
            ok = self%get(path, kind) == chosen
            if (ok) return
            notice = 'Hinweis: '//trim(KINDS(kind)%label)//' für '//path
            if (KINDS(kind)%plural) then
                notice = notice//' müssen vor dem Laden gesetzt werden.'
            else
                notice = notice//' muss vor dem Laden gesetzt werden.'
            end if
            if (present(message)) then
                message = notice
            else
                print '(a)', notice
            end if
            return
        end if
        call self%values%set(achar(kind)//path, chosen)
        ok = .true.
    end function set

end module model_rules
