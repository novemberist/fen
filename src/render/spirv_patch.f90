! Spezialisierungskonstanten ohne Unterstützung durch SDL3 GPU (für die UV-Programme): SDL_GPUShaderCreateInfo
! kennt keine Spezialisierung, das Vulkan-Backend gibt die SPIR-V unverändert weiter, und eine nicht spezialisierte
! OpSpecConstant nimmt ihren im Modul stehenden Vorgabewert (SPIR-V 2.12). Deshalb schreibt die Engine die gewünschten
! Werte vor SDL_CreateGPUShader als Vorgaben in den Wortstrom; der Treiber setzt sie dann wie Konstanten ein. Kein
! Übersetzer: Nur das eine Wort je Konstante ändert sich, alles Übrige bleibt Byte für Byte die Datei aus build.sh.
module spirv_patch
    use, intrinsic :: iso_c_binding, only: c_int32_t
    implicit none
    private
    public :: set_spec_constants, set_affine_uv

    integer(c_int32_t), parameter :: SPIRV_MAGIC = int(z'07230203', c_int32_t)
    integer, parameter :: OP_DECORATE = 71, OP_SPEC_CONSTANT = 50, OP_FUNCTION = 54, DECORATION_SPEC_ID = 1
    integer, parameter :: OP_TYPE_INT = 21, OP_SPEC_TRUE = 48, OP_SPEC_OPERATION = 52
    integer, parameter :: HEADER_WORDS = 5

contains

    ! mesh.frag liest Haupt-UV, Lichtkarte, Materialkarten und Programme an diesen Eingängen.
    ! Nur ihre Interpolation ändert sich. Ausgänge können gleich nummerierte Locations tragen.
    subroutine set_affine_uv(words, ok)
        integer(c_int32_t), allocatable, intent(inout) :: words(:)
        logical, intent(out) :: ok
        integer, parameter :: locations(5) = [1, 4, 8, 11, 14], op_variable = 59, input_storage = 1
        integer, parameter :: decoration_location = 30, no_perspective = 13
        integer, allocatable :: location_at(:)
        integer(c_int32_t), allocatable :: result(:)
        integer :: positions(5), at, n, op, id, slot, place, first, offset, total, i

        ok = .false.
        if (size(words) < HEADER_WORDS) return
        if (words(1) /= SPIRV_MAGIC) return
        ! IDs von glslc sind fortlaufend; die Grenze im Modul steht eins über der größten ID.
        if (words(4) < 1 .or. words(4) > size(words)) return
        allocate(location_at(1:words(4)-1), source=0)
        positions = 0
        at = HEADER_WORDS + 1
        do while (at <= size(words))
            n = ishft(words(at), -16)
            op = iand(words(at), 65535)
            if (n <= 0 .or. n > size(words)-at+1) return
            if (op == OP_FUNCTION) exit
            if (op == OP_DECORATE .and. n == 4) then
                if (words(at+2) == decoration_location) then
                    id = words(at+1)
                    if (id < 1 .or. id > size(location_at)) return
                    location_at(id) = at
                end if
            else if (op == op_variable .and. n >= 4) then
                if (words(at+3) == input_storage) then
                    id = words(at+2)
                    if (id < 1 .or. id > size(location_at)) return
                    place = location_at(id)
                    if (place > 0) then
                        slot = findloc(locations, words(place+3), dim=1)
                        if (slot > 0) positions(slot) = place
                    end if
                end if
            end if
            at = at+n
        end do
        if (any(positions(:2) == 0)) return
        total = count(positions>0)
        allocate(result(size(words)+3*total))
        first = 1
        offset = 0
        do i = 1, total
            slot = minloc(positions, dim=1, mask=positions>0)
            place = positions(slot)
            positions(slot) = 0
            result(first+offset:place-1+offset) = words(first:place-1)
            result(place+offset:place+offset+2) = [3*65536+OP_DECORATE, words(place+1), no_perspective]
            first = place
            offset = offset+3
        end do
        result(first+offset:) = words(first:)
        call move_alloc(result, words)
        ok = .true.
    end subroutine set_affine_uv

    ! Setzt in words (SPIR-V als 32-Bit-Wörter, Bytefolge des Rechners) die Vorgabe der Spezialisierungskonstante mit
    ! SpecId k auf values(k), für k = 0 .. size(values) − 1. Jede dieser Nummern muss genau eine 32-Bit-OpSpecConstant
    ! treffen; sonst bleibt words unverändert, ok ist falsch und error nennt den Grund (passen Shader und Engine nicht
    ! zusammen, soll das auffallen statt still eine Vorgabe stehen zu lassen). Konstanten mit höheren Nummern bleiben.
    ! strict verlangt den genauen uint32-Vertrag eines spezialisierten Fragmentmoduls.
    subroutine set_spec_constants(words, values, ok, error, strict)
        integer(c_int32_t), intent(inout) :: words(:)
        integer(c_int32_t), intent(in) :: values(0:)
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        logical, intent(in), optional :: strict
        integer, allocatable :: spec_of(:)
        logical, allocatable :: unsigned32(:)
        integer :: id, type_id
        logical :: exact
        integer, allocatable :: target_of(:), place_of(:)
        integer :: at, count, op, spec, k, n
        character(len=12) :: number

        ok = .false.
        n = size(values)
        error = 'SPIR-V: kein Modul (Kopf oder Bytefolge)'
        if (size(words) < HEADER_WORDS) return
        if (words(1) /= SPIRV_MAGIC) return
        exact = .false.
        if (present(strict)) exact = strict
        if (exact) then
            error = 'SPIR-V: ungültige ID-Grenze'
            if (words(4) < 1 .or. words(4) > size(words)) return
            allocate (spec_of(words(4) - 1), source=-1)
            allocate (unsigned32(words(4) - 1), source=.false.)
        end if
        allocate (target_of(0:n - 1), place_of(0:n - 1))
        target_of = -1
        place_of = 0
        ! Erster Durchgang: SpecId-Dekorationen (stehen vor den Konstanten); zweiter: die OpSpecConstant dazu. Beide enden
        ! an der ersten Funktion, hinter der es keine Konstanten mehr gibt.
        at = HEADER_WORDS + 1
        do while (at <= size(words))
            count = int(ishft(words(at), -16))
            op = int(iand(words(at), 65535_c_int32_t))
            error = 'SPIR-V: Anweisung ohne Länge oder über das Ende'
            if (count <= 0 .or. at + count - 1 > size(words)) return
            if (op == OP_FUNCTION) exit
            if (op == OP_DECORATE .and. count == 4) then
                if (words(at + 2) == DECORATION_SPEC_ID) then
                    spec = int(words(at + 3))
                    if (exact) then
                        error = 'SPIR-V: ungültige oder doppelte SpecId'
                        id = words(at + 1)
                        if (spec < 0 .or. spec >= n .or. id < 1 .or. id >= words(4)) return
                        if (target_of(spec) /= -1 .or. spec_of(id) /= -1) return
                        spec_of(id) = spec
                    end if
                    if (spec >= 0 .and. spec < n) target_of(spec) = int(words(at + 1))
                end if
            end if
            at = at + count
        end do
        at = HEADER_WORDS + 1
        do while (at <= size(words))
            count = int(ishft(words(at), -16))
            op = int(iand(words(at), 65535_c_int32_t))
            if (op == OP_FUNCTION) exit
            ! Eine 32-Bit-Konstante: Wortzahl·2¹⁶ + Opcode, Typ, Ergebnis, Wert.
            if (exact .and. op == OP_TYPE_INT .and. count == 4) then
                error = 'SPIR-V: ungültige Typ-ID in OpTypeInt'
                id = words(at + 1)
                if (id < 1 .or. id >= words(4)) return
                unsigned32(id) = words(at + 2) == 32 .and. words(at + 3) == 0
            end if
            if (exact .and. op >= OP_SPEC_TRUE .and. op <= OP_SPEC_OPERATION) then
                error = 'SPIR-V: falscher Typ oder fehlende SpecId'
                if (count < 3) return
                id = words(at + 2)
                if (id < 1 .or. id >= words(4)) return
                if (spec_of(id) >= 0 .or. op <= OP_SPEC_CONSTANT) then
                    if (op /= OP_SPEC_CONSTANT .or. count /= 4 .or. spec_of(id) < 0) return
                    type_id = words(at + 1)
                    if (type_id < 1 .or. type_id >= words(4)) return
                    if (.not. unsigned32(type_id)) return
                    if (place_of(spec_of(id)) /= 0) return
                    place_of(spec_of(id)) = at + 3
                end if
            else if (op == OP_SPEC_CONSTANT .and. count == 4) then
                do k = 0, n - 1
                    if (target_of(k) == int(words(at + 2))) place_of(k) = at + 3
                end do
            end if
            at = at + count
        end do
        do k = 0, n - 1
            if (place_of(k) == 0) then
                write (number, '(i0)') k
                error = 'SPIR-V: keine 32-Bit-Spezialisierungskonstante mit SpecId ' // trim(number)
                return
            end if
        end do
        do k = 0, n - 1
            words(place_of(k)) = values(k)
        end do
        error = ''
        ok = .true.
    end subroutine set_spec_constants

end module spirv_patch
