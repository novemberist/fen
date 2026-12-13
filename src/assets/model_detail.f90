! Detailstufen für ein gelesenes Modell: macht aus einem source_model die Eingabe des Rechenkerns (simplify.f90) und
! aus dessen Stufen die Indizes je Stufe und Teil (source_model%lods). Fasst nichts von der Grafik an und nichts aus
! dem Zustand der Engine; die Routine darf deshalb auch der Thread rufen, der im Hintergrund liest.
!
! Was der Kern vom Modell erfährt:
!   Attribute    Normale, Texturkoordinate, dazu, wenn das Modell sie hat, Farbe, zweite Texturkoordinate, Gelenke
!                mit Gewichten und Verformungen. Zwei Eckpunkte am selben Ort, die sich in einem davon unterscheiden,
!                bilden eine Naht.
!   Raum         Teile an verschiedenen Knoten oder mit verschiedener Haut liegen in verschiedenen Räumen; gleiche
!                Zahlen heißen dort nicht „derselbe Ort“.
!   fein bleibt  jeder Teil, der ausgestanzt oder durchsichtig ist oder zum Bild addiert wird (sonst verlöre
!                Laub aus Karten Fläche). Ob ein Bild mit Alphakanal einen Teil mit ALPHA_AUTO durchsichtig macht,
!                weiß erst der Modell-Cache; solche Teile gelten hier als deckend.
!   doppelseitig Der Lader hängt solchen Teilen ihre Dreiecke zweimal an, die umgekehrte Fassung vorn (sides = 2).
!                Vereinfacht wird nur die hintere Hälfte; die vordere entsteht aus ihr neu, Dreieck für Dreieck mit
!                umgekehrtem Umlauf über die gespiegelten Eckpunkte. Passen die Hälften nicht zusammen, bleibt der
!                Teil fein.
module model_detail
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: model_source, only: ALPHA_BLEND, ALPHA_MASK, source_lod, source_model
    use :: simplify, only: simplify_chain, simplify_level, simplify_mesh, simplify_report
    implicit none
    private

    public :: build_model_lods, model_simplify_input, lods_from_levels

contains

    ! Rechnet die Stufen eines gelesenen Modells und legt sie in model%lods (leer, wenn keine entsteht).
    subroutine build_model_lods(model, report)
        type(source_model), intent(inout) :: model
        type(simplify_report), intent(out), optional :: report

        type(simplify_mesh) :: mesh
        type(simplify_level), allocatable :: levels(:)
        type(simplify_report) :: numbers
        integer, allocatable :: mirror(:)

        if (allocated(model%lods)) deallocate (model%lods)
        if (.not. allocated(model%parts) .or. .not. allocated(model%mesh%vertices) .or. &
            .not. allocated(model%mesh%indices)) then
            allocate (model%lods(0))
            return
        end if
        call model_simplify_input(model, mesh, mirror)
        call simplify_chain(mesh, levels, numbers)
        call lods_from_levels(model, mesh, mirror, levels, model%lods)
        if (present(report)) report = numbers
    end subroutine build_model_lods

    ! Die Eingabe des Kerns für ein Modell. mirror nennt je Eckpunkt (ab 1) den gespiegelten Eckpunkt (ab 0) der
    ! vorderen Hälfte eines doppelseitigen Teils, sonst -1.
    subroutine model_simplify_input(model, mesh, mirror)
        type(source_model), intent(in) :: model
        type(simplify_mesh), intent(out) :: mesh
        integer, allocatable, intent(out) :: mirror(:)

        integer :: n, parts, rows, p, half, m, row
        logical :: paired

        n = size(model%mesh%vertices, 2)
        parts = size(model%parts)
        allocate (mirror(n))
        mirror = -1

        rows = 5
        if (allocated(model%mesh%colors)) rows = rows + 4
        if (allocated(model%mesh%second_uv)) rows = rows + 2
        if (allocated(model%mesh%skin)) rows = rows + 8
        if (allocated(model%mesh%morphs)) rows = rows + 6 * size(model%mesh%morphs, 3)
        allocate (mesh%positions(3, n), mesh%attributes(rows, n))
        mesh%positions = model%mesh%vertices(1:3, :)
        mesh%attributes(1:5, :) = model%mesh%vertices(4:8, :)
        mesh%normal_row = 1
        row = 6
        if (allocated(model%mesh%colors)) then
            mesh%attributes(row:row + 3, :) = model%mesh%colors
            row = row + 4
        end if
        if (allocated(model%mesh%second_uv)) then
            mesh%attributes(row:row + 1, :) = model%mesh%second_uv
            row = row + 2
        end if
        if (allocated(model%mesh%skin)) then
            mesh%attributes(row:row + 7, :) = model%mesh%skin
            mesh%joint_row = row
            row = row + 8
        end if
        if (allocated(model%mesh%morphs)) then
            mesh%morph_row = row
            mesh%morph_count = size(model%mesh%morphs, 3)
            do m = 1, mesh%morph_count
                mesh%attributes(row:row + 5, :) = model%mesh%morphs(:, :, m)
                row = row + 6
            end do
        end if

        mesh%indices = model%mesh%indices
        allocate (mesh%part_first(parts), mesh%part_count(parts), mesh%part_space(parts), mesh%part_sides(parts), &
                  mesh%part_kept(parts))
        do p = 1, parts
            associate (part => model%parts(p))
                mesh%part_first(p) = part%first_index
                mesh%part_count(p) = part%index_count
                mesh%part_sides(p) = 1
                mesh%part_space(p) = part%node + 65536 * part%skin
                mesh%part_kept(p) = part%alpha_mode == ALPHA_MASK .or. part%alpha_mode == ALPHA_BLEND .or. part%additive &
                                    .or. part%opacity < 1.0_c_float
                if (part%sides /= 2) cycle
                call pair_halves(model, p, mirror, paired)
                if (paired) then
                    half = part%index_count / 2
                    mesh%part_first(p) = part%first_index + half
                    mesh%part_count(p) = half
                    mesh%part_sides(p) = 2
                else
                    mesh%part_kept(p) = .true.
                end if
            end associate
        end do
    end subroutine model_simplify_input

    ! Trägt für den doppelseitigen Teil p ein, welcher Eckpunkt der vorderen Hälfte zu jedem der hinteren gehört.
    ! paired ist falsch, wenn die Hälften nicht Dreieck für Dreieck mit umgekehrtem Umlauf zusammenpassen.
    subroutine pair_halves(model, p, mirror, paired)
        type(source_model), intent(in) :: model
        integer, intent(in) :: p
        integer, intent(inout) :: mirror(:)
        logical, intent(out) :: paired

        integer, parameter :: PARTNER(3) = [1, 3, 2]
        integer :: first, half, i, k, n, front, back

        paired = .false.
        n = size(mirror)
        first = model%parts(p)%first_index
        half = model%parts(p)%index_count / 2
        if (first < 0 .or. half < 0) return
        if (modulo(model%parts(p)%index_count, 6) /= 0) return
        if (first > size(model%mesh%indices) - 2 * half) return
        do i = 0, half - 3, 3
            do k = 1, 3
                back = model%mesh%indices(first + half + i + k) + 1
                front = model%mesh%indices(first + i + PARTNER(k)) + 1
                if (back < 1 .or. back > n .or. front < 1 .or. front > n) return
                if (any(model%mesh%vertices(1:3, back) /= model%mesh%vertices(1:3, front))) return
                if (mirror(back) >= 0 .and. mirror(back) /= front - 1) return
                mirror(back) = front - 1
            end do
        end do
        paired = .true.
    end subroutine pair_halves

    ! Macht aus den Stufen des Kerns die des Modells: je Teil seine Indizes, bei doppelseitigen Teilen davor die
    ! gespiegelte Hälfte.
    subroutine lods_from_levels(model, mesh, mirror, levels, lods)
        type(source_model), intent(in) :: model
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: mirror(:)
        type(simplify_level), intent(in) :: levels(:)
        type(source_lod), allocatable, intent(out) :: lods(:)

        integer :: level, p, parts, total, at, first, count, i

        parts = size(model%parts)
        allocate (lods(size(levels)))
        do level = 1, size(levels)
            associate (source => levels(level), lod => lods(level))
                total = 0
                do p = 1, parts
                    total = total + mesh%part_sides(p) * source%part_count(p)
                end do
                allocate (lod%indices(total), lod%first_index(parts), lod%index_count(parts))
                at = 0
                do p = 1, parts
                    first = source%part_first(p)
                    count = source%part_count(p)
                    lod%first_index(p) = at
                    lod%index_count(p) = mesh%part_sides(p) * count
                    if (mesh%part_sides(p) == 2) then
                        do i = 1, count, 3
                            lod%indices(at + i) = int(mirror(source%indices(first + i) + 1), c_int32_t)
                            lod%indices(at + i + 1) = int(mirror(source%indices(first + i + 2) + 1), c_int32_t)
                            lod%indices(at + i + 2) = int(mirror(source%indices(first + i + 1) + 1), c_int32_t)
                        end do
                        at = at + count
                    end if
                    lod%indices(at + 1:at + count) = source%indices(first + 1:first + count)
                    at = at + count
                end do
                lod%triangles = source%triangles
                lod%error = real(source%error, c_float)
            end associate
        end do
    end subroutine lods_from_levels

end module model_detail
