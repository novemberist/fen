! Skript-API: Platzhalter für die Ferne. Ein Platzhalter ist ein gewöhnliches Modell aus Quadern mit je einer Farbe,
! das die Engine aus Maßen baut, ohne eine Datei zu lesen: Welten stellen damit dar, was in einer Kachel steht,
! solange die Kachel selbst abgeräumt ist (scripts/worlds.fnl). Dazu die mittlere Farbe eines geladenen Modells, aus
! der sich solche Farben vorab rechnen lassen.
! Gebaut wird in drei Schritten: far_begin, je Quader far_box, dann far_finish mit dem Namen des Modells. Wie die
! Stücke eines Geländes kommt das Modell über offer_model in den Vorrat; danach lässt es sich aufstellen wie jedes.
module api_far
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int32_t, c_loc, c_ptr
    use :: api_models, only: model_number
    use :: engine_world, only: model_files, texture_files
    use :: meshes, only: FLOATS_PER_VERTEX
    use :: model_source, only: ALPHA_OPAQUE, source_model
    use :: models, only: model, offer_model
    use :: project, only: asset_path
    implicit none
    private

    public :: api_far_begin, api_far_box, api_far_finish, api_model_color

    ! Ein Quader hat 24 Eckpunkte (jede Seite ihre eigenen, damit die Kanten hart bleiben) und 36 Indizes.
    integer, parameter :: BOX_VERTICES = 24, BOX_INDICES = 36
    real(c_float), allocatable, save :: vertices(:, :), colors(:, :)
    integer(c_int32_t), allocatable, save :: indices(:)
    integer, save :: box_count = 0
    real(c_float), target, save :: mean_color(3) = 1.0_c_float

contains

    subroutine api_far_begin()
        box_count = 0
        if (.not. allocated(vertices)) then
            allocate (vertices(FLOATS_PER_VERTEX, 64 * BOX_VERTICES), colors(4, 64 * BOX_VERTICES), indices(64 * BOX_INDICES))
        end if
    end subroutine api_far_begin

    ! Ein Quader um (x, y, z) mit diesen halben Kantenlängen, um yaw (Bogenmaß) um die Hochachse gedreht, in der
    ! Farbe red, green, blue (linear). Die Orte gelten im Raum des Platzhalters.
    subroutine api_far_box(x, y, z, half_x, half_y, half_z, yaw, red, green, blue)
        real(c_float), intent(in) :: x, y, z, half_x, half_y, half_z, yaw, red, green, blue

        ! Je Seite: Normale, nach rechts, nach oben (so gewählt, dass die Dreiecke von außen gegen den Uhrzeigersinn
        ! laufen).
        real(c_float), parameter :: FACES(3, 3, 6) = reshape([ &
            1.0, 0.0, 0.0, 0.0, 0.0, -1.0, 0.0, 1.0, 0.0, &
            -1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 1.0, 0.0, &
            0.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, -1.0, &
            0.0, -1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, &
            0.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, &
            0.0, 0.0, -1.0, -1.0, 0.0, 0.0, 0.0, 1.0, 0.0], [3, 3, 6])
        real(c_float), parameter :: CORNERS(2, 4) = reshape([-1.0, -1.0, 1.0, -1.0, 1.0, 1.0, -1.0, 1.0], [2, 4])
        real(c_float), allocatable :: more_vertices(:, :), more_colors(:, :)
        integer(c_int32_t), allocatable :: more_indices(:)
        real(c_float) :: half(3), local(3), normal(3), cosine, sine
        integer :: face, corner, vertex, first

        if (.not. allocated(vertices)) call api_far_begin()
        if ((box_count + 1) * BOX_VERTICES > size(vertices, 2)) then
            allocate (more_vertices(FLOATS_PER_VERTEX, 2 * size(vertices, 2)), more_colors(4, 2 * size(colors, 2)), &
                      more_indices(2 * size(indices)))
            more_vertices(:, :box_count * BOX_VERTICES) = vertices(:, :box_count * BOX_VERTICES)
            more_colors(:, :box_count * BOX_VERTICES) = colors(:, :box_count * BOX_VERTICES)
            more_indices(:box_count * BOX_INDICES) = indices(:box_count * BOX_INDICES)
            call move_alloc(more_vertices, vertices)
            call move_alloc(more_colors, colors)
            call move_alloc(more_indices, indices)
        end if
        half = [half_x, half_y, half_z]
        cosine = cos(yaw)
        sine = sin(yaw)
        do face = 1, 6
            first = box_count * BOX_VERTICES + (face - 1) * 4
            do corner = 1, 4
                vertex = first + corner
                local = (FACES(:, 1, face) + CORNERS(1, corner) * FACES(:, 2, face) &
                         + CORNERS(2, corner) * FACES(:, 3, face)) * half
                normal = FACES(:, 1, face)
                ! Drehung um die Hochachse wie bei den Entities.
                vertices(1:3, vertex) = [x + cosine * local(1) + sine * local(3), y + local(2), &
                                         z - sine * local(1) + cosine * local(3)]
                vertices(4:6, vertex) = [cosine * normal(1) + sine * normal(3), normal(2), &
                                         -sine * normal(1) + cosine * normal(3)]
                vertices(7:8, vertex) = 0.5_c_float * (CORNERS(:, corner) + 1.0_c_float)
                colors(:, vertex) = [red, green, blue, 1.0_c_float]
            end do
            indices(box_count * BOX_INDICES + (face - 1) * 6 + 1:box_count * BOX_INDICES + face * 6) = &
                int(first + [0, 1, 2, 0, 2, 3], c_int32_t)
        end do
        box_count = box_count + 1
    end subroutine api_far_box

    ! Macht aus den Quadern seit far_begin ein Modell mit diesem Namen (er darf keiner Datei gehören) und liefert,
    ! ob es gelang; ohne Quader entsteht keines.
    function api_far_finish(name) result(ok)
        character(len=*), intent(in) :: name
        logical(c_bool) :: ok

        type(source_model) :: made
        character(len=:), allocatable :: path

        ok = .false._c_bool
        if (box_count == 0 .or. len_trim(name) == 0) return
        path = asset_path(trim(name))
        made%mesh%vertices = vertices(:, :box_count * BOX_VERTICES)
        made%mesh%colors = colors(:, :box_count * BOX_VERTICES)
        made%mesh%indices = indices(:box_count * BOX_INDICES)
        allocate (made%parts(1))
        made%parts(1)%material = "Platzhalter"
        made%parts(1)%first_index = 0
        made%parts(1)%index_count = box_count * BOX_INDICES
        made%parts(1)%texture_path = ""
        made%parts(1)%roughness = 0.9_c_float
        made%parts(1)%alpha_mode = ALPHA_OPAQUE
        box_count = 0
        call offer_model(path, made)
        ok = logical(model_number(trim(name)) > 0, c_bool)
    end function api_far_finish

    ! Mittlere Farbe eines Modells (linear), über seine Teile nach ihrer Zahl von Dreiecken gemittelt: Grundfarbe
    ! mal mittlere Farbe des Bildes. Das Modell wird dafür geladen. Liefert die Adresse von drei Zahlen, gültig bis
    ! zum nächsten Aufruf.
    function api_model_color(model_path) result(address)
        character(len=*), intent(in) :: model_path
        type(c_ptr) :: address

        type(model), pointer :: shape
        real(c_float) :: total, weight
        integer :: model_index, part

        address = c_loc(mean_color)
        mean_color = 0.5_c_float
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%loaded_model(model_index)
        if (.not. allocated(shape%parts)) return
        total = 0.0_c_float
        mean_color = 0.0_c_float
        do part = 1, size(shape%parts)
            weight = real(max(shape%parts(part)%index_count, 1), c_float)
            mean_color = mean_color + weight * shape%parts(part)%base_color(1:3) &
                         * texture_files%mean_of(shape%parts(part)%texture_ids(1))
            total = total + weight
        end do
        if (total > 0.0_c_float) then
            mean_color = mean_color / total
        else
            mean_color = 0.5_c_float
        end if
    end function api_model_color

end module api_far
