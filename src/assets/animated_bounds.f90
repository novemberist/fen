! Hüllkugel bewegter Modelle: dieselben Stichproben und Rechenausdrücke wie im ursprünglichen models%animated_bound.
! Ein Eckpunkt wird je Teil nur einmal besucht; eine Gelenkmatrix entsteht nur einmal je Pose und Haut.
! Große Mengen von Stichproben laufen in getrennten Stücken; zusammengeführt wird in fester Zeitreihenfolge.
! Ohne GPU und ohne Modulzustand: auch für Modultests und das Laden im Hintergrund verwendbar.
module animated_bounds
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: animation, only: pose_matrices
    use :: model_source, only: source_model
    use :: parallel, only: chunk_count, chunk_range
    implicit none
    private
    public :: animated_bound

    integer, parameter :: SAMPLES = 16
    real(c_float), parameter :: MARGIN = 1.05_c_float
    ! Vorläufige Schwelle: mindestens diese Eckpunktbesuche insgesamt, mindestens 17 Posen je Thread.
    ! Mit 1 und 4 Threads zu bestätigen; keine Änderung der Stichproben.
    integer(int64), parameter :: PARALLEL_VISITS = 262144_int64

contains

    function animated_bound(parsed) result(bound)
        type(source_model), intent(in) :: parsed
        real(c_float) :: bound

        integer, allocatable :: vertices(:), starts(:), marked(:), offsets(:)
        real(c_float), allocatable :: peaks(:)
        real(c_float) :: farthest
        integer :: part, i, vertex, count, poses, chunks, chunk, first, last, joints, s

        ! Die erste Nennung eines Eckpunkts je Teil behalten. Verschiedene Teile können denselben Eckpunkt mit
        ! anderer Haut oder anderem Knoten zeichnen und dürfen deshalb nicht zusammenfallen.
        allocate (vertices(sum(parsed%parts%index_count)), starts(size(parsed%parts) + 1))
        allocate (marked(size(parsed%mesh%vertices, 2)))
        marked = 0
        count = 0
        do part = 1, size(parsed%parts)
            starts(part) = count + 1
            if (parsed%parts(part)%node < 1 .or. parsed%parts(part)%node > size(parsed%skeleton%parent)) cycle
            do i = parsed%parts(part)%first_index + 1, parsed%parts(part)%first_index + parsed%parts(part)%index_count
                vertex = parsed%mesh%indices(i) + 1
                if (marked(vertex) == part) cycle
                marked(vertex) = part
                count = count + 1
                vertices(count) = vertex
            end do
        end do
        starts(size(starts)) = count + 1
        deallocate (marked)
        joints = 0
        s = 0
        if (allocated(parsed%skeleton%skins)) s = size(parsed%skeleton%skins)
        allocate (offsets(s))
        do s = 1, size(offsets)
            offsets(s) = joints
            joints = joints + size(parsed%skeleton%skins(s)%joints)
        end do
        poses = 1 + (SAMPLES + 1) * size(parsed%skeleton%clips)
        allocate (peaks(poses))
        chunks = 1
        if (int(count, int64) * int(poses, int64) >= PARALLEL_VISITS) chunks = chunk_count(poses, smallest=SAMPLES + 1)
        !$omp parallel do schedule(static) private(first, last) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(poses, chunks, chunk, first, last)
            call bound_kernel(parsed, vertices(:count), starts, offsets, joints, first, peaks(first:last))
        end do
        !$omp end parallel do
        farthest = 0.0_c_float
        do i = 1, poses
            farthest = max(farthest, peaks(i))
        end do
        bound = MARGIN * sqrt(farthest)
    end function animated_bound

    ! Arbeitsfelder gehören nur diesem Stück und werden über dessen Posen wiederverwendet.
    subroutine bound_kernel(parsed, vertices, starts, offsets, joints, first, peaks)
        type(source_model), intent(in) :: parsed
        integer, intent(in) :: vertices(:), starts(:), offsets(:), joints, first
        real(c_float), intent(out) :: peaks(:)

        real(c_float), allocatable :: pose(:, :, :), matrices(:, :, :)
        real(c_float) :: point(3), farthest, joint_matrix(4, 4), bound_point(4)
        integer :: position, number, clip_index, sample, s, joint, part, node, i, vertex, j

        allocate (pose(4, 4, size(parsed%skeleton%parent)), matrices(4, 4, joints))
        do position = 1, size(peaks)
            number = first + position - 1
            clip_index = 0
            if (number > 1) clip_index = 1 + (number - 2) / (SAMPLES + 1)
            if (clip_index > 0) then
                sample = modulo(number - 2, SAMPLES + 1)
                call pose_matrices(parsed%skeleton, clip_index, &
                                   parsed%skeleton%clips(clip_index)%duration * real(sample, c_float) / SAMPLES, pose)
            else
                call pose_matrices(parsed%skeleton, 0, 0.0_c_float, pose)
            end if
            do s = 1, size(offsets)
                associate (binding => parsed%skeleton%skins(s))
                    do joint = 1, size(binding%joints)
                        matrices(:, :, offsets(s) + joint) = &
                            matmul(pose(:, :, binding%joints(joint)), binding%inverse_bind(:, :, joint))
                    end do
                end associate
            end do
            farthest = 0.0_c_float
            do part = 1, size(parsed%parts)
                node = parsed%parts(part)%node
                do i = starts(part), starts(part + 1) - 1
                    vertex = vertices(i)
                    if (parsed%parts(part)%skin > 0) then
                        point = 0.0_c_float
                        do j = 1, 4
                            if (parsed%mesh%skin(4 + j, vertex) <= 0.0_c_float) cycle
                            joint = int(parsed%mesh%skin(j, vertex)) + 1
                            joint_matrix = matrices(:, :, offsets(parsed%parts(part)%skin) + joint)
                            bound_point = matmul(joint_matrix, [parsed%mesh%vertices(1:3, vertex), 1.0_c_float])
                            point = point + parsed%mesh%skin(4 + j, vertex) * bound_point(1:3)
                        end do
                    else
                        point = matmul(pose(1:3, 1:3, node), parsed%mesh%vertices(1:3, vertex)) + pose(1:3, 4, node)
                    end if
                    farthest = max(farthest, dot_product(point, point))
                end do
            end do
            peaks(position) = farthest
        end do
    end subroutine bound_kernel

end module animated_bounds
