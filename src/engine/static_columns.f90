! Unbewegliche Körper, nach Zellen eines Gitters über dem Grundriss vorsortiert: Wer viele Strahlen je Zelle
! schickt (Wegfindung, Partikel gegen Dächer und Boden), fragt damit nur die Körper, die in die Zelle ragen, statt
! alle der Welt. Die Sortierung gilt, solange sich das Unbewegliche nicht ändert.
module static_columns
    use, intrinsic :: iso_c_binding, only: c_float
    use :: bodies, only: ray_hit
    use :: engine_world, only: physics, scene_entities
    implicit none
    private

    public :: column_bins

    type :: column_bins
        ! Ecke des Gitters (x und z), Kantenlänge einer Zelle, Zellen je Seite.
        real(c_float) :: corner(2) = 0.0_c_float
        real(c_float) :: size = 1.0_c_float
        integer :: cells = 0
        ! Je Zelle der Abschnitt first(zelle) + 1 .. first(zelle + 1) von bodies_at: die Plätze ihrer Körper.
        integer, allocatable :: first(:), bodies_at(:)
    contains
        procedure :: sort
        procedure :: prepare
        procedure :: ray
    end type column_bins

contains

    ! Sortiert alles Unbewegliche in ein Gitter von cells mal cells Zellen der Größe size mit der Ecke corner.
    subroutine sort(self, corner, size, cells)
        class(column_bins), intent(inout) :: self
        real(c_float), intent(in) :: corner(2), size
        integer, intent(in) :: cells

        integer, allocatable :: filled(:)
        real(c_float) :: low(3), high(3)
        integer :: i, j, k, i0, i1, j0, j1, pass, at
        logical :: exists

        self%corner = corner
        self%size = size
        self%cells = cells
        call self%prepare()
        if (allocated(self%first)) deallocate (self%first)
        if (allocated(self%bodies_at)) deallocate (self%bodies_at)
        allocate (self%first(cells * cells + 1), filled(cells * cells))
        self%first = 0
        do pass = 1, 2
            do k = 1, physics%static_count
                call scene_entities%body_frame(physics, physics%static_list(k), low, high, exists)
                if (.not. exists) cycle
                i0 = max(1, floor((low(1) - corner(1)) / size) + 1)
                i1 = min(cells, floor((high(1) - corner(1)) / size) + 1)
                j0 = max(1, floor((low(3) - corner(2)) / size) + 1)
                j1 = min(cells, floor((high(3) - corner(2)) / size) + 1)
                do j = j0, j1
                    do i = i0, i1
                        at = (j - 1) * cells + i
                        if (pass == 1) then
                            self%first(at + 1) = self%first(at + 1) + 1
                        else
                            filled(at) = filled(at) + 1
                            self%bodies_at(self%first(at) + filled(at)) = physics%static_list(k)
                        end if
                    end do
                end do
            end do
            if (pass == 2) exit
            ! Aus den Zahlen je Zelle werden die Anfänge ihrer Abschnitte in bodies_at.
            do k = 2, cells * cells + 1
                self%first(k) = self%first(k) + self%first(k - 1)
            end do
            allocate (self%bodies_at(max(1, self%first(cells * cells + 1))))
            filled = 0
        end do
    end subroutine sort

    ! Ein gewöhnlicher Strahl bringt die Listen der Körperwelt und die Drehungen auf den Stand (refresh, wenn sie
    ! dirty ist). Vor Strahlen aus mehreren Threads aufzurufen, wenn seit dem Sortieren etwas angelegt oder entfernt
    ! wurde: Sonst ordnete der erste Strahl in einem Thread die Körperwelt neu, während andere lesen.
    subroutine prepare(self)
        class(column_bins), intent(in) :: self

        real(c_float), parameter :: DOWN(3) = [0.0_c_float, -1.0_c_float, 0.0_c_float]
        type(ray_hit) :: hit

        hit = scene_entities%raycast_bodies(physics, [self%corner(1), 0.0_c_float, self%corner(2)], DOWN, 1.0_c_float, &
                                            -1, static_only=.true.)
    end subroutine prepare

    ! Ein Strahl gegen das Unbewegliche, das in die Zelle (i, j) ragt; mit massive trifft er auch einen Quader, in
    ! dem er beginnt. Der Strahl muss in der Zelle bleiben (senkrecht, oder kurz und waagerecht in zwei Aufrufen).
    function ray(self, i, j, origin, direction, reach, massive) result(struck)
        class(column_bins), intent(in) :: self
        integer, intent(in) :: i, j
        real(c_float), intent(in) :: origin(3), direction(3), reach
        logical, intent(in) :: massive
        type(ray_hit) :: struck

        integer :: at

        at = (j - 1) * self%cells + i
        if (self%first(at + 1) == self%first(at)) return
        struck = scene_entities%raycast_bodies(physics, origin, direction, reach, -1, static_only=.true., &
                                               solid=massive, among=self%bodies_at(self%first(at) + 1:self%first(at + 1)))
    end function ray

end module static_columns
