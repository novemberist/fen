! Freiwillige Aufprallmeldungen: fester Vorrat, Kontaktbeginn und erneuter Stoß nach Entlastung.
! Der Körperlöser benutzt diesen Speicher nur in einem seriellen, lesenden Geometriedurchgang.
module impact_events
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private
    public :: impact_store, body_impact, MAX_IMPACTS

    ! Meldungen je Schritt; weitere entfallen mit einer Meldung je Schritt.
    integer, parameter :: MAX_IMPACTS = 1024
    ! Gleichzeitige beobachtete gerichtete Körperpaare; Überlauf wird je Schritt gemeldet.
    integer, parameter :: IMPACT_CONTACT_CAPACITY = 8192

    type :: body_impact
        integer :: body = 0, other = 0, surface = 0, part = 0
        integer :: body_handle = -1, other_handle = -1
        real(c_float) :: speed = -1.0_c_float, point(3) = 0.0_c_float, normal(3) = 0.0_c_float
    end type body_impact

    type :: impact_contact
        ! 0: freier Platz, -1: gelöschter Platz in der Streutabelle.
        integer :: body = 0, other = 0
        logical :: seen = .false., armed = .true., entered = .false.
    end type impact_contact

    type :: impact_store
        real(c_float), allocatable :: minimum(:)
        type(body_impact) :: events(MAX_IMPACTS), sample
        type(impact_contact) :: contacts(IMPACT_CONTACT_CAPACITY)
        integer :: count = 0, enabled = 0, dropped = 0
        logical :: warned = .false., history_warned = .false., sample_contact = .false.
    contains
        procedure :: init
        procedure :: configure
        procedure :: forget
        procedure :: begin_step
        procedure :: begin_contacts
        procedure :: accept
        procedure :: end_contacts
    end type impact_store
contains
    subroutine init(self, capacity)
        class(impact_store), intent(inout) :: self
        integer, intent(in) :: capacity

        allocate (self%minimum(capacity))
        self%minimum = -1.0_c_float
    end subroutine init

    subroutine configure(self, body, minimum)
        class(impact_store), intent(inout) :: self
        integer, intent(in) :: body
        real(c_float), intent(in) :: minimum

        if (self%minimum(body) >= 0.0_c_float) self%enabled = self%enabled - 1
        self%minimum(body) = minimum
        if (minimum >= 0.0_c_float) self%enabled = self%enabled + 1
        ! Eine neue Einschaltung beginnt ohne frühere Kontakte dieses Körpers.
        call erase_contacts(self, body)
    end subroutine configure

    subroutine erase_contacts(self, body)
        class(impact_store), intent(inout) :: self
        integer, intent(in) :: body
        integer :: i

        do i = 1, IMPACT_CONTACT_CAPACITY
            if (self%contacts(i)%body == body .or. self%contacts(i)%other == body) self%contacts(i)%body = -1
        end do
    end subroutine erase_contacts

    subroutine forget(self, body)
        class(impact_store), intent(inout) :: self
        integer, intent(in) :: body

        call self%configure(body, -1.0_c_float)
    end subroutine forget

    subroutine begin_step(self)
        class(impact_store), intent(inout) :: self

        self%count = 0
        self%dropped = 0
        self%warned = .false.
        self%history_warned = .false.
    end subroutine begin_step

    subroutine begin_contacts(self)
        class(impact_store), intent(inout) :: self

        self%contacts%seen = .false.
    end subroutine begin_contacts

    subroutine accept(self, body, other, surface, reversed)
        class(impact_store), intent(inout) :: self
        integer, intent(in) :: body, other, surface
        logical, intent(in) :: reversed

        integer :: i, start, offset, empty
        logical :: fresh, emit
        real(c_float) :: minimum
        type(body_impact) :: event

        minimum = self%minimum(body)
        if (minimum < 0.0_c_float) return
        start = int(modulo(int(body, int64) * 73856093_int64 + int(other, int64) * 19349663_int64, &
                           int(IMPACT_CONTACT_CAPACITY, int64))) + 1
        empty = 0
        fresh = .true.
        do offset = 0, IMPACT_CONTACT_CAPACITY - 1
            i = modulo(start - 1 + offset, IMPACT_CONTACT_CAPACITY) + 1
            if (self%contacts(i)%body == body .and. self%contacts(i)%other == other) then
                fresh = .false.
                exit
            end if
            if (self%contacts(i)%body <= 0 .and. empty == 0) empty = i
            if (self%contacts(i)%body == 0) exit
        end do
        if (fresh) then
            if (empty == 0) then
                if (.not. self%history_warned) then
                    print '(a,i0,a)', 'Aufprall: Kontaktvorrat voll (', IMPACT_CONTACT_CAPACITY, '); weitere Kontakte entfallen'
                    self%history_warned = .true.
                end if
                return
            end if
            i = empty
            self%contacts(i)%body = body
            self%contacts(i)%other = other
            self%contacts(i)%armed = .true.
            self%contacts(i)%entered = .false.
        end if
        ! Hysterese für einen weiteren Stoß in anliegender Berührung: erst Entlastung, dann mindestens 0,5 m/s.
        ! Damit wird selbst mit Mindesttempo 0 die Schwerkraft eines ruhenden Körpers nicht zum Klang pro Schritt.
        emit = self%sample%speed > minimum
        if (self%contacts(i)%entered) emit = emit .and. self%contacts(i)%armed .and. self%sample%speed > 0.5_c_float
        self%contacts(i)%seen = .true.
        if (self%sample%speed >= 0.0_c_float) self%contacts(i)%entered = .true.
        if (self%sample%speed <= max(0.2_c_float, 0.5_c_float * minimum)) self%contacts(i)%armed = .true.
        if (.not. emit) return
        self%contacts(i)%armed = .false.
        if (self%count == MAX_IMPACTS) then
            self%dropped = self%dropped + 1
            if (.not. self%warned) then
                print '(a,i0,a)', 'Aufprall: Meldungsliste voll (', MAX_IMPACTS, '); weitere Meldungen entfallen'
                self%warned = .true.
            end if
            return
        end if
        event = self%sample
        event%body = body
        event%other = other
        event%surface = surface
        if (reversed) then
            event%normal = -event%normal
            ! Die Teilnummer gehört dem Getroffenen; einfache Körper haben keine Dreiecknummer.
            event%part = 0
        end if
        self%count = self%count + 1
        self%events(self%count) = event
    end subroutine accept

    subroutine end_contacts(self, asleep)
        class(impact_store), intent(inout) :: self
        logical, intent(in) :: asleep(:)
        integer :: i, body

        do i = 1, IMPACT_CONTACT_CAPACITY
            body = self%contacts(i)%body
            if (body <= 0) cycle
            if (self%contacts(i)%seen) cycle
            ! Schlafende werden nicht geometrisch geprüft; ihr Kontakt gilt weiter bis zum Aufwachen.
            if (asleep(body)) cycle
            self%contacts(i)%body = -1
        end do
    end subroutine end_contacts
end module impact_events
