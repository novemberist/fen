! Partikel für Wetter und Effekte: Regen, Schnee, Rauch, Feuer, Funken. Eine Quelle (emitter) erzeugt Partikel in
! einem Quader um ihren Ort, mit Anfangsgeschwindigkeit und Streuung; jedes Partikel lebt eine Zeit lang, fällt,
! steigt oder wird gebremst und ändert dabei Größe und Farbe. Hier steht nur die Rechenarbeit; gezeichnet werden
! die Partikel als Scheibchen, die zur Kamera zeigen, aus der Zahlenreihe, die fill liefert.
! Partikel können aufschlagen. Für Wetter genügt eine Karte der obersten Höhen um die Kamera (set_cover): Was unter
! sie fällt, hat ein Dach oder den Boden getroffen. Für einzelne Effekte (Funken, Hülsen) meldet der Aufrufer den
! Aufschlag selbst (strike), etwa aus einem Strahl gegen die Kollision. Beim Aufschlag vergeht das Partikel oder
! springt ab, und eine zweite Quelle kann an der Stelle etwas ausstoßen (Spritzer, Ringe).
module effects
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: effect_system, emitter

    ! Quellen je Welt: ein Feuer braucht 3, Rauch 1, Regen 4; 512 reichen für 170 Feuer (Stadt mit Fackeln). Eine
    ! Quelle kostet rund 180 Byte und je Schritt eine Prüfung; was Zeit kostet, sind ihre Partikel.
    integer, parameter, public :: MAX_EMITTERS = 512
    ! Partikel je Welt: 170 Feuer halten rund 15.600 am Leben; darüber schneidet spawn ab (limit_miss).
    integer, parameter, public :: MAX_PARTICLES = 32768
    ! Schneller als so bewegt sich keine Kamera; darüber ist es ein Schnitt.
    real(c_float), parameter :: EYE_SPEED_LIMIT = 150.0_c_float
    ! Zahlen je Partikel in der Reihe für den Renderer: Ort und Größe; Farbe mit Deckkraft; Streckung entlang der
    ! Bewegung (Richtung mal Länge) und wie stark es selbst leuchtet (1) oder vom Licht der Szene lebt (0).
    integer, parameter, public :: SPRITE_FLOATS = 12
    real(c_float), parameter :: FALL = -9.81_c_float
    ! Woran die Partikel einer Quelle aufschlagen: an nichts; an der Karte der obersten Höhen (Regen, Schnee); an
    ! dem, was der Aufrufer über strike meldet.
    integer, parameter, public :: COLLIDE_NONE = 0, COLLIDE_COVER = 1, COLLIDE_SOLID = 2
    ! Gestalt eines Partikels im Bild: Scheibchen zur Kamera; flach auf dem Boden liegend; flach und als Ring.
    integer, parameter, public :: SHAPE_DISC = 0, SHAPE_FLAT = 1, SHAPE_RING = 2
    ! Dazu, nur in der Zahlenreihe für den Renderer: ein Bild statt des Scheibchens (Quellen mit imaged).
    integer, parameter :: SHAPE_IMAGE = 3, SHAPE_IMAGE_FLAT = 4
    ! Langsamer als so springt nichts mehr ab.
    real(c_float), parameter :: REST_SPEED = 0.35_c_float

    type :: emitter
        logical :: used = .false.
        ! Ort und halbe Kanten des Quaders, in dem Partikel entstehen; follow: Der Ort zählt von der Kamera aus.
        real(c_float) :: position(3) = 0.0_c_float
        real(c_float) :: box(3) = 0.0_c_float
        logical :: follow = .false.
        ! Partikel je Sekunde und der Bruchteil, der vom letzten Mal übrig blieb.
        real(c_float) :: rate = 0.0_c_float
        real(c_float) :: owed = 0.0_c_float
        ! Anfangsgeschwindigkeit und wie weit sie zufällig davon abweicht (in jeder Richtung).
        real(c_float) :: velocity(3) = 0.0_c_float
        real(c_float) :: spread = 0.0_c_float
        ! Lebensdauer in Sekunden und ihr zufälliger Anteil (0,3: zwischen 70 und 100 %).
        real(c_float) :: life = 1.0_c_float
        real(c_float) :: life_variation = 0.3_c_float
        ! Wie stark die Schwerkraft wirkt (negativ: steigt auf) und wie stark die Luft bremst (je Sekunde).
        real(c_float) :: gravity = 0.0_c_float
        real(c_float) :: drag = 0.0_c_float
        ! Anteil des Winds, den ein Partikel bei seiner Entstehung mitbekommt (Regen fällt im Sturm schräg).
        real(c_float) :: windy = 0.0_c_float
        ! Größe und Farbe (rot, grün, blau, Deckkraft) am Anfang und am Ende des Lebens.
        real(c_float) :: size(2) = 0.1_c_float
        real(c_float) :: color(4, 2) = 1.0_c_float
        ! Dritte Stützstelle dazwischen: Zum Anteil middle_at des Lebens (0: keine) hat das Partikel die Farbe
        ! middle; davor und danach geht es geradlinig. So steigt die Deckkraft erst und fällt dann (Rauch, Staub).
        real(c_float) :: middle(4) = 1.0_c_float
        real(c_float) :: middle_at = 0.0_c_float
        ! Die Partikel zeigen ein Bild statt des weichen Scheibchens; welches, weiß die Engine (emitter_images).
        logical :: imaged = .false.
        ! additive: Die Farbe kommt zum Bild dazu (Feuer, Funken) statt es zu verdecken (Rauch). glow: Das Partikel
        ! leuchtet selbst, statt vom Licht der Szene zu leben. stretch: Länge je Einheit Geschwindigkeit, um die es
        ! entlang seiner Bewegung gezogen wird (Regentropfen, Funken); 0: rund.
        logical :: additive = .false.
        real(c_float) :: glow = 0.0_c_float
        real(c_float) :: stretch = 0.0_c_float
        integer :: shape = SHAPE_DISC
        ! Aufschlagen: woran (COLLIDE_*); bounce: Anteil des Tempos, mit dem ein Partikel abspringt (0: es vergeht);
        ! splash: Quelle (ab 1), die an der Stelle des Aufschlags ausstößt, und wie viele je Aufschlag (0,3: bei
        ! knapp jedem dritten eines).
        integer :: collide = COLLIDE_NONE
        real(c_float) :: bounce = 0.0_c_float
        integer :: splash = 0
        real(c_float) :: splash_count = 1.0_c_float
    end type emitter

    type :: effect_system
        type(emitter) :: emitters(MAX_EMITTERS)
        integer :: count = 0
        real(c_float), allocatable :: x(:), y(:), z(:), vx(:), vy(:), vz(:), age(:), life(:)
        integer, allocatable :: source(:)
        ! Zustand des Zufallsgenerators; fest, damit gleiche Läufe gleiche Bilder ergeben.
        integer :: seed = 20261009
        ! Der Wind des laufenden Schritts, für Partikel, die ihn bei der Entstehung mitbekommen.
        real(c_float) :: air(3) = 0.0_c_float
        ! Wo die Kamera im vorigen Schritt war und wie schnell sie sich bewegt: Quellen, die ihr folgen, halten
        ! damit vor (siehe spawn).
        real(c_float) :: last_eye(3) = 0.0_c_float
        real(c_float) :: eye_velocity(3) = 0.0_c_float
        logical :: eye_known = .false.
        ! Karte der obersten Höhen: cover(i, j) ist die Höhe der höchsten Fläche über der Zelle (sehr tief, wo
        ! nichts ist), cover_corner ihre Ecke (x und z), cover_cell die Kantenlänge einer Zelle.
        real(c_float), allocatable :: cover(:, :)
        real(c_float) :: cover_corner(2) = 0.0_c_float
        real(c_float) :: cover_cell = 1.0_c_float
        ! Aufschläge seit dem Start, für Prüfungen.
        integer :: strikes = 0
    contains
        procedure :: set_cover
        procedure :: strike
        procedure :: init
        procedure :: create
        procedure :: remove
        procedure :: burst
        procedure :: step
        procedure :: fill
        procedure, private :: spawn
        procedure, private :: strike_cover
        procedure, private :: chance
    end type effect_system

contains

    subroutine init(self)
        class(effect_system), intent(inout) :: self

        if (.not. allocated(self%x)) then
            allocate (self%x(MAX_PARTICLES), self%y(MAX_PARTICLES), self%z(MAX_PARTICLES))
            allocate (self%vx(MAX_PARTICLES), self%vy(MAX_PARTICLES), self%vz(MAX_PARTICLES))
            allocate (self%age(MAX_PARTICLES), self%life(MAX_PARTICLES), self%source(MAX_PARTICLES))
        end if
        self%count = 0
        self%emitters%used = .false.
    end subroutine init

    ! Legt eine Quelle an und liefert ihre Nummer (ab 1) oder 0, wenn es schon MAX_EMITTERS gibt.
    function create(self) result(id)
        class(effect_system), intent(inout) :: self
        integer :: id

        do id = 1, MAX_EMITTERS
            if (self%emitters(id)%used) cycle
            self%emitters(id) = emitter(used=.true.)
            return
        end do
        id = 0
    end function create

    ! Entfernt die Quelle; ihre Partikel leben zu Ende.
    subroutine remove(self, id)
        class(effect_system), intent(inout) :: self
        integer, intent(in) :: id

        if (id >= 1 .and. id <= MAX_EMITTERS) self%emitters(id)%rate = 0.0_c_float
        if (id >= 1 .and. id <= MAX_EMITTERS) self%emitters(id)%used = .false.
    end subroutine remove

    ! Stößt auf einen Schlag amount Partikel aus (Explosion, Funkenregen).
    subroutine burst(self, id, amount, eye)
        class(effect_system), intent(inout) :: self
        integer, intent(in) :: id, amount
        real(c_float), intent(in) :: eye(3)

        integer :: i

        if (id < 1 .or. id > MAX_EMITTERS) return
        if (.not. self%emitters(id)%used) return
        ! Mehr als der Partikelvorrat fasst, kann ein Stoß nicht erzeugen; die Grenze verhindert außerdem, dass
        ! eine Riesenzahl aus dem Skript die Schleife (und ihre Zählvariable) überlaufen lässt.
        do i = 1, min(amount, MAX_PARTICLES)
            call self%spawn(id, eye, 0.0_c_float)
        end do
    end subroutine burst

    ! Ein Zeitschritt: Tote entfernen, alle bewegen, neue erzeugen. eye ist der Ort der Kamera (für Quellen, die
    ! ihr folgen).
    ! wind: Geschwindigkeit der Luft; was gebremst wird (drag), wird auf sie hin gebremst und treibt so mit.
    subroutine step(self, dt, eye, wind)
        class(effect_system), intent(inout) :: self
        real(c_float), intent(in) :: dt, eye(3)
        real(c_float), intent(in), optional :: wind(3)

        integer :: i, kept, id, born
        real(c_float) :: pull(MAX_EMITTERS), slow(MAX_EMITTERS), air(3)

        if (.not. allocated(self%x) .or. dt <= 0.0_c_float) return
        ! Schwerkraft und Bremsen je Quelle als zusammenhängende Arrays für den Kern.
        pull = self%emitters%gravity
        slow = self%emitters%drag
        air = 0.0_c_float
        if (present(wind)) air = wind
        self%air = air
        ! Tempo der Kamera; ein Sprung (Schnitt, Versetzen) zählt nicht als Bewegung.
        self%eye_velocity = 0.0_c_float
        if (self%eye_known) self%eye_velocity = (eye - self%last_eye) / dt
        if (norm2(self%eye_velocity) > EYE_SPEED_LIMIT) self%eye_velocity = 0.0_c_float
        self%last_eye = eye
        self%eye_known = .true.
        if (self%count > 0) call move_kernel(self%x(:self%count), self%y(:self%count), self%z(:self%count), &
                                             self%vx(:self%count), self%vy(:self%count), self%vz(:self%count), &
                                             self%age(:self%count), self%source(:self%count), pull, slow, air, dt)
        ! Was sein Leben hinter sich hat, verschwindet; die Übrigen rücken in ihrer Reihenfolge auf.
        kept = 0
        do i = 1, self%count
            if (self%age(i) >= self%life(i)) cycle
            kept = kept + 1
            if (kept == i) cycle
            self%x(kept) = self%x(i)
            self%y(kept) = self%y(i)
            self%z(kept) = self%z(i)
            self%vx(kept) = self%vx(i)
            self%vy(kept) = self%vy(i)
            self%vz(kept) = self%vz(i)
            self%age(kept) = self%age(i)
            self%life(kept) = self%life(i)
            self%source(kept) = self%source(i)
        end do
        self%count = kept
        call self%strike_cover(eye)

        do id = 1, MAX_EMITTERS
            associate (e => self%emitters(id))
                if (.not. e%used .or. e%rate <= 0.0_c_float) cycle
                e%owed = e%owed + e%rate * dt
                born = int(e%owed)
                e%owed = e%owed - real(born, c_float)
                do i = 1, born
                    ! Über den Zeitschritt verteilt geboren, damit schnelle Partikel keine Schübe bilden.
                    call self%spawn(id, eye, dt * real(i - 1, c_float) / real(born, c_float))
                end do
            end associate
        end do
    end subroutine step

    ! Schreibt die Partikel als Zahlenreihe für den Renderer (SPRITE_FLOATS je Partikel) und liefert ihre Zahl.
    ! Mit den Gruppen stehen die Partikel nach Bild geordnet in der Reihe: zuerst alle ohne Bild (Gruppe 1, auch
    ! wenn es keine gibt), dann je Quelle mit Bild eine Gruppe. group_first zählt ab 0, group_emitter nennt die
    ! Quelle (0 für die erste Gruppe). Ohne die Gruppen stehen sie in der Reihenfolge ihres Entstehens, alle als
    ! Scheibchen.
    subroutine fill(self, data, listed, group_first, group_count, group_emitter, groups)
        class(effect_system), intent(in) :: self
        real(c_float), intent(out) :: data(:)
        integer, intent(out) :: listed
        integer, intent(out), optional :: group_first(:), group_count(:), group_emitter(:), groups

        integer :: i, g, room, passes, group_of(MAX_EMITTERS), found(MAX_EMITTERS + 1), taken(MAX_EMITTERS + 1)

        room = size(data) / SPRITE_FLOATS
        listed = 0
        if (.not. present(groups)) then
            do i = 1, min(self%count, room)
                listed = listed + 1
                call write_sprite(self, i, listed, .false., data)
            end do
            return
        end if
        ! Gruppe je Quelle: 1 ohne Bild; je Quelle mit Bild in aufsteigender Nummer die nächste; 0 für eine Quelle mit
        ! Bild, für die kein Platz in den Gruppen mehr ist (ihre Partikel fehlen in der Reihe).
        passes = 0
        group_of = 1
        do i = 1, MAX_EMITTERS
            if (.not. self%emitters(i)%imaged) cycle
            group_of(i) = 0
            if (.not. self%emitters(i)%used .or. passes + 1 >= size(group_first)) cycle
            passes = passes + 1
            group_of(i) = passes + 1
            group_emitter(passes + 1) = i
        end do
        groups = passes + 1
        group_emitter(1) = 0
        if (passes == 0) then
            ! Ohne Gruppen mit Bild: ein Durchgang, in der Reihenfolge des Entstehens.
            group_first(1) = 0
            do i = 1, self%count
                if (listed >= room) exit
                if (group_of(self%source(i)) /= 1) cycle
                listed = listed + 1
                call write_sprite(self, i, listed, .false., data)
            end do
            group_count(1) = listed
            return
        end if
        ! Zählen, dann jedes Partikel an seinen Platz: Die Gruppen stehen nacheinander, in jeder die Partikel in der
        ! Reihenfolge ihres Entstehens; reicht die Reihe nicht, verlieren die hinteren Gruppen zuerst. Zwei Durchgänge
        ! über die Partikel statt einem je Gruppe (bei 512 Quellen mit Bild sonst 512).
        found = 0
        do i = 1, self%count
            g = group_of(self%source(i))
            if (g > 0) found(g) = found(g) + 1
        end do
        do g = 1, groups
            group_first(g) = listed
            group_count(g) = min(found(g), room - listed)
            listed = listed + group_count(g)
        end do
        taken = 0
        do i = 1, self%count
            g = group_of(self%source(i))
            if (g < 1) cycle
            if (taken(g) >= group_count(g)) cycle
            taken(g) = taken(g) + 1
            call write_sprite(self, i, group_first(g) + taken(g), g > 1, data)
        end do
    end subroutine fill

    ! Schreibt das Partikel i an die Stelle place der Zahlenreihe.
    pure subroutine write_sprite(self, i, place, imaged, data)
        type(effect_system), intent(in) :: self
        integer, intent(in) :: i, place
        logical, intent(in) :: imaged
        real(c_float), intent(inout) :: data(:)

        integer :: base, shown
        real(c_float) :: t, tint(4)

        associate (e => self%emitters(self%source(i)))
            t = min(max(self%age(i) / self%life(i), 0.0_c_float), 1.0_c_float)
            base = (place - 1) * SPRITE_FLOATS
            data(base + 1:base + 3) = [self%x(i), self%y(i), self%z(i)]
            data(base + 4) = e%size(1) + t * (e%size(2) - e%size(1))
            if (e%middle_at <= 0.0_c_float .or. e%middle_at >= 1.0_c_float) then
                tint = e%color(:, 1) + t * (e%color(:, 2) - e%color(:, 1))
            else if (t < e%middle_at) then
                tint = e%color(:, 1) + t / e%middle_at * (e%middle - e%color(:, 1))
            else
                tint = e%middle + (t - e%middle_at) / (1.0_c_float - e%middle_at) * (e%color(:, 2) - e%middle)
            end if
            ! Farbe schon mit der Deckkraft malgenommen; Deckkraft 0 heißt dann: kommt zum Bild dazu.
            data(base + 5:base + 7) = tint(1:3) * tint(4)
            data(base + 8) = merge(0.0_c_float, tint(4), e%additive)
            data(base + 9:base + 11) = e%stretch * [self%vx(i), self%vy(i), self%vz(i)]
            ! Eigenleuchten von 0 bis 1, darüber in Zweierschritten die Gestalt.
            shown = e%shape
            if (imaged) shown = merge(SHAPE_IMAGE, SHAPE_IMAGE_FLAT, e%shape == SHAPE_DISC)
            data(base + 12) = e%glow + 2.0_c_float * real(shown, c_float)
        end associate
    end subroutine write_sprite

    ! Übernimmt die Karte der obersten Höhen (siehe cover).
    subroutine set_cover(self, corner, cell, heights)
        class(effect_system), intent(inout) :: self
        real(c_float), intent(in) :: corner(2), cell, heights(:, :)

        self%cover_corner = corner
        self%cover_cell = cell
        self%cover = heights
    end subroutine set_cover

    ! Was unter die Karte der obersten Höhen gefallen ist, schlägt dort auf.
    subroutine strike_cover(self, eye)
        class(effect_system), intent(inout) :: self
        real(c_float), intent(in) :: eye(3)

        integer :: i, a, b, living

        if (.not. allocated(self%cover)) return
        if (.not. any(self%emitters%used .and. self%emitters%collide == COLLIDE_COVER)) return
        ! Nur was schon lebte: Was ein Aufschlag ausstößt, kommt hinten dazu.
        living = self%count
        do i = 1, living
            if (self%emitters(self%source(i))%collide /= COLLIDE_COVER .or. self%vy(i) >= 0.0_c_float) cycle
            a = floor((self%x(i) - self%cover_corner(1)) / self%cover_cell) + 1
            b = floor((self%z(i) - self%cover_corner(2)) / self%cover_cell) + 1
            if (a < 1 .or. a > size(self%cover, 1) .or. b < 1 .or. b > size(self%cover, 2)) cycle
            if (self%y(i) > self%cover(a, b)) cycle
            call self%strike(i, [self%x(i), self%cover(a, b), self%z(i)], [0.0_c_float, 1.0_c_float, 0.0_c_float], eye)
        end do
    end subroutine strike_cover

    ! Das Partikel i schlägt am Ort point auf eine Fläche mit der Normale normal: Es springt ab oder vergeht, und
    ! die Quelle für den Aufschlag stößt dort aus.
    subroutine strike(self, i, point, normal, eye)
        class(effect_system), intent(inout) :: self
        integer, intent(in) :: i
        real(c_float), intent(in) :: point(3), normal(3), eye(3)

        real(c_float) :: velocity(3), into, amount
        integer :: k, born

        if (i < 1 .or. i > self%count) return
        self%strikes = self%strikes + 1
        associate (e => self%emitters(self%source(i)))
            velocity = [self%vx(i), self%vy(i), self%vz(i)]
            into = dot_product(velocity, normal)
            if (e%bounce > 0.0_c_float .and. -into * e%bounce > REST_SPEED) then
                ! Abspringen: Der Anteil in die Fläche hinein kehrt um und verliert an Tempo, der längs bleibt.
                velocity = velocity - (1.0_c_float + e%bounce) * into * normal
                self%vx(i) = velocity(1)
                self%vy(i) = velocity(2)
                self%vz(i) = velocity(3)
                self%x(i) = point(1) + 0.01_c_float * normal(1)
                self%y(i) = point(2) + 0.01_c_float * normal(2)
                self%z(i) = point(3) + 0.01_c_float * normal(3)
            else
                self%age(i) = self%life(i)
                self%x(i) = point(1)
                self%y(i) = point(2)
                self%z(i) = point(3)
            end if
            if (e%splash < 1 .or. e%splash > MAX_EMITTERS) return
            if (.not. self%emitters(e%splash)%used) return
            ! Der Bruchteil entscheidet per Zufall über ein weiteres.
            amount = e%splash_count
            born = int(amount)
            if (0.5_c_float * (self%chance() + 1.0_c_float) < amount - real(born, c_float)) born = born + 1
            do k = 1, born
                call self%spawn(e%splash, eye, 0.0_c_float, point + 0.02_c_float * normal)
            end do
        end associate
    end subroutine strike

    ! Ein neues Partikel der Quelle id, als wäre es schon ahead Sekunden alt. at: Es entsteht um diesen Ort statt um
    ! den der Quelle.
    subroutine spawn(self, id, eye, ahead, at)
        class(effect_system), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: eye(3), ahead
        real(c_float), intent(in), optional :: at(3)

        integer :: i
        real(c_float) :: origin(3), fall

        if (self%count >= MAX_PARTICLES) then
            call limit_miss("Partikel", 1, MAX_PARTICLES)
            return
        end if
        associate (e => self%emitters(id))
            self%count = self%count + 1
            i = self%count
            origin = e%position
            if (present(at)) then
                origin = at
            else if (e%follow) then
                origin = origin + eye
                ! Was über der Kamera entsteht und fällt, braucht eine Weile bis auf ihre Höhe. In der Zeit trägt
                ! es der Wind ab, und die Kamera ist weitergeflogen: Die Quelle hält um beides vor, sonst fiele
                ! der Regen im Sturm neben der Kamera und bliebe bei schnellem Flug als Vorhang hinter ihr zurück.
                if (e%velocity(2) < -1.0e-3_c_float .and. e%position(2) > 0.0_c_float) then
                    fall = min(e%position(2) / (-e%velocity(2)), e%life)
                    origin(1) = origin(1) + (self%eye_velocity(1) - e%windy * self%air(1)) * fall
                    origin(3) = origin(3) + (self%eye_velocity(3) - e%windy * self%air(3)) * fall
                end if
            end if
            self%vx(i) = e%velocity(1) + e%spread * self%chance() + e%windy * self%air(1)
            self%vy(i) = e%velocity(2) + e%spread * self%chance()
            self%vz(i) = e%velocity(3) + e%spread * self%chance() + e%windy * self%air(3)
            self%x(i) = origin(1) + e%box(1) * self%chance() + self%vx(i) * ahead
            self%y(i) = origin(2) + e%box(2) * self%chance() + self%vy(i) * ahead
            self%z(i) = origin(3) + e%box(3) * self%chance() + self%vz(i) * ahead
            self%life(i) = e%life * (1.0_c_float - e%life_variation * 0.5_c_float * (self%chance() + 1.0_c_float))
            self%age(i) = ahead
            self%source(i) = id
        end associate
    end subroutine spawn

    ! Eine Zufallszahl von -1 bis 1 aus einer festen Folge.
    function chance(self) result(value)
        class(effect_system), intent(inout) :: self
        real(c_float) :: value

        ! In 64 Bit gerechnet: In 32 Bit liefe das Produkt über (der UB-Sanitizer meldet das); die unteren 31 Bit
        ! und damit die Folge sind dieselben.
        self%seed = int(iand(int(self%seed, int64) * 1103515245_int64 + 12345_int64, 2147483647_int64))
        value = real(iand(ishft(self%seed, -8), 65535), c_float) / 32767.5_c_float - 1.0_c_float
    end function chance

    ! Bewegt alle Partikel um dt: Schwerkraft und Bremsen nach ihrer Quelle.
    pure subroutine move_kernel(x, y, z, vx, vy, vz, age, source, gravity, drag, air, dt)
        real(c_float), contiguous, intent(inout) :: x(:), y(:), z(:), vx(:), vy(:), vz(:), age(:)
        integer, contiguous, intent(in) :: source(:)
        real(c_float), intent(in) :: gravity(:), drag(:), air(3), dt

        integer :: i
        real(c_float) :: slow

        do concurrent (i = 1:size(x)) local(slow)
            slow = max(0.0_c_float, 1.0_c_float - drag(source(i)) * dt)
            vx(i) = air(1) + (vx(i) - air(1)) * slow
            vy(i) = (vy(i) + FALL * gravity(source(i)) * dt) * slow
            vz(i) = air(3) + (vz(i) - air(3)) * slow
            x(i) = x(i) + vx(i) * dt
            y(i) = y(i) + vy(i) * dt
            z(i) = z(i) + vz(i) * dt
            age(i) = age(i) + dt
        end do
    end subroutine move_kernel

end module effects
