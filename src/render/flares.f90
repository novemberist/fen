! Gezielte Flares: optische Elemente (Scheibchen, Ringe, Sterne) entlang der Linie von einer
! ausdrücklich markierten Lichtquelle durch die Bildmitte. Höchstens 32 Quellen (Ort in der Welt, eine Lampe oder die
! Sonne) mit je einem Profil aus höchstens acht Elementen. Ob eine Quelle zu sehen ist, entscheidet die Grafikkarte
! in jedem Bild aus der aktuellen Tiefe (neun Proben über die projizierte Scheibe, ohne Verlauf und ohne Rücklesen);
! alle Elemente einer Quelle nehmen denselben Wert. Dieses Modul hält den Vorrat (Profile und Quellen mit Kennungen
! aus Platz und Generation), den Bildauftrag als Wert und die Rechnung ohne Grafikkarte: Projektion, Randfenster,
! Kegel einer Lampe, Lage und Helligkeit der Elemente. Dazu die Dauerblendung: ein breiter Schleier
! um jede sichtbare Quelle, der mit dem Winkel zwischen Blickstrahl und Quelle abfällt (Stärke für alle, Abnahme mit
! der Reichweite einer Lampe).
module flares
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    integer, parameter, public :: MAX_FLARES = 32, MAX_FLARE_PROFILES = 16, FLARE_ELEMENTS = 8
    ! Höchstens so viele Elemente zeichnet ein Bild (jede Quelle mit vollem Profil).
    integer, parameter, public :: MAX_FLARE_DRAWS = MAX_FLARES * FLARE_ELEMENTS
    ! Arten der Elemente: weiches Scheibchen, Ring, Stern mit zwei, drei oder vier Achsen (vier, sechs, acht Strahlen).
    integer, parameter, public :: FLARE_DISC = 0, FLARE_RING = 1, FLARE_STAR = 2, FLARE_STAR3 = 3, FLARE_STAR4 = 4
    integer, parameter, public :: FLARE_KINDS = 5
    ! Wo eine Quelle steht: nirgends (aus), an einem Ort der Welt, an einer Lampe, die Sonne.
    integer, parameter, public :: PLACE_NONE = 0, PLACE_WORLD = 1, PLACE_LIGHT = 2, PLACE_SUN = 3
    ! Grenzen der Angaben.
    real(c_float), parameter, public :: FLARE_MAX_AXIS = 2.0_c_float, FLARE_MIN_SIZE = 0.001_c_float, &
        FLARE_MAX_SIZE = 1.0_c_float, FLARE_MIN_ASPECT = 0.125_c_float, FLARE_MAX_ASPECT = 8.0_c_float, &
        FLARE_MAX_COLOR = 16.0_c_float, FLARE_MAX_ELEMENT_STRENGTH = 2.0_c_float, FLARE_MAX_RADIUS = 10.0_c_float, &
        FLARE_MAX_STRENGTH = 16.0_c_float
    ! Bezugsfläche der Helligkeit: Ein Element gibt color · strength auf der Fläche eines Scheibchens mit Durchmesser
    ! 0,1 Bildhöhen ab; größere Elemente verteilen dieselbe Energie, kleinere bündeln sie.
    real(c_float), parameter, public :: FLARE_REFERENCE_AREA = 0.0078539816_c_float
    ! Größter Beitrag eines Elements je Bildpunkt (nach manueller Belichtung): 256 Elemente bleiben so im Halbzahlformat.
    real(c_float), parameter, public :: FLARE_ELEMENT_CAP = 200.0_c_float
    ! Projizierter Radius einer Quelle in Bildpunkten der Szene: unter einem halben Bildpunkt wird er angehoben, über 32
    ! begrenzt (die neun Proben liegen dann weit auseinander, das genügt für die Frage „wie viel ist frei“).
    real(c_float), parameter, public :: FLARE_MIN_PIXELS = 0.5_c_float, FLARE_MAX_PIXELS = 32.0_c_float
    ! Randfenster: Innerhalb dieses Anteils der halben Bildbreite und -höhe vom Rand blendet eine Quelle weich aus.
    real(c_float), parameter, public :: FLARE_EDGE = 0.05_c_float
    ! Winkelradius der Sonnenscheibe des Atmosphärenhimmels (shaders/atmosphere_sky.frag).
    real(c_float), parameter, public :: SUN_DISC_RADIUS = 0.004625123_c_float
    ! Dauerblendung: Form des Schleiers über der Sehne c = |Blickstrahl − Richtung zur Quelle| (beide Länge 1, c ist
    ! 2·sin(θ/2), für kleine Winkel θ selbst): CORE²/(c² + CORE²), ab FADE weich auf null bei END. CORE ist die Sehne
    ! von 1 Grad (halbe Helligkeit), FADE die von 30 und END die von 45 Grad; dazwischen fällt der Schleier wie 1/θ²
    ! (die Form von Stiles und Holladay). Diese Werte stehen auch in shaders/glare.frag.
    real(c_float), parameter, public :: GLARE_CORE = 0.017453071_c_float, GLARE_FADE = 0.51763809_c_float, &
        GLARE_END = 0.76536686_c_float
    ! Größte Stärke der Dauerblendung und größter Beitrag einer Quelle je Bildpunkt (wie FLARE_ELEMENT_CAP).
    real(c_float), parameter, public :: GLARE_MAX_STRENGTH = 1.0_c_float, GLARE_CAP = 200.0_c_float

    ! Ein Element eines Profils.
    type, public :: flare_element
        integer :: kind = FLARE_DISC
        ! Lage auf der Linie Bildmitte → Quelle: Mitte + axis · (Quelle − Mitte); 1 an der Quelle, 0 in der Mitte,
        ! −1 gespiegelt.
        real(c_float) :: axis = 1.0_c_float
        real(c_float) :: size = 0.1_c_float        ! Durchmesser in Bildhöhen
        real(c_float) :: aspect = 1.0_c_float      ! Breite durch Höhe auf dem Bild
        real(c_float) :: color(3) = 1.0_c_float    ! linear Rec.709
        real(c_float) :: strength = 1.0_c_float
    end type flare_element

    type :: profile_slot
        integer :: generation = 0
        logical :: used = .false.       ! belegt (vom Besitzer oder von Quellen gehalten)
        logical :: owned = .false.      ! die Kennung des Besitzers gilt noch
        logical :: sealed = .false.     ! an eine Quelle gebunden: keine Elemente mehr hinzu
        integer :: holders = 0          ! Quellen mit diesem Profil
        integer :: count = 0
        type(flare_element) :: elements(FLARE_ELEMENTS)
    end type profile_slot

    type :: source_slot
        integer :: generation = 0
        logical :: used = .false.
        integer :: profile = 0          ! Platz des Profils
        integer :: place = PLACE_NONE
        real(c_float) :: position(3) = 0.0_c_float
        real(c_float) :: radius = 0.1_c_float
        integer :: light = -1           ! Nummer der Lampe bei PLACE_LIGHT
        real(c_float) :: color(3) = 1.0_c_float
        real(c_float) :: strength = 1.0_c_float
    end type source_slot

    ! Der Vorrat. Nur im Hauptthread benutzen; Kennungen tragen Platz und Generation, eine erschöpfte Generation wird
    ! nicht umgebrochen (der Platz bleibt dann frei).
    type, public :: flare_store
        type(profile_slot) :: profiles(MAX_FLARE_PROFILES)
        type(source_slot) :: sources(MAX_FLARES)
        ! Dauerblendung: Stärke des Schleiers aller Quellen, 0 (aus) bis 1.
        real(c_float) :: glare = 0.0_c_float
    contains
        procedure :: create_profile, add_element, remove_profile, profile_size, set_glare
        procedure :: create, remove, set_position, set_radius, set_light, set_sun, set_strength, set_color
        procedure :: light_removed, clear_sources, clear_all, alive, place_of, profiles_used, sources_used
        procedure, private :: release_slot
    end type flare_store

    ! Der Bildauftrag: alles, was der Renderer für ein Bild braucht, als Wert (Fotos zeichnen aus der Kopie). Lampen
    ! sind darin schon zu Ort und Kegel aufgelöst; die Sonne nimmt der Renderer aus dem Lichtstand des Bildes.
    type, public :: flare_frame
        integer :: count = 0
        integer :: place(MAX_FLARES) = PLACE_NONE      ! PLACE_WORLD oder PLACE_SUN
        real(c_float) :: position(3, MAX_FLARES) = 0.0_c_float
        real(c_float) :: radius(MAX_FLARES) = 0.0_c_float
        real(c_float) :: color(3, MAX_FLARES) = 0.0_c_float   ! Farbe mal Stärke der Quelle
        ! Kegel einer Lampe: Richtung, Kosinus des inneren und des äußeren Winkels (äußerer ≤ 0: kein Kegel).
        real(c_float) :: cone(5, MAX_FLARES) = 0.0_c_float
        integer :: elements(MAX_FLARES) = 0
        type(flare_element) :: element(FLARE_ELEMENTS, MAX_FLARES)
        ! Dauerblendung: Stärke (0: aus) und je Quelle die Reichweite ihrer Lampe (0: keine Abnahme mit dem Abstand).
        real(c_float) :: glare = 0.0_c_float
        real(c_float) :: reach(MAX_FLARES) = 0.0_c_float
    end type flare_frame

    ! Eine Quelle, wie das Bild sie sieht (projiziert auf der CPU).
    type, public :: flare_projection
        logical :: shown = .false.          ! vor der Kamera und nicht ganz außerhalb des Bildes
        real(c_float) :: ndc(2) = 0.0_c_float        ! Mitte im Bild, −1 bis 1, y nach oben
        real(c_float) :: depth = 1.0_c_float         ! Tiefe der Vorderseite der Quelle (0 nah bis 1 fern)
        real(c_float) :: pixels = 0.0_c_float        ! Radius in Bildpunkten der Szene
        real(c_float) :: window = 0.0_c_float        ! Randfenster 0 bis 1
        real(c_float) :: color(3) = 0.0_c_float      ! Farbe mal Stärke mal Kegel
        real(c_float) :: reach = 1.0_c_float         ! Abnahme der Blendung mit dem Abstand zur Lampe, 0 bis 1
    end type flare_projection

    type(flare_store), save, public :: flare_sources

    public :: element_valid, flare_shape, shape_area, project_flare, edge_window, cone_factor, place_element, &
        element_amplitude, flare_handle_valid, reach_factor, glare_spread, glare_direction, glare_solid_angle

contains

    ! ---- Vorrat ------------------------------------------------------------------------------------------------

    pure integer function handle_of(slot, generation, size) result(handle)
        integer, intent(in) :: slot, generation, size
        handle = generation * size + slot - 1
    end function handle_of

    ! Platz zur Kennung oder 0.
    pure integer function profile_slot_of(self, profile) result(slot)
        class(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: profile

        slot = 0
        if (profile < 0) return
        slot = mod(profile, MAX_FLARE_PROFILES) + 1
        if (.not. (self%profiles(slot)%owned .and. self%profiles(slot)%generation == profile / MAX_FLARE_PROFILES)) &
            slot = 0
    end function profile_slot_of

    pure integer function source_slot_of(self, flare) result(slot)
        class(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: flare

        slot = 0
        if (flare < 0) return
        slot = mod(flare, MAX_FLARES) + 1
        if (.not. (self%sources(slot)%used .and. self%sources(slot)%generation == flare / MAX_FLARES)) slot = 0
    end function source_slot_of

    pure logical function flare_handle_valid(self, flare) result(valid)
        type(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: flare
        valid = source_slot_of(self, flare) > 0
    end function flare_handle_valid

    ! Leeres Profil; Kennung oder −1, wenn alle 16 Plätze belegt sind.
    function create_profile(self) result(profile)
        class(flare_store), intent(inout) :: self
        integer(c_int) :: profile

        integer :: slot

        profile = -1
        do slot = 1, MAX_FLARE_PROFILES
            if (self%profiles(slot)%used) cycle
            if (self%profiles(slot)%generation >= huge(0) / MAX_FLARE_PROFILES - 1) cycle
            self%profiles(slot)%generation = self%profiles(slot)%generation + 1
            self%profiles(slot)%used = .true.
            self%profiles(slot)%owned = .true.
            self%profiles(slot)%sealed = .false.
            self%profiles(slot)%holders = 0
            self%profiles(slot)%count = 0
            profile = int(handle_of(slot, self%profiles(slot)%generation, MAX_FLARE_PROFILES), c_int)
            return
        end do
    end function create_profile

    ! Ob die Angaben eines Elements gelten (alle endlich und in ihren Grenzen).
    pure logical function element_valid(element) result(valid)
        type(flare_element), intent(in) :: element

        valid = .false.
        if (element%kind < 0 .or. element%kind >= FLARE_KINDS) return
        if (.not. all(ieee_is_finite([element%axis, element%size, element%aspect, element%color, element%strength]))) return
        if (abs(element%axis) > FLARE_MAX_AXIS) return
        if (element%size < FLARE_MIN_SIZE .or. element%size > FLARE_MAX_SIZE) return
        if (element%aspect < FLARE_MIN_ASPECT .or. element%aspect > FLARE_MAX_ASPECT) return
        if (any(element%color < 0.0_c_float) .or. any(element%color > FLARE_MAX_COLOR)) return
        if (element%strength < 0.0_c_float .or. element%strength > FLARE_MAX_ELEMENT_STRENGTH) return
        valid = .true.
    end function element_valid

    ! Ein Element ans Profil; nur vor der ersten Bindung an eine Quelle und höchstens acht. Fehler: false, unverändert.
    logical function add_element(self, profile, element) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: profile
        type(flare_element), intent(in) :: element

        integer :: slot

        ok = .false.
        slot = profile_slot_of(self, profile)
        if (slot == 0) return
        if (self%profiles(slot)%sealed .or. self%profiles(slot)%count >= FLARE_ELEMENTS) return
        if (.not. element_valid(element)) return
        self%profiles(slot)%count = self%profiles(slot)%count + 1
        self%profiles(slot)%elements(self%profiles(slot)%count) = element
        ok = .true.
    end function add_element

    ! Zahl der Elemente oder −1 für eine ungültige Kennung.
    integer function profile_size(self, profile) result(count)
        class(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: profile

        integer :: slot

        count = -1
        slot = profile_slot_of(self, profile)
        if (slot > 0) count = self%profiles(slot)%count
    end function profile_size

    ! Gibt die Kennung des Besitzers zurück; Quellen mit diesem Profil behalten es, bis sie gehen. Mehrfach sicher.
    subroutine remove_profile(self, profile)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: profile

        integer :: slot

        slot = profile_slot_of(self, profile)
        if (slot == 0) return
        self%profiles(slot)%owned = .false.
        if (self%profiles(slot)%holders == 0) self%profiles(slot)%used = .false.
    end subroutine remove_profile

    ! Neue Quelle mit einem Profil, das Elemente hat; anfangs ohne Ort (aus), weiß, Stärke 1. Kennung oder −1.
    function create(self, profile) result(flare)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: profile
        integer(c_int) :: flare

        integer :: slot, owner

        flare = -1
        owner = profile_slot_of(self, profile)
        if (owner == 0) return
        if (self%profiles(owner)%count == 0) return
        do slot = 1, MAX_FLARES
            if (self%sources(slot)%used) cycle
            if (self%sources(slot)%generation >= huge(0) / MAX_FLARES - 1) cycle
            self%sources(slot) = source_slot(generation=self%sources(slot)%generation + 1, used=.true., profile=owner)
            self%profiles(owner)%sealed = .true.
            self%profiles(owner)%holders = self%profiles(owner)%holders + 1
            flare = int(handle_of(slot, self%sources(slot)%generation, MAX_FLARES), c_int)
            return
        end do
    end function create

    subroutine release_slot(self, slot)
        class(flare_store), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: owner

        owner = self%sources(slot)%profile
        self%sources(slot)%used = .false.
        self%sources(slot)%place = PLACE_NONE
        self%sources(slot)%light = -1
        if (owner < 1) return
        self%profiles(owner)%holders = max(self%profiles(owner)%holders - 1, 0)
        if (self%profiles(owner)%holders == 0 .and. .not. self%profiles(owner)%owned) self%profiles(owner)%used = .false.
    end subroutine release_slot

    ! Entfernt die Quelle samt Bindung an Profil und Lampe. Mehrfach sicher; eine alte Kennung trifft nie einen neu
    ! belegten Platz.
    subroutine remove(self, flare)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare

        integer :: slot

        slot = source_slot_of(self, flare)
        if (slot > 0) call release_slot(self, slot)
    end subroutine remove

    ! Ort in der Welt und Radius der Leuchtfläche (0 bis 10). Fehler: false, unverändert.
    logical function set_position(self, flare, position, radius) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: position(3), radius

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([position, radius]))) return
        if (radius < 0.0_c_float .or. radius > FLARE_MAX_RADIUS) return
        self%sources(slot)%place = PLACE_WORLD
        self%sources(slot)%light = -1
        self%sources(slot)%position = position
        self%sources(slot)%radius = radius
        ok = .true.
    end function set_position

    ! Nur der Radius (für eine Lampe oder einen schon gesetzten Ort).
    logical function set_radius(self, flare, radius) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: radius

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (.not. ieee_is_finite(radius)) return
        if (radius < 0.0_c_float .or. radius > FLARE_MAX_RADIUS) return
        self%sources(slot)%radius = radius
        ok = .true.
    end function set_radius

    ! Bindet an eine Lampe; ob sie lebt, prüft der Aufrufer (alive_light). −1 löst die Bindung (die Quelle ist dann aus).
    logical function set_light(self, flare, light, alive_light) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare, light
        logical, intent(in) :: alive_light

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (light == -1) then
            if (self%sources(slot)%place == PLACE_LIGHT) self%sources(slot)%place = PLACE_NONE
            self%sources(slot)%light = -1
            ok = .true.
            return
        end if
        if (light < 0 .or. .not. alive_light) return
        self%sources(slot)%place = PLACE_LIGHT
        self%sources(slot)%light = light
        ok = .true.
    end function set_light

    ! Die Sonne statt eines Orts; false nimmt nur eine Sonnenquelle zurück (dann aus).
    logical function set_sun(self, flare, enabled) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare
        logical, intent(in) :: enabled

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (enabled) then
            self%sources(slot)%place = PLACE_SUN
            self%sources(slot)%light = -1
        else if (self%sources(slot)%place == PLACE_SUN) then
            self%sources(slot)%place = PLACE_NONE
        end if
        ok = .true.
    end function set_sun

    ! Stärke 0 (aus) bis 16, im Maßstab der Szene.
    logical function set_strength(self, flare, strength) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: strength

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (.not. ieee_is_finite(strength)) return
        if (strength < 0.0_c_float .or. strength > FLARE_MAX_STRENGTH) return
        self%sources(slot)%strength = strength
        ok = .true.
    end function set_strength

    ! Farbe der Quelle, linear 0 bis 16 je Kanal.
    logical function set_color(self, flare, color) result(ok)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: color(3)

        integer :: slot

        ok = .false.
        slot = source_slot_of(self, flare)
        if (slot == 0) return
        if (.not. all(ieee_is_finite(color))) return
        if (any(color < 0.0_c_float) .or. any(color > FLARE_MAX_COLOR)) return
        self%sources(slot)%color = color
        ok = .true.
    end function set_color

    ! Stärke der Dauerblendung, 0 (aus) bis 1. Fehler: false, unverändert.
    logical function set_glare(self, strength) result(ok)
        class(flare_store), intent(inout) :: self
        real(c_float), intent(in) :: strength

        ok = .false.
        if (.not. ieee_is_finite(strength)) return
        if (strength < 0.0_c_float .or. strength > GLARE_MAX_STRENGTH) return
        self%glare = strength
        ok = .true.
    end function set_glare

    ! Eine Lampe ist entfernt: Quellen an ihr verlieren die Bindung sofort (eine neue Lampe auf dem Platz übernimmt
    ! sie nicht).
    subroutine light_removed(self, light)
        class(flare_store), intent(inout) :: self
        integer(c_int), intent(in) :: light

        integer :: slot

        do slot = 1, MAX_FLARES
            if (.not. self%sources(slot)%used) cycle
            if (self%sources(slot)%place /= PLACE_LIGHT .or. self%sources(slot)%light /= light) cycle
            self%sources(slot)%place = PLACE_NONE
            self%sources(slot)%light = -1
        end do
    end subroutine light_removed

    ! Weltleeren: alle Quellen und die Dauerblendung gehen (Schleier des Spielers), Profile des Besitzers bleiben
    ! (Kameraoptik ist Einstellung).
    subroutine clear_sources(self)
        class(flare_store), intent(inout) :: self

        integer :: slot

        do slot = 1, MAX_FLARES
            if (self%sources(slot)%used) call release_slot(self, slot)
        end do
        self%glare = 0.0_c_float
    end subroutine clear_sources

    ! Ende der Engine: alles frei; die Generationen bleiben.
    subroutine clear_all(self)
        class(flare_store), intent(inout) :: self

        integer :: slot

        call self%clear_sources()
        do slot = 1, MAX_FLARE_PROFILES
            self%profiles(slot)%used = .false.
            self%profiles(slot)%owned = .false.
        end do
    end subroutine clear_all

    pure logical function alive(self, flare)
        class(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: flare
        alive = source_slot_of(self, flare) > 0
    end function alive

    ! Art des Orts (PLACE_*) oder −1 für eine ungültige Kennung.
    pure integer function place_of(self, flare) result(place)
        class(flare_store), intent(in) :: self
        integer(c_int), intent(in) :: flare

        integer :: slot

        place = -1
        slot = source_slot_of(self, flare)
        if (slot > 0) place = self%sources(slot)%place
    end function place_of

    pure integer function profiles_used(self) result(count)
        class(flare_store), intent(in) :: self
        count = count_used(self%profiles%used)
    end function profiles_used

    pure integer function sources_used(self) result(count)
        class(flare_store), intent(in) :: self
        count = count_used(self%sources%used)
    end function sources_used

    pure integer function count_used(flags) result(total)
        logical, intent(in) :: flags(:)
        total = count(flags)
    end function count_used

    ! ---- Formen und Helligkeit ---------------------------------------------------------------------------------

    pure real(c_float) function smooth(edge0, edge1, x) result(y)
        real(c_float), intent(in) :: edge0, edge1, x

        real(c_float) :: t

        t = min(max((x - edge0) / (edge1 - edge0), 0.0_c_float), 1.0_c_float)
        y = t * t * (3.0_c_float - 2.0_c_float * t)
    end function smooth

    ! Form eines Elements an der Stelle (x, y) seines eigenen Quadrats −1..1 (0 außerhalb des Einheitskreises).
    ! Dieselbe Rechnung steht in shaders/flare.frag; beide ändern sich zusammen.
    pure real(c_float) function flare_shape(kind, x, y) result(value)
        integer, intent(in) :: kind
        real(c_float), intent(in) :: x, y

        real(c_float), parameter :: PI = 3.14159265_c_float
        real(c_float) :: r, along, across, angle
        integer :: axes, k

        value = 0.0_c_float
        r = sqrt(x * x + y * y)
        if (r >= 1.0_c_float) return
        select case (kind)
        case (FLARE_DISC)
            value = 1.0_c_float - smooth(0.7_c_float, 1.0_c_float, r)
        case (FLARE_RING)
            value = exp(-((r - 0.8_c_float) / 0.08_c_float)**2) * (1.0_c_float - smooth(0.9_c_float, 1.0_c_float, r))
        case default
            ! Stern: dünne Strahlen, die zur Spitze hin auslaufen, und ein weiches Zentrum.
            axes = kind - FLARE_STAR + 2
            value = 0.6_c_float * exp(-(r / 0.08_c_float)**2)
            do k = 0, axes - 1
                angle = PI * real(k, c_float) / real(axes, c_float)
                along = abs(x * cos(angle) + y * sin(angle))
                across = abs(-x * sin(angle) + y * cos(angle))
                value = value + (1.0_c_float - along)**2 * exp(-(across / 0.025_c_float)**2)
            end do
        end select
    end function flare_shape

    ! Fläche der Form im Quadrat −1..1 (Integral über flare_shape), einmal je Art auf einem feinen Raster.
    function shape_area(kind) result(area)
        integer, intent(in) :: kind
        real(c_float) :: area

        integer, parameter :: STEPS = 1024
        real(c_float), save :: known(0:FLARE_KINDS - 1) = -1.0_c_float
        real(real64) :: total, step
        integer :: i, j

        area = 0.0_c_float
        if (kind < 0 .or. kind >= FLARE_KINDS) return
        if (known(kind) < 0.0_c_float) then
            step = 2.0_real64 / STEPS
            total = 0.0_real64
            do j = 1, STEPS
                do i = 1, STEPS
                    total = total + flare_shape(kind, real(-1.0_real64 + (i - 0.5_real64) * step, c_float), &
                                                real(-1.0_real64 + (j - 0.5_real64) * step, c_float))
                end do
            end do
            known(kind) = real(total * step * step, c_float)
        end if
        area = known(kind)
    end function shape_area

    ! Helligkeit je Bildpunkt eines Elements ohne Sichtbarkeit: energy (Farbe mal Stärken, mal manuelle Belichtung) auf
    ! seine Fläche verteilt. half: halbe Breite und Höhe in Bildhöhen.
    function element_amplitude(kind, energy, half) result(amplitude)
        integer, intent(in) :: kind
        real(c_float), intent(in) :: energy(3), half(2)
        real(c_float) :: amplitude(3)

        amplitude = energy * FLARE_REFERENCE_AREA / max(half(1) * half(2) * shape_area(kind), 1.0e-12_c_float)
    end function element_amplitude

    ! Mitte und halbe Größe eines Elements im Bild (−1..1, y nach oben) zur Quelle an source_ndc; aspect ist Breite
    ! durch Höhe des Bildes.
    pure subroutine place_element(element, source_ndc, aspect, center, half)
        type(flare_element), intent(in) :: element
        real(c_float), intent(in) :: source_ndc(2), aspect
        real(c_float), intent(out) :: center(2), half(2)

        center = element%axis * source_ndc
        ! Durchmesser in Bildhöhen; eine Bildhöhe ist in y 2 und in x 2/aspect.
        half = [element%size * element%aspect / aspect, element%size]
    end subroutine place_element

    ! ---- Projektion --------------------------------------------------------------------------------------------

    ! Randfenster der Mitte einer Quelle: 1 im Bild, zum Rand weich auf 0, außerhalb 0.
    pure real(c_float) function edge_window(ndc) result(window)
        real(c_float), intent(in) :: ndc(2)

        real(c_float) :: inside

        inside = min(1.0_c_float - abs(ndc(1)), 1.0_c_float - abs(ndc(2)))
        window = smooth(0.0_c_float, FLARE_EDGE, inside)
    end function edge_window

    ! Wie viel eines Strahlers das Auge trifft: wie in shaders/lamps.glsl voll im inneren Kegel, zum äußeren weich auf
    ! null (dort quadratisch). Ohne Kegel 1.
    pure real(c_float) function cone_factor(cone, position, eye) result(factor)
        real(c_float), intent(in) :: cone(5), position(3), eye(3)

        real(c_float) :: toward(3), length, inside

        factor = 1.0_c_float
        if (cone(5) <= 0.0_c_float) return
        toward = eye - position
        length = norm2(toward)
        if (length <= 1.0e-6_c_float) return
        inside = (dot_product(toward / length, cone(1:3)) - cone(5)) / max(cone(4) - cone(5), 1.0e-3_c_float)
        inside = min(max(inside, 0.0_c_float), 1.0_c_float)
        factor = inside * inside
    end function cone_factor

    ! Projiziert Quelle k des Auftrags mit der Matrix des Bildes. Die Rechnung läuft doppelt genau; die Tiefe ist die
    ! der Vorderseite (um den Radius zur Kamera hin), damit die eigene Leuchtfläche bis zu diesem Radius nicht verdeckt.
    ! sun: Richtung zur Sonne (für PLACE_SUN), sun_radius ihr Winkelradius, sun_color die Farbe ihres Lichts.
    ! tangent: tan(fov_y/2), height: Höhe der Szene in Bildpunkten, near: Nah-Ebene.
    pure function project_flare(frame, k, view_projection, eye, sun, sun_radius, sun_color, tangent, height, near) &
            result(seen)
        type(flare_frame), intent(in) :: frame
        integer, intent(in) :: k
        real(c_float), intent(in) :: view_projection(4, 4), eye(3), sun(3), sun_radius, sun_color(3), tangent, near
        integer, intent(in) :: height
        type(flare_projection) :: seen

        real(real64) :: matrix(4, 4), clip(4), front(4), toward(3), distance, peak
        real(c_float) :: tint(3)

        seen = flare_projection()
        matrix = real(view_projection, real64)
        if (frame%place(k) == PLACE_SUN) then
            clip = matmul(matrix, [real(sun, real64), 0.0_real64])
            if (clip(4) <= 1.0e-6_real64) return
            seen%depth = 1.0_c_float
            seen%pixels = real(real(sun_radius, real64) / real(tangent, real64) * 0.5_real64 * height, c_float)
            peak = maxval(sun_color)
            if (peak <= 0.0_real64) return
            tint = real(sun_color / peak, c_float)
            seen%color = frame%color(:, k) * tint
        else if (frame%place(k) == PLACE_WORLD) then
            clip = matmul(matrix, [real(frame%position(:, k), real64), 1.0_real64])
            if (clip(4) <= real(near, real64)) return
            toward = real(eye, real64) - real(frame%position(:, k), real64)
            distance = norm2(toward)
            ! Steht die Kamera in der Leuchtfläche, liegt deren Vorderseite hinter ihr: nichts verdeckt.
            front = [0.0_real64, 0.0_real64, 0.0_real64, 0.0_real64]
            if (distance > real(frame%radius(k), real64)) then
                front = matmul(matrix, [real(frame%position(:, k), real64) + toward / distance * frame%radius(k), &
                                        1.0_real64])
            end if
            seen%depth = 0.0_c_float
            if (front(4) > real(near, real64)) seen%depth = real(max(front(3) / front(4), 0.0_real64), c_float)
            seen%pixels = real(real(frame%radius(k), real64) / (clip(4) * real(tangent, real64)) * 0.5_real64 * height, &
                               c_float)
            seen%color = frame%color(:, k) * cone_factor(frame%cone(:, k), frame%position(:, k), eye)
            seen%reach = reach_factor(frame%position(:, k), eye, frame%reach(k))
        else
            return
        end if
        seen%ndc = real(clip(1:2) / clip(4), c_float)
        seen%pixels = min(max(seen%pixels, FLARE_MIN_PIXELS), FLARE_MAX_PIXELS)
        seen%window = edge_window(seen%ndc)
        seen%shown = seen%window > 0.0_c_float .and. any(seen%color > 0.0_c_float)
    end function project_flare

    ! ---- Dauerblendung -----------------------------------------------------------------------------------------

    ! Abnahme der Blendung mit dem Abstand d zu einer Lampe der Reichweite r: r²/(r² + d²), nah 1, an der Reichweite ½,
    ! weit wie 1/d² (das Abstandsgesetz, die Reichweite als Maß ihrer Kraft). Nicht null hinter der Reichweite: Eine
    ! Laterne blendet weit über den Fleck hinaus, den sie beleuchtet. reach ≤ 0: keine Abnahme.
    pure real(c_float) function reach_factor(position, eye, reach) result(factor)
        real(c_float), intent(in) :: position(3), eye(3), reach

        factor = 1.0_c_float
        if (reach <= 0.0_c_float) return
        factor = reach * reach / (reach * reach + sum((eye - position)**2))
    end function reach_factor

    ! Form des Schleiers über der Sehne zwischen Blickstrahl und Richtung zur Quelle (beide Länge 1): 1 an der Quelle,
    ! ½ bei GLARE_CORE (1 Grad), dann wie 1/θ², ab GLARE_FADE weich auf 0 bei GLARE_END. Dieselbe Rechnung steht in
    ! shaders/glare.frag.
    pure real(c_float) function glare_spread(chord) result(value)
        real(c_float), intent(in) :: chord

        value = GLARE_CORE * GLARE_CORE / (chord * chord + GLARE_CORE * GLARE_CORE) &
            * (1.0_c_float - smooth(GLARE_FADE, GLARE_END, chord))
    end function glare_spread

    ! Richtung zur Bildstelle ndc (−1..1, y oben) im Raum der Kamera, Länge 1; tangents sind tan der halben Öffnung
    ! waagrecht und senkrecht. Für Quellen und Bildpunkte gleich gerechnet, die Neigung der Kamera steckt schon in ndc.
    pure function glare_direction(ndc, tangents) result(direction)
        real(c_float), intent(in) :: ndc(2), tangents(2)
        real(c_float) :: direction(3)

        direction = [ndc * tangents, -1.0_c_float]
        direction = direction / norm2(direction)
    end function glare_direction

    ! Raumwinkel des Schleiers (Integral von glare_spread über die Kugel): Gesamtenergie = Stärke · Energie der Quelle
    ! mal dieser Zahl. Mit u = c² ist dΩ = π du; doppelt genau auf einem feinen Raster über u.
    function glare_solid_angle() result(solid)
        real(c_float) :: solid

        integer, parameter :: STEPS = 200000
        real(real64), parameter :: PI = 3.14159265358979324_real64
        real(real64) :: total, step, u
        integer :: i

        total = 0.0_real64
        step = real(GLARE_END, real64)**2 / STEPS
        do i = 1, STEPS
            u = (i - 0.5_real64) * step
            total = total + glare_spread(real(sqrt(u), c_float))
        end do
        solid = real(PI * total * step, c_float)
    end function glare_solid_angle

end module flares
