! Umgebung je Bereich: Eine Zone mit Umgebung ist ein Bereich. Was darin steht, bekommt
! dessen Umgebungslicht, Sonnenfarbe und Nebel; ungenannte Felder erbt es von der Umgebung der Szene (das mischt der
! Shader mit den Werten des Bildes, nicht diese Rechnung). Rechenkern ohne Grafik: Tabelle der Bereiche, welcher
! Bereich an einem Punkt gilt (Vorrang: kleinster Rauminhalt, dann kleinere Zonennummer) und mit welchem Gewicht
! (Übergangsband nach innen, Breite blend in Metern; 0: harter Wechsel).
!
! Ein Satz (AREA_SET_FLOATS Zahlen, Aufbau wie in shaders/mesh.frag, area_set_*): 1..3 Umgebungslicht, 4 genannte
! Felder (Bits AREA_*), 5..7 Sonnenfarbe, 8 Gewicht (1: ganz im Bereich), 9..11 eigene Nebelfarbe, 12 Dichte des
! Dunsts je Einheit (3 / Sichtweite, 0: keiner), 13 Anfang, 14 Ende des linearen Nebels, 15..16 frei.
module area_environment
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: zones, only: zone_set, ZONE_SPHERE, ZONE_MESH
    implicit none
    private

    public :: area_table, area_volume, area_depth

    integer, parameter, public :: MAX_AREAS = 256
    ! Sätze je Bild: die Bereiche selbst und je Entity im Übergangsband einer. Die Nummer reist als 512 · Satz in der
    ! Modellmatrix ([1][3], Bits 9..18; darunter Schattenkennzeichen und Lichtebenen, engine_area_environment.f90).
    integer, parameter, public :: MAX_AREA_SETS = 1023, AREA_SET_FLOATS = 16
    integer, parameter, public :: AREA_AMBIENT = 1, AREA_SUN = 2, AREA_FOG_DENSITY = 4, AREA_FOG_RANGE = 8, &
                                  AREA_FOG_COLOR = 16, AREA_ENTITY_FIELDS = 31
    ! Der Bereich nennt Felder, die nach dem Ort der Kamera gelten (die Schicht hält sie selbst).
    integer, parameter, public :: AREA_CAMERA = 32, AREA_FIELDS = 63

    type :: area_table
        integer :: count = 0
        integer :: zone(MAX_AREAS) = -1
        ! Genannte Felder je Bereich (Bits AREA_*), der Satz mit Gewicht 1 und die Breite des Übergangsbands.
        integer :: fields(MAX_AREAS) = 0
        real(c_float) :: values(AREA_SET_FLOATS, MAX_AREAS) = 0.0_c_float
        real(c_float) :: blend(MAX_AREAS) = 0.0_c_float
        ! Rauminhalt (Vorrang) und Mitte der Zone beim letzten Blick (eine versetzte Zone ändert die Zuordnung).
        real(real64) :: volume(MAX_AREAS) = 0.0_real64
        real(c_float) :: center(3, MAX_AREAS) = 0.0_c_float
        ! Zählt jede Änderung an Bereichen; wer Zuordnungen zwischenspeichert, rechnet danach neu.
        integer :: revision = 0
    contains
        procedure :: put
        procedure :: drop
        procedure :: clear
        procedure :: slot_of
        procedure :: refresh
        procedure :: locate
    end type area_table

contains

    ! Setzt die Umgebung des Bereichs der Zone zone (legt ihn an oder ersetzt ihn). Liefert falsch, wenn die Zone
    ! fehlt oder kein Platz mehr ist.
    function put(self, zones, zone, fields, ambient, sun, density, fog_start, fog_end, fog_color, blend) result(ok)
        class(area_table), intent(inout) :: self
        type(zone_set), intent(in) :: zones
        integer, intent(in) :: zone, fields
        real(c_float), intent(in) :: ambient(3), sun(3), density, fog_start, fog_end, fog_color(3), blend
        logical :: ok

        integer :: k

        ok = .false.
        if (.not. zones%exists(zone)) return
        k = self%slot_of(zone)
        if (k == 0) then
            if (self%count >= MAX_AREAS) return
            self%count = self%count + 1
            k = self%count
        end if
        self%zone(k) = zone
        self%fields(k) = iand(fields, AREA_FIELDS)
        self%values(:, k) = 0.0_c_float
        self%values(1:3, k) = ambient
        self%values(4, k) = real(iand(self%fields(k), AREA_ENTITY_FIELDS), c_float)
        self%values(5:7, k) = sun
        self%values(8, k) = 1.0_c_float
        self%values(9:11, k) = fog_color
        self%values(12, k) = density
        self%values(13, k) = fog_start
        self%values(14, k) = fog_end
        self%blend(k) = max(blend, 0.0_c_float)
        self%volume(k) = area_volume(zones, zone)
        self%center(:, k) = zones%center(:, zone)
        self%revision = self%revision + 1
        ok = .true.
    end function put

    ! Nimmt den Bereich der Zone weg (nichts, wenn sie keinen hat).
    subroutine drop(self, zone)
        class(area_table), intent(inout) :: self
        integer, intent(in) :: zone

        integer :: k

        k = self%slot_of(zone)
        if (k == 0) return
        self%zone(k:self%count - 1) = self%zone(k + 1:self%count)
        self%fields(k:self%count - 1) = self%fields(k + 1:self%count)
        self%values(:, k:self%count - 1) = self%values(:, k + 1:self%count)
        self%blend(k:self%count - 1) = self%blend(k + 1:self%count)
        self%volume(k:self%count - 1) = self%volume(k + 1:self%count)
        self%center(:, k:self%count - 1) = self%center(:, k + 1:self%count)
        self%count = self%count - 1
        self%revision = self%revision + 1
    end subroutine drop

    subroutine clear(self)
        class(area_table), intent(inout) :: self

        if (self%count > 0) self%revision = self%revision + 1
        self%count = 0
    end subroutine clear

    ! Platz (ab 1) des Bereichs der Zone, 0 ohne.
    pure function slot_of(self, zone) result(k)
        class(area_table), intent(in) :: self
        integer, intent(in) :: zone
        integer :: k

        do k = 1, self%count
            if (self%zone(k) == zone) return
        end do
        k = 0
    end function slot_of

    ! Vor einer Zuordnung: Bereiche, deren Zone es nicht mehr gibt, fallen weg; eine versetzte Zone zählt als
    ! Änderung (revision).
    subroutine refresh(self, zones)
        class(area_table), intent(inout) :: self
        type(zone_set), intent(in) :: zones

        integer :: k

        integer :: gone

        k = 1
        do while (k <= self%count)
            if (.not. zones%exists(self%zone(k))) then
                ! Kopie: drop verschiebt die Tabelle, aus der die Nummer käme.
                gone = self%zone(k)
                call self%drop(gone)
                cycle
            end if
            if (any(zones%center(:, self%zone(k)) /= self%center(:, k))) then
                self%center(:, k) = zones%center(:, self%zone(k))
                self%revision = self%revision + 1
            end if
            k = k + 1
        end do
    end subroutine refresh

    ! Der Bereich (Platz ab 1, 0: keiner), der am Punkt gilt, und das Gewicht dort (1 ganz drin, im Übergangsband
    ! von 0 am Rand bis 1 in der Tiefe blend). Nur Bereiche, die eines der Bits in need nennen (AREA_ENTITY_FIELDS für
    ! Entities, AREA_CAMERA für die Kamera): Ein innerer Bereich ohne solche Felder lässt den äußeren gelten (wie
    ! Volumes in Unity und Unreal).
    pure subroutine locate(self, zones, point, need, area, weight)
        class(area_table), intent(in) :: self
        type(zone_set), intent(in) :: zones
        real(c_float), intent(in) :: point(3)
        integer, intent(in) :: need
        integer, intent(out) :: area
        real(c_float), intent(out) :: weight

        integer :: k

        area = 0
        weight = 0.0_c_float
        do k = 1, self%count
            if (iand(self%fields(k), need) == 0) cycle
            if (.not. zones%contains(self%zone(k), point)) cycle
            if (area > 0) then
                if (self%volume(k) > self%volume(area)) cycle
                if (self%volume(k) == self%volume(area) .and. self%zone(k) > self%zone(area)) cycle
            end if
            area = k
        end do
        if (area == 0) return
        weight = 1.0_c_float
        if (self%blend(area) > 0.0_c_float) &
            weight = min(1.0_c_float, max(0.0_c_float, area_depth(zones, self%zone(area), point) / self%blend(area)))
    end subroutine locate

    ! Rauminhalt der Zone für den Vorrang: Quader, Kugel, beim Netz der Hüllquader aller Teile.
    pure function area_volume(zones, zone) result(volume)
        type(zone_set), intent(in) :: zones
        integer, intent(in) :: zone
        real(real64) :: volume

        real(real64) :: half(3)

        half = real(zones%half(:, zone), real64)
        if (zones%shape(zone) == ZONE_SPHERE) then
            volume = 4.0_real64 / 3.0_real64 * acos(-1.0_real64) * half(1)**3
        else if (zones%shape(zone) == ZONE_MESH) then
            if (allocated(zones%meshes(zone)%planes)) then
                volume = product(zones%meshes(zone)%high - zones%meshes(zone)%low)
            else
                volume = 8.0_real64 * product(half)
            end if
        else
            volume = 8.0_real64 * product(half)
        end if
    end function area_volume

    ! Wie tief der Punkt (in der Zone) innen liegt: Abstand zur nächsten Wand. Quader und Kugel genau, beim Netz der
    ! kleinste Abstand zu den Ebenen des Teils, der den Punkt hat (der tiefste, wenn es mehrere sind).
    pure function area_depth(zones, zone, point) result(depth)
        type(zone_set), intent(in) :: zones
        integer, intent(in) :: zone
        real(c_float), intent(in) :: point(3)
        real(c_float) :: depth

        real(c_float) :: from(3), along, across
        real(real64) :: at(3), inner, best
        integer :: part, first, k

        from = point - zones%center(:, zone)
        if (zones%shape(zone) == ZONE_SPHERE) then
            depth = zones%half(1, zone) - norm2(from)
        else if (zones%shape(zone) == ZONE_MESH) then
            depth = 0.0_c_float
            if (.not. allocated(zones%meshes(zone)%planes)) return
            at = real(point, real64)
            best = 0.0_real64
            first = 1
            associate (mesh => zones%meshes(zone))
                do part = 1, size(mesh%part_last)
                    if (all(at >= mesh%part_box(1:3, part)) .and. all(at <= mesh%part_box(4:6, part))) then
                        inner = huge(1.0_real64)
                        do k = first, mesh%part_last(part)
                            inner = min(inner, mesh%planes(4, k) - dot_product(mesh%planes(1:3, k), at))
                        end do
                        if (inner >= 0.0_real64) best = max(best, inner)
                    end if
                    first = mesh%part_last(part) + 1
                end do
            end associate
            depth = real(best, c_float)
        else
            along = zones%cosine(zone) * from(1) - zones%sine(zone) * from(3)
            across = zones%sine(zone) * from(1) + zones%cosine(zone) * from(3)
            depth = min(zones%half(1, zone) - abs(along), zones%half(2, zone) - abs(from(2)), &
                        zones%half(3, zone) - abs(across))
        end if
        depth = max(depth, 0.0_c_float)
    end function area_depth

end module area_environment
