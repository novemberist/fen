! Skript-API: Abzug einer Entity für Spielstände. Was ein Skript über die übrige API nicht vollständig lesen und
! setzen kann, ist der Zustand der Engine an einer Entity: ihre Lage, die Bewegung ihres Körpers samt Drehung, ihr
! Bewegungsablauf. entity_snapshot schreibt ihn als Zahlenreihe fester Länge,
! entity_restore liest ihn von dort zurück; dazwischen speichert das Skript die Zahlen (scripts/saves.fnl,
! scripts/snapshots.fnl).
! Nicht im Abzug steht, was beim Laden wie beim Start neu entsteht oder was das Spiel selbst weiß: Modell, Form des
! Körpers, Gelenke, Partikel. Der Stand eines Fahrzeugs steht neben dem Abzug seines Aufbaus (api_vehicles.f90).
! Elternbindungen und Klänge mit stabiler Kennung stehen im Abzug der Szene (scripts/snapshots.fnl).
! Für schlaffähige Körper stehen Ruhezeiten, Ruheort und Prüftakt in body_sleep_state. Der gemerkte Druck des
! Kontaktlösers gehört nicht zum Abzug.
! Was die Steuerung einer Figur im Skript mitführt (Zeit in der Luft, Zeitgeber fürs Springen), speichert das Skript.
!
! Aufbau der Zahlenreihe (SNAPSHOT_FLOATS Zahlen; die erste nennt die Fassung, damit alte Spielstände erkennbar
! bleiben):
!    1      Fassung (SNAPSHOT_VERSION)
!    2..4   Ort x, y, z
!    5..7   Drehung um x, y, z (Bogenmaß)
!    8      Skalierung
!    9..11  Streckung je Achse
!   12      sichtbar (1 oder 0)
!   13      Art des Körpers (0 keiner, 1 unbeweglich, 2 beweglich): nur zum Vergleich, gesetzt wird sie nicht
!   14..16  Geschwindigkeit
!   17..20  Lage frei drehender und rollender Körper als Quaternion (x, y, z, w)
!   21..23  Drehgeschwindigkeit
!   24      Kehrwert der Masse
!   25      Untergrund
!   26      Bewegungsablauf (ab 1, 0: keiner)
!   27      Zeit darin
!   28      Tempo
!   29      Schleife (1 oder 0)
!   30      Trägerdaten (seit Fassung 6): Bit 1 vorheriger Gierwinkel, Bit 2 Auflagepunkt und Punkttempo
!   31..33  Auflagepunkt im Raum des Trägers
!   34, 35  letztes gültiges waagerechtes Punkttempo
!   36      Zahl der Knoten der gehaltenen Pose (0: Die Pose kommt aus dem Ablauf), seit Fassung 2
!   37      Bits, seit Fassung 3. Bodenstand eines beweglichen Körpers (FOOTING_* in bodies): 1 steht auf etwas,
!           2 stand im Teilschritt davor, 4 klettert an einer Leiter, 8 ein geführter Körper trägt ihn, 16 liegt
!           auf, 32 (seit Fassung 5) er hat einen Träger verlassen und ist seither in der Luft (Trägertempo).
!           In Fassung 3 war 32 das eigene Tempo des zweiten Ablaufs
!   38      Untergrund dessen, worauf der Körper steht (ground_surface; gilt mit Bit 1), seit Fassung 3
!   39      vorheriger Gierwinkel eines geführten Körpers
!
! Die gehaltene Pose (eine gefallene Gliederpuppe, lose oder eingefroren; siehe engine_poses) passt nicht in eine
! Reihe fester Länge, weil jedes Modell anders viele Knoten hat. Sie steht in einer zweiten Zahlenreihe
! (snapshot_pose): je Knoten zwölf Zahlen, die oberen drei Zeilen seiner Lage gegenüber dem Elternknoten,
! spaltenweise. Geschrieben wird die Pose des Augenblicks: Eine lose Puppe kommt als das in den Abzug, was sie
! gerade ist, und wird als stehende Pose zurückgelesen (ohne Glieder, Gelenke, Geschwindigkeiten). Das Skript hängt
! diese Zahlen hinter die vierzig des Abzugs (scripts/snapshots.fnl).
! Der Bodenstand ist, was die Körperwelt je Körper von Schritt zu Schritt mitführt und was nicht aus Ort und Tempo
! folgt (footing in bodies.f90): Ohne ihn zählte eine Spielfigur im ersten Schritt nach dem Laden als in der Luft,
! rastete beim Hinabgehen nicht ein und blieb auf einem fahrenden Aufzug einen Teilschritt zurück. Den Träger
! selbst nennt der Abzug nicht (er kennt keine fremde Entity): Die Körperwelt findet ihn im nächsten Schritt unter
! den geführten Körpern wieder, auf denen die Figur dann steht; die Plattform muss also aus demselben Spielstand
! zurückgesetzt sein, bevor der nächste Schritt läuft.
! Fassungen: 1 kannte Stelle 36 nicht; ein solcher Abzug wird gelesen, ohne gehaltene Pose.
! 2 kannte die Stellen 37 bis 39 nicht; ein solcher Abzug wird gelesen, und der Bodenstand bleibt, wie die Welt ihn
! gerade führt, und stellt sich im nächsten Schritt von selbst ein.
! 3 trug einen zweiten Ablauf (Stellen 30 bis 35, 39, 40, Bit 32), den es nicht mehr gibt: Ein solcher Abzug wird
! ohne ihn gelesen; Oberkörper, Lehnen und Zielen stehen im Stand des Animationsgraphen (scripts/animation_graphs.fnl,
! über scripts/snapshots.fnl).
! 4 schrieb Bit 32 nicht; ein solcher Abzug wird ohne es gelesen.
! 5 schreibt in Bit 32, dass die Figur einen Träger verlassen hat und in der Luft ist (`FOOTING_FLIGHT`): Beim
! Landen rechnet sie ihr eigenes Tempo gegen den neuen Träger, damit die Fahrt nicht doppelt zählt. Fassung 3 und 4
! lesen das Bit nicht (in 3 war es der zweite Ablauf).
! 6 schreibt den Trägerverlauf in zuvor freie Stellen. Abzüge bis Fassung 5 finden den Auflagepunkt selbst.
module api_snapshot
    use, intrinsic :: iso_c_binding, only: c_bool, c_f_pointer, c_float, c_int, c_loc, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: animation, only: hold_pose
    use :: engine_animation_list, only: list_animation, unlist_animation
    use :: engine_poses, only: entity_pose, forget_pose, keep_pose, partial_pose_root
    use :: bodies, only: BODY_DYNAMIC, BODY_NONE, FOOTING_CARRIED, FOOTING_FLIGHT, SLEEP_STATE_SIZE, carrier_teleported
    use :: engine_world, only: animation_clip, animation_duration, animation_fade, animation_fade_length, animation_from, &
        animation_loop, animation_speed, animation_time, animations_used, model_files, &
        physics, scene_entities, snapshot_values, SNAPSHOT_FLOATS, held_first, held_index, held_local, held_nodes, held_fade, held_fade_length, &
        snapshot_pose_values, SNAPSHOT_POSE_NODES
    implicit none
    private

    public :: api_pose_transition, api_pose_transition_restore, api_pose_transition_capacity
    real(c_float), target, save :: transition_values(4 + 12 * SNAPSHOT_POSE_NODES) = 0.0_c_float

    public :: api_entity_snapshot, api_entity_restore, api_snapshot_size, api_snapshot_pose
    public :: api_body_sleep_state, api_body_restore_sleep
    real(c_float), target :: body_sleep_values(SLEEP_STATE_SIZE) = 0.0_c_float

    real(c_float), parameter :: SNAPSHOT_VERSION = 6.0_c_float
    ! Die älteste Fassung, die entity_restore noch liest.
    real(c_float), parameter :: OLDEST_VERSION = 1.0_c_float
    integer, parameter :: AT_POSE = 36
    ! Seit Fassung 3: die Bits des Bodenstands und der Untergrund am Boden.
    integer, parameter :: AT_FOOTING = 37, AT_GROUND = 38
    integer, parameter :: AT_CARRIER_STATE = 30, AT_GUIDED_YAW = 39
    integer, parameter :: SAVED_YAW = 1, SAVED_CARRIER = 2
    ! Die Bits des Bodenstands (alle FOOTING_* zusammen); in Fassung 3 kam 32 dazu (eigenes Tempo des zweiten Ablaufs).
    integer, parameter :: FOOTING_BITS = 31, OLD_LAYER_PACED = 32

contains

    function api_body_sleep_state(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address
        integer :: entity

        address = c_loc(body_sleep_values)
        body_sleep_values = 0.0_c_float
        entity = scene_entities%resolve(int(entity_handle))
        if (entity >= 0 .and. allocated(physics%kind)) body_sleep_values = physics%sleep_state(entity + 1)
    end function api_body_sleep_state

    function api_body_restore_sleep(entity_handle) result(ok)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: ok
        integer :: entity

        ok = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (entity >= 0 .and. allocated(physics%kind)) ok = physics%restore_sleep_state(entity + 1, body_sleep_values)
    end function api_body_restore_sleep

    function api_pose_transition_capacity() result(count)
        integer(c_int) :: count
        count = int(size(transition_values), c_int)
    end function api_pose_transition_capacity

    ! Quellpose und Uhr des Übergangs, getrennt vom Entity-Abzug.
    ! Fassung, Knotenzahl, vergangene Zeit, Länge, danach zwölf Zahlen je Knoten; ohne Quelle vier Zahlen.
    function api_pose_transition(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address
        integer :: entity, holder, nodes, node

        address = c_loc(transition_values)
        transition_values(:4) = 0.0_c_float
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        transition_values(1) = 1.0_c_float
        if (.not. allocated(held_index)) return
        holder = held_index(entity)
        if (holder <= 0) return
        nodes = held_nodes(holder)
        if (nodes > SNAPSHOT_POSE_NODES) then
            transition_values(1) = 0.0_c_float
            return
        end if
        transition_values(2:4) = [real(nodes, c_float), held_fade(holder), held_fade_length(holder)]
        do node = 1, nodes
            transition_values(12 * node - 7:12 * node + 4) = &
                reshape(held_local(1:3, :, held_first(holder) + node), [12])
        end do
    end function api_pose_transition

    function api_pose_transition_restore(entity_handle, count) result(ok)
        integer(c_int), intent(in) :: entity_handle, count
        logical(c_bool) :: ok
        integer :: entity, nodes, node, holder, model_number

        ok = .false.
        if (count < 4 .or. count > size(transition_values)) return
        if (.not. all(abs(transition_values(:count)) < 1.0e6_c_float)) return
        if (transition_values(1) /= 1.0_c_float) return
        if (transition_values(2) < 0.0_c_float .or. transition_values(2) > SNAPSHOT_POSE_NODES) return
        nodes = int(transition_values(2))
        if (real(nodes, c_float) /= transition_values(2) .or. count /= 4 + 12 * nodes) return
        if (transition_values(3) < 0.0_c_float .or. transition_values(4) < transition_values(3)) return
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        if (.not. allocated(held_index)) return
        if (nodes == 0) then
            if (any(transition_values(3:4) /= 0.0_c_float)) return
            call forget_pose(entity)
            ok = .true.
            return
        end if
        model_number = scene_entities%model_of(entity + 1)
        if (model_number < 1 .or. model_number > model_files%count()) return
        associate (loaded => model_files%loaded_model(model_number))
            if (.not. allocated(loaded%skeleton)) return
            if (size(loaded%skeleton%parent) /= nodes) return
            holder = held_index(entity)
            if (holder <= 0) call keep_pose(entity, loaded%skeleton, holder)
            if (holder <= 0) return
            do node = 1, nodes
                held_local(1:3, :, held_first(holder) + node) = &
                    reshape(transition_values(12 * node - 7:12 * node + 4), [3, 4])
                held_local(4, :, held_first(holder) + node) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            end do
            held_fade(holder) = transition_values(3)
            held_fade_length(holder) = transition_values(4)
        end associate
        ok = .true.
    end function api_pose_transition_restore

    function api_snapshot_size() result(count)
        integer(c_int) :: count

        count = int(SNAPSHOT_FLOATS, c_int)
    end function api_snapshot_size

    function api_snapshot_pose() result(address)
        type(c_ptr) :: address

        address = c_loc(snapshot_pose_values)
    end function api_snapshot_pose

    subroutine snapshot_carrier(slot)
        integer, intent(in) :: slot
        integer :: base, flags, bits
        logical :: attached

        flags = 0
        if (physics%guided_yaw_step(slot) == physics%step_number) then
            flags = SAVED_YAW
            snapshot_values(AT_GUIDED_YAW) = physics%guided_yaw(slot)
        end if
        bits = physics%footing(slot)
        attached = iand(bits, FOOTING_CARRIED) /= 0
        base = physics%carrier(slot)
        if (base > 0 .and. attached) then
            attached = scene_entities%is_alive(base - 1) .and. physics%kind(base) /= BODY_NONE
            if (attached) attached = .not. carrier_teleported(physics, slot, scene_entities%position_of(base - 1))
        end if
        if (attached .and. (physics%carrier_base(slot) > 0 .or. physics%carrier_saved(slot))) then
            flags = ior(flags, SAVED_CARRIER)
            snapshot_values(31:33) = physics%carrier_anchor(:, slot)
            snapshot_values(34:35) = physics%carrier_pace([1, 3], slot)
        else if (.not. attached .and. physics%carrier_base(slot) > 0) then
            ! Ein vor dem nächsten Schritt entfernter Träger zählt im Abzug bereits als verlassen.
            bits = ior(iand(bits, not(FOOTING_CARRIED)), FOOTING_FLIGHT)
            snapshot_values(14) = snapshot_values(14) + physics%carrier_pace(1, slot)
            snapshot_values(16) = snapshot_values(16) + physics%carrier_pace(3, slot)
        end if
        snapshot_values(AT_FOOTING) = real(bits, c_float)
        snapshot_values(AT_CARRIER_STATE) = real(flags, c_float)
    end subroutine snapshot_carrier

    subroutine restore_carrier(slot, bits)
        integer, intent(in) :: slot, bits
        real(c_float) :: stated
        integer :: flags

        physics%guided_yaw_step(slot) = -1
        if (snapshot_values(1) < 6.0_c_float) return
        stated = snapshot_values(AT_CARRIER_STATE)
        if (.not. ieee_is_finite(stated)) return
        if (stated < 0.0_c_float .or. stated > SAVED_YAW + SAVED_CARRIER) return
        flags = int(stated)
        if (real(flags, c_float) /= stated) return
        if (iand(flags, SAVED_YAW) /= 0 .and. ieee_is_finite(snapshot_values(AT_GUIDED_YAW))) then
            physics%guided_yaw(slot) = snapshot_values(AT_GUIDED_YAW)
            physics%guided_yaw_step(slot) = physics%step_number
        end if
        if (iand(flags, SAVED_CARRIER) == 0 .or. iand(bits, FOOTING_CARRIED) == 0 .or. &
            .not. physics%character(slot)) return
        if (.not. all(abs(snapshot_values(31:35)) < 1.0e6_c_float)) return
        physics%carrier_anchor(:, slot) = snapshot_values(31:33)
        physics%carrier_pace([1, 3], slot) = snapshot_values(34:35)
        physics%carrier_saved(slot) = .true.
    end subroutine restore_carrier

    ! Schreibt den Abzug der Entity in die gemeinsame Zahlenreihe und liefert deren Adresse. Gibt es die Entity nicht
    ! mehr, steht als Fassung 0 darin.
    function api_entity_snapshot(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        real(c_float), pointer :: values(:)
        real(c_float), allocatable :: pose(:, :, :), held(:, :, :)
        integer :: entity, slot, component, nodes, node

        address = c_loc(snapshot_values)
        snapshot_values = 0.0_c_float
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        slot = entity + 1
        snapshot_values(1) = SNAPSHOT_VERSION
        ! Ort, Drehung, Skalierung und Streckung aus den Arrays der Entities (Nummern wie in entity_array).
        do component = 0, 10
            if (component == 7) cycle
            call c_f_pointer(scene_entities%array_address(component), values, [slot])
            snapshot_values(merge(component + 2, component + 1, component < 7)) = values(slot)
        end do
        snapshot_values(12) = merge(1.0_c_float, 0.0_c_float, scene_entities%is_drawn(slot))
        if (allocated(physics%kind)) then
            snapshot_values(13) = real(physics%kind(slot), c_float)
            if (physics%kind(slot) /= BODY_NONE) then
                snapshot_values(14:16) = [physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)]
                snapshot_values(17:20) = physics%spin(:, slot)
                snapshot_values(21:23) = physics%angular(:, slot)
                snapshot_values(24) = physics%inverse_mass(slot)
                snapshot_values(25) = real(physics%surface(slot), c_float)
                if (physics%kind(slot) == BODY_DYNAMIC) then
                    call snapshot_carrier(slot)
                    snapshot_values(AT_GROUND) = real(physics%ground_surface(slot), c_float)
                end if
            end if
        end if
        if (animations_used) then
            snapshot_values(26) = real(animation_clip(entity), c_float)
            snapshot_values(27) = animation_time(entity)
            snapshot_values(28) = animation_speed(entity)
            snapshot_values(29) = merge(1.0_c_float, 0.0_c_float, animation_loop(entity))
        end if
        ! Die gehaltene Pose, wie sie in diesem Schritt ist (bei einer losen Puppe aus der Lage ihrer Glieder).
        if (allocated(held_index)) then
            if (held_index(entity) > 0 .and. partial_pose_root(entity) == 0) then
                associate (loaded => model_files%loaded_model(scene_entities%model_of(slot)))
                    nodes = 0
                    if (allocated(loaded%skeleton)) nodes = size(loaded%skeleton%parent)
                    if (nodes > SNAPSHOT_POSE_NODES) then
                        print '(a, i0, a, i0, a)', "entity_snapshot: Die gehaltene Pose hat ", nodes, &
                            " Knoten, in den Abzug passen ", SNAPSHOT_POSE_NODES, "; sie bleibt heraus."
                    else if (nodes > 0) then
                        allocate (pose(4, 4, nodes), held(4, 4, nodes))
                        call entity_pose(entity, loaded%skeleton, pose)
                        call hold_pose(loaded%skeleton, pose, held)
                        do node = 1, nodes
                            snapshot_pose_values(12 * node - 11:12 * node) = reshape(held(1:3, :, node), [12])
                        end do
                        snapshot_values(AT_POSE) = real(nodes, c_float)
                    end if
                end associate
            end if
        end if
    end function api_entity_snapshot

    ! Setzt die Entity auf den Abzug, der in der gemeinsamen Zahlenreihe steht (das Skript hat ihn dort
    ! hineingeschrieben). Liefert .false., wenn es die Entity nicht gibt oder die Fassung nicht passt; dann ändert
    ! sich nichts. Ein Überblenden, das beim Abzug lief, ist danach beendet.
    function api_entity_restore(entity_handle) result(ok)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: ok

        real(c_float), pointer :: values(:)
        integer :: entity, slot, component, clip, clip_count, nodes, node, holder, bits
        logical :: shown

        ok = .false._c_bool
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        if (snapshot_values(1) /= SNAPSHOT_VERSION .and. snapshot_values(1) /= 5.0_c_float .and. snapshot_values(1) /= 4.0_c_float &
            .and. snapshot_values(1) /= 3.0_c_float .and. snapshot_values(1) /= 2.0_c_float &
            .and. snapshot_values(1) /= OLDEST_VERSION) return
        ! Ort, Drehung, Skalierung und Streckung aus einer Datei: keine Zahl, die keine ist (NaN, unendlich).
        if (.not. all(ieee_is_finite(snapshot_values(2:11)))) then
            print '(a)', "entity_restore: Der Abzug enthält keinen endlichen Ort, keine endliche Drehung oder Skalierung; nichts zurückgesetzt"
            return
        end if
        ! Ebenso Körper und Ablauf (Stellen 12 bis 29): NaN in Tempo oder Masse machte den Körper kaputt, und nint
        ! einer solchen Zahl hat keinen Wert. Endliche, aber riesige Zahlen klemmt das Lesen unten.
        if (.not. all(ieee_is_finite(snapshot_values(12:29)))) then
            print '(a)', "entity_restore: Der Abzug enthält ein nicht endliches Tempo, eine Masse oder einen Ablauf; nichts zurückgesetzt"
            return
        end if
        ! Eine frühere Fassung kannte keine gehaltene Pose; was dort an der Stelle stand, zählt nicht.
        nodes = 0
        if (snapshot_values(1) >= 2.0_c_float) then
            if (.not. ieee_is_finite(snapshot_values(AT_POSE))) return
            if (snapshot_values(AT_POSE) < 0.0_c_float .or. snapshot_values(AT_POSE) > SNAPSHOT_POSE_NODES) return
            nodes = int(snapshot_values(AT_POSE))
            if (real(nodes, c_float) /= snapshot_values(AT_POSE)) return
        end if
        if (nodes > 0) then
            if (.not. all(abs(snapshot_pose_values(:12 * nodes)) < 1.0e6_c_float)) nodes = 0
        end if
        ! Die Bits der Stelle 37, wenn der Abzug sie kennt; -1: Er kennt sie nicht (Fassung 1 und 2), oder es steht
        ! etwas außerhalb des Bekannten darin (Zahlen aus einer Datei). Dann bleibt, was sie setzen würden.
        bits = -1
        ! Keine Zahl an Stelle 37 oder 38 (eine verdorbene Datei; die Prüfung oben endet bei 29): nint davon hat keinen
        ! Wert (je nach Optimierung etwa 1000000 oder -2147483648 als Untergrund). Dann bleibt der Bodenstand.
        if (snapshot_values(1) >= 3.0_c_float .and. ieee_is_finite(snapshot_values(AT_FOOTING)) &
            .and. ieee_is_finite(snapshot_values(AT_GROUND))) then
            bits = nint(max(-1.0_c_float, min(snapshot_values(AT_FOOTING), 1.0e6_c_float)))
            if (snapshot_values(1) >= 5.0_c_float) then
                ! Seit Fassung 5: Bit 32 heißt, die Figur hat einen Träger verlassen und ist in der Luft
                ! (Trägertempo, release_carrier).
                if (bits > FOOTING_BITS + FOOTING_FLIGHT) bits = -1
                if (bits >= 0) bits = iand(bits, FOOTING_BITS + FOOTING_FLIGHT)
            else
                if (bits > FOOTING_BITS + OLD_LAYER_PACED) bits = -1
                ! Das Bit des zweiten Ablaufs (Fassung 3) gilt nicht mehr; Fassung 4 schrieb es nie.
                if (bits >= 0) bits = iand(bits, FOOTING_BITS)
            end if
        end if
        slot = entity + 1
        do component = 0, 10
            if (component == 7) cycle
            call c_f_pointer(scene_entities%array_address(component), values, [slot])
            values(slot) = snapshot_values(merge(component + 2, component + 1, component < 7))
        end do
        ! Ein geladener Stand hat keinen früheren: Das Bild zeigt ihn ohne Zwischenlage.
        call scene_entities%restored_pose(entity)
        shown = snapshot_values(12) > 0.5_c_float
        call scene_entities%set_visible(entity, shown)
        if (allocated(physics%kind)) then
            if (physics%kind(slot) /= BODY_NONE .and. nint(clamped(snapshot_values(13))) /= BODY_NONE) then
                physics%velocity_x(slot) = clamped(snapshot_values(14))
                physics%velocity_y(slot) = clamped(snapshot_values(15))
                physics%velocity_z(slot) = clamped(snapshot_values(16))
                ! Eine Lage ohne Länge (ein Abzug von Hand) bliebe ohne Drehung, eine mit Unsinn darin ebenso.
                if (sum(snapshot_values(17:20)**2) > 0.5_c_float .and. all(abs(snapshot_values(17:20)) < 2.0_c_float)) &
                    physics%spin(:, slot) = snapshot_values(17:20)
                ! Ein geladener Stand hat keinen früheren: Das Bild zeigt ihn ohne Zwischenlage.
                physics%previous_spin(:, slot) = physics%spin(:, slot)
                physics%angular(:, slot) = [clamped(snapshot_values(21)), clamped(snapshot_values(22)), &
                    clamped(snapshot_values(23))]
                ! Eine Masse 0 aus einer Datei nähme einem Fahrzeug den Antrieb: drive_vehicles überspringt Körper
                ! ohne Masse, und der Wagen stünde für immer. Dann bleibt die Masse, die sein Aufbau beim Laden hat.
                if (.not. (physics%rides(slot) .and. snapshot_values(24) <= 0.0_c_float)) &
                    physics%inverse_mass(slot) = max(0.0_c_float, clamped(snapshot_values(24)))
                ! Ein Stand mit Masse beendet den Betrieb mit Posezielen (wie set-mass).
                if (physics%posed(slot) .and. physics%inverse_mass(slot) > 0.0_c_float) call physics%set_posed(slot, .false.)
                physics%surface(slot) = nint(clamped(snapshot_values(25)))
                ! Der Körper steht woanders als eben noch: Er wacht auf und findet seine Ruhe selbst wieder.
                if (physics%kind(slot) == BODY_DYNAMIC) physics%wake(slot) = .true.
                ! Der Bodenstand, wenn der Abzug ihn kennt und beide beweglich sind.
                if (bits >= 0 .and. nint(clamped(snapshot_values(13))) == BODY_DYNAMIC) then
                    call physics%restore_footing(slot, bits, &
                        nint(max(-1.0e6_c_float, min(snapshot_values(AT_GROUND), 1.0e6_c_float))))
                    if (physics%kind(slot) == BODY_DYNAMIC) call restore_carrier(slot, bits)
                end if
                physics%dirty = .true.
            end if
        end if
        if (allocated(animation_clip)) then
            clip_count = 0
            component = scene_entities%model_of(slot)
            if (component >= 1 .and. component <= model_files%count()) then
                associate (loaded => model_files%loaded_model(component))
                    if (allocated(loaded%skeleton)) clip_count = size(loaded%skeleton%clips)
                    ! Abläufe gelten nur, wenn das Modell sie (noch) hat.
                    clip = nint(clamped(snapshot_values(26)))
                    if (clip < 1 .or. clip > clip_count) clip = 0
                    animation_clip(entity) = clip
                    animation_time(entity) = merge(clamped(snapshot_values(27)), 0.0_c_float, clip > 0)
                    animation_speed(entity) = clamped(snapshot_values(28))
                    animation_loop(entity) = snapshot_values(29) > 0.5_c_float
                    animation_from(entity) = 0
                    animation_fade(entity) = 0.0_c_float
                    animation_fade_length(entity) = 0.0_c_float
                    if (clip > 0) then
                        animation_duration(entity) = loaded%skeleton%clips(clip)%duration
                        animations_used = .true.
                        call list_animation(int(entity))
                    else
                        call unlist_animation(int(entity))
                    end if
                end associate
            end if
        end if
        ! Die gehaltene Pose: Die Entity steht danach in ihr, ohne Knoten, die Gliedern folgen. Nennt der Abzug
        ! keine (oder eine für ein anderes Gerüst), kommt die Pose aus dem Ablauf.
        if (allocated(held_index)) then
            call forget_pose(entity)
            component = scene_entities%model_of(slot)
            if (nodes > 0 .and. nodes <= SNAPSHOT_POSE_NODES .and. component >= 1 .and. component <= model_files%count()) then
                associate (loaded => model_files%loaded_model(component))
                    holder = 0
                    if (allocated(loaded%skeleton)) then
                        if (size(loaded%skeleton%parent) == nodes) call keep_pose(entity, loaded%skeleton, holder)
                    end if
                    if (holder > 0) then
                        do node = 1, nodes
                            held_local(1:3, :, held_first(holder) + node) = &
                                reshape(snapshot_pose_values(12 * node - 11:12 * node), [3, 4])
                            held_local(4, :, held_first(holder) + node) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
                        end do
                    end if
                end associate
            end if
        end if
        ok = .true._c_bool
    end function api_entity_restore

    ! Eine Zahl aus einer Datei in den Bereich, den Körper und Ablauf vertragen (±1e6, wie Pose und Bodenstand): Ein
    ! Tempo von 1e30 schickte den Körper ins Unendliche, nint darüber hätte keinen Wert. Gültige Abzüge bleiben
    ! unverändert.
    elemental function clamped(value) result(limited)
        real(c_float), intent(in) :: value
        real(c_float) :: limited

        limited = max(-1.0e6_c_float, min(value, 1.0e6_c_float))
    end function clamped

end module api_snapshot
