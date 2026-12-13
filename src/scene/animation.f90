! Bewegte Modelle: ein Gerüst aus Knoten (jeder mit Elternknoten und Ruhelage) und Bewegungsabläufe, die für
! einzelne Knoten Verschiebung, Drehung oder Skalierung über der Zeit vorgeben.
! Aus Ablauf und Zeitpunkt entsteht eine Pose: für jeden Knoten die Matrix vom Knoten in den Raum des Modells.
! Ein Ablauf kann Ereignisse tragen (ein Schritt, ein Schuss): benannte Zeitpunkte, die crossed_events meldet, wenn
! die Zeit des Ablaufs sie überschreitet.
module animation
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: identity, inverse_affine
    implicit none
    private

    public :: rig, clip, channel, skin, pose_matrices, sample_channel, quaternion_matrix, slerp, &
        matrix_count, &
        skin_offset, node_find, crossed_events, add_event, pose_weights, morph_find, held_pose, hold_pose, &
        matrix_quaternion, time_after
    public :: prepare_skin_normals, reset_skin_world
    public :: clip_shared, clip_curve
    public :: sample_pose
    ! Mischprogramm und Mischkern; der Kern steht im Submodul mix_programs.
    public :: mix_plan, mix_work, run_mix, run_plan, play_program, reserve_mix, subtree_mask

    ! So lang darf der Name eines Knotens sein; längere werden abgeschnitten.
    integer, parameter, public :: NODE_NAME_LENGTH = 64
    ! So lang dürfen die Eigenschaften eines Knotens zusammen sein (rig%properties); was darüber hinausgeht, entfällt.
    integer, parameter, public :: PROPERTY_LENGTH = 384

    integer, parameter, public :: PATH_TRANSLATION = 1, PATH_ROTATION = 2, PATH_SCALE = 3
    ! Gewichte der Verformungen (Morph-Targets): values hat dann eine Zeile je Verformung, der Knoten zählt nicht.
    integer, parameter, public :: PATH_WEIGHTS = 4

    ! Grenzen eines Mischprogramms (je Programm) und die Arten seiner Schritte.
    integer, parameter, public :: MIX_PLAYERS = 16, MIX_RAMPS = 16, MIX_STEPS = 32, MIX_REGISTERS = 8, MIX_MASKS = 8
    integer, parameter, public :: MIX_EXCEPTS = 8
    integer, parameter, public :: MIX_POSE = 1, MIX_MIX = 2, MIX_MASK = 3, MIX_TILT = 4, MIX_ADD = 5
    ! Merker der Spieler (Schleife 1, am Ende stehen 2, meldet Ereignisse 4; ohne Schleife bleibt ein Spieler ohnehin
    ! am Ende stehen, 2 ändert also nichts) und Form der Rampen (2 zählt Sekunden auf das Ziel zu, wirksam ist der
    ! geglättete Anteil Wert durch Ziel; so überblendet eine Zustandsmaschine Bit für Bit wie play mit Überblenden).
    integer, parameter, public :: MIX_LOOP = 1, MIX_HOLD = 2, MIX_EVENTS = 4
    integer, parameter, public :: MIX_LINEAR = 0, MIX_SMOOTH = 1, MIX_SECONDS = 2

    ! Werte eines Knotens über der Zeit. values hat drei Zeilen (Verschiebung, Skalierung) oder vier (Drehung als
    ! Quaternion x, y, z, w); die Spalten gehören zu den Zeitpunkten in times (aufsteigend).
    type :: channel
        integer :: node = 0
        integer :: path = PATH_TRANSLATION
        logical :: stepped = .false.               ! Werte springen, statt ineinander überzugehen
        ! Kanal, den ein Versatz (<Quelle>.clips) an einem Knoten ohne Kanal aus der Ruhelage anlegt.
        ! Er zählt für die Wurzel der Bewegung einer Bibliothek nicht (clip_sources%mark_used).
        logical :: from_rest = .false.
        real(c_float), allocatable :: times(:)
        real(c_float), allocatable :: values(:, :)
    end type channel

    ! Wertkurve eines Ablaufs (Zeile curve der <Quelle>.clips, clip_edits%set_curves): Schlüssel nach Zeit
    ! sortiert (Sekunden im fertigen Ablauf), dazwischen linear, vor dem ersten und nach dem letzten gehalten
    ! (clip_edits%curve_value). Das Skript liest den Wert je Schritt (animation-curve), ein Parameter gleichen Namens im
    ! Animationsgraphen bekommt ihn von selbst.
    ! Tangenten: je Schlüssel eine ausdrückliche Art (clip_edits TANGENT_*), sonst linear; ein Abschnitt zwischen zwei
    ! Schlüsseln ohne Tangente bleibt linear (bitgleich). Die Steigungen je Sekunde stehen in slopes_in/slopes_out
    ! (aufgelöst beim Anlegen, tempo- und ausschnittsfest); ohne einen einzigen Schlüssel mit Tangente bleiben die drei
    ! Felder leer.
    type :: clip_curve
        character(len=:), allocatable :: name
        real(c_float), allocatable :: times(:)
        real(c_float), allocatable :: values(:)
        integer, allocatable :: tangents(:)
        real(c_float), allocatable :: slopes_in(:), slopes_out(:)
    end type clip_curve

    type :: clip
        character(len=:), allocatable :: name
        ! Name der Ablaufquelle, wenn der Ablauf aus einer anderen Datei übernommen wurde (dann heißt er
        ! <Quelle>/<Ablauf>); leer bei den eigenen Abläufen des Modells.
        character(len=:), allocatable :: source
        real(c_float) :: duration = 0.0_c_float
        type(channel), allocatable :: channels(:)
        ! Ereignisse: je eines sein Zeitpunkt (Sekunden ab Beginn) und sein Name.
        real(c_float), allocatable :: event_times(:)
        character(len=NODE_NAME_LENGTH), allocatable :: event_names(:)
        ! Ein aus einer Animationsquelle übernommener Ablauf zeigt auf die einmal zugeordneten Kanäle und
        ! Ereignisse im Vorrat (clip_library). Dann sind channels, event_times und event_names hier leer; die
        ! Zugriffe gehen über clip_channels, clip_event_times und clip_event_names. Eigene Abläufe haben keinen
        ! Verweis und besitzen ihre Daten.
        type(clip), pointer :: shared => null()
        ! Kennung des zugeordneten Satzes im Vorrat (0 bei eigenen Abläufen). Der Vorrat gibt einen Satz frei,
        ! wenn kein geladenes Modell mehr diese Kennung trägt (models%prune_clip_sets); Kopien eines Gerüsts erben sie.
        integer :: shared_set = 0
        ! Wegspur der Wurzel aus der Zeile root der <Quelle>.clips (clip_edits%extract_root). root_values hat je
        ! Schlüsselzeit root_times vier Zeilen: Weg x, y, z im Raum des Modells (Blick entlang +z) und Gier (Bogenmaß,
        ! fortlaufend), alles relativ zur Zeit 0. root_mask: Bits 1 x, 2 y, 4 z, 8 Gier, die aus der Pose genommen sind
        ! (0: nur die Spur für Abfragen, die Pose trägt den Weg noch). root_node ist der Knoten im Gerüst (0 ohne Spur).
        ! pace: Tempo in m/s, für das der Ablauf gemacht ist (Zeile pace oder aus der Spur), 0 unbekannt. Ohne Zeilen
        ! bleibt alles leer: Ein geteilter Ablauf liest sie wie Kanäle über shared.
        integer :: root_node = 0
        integer :: root_mask = 0
        real(c_float), allocatable :: root_times(:)
        real(c_float), allocatable :: root_values(:, :)
        real(c_float) :: pace = 0.0_c_float
        ! Wertkurven (Zeilen curve der <Quelle>.clips); ohne Zeilen nicht alloziert. Ein geteilter Ablauf liest sie
        ! über shared wie die Wegspur.
        type(clip_curve), allocatable :: curves(:)
    end type clip

    ! Haut über Knochen: joints sind die Knoten, an denen die Eckpunkte hängen; inverse_bind(:, :, j) führt einen
    ! Eckpunkt aus dem Raum des Netzes in den Raum des Knotens joints(j), wie er beim Binden stand.
    type :: skin
        integer, allocatable :: joints(:)
        real(c_float), allocatable :: inverse_bind(:, :, :)
    end type skin

    ! Knoten sind so geordnet, dass jeder Elternknoten vor seinen Kindern steht; parent ist 0 für Knoten ohne Eltern.
    type :: rig
        integer, allocatable :: parent(:)
        character(len=NODE_NAME_LENGTH), allocatable :: names(:)
        real(c_float), allocatable :: translation(:, :)    ! (3, Knoten)
        real(c_float), allocatable :: rotation(:, :)       ! (4, Knoten), Quaternion x, y, z, w
        real(c_float), allocatable :: scale(:, :)          ! (3, Knoten)
        type(clip), allocatable :: clips(:)
        type(skin), allocatable :: skins(:)
        ! Knoten, die sich im Bild der Kamera zudrehen (Mündungsfeuer, Lichtscheine als Teil eines Modells): je
        ! Knoten 0 nicht, 1 nur um die Hochachse, 2 ganz zum Auge, 3 parallel zur Bildebene. Ohne solche Knoten
        ! nicht alloziert.
        integer, allocatable :: billboard(:)
        ! Knoten, die ausgeblendet beginnen (in der Datei die Eigenschaft hidden): Ihre Teile und die ihrer
        ! Kindknoten werden nicht gezeichnet, bis ein Skript sie für eine Entity einblendet (set_node_visible in der
        ! Engine-Schicht). Ohne solche Knoten nicht alloziert.
        logical, allocatable :: hidden(:)
        ! Frei benannte Eigenschaften der Knoten aus der Datei (in glTF die extras, aus Blender die eigenen
        ! Eigenschaften des Objekts): je Knoten Zeilen der Form Name=Wert, durch Zeilenumbruch getrennt; Zahlen
        ! ausgeschrieben, Wahrheitswerte als true und false, Reihen von Zahlen durch Leerzeichen getrennt. Daraus
        ! liest die Schicht der Gliederpuppen, welcher Knoten ein Glied ist. Ohne Eigenschaften nicht alloziert.
        character(len=PROPERTY_LENGTH), allocatable :: properties(:)
        ! Verformungen des Netzes (Morph-Targets): ein Satz für das ganze Modell. morph_rest sind die Gewichte in
        ! Ruhe, morph_names die Namen (leer, wo die Datei keinen nennt). Ohne Verformungen nicht alloziert.
        real(c_float), allocatable :: morph_rest(:)
        character(len=NODE_NAME_LENGTH), allocatable :: morph_names(:)
        ! Zusätzlicher unabhängiger Identitätsknoten als Träger der Entity-Weltmatrix im Zeichenweg.
        integer :: skin_world_node = 0
    end type rig

    ! Ein kleines Mischprogramm fester Größe, wie play_program es aus dem Stand einer Entity baut (Überblenden). ramp
    ! sind hier schon die wirksamen Werte; Masken liegen beim Aufrufer.
    type :: mix_plan
        ! Nur steps hat eine Vorgabe: Ein Plan entsteht je Pose, und der Kern liest nur, was seine Schritte nennen;
        ! wer einen Plan von Hand baut, setzt Spieler, Rampen und Wurzeln, die seine Schritte nennen.
        integer :: steps = 0
        ! Platz des Ergebnisses; 0: der des letzten Schritts, der kein tilt ist.
        integer :: output = 0
        integer :: op_code(MIX_STEPS), op_out(MIX_STEPS), op_a(MIX_STEPS), op_b(MIX_STEPS)
        integer :: op_c(MIX_STEPS), op_ramp(MIX_STEPS), op_mask(MIX_STEPS)
        integer :: player_clip(MIX_PLAYERS)
        real(c_float) :: player_time(MIX_PLAYERS)
        real(c_float) :: ramp(MIX_RAMPS)
        integer :: mask_root(MIX_MASKS)
    end type mix_plan

    ! Arbeitsfelder des Kerns: je Platz und Knoten Ort, Drehung, Größe. Einmal angelegt (reserve_mix) und
    ! wiederverwendet, damit der Kern keine automatischen Felder braucht.
    type :: mix_work
        real(c_float), allocatable :: translation(:, :, :), rotation(:, :, :), scale(:, :, :)
    end type mix_work

    interface
        ! Rechnet ein Mischprogramm: steps Schritte (op_*), Ergebnis im Platz output (0: der des letzten Schritts),
        ! Spieler (Ablauf, Zeit), wirksame Werte der Rampen, Masken
        ! (Gewicht je Knoten und Maske, Wurzel je Maske) in die Matrizen aller Knoten (wie pose_matrices). source und
        ! source_share wie bei pose_matrices. work muss mit reserve_mix für das Gerüst angelegt sein.
        pure module subroutine run_mix(skeleton, steps, output, op_code, op_out, op_a, op_b, op_c, op_ramp, op_mask, &
                                       player_clip, player_time, ramp, masks, mask_root, work, matrices, &
                                       source, source_share)
            type(rig), intent(in) :: skeleton
            integer, intent(in) :: steps, output
            integer, intent(in) :: op_code(:), op_out(:), op_a(:), op_b(:), op_c(:), op_ramp(:), op_mask(:)
            integer, intent(in) :: player_clip(:)
            real(c_float), intent(in) :: player_time(:), ramp(:), masks(:, :)
            integer, intent(in) :: mask_root(:)
            type(mix_work), intent(inout) :: work
            real(c_float), intent(out) :: matrices(:, :, :)
            real(c_float), intent(in), optional :: source(:, :, :), source_share
        end subroutine run_mix

        ! run_mix für ein mix_plan.
        pure module subroutine run_plan(skeleton, plan, masks, work, matrices, source, source_share)
            type(rig), intent(in) :: skeleton
            type(mix_plan), intent(in) :: plan
            real(c_float), intent(in) :: masks(:, :)
            type(mix_work), intent(inout) :: work
            real(c_float), intent(out) :: matrices(:, :, :)
            real(c_float), intent(in), optional :: source(:, :, :), source_share
        end subroutine run_plan

        ! Das Programm für den Stand von play (Ablauf, Überblenden aus from_clip zum Anteil share), gerechnet mit
        ! run_plan.
        pure module subroutine play_program(clip_index, time, plan, from_clip, from_time, share)
            integer, intent(in) :: clip_index
            real(c_float), intent(in) :: time
            type(mix_plan), intent(out) :: plan
            integer, intent(in), optional :: from_clip
            real(c_float), intent(in), optional :: from_time, share
        end subroutine play_program

        ! Legt die Arbeitsfelder für ein Gerüst mit nodes Knoten an, wenn sie fehlen oder zu klein sind.
        pure module subroutine reserve_mix(work, nodes)
            type(mix_work), intent(inout) :: work
            integer, intent(in) :: nodes
        end subroutine reserve_mix

        ! Gewicht 1 für den Knoten root und alles unter ihm, ohne die Teilbäume unter except; sonst 0.
        pure module subroutine subtree_mask(skeleton, root, except, weights)
            type(rig), intent(in) :: skeleton
            integer, intent(in) :: root
            integer, intent(in) :: except(:)
            real(c_float), intent(out) :: weights(:)
        end subroutine subtree_mask
    end interface

contains

    ! Ob ein Ablauf seine Kanäle aus dem Vorrat der Animationsquellen leiht.
    pure function clip_shared(given) result(shared)
        type(clip), intent(in) :: given
        logical :: shared

        shared = associated(given%shared)
    end function clip_shared

    ! Die Kanäle eines Beitrags auf eine Pose anwenden; eigener Ablauf oder geteilter aus dem Vorrat, der
    ! Aufrufer wählt das Feld (given%channels oder given%shared%channels) und reicht es als Feld herein.
    pure subroutine sample_pose_channels(channels, skeleton, time, translation, rotation, scale)
        type(channel), intent(in), contiguous :: channels(:)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: time
        real(c_float), intent(inout), contiguous :: translation(:, :), rotation(:, :), scale(:, :)

        integer :: k, c

        do c = 1, size(channels)
            k = channels(c)%node
            if (k < 1 .or. k > size(skeleton%parent)) cycle
            select case (channels(c)%path)
            case (PATH_TRANSLATION)
                call sample_into(channels(c), time, translation(:, k))
            case (PATH_ROTATION)
                call sample_into(channels(c), time, rotation(:, k))
            case (PATH_SCALE)
                call sample_into(channels(c), time, scale(:, k))
            end select
        end do
    end subroutine sample_pose_channels

    ! Die Gewichtskanäle (Verformungen) eines Ablaufs auf values anwenden.
    pure subroutine sample_weight_channels(channels, at, values)
        type(channel), intent(in), contiguous :: channels(:)
        real(c_float), intent(in) :: at
        real(c_float), intent(inout) :: values(:)

        integer :: c, count

        do c = 1, size(channels)
            if (channels(c)%path /= PATH_WEIGHTS) cycle
            count = min(size(values), size(channels(c)%values, 1))
            values(:count) = sample_channel(channels(c), at)
        end do
    end subroutine sample_weight_channels

    ! Der Zeitpunkt in einem Ablauf der Dauer duration, nachdem dt Sekunden mit dem Tempo rate vergangen sind
    ! (negativ: rückwärts): in Schleife am Ende von vorn, sonst bleibt er an Anfang oder Ende stehen. Die Summe
    ! steht mit Absicht in einem Ausdruck wie in engine_advance_animations: So rundet der Compiler hier wie dort.
    pure function time_after(now, dt, rate, duration, loop) result(time)
        real(c_float), intent(in) :: now, dt, rate, duration
        logical, intent(in) :: loop
        real(c_float) :: time

        time = now + dt * rate
        if (duration <= 0.0_c_float) then
            time = 0.0_c_float
        else if (loop) then
            time = modulo(time, duration)
        else
            time = min(max(time, 0.0_c_float), duration)
        end if
    end function time_after

    ! Nummer des Knotens mit diesem Namen (ab 1) oder 0, wenn das Gerüst keinen solchen hat.
    pure function node_find(skeleton, name) result(node)
        type(rig), intent(in) :: skeleton
        character(len=*), intent(in) :: name
        integer :: node

        if (allocated(skeleton%names)) then
            do node = 1, size(skeleton%names)
                if (skeleton%names(node) == name) return
            end do
        end if
        node = 0
    end function node_find

    ! Nummer der Verformung mit diesem Namen (ab 1) oder 0, wenn das Modell keine solche hat.
    pure function morph_find(skeleton, name) result(number)
        type(rig), intent(in) :: skeleton
        character(len=*), intent(in) :: name
        integer :: number

        if (allocated(skeleton%morph_names)) then
            do number = 1, size(skeleton%morph_names)
                if (skeleton%morph_names(number) == name) return
            end do
        end if
        number = 0
    end function morph_find

    ! Gewichte der Verformungen für den Ablauf clip_index zum Zeitpunkt time: die Ruhewerte, wo der Ablauf keine
    ! vorgibt. Mit from_clip, from_time und share wird wie bei pose_matrices übergeblendet. Was weights mehr Plätze
    ! hat als das Modell Verformungen, ist 0.
    pure subroutine pose_weights(skeleton, clip_index, time, weights, from_clip, from_time, share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out) :: weights(:)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share

        real(c_float) :: old(size(weights)), part

        call sample(clip_index, time, weights)
        if (present(from_clip) .and. present(from_time) .and. present(share)) then
            part = min(max(share, 0.0_c_float), 1.0_c_float)
            if (part < 1.0_c_float) then
                call sample(from_clip, from_time, old)
                weights = old + part * (weights - old)
            end if
        end if

    contains

        pure subroutine sample(which, at, values)
            integer, intent(in) :: which
            real(c_float), intent(in) :: at
            real(c_float), intent(out) :: values(:)

            integer :: count

            values = 0.0_c_float
            if (.not. allocated(skeleton%morph_rest)) return
            count = min(size(values), size(skeleton%morph_rest))
            values(:count) = skeleton%morph_rest(:count)
            if (which < 1 .or. which > size(skeleton%clips)) return
            if (associated(skeleton%clips(which)%shared)) then
                call sample_weight_channels(skeleton%clips(which)%shared%channels, at, values)
            else
                call sample_weight_channels(skeleton%clips(which)%channels, at, values)
            end if
        end subroutine sample

        pure function pick(all_values, count) result(first)
            real(c_float), intent(in) :: all_values(:)
            integer, intent(in) :: count
            real(c_float) :: first(count)

            first = all_values(:count)
        end function pick

    end subroutine pose_weights

    ! Nur auf Wahl (gewichtete Hautnormalen oder ein Materialprogramm, das Hautrichtungen liest): hängt einmal je
    ! Modell mit Haut einen unbenannten Wurzelknoten ohne Geometrie, Spuren oder Eigenschaften an. Die
    ! bestehenden Posenwege (auch Anhängen und Nebenansicht) multiplizieren ihn wie jeden Knoten mit der
    ! Entity-Weltmatrix.
    ! Alle bisherigen Knotennummern bleiben; Hautoffsets folgen automatisch aus der neuen Knotenzahl.
    subroutine prepare_skin_normals(skeleton)
        type(rig), intent(inout) :: skeleton
        integer :: nodes
        if (skeleton%skin_world_node > 0) return
        if (.not. allocated(skeleton%skins)) return
        nodes = size(skeleton%parent)
        skeleton%parent = [skeleton%parent, 0]
        if (allocated(skeleton%names)) skeleton%names = [skeleton%names, repeat(' ', NODE_NAME_LENGTH)]
        if (allocated(skeleton%billboard)) skeleton%billboard = [skeleton%billboard, 0]
        if (allocated(skeleton%hidden)) skeleton%hidden = [skeleton%hidden, .false.]
        if (allocated(skeleton%properties)) skeleton%properties = [skeleton%properties, repeat(' ', PROPERTY_LENGTH)]
        call append_column(skeleton%translation, [0.0_c_float, 0.0_c_float, 0.0_c_float])
        call append_column(skeleton%rotation, [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call append_column(skeleton%scale, [1.0_c_float, 1.0_c_float, 1.0_c_float])
        skeleton%skin_world_node = nodes + 1
    end subroutine prepare_skin_normals

    ! Der Träger folgt weder gehaltenen noch geführten Posen. Nach dem Weltprodukt enthält er genau W.
    pure subroutine reset_skin_world(skeleton, matrices)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(inout) :: matrices(:, :, :)
        if (skeleton%skin_world_node == 0) return
        matrices(:, :, skeleton%skin_world_node) = identity()
    end subroutine reset_skin_world

    subroutine append_column(values, column)
        real(c_float), allocatable, intent(inout) :: values(:, :)
        real(c_float), intent(in) :: column(:)
        real(c_float), allocatable :: grown(:, :)
        integer :: count
        count = size(values, 2)
        allocate (grown(size(values, 1), count + 1))
        grown(:, :count) = values
        grown(:, count + 1) = column
        call move_alloc(grown, values)
    end subroutine append_column

    ! Zahl der Matrizen, die ein Exemplar pro Frame braucht: eine je Knoten, dahinter eine je Gelenk jeder Haut und,
    ! bei Modellen mit Verformungen, zuletzt eine mit deren Gewichten.
    pure function matrix_count(skeleton) result(count)
        type(rig), intent(in) :: skeleton
        integer :: count

        integer :: s

        count = size(skeleton%parent)
        if (allocated(skeleton%skins)) then
            do s = 1, size(skeleton%skins)
                count = count + size(skeleton%skins(s)%joints)
            end do
        end if
        if (allocated(skeleton%morph_rest)) count = count + 1
    end function matrix_count

    ! Stelle (ab 0) der ersten Gelenkmatrix der Haut skin_index unter den Matrizen eines Exemplars.
    pure function skin_offset(skeleton, skin_index) result(offset)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: skin_index
        integer :: offset

        integer :: s

        offset = size(skeleton%parent)
        do s = 1, skin_index - 1
            offset = offset + size(skeleton%skins(s)%joints)
        end do
    end function skin_offset

    ! Matrizen aller Knoten für den Ablauf clip_index zum Zeitpunkt time (0: Ruhelage). matrices(:, :, k) führt
    ! vom Knoten k in den Raum des Modells. Mit from_clip, from_time und share wird übergeblendet: Die Pose ist dann
    ! zum Anteil share die des Ablaufs clip_index und sonst die des Ablaufs from_clip zu dessen Zeitpunkt.
    ! Mit source und source_share kommt die Pose stattdessen zum Anteil 1 - source_share aus einem gehaltenen Stand
    ! (source: je Knoten seine Lage gegenüber dem Elternknoten, wie hold_pose sie schreibt) und zum Anteil
    ! source_share aus allem Übrigen: So geht eine Figur, deren Pose stand (eine liegende Gliederpuppe), in einen
    ! Ablauf über, ohne dass es dafür einen zweiten Ablauf braucht. Bei Anteil 0 ist es genau der gehaltene Stand.
    pure subroutine pose_matrices(skeleton, clip_index, time, matrices, from_clip, from_time, share, source, &
                                  source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out) :: matrices(:, :, :)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        ! Der Stand wird ein Mischprogramm (play_program), das der Kern rechnet. Die Arbeitsfelder entstehen hier
        ! je Aufruf; die Posen der Entities nehmen stattdessen die Felder ihres Threads (engine_mix).
        type(mix_plan) :: plan
        type(mix_work) :: work
        real(c_float) :: mask(size(skeleton%parent), 0)

        call play_program(clip_index, time, plan, from_clip, from_time, share)
        call reserve_mix(work, size(skeleton%parent))
        call run_plan(skeleton, plan, mask, work, matrices, source, source_share)
    end subroutine pose_matrices

    ! Pose aus einem gehaltenen Stand statt aus einem Ablauf, für Gerüste, deren Knoten Körpern folgen: held ist je
    ! Knoten seine Lage gegenüber dem Elternknoten (hold_pose). Die Knoten driven nehmen stattdessen die Lage eines
    ! Glieds an: Inverse von figure (Matrix der Entity des Gerüsts in der Welt) mal Matrix des Glieds in der Welt
    ! (limbs, je geführtem Knoten eine) mal sein fester Versatz vom Glied zum Knoten (offsets). Alle anderen
    ! folgen ihrem Elternknoten mit der gehaltenen Lage. matrices wie bei pose_matrices: vom Knoten in den Raum
    ! des Modells.
    pure subroutine held_pose(skeleton, held, figure, driven, limbs, offsets, matrices)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: held(:, :, :), figure(4, 4)
        integer, intent(in) :: driven(:)
        real(c_float), intent(in) :: limbs(:, :, :), offsets(:, :, :)
        real(c_float), intent(out) :: matrices(:, :, :)

        real(c_float) :: back(4, 4)
        integer :: k, i

        back = inverse_affine(figure)
        do k = 1, size(skeleton%parent)
            ! Eltern stehen vor ihren Kindern.
            if (skeleton%parent(k) > 0) then
                matrices(:, :, k) = matmul(matrices(:, :, skeleton%parent(k)), held(:, :, k))
            else
                matrices(:, :, k) = held(:, :, k)
            end if
            do i = 1, size(driven)
                if (driven(i) == k) matrices(:, :, k) = matmul(back, matmul(limbs(:, :, i), offsets(:, :, i)))
            end do
        end do
        call reset_skin_world(skeleton, matrices)
    end subroutine held_pose

    ! Die Umkehrung: aus einer Pose (matrices, vom Knoten in den Raum des Modells) die Lage jedes Knotens gegenüber
    ! seinem Elternknoten. held_pose macht daraus ohne geführte Knoten wieder dieselbe Pose.
    pure subroutine hold_pose(skeleton, matrices, held)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: matrices(:, :, :)
        real(c_float), intent(out) :: held(:, :, :)

        integer :: k

        do k = 1, size(skeleton%parent)
            if (skeleton%parent(k) > 0) then
                held(:, :, k) = matmul(inverse_affine(matrices(:, :, skeleton%parent(k))), matrices(:, :, k))
            else
                held(:, :, k) = matrices(:, :, k)
            end if
        end do
    end subroutine hold_pose

    ! Ereignisse, deren Zeitpunkt (times, Sekunden ab Beginn) die Zeit eines Ablaufs überschreitet, wenn sie von start
    ! um advance weiterläuft (negativ: rückwärts). In Schleife (looping) geht es am Ende von vorn weiter, auch mehrmals;
    ! sonst bleibt die Zeit an den Enden stehen. Gezählt wird halboffen: ein Ereignis bei start, nicht bei start +
    ! advance (dort im nächsten Schritt); am Ende eines Ablaufs ohne Schleife auch eines genau dort. fired nennt die
    ! Ereignisse in der Reihenfolge, in der die Zeit sie erreicht, count ihre Zahl (höchstens size(fired)).
    pure subroutine crossed_events(times, start, advance, duration, looping, fired, count, missed, laps_cut)
        real(c_float), intent(in) :: times(:), start, advance, duration
        logical, intent(in) :: looping
        integer, intent(out) :: fired(:)
        integer, intent(out) :: count

        integer, intent(out), optional :: missed
        logical, intent(out), optional :: laps_cut
        integer, parameter :: MAX_LAPS = 8
        real(c_float) :: low, high, rest, now, finish
        integer :: lap
        logical :: forward

        if (present(missed)) missed = 0
        if (present(laps_cut)) laps_cut = .false.
        count = 0
        if (size(times) == 0 .or. duration <= 0.0_c_float .or. advance == 0.0_c_float) return
        forward = advance > 0.0_c_float
        now = min(max(start, 0.0_c_float), duration)
        rest = abs(advance)
        ! Ohne Abziehen, solange das Ende nicht erreicht ist: Ein Rest aus der Rundung löste sonst eine Runde aus.
        do lap = 1, MAX_LAPS
            if (forward) then
                finish = now + rest
                if (finish < duration .or. .not. looping) then
                    high = min(finish, duration)
                    call collect(times, now, high, forward, .not. looping .and. high >= duration .and. now < duration, &
                                 fired, count, missed)
                    return
                end if
                call collect(times, now, duration, forward, .false., fired, count, missed)
                rest = finish - duration
                now = 0.0_c_float
            else
                finish = now - rest
                if (finish > 0.0_c_float .or. .not. looping) then
                    low = max(finish, 0.0_c_float)
                    call collect(times, low, now, forward, .not. looping .and. low <= 0.0_c_float .and. now > 0.0_c_float, &
                                 fired, count, missed)
                    return
                end if
                call collect(times, 0.0_c_float, now, forward, .false., fired, count, missed)
                rest = -finish
                now = duration
            end if
        end do

        if (present(laps_cut)) laps_cut = rest > 0.0_c_float
    end subroutine crossed_events

    ! Hängt an fired die Ereignisse zwischen low und high in Laufrichtung an: vorwärts in [low, high), rückwärts in
    ! (low, high]; with_end nimmt das Ende dazu, an dem die Zeit stehen bleibt.
    pure subroutine collect(times, low, high, forward, with_end, fired, count, missed)
        real(c_float), intent(in) :: times(:), low, high
        logical, intent(in) :: forward, with_end
        integer, intent(inout) :: fired(:), count

        integer, intent(inout), optional :: missed
        integer :: k, order(size(times)), found, i, j, swap

        found = 0
        do k = 1, size(times)
            if (forward) then
                if (times(k) >= low .and. (times(k) < high .or. (with_end .and. times(k) <= high))) then
                    found = found + 1
                    order(found) = k
                end if
            else
                if (times(k) <= high .and. (times(k) > low .or. (with_end .and. times(k) >= low))) then
                    found = found + 1
                    order(found) = k
                end if
            end if
        end do
        ! In der Reihenfolge, in der die Zeit sie erreicht (wenige Ereignisse: einfach sortiert).
        do i = 2, found
            j = i
            do while (j > 1)
                if (forward .eqv. (times(order(j - 1)) <= times(order(j)))) exit
                swap = order(j)
                order(j) = order(j - 1)
                order(j - 1) = swap
                j = j - 1
            end do
        end do
        do k = 1, found
            if (count == size(fired)) then
                if (present(missed)) missed = missed + found - k + 1
                return
            end if
            count = count + 1
            fired(count) = order(k)
        end do
    end subroutine collect

    ! Hängt dem Ablauf ein Ereignis an: zum Zeitpunkt time (Sekunden ab Beginn) mit diesem Namen. Ein geteilter Ablauf
    ! aus einer Animationsquelle bleibt unverändert (die Änderung träfe alle Modelle); der Aufrufer prüft das.
    pure subroutine add_event(track, time, name)
        type(clip), intent(inout) :: track
        real(c_float), intent(in) :: time
        character(len=*), intent(in) :: name

        if (associated(track%shared)) return
        if (.not. allocated(track%event_times)) allocate (track%event_times(0), track%event_names(0))
        track%event_times = [track%event_times, time]
        track%event_names = [character(len=NODE_NAME_LENGTH) :: track%event_names, name]
    end subroutine add_event

    ! Verschiebung, Drehung und Skalierung jedes Knotens für einen Ablauf zu einem Zeitpunkt; Knoten, die der Ablauf
    ! nicht bewegt, und der Ablauf 0 haben die Ruhelage.
    pure subroutine sample_pose(skeleton, clip_index, time, translation, rotation, scale)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out), contiguous :: translation(:, :), rotation(:, :), scale(:, :)

        integer :: k, c

        translation = skeleton%translation
        rotation = skeleton%rotation
        scale = skeleton%scale
        if (clip_index < 1 .or. clip_index > size(skeleton%clips)) return
        if (associated(skeleton%clips(clip_index)%shared)) then
            call sample_pose_channels(skeleton%clips(clip_index)%shared%channels, skeleton, time, translation, rotation, scale)
        else
            call sample_pose_channels(skeleton%clips(clip_index)%channels, skeleton, time, translation, rotation, scale)
        end if
    end subroutine sample_pose

    ! Wert des Kanals zum Zeitpunkt time: vor dem ersten Zeitpunkt der erste Wert, nach dem letzten der letzte,
    ! dazwischen der Übergang zwischen den Nachbarn (Drehungen auf dem kürzesten Weg).
    pure function sample_channel(track, time) result(value)
        type(channel), intent(in) :: track
        real(c_float), intent(in) :: time
        real(c_float) :: value(size(track%values, 1))

        call sample_into(track, time, value)
    end function sample_channel

    ! sample_channel in ein vorhandenes Feld (value mit size(track%values, 1) Zahlen): Die Posen rufen das je Kanal,
    ! ohne dass für das Ergebnis ein Feld entsteht (dieselben Ausdrücke, also dieselben Bits).
    pure subroutine sample_into(track, time, value)
        type(channel), intent(in) :: track
        real(c_float), intent(in) :: time
        real(c_float), intent(inout) :: value(:)

        integer :: low, high, middle, n, i
        real(c_float) :: fraction

        n = size(track%times)
        if (n == 0) then
            value = 0.0_c_float
            return
        end if
        if (time <= track%times(1) .or. n == 1) then
            value = track%values(:, 1)
            return
        end if
        if (time >= track%times(n)) then
            value = track%values(:, n)
            return
        end if

        ! Größter Zeitpunkt, der nicht nach time liegt.
        low = 1
        high = n
        do while (high - low > 1)
            middle = (low + high) / 2
            if (track%times(middle) <= time) then
                low = middle
            else
                high = middle
            end if
        end do

        if (track%stepped) then
            value = track%values(:, low)
            return
        end if
        fraction = (time - track%times(low)) / (track%times(high) - track%times(low))
        if (track%path == PATH_ROTATION) then
            value = slerp(track%values(:, low), track%values(:, high), fraction)
        else
            do i = 1, size(value)
                value(i) = (1.0_c_float - fraction) * track%values(i, low) + fraction * track%values(i, high)
            end do
        end if
    end subroutine sample_into

    ! Übergang zwischen zwei Drehungen (Quaternionen der Länge 1) auf dem kürzesten Weg; t von 0 bis 1.
    pure function slerp(a, b, t) result(q)
        real(c_float), intent(in) :: a(4), b(4), t
        real(c_float) :: q(4)

        real(c_float) :: target(4), cosine, angle, sine

        target = b
        cosine = dot_product(a, b)
        ! q und -q sind dieselbe Drehung; mit dem näheren von beiden geht der Übergang den kurzen Weg.
        if (cosine < 0.0_c_float) then
            target = -b
            cosine = -cosine
        end if
        if (cosine > 0.9995_c_float) then
            ! Fast gleiche Drehungen: geradlinig mischen, der Sinus im Nenner wäre sonst fast null.
            q = (1.0_c_float - t) * a + t * target
        else
            angle = acos(cosine)
            sine = sin(angle)
            q = (sin((1.0_c_float - t) * angle) * a + sin(t * angle) * target) / sine
        end if
        q = q / norm2(q)
    end function slerp

    ! Quaternion (x, y, z, w) zu einer Drehmatrix.
    pure function matrix_quaternion(m) result(q)
        real(c_float), intent(in) :: m(3, 3)
        real(c_float) :: q(4)

        real(c_float) :: trace, s

        trace = m(1, 1) + m(2, 2) + m(3, 3)
        if (trace > 0.0_c_float) then
            s = 2.0_c_float * sqrt(trace + 1.0_c_float)
            q = [(m(3, 2) - m(2, 3)) / s, (m(1, 3) - m(3, 1)) / s, (m(2, 1) - m(1, 2)) / s, 0.25_c_float * s]
        else if (m(1, 1) > m(2, 2) .and. m(1, 1) > m(3, 3)) then
            s = 2.0_c_float * sqrt(1.0_c_float + m(1, 1) - m(2, 2) - m(3, 3))
            q = [0.25_c_float * s, (m(1, 2) + m(2, 1)) / s, (m(1, 3) + m(3, 1)) / s, (m(3, 2) - m(2, 3)) / s]
        else if (m(2, 2) > m(3, 3)) then
            s = 2.0_c_float * sqrt(1.0_c_float + m(2, 2) - m(1, 1) - m(3, 3))
            q = [(m(1, 2) + m(2, 1)) / s, 0.25_c_float * s, (m(2, 3) + m(3, 2)) / s, (m(1, 3) - m(3, 1)) / s]
        else
            s = 2.0_c_float * sqrt(1.0_c_float + m(3, 3) - m(1, 1) - m(2, 2))
            q = [(m(1, 3) + m(3, 1)) / s, (m(2, 3) + m(3, 2)) / s, 0.25_c_float * s, (m(2, 1) - m(1, 2)) / s]
        end if
    end function matrix_quaternion

    ! Drehmatrix zu einem Quaternion (x, y, z, w).
    pure function quaternion_matrix(q) result(m)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: m(4, 4)

        m = identity()
        m(1, 1:3) = [1 - 2 * (q(2)**2 + q(3)**2), 2 * (q(1) * q(2) - q(3) * q(4)), 2 * (q(1) * q(3) + q(2) * q(4))]
        m(2, 1:3) = [2 * (q(1) * q(2) + q(3) * q(4)), 1 - 2 * (q(1)**2 + q(3)**2), 2 * (q(2) * q(3) - q(1) * q(4))]
        m(3, 1:3) = [2 * (q(1) * q(3) - q(2) * q(4)), 2 * (q(2) * q(3) + q(1) * q(4)), 1 - 2 * (q(1)**2 + q(2)**2)]
    end function quaternion_matrix

end module animation
