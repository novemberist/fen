! Nachbesserungen an Abläufen aus <Quelle>.clips (Ausschnitt, Naht der Schleife, Tempo, Ereignisse, abgeleitete
! Abläufe). Angewandt einmal an der Datei, die die Abläufe enthält, bevor sie einem Modell zugeordnet werden: an den
! eigenen Abläufen eines Modells in models%build, an einer Animationsbibliothek beim Lesen im Vorrat (clip_library).
! So teilen alle Modelle einer Bibliothek dieselben nachgebesserten Abläufe.
!
! Reihenfolge fest (nicht die der Zeilen): Ausschnitt → Wurzel → geerbter Versatz (nur in gespiegelten Abläufen) →
! Spiegeln (clip_mirror) → Versatz → Naht → Ereignisse → Namen der Ereignisse spiegeln → Wertkurven → Tempo. Zeiten
! der Naht, der Ereignisse und der Kurven gelten in Sekunden des geschnittenen Ablaufs bei Tempo 1; so bleibt ein
! Ereignis am selben Bild, wenn sich das Tempo ändert. Ein abgeleiteter Ablauf (source=) entsteht als Kopie des
! unveränderten Ablaufs der Datei und bekommt die Felder, die der Leser der Textdatei schon mit denen seines
! Quellablaufs zusammengelegt hat.
!
! Der Kern ist rein (keine Datei, keine Engine).
module clip_edits
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation, only: clip, channel, clip_curve, NODE_NAME_LENGTH, PATH_ROTATION, PATH_TRANSLATION, sample_channel, slerp, &
        quaternion_matrix
    use :: clip_mirror, only: mirror_rule, mirror_frame, builtin_mirror_rules, mirror_pairs, prepare_mirror_frame, &
        mirror_problem, mirror_clip, mirror_event_names, mirror_name
    implicit none
    private

    public :: clip_edit, clip_edit_event, clip_edit_report, apply_clip_edits
    public :: trim_clip, seam_clip, scale_clip_speed, edit_clip_events, seam_weight, find_clip
    public :: extract_root, clip_pace, root_sample, root_delta, yaw_of, ROOT_X, ROOT_Y, ROOT_Z, ROOT_TURN
    public :: mirror_rule
    public :: clip_edit_offset, offset_clip, offset_turn
    public :: clip_edit_curve, set_curves, curve_value

    ! So viele Stützstellen bekommt die Naht der Schleife zusätzlich zu den Schlüsseln der Datei (gleichmäßig verteilt,
    ! Anfang und Ende eingeschlossen sind es SEAM_STEPS + 1).
    integer, parameter, public :: SEAM_STEPS = 8
    ! So viele Namen merkt sich ein Bericht; der Rest zählt nur mit.
    integer, parameter :: NOTED = 6
    ! So nah am Ende (Sekunden des geschnittenen Ablaufs) gilt ein Ereignis als „genau am Ende“: Zeiten aus der Datei
    ! (at=1) und eine geschnittene Dauer (1,04 − 0,04) treffen einander in einfacher Genauigkeit nicht immer genau.
    real(c_float), parameter :: END_TOLERANCE = 1.0e-4_c_float
    ! Bits der Wurzelbewegung (clip%root_mask, Zeile root motion= turn=).
    integer, parameter :: ROOT_X = 1, ROOT_Y = 2, ROOT_Z = 4, ROOT_TURN = 8
    ! So viele Durchgänge einer Schleife rechnet root_delta höchstens einzeln (mehr wäre ein Schritt über Minuten).
    integer, parameter :: ROOT_ROUNDS = 10000
    ! So weit (Bogenmaß, 2 Grad) dreht der Versatz höchstens in einem Stück eines Kanals, dessen Basis sich
    ! im selben Stück auch dreht; darüber wird unterteilt (Fehler gegen q(t) · q_off(t) dann unter 0,1 Grad).
    real(c_float), parameter :: OFFSET_STEP = 0.034906585_c_float
    real(c_float), parameter :: TWO_PI = 6.28318530717958647692_c_float

    ! Ein Ereignis der Nachbesserung. ordinal 0: ein neues Ereignis (at ist Pflicht); n ≥ 1: das n-te gleichnamige
    ! Ereignis der Datei in Zeitfolge (bei gleicher Zeit in Dateifolge), verschoben (at) oder abgeschaltet (off).
    type :: clip_edit_event
        character(len=:), allocatable :: name
        integer :: ordinal = 0
        logical :: has_at = .false.
        real(c_float) :: at = 0.0_c_float
        logical :: off = .false.
    end type clip_edit_event

    ! Versatz eines Knotens (Zeile offset ohne Zeit, key mit Zeit at in Sekunden des geschnittenen Ablaufs bei
    ! Tempo 1). rotation in Grad um x, y, z, zusammengesetzt wie transform.rotation (Ry · Rx · Rz), im eigenen Raum des
    ! Knotens (q · q_off); position in Metern im Raum des Elternknotens (p + p_off). before: vor dem Spiegeln anwenden
    ! (die geerbten Zeilen eines gespiegelten Ablaufs meinen die Knoten seiner Quelle; eigene die, die man sieht).
    type :: clip_edit_offset
        character(len=:), allocatable :: node
        logical :: has_at = .false.
        real(c_float) :: at = 0.0_c_float
        real(c_float) :: rotation(3) = 0.0_c_float
        real(c_float) :: position(3) = 0.0_c_float
        logical :: before = .false.
    end type clip_edit_offset

    ! Art der Tangente eines Schlüssels einer Wertkurve (Zeile curve). NONE: keine; Abschnitte, an denen keiner der
    ! beiden Nachbarn eine Tangente hat, bleiben linear (ohne Tangente bitgleich linear). AUTO: Fritsch–Butland; FLAT:
    ! waagerecht; FREE: eine Steigung für beide Seiten; BROKEN: je Seite eine.
    integer, parameter, public :: TANGENT_NONE = 0, TANGENT_AUTO = 1, TANGENT_FLAT = 2, TANGENT_FREE = 3, &
        TANGENT_BROKEN = 4

    ! Schlüssel einer Wertkurve (Zeile curve <Name> at= value=): Zeit at in Sekunden des geschnittenen Ablaufs bei
    ! Tempo 1 (wie event), Wert value. before: geerbt in einem gespiegelten Ablauf (der Name meint die Seite der Quelle
    ! und wird mit den Namensregeln gespiegelt, wenn der Ablauf gespiegelt ist; eigene Zeilen meinen, was man sieht).
    ! tangent (TANGENT_*) und die Steigungen in Werteinheiten je Sekunde; bei FREE gilt slope_in für
    ! beide Seiten (slope_out wird daraus gesetzt), bei BROKEN je Seite eine.
    type :: clip_edit_curve
        character(len=:), allocatable :: name
        real(c_float) :: at = 0.0_c_float
        real(c_float) :: value = 0.0_c_float
        integer :: tangent = TANGENT_NONE
        real(c_float) :: slope_in = 0.0_c_float
        real(c_float) :: slope_out = 0.0_c_float
        logical :: before = .false.
        ! Aus der Quelle geerbt (zählt nicht für die Meldung „hinter dem Ende“: ein gekürzter Ableger
        ! erbt Schlüssel, die außerhalb seines Ausschnitts liegen, ohne eigenen Fehler).
        logical :: inherited = .false.
    end type clip_edit_curve

    ! Die Nachbesserung eines Ablaufs. name ist der Name des Ergebnisses, base der Ablauf der Datei, aus dem es entsteht
    ! (ohne source= derselbe Name). trim_end < 0 heißt bis zum Ende; seam 0 keine Naht; speed 1 unverändert.
    type :: clip_edit
        character(len=:), allocatable :: name
        character(len=:), allocatable :: base
        logical :: derived = .false.
        logical :: has_trim = .false.
        real(c_float) :: trim_start = 0.0_c_float
        real(c_float) :: trim_end = -1.0_c_float
        real(c_float) :: seam = 0.0_c_float
        real(c_float) :: speed = 1.0_c_float
        type(clip_edit_event), allocatable :: events(:)
        ! Zeile root (Knoten, Bits ROOT_X/Y/Z der Achsen, ROOT_TURN für turn=y; ohne Bits nur die Spur) und pace
        ! (m/s, 0: aus der Spur, wenn sie Weg in x oder z herausnimmt).
        logical :: has_root = .false.
        character(len=:), allocatable :: root_node
        integer :: root_mask = 0
        real(c_float) :: pace = 0.0_c_float
        ! Zeile mirror axis=x (nur in abgeleiteten Abläufen; der Leser prüft das).
        logical :: mirror = .false.
        ! Versatz einzelner Knoten (Zeilen offset und key, in Dateifolge).
        type(clip_edit_offset), allocatable :: offsets(:)
        ! Schlüssel der Wertkurven (Zeilen curve, geerbte vor eigenen).
        type(clip_edit_curve), allocatable :: curves(:)
    end type clip_edit

    ! Was beim Anwenden nicht passte; der Aufrufer meldet es einmal je Datei und Stand.
    type :: clip_edit_report
        integer :: edited = 0             ! nachgebesserte Abläufe der Datei
        integer :: derived = 0            ! neu angelegte abgeleitete Abläufe
        integer :: missing = 0            ! genannte Abläufe, die die Datei nicht hat
        integer :: taken = 0              ! abgeleitete Namen, die es schon gibt
        integer :: unknown_events = 0     ! Ereignisse Name#n, die es nicht gibt
        integer :: outside_events = 0     ! Ereignisse hinter dem Ende des Ablaufs (fallen weg)
        integer :: bad_trims = 0          ! Ausschnitte ohne Länge (wirken nicht)
        integer :: end_events = 0         ! Ereignisse genau am Ende eines Ablaufs ohne Naht (feuern in einer Schleife nie)
        integer :: bad_roots = 0          ! Zeilen root, deren Knoten fehlt oder im Ablauf keinen Kanal hat
        character(len=NODE_NAME_LENGTH) :: root_names(NOTED) = ""
        character(len=NODE_NAME_LENGTH) :: missing_names(NOTED) = ""
        character(len=NODE_NAME_LENGTH) :: event_names(NOTED) = ""
        ! Abläufe mit mirror, die ungespiegelt bleiben (kein Gerüst, Elternknoten eines Paars passen nicht, ein
        ! seitlicher Knoten ohne Partner trägt einen Kanal), und der erste Grund mit den Namen (ohne Längengrenze);
        ! Knoten mit doppeltem Namen.
        integer :: bad_mirrors = 0
        character(len=:), allocatable :: mirror_reason
        integer :: doubled_mirrors = 0
        ! Knoten ohne Partner und ohne Kanal unter einem Knoten mit Partner, die in einem gespiegelten Ablauf der Seite
        ! ihres Elternknotens folgen (ein Hinweis, keine Ablehnung).
        character(len=:), allocatable :: followers
        character(len=NODE_NAME_LENGTH) :: doubled_name = ""
        ! Zeilen offset/key mit einem Knoten, den das Gerüst nicht hat, und Schlüssel außerhalb des Ablaufs (sie
        ! wirken gehalten, bekommen aber keine eigene Stelle im Kanal).
        integer :: bad_offsets = 0
        character(len=NODE_NAME_LENGTH) :: offset_names(NOTED) = ""
        integer :: outside_keys = 0
        ! Benachbarte Schlüssel mehr als 180 Grad auseinander (der Slerp nimmt den kurzen Weg), Versätze am
        ! Wurzelknoten einer Zeile root (Pose und Weg trennen sich: der Weg bleibt, die Pose rückt oder dreht dagegen).
        integer :: wide_keys = 0
        integer :: root_offsets = 0
        character(len=NODE_NAME_LENGTH) :: root_offset_names(NOTED) = ""
        ! Schlüssel einer Wertkurve vor 0 oder hinter dem Ende (sie bleiben und bestimmen den Wert am Rand mit).
        integer :: outside_curves = 0
        character(len=NODE_NAME_LENGTH) :: curve_names(NOTED) = ""
        ! Schlüssel einer Wertkurve, die nach dem Tempo auf dieselbe Laufzeitzeit fallen (zwei verschiedene c_float
        ! davor; Faktor 5: 3072 und 3072.000244140625). Der spätere entfällt, sonst rechnete curve_value über einen
        ! Abschnitt der Länge 0.
        integer :: curve_speed_collisions = 0
        character(len=NODE_NAME_LENGTH) :: collision_names(NOTED) = ""
    end type clip_edit_report

    ! Was das Spiegeln je Datei einmal braucht: Paare, Ruhekorrektur (clip_mirror), Namen, Regeln.
    type :: mirror_setup
        logical :: ready = .false.
        type(mirror_frame) :: frame
        character(len=NODE_NAME_LENGTH), allocatable :: names(:)
        type(mirror_rule), allocatable :: rules(:)
    end type mirror_setup

contains

    ! Wendet alle Nachbesserungen einer Datei auf ihre Abläufe an. Abgeleitete Abläufe entstehen zuerst als Kopien der
    ! unveränderten Abläufe und kommen hinter die vorhandenen (in der Folge der Nachbesserungen); danach werden die
    ! Abläufe der Datei an Ort und Stelle geändert. Ohne Nachbesserung bleibt clips unberührt.
    ! Die Zeile root braucht das Gerüst (Namen, Eltern, Drehung und Größe der Ruhelage: Weg im Raum des Modells);
    ! ohne diese Angaben wirkt sie nicht und wird gemeldet.
    ! Spiegeln braucht dazu den Ort der Ruhelage (translation) und die Namensregeln (rules; ohne Angabe oder leer
    ! die eingebauten); Paare und die Prüfung der Ruhelage einmal je Aufruf, nur wenn ein Ablauf mirror nennt.
    subroutine apply_clip_edits(clips, edits, report, names, parent, rotation, scale, translation, rules)
        type(clip), allocatable, intent(inout) :: clips(:)
        type(clip_edit), intent(in) :: edits(:)
        type(clip_edit_report), intent(out) :: report
        character(len=NODE_NAME_LENGTH), intent(in), optional :: names(:)
        integer, intent(in), optional :: parent(:)
        real(c_float), intent(in), optional :: rotation(:, :), scale(:, :)
        real(c_float), intent(in), optional :: translation(:, :)
        type(mirror_rule), intent(in), optional :: rules(:)

        type(clip), allocatable :: made(:), grown(:)
        type(mirror_setup) :: setup
        integer :: e, at, own, count

        report = clip_edit_report()
        if (size(edits) == 0) return
        if (any(edits%mirror)) call prepare_mirror(setup, report, names, parent, rotation, scale, translation, rules)
        if (.not. allocated(clips)) allocate (clips(0))
        own = size(clips)
        allocate (made(size(edits)))
        count = 0
        do e = 1, size(edits)
            if (.not. edits(e)%derived) cycle
            at = find_clip(clips(:own), edits(e)%base)
            if (at == 0) then
                call note_missing(report, edits(e)%base)
                cycle
            end if
            if (find_clip(clips(:own), edits(e)%name) > 0 .or. find_clip(made(:count), edits(e)%name) > 0) then
                report%taken = report%taken + 1
                cycle
            end if
            count = count + 1
            made(count) = clips(at)
            made(count)%name = edits(e)%name
            call edit_one(made(count), edits(e), report, setup, names, parent, rotation, scale, translation)
            report%derived = report%derived + 1
        end do
        do e = 1, size(edits)
            if (edits(e)%derived) cycle
            at = find_clip(clips(:own), edits(e)%name)
            if (at == 0) then
                call note_missing(report, edits(e)%name)
                cycle
            end if
            call edit_one(clips(at), edits(e), report, setup, names, parent, rotation, scale, translation)
            report%edited = report%edited + 1
        end do
        if (count == 0) return
        allocate (grown(own + count))
        if (own > 0) grown(:own) = clips
        grown(own + 1:) = made(:count)
        call move_alloc(grown, clips)
    end subroutine apply_clip_edits

    ! Paare und Ruhekorrektur für alle gespiegelten Abläufe einer Datei (einmal). Ohne Gerüst bleibt
    ! setup%ready falsch: jeder Ablauf mit mirror wird gemeldet und bleibt ungespiegelt.
    subroutine prepare_mirror(setup, report, names, parent, rotation, scale, translation, rules)
        type(mirror_setup), intent(inout) :: setup
        type(clip_edit_report), intent(inout) :: report
        character(len=NODE_NAME_LENGTH), intent(in), optional :: names(:)
        integer, intent(in), optional :: parent(:)
        real(c_float), intent(in), optional :: rotation(:, :), scale(:, :), translation(:, :)
        type(mirror_rule), intent(in), optional :: rules(:)

        integer, allocatable :: partner(:)

        if (present(rules)) then
            if (size(rules) > 0) then
                setup%rules = rules
            else
                setup%rules = builtin_mirror_rules()
            end if
        else
            setup%rules = builtin_mirror_rules()
        end if
        if (.not. (present(names) .and. present(parent) .and. present(rotation) .and. present(scale) .and. &
                   present(translation))) return
        allocate (partner(size(names)))
        call mirror_pairs(names, setup%rules, partner, report%doubled_mirrors, report%doubled_name)
        call prepare_mirror_frame(setup%frame, parent, translation, rotation, scale, partner)
        setup%names = names
        setup%ready = .true.
    end subroutine prepare_mirror

    ! Die Namen der Knoten, die ihrer Seite folgen, durch Komma getrennt ("" ohne).
    function follower_names(setup) result(text)
        type(mirror_setup), intent(in) :: setup
        character(len=:), allocatable :: text

        integer :: i

        text = ""
        do i = 1, size(setup%frame%follows)
            if (.not. setup%frame%follows(i)) cycle
            if (len(text) > 0) text = text // ", "
            text = text // trim(setup%names(i))
        end do
    end function follower_names

    ! Eine Nachbesserung in fester Folge: Ausschnitt, Wurzel, Spiegeln, Naht, Ereignisse (danach ihre Namen gespiegelt),
    ! Tempo; zuletzt das Tempo des Gehens.
    subroutine edit_one(target, edit, report, setup, names, parent, rotation, scale, translation)
        type(clip), intent(inout) :: target
        type(clip_edit), intent(in) :: edit
        type(clip_edit_report), intent(inout) :: report
        type(mirror_setup), intent(in) :: setup
        character(len=NODE_NAME_LENGTH), intent(in), optional :: names(:)
        integer, intent(in), optional :: parent(:)
        real(c_float), intent(in), optional :: rotation(:, :), scale(:, :), translation(:, :)

        real(c_float) :: start, finish
        logical :: trimmed, found, mirrored
        integer :: node
        character(len=:), allocatable :: reason

        trimmed = .false.
        mirrored = .false.
        start = 0.0_c_float
        if (edit%has_trim) then
            start = max(edit%trim_start, 0.0_c_float)
            finish = target%duration
            if (edit%trim_end >= 0.0_c_float) finish = min(edit%trim_end, target%duration)
            if (finish > start) then
                call trim_clip(target, start, finish)
                trimmed = .true.
            else
                report%bad_trims = report%bad_trims + 1
                start = 0.0_c_float
            end if
        end if
        if (edit%has_root) then
            node = 0
            if (present(names) .and. allocated(edit%root_node)) node = node_named(names, edit%root_node)
            if (node > 0 .and. present(parent) .and. present(rotation) .and. present(scale)) then
                call extract_root(target, node, edit%root_mask, parent_linear(parent, rotation, scale, node), &
                                  parent_turn(parent, rotation, node), found)
                if (.not. found) then
                    report%bad_roots = report%bad_roots + 1
                    call note(report%root_names, edit%root_node)
                end if
            else
                report%bad_roots = report%bad_roots + 1
                if (allocated(edit%root_node)) call note(report%root_names, edit%root_node)
            end if
        end if
        ! Versatz nach der Wurzel (er ändert die Wegspur nicht); die geerbten Zeilen eines gespiegelten Ablaufs vor
        ! dem Spiegeln (sie bessern die Quelle nach und werden mitgespiegelt), die eigenen danach (Knoten, wie man sie
        ! sieht). Ohne Zeilen offset und key geschieht nichts.
        if (allocated(edit%offsets)) call apply_offsets(target, edit%offsets, .true., report, names, rotation, &
                                                        translation)
        ! Nach der Wurzel, damit die Wegspur mitgespiegelt wird; Ereignisnamen erst nach den Zeilen event (die
        ! meinen die Namen der Datei, auch geerbt aus der Quelle).
        if (edit%mirror) then
            reason = "kein Gerüst"
            if (setup%ready) reason = mirror_problem(target, setup%frame, setup%names)
            if (len(reason) == 0) then
                call mirror_clip(target, setup%frame)
                mirrored = .true.
                if (.not. allocated(report%followers)) report%followers = follower_names(setup)
            else
                ! Abgelehnt statt still falsch; der Bericht nennt den ersten Grund mit Ablauf und Knoten.
                report%bad_mirrors = report%bad_mirrors + 1
                if (.not. allocated(report%mirror_reason)) report%mirror_reason = edit%name // ": " // reason
            end if
        end if
        if (allocated(edit%offsets)) call apply_offsets(target, edit%offsets, .false., report, names, rotation, &
                                                        translation)
        if (edit%seam > 0.0_c_float) call seam_clip(target, edit%seam)
        ! Mit Naht auch ohne Zeile event: Ein Ereignis der Datei genau am Ende gehört dann an den Anfang.
        if (trimmed .or. allocated(edit%events) .or. edit%seam > 0.0_c_float) then
            if (allocated(edit%events)) then
                call edit_clip_events(target, start, trimmed, edit%events, report, looped=edit%seam > 0.0_c_float)
            else
                call edit_clip_events(target, start, trimmed, [clip_edit_event :: ], report, &
                                      looped=edit%seam > 0.0_c_float)
            end if
        end if
        if (mirrored) call mirror_event_names(target, setup%rules)
        ! Wertkurven nach den Ereignissen (Zeit im geschnittenen Ablauf), vor dem Tempo (es teilt ihre Zeiten).
        if (allocated(edit%curves)) then
            if (size(edit%curves) > 0) call set_curves(target, edit%curves, mirrored, setup%rules, report)
        end if
        if (edit%speed > 0.0_c_float .and. edit%speed /= 1.0_c_float) call scale_clip_speed(target, edit%speed, report)
        ! pace natural= gilt wie Ereigniszeiten bei Tempo 1; mit speed factor läuft der Ablauf schneller.
        if (edit%pace > 0.0_c_float .or. allocated(target%root_times)) then
            if (edit%speed > 0.0_c_float) then
                target%pace = clip_pace(target, edit%pace * edit%speed)
            else
                target%pace = clip_pace(target, edit%pace)
            end if
        end if
    end subroutine edit_one

    ! Wendet die Zeilen offset und key einer Seite (before: vor dem Spiegeln) an, je Knoten alle zusammen in
    ! Dateifolge. Ein Knoten, den das Gerüst nicht hat (oder ohne Gerüst), wird gemeldet und wirkt nicht.
    subroutine apply_offsets(target, offsets, before, report, names, rotation, translation)
        type(clip), intent(inout) :: target
        type(clip_edit_offset), intent(in) :: offsets(:)
        logical, intent(in) :: before
        type(clip_edit_report), intent(inout) :: report
        character(len=NODE_NAME_LENGTH), intent(in), optional :: names(:)
        real(c_float), intent(in), optional :: rotation(:, :), translation(:, :)

        logical :: done(size(offsets))
        integer :: i, j, node, count, outside, wide
        integer :: chosen(size(offsets))

        done = .false.
        do i = 1, size(offsets)
            if (done(i)) cycle
            if (offsets(i)%before .neqv. before) cycle
            if (.not. allocated(offsets(i)%node)) cycle
            count = 0
            do j = i, size(offsets)
                if (done(j)) cycle
                if (offsets(j)%before .neqv. before) cycle
                if (.not. allocated(offsets(j)%node)) cycle
                if (offsets(j)%node /= offsets(i)%node) cycle
                count = count + 1
                chosen(count) = j
                done(j) = .true.
            end do
            node = 0
            if (present(names)) node = node_named(names, offsets(i)%node)
            if (node == 0 .or. .not. present(rotation) .or. .not. present(translation)) then
                report%bad_offsets = report%bad_offsets + 1
                call note(report%offset_names, offsets(i)%node)
                cycle
            end if
            call offset_clip(target, node, offsets(chosen(:count)), rotation(:, node), translation(:, node), outside, wide)
            report%outside_keys = report%outside_keys + outside
            report%wide_keys = report%wide_keys + wide
            ! Ein Versatz am Wurzelknoten einer Zeile root bleibt in der Pose; der Weg (Spur) kommt aus dem Ablauf
            ! davor. Der Bericht nennt es, damit eine Figur, die gegen ihren Weg dreht, erklärbar ist.
            if (target%root_node == node .and. target%root_mask /= 0) then
                report%root_offsets = report%root_offsets + 1
                call note(report%root_offset_names, offsets(i)%node)
            end if
        end do
    end subroutine apply_offsets

    ! Drehung aus Grad um x, y, z wie transform.rotation (R = Ry · Rx · Rz), als Quaternion (x, y, z, w). Alle
    ! drei 0 geben genau (0, 0, 0, 1).
    pure function offset_turn(degrees) result(q)
        real(c_float), intent(in) :: degrees(3)
        real(c_float) :: q(4)

        real(c_float), parameter :: HALF_RADIANS = 3.14159265358979323846_c_float / 360.0_c_float
        real(c_float) :: qx(4), qy(4), qz(4)

        qx = [sin(degrees(1) * HALF_RADIANS), 0.0_c_float, 0.0_c_float, cos(degrees(1) * HALF_RADIANS)]
        qy = [0.0_c_float, sin(degrees(2) * HALF_RADIANS), 0.0_c_float, cos(degrees(2) * HALF_RADIANS)]
        qz = [0.0_c_float, 0.0_c_float, sin(degrees(3) * HALF_RADIANS), cos(degrees(3) * HALF_RADIANS)]
        q = quat_mul(qy, quat_mul(qx, qz))
    end function offset_turn

    ! Versatz eines Knotens (Zeilen offset und key, alle für diesen Knoten): Die Drehung des Knotens wird
    ! q(t) · q_off(t) (im eigenen Raum des Knotens: um seine Achsen, wie sie in der Pose stehen), sein Ort p(t) + p_off(t)
    ! (im Raum des Elternknotens). q_off ist die Drehung der Zeilen ohne Zeit (offset, in Dateifolge) mal der Kurve der
    ! Schlüssel (key): zwischen Schlüsseln Slerp, Ort linear, vor dem ersten und nach dem letzten gehalten. Der Kanal wird
    ! an der Vereinigung seiner Zeiten und der Schlüsselzeiten im Ablauf neu abgetastet; Schlüssel des Kanals behalten
    ! ihre Zeit, und wo der Versatz genau null ist, auch ihren Wert Bit für Bit. Hat der Knoten keinen Kanal, entsteht
    ! einer aus der Ruhelage (rest_rotation, rest_translation). Ein Teil, der überall null ist (nur Drehung oder nur
    ! Ort), lässt den anderen Kanal unberührt. outside: Schlüssel vor 0 oder hinter dem Ende (wirken gehalten).
    ! wide: benachbarte Schlüssel, deren Drehungen mehr als 180 Grad auseinander liegen (die Kurve nimmt den kurzen Weg
    ! wie jeder Drehkanal der glb; gemeldet statt still anders als eingegeben).
    subroutine offset_clip(target, node, offsets, rest_rotation, rest_translation, outside, wide)
        type(clip), intent(inout) :: target
        integer, intent(in) :: node
        type(clip_edit_offset), intent(in) :: offsets(:)
        real(c_float), intent(in) :: rest_rotation(4), rest_translation(3)
        integer, intent(out), optional :: outside, wide

        real(c_float), allocatable :: times(:), turns(:, :), shifts(:, :), degrees(:, :)
        real(c_float) :: fixed_turn(4), fixed_shift(3), swap_time, swap(4)
        integer :: i, j, n, far
        logical :: turning, moving

        fixed_turn = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        fixed_shift = 0.0_c_float
        n = count(offsets%has_at)
        allocate (times(n), turns(4, n), shifts(3, n), degrees(3, n))
        n = 0
        far = 0
        do i = 1, size(offsets)
            if (offsets(i)%has_at) then
                n = n + 1
                times(n) = offsets(i)%at
                turns(:, n) = offset_turn(offsets(i)%rotation)
                degrees(:, n) = offsets(i)%rotation
                shifts(:, n) = offsets(i)%position
                ! Dieselbe Grenze wie für die Stelle im Kanal (sonst bekäme ein Schlüssel knapp hinter dem
                ! Ende weder Stelle noch Meldung), mit der Toleranz der Ereignisse (der Editor rundet Zeiten auf 1e-6 s).
                if (offsets(i)%at < 0.0_c_float .or. offsets(i)%at > target%duration + END_TOLERANCE) far = far + 1
            else
                if (any(offsets(i)%rotation /= 0.0_c_float)) fixed_turn = quat_mul(fixed_turn, &
                                                                                   offset_turn(offsets(i)%rotation))
                fixed_shift = fixed_shift + offsets(i)%position
            end if
        end do
        if (present(outside)) outside = far
        ! Schlüssel nach der Zeit, gleiche Zeit in Dateifolge (der Leser lässt je Knoten und Zeit nur einen zu).
        do i = 2, n
            j = i
            do while (j > 1)
                if (times(j - 1) <= times(j)) exit
                swap_time = times(j)
                times(j) = times(j - 1)
                times(j - 1) = swap_time
                swap = turns(:, j)
                turns(:, j) = turns(:, j - 1)
                turns(:, j - 1) = swap
                swap(1:3) = shifts(:, j)
                shifts(:, j) = shifts(:, j - 1)
                shifts(:, j - 1) = swap(1:3)
                swap(1:3) = degrees(:, j)
                degrees(:, j) = degrees(:, j - 1)
                degrees(:, j - 1) = swap(1:3)
                j = j - 1
            end do
        end do
        if (present(wide)) then
            wide = 0
            do i = 2, n
                ! An den Grad, wie der Nutzer sie eingibt (je Achse mehr als 180 auseinander), nicht am
                ! Vorzeichen der Quaternion (dieselbe Drehung hat oft das andere Vorzeichen).
                if (any(abs(degrees(:, i) - degrees(:, i - 1)) > 180.0_c_float)) wide = wide + 1
            end do
        end if
        turning = .not. is_identity(fixed_turn)
        moving = any(fixed_shift /= 0.0_c_float)
        do i = 1, n
            if (.not. is_identity(turns(:, i))) turning = .true.
            if (any(shifts(:, i) /= 0.0_c_float)) moving = .true.
        end do
        if (turning) call offset_channel(target, node, PATH_ROTATION, rest_rotation, times, turns, fixed_turn)
        if (moving) call offset_channel(target, node, PATH_TRANSLATION, rest_translation, times, shifts, &
                                        [fixed_shift, 0.0_c_float])
    end subroutine offset_clip

    pure logical function is_identity(q) result(same)
        real(c_float), intent(in) :: q(4)

        same = q(1) == 0.0_c_float .and. q(2) == 0.0_c_float .and. q(3) == 0.0_c_float .and. q(4) == 1.0_c_float
    end function is_identity

    ! Ein Kanal (Drehung oder Ort) des Knotens mit dem Versatz: fixed (Drehung bzw. Ort in 1:3) mal bzw. plus die
    ! Kurve der Schlüssel (times, values). Fehlt der Kanal, entsteht er mit einem Schlüssel bei 0 aus der Ruhelage rest.
    subroutine offset_channel(target, node, path, rest, times, values, fixed)
        type(clip), intent(inout) :: target
        integer, intent(in) :: node, path
        real(c_float), intent(in) :: rest(:), times(:), values(:, :), fixed(4)

        type(channel), allocatable :: grown(:)
        type(channel) :: old
        real(c_float), allocatable :: inside(:), merged(:), out(:, :), finer(:)
        real(c_float) :: base(size(rest)), off(4), off_next(4), angle
        integer :: c, found, rows, k, m, at, inner, pieces, j

        rows = size(rest)
        found = 0
        if (allocated(target%channels)) then
            do c = 1, size(target%channels)
                if (target%channels(c)%node /= node .or. target%channels(c)%path /= path) cycle
                if (.not. allocated(target%channels(c)%times) .or. .not. allocated(target%channels(c)%values)) cycle
                if (size(target%channels(c)%values, 1) /= rows .or. size(target%channels(c)%times) == 0) cycle
                found = c
                exit
            end do
        end if
        if (found == 0) then
            c = 0
            if (allocated(target%channels)) c = size(target%channels)
            allocate (grown(c + 1))
            if (c > 0) grown(:c) = target%channels
            grown(c + 1)%node = node
            grown(c + 1)%path = path
            grown(c + 1)%times = [0.0_c_float]
            grown(c + 1)%values = reshape(rest, [rows, 1])
            grown(c + 1)%from_rest = .true.
            call move_alloc(grown, target%channels)
            found = c + 1
        end if
        old = target%channels(found)
        inner = 0
        do k = 1, size(times)
            if (times(k) >= 0.0_c_float .and. times(k) <= target%duration + END_TOLERANCE) inner = inner + 1
        end do
        ! Beginnt der Kanal nach 0, bekommt er eine Stelle bei 0 (sonst hielte die Laufzeit davor den
        ! ersten Schlüssel statt der Kurve des Versatzes).
        allocate (inside(inner + 1))
        inner = 0
        do k = 1, size(times)
            if (times(k) >= 0.0_c_float .and. times(k) <= target%duration + END_TOLERANCE) then
                inner = inner + 1
                inside(inner) = min(times(k), target%duration)
            end if
        end do
        if (size(times) > 0 .and. old%times(1) > 0.0_c_float) then
            inner = inner + 1
            inside(inner) = 0.0_c_float
        end if
        merged = merged_times(old%times, inside(:inner))
        ! Ändern sich Basis und Versatz im selben Stück, ist Slerp(q0 · o0, q1 · o1) nicht q(t) · o(t). Solche Stücke
        ! werden unterteilt, bis der Versatz je Stück höchstens OFFSET_STEP dreht; die Schlüssel der glb bleiben. Bleibt
        ! die Basis im Stück gleich, ist das Ergebnis ohnehin genau (Rechtsmultiplikation).
        if (path == PATH_ROTATION .and. size(merged) > 1) then
            allocate (finer(0))
            do k = 1, size(merged) - 1
                finer = [finer, merged(k)]
                off = offset_at(merged(k))
                off_next = offset_at(merged(k + 1))
                angle = 2.0_c_float * acos(min(1.0_c_float, abs(dot_product(off, off_next))))
                if (.not. angle > OFFSET_STEP) cycle
                if (all(sample_channel(old, merged(k)) == sample_channel(old, merged(k + 1)))) cycle
                pieces = ceiling(angle / OFFSET_STEP)
                do j = 1, pieces - 1
                    finer = [finer, merged(k) + (merged(k + 1) - merged(k)) * real(j, c_float) / real(pieces, c_float)]
                end do
            end do
            finer = [finer, merged(size(merged))]
            call move_alloc(finer, merged)
        end if
        allocate (out(rows, size(merged)))
        m = 1
        do k = 1, size(merged)
            ! Schlüssel des Kanals mit ihrem Wert (nicht über sample: Slerp an der Stelle 0 rundet), sonst abgetastet.
            at = 0
            do while (m <= size(old%times))
                if (old%times(m) > merged(k)) exit
                if (old%times(m) == merged(k)) at = m
                m = m + 1
            end do
            if (at > 0) then
                base = old%values(:, at)
            else
                base = sample_channel(old, merged(k))
            end if
            off = offset_at(merged(k))
            if (path == PATH_ROTATION) then
                if (is_identity(off)) then
                    out(:, k) = base
                else
                    out(:, k) = quat_mul(base, off)
                    out(:, k) = out(:, k) / sqrt(sum(out(:, k) * out(:, k)))
                end if
            else
                if (all(off(1:3) == 0.0_c_float)) then
                    out(:, k) = base
                else
                    out(:, k) = base + off(1:3)
                end if
            end if
        end do
        call move_alloc(merged, target%channels(found)%times)
        call move_alloc(out, target%channels(found)%values)

    contains

        ! Der Versatz zur Zeit t: fixed mal (Drehung) bzw. plus (Ort) die Kurve der Schlüssel.
        function offset_at(t) result(value)
            real(c_float), intent(in) :: t
            real(c_float) :: value(4)

            real(c_float) :: curve(4), f
            integer :: low, high, mid, n

            n = size(times)
            if (path == PATH_ROTATION) then
                curve = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            else
                curve = 0.0_c_float
            end if
            if (n > 0) then
                if (t <= times(1)) then
                    curve(:rows) = values(:rows, 1)
                else if (t >= times(n)) then
                    curve(:rows) = values(:rows, n)
                else
                    low = 1
                    high = n
                    do while (high - low > 1)
                        mid = (low + high) / 2
                        if (times(mid) <= t) then
                            low = mid
                        else
                            high = mid
                        end if
                    end do
                    f = (t - times(low)) / (times(high) - times(low))
                    if (path == PATH_ROTATION) then
                        curve = slerp(values(:, low), values(:, high), f)
                    else
                        curve(:rows) = (1.0_c_float - f) * values(:rows, low) + f * values(:rows, high)
                    end if
                end if
            end if
            if (path == PATH_ROTATION) then
                if (is_identity(fixed)) then
                    value = curve
                else if (is_identity(curve)) then
                    value = fixed
                else
                    value = quat_mul(fixed, curve)
                end if
            else
                value = 0.0_c_float
                value(1:3) = fixed(1:3) + curve(1:3)
            end if
        end function offset_at
    end subroutine offset_channel

    ! Nummer des Ablaufs mit diesem Namen in clips (ab 1) oder 0.
    pure function find_clip(clips, name) result(at)
        type(clip), intent(in) :: clips(:)
        character(len=*), intent(in) :: name
        integer :: at

        do at = 1, size(clips)
            if (.not. allocated(clips(at)%name)) cycle
            if (clips(at)%name == name) return
        end do
        at = 0
    end function find_clip

    ! Ausschnitt: nur die Zeit von start bis finish (Sekunden im Ablauf, 0 ≤ start < finish ≤ Dauer) bleibt, die neue
    ! Zeit beginnt bei 0. Jeder Kanal bekommt an beiden Rändern einen Schlüssel mit seinem Wert dort (nach seiner
    ! Mischregel), dazwischen bleiben seine Schlüssel unverändert. Ereignisse ändert erst edit_clip_events.
    subroutine trim_clip(target, start, finish)
        type(clip), intent(inout) :: target
        real(c_float), intent(in) :: start, finish

        integer :: c

        if (allocated(target%channels)) then
            do c = 1, size(target%channels)
                call trim_channel(target%channels(c), start, finish)
            end do
        end if
        target%duration = finish - start
    end subroutine trim_clip

    subroutine trim_channel(track, start, finish)
        type(channel), intent(inout) :: track
        real(c_float), intent(in) :: start, finish

        real(c_float), allocatable :: times(:), values(:, :)
        integer :: n, k, inner, at

        if (.not. allocated(track%times)) return
        n = size(track%times)
        if (n == 0) return
        if (n == 1) then
            track%times(1) = max(track%times(1) - start, 0.0_c_float)
            return
        end if
        inner = 0
        do k = 1, n
            if (track%times(k) > start .and. track%times(k) < finish) inner = inner + 1
        end do
        allocate (times(inner + 2), values(size(track%values, 1), inner + 2))
        times(1) = 0.0_c_float
        values(:, 1) = sample_channel(track, start)
        at = 1
        do k = 1, n
            if (.not. (track%times(k) > start .and. track%times(k) < finish)) cycle
            at = at + 1
            times(at) = track%times(k) - start
            values(:, at) = track%values(:, k)
        end do
        times(inner + 2) = finish - start
        values(:, inner + 2) = sample_channel(track, finish)
        call move_alloc(times, track%times)
        call move_alloc(values, track%values)
    end subroutine trim_channel

    ! Gewicht der Naht an der Stelle x (0 am Beginn der Naht, 1 am Ende des Ablaufs): x²(3 − 2x), wie das Überblenden.
    pure function seam_weight(x) result(w)
        real(c_float), intent(in) :: x
        real(c_float) :: w

        real(c_float) :: s

        s = min(max(x, 0.0_c_float), 1.0_c_float)
        w = s * s * (3.0_c_float - 2.0_c_float * s)
    end function seam_weight

    ! Naht der Schleife: Die letzten seconds Sekunden blenden jeden Kanal auf seinen Wert zur Zeit 0 über (Gewicht
    ! seam_weight vom Beginn der Naht bis zum Ende), sodass die Schleife ohne Sprung schließt; Drehungen mit Slerp, alles
    ! andere linear. Neue Schlüssel in der Naht: SEAM_STEPS + 1 gleichmäßig verteilte Stellen und die Schlüssel der
    ! Datei dazwischen. Davor bleibt jeder Kanal, wie er war.
    subroutine seam_clip(target, seconds)
        type(clip), intent(inout) :: target
        real(c_float), intent(in) :: seconds

        integer :: c
        real(c_float) :: length

        if (.not. allocated(target%channels)) return
        if (target%duration <= 0.0_c_float) return
        length = min(seconds, target%duration)
        if (length <= 0.0_c_float) return
        do c = 1, size(target%channels)
            call seam_channel(target%channels(c), target%duration, length)
        end do
    end subroutine seam_clip

    subroutine seam_channel(track, duration, length)
        type(channel), intent(inout) :: track
        real(c_float), intent(in) :: duration, length

        real(c_float), allocatable :: times(:), values(:, :), points(:)
        real(c_float) :: low, w, first(size(track%values, 1)), here(size(track%values, 1))
        integer :: n, k, kept, inner, at, p, rows

        if (.not. allocated(track%times)) return
        n = size(track%times)
        if (n < 2) return
        rows = size(track%values, 1)
        low = duration - length
        kept = 0
        inner = 0
        do k = 1, n
            if (track%times(k) < low) then
                kept = kept + 1
            else if (track%times(k) > low .and. track%times(k) < duration) then
                inner = inner + 1
            end if
        end do
        ! Stellen der Naht: das gleichmäßige Raster und die Schlüssel der Datei dazwischen, aufsteigend, ohne doppelte.
        allocate (points(SEAM_STEPS + 1 + inner))
        at = 0
        do p = 0, SEAM_STEPS
            at = at + 1
            if (p == SEAM_STEPS) then
                points(at) = duration
            else
                points(at) = low + length * real(p, c_float) / real(SEAM_STEPS, c_float)
            end if
        end do
        do k = 1, n
            if (track%times(k) > low .and. track%times(k) < duration) then
                if (any(points(:at) == track%times(k))) cycle
                at = at + 1
                points(at) = track%times(k)
            end if
        end do
        call sort_times(points(:at))
        first = sample_channel(track, 0.0_c_float)
        allocate (times(kept + at), values(rows, kept + at))
        times(:kept) = track%times(:kept)
        values(:, :kept) = track%values(:, :kept)
        do p = 1, at
            here = sample_channel(track, points(p))
            w = seam_weight((points(p) - low) / length)
            times(kept + p) = points(p)
            if (track%path == PATH_ROTATION .and. rows == 4) then
                values(:, kept + p) = slerp(here, first, w)
            else
                values(:, kept + p) = (1.0_c_float - w) * here + w * first
            end if
        end do
        call move_alloc(times, track%times)
        call move_alloc(values, track%values)
    end subroutine seam_channel

    ! Wenige Stellen: einfach sortiert.
    pure subroutine sort_times(values)
        real(c_float), intent(inout) :: values(:)

        integer :: i, j
        real(c_float) :: swap

        do i = 2, size(values)
            j = i
            do while (j > 1)
                if (values(j - 1) <= values(j)) exit
                swap = values(j)
                values(j) = values(j - 1)
                values(j - 1) = swap
                j = j - 1
            end do
        end do
    end subroutine sort_times

    ! Tempo: Alle Zeiten (Schlüssel, Dauer, Ereignisse) durch factor (> 0); 2 ist doppelt so schnell.
    ! Zwei verschiedene Schlüsselzeiten einer Wertkurve können beim Teilen in real(c_float) zusammenfallen (Faktor 5:
    ! 3072 und 3072.000244140625 werden beide 614.4000244140625). Dann entfällt der spätere Schlüssel (der Abschnitt
    ! hätte die Länge 0, curve_value teilte durch sie), mit Zählung und Namen im Bericht.
    subroutine scale_clip_speed(target, factor, report)
        type(clip), intent(inout) :: target
        real(c_float), intent(in) :: factor
        type(clip_edit_report), intent(inout), optional :: report

        integer :: c, dropped

        if (.not. factor > 0.0_c_float) return
        if (allocated(target%channels)) then
            do c = 1, size(target%channels)
                if (allocated(target%channels(c)%times)) target%channels(c)%times = target%channels(c)%times / factor
            end do
        end if
        target%duration = target%duration / factor
        if (allocated(target%event_times)) target%event_times = target%event_times / factor
        if (allocated(target%root_times)) target%root_times = target%root_times / factor
        if (allocated(target%curves)) then
            do c = 1, size(target%curves)
                target%curves(c)%times = target%curves(c)%times / factor
                ! Die Steigungen gelten je Sekunde; mit der geteilten Zeitachse wachsen sie im selben Maß, sonst wäre
                ! die Kurve nach dem Tempo eine andere (Hermite: h · Steigung).
                if (allocated(target%curves(c)%slopes_in)) target%curves(c)%slopes_in = &
                    target%curves(c)%slopes_in * factor
                if (allocated(target%curves(c)%slopes_out)) target%curves(c)%slopes_out = &
                    target%curves(c)%slopes_out * factor
                call merge_curve_times(target%curves(c), dropped)
                if (dropped > 0 .and. present(report)) then
                    report%curve_speed_collisions = report%curve_speed_collisions + dropped
                    call note(report%collision_names, target%curves(c)%name)
                end if
            end do
        end if
    end subroutine scale_clip_speed

    ! Schlüssel einer Wertkurve (nach dem Tempo) mit gleicher Zeit zusammenlegen: Der frühere bleibt, der spätere
    ! entfällt samt Wert, Art und Steigungen. Liefert die Zahl der entfallenen Schlüssel.
    subroutine merge_curve_times(track, dropped)
        type(clip_curve), intent(inout) :: track
        integer, intent(out) :: dropped

        integer :: i, kept, n

        dropped = 0
        if (.not. allocated(track%times)) return
        if (.not. allocated(track%values)) return
        n = size(track%times)
        if (n < 2) return
        kept = 1
        do i = 2, n
            if (track%times(i) == track%times(kept)) then
                dropped = dropped + 1
                cycle
            end if
            kept = kept + 1
            track%times(kept) = track%times(i)
            track%values(kept) = track%values(i)
            if (allocated(track%tangents)) track%tangents(kept) = track%tangents(i)
            if (allocated(track%slopes_in)) track%slopes_in(kept) = track%slopes_in(i)
            if (allocated(track%slopes_out)) track%slopes_out(kept) = track%slopes_out(i)
        end do
        if (dropped > 0) then
            track%times = track%times(:kept)
            track%values = track%values(:kept)
            if (allocated(track%tangents)) track%tangents = track%tangents(:kept)
            if (allocated(track%slopes_in)) track%slopes_in = track%slopes_in(:kept)
            if (allocated(track%slopes_out)) track%slopes_out = track%slopes_out(:kept)
            call resolve_tangents(track)
        end if
    end subroutine merge_curve_times

    ! Wertkurven eines Ablaufs aus den Schlüsseln der Zeilen curve (ersetzt vorhandene). Geerbte Schlüssel eines
    ! gespiegelten Ablaufs (before) heißen nach den Namensregeln wie die andere Seite, wenn mirrored (wie Ereignisse);
    ! ein eigener Schlüssel gleichen Namens zur selben Zeit (Toleranz END_TOLERANCE) ersetzt einen geerbten der Schicht
    ! davor (die eigenen Zeilen kommen nach den geerbten; innerhalb einer Schicht bleibt jeder Schlüssel). Je Name eine
    ! Kurve in der Folge des ersten Auftretens, Schlüssel nach Zeit (bei gleicher Zeit gibt es nur einen). Schlüssel
    ! vor 0 oder hinter dem Ende bleiben (sie bestimmen den Wert zwischen dem letzten Schlüssel im Ablauf und ihnen)
    ! und werden gemeldet. Werte werden nicht gespiegelt.
    subroutine set_curves(target, keys, mirrored, rules, report)
        type(clip), intent(inout) :: target
        type(clip_edit_curve), intent(in) :: keys(:)
        logical, intent(in) :: mirrored
        type(mirror_rule), intent(in) :: rules(:)
        type(clip_edit_report), intent(inout) :: report

        type(clip_edit_curve) :: named(size(keys))
        logical :: kept(size(keys)), taken(size(keys))
        integer :: i, j, k, n, curves, low, swap_curve
        real(c_float) :: swap_time, swap_value, swap_in, swap_out

        do i = 1, size(keys)
            named(i) = keys(i)
            if (.not. allocated(named(i)%name)) named(i)%name = ""
            if (keys(i)%before .and. mirrored) named(i)%name = mirror_name(named(i)%name, rules)
        end do
        do i = 1, size(keys)
            kept(i) = len(named(i)%name) > 0
            if (.not. kept(i)) cycle
            do j = i + 1, size(keys)
                if (named(j)%name /= named(i)%name) cycle
                ! Nur ein eigener Schlüssel ersetzt einen geerbten der Schicht davor (dieselbe Zeit nach
                ! der Toleranz des Lesers); innerhalb einer Schicht trennt der Leser die Zeiten selbst, der Kern wirft
                ! nichts weg, was der Leser annimmt.
                if (named(j)%before .eqv. named(i)%before) cycle
                if (abs(named(j)%at - named(i)%at) < END_TOLERANCE) then
                    kept(i) = .false.
                    exit
                end if
            end do
        end do
        taken = .not. kept
        curves = 0
        do i = 1, size(keys)
            if (.not. taken(i)) curves = curves + 1
            if (taken(i)) cycle
            do j = i + 1, size(keys)
                if (.not. taken(j) .and. named(j)%name == named(i)%name) taken(j) = .true.
            end do
        end do
        if (allocated(target%curves)) deallocate (target%curves)
        allocate (target%curves(curves))
        taken = .not. kept
        k = 0
        do i = 1, size(keys)
            if (taken(i)) cycle
            k = k + 1
            n = 0
            do j = i, size(keys)
                if (.not. taken(j) .and. named(j)%name == named(i)%name) n = n + 1
            end do
            target%curves(k)%name = named(i)%name
            allocate (target%curves(k)%times(n), target%curves(k)%values(n), target%curves(k)%tangents(n), &
                      target%curves(k)%slopes_in(n), target%curves(k)%slopes_out(n))
            n = 0
            do j = i, size(keys)
                if (taken(j) .or. named(j)%name /= named(i)%name) cycle
                taken(j) = .true.
                n = n + 1
                target%curves(k)%times(n) = named(j)%at
                target%curves(k)%values(n) = named(j)%value
                ! Art und Steigungen des Schlüssels (set_curves löst sie nach dem Sortieren auf).
                target%curves(k)%tangents(n) = named(j)%tangent
                target%curves(k)%slopes_in(n) = named(j)%slope_in
                target%curves(k)%slopes_out(n) = named(j)%slope_out
                if (.not. named(j)%inherited .and. &
                    (named(j)%at < 0.0_c_float .or. named(j)%at > target%duration + END_TOLERANCE)) then
                    report%outside_curves = report%outside_curves + 1
                    call note(report%curve_names, named(j)%name)
                end if
            end do
            ! Nach Zeit sortieren (stabil, Einfügen; wenige Schlüssel je Kurve).
            do j = 2, n
                swap_time = target%curves(k)%times(j)
                swap_value = target%curves(k)%values(j)
                swap_curve = target%curves(k)%tangents(j)
                swap_in = target%curves(k)%slopes_in(j)
                swap_out = target%curves(k)%slopes_out(j)
                low = j - 1
                do while (low >= 1)
                    if (.not. target%curves(k)%times(low) > swap_time) exit
                    target%curves(k)%times(low + 1) = target%curves(k)%times(low)
                    target%curves(k)%values(low + 1) = target%curves(k)%values(low)
                    target%curves(k)%tangents(low + 1) = target%curves(k)%tangents(low)
                    target%curves(k)%slopes_in(low + 1) = target%curves(k)%slopes_in(low)
                    target%curves(k)%slopes_out(low + 1) = target%curves(k)%slopes_out(low)
                    low = low - 1
                end do
                target%curves(k)%times(low + 1) = swap_time
                target%curves(k)%values(low + 1) = swap_value
                target%curves(k)%tangents(low + 1) = swap_curve
                target%curves(k)%slopes_in(low + 1) = swap_in
                target%curves(k)%slopes_out(low + 1) = swap_out
            end do
            call resolve_tangents(target%curves(k))
        end do
    end subroutine set_curves

    ! Löst die Steigungen einer Kurve nach ihren Arten auf (nach dem Sortieren). Ohne einen Schlüssel mit Tangente
    ! fallen alle drei Felder weg: Die Kurve rechnet dann linear.
    ! NONE und AUTO in einem glatten Abschnitt nehmen die automatische Steigung (Fritsch–Butland: 0 an den Enden, bei
    ! Stillstand oder Richtungswechsel, sonst das gewichtete harmonische Mittel der Sekanten).
    subroutine resolve_tangents(track)
        type(clip_curve), intent(inout) :: track

        real(c_float), allocatable :: automatic(:)
        integer :: i, n
        logical :: curvy

        n = 0
        if (allocated(track%tangents)) n = size(track%tangents)
        curvy = .false.
        do i = 1, n
            if (track%tangents(i) /= TANGENT_NONE) curvy = .true.
        end do
        if (.not. curvy) then
            if (allocated(track%tangents)) deallocate (track%tangents)
            if (allocated(track%slopes_in)) deallocate (track%slopes_in)
            if (allocated(track%slopes_out)) deallocate (track%slopes_out)
            return
        end if
        if (.not. allocated(track%slopes_in)) allocate (track%slopes_in(n))
        if (.not. allocated(track%slopes_out)) allocate (track%slopes_out(n))
        allocate (automatic(n))
        automatic = 0.0_c_float
        do i = 2, n - 1
            automatic(i) = auto_slope(track%times(i - 1), track%values(i - 1), track%times(i), track%values(i), &
                                      track%times(i + 1), track%values(i + 1))
        end do
        do i = 1, n
            select case (track%tangents(i))
            case (TANGENT_FLAT)
                track%slopes_in(i) = 0.0_c_float
                track%slopes_out(i) = 0.0_c_float
            case (TANGENT_FREE)
                ! Eine Steigung für beide Seiten (slope_in; der Leser und die API setzen sie).
                track%slopes_out(i) = track%slopes_in(i)
            case (TANGENT_BROKEN)
                ! Je Seite eine (stehen schon).
            case default
                ! NONE und AUTO: automatisch (nur in einem Abschnitt mit einer Tangente wirksam).
                track%slopes_in(i) = automatic(i)
                track%slopes_out(i) = automatic(i)
            end select
        end do
    end subroutine resolve_tangents

    ! Automatische Steigung an einem inneren Schlüssel (Fritsch–Butland): 0 bei Stillstand oder Richtungswechsel, sonst
    ! das gewichtete harmonische Mittel der Sekantensteigungen davor und danach.
    pure function auto_slope(t0, v0, t1, v1, t2, v2) result(s)
        real(c_float), intent(in) :: t0, v0, t1, v1, t2, v2
        real(c_float) :: s

        real(c_float) :: h0, h1, d0, d1

        s = 0.0_c_float
        h0 = t1 - t0
        h1 = t2 - t1
        if (h0 <= 0.0_c_float .or. h1 <= 0.0_c_float) return
        d0 = (v1 - v0) / h0
        d1 = (v2 - v1) / h1
        if (d0 * d1 <= 0.0_c_float) return
        s = 3.0_c_float * (h0 + h1) / ((2.0_c_float * h1 + h0) / d0 + (h1 + 2.0_c_float * h0) / d1)
    end function auto_slope

    ! Wert einer Wertkurve zur Zeit t: linear zwischen den Nachbarschlüsseln, vor dem ersten und nach dem letzten
    ! gehalten (Zeiten steigend, wie set_curves sie legt). Ohne Schlüssel 0.
    ! Mit tangents/slopes_in/slopes_out (wie set_curves sie auflöst) wird ein Abschnitt Hermite, sobald
    ! einer seiner beiden Schlüssel eine Tangente hat (TANGENT_* ungleich NONE); ohne einen solchen Schlüssel bleibt alles
    ! linear. An den Schlüsseln gilt genau ihr Wert.
    pure function curve_value(times, values, t, tangents, slopes_in, slopes_out) result(value)
        real(c_float), intent(in) :: times(:), values(:)
        real(c_float), intent(in) :: t
        integer, intent(in), optional :: tangents(:)
        real(c_float), intent(in), optional :: slopes_in(:), slopes_out(:)
        real(c_float) :: value

        integer :: low, high, middle, n
        real(c_float) :: f, h, s, s2, s3
        logical :: has_tangents

        n = min(size(times), size(values))
        value = 0.0_c_float
        if (n == 0) return
        ! Ohne die drei Felder (oder zu kurze) rechnet alles linear; sonst entscheidet der Abschnitt selbst (kein
        ! Durchgang über die ganze Kurve, der je Abfrage eine Kopie anlegte).
        has_tangents = present(tangents) .and. present(slopes_in) .and. present(slopes_out)
        if (has_tangents) then
            has_tangents = size(tangents) >= n .and. size(slopes_in) >= n .and. size(slopes_out) >= n
        end if
        if (.not. t > times(1)) then
            value = values(1)
            return
        end if
        if (.not. t < times(n)) then
            value = values(n)
            return
        end if
        ! Größtes low mit times(low) <= t; dann times(low + 1) > t, der Nenner ist nie null.
        low = 1
        high = n
        do while (high - low > 1)
            middle = (low + high) / 2
            if (times(middle) <= t) then
                low = middle
            else
                high = middle
            end if
        end do
        h = times(high) - times(low)
        f = (t - times(low)) / h
        if (has_tangents) then
            if (tangents(low) /= TANGENT_NONE .or. tangents(high) /= TANGENT_NONE) then
                ! Hermite zwischen a und b; ma die Steigung rechts von low, mb links von high.
                s = f
                s2 = s * s
                s3 = s2 * s
                value = (2.0_c_float * s3 - 3.0_c_float * s2 + 1.0_c_float) * values(low) &
                        + (s3 - 2.0_c_float * s2 + s) * h * slopes_out(low) &
                        + (-2.0_c_float * s3 + 3.0_c_float * s2) * values(high) &
                        + (s3 - s2) * h * slopes_in(high)
                return
            end if
        end if
        value = values(low) + f * (values(high) - values(low))
    end function curve_value

    ! Ereignisse nach Ausschnitt und Nachbesserung. start ist der Beginn des Ausschnitts (Zeiten der Datei rücken um ihn
    ! nach vorn, trimmed: was außerhalb liegt, fällt weg), events die Zeilen der Datei: Name#n verschiebt (at) oder
    ! schaltet ab (off) das n-te gleichnamige Ereignis der Datei, ein Ereignis ohne Nummer kommt neu dazu. at gilt in
    ! Sekunden des geschnittenen Ablaufs. Ein verschobenes Ereignis bleibt, auch wenn der Ausschnitt seine alte Zeit
    ! wegnähme. Reihenfolge: die der Datei, dann die neuen in Zeilenfolge.
    ! Ein Ereignis genau am Ende (END_TOLERANCE) feuert in einer Schleife nie: Die Engine meldet je Umlauf die Zeiten
    ! in [Anfang, Ende) (crossed_events). Mit Naht (looped, die Datei sagt loop) ist das Ende der Anfang, das Ereignis
    ! rückt auf 0 und feuert einmal je Durchgang; ohne Naht bleibt es (es feuert, wenn der Ablauf am Ende stehen
    ! bleibt) und wird gemeldet (end_events).
    subroutine edit_clip_events(target, start, trimmed, events, report, looped)
        type(clip), intent(inout) :: target
        real(c_float), intent(in) :: start
        logical, intent(in) :: trimmed
        type(clip_edit_event), intent(in) :: events(:)
        type(clip_edit_report), intent(inout) :: report
        logical, intent(in), optional :: looped

        real(c_float), allocatable :: times(:)
        character(len=NODE_NAME_LENGTH), allocatable :: names(:)
        integer, allocatable :: ordinal(:)
        logical, allocatable :: used(:)
        integer :: old, i, e, count, found
        real(c_float) :: time
        logical :: keep, sewn

        sewn = .false.
        if (present(looped)) sewn = looped
        old = 0
        if (allocated(target%event_times)) old = size(target%event_times)
        allocate (times(old + size(events)), names(old + size(events)), ordinal(old), used(size(events)))
        used = .false.
        call event_ordinals(target, old, ordinal)
        count = 0
        do i = 1, old
            time = target%event_times(i) - start
            keep = .not. trimmed .or. (time >= 0.0_c_float .and. time <= target%duration + END_TOLERANCE)
            found = 0
            do e = 1, size(events)
                if (events(e)%ordinal /= ordinal(i)) cycle
                if (events(e)%name /= trim(target%event_names(i))) cycle
                found = e
                exit
            end do
            if (found > 0) then
                used(found) = .true.
                if (events(found)%off) cycle
                if (events(found)%has_at) then
                    time = events(found)%at
                    keep = time <= target%duration + END_TOLERANCE
                    if (.not. keep) call note_outside(report, events(found)%name)
                end if
            end if
            if (.not. keep) cycle
            count = count + 1
            times(count) = at_end(time)
            names(count) = target%event_names(i)
        end do
        do e = 1, size(events)
            if (events(e)%ordinal == 0) then
                if (.not. events(e)%has_at .or. events(e)%off) cycle
                if (events(e)%at > target%duration + END_TOLERANCE .or. events(e)%at < 0.0_c_float) then
                    call note_outside(report, events(e)%name)
                    cycle
                end if
                count = count + 1
                times(count) = at_end(events(e)%at)
                names(count) = events(e)%name
            else if (.not. used(e)) then
                report%unknown_events = report%unknown_events + 1
                call note(report%event_names, events(e)%name)
            end if
        end do
        target%event_times = times(:count)
        target%event_names = names(:count)

    contains

        ! Die Zeit eines Ereignisses, das bleibt; genau am Ende: mit Naht der Anfang, sonst gemeldet.
        function at_end(given) result(placed)
            real(c_float), intent(in) :: given
            real(c_float) :: placed

            placed = given
            if (given < target%duration - END_TOLERANCE) return
            if (sewn) then
                placed = 0.0_c_float
            else
                placed = min(given, target%duration)
                report%end_events = report%end_events + 1
            end if
        end function at_end
    end subroutine edit_clip_events

    ! Die Nummer jedes Ereignisses unter den gleichnamigen in Zeitfolge (ab 1; bei gleicher Zeit zählt die Dateifolge).
    pure subroutine event_ordinals(target, count, ordinal)
        type(clip), intent(in) :: target
        integer, intent(in) :: count
        integer, intent(out) :: ordinal(:)

        integer :: i, j

        do i = 1, count
            ordinal(i) = 1
            do j = 1, count
                if (j == i) cycle
                if (target%event_names(j) /= target%event_names(i)) cycle
                if (target%event_times(j) < target%event_times(i) .or. &
                    (target%event_times(j) == target%event_times(i) .and. j < i)) ordinal(i) = ordinal(i) + 1
            end do
        end do
    end subroutine event_ordinals

    subroutine note_missing(report, name)
        type(clip_edit_report), intent(inout) :: report
        character(len=*), intent(in) :: name

        report%missing = report%missing + 1
        call note(report%missing_names, name)
    end subroutine note_missing

    subroutine note_outside(report, name)
        type(clip_edit_report), intent(inout) :: report
        character(len=*), intent(in) :: name

        report%outside_events = report%outside_events + 1
        call note(report%event_names, name)
    end subroutine note_outside

    pure subroutine note(names, name)
        character(len=NODE_NAME_LENGTH), intent(inout) :: names(:)
        character(len=*), intent(in) :: name

        integer :: i

        do i = 1, size(names)
            if (names(i) == name) return
            if (len_trim(names(i)) == 0) then
                names(i) = name
                return
            end if
        end do
    end subroutine note

    ! Nummer des Knotens mit diesem Namen (erster Treffer) oder 0.
    pure function node_named(names, name) result(at)
        character(len=NODE_NAME_LENGTH), intent(in) :: names(:)
        character(len=*), intent(in) :: name
        integer :: at

        do at = 1, size(names)
            if (trim(names(at)) == name) return
        end do
        at = 0
    end function node_named

    ! Der lineare Teil (Drehung mal Größe) der Ruhelage aller Vorfahren des Knotens node: führt einen Weg im Raum
    ! seines Elternknotens in den Raum des Modells.
    pure function parent_linear(parent, rotation, scale, node) result(linear)
        integer, intent(in) :: parent(:)
        real(c_float), intent(in) :: rotation(:, :), scale(:, :)
        integer, intent(in) :: node
        real(c_float) :: linear(3, 3)

        real(c_float) :: m(4, 4), local(3, 3)
        integer :: k, steps, axis

        linear = 0.0_c_float
        do axis = 1, 3
            linear(axis, axis) = 1.0_c_float
        end do
        k = 0
        if (node >= 1 .and. node <= size(parent)) k = parent(node)
        steps = 0
        do while (k >= 1 .and. k <= size(parent) .and. steps < size(parent))
            m = quaternion_matrix(rotation(:, k))
            do axis = 1, 3
                local(:, axis) = m(1:3, axis) * scale(axis, k)
            end do
            linear = matmul(local, linear)
            k = parent(k)
            steps = steps + 1
        end do
    end function parent_linear

    ! Die Drehung der Ruhelage aller Vorfahren des Knotens node (Quaternion x, y, z, w).
    pure function parent_turn(parent, rotation, node) result(q)
        integer, intent(in) :: parent(:)
        real(c_float), intent(in) :: rotation(:, :)
        integer, intent(in) :: node
        real(c_float) :: q(4)

        integer :: k, steps

        q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        k = 0
        if (node >= 1 .and. node <= size(parent)) k = parent(node)
        steps = 0
        do while (k >= 1 .and. k <= size(parent) .and. steps < size(parent))
            q = quat_mul(rotation(:, k), q)
            k = parent(k)
            steps = steps + 1
        end do
    end function parent_turn

    pure function quat_mul(a, b) result(q)
        real(c_float), intent(in) :: a(4), b(4)
        real(c_float) :: q(4)

        q(1) = a(4) * b(1) + a(1) * b(4) + a(2) * b(3) - a(3) * b(2)
        q(2) = a(4) * b(2) - a(1) * b(3) + a(2) * b(4) + a(3) * b(1)
        q(3) = a(4) * b(3) + a(1) * b(2) - a(2) * b(1) + a(3) * b(4)
        q(4) = a(4) * b(4) - a(1) * b(1) - a(2) * b(2) - a(3) * b(3)
    end function quat_mul

    ! Gierwinkel einer Drehung um die Hochachse, Gier zuerst (y-x-z): der Winkel der gedrehten Blickachse +z im
    ! Grundriss, atan2(x, z). Nicken und Rollen verkürzen die Achse nur, sie drehen sie nicht (ein wippendes Becken
    ! verfälscht die Gier nicht).
    pure function yaw_of(q) result(yaw)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: yaw

        real(c_float) :: fx, fz

        fx = 2.0_c_float * (q(1) * q(3) + q(4) * q(2))
        fz = 1.0_c_float - 2.0_c_float * (q(1) * q(1) + q(2) * q(2))
        yaw = 0.0_c_float
        if (abs(fx) + abs(fz) > 1.0e-12_c_float) yaw = atan2(fx, fz)
    end function yaw_of

    ! Drehwinkel des Anteils einer Drehung um die Hochachse y (Swing-Twist), im Bereich −2π bis 2π; der Aufrufer
    ! wickelt fortlaufend ab. Nicken und Rollen zählen nicht.
    pure function twist_y(q) result(angle)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: angle

        angle = 0.0_c_float
        if (abs(q(2)) + abs(q(4)) > 1.0e-12_c_float) angle = 2.0_c_float * atan2(q(2), q(4))
    end function twist_y

    pure function inverse3(m) result(inverse)
        real(c_float), intent(in) :: m(3, 3)
        real(c_float) :: inverse(3, 3)

        real(c_float) :: det

        inverse(1, 1) = m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2)
        inverse(1, 2) = m(1, 3) * m(3, 2) - m(1, 2) * m(3, 3)
        inverse(1, 3) = m(1, 2) * m(2, 3) - m(1, 3) * m(2, 2)
        inverse(2, 1) = m(2, 3) * m(3, 1) - m(2, 1) * m(3, 3)
        inverse(2, 2) = m(1, 1) * m(3, 3) - m(1, 3) * m(3, 1)
        inverse(2, 3) = m(1, 3) * m(2, 1) - m(1, 1) * m(2, 3)
        inverse(3, 1) = m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1)
        inverse(3, 2) = m(1, 2) * m(3, 1) - m(1, 1) * m(3, 2)
        inverse(3, 3) = m(1, 1) * m(2, 2) - m(1, 2) * m(2, 1)
        det = m(1, 1) * inverse(1, 1) + m(1, 2) * inverse(2, 1) + m(1, 3) * inverse(3, 1)
        if (abs(det) > 1.0e-20_c_float) then
            inverse = inverse / det
        else
            inverse = 0.0_c_float
        end if
    end function inverse3

    ! Die Zeiten zweier Kanäle zusammen, aufsteigend und ohne doppelte.
    pure function merged_times(a, b) result(times)
        real(c_float), intent(in) :: a(:), b(:)
        real(c_float), allocatable :: times(:)

        real(c_float) :: pool(size(a) + size(b))
        integer :: i, n

        pool(:size(a)) = a
        pool(size(a) + 1:) = b
        call sort_times(pool)
        allocate (times(size(pool)))
        n = 0
        do i = 1, size(pool)
            if (n > 0) then
                if (pool(i) == times(n)) cycle
            end if
            n = n + 1
            times(n) = pool(i)
        end do
        times = times(:n)
    end function merged_times

    ! Wurzelbewegung (Zeile root). Der Weg des Knotens node kommt aus der Pose heraus und bleibt als Wegspur am
    ! Ablauf: Spur(t) = Wert(t) − Wert(0) im Raum des Modells (linear: Ruhelage der Vorfahren), in den Achsen der Maske
    ! (ROOT_X, ROOT_Y, ROOT_Z); mit ROOT_TURN die Gier um die Hochachse (yaw_of, fortlaufend ohne Sprung bei ±180°),
    ! herausgedreht um die Hochachse des Modells (Nicken und Rollen bleiben). Ohne Bits nur die Spur in allen Achsen für
    ! Abfragen; die Pose bleibt. Die Spur hat die Schlüssel der beteiligten Kanäle; ein Ortskanal geht zwischen seinen
    ! Schlüsseln linear, seine Spur deshalb auch, und der Ort bleibt in den Achsen der Maske überall bei Wert(0).
    subroutine extract_root(target, node, mask, linear, turn, found)
        type(clip), intent(inout) :: target
        integer, intent(in) :: node, mask
        real(c_float), intent(in) :: linear(3, 3), turn(4)
        ! Falsch, wenn der Knoten im Ablauf weder Ort noch Drehung hat (dann keine Spur, der Aufrufer meldet).
        logical, intent(out), optional :: found

        real(c_float), allocatable :: times(:), values(:, :), none(:)
        real(c_float) :: p0(3), d(3), m(3), inverse(3, 3), yaw, last, spin(4), back(4), q(4), q0(4), back0(4)
        integer :: c, k, n, axis, place, rot, done
        logical :: query, plain, moves, turns

        if (present(found)) found = .false.
        if (.not. allocated(target%channels)) return
        query = iand(mask, ROOT_X + ROOT_Y + ROOT_Z + ROOT_TURN) == 0
        place = 0
        rot = 0
        do c = 1, size(target%channels)
            if (target%channels(c)%node /= node) cycle
            if (.not. allocated(target%channels(c)%times)) cycle
            if (size(target%channels(c)%times) == 0) cycle
            if (target%channels(c)%path == PATH_TRANSLATION .and. size(target%channels(c)%values, 1) == 3) place = c
            if (target%channels(c)%path == PATH_ROTATION .and. size(target%channels(c)%values, 1) == 4) rot = c
        end do
        moves = place > 0 .and. (query .or. iand(mask, ROOT_X + ROOT_Y + ROOT_Z) /= 0)
        turns = rot > 0 .and. (query .or. iand(mask, ROOT_TURN) /= 0)
        allocate (none(0))
        if (moves .and. turns) then
            times = merged_times(target%channels(place)%times, target%channels(rot)%times)
        else if (moves) then
            times = merged_times(target%channels(place)%times, none)
        else if (turns) then
            times = merged_times(target%channels(rot)%times, none)
        else
            return
        end if
        if (present(found)) found = .true.
        n = size(times)
        allocate (values(4, n))
        values = 0.0_c_float
        if (moves) then
            p0 = sample_channel(target%channels(place), 0.0_c_float)
            do k = 1, n
                d = sample_channel(target%channels(place), times(k)) - p0
                m = matmul(linear, d)
                if (.not. query) call keep_axes(m, mask)
                values(1:3, k) = m
            end do
        end if
        if (turns) then
            ! Gier aus der Drehung relativ zur Zeit 0 im Raum des Modells, ihr Anteil um die Hochachse (Swing-Twist),
            ! nicht aus einer lokalen Achse: Ein Knoten, dessen z senkrecht steht, gäbe sonst Rundungsreste als Runden.
            q0 = quat_mul(turn, sample_channel(target%channels(rot), 0.0_c_float))
            back0 = [-q0(1), -q0(2), -q0(3), q0(4)] / sum(q0 * q0)
            last = 0.0_c_float
            do k = 1, n
                q = quat_mul(quat_mul(turn, sample_channel(target%channels(rot), times(k))), back0)
                yaw = twist_y(q)
                yaw = yaw - TWO_PI * real(nint((yaw - last) / TWO_PI), c_float)
                values(4, k) = yaw
                last = yaw
            end do
        end if
        if (.not. query) then
            if (moves) then
                plain = .true.
                do axis = 1, 3
                    do c = 1, 3
                        if (linear(axis, c) /= merge(1.0_c_float, 0.0_c_float, axis == c)) plain = .false.
                    end do
                end do
                inverse = inverse3(linear)
                associate (track => target%channels(place))
                    do k = 1, size(track%times)
                        if (plain) then
                            do axis = 1, 3
                                if (iand(mask, axis_bit(axis)) /= 0) track%values(axis, k) = p0(axis)
                            end do
                        else
                            m = matmul(linear, track%values(:, k) - p0)
                            call keep_axes(m, mask)
                            track%values(:, k) = track%values(:, k) - matmul(inverse, m)
                        end if
                    end do
                end associate
            end if
            if (turns) then
                back = [-turn(1), -turn(2), -turn(3), turn(4)]
                associate (track => target%channels(rot))
                    do k = 1, size(track%times)
                        yaw = root_sample(times, values, track%times(k), 4)
                        spin = [0.0_c_float, sin(-0.5_c_float * yaw), 0.0_c_float, cos(-0.5_c_float * yaw)]
                        q = quat_mul(back, quat_mul(spin, quat_mul(turn, track%values(:, k))))
                        track%values(:, k) = q / sqrt(sum(q * q))
                    end do
                end associate
            end if
        end if
        done = 0
        if (.not. query) then
            if (moves) done = ior(done, iand(mask, ROOT_X + ROOT_Y + ROOT_Z))
            if (turns) done = ior(done, ROOT_TURN)
        end if
        target%root_node = node
        target%root_mask = done
        call move_alloc(times, target%root_times)
        call move_alloc(values, target%root_values)
    end subroutine extract_root

    pure integer function axis_bit(axis) result(bit)
        integer, intent(in) :: axis

        bit = ROOT_X
        if (axis == 2) bit = ROOT_Y
        if (axis == 3) bit = ROOT_Z
    end function axis_bit

    pure subroutine keep_axes(m, mask)
        real(c_float), intent(inout) :: m(3)
        integer, intent(in) :: mask

        integer :: axis

        do axis = 1, 3
            if (iand(mask, axis_bit(axis)) == 0) m(axis) = 0.0_c_float
        end do
    end subroutine keep_axes

    ! Tempo des Gehens in m/s: die Angabe der Zeile pace, sonst aus einer Spur, die Weg in x oder z herausnimmt
    ! (gerader Abstand zwischen erstem und letztem Schlüssel im Grundriss durch die Dauer), sonst 0 (unbekannt).
    pure function clip_pace(target, given) result(pace)
        type(clip), intent(in) :: target
        real(c_float), intent(in) :: given
        real(c_float) :: pace

        integer :: n
        real(c_float) :: dx, dz

        pace = 0.0_c_float
        if (given > 0.0_c_float) then
            pace = given
            return
        end if
        if (.not. allocated(target%root_times)) return
        if (iand(target%root_mask, ROOT_X + ROOT_Z) == 0) return
        if (target%duration <= 0.0_c_float) return
        n = size(target%root_times)
        dx = target%root_values(1, n) - target%root_values(1, 1)
        dz = target%root_values(3, n) - target%root_values(3, 1)
        pace = sqrt(dx * dx + dz * dz) / target%duration
    end function clip_pace

    ! Wert der Zeile row der Spur zur Zeit t (linear zwischen den Schlüsseln, außen gehalten).
    pure function root_sample(times, values, t, row) result(value)
        real(c_float), intent(in) :: times(:), values(:, :), t
        integer, intent(in) :: row
        real(c_float) :: value

        integer :: low, high, mid
        real(c_float) :: f

        value = 0.0_c_float
        if (size(times) == 0) return
        if (t <= times(1)) then
            value = values(row, 1)
            return
        end if
        if (t >= times(size(times))) then
            value = values(row, size(times))
            return
        end if
        low = 1
        high = size(times)
        do while (high - low > 1)
            mid = (low + high) / 2
            if (times(mid) <= t) then
                low = mid
            else
                high = mid
            end if
        end do
        f = (t - times(low)) / (times(high) - times(low))
        value = values(row, low) + f * (values(row, high) - values(row, low))
    end function root_sample

    ! Weg der Spur von t0 nach t1 (Sekunden im Ablauf): delta(1:3) im Raum des Ablaufs zur Zeit t0 (um die Gier
    ! dort zurückgedreht: so legt ihn ein Körper, der sich mit der Gier mitdreht, in seine jetzige Blickrichtung),
    ! delta(4) die Gier. In einer Schleife (looped) zählen ganze Runden mit (höchstens ROOT_ROUNDS), rückwärts (t1 < t0)
    ! ist es der umgekehrte Weg; ohne Schleife gelten beide Zeiten auf 0 bis Dauer begrenzt.
    pure subroutine root_delta(times, values, duration, t0, t1, looped, delta)
        real(c_float), intent(in) :: times(:), values(:, :), duration, t0, t1
        logical, intent(in) :: looped
        real(c_float), intent(out) :: delta(4)

        real(c_float) :: a, b, way(3), angle

        delta = 0.0_c_float
        if (size(times) == 0) return
        if (.not. looped .or. duration <= 0.0_c_float) then
            a = min(max(t0, 0.0_c_float), max(duration, 0.0_c_float))
            b = min(max(t1, 0.0_c_float), max(duration, 0.0_c_float))
            call piece(a, b, delta)
            return
        end if
        if (t1 >= t0) then
            call forward(t0, t1, delta)
        else
            call forward(t1, t0, delta)
            way = delta(1:3)
            angle = delta(4)
            delta(1:3) = -turned(way, -angle)
            delta(4) = -angle
        end if

    contains

        pure subroutine piece(from, to, out)
            real(c_float), intent(in) :: from, to
            real(c_float), intent(out) :: out(4)

            real(c_float) :: step(3)
            integer :: row

            do row = 1, 3
                step(row) = root_sample(times, values, to, row) - root_sample(times, values, from, row)
            end do
            out(1:3) = turned(step, -root_sample(times, values, from, 4))
            out(4) = root_sample(times, values, to, 4) - root_sample(times, values, from, 4)
        end subroutine piece

        pure subroutine forward(from, to, out)
            real(c_float), intent(in) :: from, to
            real(c_float), intent(out) :: out(4)

            real(c_float) :: here, left, finish, part(4), acc
            integer :: rounds, passes

            out = 0.0_c_float
            acc = 0.0_c_float
            here = modulo(from, duration)
            if (.not. here < duration) here = 0.0_c_float
            left = to - from
            rounds = 0
            passes = 0
            ! Höchstens zwei Stücke je Runde; rundet here + left auf here (ein Rest unter der Auflösung der Zeit), ist
            ! der Weg zu Ende. So kehrt jeder Aufruf zurück, auch mit winzigen Zeiten.
            do while (left > 0.0_c_float .and. rounds <= ROOT_ROUNDS .and. passes <= 2 * ROOT_ROUNDS + 2)
                passes = passes + 1
                finish = min(duration, here + left)
                if (.not. finish > here) then
                    if (here < duration) exit
                end if
                call piece(here, finish, part)
                out(1:3) = out(1:3) + turned(part(1:3), acc)
                acc = acc + part(4)
                left = left - (finish - here)
                here = finish
                if (here >= duration) then
                    here = 0.0_c_float
                    rounds = rounds + 1
                end if
            end do
            out(4) = acc
        end subroutine forward
    end subroutine root_delta

    ! Ein Weg (x, y, z) um die Hochachse um angle gedreht (rechtshändig: +z dreht nach +x).
    pure function turned(way, angle) result(out)
        real(c_float), intent(in) :: way(3), angle
        real(c_float) :: out(3)

        out(1) = way(1) * cos(angle) + way(3) * sin(angle)
        out(2) = way(2)
        out(3) = -way(1) * sin(angle) + way(3) * cos(angle)
    end function turned

end module clip_edits
