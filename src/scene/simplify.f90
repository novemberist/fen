! Detailstufen aus dem Netz: vereinfacht ein Dreiecksnetz durch Kantenkollaps auf einen Endpunkt (Garland und Heckbert
! 1997, in der Form von meshoptimizer). Ohne Grafik und ohne Wissen über Modelle: hinein gehen Orte, Attribute und
! Indizes je Teil, heraus je Stufe neue Indizes je Teil und der Fehler der Stufe. Eckpunkte entstehen keine und
! ändern sich nicht; eine Stufe ist nur eine andere Auswahl von Dreiecken über denselben Eckpunkten.
!
! Ablauf (prepare): Eckpunkte am selben Ort bilden eine Gruppe (Ring über twin, der erste ist group); stimmen zwei
! davon auch in allen Attributen und im Teil überein, gelten sie als einer (same). Aus den Dreiecken um jeden
! Eckpunkt ergibt sich seine Art:
!   innen       ein Eckpunkt am Ort, ein geschlossener Fächer: kollabiert frei, auf jeden Nachbarn
!   Rand        ein Eckpunkt am Ort, ein offener Fächer: nur entlang seiner offenen Kanten
!   Naht        zwei Eckpunkte am Ort, deren offene Kanten aufeinanderliegen: nur entlang der Naht und nur beide
!               zugleich, jeder auf seiner Seite
!   Teilgrenze  Eckpunkte verschiedener Teile am selben Ort: gar nicht
!   verwickelt  alles andere (drei und mehr am Ort, Kanten mit drei Dreiecken, zwei Fächer an einem Punkt): gar nicht
!   fest        vom Aufrufer festgehalten, aus einem Teil, der fein bleibt, oder mit unbrauchbarem Ort: gar nicht
! Die Art bleibt über den ganzen Lauf, wie sie am Anfang war; welche Kante offen ist, wird jedes Mal neu gezählt.
!
! Kosten eines Kollapses von u auf v: die Fehlerquadrik des Orts von u, ausgewertet am Ort von v und geteilt durch ihr
! Gewicht: der mit der Fläche gewichtete mittlere Abstand im Quadrat zwischen v und allen Ebenen, die sich bei u
! angesammelt haben (elf Zahlen in 64 Bit, die elfte ist das Gewicht, ohne das die Wurzel keine Länge wäre). Danach
! gehen die Ebenen von u an v über. Die Quadrik von v zählt bei den Kosten nicht mit (wie bei meshoptimizer): Im
! gemeinsamen Mittel verdünnte ein Ort, der schon viel aufgenommen hat, jeden weiteren Fehler, und der gemeldete
! Fehler lag an der Kugel bei der Hälfte der wahren Abweichung statt bei 70 %. Offene Kanten tragen eine Ebene
! senkrecht zur Fläche bei, damit Ränder und Nähte ihre Form behalten. Die Wurzel der größten solchen Kosten eines
! ausgeführten Kollapses ist der Fehler der Stufe, in Einheiten des Modells. Für die Reihenfolge kommen Zuschläge
! dazu, die nicht in den Fehler eingehen, weil sie keine Abstände sind:
!   Normale     (1 - Skalarprodukt der Normalen von u und v) mal Kantenlänge im Quadrat. Verschiebt man einen
!               Eckpunkt um d, drehen sich die Flächen um ihn um etwa d durch die Kantenlänge; der Zuschlag ist dann
!               d² / 2, wiegt also wie ein Abstand von derselben Wirkung auf das Licht.
!   Gelenke     (halbe Summe der Unterschiede der Gewichte)² mal Kantenlänge im Quadrat: Biegt sich das Gerüst um
!               ein Bogenmaß, weicht ein Eckpunkt, der mit fremden Gewichten mitgeht, um etwa diesen Anteil der
!               Kantenlänge ab. Haben u und v nicht dieselben Gelenke, zählt es vierfach (JOINT_STEP).
! Verformungen gehen dagegen in den Fehler selbst ein: Je Verformung gibt es einen zweiten Satz Quadriken aus den
! Orten bei vollem Gewicht (verformte Flächen und Kanten), und die Kosten sind die größten über die Ruhelage und alle
! Verformungen, jede am verformten Ort von v ausgewertet. Ein Kollaps ist damit genau dann frei, wenn er in jedem
! dieser Zustände nichts ändert. Der bloße Unterschied der Verschiebungen von u und v, die naheliegende billigere
! Formel, reicht nicht: Zwei unverschobene Eckpunkte am Fuß einer Beule haben keinen, und doch verbreitert ihr
! Kollaps die Beule. Nicht erfasst sind Zustände zwischen den Verformungen und mehrere zugleich, und das Umklappen
! wird nur in der Ruhelage geprüft.
!
! Ein Kollaps gilt nur, wenn kein Dreieck umklappt (sich um mehr als gut 75 Grad dreht) oder zum Splitter wird und
! wenn er das Netz nicht verklebt (u und v haben genau die Nachbarn gemeinsam, die den Dreiecken an ihrer Kante
! gegenüberliegen; kein Dreieck entsteht doppelt). Im Haufen steht je Eckpunkt nur sein billigster Kollaps (mit allen
! Kanten war der Haufen sechsmal so groß, und neun von zehn Einträgen waren veraltet, wenn sie oben ankamen: 5,3 s je
! Million Dreiecke). Er ordnet nach Kosten, bei Gleichstand nach den Nummern von u und v (das ist die Ordnung der
! Kanten nach ihrem Schlüssel und gilt auch für Kanten, die erst entstehen). Jeder Eckpunkt hat eine Fassung, die
! steigt, wenn sich seine Ebenen oder seine Umgebung ändern; einen Eintrag mit alter Fassung überspringt der Haufen.
! Wird ein Kollaps abgelehnt, bietet der Eckpunkt seinen nächstbilligen an. Nach einem Kollaps auf v sieht v alle
! seine Nachbarn neu an; ein Nachbar von v prüft nur, ob der Kollaps auf v billiger ist als sein Angebot (reconsider).
! Als Netz darunter: Ist der Haufen leer, das Ziel nicht erreicht und gab es seit dem Füllen sowohl Kollapse als auch
! Ablehnungen, wird er neu gefüllt.
!
! Alles läuft in einem Thread in fester Reihenfolge: Zweimal gerechnet ergibt bitgleich dasselbe.
module simplify
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    implicit none
    private

    public :: simplify_mesh, simplify_level, simplify_report, simplify_once, simplify_chain

    integer, parameter, public :: KIND_INNER = 1, KIND_BORDER = 2, KIND_SEAM = 3, KIND_PART_EDGE = 4, KIND_TANGLED = 5, &
                                  KIND_FIXED = 6, KIND_COUNT = 6

    ! Die Kette: höchstens so viele Stufen, jede mit einem Viertel der Dreiecke der vorigen als Ziel. Eine Stufe
    ! entfällt, wenn die vorige Fassung weniger als SMALLEST_MODEL Dreiecke hat oder sie weniger als LEAST_SAVING
    ! spart; kein Kollaps darf mehr Fehler bringen als ERROR_SHARE des Radius der Hüllkugel.
    integer, parameter, public :: DETAIL_LEVELS = 3
    integer, parameter, public :: SMALLEST_MODEL = 64
    real(real64), parameter, public :: LEAST_SAVING = 0.3_real64
    real(real64), parameter, public :: ERROR_SHARE = 0.05_real64

    ! Gewicht der Ebenen an offenen Kanten gegenüber der Fläche: am freien Rand und an Nähten.
    real(real64), parameter :: BORDER_WEIGHT = 10.0_real64, SEAM_WEIGHT = 1.0_real64
    real(real64), parameter :: NORMAL_WEIGHT = 1.0_real64, SKIN_WEIGHT = 1.0_real64, JOINT_STEP = 4.0_real64
    ! Umklappen: Die Normale eines Dreiecks darf sich um höchstens gut 75 Grad drehen (Kosinus). Mit der bloßen
    ! Bedingung „Skalarprodukt über 0“ entstanden auf der Kugel Dreiecke aus drei Punkten eines Bogens, die fast
    ! senkrecht zur Fläche standen.
    real(real64), parameter :: TURN_LIMIT = 0.25_real64
    ! Splitter: doppelte Fläche durch die Summe der Kantenquadrate (gleichseitig 0,29; 1 zu 500 etwa 0,001).
    real(real64), parameter :: SLIVER = 1.0e-3_real64
    integer, parameter :: QUADRIC = 11

    ! Was vereinfacht werden soll. attributes hält je Eckpunkt alles, was zwei Eckpunkte am selben Ort unterscheiden
    ! kann (Normale, Texturkoordinaten, Farbe, Gelenke, Verformungen); wo darin steht, was in die Kosten eingeht,
    ! sagen die Zeilennummern (0: gibt es nicht).
    type :: simplify_mesh
        real(c_float), allocatable :: positions(:, :)       ! (3, Eckpunkte)
        real(c_float), allocatable :: attributes(:, :)      ! (beliebig viele, Eckpunkte); darf fehlen
        integer :: normal_row = 0                           ! ab hier drei Zahlen: die Normale
        integer :: joint_row = 0                            ! ab hier vier Gelenknummern, dann vier Gewichte
        integer :: morph_row = 0                            ! ab hier je Verformung sechs Zahlen, die ersten drei der Ort
        integer :: morph_count = 0
        integer(c_int32_t), allocatable :: indices(:)       ! ab 0 gezählt
        integer, allocatable :: part_first(:)               ! je Teil: erster Index (ab 0) und Zahl der Indizes
        integer, allocatable :: part_count(:)
        ! Freiwillig je Teil: der Raum, in dem seine Orte gelten (Teile an verschiedenen Knoten berühren sich nie),
        ! wie oft seine Dreiecke gezeichnet werden (doppelseitig: 2; nur für das Zählen) und ob er fein bleibt.
        integer, allocatable :: part_space(:)
        integer, allocatable :: part_sides(:)
        logical, allocatable :: part_kept(:)
        logical, allocatable :: fixed(:)                    ! freiwillig je Eckpunkt: bleibt, wo er ist
    end type simplify_mesh

    type :: simplify_level
        integer(c_int32_t), allocatable :: indices(:)       ! alle Teile hintereinander, ab 0 gezählt
        integer, allocatable :: part_first(:)               ! je Teil: erster Index in indices (ab 0) und Zahl
        integer, allocatable :: part_count(:)
        integer :: triangles = 0                            ! gezeichnete Dreiecke (doppelseitige Teile doppelt)
        real(real64) :: error = 0.0_real64                  ! in Einheiten des Modells
    end type simplify_level

    ! Zahlen zum Lauf, für Prüfungen und Messungen.
    type :: simplify_report
        logical :: valid = .false.                          ! falsch: Die Eingabe passte nicht zusammen, nichts gerechnet
        integer :: kinds(KIND_COUNT) = 0                    ! Eckpunkte je Art (zusammenfallende einmal)
        integer :: triangles = 0                            ! gezeichnete Dreiecke der feinen Fassung
        integer :: collapses = 0
        integer :: crossed = 0                              ! davon zwischen Eckpunkten mit verschiedenen Gelenken
        integer :: refills = 0                              ! so oft wurde der Haufen neu gefüllt
        real(real64) :: radius = 0.0_real64                 ! der Hüllkugel
        ! Je Eckpunkt (ab 1) der Eckpunkt (ab 1), der am Ende an seiner Stelle steht; er selbst, wenn er blieb.
        integer, allocatable :: follows(:)
    end type simplify_report

    ! Ein Eintrag im Haufen: der Kollaps von from auf to mit seinen Kosten; version ist die Fassung von from, als er
    ! hineinkam. Alles beisammen, damit ein Vergleich nur eine Stelle im Speicher anfasst.
    type :: bid
        real(real64) :: cost = 0.0_real64
        integer :: from = 0, to = 0, version = 0
    end type bid

    type :: work
        integer :: n = 0, t = 0, parts = 0
        real(real64), allocatable :: place(:, :)            ! (3, n), um die Mitte des Netzes verschoben
        integer, allocatable :: same(:), group(:), twin(:)
        integer, allocatable :: part_of(:)                  ! Teil des Eckpunkts; 0: kein Dreieck benutzt ihn
        integer(int8), allocatable :: kind(:)
        real(real64), allocatable :: quadric(:, :)          ! (11, n), je Gruppe an ihrem ersten Eckpunkt
        ! Dasselbe je Verformung, aus den Orten bei vollem Gewicht: (11, Verformungen, n).
        real(real64), allocatable :: morphed(:, :, :)
        integer, allocatable :: corner(:, :)                ! (3, t), Eckpunkte ab 1
        integer, allocatable :: tri_part(:)
        logical, allocatable :: alive(:)
        integer, allocatable :: sides(:)                    ! je Teil
        ! Dreiecke je Eckpunkt als Kette über die Nummern der Ecken (3 * (Dreieck - 1) + Stelle).
        integer, allocatable :: head(:), next(:)
        integer, allocatable :: version(:), follows(:)
        ! Haufen
        type(bid), allocatable :: heap(:)
        integer :: heap_size = 0
        logical :: sifting = .true., filled = .false., moved = .false., refused = .false.
        ! Zwischenspeicher: Fächer zweier Eckpunkte, Nachbarn eines Eckpunkts, Marken mit laufender Nummer.
        integer, allocatable :: list_a(:), list_b(:), ring(:), near(:), near_shared(:), stamp(:), tally(:), mark(:), seen(:)
        ! Je Eckpunkt sein Angebot im Haufen (Ziel, 0: keines; Kosten) und ob ihm seit dem letzten vollen Durchgang
        ! etwas abgelehnt wurde.
        integer, allocatable :: best_to(:)
        real(real64), allocatable :: best_cost(:)
        logical, allocatable :: retry(:)
        integer :: now = 0
        integer :: living = 0                               ! gezeichnete Dreiecke
        real(real64) :: worst = 0.0_real64                  ! größter Fehler im Quadrat bisher
        real(real64) :: limit = huge(1.0_real64)            ! größter erlaubter Fehler im Quadrat
        real(real64) :: radius = 0.0_real64
        integer :: collapses = 0, crossed = 0, refills = 0
    end type work

contains

    ! Eine Stufe mit höchstens goal gezeichneten Dreiecken, soweit die Regeln es zulassen; kein Kollapse mit mehr
    ! Fehler als max_error (negativ: ohne Grenze).
    subroutine simplify_once(mesh, goal, max_error, level, report)
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: goal
        real(real64), intent(in) :: max_error
        type(simplify_level), intent(out) :: level
        type(simplify_report), intent(out) :: report

        type(work) :: s
        logical :: ok, exhausted

        call prepare(s, mesh, ok)
        if (.not. ok) then
            allocate (level%indices(0), level%part_first(0), level%part_count(0))
            return
        end if
        call note(s, report)
        if (max_error >= 0.0_real64) s%limit = max_error**2
        call reduce(s, mesh, goal, exhausted)
        call emit(s, level)
        call close_report(s, report)
    end subroutine simplify_once

    ! Die Kette der Stufen für ein Netz: levels hat so viele Einträge, wie Stufen entstanden sind (0 bis 3).
    subroutine simplify_chain(mesh, levels, report)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_level), allocatable, intent(out) :: levels(:)
        type(simplify_report), intent(out) :: report

        type(work) :: s
        type(simplify_level) :: made(DETAIL_LEVELS)
        logical :: ok, exhausted
        integer :: count, previous

        count = 0
        call prepare(s, mesh, ok)
        if (ok) then
            call note(s, report)
            s%limit = (ERROR_SHARE * s%radius)**2
            previous = s%living
            do while (count < DETAIL_LEVELS)
                if (previous < SMALLEST_MODEL) exit
                call reduce(s, mesh, previous / 4, exhausted)
                if (real(s%living, real64) > (1.0_real64 - LEAST_SAVING) * real(previous, real64)) exit
                count = count + 1
                call emit(s, made(count))
                previous = s%living
                if (exhausted) exit
            end do
            call close_report(s, report)
        end if
        allocate (levels(count))
        if (count > 0) levels = made(:count)
    end subroutine simplify_chain

    subroutine note(s, report)
        type(work), intent(in) :: s
        type(simplify_report), intent(inout) :: report

        integer :: v

        report%valid = .true.
        report%triangles = s%living
        report%radius = s%radius
        do v = 1, s%n
            if (s%part_of(v) == 0) cycle
            if (s%same(v) /= v) cycle
            report%kinds(s%kind(v)) = report%kinds(s%kind(v)) + 1
        end do
    end subroutine note

    subroutine close_report(s, report)
        type(work), intent(in) :: s
        type(simplify_report), intent(inout) :: report

        integer :: v, r

        report%collapses = s%collapses
        report%crossed = s%crossed
        report%refills = s%refills
        allocate (report%follows(s%n))
        do v = 1, s%n
            r = s%same(v)
            do while (s%follows(r) /= r)
                r = s%follows(r)
            end do
            report%follows(v) = r
        end do
    end subroutine close_report

    ! Schreibt den Stand als Stufe: die lebenden Dreiecke je Teil in ihrer ursprünglichen Reihenfolge.
    subroutine emit(s, level)
        type(work), intent(in) :: s
        type(simplify_level), intent(out) :: level

        integer :: t, at, p

        allocate (level%part_first(s%parts), level%part_count(s%parts))
        level%part_count = 0
        allocate (level%indices(3 * count(s%alive(:s%t))))
        at = 0
        do t = 1, s%t
            if (.not. s%alive(t)) cycle
            p = s%tri_part(t)
            level%part_count(p) = level%part_count(p) + 3
            level%indices(at + 1:at + 3) = int(s%corner(:, t) - 1, c_int32_t)
            at = at + 3
        end do
        at = 0
        do p = 1, s%parts
            level%part_first(p) = at
            at = at + level%part_count(p)
        end do
        level%triangles = s%living
        level%error = sqrt(s%worst)
    end subroutine emit

    ! ---------------------------------------------------------------------------------------------------------
    ! Vorbereitung
    ! ---------------------------------------------------------------------------------------------------------

    subroutine prepare(s, mesh, ok)
        type(work), intent(out) :: s
        type(simplify_mesh), intent(in) :: mesh
        logical, intent(out) :: ok

        logical, allocatable :: finite(:), pinned(:), shared(:)
        integer(int8), allocatable :: shape(:)
        integer, allocatable :: out_to(:), in_from(:), tally_in(:), successor(:), space(:)
        real(real64) :: low(3), high(3), center(3)
        integer :: v, t, p, k, i, index_total, room

        ok = .false.
        if (.not. suits(mesh)) return
        s%n = size(mesh%positions, 2)
        s%parts = size(mesh%part_first)
        index_total = sum(mesh%part_count)
        s%t = index_total / 3
        room = max(s%t, 1)

        allocate (s%corner(3, room), s%tri_part(room), s%alive(room), s%sides(s%parts), space(s%parts))
        allocate (s%part_of(s%n), s%same(s%n), s%group(s%n), s%twin(s%n), s%kind(s%n), s%head(s%n), s%version(s%n), &
                  s%follows(s%n), s%place(3, s%n), s%quadric(QUADRIC, s%n), s%next(3 * room))
        allocate (s%best_to(s%n), s%best_cost(s%n), s%retry(s%n), s%near_shared(2 * room))
        s%best_to = 0
        s%best_cost = 0.0_real64
        s%retry = .false.
        allocate (s%list_a(room), s%list_b(room), s%ring(2 * room), s%near(2 * room))
        allocate (s%stamp(s%n), s%tally(s%n), s%mark(s%n), s%seen(s%n))
        allocate (finite(s%n), pinned(s%n), shared(s%n), shape(s%n), out_to(s%n), in_from(s%n), tally_in(s%n), successor(s%n))
        s%sides = 1
        if (allocated(mesh%part_sides)) s%sides = max(mesh%part_sides, 1)
        space = 0
        if (allocated(mesh%part_space)) space = mesh%part_space
        s%alive = .false.
        s%part_of = 0
        s%kind = 0_int8
        s%head = 0
        s%version = 0
        s%stamp = 0
        s%mark = 0
        s%seen = 0
        s%quadric = 0.0_real64
        allocate (s%morphed(QUADRIC, mesh%morph_count, s%n))
        s%morphed = 0.0_real64
        pinned = .false.
        if (allocated(mesh%fixed)) pinned = mesh%fixed
        shared = .false.

        ! Dreiecke in der Reihenfolge der Teile; jeder Eckpunkt gehört dem ersten Teil, der ihn benutzt. Benutzt ihn
        ! ein zweiter, bleibt er fest.
        t = 0
        do p = 1, s%parts
            do i = mesh%part_first(p), mesh%part_first(p) + mesh%part_count(p) - 3, 3
                t = t + 1
                s%tri_part(t) = p
                do k = 1, 3
                    v = int(mesh%indices(i + k)) + 1
                    s%corner(k, t) = v
                    if (s%part_of(v) == 0) s%part_of(v) = p
                    if (s%part_of(v) /= p) shared(v) = .true.
                end do
            end do
        end do
        if (allocated(mesh%part_kept)) then
            do v = 1, s%n
                if (s%part_of(v) == 0) cycle
                if (mesh%part_kept(s%part_of(v))) pinned(v) = .true.
            end do
        end if

        ! Orte in 64 Bit um die Mitte des Netzes; unbrauchbare Orte (unendlich, keine Zahl) bleiben fest und außen vor.
        low = huge(1.0_real64)
        high = -huge(1.0_real64)
        do v = 1, s%n
            finite(v) = all(mesh%positions(:, v) == mesh%positions(:, v)) .and. &
                        all(abs(mesh%positions(:, v)) <= huge(1.0_c_float))
            if (.not. finite(v)) pinned(v) = .true.
            if (s%part_of(v) == 0 .or. .not. finite(v)) cycle
            low = min(low, real(mesh%positions(:, v), real64))
            high = max(high, real(mesh%positions(:, v), real64))
        end do
        center = 0.0_real64
        if (all(low <= high)) center = 0.5_real64 * low + 0.5_real64 * high
        s%radius = 0.0_real64
        do v = 1, s%n
            if (finite(v)) then
                s%place(:, v) = real(mesh%positions(:, v), real64) - center
                if (s%part_of(v) /= 0) s%radius = max(s%radius, sum(s%place(:, v)**2))
            else
                s%place(:, v) = 0.0_real64
            end if
        end do
        s%radius = sqrt(s%radius)

        call gather(s, mesh, finite, shared, space)
        do v = 1, s%n
            if (shared(v)) pinned(v) = .true.
            if (pinned(v)) pinned(s%same(v)) = .true.
            s%follows(v) = v
        end do

        ! Zusammenfallende Eckpunkte gelten als einer. Dreiecke ohne Fläche über die Nummern entfallen gleich.
        s%living = 0
        do t = 1, s%t
            s%corner(:, t) = s%same(s%corner(:, t))
            s%alive(t) = s%corner(1, t) /= s%corner(2, t) .and. s%corner(2, t) /= s%corner(3, t) &
                         .and. s%corner(1, t) /= s%corner(3, t)
            if (.not. s%alive(t)) cycle
            s%living = s%living + s%sides(s%tri_part(t))
            do k = 1, 3
                v = s%corner(k, t)
                s%next(3 * (t - 1) + k) = s%head(v)
                s%head(v) = 3 * (t - 1) + k
            end do
        end do

        ! Gestalt des Fächers je Eckpunkt, daraus die Art je Gruppe.
        shape = 2_int8
        out_to = 0
        in_from = 0
        do v = 1, s%n
            if (s%part_of(v) == 0) cycle
            if (s%same(v) /= v) cycle
            call survey(s, mesh, v, tally_in, successor, shape(v), out_to(v), in_from(v), .false.)
        end do
        do v = 1, s%n
            if (s%part_of(v) == 0) cycle
            if (s%same(v) /= v) cycle
            if (s%group(v) == v) call classify(s, v, shape, out_to, in_from, pinned)
        end do

        ! Quadriken: jede Fläche an ihren drei Orten, jede offene Kante an ihren beiden.
        do t = 1, s%t
            if (s%alive(t)) call add_face(s, mesh, t)
        end do
        do v = 1, s%n
            if (s%part_of(v) == 0) cycle
            if (s%same(v) /= v) cycle
            if (shape(v) /= 0_int8) call survey(s, mesh, v, tally_in, successor, shape(v), out_to(v), in_from(v), .true.)
        end do

        room = max(2 * s%n, 16)
        allocate (s%heap(room))
        ok = .true.
    end subroutine prepare

    ! Ob die Eingabe in sich stimmt: Maße der Felder, Teile innerhalb der Indizes und ohne Überschneidung, Indizes
    ! innerhalb der Eckpunkte.
    function suits(mesh) result(fine)
        type(simplify_mesh), intent(in) :: mesh
        logical :: fine

        logical, allocatable :: claimed(:)
        integer :: n, parts, p, rows, first, length, i

        fine = .false.
        if (.not. allocated(mesh%positions) .or. .not. allocated(mesh%indices)) return
        if (.not. allocated(mesh%part_first) .or. .not. allocated(mesh%part_count)) return
        if (size(mesh%positions, 1) /= 3) return
        n = size(mesh%positions, 2)
        parts = size(mesh%part_first)
        if (size(mesh%part_count) /= parts) return
        rows = 0
        if (allocated(mesh%attributes)) then
            if (size(mesh%attributes, 2) /= n) return
            rows = size(mesh%attributes, 1)
        end if
        if (mesh%normal_row < 0 .or. mesh%joint_row < 0 .or. mesh%morph_row < 0 .or. mesh%morph_count < 0) return
        if (mesh%normal_row > 0 .and. mesh%normal_row + 2 > rows) return
        if (mesh%joint_row > 0 .and. mesh%joint_row + 7 > rows) return
        if (mesh%morph_count > 0) then
            if (mesh%morph_row < 1) return
            if (mesh%morph_count > (rows - mesh%morph_row + 1) / 6) return
        end if
        if (allocated(mesh%part_space)) then
            if (size(mesh%part_space) /= parts) return
        end if
        if (allocated(mesh%part_sides)) then
            if (size(mesh%part_sides) /= parts) return
        end if
        if (allocated(mesh%part_kept)) then
            if (size(mesh%part_kept) /= parts) return
        end if
        if (allocated(mesh%fixed)) then
            if (size(mesh%fixed) /= n) return
        end if

        allocate (claimed(size(mesh%indices)))
        claimed = .false.
        do p = 1, parts
            first = mesh%part_first(p)
            length = mesh%part_count(p)
            if (first < 0 .or. length < 0) return
            if (modulo(length, 3) /= 0) return
            if (length > size(mesh%indices)) return
            if (first > size(mesh%indices) - length) return
            do i = first + 1, first + length
                if (claimed(i)) return
                claimed(i) = .true.
                if (mesh%indices(i) < 0) return
                if (mesh%indices(i) >= n) return
            end do
        end do
        fine = .true.
    end function suits

    ! Gruppen nach Ort (und Raum des Teils) über eine Hash-Tabelle; innerhalb einer Gruppe fällt zusammen, was auch
    ! in Teil und Attributen gleich ist.
    subroutine gather(s, mesh, finite, shared, space)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        logical, intent(in) :: finite(:), shared(:)
        integer, intent(in) :: space(:)

        integer, allocatable :: table(:)
        integer :: capacity, slot, v, g, found, m

        capacity = 16
        do while (capacity < 2 * s%n)
            capacity = 2 * capacity
        end do
        allocate (table(0:capacity - 1))
        table = 0
        do v = 1, s%n
            s%same(v) = v
            s%group(v) = v
            s%twin(v) = v
            if (s%part_of(v) == 0 .or. .not. finite(v)) cycle
            slot = hashed(mesh%positions(:, v), space(s%part_of(v)), capacity)
            found = 0
            do
                g = table(slot)
                if (g == 0) exit
                if (all(mesh%positions(:, g) == mesh%positions(:, v))) then
                    if (space(s%part_of(g)) == space(s%part_of(v))) then
                        found = g
                        exit
                    end if
                end if
                slot = iand(slot + 1, capacity - 1)
            end do
            if (found == 0) then
                table(slot) = v
                cycle
            end if
            s%group(v) = found
            ! Was mehrere Teile benutzen, fällt mit nichts zusammen: Jeder Teil behält die Eckpunkte, die er hatte.
            m = found
            do while (.not. shared(v))
                if (s%part_of(m) == s%part_of(v) .and. .not. shared(m)) then
                    if (alike(mesh, m, v)) then
                        s%same(v) = m
                        exit
                    end if
                end if
                m = s%twin(m)
                if (m == found) exit
            end do
            if (s%same(v) == v) then
                s%twin(v) = s%twin(found)
                s%twin(found) = v
            end if
        end do
    end subroutine gather

    pure function alike(mesh, a, b) result(equal)
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: a, b
        logical :: equal

        equal = .true.
        if (allocated(mesh%attributes)) equal = all(mesh%attributes(:, a) == mesh%attributes(:, b))
    end function alike

    ! Platz in der Tabelle aus den Bits des Orts; nur Rechnungen, die in 64 Bit nicht überlaufen.
    pure function hashed(position, space, capacity) result(slot)
        real(c_float), intent(in) :: position(3)
        integer, intent(in) :: space, capacity
        integer :: slot

        integer(int64), parameter :: MASK = 1099511627775_int64, FACTOR = 1000003_int64
        integer(int64) :: h
        real(c_float) :: x
        integer :: k

        h = iand(int(space, int64), MASK)
        do k = 1, 3
            x = position(k)
            if (x == 0.0_c_float) x = 0.0_c_float           ! -0 und +0 sind derselbe Ort
            h = iand(h * FACTOR, MASK)
            h = ieor(h, iand(int(transfer(x, 0_c_int32_t), int64), 4294967295_int64))
        end do
        h = iand(h * FACTOR, MASK)
        h = ieor(h, shiftr(h, 20))
        slot = int(iand(h, int(capacity - 1, int64)))
    end function hashed

    ! Sieht sich den Fächer von u an: Je Nachbar, wie oft die Kante von u zu ihm und von ihm zu u vorkommt. Daraus
    ! die Gestalt (0: ein geschlossener Fächer, 1: ein offener, 2: verwickelt) und die beiden offenen Kanten. Mit
    ! edges werden stattdessen die Ebenen der offenen Kanten, die bei u beginnen, in die Quadriken eingetragen.
    subroutine survey(s, mesh, u, tally_in, successor, shape, out_to, in_from, edges)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: u
        integer, intent(inout) :: tally_in(:), successor(:)
        integer(int8), intent(inout) :: shape
        integer, intent(inout) :: out_to, in_from
        logical, intent(in) :: edges

        integer :: count, ring_count, i, t, k, b, c, x, opens_out, opens_in, tick, start, steps
        logical :: tangled

        call fan(s, u, s%list_a, count)
        s%now = s%now + 1
        tick = s%now
        ring_count = 0
        do i = 1, count
            t = (s%list_a(i) + 2) / 3
            k = s%list_a(i) - 3 * (t - 1)
            b = s%corner(modulo(k, 3) + 1, t)
            c = s%corner(modulo(k + 1, 3) + 1, t)
            call meet(b)
            call meet(c)
            s%tally(b) = s%tally(b) + 1
            tally_in(c) = tally_in(c) + 1
            successor(b) = c
        end do

        if (edges) then
            do i = 1, ring_count
                x = s%ring(i)
                if (s%tally(x) == 1 .and. tally_in(x) == 0) call add_edge(s, mesh, u, x, successor(x))
            end do
            return
        end if

        tangled = count == 0
        opens_out = 0
        opens_in = 0
        out_to = 0
        in_from = 0
        do i = 1, ring_count
            x = s%ring(i)
            if (s%tally(x) == 1 .and. tally_in(x) == 1) cycle
            if (s%tally(x) == 1 .and. tally_in(x) == 0) then
                opens_out = opens_out + 1
                out_to = x
            else if (s%tally(x) == 0 .and. tally_in(x) == 1) then
                opens_in = opens_in + 1
                in_from = x
            else
                tangled = .true.
            end if
        end do
        if (.not. tangled) tangled = .not. ((opens_out == 0 .and. opens_in == 0) .or. (opens_out == 1 .and. opens_in == 1))
        if (.not. tangled) then
            ! Ein einziger Fächer: Von einem Nachbarn aus führt der Weg von Dreieck zu Dreieck durch alle.
            start = s%ring(1)
            if (opens_out == 1) start = out_to
            x = start
            steps = 0
            do while (steps < count)
                x = successor(x)
                steps = steps + 1
                if (x == 0 .or. x == start) exit
            end do
            if (steps /= count) tangled = .true.
            if (opens_out == 0 .and. x /= start) tangled = .true.
            if (opens_out == 1 .and. x /= in_from) tangled = .true.
        end if
        shape = 2_int8
        if (.not. tangled) shape = int(opens_out, int8)
        if (shape /= 1_int8) then
            out_to = 0
            in_from = 0
        end if

    contains

        subroutine meet(x)
            integer, intent(in) :: x

            if (s%stamp(x) == tick) return
            s%stamp(x) = tick
            s%tally(x) = 0
            tally_in(x) = 0
            successor(x) = 0
            ring_count = ring_count + 1
            s%ring(ring_count) = x
        end subroutine meet

    end subroutine survey

    ! Die Art aller Eckpunkte der Gruppe, deren erster first ist.
    subroutine classify(s, first, shape, out_to, in_from, pinned)
        type(work), intent(inout) :: s
        integer, intent(in) :: first
        integer(int8), intent(in) :: shape(:)
        integer, intent(in) :: out_to(:), in_from(:)
        logical, intent(in) :: pinned(:)

        integer :: m, members, other
        logical :: spans, held, tangled
        integer(int8) :: verdict

        members = 0
        spans = .false.
        held = .false.
        tangled = .false.
        m = first
        do
            members = members + 1
            if (s%part_of(m) /= s%part_of(first)) spans = .true.
            if (pinned(m)) held = .true.
            if (shape(m) == 2_int8) tangled = .true.
            m = s%twin(m)
            if (m == first) exit
        end do

        verdict = int(KIND_TANGLED, int8)
        if (spans) then
            verdict = int(KIND_PART_EDGE, int8)
        else if (held) then
            verdict = int(KIND_FIXED, int8)
        else if (.not. tangled .and. members == 1) then
            verdict = int(merge(KIND_INNER, KIND_BORDER, shape(first) == 0_int8), int8)
        else if (.not. tangled .and. members == 2) then
            other = s%twin(first)
            if (shape(first) == 1_int8 .and. shape(other) == 1_int8) then
                if (s%group(out_to(first)) == s%group(in_from(other)) .and. &
                    s%group(in_from(first)) == s%group(out_to(other))) verdict = int(KIND_SEAM, int8)
            end if
        end if
        m = first
        do
            s%kind(m) = verdict
            if (pinned(m)) s%kind(m) = int(KIND_FIXED, int8)
            m = s%twin(m)
            if (m == first) exit
        end do
    end subroutine classify

    ! Die Ebene eines Dreiecks, gewichtet mit seiner Fläche, an seinen drei Orten; dazu je Verformung die Ebene des
    ! verformten Dreiecks.
    subroutine add_face(s, mesh, t)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: t

        real(real64) :: normal(3), distance, weight
        integer :: k, m, a, b, c
        logical :: sound

        a = s%corner(1, t)
        b = s%corner(2, t)
        c = s%corner(3, t)
        call face_plane(s%place(:, a), s%place(:, b), s%place(:, c), normal, distance, weight, sound)
        if (sound) then
            do k = 1, 3
                call add_plane(s%quadric(:, s%group(s%corner(k, t))), normal, distance, weight)
            end do
        end if
        do m = 1, mesh%morph_count
            call face_plane(moved(s, mesh, a, m), moved(s, mesh, b, m), moved(s, mesh, c, m), normal, distance, weight, sound)
            if (.not. sound) cycle
            do k = 1, 3
                call add_plane(s%morphed(:, m, s%group(s%corner(k, t))), normal, distance, weight)
            end do
        end do
    end subroutine add_face

    ! Der Ort von v bei vollem Gewicht der Verformung m.
    pure function moved(s, mesh, v, m) result(p)
        type(work), intent(in) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: v, m
        real(real64) :: p(3)

        integer :: row

        row = mesh%morph_row + 6 * (m - 1)
        p = s%place(:, v) + real(mesh%attributes(row:row + 2, v), real64)
    end function moved

    pure subroutine face_plane(a, b, c, normal, distance, weight, sound)
        real(real64), intent(in) :: a(3), b(3), c(3)
        real(real64), intent(out) :: normal(3), distance, weight
        logical, intent(out) :: sound

        real(real64) :: length

        normal = cross(b - a, c - a)
        length = sqrt(sum(normal**2))
        sound = length > 0.0_real64 .and. length <= huge(1.0_real64)
        distance = 0.0_real64
        weight = 0.0_real64
        if (.not. sound) return
        normal = normal / length
        distance = -dot_product(normal, a)
        weight = 0.5_real64 * length
    end subroutine face_plane

    ! Die Ebene durch die offene Kante von a nach b, senkrecht zum Dreieck mit der dritten Ecke c; dazu je Verformung
    ! dieselbe aus den verformten Orten.
    subroutine add_edge(s, mesh, a, b, c)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: a, b, c

        real(real64) :: normal(3), distance, weight, scale
        integer :: m
        logical :: sound

        if (c == 0) return
        scale = SEAM_WEIGHT
        if (s%kind(a) == KIND_BORDER .or. s%kind(b) == KIND_BORDER) scale = BORDER_WEIGHT
        call edge_plane(s%place(:, a), s%place(:, b), s%place(:, c), normal, distance, weight, sound)
        if (sound) then
            call add_plane(s%quadric(:, s%group(a)), normal, distance, scale * weight)
            call add_plane(s%quadric(:, s%group(b)), normal, distance, scale * weight)
        end if
        do m = 1, mesh%morph_count
            call edge_plane(moved(s, mesh, a, m), moved(s, mesh, b, m), moved(s, mesh, c, m), normal, distance, weight, sound)
            if (.not. sound) cycle
            call add_plane(s%morphed(:, m, s%group(a)), normal, distance, scale * weight)
            call add_plane(s%morphed(:, m, s%group(b)), normal, distance, scale * weight)
        end do
    end subroutine add_edge

    pure subroutine edge_plane(a, b, c, normal, distance, weight, sound)
        real(real64), intent(in) :: a(3), b(3), c(3)
        real(real64), intent(out) :: normal(3), distance, weight
        logical, intent(out) :: sound

        real(real64) :: edge(3), span, length

        normal = 0.0_real64
        distance = 0.0_real64
        weight = 0.0_real64
        edge = b - a
        span = sum(edge**2)
        sound = span > 0.0_real64 .and. span <= huge(1.0_real64)
        if (.not. sound) return
        normal = c - a
        normal = normal - edge * (dot_product(normal, edge) / span)
        length = sqrt(sum(normal**2))
        sound = length > 0.0_real64 .and. length <= huge(1.0_real64)
        if (.not. sound) return
        normal = normal / length
        distance = -dot_product(normal, a)
        weight = span
    end subroutine edge_plane

    pure subroutine add_plane(q, normal, distance, weight)
        real(real64), intent(inout) :: q(QUADRIC)
        real(real64), intent(in) :: normal(3), distance, weight

        q(1) = q(1) + weight * normal(1) * normal(1)
        q(2) = q(2) + weight * normal(2) * normal(2)
        q(3) = q(3) + weight * normal(3) * normal(3)
        q(4) = q(4) + weight * normal(1) * normal(2)
        q(5) = q(5) + weight * normal(1) * normal(3)
        q(6) = q(6) + weight * normal(2) * normal(3)
        q(7) = q(7) + weight * normal(1) * distance
        q(8) = q(8) + weight * normal(2) * distance
        q(9) = q(9) + weight * normal(3) * distance
        q(10) = q(10) + weight * distance * distance
        q(11) = q(11) + weight
    end subroutine add_plane

    pure function cross(a, b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! ---------------------------------------------------------------------------------------------------------
    ! Der Lauf
    ! ---------------------------------------------------------------------------------------------------------

    ! Kollabiert, bis höchstens goal Dreiecke gezeichnet werden. exhausted: Mehr lassen die Regeln nicht zu.
    subroutine reduce(s, mesh, goal, exhausted)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: goal
        logical, intent(out) :: exhausted

        type(bid) :: top

        exhausted = .false.
        if (.not. s%filled) call fill(s, mesh)
        do while (s%living > goal)
            if (s%heap_size == 0) then
                exhausted = .not. (s%moved .and. s%refused)
                if (exhausted) return
                call fill(s, mesh)
                s%refills = s%refills + 1
                cycle
            end if
            call pop(s, top)
            if (top%version /= s%version(top%from)) cycle
            if (collapse(s, mesh, top%from, top%to)) then
                s%moved = .true.
            else
                ! Abgelehnt: Der Eckpunkt bietet seinen nächstbilligen Kollaps an.
                s%refused = .true.
                call propose(s, mesh, top%from, top%cost, top%to)
            end if
        end do
    end subroutine reduce

    ! Füllt den Haufen: jeder Eckpunkt, der kollabieren darf, mit seinem billigsten Kollaps.
    subroutine fill(s, mesh)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh

        integer :: u, i

        s%heap_size = 0
        s%sifting = .false.
        do u = 1, s%n
            call propose(s, mesh, u, -1.0_real64, 0)
        end do
        do i = s%heap_size / 2, 1, -1
            call sink(s, i)
        end do
        s%sifting = .true.
        s%filled = .true.
        s%moved = .false.
        s%refused = .false.
    end subroutine fill

    ! Legt den billigsten Kollaps von u in den Haufen, den seine Art zulässt und der in der Ordnung des Haufens
    ! hinter (floor_cost, floor_to) liegt: beim ersten Mal mit einer Schranke vor allem, nach einer Ablehnung mit
    ! dem Abgelehnten. So steht von jedem Eckpunkt höchstens ein gültiger Eintrag im Haufen.
    subroutine propose(s, mesh, u, floor_cost, floor_to)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: u, floor_to
        real(real64), intent(in) :: floor_cost

        real(real64) :: geo, key, best
        integer :: count, ring_count, i, t, k, x, tick, best_to
        logical :: crossing, better

        if (s%kind(u) < KIND_INNER .or. s%kind(u) > KIND_SEAM) return
        if (s%follows(u) /= u) return
        call fan(s, u, s%list_a, count)
        s%now = s%now + 1
        tick = s%now
        ring_count = 0
        do i = 1, count
            t = (s%list_a(i) + 2) / 3
            do k = 1, 3
                x = s%corner(k, t)
                if (x == u) cycle
                if (s%stamp(x) /= tick) then
                    s%stamp(x) = tick
                    s%tally(x) = 0
                    ring_count = ring_count + 1
                    s%ring(ring_count) = x
                end if
                s%tally(x) = s%tally(x) + 1
            end do
        end do
        best = 0.0_real64
        best_to = 0
        do i = 1, ring_count
            x = s%ring(i)
            ! Rand und Naht nur entlang offener Kanten (ein Dreieck an der Kante); nie auf den eigenen Ort.
            if (s%kind(u) /= KIND_INNER .and. s%tally(x) /= 1) cycle
            if (s%group(x) == s%group(u)) cycle
            call price(s, mesh, u, x, geo, key, crossing)
            if (.not. (key == key .and. key <= huge(1.0_real64))) cycle
            if (geo > s%limit) cycle
            if (key < floor_cost) cycle
            if (key == floor_cost .and. x <= floor_to) cycle
            better = best_to == 0
            if (.not. better) better = key < best
            if (.not. better) better = key == best .and. x < best_to
            if (.not. better) cycle
            best = key
            best_to = x
        end do
        ! Gemerkt für reconsider: das Angebot, und ob ihm Abgelehntes vorausging.
        s%best_to(u) = best_to
        s%best_cost(u) = best
        s%retry(u) = floor_to /= 0
        if (best_to /= 0) call push(s, best, u, best_to)
    end subroutine propose

    ! Kosten des Kollapses von u auf v: geo ist der Fehler im Quadrat, key dazu die Zuschläge für die Reihenfolge.
    subroutine price(s, mesh, u, v, geo, key, crossing)
        type(work), intent(in) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: u, v
        real(real64), intent(out) :: geo, key
        logical, intent(out) :: crossing

        real(real64) :: p(3), span, extra, turn, gap, state
        integer :: m, row

        geo = spread_at(s%quadric(:, s%group(u)), s%place(:, v))
        ! Je Verformung dasselbe am verformten Ort: Es zählt der Zustand, in dem der Kollaps am meisten verdirbt.
        do m = 1, mesh%morph_count
            state = spread_at(s%morphed(:, m, s%group(u)), moved(s, mesh, v, m))
            if (.not. state <= geo) geo = state              ! auch, wenn state keine Zahl ist
        end do

        p = s%place(:, v)
        span = sum((s%place(:, u) - p)**2)
        extra = 0.0_real64
        crossing = .false.
        if (mesh%normal_row > 0) then
            row = mesh%normal_row
            turn = 1.0_real64 - dot_product(real(mesh%attributes(row:row + 2, u), real64), &
                                            real(mesh%attributes(row:row + 2, v), real64))
            extra = extra + NORMAL_WEIGHT * span * min(max(turn, 0.0_real64), 2.0_real64)
        end if
        if (mesh%joint_row > 0) then
            call skin_gap(mesh, u, v, gap, crossing)
            extra = extra + SKIN_WEIGHT * span * gap**2 * merge(JOINT_STEP, 1.0_real64, crossing)
        end if
        key = geo + extra
    end subroutine price

    ! Mittlerer Abstand im Quadrat zwischen dem Punkt p und den Ebenen der Quadrik q.
    pure function spread_at(q, p) result(spread)
        real(real64), intent(in) :: q(QUADRIC), p(3)
        real(real64) :: spread

        spread = 0.0_real64
        if (.not. q(11) > 0.0_real64) return
        spread = q(1) * p(1) * p(1) + q(2) * p(2) * p(2) + q(3) * p(3) * p(3) &
                 + 2.0_real64 * (q(4) * p(1) * p(2) + q(5) * p(1) * p(3) + q(6) * p(2) * p(3)) &
                 + 2.0_real64 * (q(7) * p(1) + q(8) * p(2) + q(9) * p(3)) + q(10)
        spread = abs(spread) / q(11)
    end function spread_at

    ! Wie verschieden zwei Eckpunkte an das Gerüst gebunden sind: die halbe Summe der Unterschiede ihrer Gewichte je
    ! Gelenk (0 gleich, 1 ganz verschieden). crossing: Sie hängen nicht an denselben Gelenken.
    pure subroutine skin_gap(mesh, u, v, gap, crossing)
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: u, v
        real(real64), intent(out) :: gap
        logical, intent(out) :: crossing

        real(real64) :: mine, theirs
        integer :: i, k, row
        logical :: found

        row = mesh%joint_row
        gap = 0.0_real64
        crossing = .false.
        do i = 0, 3
            mine = real(mesh%attributes(row + 4 + i, u), real64)
            if (.not. mine > 0.0_real64) cycle
            theirs = 0.0_real64
            do k = 0, 3
                if (mesh%attributes(row + k, v) /= mesh%attributes(row + i, u)) cycle
                if (mesh%attributes(row + 4 + k, v) > 0.0_c_float) theirs = theirs + real(mesh%attributes(row + 4 + k, v), real64)
            end do
            if (.not. theirs > 0.0_real64) crossing = .true.
            gap = gap + abs(mine - theirs)
        end do
        do k = 0, 3
            theirs = real(mesh%attributes(row + 4 + k, v), real64)
            if (.not. theirs > 0.0_real64) cycle
            found = .false.
            do i = 0, 3
                if (mesh%attributes(row + i, u) /= mesh%attributes(row + k, v)) cycle
                if (mesh%attributes(row + 4 + i, u) > 0.0_c_float) found = .true.
            end do
            if (found) cycle
            crossing = .true.
            gap = gap + theirs
        end do
        gap = min(0.5_real64 * gap, 1.0_real64)
    end subroutine skin_gap

    ! Führt den Kollaps von u auf v aus, wenn er gilt; bei einer Naht zugleich den des zweiten Eckpunkts am Ort.
    function collapse(s, mesh, u, v) result(done)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: u, v
        logical :: done

        real(real64) :: geo, key, other_geo
        integer :: partner, other, m, near, i
        logical :: crossing, other_crossing

        done = .false.
        if (s%group(u) == s%group(v)) return
        call price(s, mesh, u, v, geo, key, crossing)
        select case (s%kind(u))
        case (KIND_INNER)
            if (.not. fits(s, u, v, 2)) return
            call merge_into(s, u, v)
        case (KIND_BORDER)
            if (.not. fits(s, u, v, 1)) return
            call merge_into(s, u, v)
        case (KIND_SEAM)
            partner = s%twin(u)
            if (s%follows(partner) /= partner) return
            if (.not. fits(s, u, v, 1)) return
            other = across(s, partner, s%group(v))
            if (other == 0) return
            if (.not. fits(s, partner, other, 1)) return
            call price(s, mesh, partner, other, other_geo, key, other_crossing)
            if (.not. other_geo <= s%limit) return
            geo = max(geo, other_geo)
            crossing = crossing .or. other_crossing
            call merge_into(s, u, v)
            call merge_into(s, partner, other)
        case default
            return
        end select
        done = .true.
        s%collapses = s%collapses + 1
        if (crossing) s%crossed = s%crossed + 1
        s%worst = max(s%worst, geo)
        s%quadric(:, s%group(v)) = s%quadric(:, s%group(v)) + s%quadric(:, s%group(u))
        s%morphed(:, :, s%group(v)) = s%morphed(:, :, s%group(v)) + s%morphed(:, :, s%group(u))

        ! Wer am Ort von v liegt, hat andere Ebenen, und für seine Nachbarn hat sich die Umgebung geändert: neue
        ! Fassung (ihr Eintrag im Haufen gilt nicht mehr) und ein neues Angebot.
        m = v
        do
            call neighbours(s, m, near)
            s%version(m) = s%version(m) + 1
            call propose(s, mesh, m, -1.0_real64, 0)
            do i = 1, near
                call reconsider(s, mesh, s%near(i), m, s%near_shared(i))
            end do
            m = s%twin(m)
            if (m == v) exit
        end do
    end function collapse

    ! Der Nachbar w eines Eckpunkts m, auf den gerade kollabiert wurde. Seine Kosten auf andere Nachbarn sind
    ! geblieben (sie hängen nur an seinen eigenen Ebenen); neu ist für ihn nur der Kollaps auf m. Zeigt sein Angebot
    ! ins Leere oder auf m, oder wurde ihm seit dem letzten vollen Durchgang etwas abgelehnt (das jetzt gelten
    ! könnte), sieht er alle Nachbarn neu an; sonst nur, ob der Kollaps auf m billiger ist als sein Angebot.
    subroutine reconsider(s, mesh, w, m, shared)
        type(work), intent(inout) :: s
        type(simplify_mesh), intent(in) :: mesh
        integer, intent(in) :: w, m, shared

        real(real64) :: geo, key
        logical :: crossing, all_of_them

        if (s%kind(w) < KIND_INNER .or. s%kind(w) > KIND_SEAM) return
        all_of_them = s%retry(w) .or. s%best_to(w) == m
        if (.not. all_of_them .and. s%best_to(w) /= 0) all_of_them = s%follows(s%best_to(w)) /= s%best_to(w)
        if (all_of_them) then
            s%version(w) = s%version(w) + 1
            call propose(s, mesh, w, -1.0_real64, 0)
            return
        end if
        if (s%kind(w) /= KIND_INNER .and. shared /= 1) return
        if (s%group(w) == s%group(m)) return
        call price(s, mesh, w, m, geo, key, crossing)
        if (.not. (key == key .and. key <= huge(1.0_real64))) return
        if (geo > s%limit) return
        if (s%best_to(w) /= 0) then
            if (key > s%best_cost(w)) return
            if (key == s%best_cost(w) .and. m > s%best_to(w)) return
        end if
        s%version(w) = s%version(w) + 1
        s%best_to(w) = m
        s%best_cost(w) = key
        call push(s, key, w, m)
    end subroutine reconsider

    ! Die Nachbarn von m, jeder einmal, in s%near; in s%near_shared, wie viele Dreiecke an der Kante zu ihm liegen.
    subroutine neighbours(s, m, count)
        type(work), intent(inout) :: s
        integer, intent(in) :: m
        integer, intent(out) :: count

        integer :: fans, i, t, k, x, tick

        call fan(s, m, s%list_a, fans)
        s%now = s%now + 1
        tick = s%now
        count = 0
        do i = 1, fans
            t = (s%list_a(i) + 2) / 3
            do k = 1, 3
                x = s%corner(k, t)
                if (x == m) cycle
                if (s%stamp(x) /= tick) then
                    s%stamp(x) = tick
                    count = count + 1
                    s%near(count) = x
                    s%near_shared(count) = 0
                    s%tally(x) = count
                end if
                s%near_shared(s%tally(x)) = s%near_shared(s%tally(x)) + 1
            end do
        end do
    end subroutine neighbours

    ! Der Nachbar von x an einer offenen Kante, der am Ort der Gruppe place liegt; 0, wenn es nicht genau einen gibt.
    function across(s, x, place) result(found)
        type(work), intent(inout) :: s
        integer, intent(in) :: x, place
        integer :: found

        integer :: count, ring_count, i, t, k, w, tick, hits

        call fan(s, x, s%list_a, count)
        s%now = s%now + 1
        tick = s%now
        ring_count = 0
        do i = 1, count
            t = (s%list_a(i) + 2) / 3
            do k = 1, 3
                w = s%corner(k, t)
                if (w == x) cycle
                if (s%stamp(w) /= tick) then
                    s%stamp(w) = tick
                    s%tally(w) = 0
                    ring_count = ring_count + 1
                    s%ring(ring_count) = w
                end if
                s%tally(w) = s%tally(w) + 1
            end do
        end do
        found = 0
        hits = 0
        do i = 1, ring_count
            w = s%ring(i)
            if (s%tally(w) /= 1) cycle
            if (s%group(w) /= place) cycle
            hits = hits + 1
            found = w
        end do
        if (hits /= 1) found = 0
    end function across

    ! Ob u auf v kollabieren darf: genau need Dreiecke an der Kante, gemeinsame Nachbarn nur die ihnen
    ! gegenüberliegenden, kein Dreieck klappt um, wird zum Splitter oder entsteht doppelt.
    function fits(s, u, v, need) result(fine)
        type(work), intent(inout) :: s
        integer, intent(in) :: u, v, need
        logical :: fine

        integer :: count_v, count_u, i, j, t, k, x, tick, shared, commons, slot, a, b, other
        logical :: with_v

        fine = .false.
        call fan(s, v, s%list_a, count_v)
        s%now = s%now + 1
        tick = s%now
        do i = 1, count_v
            t = (s%list_a(i) + 2) / 3
            do k = 1, 3
                x = s%corner(k, t)
                if (x /= v) s%mark(x) = tick
            end do
        end do
        call fan(s, u, s%list_b, count_u)
        shared = 0
        commons = 0
        do i = 1, count_u
            t = (s%list_b(i) + 2) / 3
            slot = s%list_b(i) - 3 * (t - 1)
            with_v = .false.
            do k = 1, 3
                x = s%corner(k, t)
                if (x == v) with_v = .true.
                if (x == u .or. x == v) cycle
                if (s%mark(x) == tick .and. s%seen(x) /= tick) then
                    s%seen(x) = tick
                    commons = commons + 1
                end if
            end do
            if (with_v) then
                shared = shared + 1
                cycle
            end if
            if (turns(s, t, slot, v)) return
            a = s%corner(modulo(slot, 3) + 1, t)
            b = s%corner(modulo(slot + 1, 3) + 1, t)
            if (s%mark(a) == tick .and. s%mark(b) == tick) then
                ! Beide anderen Ecken sind Nachbarn von v: Gibt es das Dreieck dort schon, entstünde es doppelt.
                do j = 1, count_v
                    other = (s%list_a(j) + 2) / 3
                    if (any(s%corner(:, other) == a) .and. any(s%corner(:, other) == b)) return
                end do
            end if
        end do
        fine = shared == need .and. commons == shared
    end function fits

    ! Ob das Dreieck t umklappt oder zum Splitter wird, wenn seine Ecke slot an den Ort von v rückt.
    pure function turns(s, t, slot, v) result(bad)
        type(work), intent(in) :: s
        integer, intent(in) :: t, slot, v
        logical :: bad

        real(real64) :: p(3, 3), q(3, 3), before(3), after(3), size_before, size_after, edges_before, edges_after

        p(:, 1) = s%place(:, s%corner(1, t))
        p(:, 2) = s%place(:, s%corner(2, t))
        p(:, 3) = s%place(:, s%corner(3, t))
        q = p
        q(:, slot) = s%place(:, v)
        before = cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1))
        after = cross(q(:, 2) - q(:, 1), q(:, 3) - q(:, 1))
        size_before = sqrt(sum(before**2))
        bad = .false.
        ! Ein Dreieck, das schon keine Fläche hatte, hält nichts auf.
        if (.not. size_before > 0.0_real64) return
        bad = .true.
        size_after = sqrt(sum(after**2))
        if (.not. dot_product(before, after) > TURN_LIMIT * size_before * size_after) return
        edges_before = sum((p(:, 2) - p(:, 1))**2) + sum((p(:, 3) - p(:, 2))**2) + sum((p(:, 1) - p(:, 3))**2)
        edges_after = sum((q(:, 2) - q(:, 1))**2) + sum((q(:, 3) - q(:, 2))**2) + sum((q(:, 1) - q(:, 3))**2)
        if (size_after < SLIVER * edges_after) then
            if (size_after * edges_before < size_before * edges_after) return
        end if
        bad = .false.
    end function turns

    ! Hängt die Dreiecke von u an v um; die an der Kante zwischen beiden entfallen.
    subroutine merge_into(s, u, v)
        type(work), intent(inout) :: s
        integer, intent(in) :: u, v

        integer :: count, i, c, t

        call fan(s, u, s%list_b, count)
        do i = 1, count
            c = s%list_b(i)
            t = (c + 2) / 3
            if (any(s%corner(:, t) == v)) then
                s%alive(t) = .false.
                s%living = s%living - s%sides(s%tri_part(t))
            else
                s%corner(c - 3 * (t - 1), t) = v
                s%next(c) = s%head(v)
                s%head(v) = c
            end if
        end do
        s%head(u) = 0
        s%follows(u) = v
        s%version(u) = s%version(u) + 1
    end subroutine merge_into

    ! Die Ecken der lebenden Dreiecke von u; tote hängt der Durchgang dabei aus der Kette.
    subroutine fan(s, u, list, count)
        type(work), intent(inout) :: s
        integer, intent(in) :: u
        integer, intent(inout) :: list(:)
        integer, intent(out) :: count

        integer :: c, previous, following

        count = 0
        previous = 0
        c = s%head(u)
        do while (c /= 0)
            following = s%next(c)
            if (s%alive((c + 2) / 3)) then
                count = count + 1
                list(count) = c
                previous = c
            else if (previous == 0) then
                s%head(u) = following
            else
                s%next(previous) = following
            end if
            c = following
        end do
    end subroutine fan

    ! ---------------------------------------------------------------------------------------------------------
    ! Haufen: der billigste Kollaps oben; bei gleichen Kosten der mit der kleineren Nummer von u, dann von v.
    ! ---------------------------------------------------------------------------------------------------------

    subroutine push(s, key, u, v)
        type(work), intent(inout) :: s
        real(real64), intent(in) :: key
        integer, intent(in) :: u, v

        type(bid), allocatable :: larger(:)
        type(bid) :: entry
        integer :: i, parent

        if (s%heap_size == size(s%heap)) then
            allocate (larger(2 * s%heap_size))
            larger(:s%heap_size) = s%heap
            call move_alloc(larger, s%heap)
        end if
        entry = bid(key, u, v, s%version(u))
        s%heap_size = s%heap_size + 1
        i = s%heap_size
        if (s%sifting) then
            do while (i > 1)
                parent = i / 2
                if (.not. before(entry, s%heap(parent))) exit
                s%heap(i) = s%heap(parent)
                i = parent
            end do
        end if
        s%heap(i) = entry
    end subroutine push

    subroutine pop(s, top)
        type(work), intent(inout) :: s
        type(bid), intent(out) :: top

        top = s%heap(1)
        s%heap(1) = s%heap(s%heap_size)
        s%heap_size = s%heap_size - 1
        if (s%heap_size > 1) call sink(s, 1)
    end subroutine pop

    subroutine sink(s, start)
        type(work), intent(inout) :: s
        integer, intent(in) :: start

        type(bid) :: entry
        integer :: i, child

        entry = s%heap(start)
        i = start
        do
            child = 2 * i
            if (child > s%heap_size) exit
            if (child < s%heap_size) then
                if (before(s%heap(child + 1), s%heap(child))) child = child + 1
            end if
            if (.not. before(s%heap(child), entry)) exit
            s%heap(i) = s%heap(child)
            i = child
        end do
        s%heap(i) = entry
    end subroutine sink

    pure function before(a, b) result(first)
        type(bid), intent(in) :: a, b
        logical :: first

        if (a%cost /= b%cost) then
            first = a%cost < b%cost
        else if (a%from /= b%from) then
            first = a%from < b%from
        else
            first = a%to < b%to
        end if
    end function before

end module simplify
