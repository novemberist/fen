! Verdeckung: ein kleines Tiefenbild fester Größe über den ganzen Sichtkegel, die Frage, ob ein Quader sicher hinter
! dem liegt, was darin steht (Prüfhälfte), und das Rastern von Quadern als Verdecker in dieses Bild (Rasterhälfte).
! Ohne Grafik.
!
! Das Bild hält je Feld die Nähe 1/w der vordersten Fläche, die das ganze Feld deckt (w: Abstand von der Kamera
! entlang der Blickachse); 0 heißt frei. Feld (1, 1) ist links oben, wie in einer Textur. Darüber liegt eine
! Pyramide der Minima: Jedes Feld einer gröberen Stufe hält die kleinste Nähe seiner vier Felder darunter, also
! das, was auch noch den fernsten Teil seiner Fläche deckt.
!
! Geprüft wird konservativ: Ein Quader gilt nur dann als verdeckt, wenn jedes Feld, das sein Rechteck im Bild
! berührt (nach außen gerundet, plus ein Feld Rand), näher ist als seine nächste Ecke. Was die Prüfung verdeckt
! nennt, ist in keinem Bildpunkt zu sehen; umgekehrt nennt sie manches sichtbar, was es nicht ist.
!
! Woher das Bild kommt, ist dem Kern gleich: aus der Tiefe einer Grafikkarte (from_depth, das Orakel in
! engine_occlusion) oder aus gerasterten Verdeckern (from_boxes, from_occluders: die Rasterhälfte, unten).
!
! Rasterhälfte: Verdecker sind Quader (der Rahmen eines Modells mal einer Matrix). prepare_occluder macht aus einem
! Quader und der Kamera seine Gestalt im Bild, from_occluders trägt Gestalten ins Bild ein. Auch das ist konservativ,
! in der anderen Richtung: Ein Feld bekommt nur dann eine Nähe, wenn der Quader es ganz deckt, und zwar die seines
! fernsten Punkts der Vorderfläche in diesem Feld. Dazu im Einzelnen:
! - Umriss: Der Quader wird an der Nah-Ebene beschnitten (Tiefe 0 der Projektion); was davon bleibt, ist ein
!   konvexer Körper, sein Bild ein konvexes Vieleck, dessen Rand aus Bildern seiner Kanten besteht. Je Zeile gilt
!   die Spanne, die das Vieleck an der oberen und an der unteren Grenze der Zeile deckt (ein konvexes Vieleck, das
!   die vier Ecken eines Felds enthält, enthält das Feld), um INSET und den Rechenfehler der Ecken nach innen.
! - Nähe: Ein Strahl tritt in einen konvexen Körper hinter allen Ebenen seiner der Kamera zugewandten Flächen ein
!   (bei einem Quader höchstens drei), die Nähe 1/w des Eintritts ist also das Minimum der Nähen dieser Ebenen, und
!   jede davon ist im Bild linear. Das Feld bekommt das Minimum der Ebenen, jede an der Ecke des Felds genommen, an
!   der sie am kleinsten ist. Zwischen den Flächen eines Quaders entsteht so keine Naht.
! - Nah-Ebene: Ein Verdecker zählt nur dort, wo seine Vorderfläche hinter der Nah-Ebene liegt. Steht die Kamera im
!   Quader, gibt es keine zugewandte Fläche, und nichts wird eingetragen; liegt die Nah-Ebene nur in einem Teil des
!   Bilds im Quader, bleibt dieser Teil frei. (Dort schneidet die Karte auch das Gezeichnete um den Verdecker ab.)
! - Rechnung: doppelt genau aus den einfach genauen Matrizen, die als genau gelten; die Nähe wird beim Ablegen
!   abgerundet. Kameras und Quader weit vom Ursprung der Welt kosten deshalb keine Sicherheit.
! - Mehrere Verdecker: je Feld das Maximum. Das Ergebnis hängt weder von ihrer Folge noch von der Zahl der Threads
!   ab (jedes Feld entsteht aus seinen eigenen Koordinaten; die Bänder von Zeilen teilen nur die Arbeit).
! Zwei Verdecker, die ein Feld nur gemeinsam decken, decken es hier nicht.
!
! Verdeckt im Raum heißt noch nicht verdeckt im Bild der Grafikkarte: Sie rechnet die Tiefe eines Eckpunkts in
! einfacher Genauigkeit aus Weltkoordinaten (mesh.vert: Modellmatrix mal Ort, dann Projektion mal Blick), und
! was die Tiefe trägt, ist der kleine Unterschied zweier großer Zahlen (clip.w und clip.z liegen um die Nah-Ebene
! auseinander). Der Fehler der Tiefe ist deshalb höchstens ROUNDINGS * 2^-24 * S / w, mit w dem Abstand und S der
! Summe der Beträge der Glieder, aus denen clip.w entsteht (Blickrichtung mal Ort je Achse, dazu Blickrichtung mal
! Auge): je weiter Kamera und Ding vom Ursprung der Welt stehen, desto gröber. Zwei Flächen, die im Raum näher
! hintereinanderliegen als ihre beiden Fehler zusammen, schlagen im Bild durcheinander (gemessen: bei 1500 m
! Abstand, 2000 bis 3000 m vom Ursprung und Nah-Ebene 0,2 m bis 4,1 m, also bis 1,6 von 20 dieser Rundungen). Soll das
! Bild ohne die Verdeckten dem mit allen Bildpunkt für Bildpunkt gleichen, muss ein Prüfling um beide Fehler hinter dem
! Feld liegen: expect_gpu schaltet diesen Vorbehalt ein (from_depth tut es von selbst), probe rechnet ihn je Prüfling
! aus dessen Quader (S: je Achse der Welt der größte Betrag über den Quader). Ein Bild aus gerasterten Verdeckern prüft
! ohne ihn die reine Lage im Raum, bis der Rufer expect_gpu ruft.
module occlusion
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int16, real64
    use :: parallel, only: chunk_count, chunk_range
    implicit none
    private

    public :: depth_image, probe_result, DEPTH_COLUMNS, DEPTH_ROWS
    public :: PROBE_HIDDEN, PROBE_NEAR, PROBE_OUTSIDE, PROBE_OPEN, GPU_ROUNDINGS
    public :: occluder_shape, prepare_occluder, OCCLUDER_SHARE

    ! Größe des Bilds, unabhängig von Fenster und Seitenverhältnis. Dieselben Zahlen stehen in
    ! shaders/depth_far.frag.
    integer, parameter :: DEPTH_COLUMNS = 256, DEPTH_ROWS = 144
    ! Stufen der Pyramide: 256 x 144, 128 x 72, 64 x 36, 32 x 18, 16 x 9.
    integer, parameter :: LEVELS = 5
    ! So viele Felder je Richtung deckt das Rechteck eines Prüflings höchstens in der Stufe, in der geprüft wird
    ! (in der gröbsten auch mehr).
    integer, parameter :: PROBE_FIELDS = 4
    ! Rand um das Rechteck eines Prüflings, in Feldern der feinsten Stufe.
    integer, parameter :: RIM = 0
    ! Um diesen Anteil muss ein Feld näher sein als der Prüfling: ein Sicherheitsabstand über dem Rechenfehler (die
    ! Prüfung rechnet doppelt genau, die Nähe der Felder ist auf einfache Genauigkeit abgerundet).
    real(c_float), parameter :: CLOSER = 1.0e-4_c_float
    integer, parameter :: TOTAL = DEPTH_COLUMNS * DEPTH_ROWS / 3 * 4
    ! So viele Rundungen einfacher Genauigkeit (je 2^-24 der Größe S, siehe Kopf) kann die Tiefe eines Bildpunkts der
    ! Grafikkarte höchstens falsch sein: je vier für Modellmatrix mal Ort und für Projektion mal Blick mal Ort, das
    ! für clip.z und für clip.w (16), dazu Teilen, Bildausschnitt, Mischen über das Dreieck und Ablegen (4).
    real(c_float), parameter :: GPU_ROUNDINGS = 20.0_c_float

    ! Rasterhälfte. Ein Quader zählt als Verdecker, wenn sein Rechteck im Bild mindestens diesen Anteil der Fläche
    ! deckt (Vorgabe für least_share).
    real(c_float), parameter :: OCCLUDER_SHARE = 0.005_c_float
    ! Um so viel rückt jede Kante des Umrisses nach innen, in Feldern; dazu kommt der Rechenfehler der Ecken.
    real(real64), parameter :: INSET = 1.0e-3_real64
    ! Rechenfehler: so viel der Größe der Glieder einer Summe gilt als ihr Fehler (das Hundertfache der Auflösung
    ! doppelter Genauigkeit, damit einige Schritte hintereinander gedeckt sind).
    real(real64), parameter :: ROUNDING = 1.0e-13_real64
    ! Ist eine Ebene oder ein Umriss ungenauer bestimmt als so (Anteil ihres Werts, oder Felder), entfällt der
    ! Verdecker: Die Kamera liegt dann fast in der Ebene einer seiner Flächen, oder er ist platt.
    real(real64), parameter :: TOO_VAGUE = 1.0e-3_real64
    ! Um diesen Anteil wird jede Nähe beim Ablegen kleiner: mehr als das Runden auf einfache Genauigkeit.
    real(real64), parameter :: KEEP = 1.0_real64 - 1.0e-6_real64
    ! Ab so vielen gedeckten Feldern (über alle Verdecker) je Band lohnt ein weiterer Thread (gemessen).
    integer, parameter :: BAND_FIELDS = 32768
    ! Ab so vielen Quadern je Stück bereitet from_boxes ihre Gestalten auf mehreren Threads vor (ebenso gemessen),
    ! in höchstens so vielen Stücken.
    integer, parameter :: PIECE_BOXES = 256, MOST_PIECES = 16

    ! Ein Ort weit neben jedem Bild (als Anfangswert für kleinste und größte Orte; ihre Differenz läuft nicht über).
    real(real64), parameter :: NOWHERE = 1.0e300_real64

    ! Die Gestalt eines Verdeckers im Bild: je Zeile die Spanne der ganz gedeckten Felder (Spalten ab 1; leer, wenn
    ! die letzte vor der ersten liegt) und bis zu drei Ebenen der Nähe. Die untere Schranke der Nähe der Ebene i im
    ! Feld (column, row) ist slope(i) * column + rise(i) * row + base(i), die obere um spread(i) höher; unbenutzte
    ! Ebenen haben eine riesige base. Mit cut liegt ein Teil des Quaders vor der Nah-Ebene: Ein Feld zählt dann nur,
    ! wenn die obere Schranke höchstens cap ist (die Nähe der Nah-Ebene). fields ist die Zahl der gedeckten Felder;
    ! 0 heißt: zählt nicht (zu klein, außerhalb, Kamera im Quader, platt).
    type :: occluder_shape
        integer :: first_row = 1, last_row = 0
        integer :: fields = 0
        integer(int16) :: first_column(DEPTH_ROWS) = 1_int16, last_column(DEPTH_ROWS) = 0_int16
        real(real64) :: slope(3) = 0.0_real64, rise(3) = 0.0_real64, base(3) = NOWHERE, spread(3) = 0.0_real64
        real(real64) :: cap = NOWHERE
        logical :: cut = .false.
    end type occluder_shape

    ! Wie eine Prüfung ausging: verdeckt; eine Ecke an oder vor der Nah-Ebene; das Rechteck berührt das Bild nicht;
    ! mindestens ein Feld ist nicht näher als der Prüfling.
    integer, parameter :: PROBE_HIDDEN = 0, PROBE_NEAR = 1, PROBE_OUTSIDE = 2, PROBE_OPEN = 3

    ! Das Ergebnis einer Prüfung mit allem, woraus es folgt (zum Nachrechnen und für Debug-Ansichten): die Stufe der
    ! Pyramide, das Rechteck in ihren Feldern (ab 0), die größte Nähe einer Ecke des Prüflings (closest) und die
    ! kleinste Nähe eines Felds im Rechteck (weakest). Rechteck und Nähen gelten nur für PROBE_HIDDEN und PROBE_OPEN.
    ! doubt ist der Vorbehalt für die Tiefe der Grafikkarte als Anteil der Nähe (0 ohne expect_gpu): Verdeckt heißt
    ! weakest * (1 - doubt) > closest * (1 + doubt) * (1 + CLOSER).
    type :: probe_result
        integer :: outcome = PROBE_NEAR
        integer :: level = 0
        integer :: first_column = 0, last_column = -1, first_row = 0, last_row = -1
        real(c_float) :: closest = 0.0_c_float, weakest = 0.0_c_float, doubt = 0.0_c_float
    end type probe_result

    type :: depth_image
        ! Alle Stufen hintereinander, jede zeilenweise; first(level) ist der Platz vor ihrem ersten Feld.
        real(c_float) :: nearness(TOTAL) = 0.0_c_float
        integer :: first(LEVELS) = 0
        ! Vorbehalt für die Tiefe der Grafikkarte je Einheit der Größe S eines Prüflings (siehe Kopf); 0: Es zählt
        ! nur die Lage im Raum.
        real(c_float) :: slack = 0.0_c_float
    contains
        procedure :: from_nearness
        procedure :: from_depth
        procedure :: from_boxes
        procedure :: from_occluders
        procedure :: expect_gpu
        procedure :: at
        procedure :: hides
        procedure :: probe
    end type depth_image

contains

    ! Übernimmt ein fertiges Bild der Nähe (Spalte, Zeile) und baut die Pyramide darüber.
    pure subroutine from_nearness(self, finest)
        class(depth_image), intent(inout) :: self
        real(c_float), intent(in) :: finest(DEPTH_COLUMNS, DEPTH_ROWS)

        integer :: column, row

        do row = 1, DEPTH_ROWS
            do column = 1, DEPTH_COLUMNS
                self%nearness((row - 1) * DEPTH_COLUMNS + column) = max(finest(column, row), 0.0_c_float)
            end do
        end do
        call build_pyramid(self)
    end subroutine from_nearness

    ! Baut über der feinsten Stufe (den ersten DEPTH_COLUMNS * DEPTH_ROWS Feldern) die Pyramide der Minima.
    pure subroutine build_pyramid(self)
        class(depth_image), intent(inout) :: self

        integer :: level, columns, rows, column, row, below, here, wide

        self%first(1) = 0
        columns = DEPTH_COLUMNS
        rows = DEPTH_ROWS
        do level = 2, LEVELS
            self%first(level) = self%first(level - 1) + columns * rows
            below = self%first(level - 1)
            here = self%first(level)
            wide = columns
            columns = columns / 2
            rows = rows / 2
            do row = 1, rows
                do column = 1, columns
                    self%nearness(here + (row - 1) * columns + column) = min( &
                        self%nearness(below + (2 * row - 2) * wide + 2 * column - 1), &
                        self%nearness(below + (2 * row - 2) * wide + 2 * column), &
                        self%nearness(below + (2 * row - 1) * wide + 2 * column - 1), &
                        self%nearness(below + (2 * row - 1) * wide + 2 * column))
                end do
            end do
        end do
    end subroutine build_pyramid

    ! Baut das Bild aus der Tiefe einer Grafikkarte: depth je Feld die fernste Tiefe (0 an der Nah-Ebene near, 1 an
    ! der Fern-Ebene far, wie math3d%perspective sie liefert). step ist die Unsicherheit durch das Format der Tiefe
    ! (einige seiner Schritte); um so viel gilt jede Fläche als ferner. Schaltet den Vorbehalt für die Rechnung der
    ! Grafikkarte ein (expect_gpu).
    ! Gerechnet wird doppelt genau und nach unten gerundet: Kurz vor der Fern-Ebene ist far - depth * (far - near)
    ! der kleine Unterschied zweier Zahlen um far und hat in einfacher Genauigkeit deren Auflösung (bei far 4500
    ! sind das 0,0005). Die Nähe kam dabei um bis zu diese Auflösung durch far * near zu groß heraus: bei 1500 m
    ! Abstand und near 0,2 um 1,2 m zu nah, mehr als die zwei Schritte Unsicherheit, die sie ferner rücken sollten.
    pure subroutine from_depth(self, depth, near, far, step)
        class(depth_image), intent(inout) :: self
        real(c_float), intent(in) :: depth(DEPTH_COLUMNS, DEPTH_ROWS), near, far, step

        real(c_float), allocatable :: finest(:, :)
        real(real64) :: pushed, exact
        integer :: column, row

        allocate (finest(DEPTH_COLUMNS, DEPTH_ROWS))
        do row = 1, DEPTH_ROWS
            do column = 1, DEPTH_COLUMNS
                pushed = real(depth(column, row), real64) + real(step, real64)
                if (pushed >= 1.0_real64 .or. .not. pushed >= 0.0_real64) then
                    ! Der Himmel, oder keine brauchbare Zahl: frei.
                    finest(column, row) = 0.0_c_float
                else
                    ! Umkehrung von z / w = far / (far - near) * (1 - near / w).
                    exact = (real(far, real64) - pushed * (real(far, real64) - real(near, real64))) &
                            / (real(far, real64) * real(near, real64))
                    finest(column, row) = real(exact, c_float)
                    ! Nie näher als gerechnet: die nächste Zahl darunter, wenn das Runden nach oben ging.
                    if (real(finest(column, row), real64) > exact) finest(column, row) = nearest(finest(column, row), -1.0_c_float)
                end if
            end do
        end do
        call self%from_nearness(finest)
        call self%expect_gpu(near)
    end subroutine from_depth

    ! Rastert die Quader low(:, i)..high(:, i) (im Raum ihres Modells), mit matrices(:, :, i) in die Welt gebracht,
    ! als Verdecker ins Bild und baut die Pyramide; das Bild davor ist vergessen. view_projection ist Projektion mal
    ! Blick der Kamera (Tiefe 0 an der Nah-Ebene, wie math3d%perspective), von den Matrizen zählen die oberen drei
    ! Zeilen. shapes ist Arbeitsspeicher, den der Rufer behält (wächst bei Bedarf); danach stehen in shapes(:used)
    ! die Gestalten der Verdecker, die zählen. least_share: Mindestanteil des Rechtecks eines Verdeckers an der
    ! Bildfläche (Vorgabe OCCLUDER_SHARE). Den Vorbehalt für die Grafikkarte (expect_gpu) lässt der Aufruf, wie er
    ! ist. bands: siehe from_occluders.
    subroutine from_boxes(self, view_projection, matrices, low, high, shapes, used, least_share, bands)
        class(depth_image), intent(inout) :: self
        real(c_float), intent(in) :: view_projection(4, 4)
        real(c_float), contiguous, intent(in) :: matrices(:, :, :), low(:, :), high(:, :)
        type(occluder_shape), allocatable, intent(inout) :: shapes(:)
        integer, intent(out) :: used
        real(c_float), intent(in), optional :: least_share
        integer, intent(in), optional :: bands

        real(c_float) :: share
        integer :: boxes, pieces, piece, first, last, taken(MOST_PIECES)

        boxes = min(size(matrices, 3), size(low, 2), size(high, 2))
        share = OCCLUDER_SHARE
        if (present(least_share)) share = least_share
        if (allocated(shapes)) then
            if (size(shapes) < boxes) deallocate (shapes)
        end if
        if (.not. allocated(shapes)) allocate (shapes(max(boxes, 16)))
        ! Jeder Quader für sich, bei vielen in Stücken auf mehreren Threads: Jedes Stück legt seine Gestalten an den
        ! Anfang seines eigenen Bereichs, danach rücken sie in der Folge der Quader zusammen.
        pieces = min(chunk_count(boxes, PIECE_BOXES), MOST_PIECES)
        taken = 0
        !$omp parallel do schedule(static) private(first, last) num_threads(pieces) if (pieces > 1)
        do piece = 1, pieces
            call chunk_range(boxes, pieces, piece, first, last)
            call prepare_boxes(view_projection, matrices(:, :, first:last), low(:, first:last), high(:, first:last), share, &
                               shapes(first:last), taken(piece))
        end do
        used = taken(1)
        do piece = 2, pieces
            call chunk_range(boxes, pieces, piece, first, last)
            if (taken(piece) > 0 .and. first > used + 1) shapes(used + 1:used + taken(piece)) = shapes(first:first + taken(piece) - 1)
            used = used + taken(piece)
        end do
        call self%from_occluders(shapes(:used), bands)
    end subroutine from_boxes

    ! Die Gestalten der Quader eines Stücks: Die taken, die zählen, stehen danach vorn in shapes.
    pure subroutine prepare_boxes(view_projection, matrices, low, high, least_share, shapes, taken)
        real(c_float), intent(in) :: view_projection(4, 4), least_share
        real(c_float), contiguous, intent(in) :: matrices(:, :, :), low(:, :), high(:, :)
        type(occluder_shape), intent(inout) :: shapes(:)
        integer, intent(out) :: taken

        integer :: i, kept

        ! Eigener Zähler: Die der Stücke lägen sonst nebeneinander im Speicher.
        kept = 0
        do i = 1, size(shapes)
            call prepare_occluder(view_projection, matrices(:, :, i), low(:, i), high(:, i), least_share, shapes(kept + 1))
            if (shapes(kept + 1)%fields > 0) kept = kept + 1
        end do
        taken = kept
    end subroutine prepare_boxes

    ! Trägt fertige Gestalten (prepare_occluder) ins Bild ein und baut die Pyramide; das Bild davor ist vergessen.
    ! Die Zeilen werden in Bändern auf Threads verteilt, sobald genug Felder zu füllen sind; bands legt die Zahl der
    ! Bänder fest (für Prüfungen). Das Bild ist mit jeder Zahl dasselbe, Bit für Bit.
    subroutine from_occluders(self, shapes, bands)
        class(depth_image), intent(inout) :: self
        type(occluder_shape), intent(in) :: shapes(:)
        integer, intent(in), optional :: bands

        integer :: pieces, piece, first_row, last_row

        if (present(bands)) then
            pieces = min(max(bands, 1), DEPTH_ROWS)
        else
            pieces = chunk_count(sum(shapes%fields), BAND_FIELDS)
        end if
        !$omp parallel do schedule(static) private(first_row, last_row) num_threads(pieces) if (pieces > 1)
        do piece = 1, pieces
            call chunk_range(DEPTH_ROWS, pieces, piece, first_row, last_row)
            call fill_rows(shapes, first_row, last_row, &
                           self%nearness((first_row - 1) * DEPTH_COLUMNS + 1:last_row * DEPTH_COLUMNS))
        end do
        call build_pyramid(self)
    end subroutine from_occluders

    ! Der Kern des Rasterns: leert die Zeilen first_row..last_row der feinsten Stufe und trägt je Gestalt in ihre
    ! Spannen das Minimum ihrer Ebenen ein, zusammengeführt mit dem Maximum. Jedes Feld entsteht aus seiner Spalte
    ! und Zeile allein.
    pure subroutine fill_rows(shapes, first_row, last_row, finest)
        type(occluder_shape), intent(in) :: shapes(:)
        integer, intent(in) :: first_row, last_row
        real(c_float), intent(inout) :: finest(DEPTH_COLUMNS, first_row:last_row)

        real(real64) :: a1, a2, a3, b1, b2, b3, u1, u2, u3, limit
        integer :: k, row, column, from, to

        finest = 0.0_c_float
        do k = 1, size(shapes)
            if (shapes(k)%fields == 0) cycle
            a1 = shapes(k)%slope(1)
            a2 = shapes(k)%slope(2)
            a3 = shapes(k)%slope(3)
            limit = shapes(k)%cap
            do row = max(first_row, shapes(k)%first_row), min(last_row, shapes(k)%last_row)
                from = shapes(k)%first_column(row)
                to = shapes(k)%last_column(row)
                if (to < from) cycle
                b1 = shapes(k)%rise(1) * real(row, real64) + shapes(k)%base(1)
                b2 = shapes(k)%rise(2) * real(row, real64) + shapes(k)%base(2)
                b3 = shapes(k)%rise(3) * real(row, real64) + shapes(k)%base(3)
                if (shapes(k)%cut) then
                    ! Wo die Vorderfläche vor der Nah-Ebene liegen kann, bleibt das Feld frei.
                    u1 = b1 + shapes(k)%spread(1)
                    u2 = b2 + shapes(k)%spread(2)
                    u3 = b3 + shapes(k)%spread(3)
                    do concurrent (column = from:to)
                        finest(column, row) = max(finest(column, row), real(KEEP * merge( &
                            min(a1 * real(column, real64) + b1, a2 * real(column, real64) + b2, a3 * real(column, real64) + b3), &
                            0.0_real64, &
                            min(a1 * real(column, real64) + u1, a2 * real(column, real64) + u2, &
                                a3 * real(column, real64) + u3) <= limit), c_float))
                    end do
                else
                    do concurrent (column = from:to)
                        finest(column, row) = max(finest(column, row), real(KEEP * min( &
                            a1 * real(column, real64) + b1, a2 * real(column, real64) + b2, a3 * real(column, real64) + b3), &
                            c_float))
                    end do
                end if
            end do
        end do
    end subroutine fill_rows

    ! Die Gestalt des Quaders low..high mal matrix im Bild der Kamera view_projection, als Verdecker (siehe Kopf).
    ! shape%fields ist 0, wenn er nicht zählt: Sein Rechteck im Bild deckt weniger als least_share der Fläche oder
    ! kein ganzes Feld, er liegt vor der Nah-Ebene oder neben dem Bild, die Kamera steht in ihm oder (auf den
    ! Rechenfehler genau) in der Ebene einer seiner Flächen, oder er hat keinen Rauminhalt.
    pure subroutine prepare_occluder(view_projection, matrix, low, high, least_share, shape)
        real(c_float), intent(in) :: view_projection(4, 4), matrix(4, 4), low(3), high(3), least_share
        ! Wird neu gesetzt, soweit es gilt: fields und die Zeilen first_row..last_row. (Mit Absicht nicht als reines
        ! Ergebnis erklärt: Das belegte bei jedem der vielen Quader, die nicht zählen, die ganze Gestalt neu.)
        type(occluder_shape), intent(inout) :: shape

        real(real64) :: full(4, 4), size_of(4), extent(3), far_side(4), start(4), edge(4, 3), corner(4, 0:7)
        real(real64) :: px(0:7), py(0:7), slack, reach, margin, cut(4), x, y, share, farthest_cut
        real(real64) :: cuts(2, 2, 6), segment(4, 18), left_most, right_most, top_most, bottom_most
        real(real64) :: normal(3), weight(3), across, across_size, level, level_size, trim(2, 3)
        real(real64) :: value, doubt, a, b, c, vague
        real(real64) :: upper_left(0:DEPTH_ROWS), upper_right(0:DEPTH_ROWS), lower_left(0:DEPTH_ROWS), lower_right(0:DEPTH_ROWS)
        real(real64) :: x0, y0, x1, y1, grade, left, right
        integer :: cut_count(6), segments, planes, axis, other, face, i, j, k, side, row, row_first, row_last
        integer :: from, to, first_used, last_used, fields, attempt
        logical :: inside(0:7), fine

        shape%fields = 0
        shape%first_row = 1
        shape%last_row = 0
        extent = real(high, real64) - real(low, real64)
        if (.not. all(extent > 0.0_real64)) return

        ! Projektion mal Blick mal Matrix (deren obere drei Zeilen).
        do k = 1, 4
            do i = 1, 4
                full(i, k) = real(view_projection(i, 1), real64) * real(matrix(1, k), real64) &
                             + real(view_projection(i, 2), real64) * real(matrix(2, k), real64) &
                             + real(view_projection(i, 3), real64) * real(matrix(3, k), real64)
            end do
        end do
        full(:, 4) = full(:, 4) + real(view_projection(:, 4), real64)
        start = full(:, 1) * real(low(1), real64) + full(:, 2) * real(low(2), real64) + full(:, 3) * real(low(3), real64) &
                + full(:, 4)
        do axis = 1, 3
            edge(:, axis) = full(:, axis) * extent(axis)
        end do
        reach = -1.0_real64
        do attempt = 1, 2
            ! Die Ecken. Hinter der Nah-Ebene liegt, was eine Tiefe über 0 hat; alles andere schneidet sie ab.
            do j = 0, 7
                corner(:, j) = start
                do axis = 1, 3
                    if (btest(j, axis - 1)) corner(:, j) = corner(:, j) + edge(:, axis)
                end do
                inside(j) = corner(3, j) > 0.0_real64
            end do
            if (.not. any(inside)) return
            ! Ganz neben dem Bild: alle Ecken jenseits derselben Seite des Sichtkegels. Die meisten Quader einer
            ! Welt enden hier oder an der Auswahl gleich danach.
            if (all(corner(1, :) > corner(4, :)) .or. all(corner(1, :) < -corner(4, :)) &
                .or. all(corner(2, :) > corner(4, :)) .or. all(corner(2, :) < -corner(4, :))) return
            if (reach < 0.0_real64) then
                ! Je Zeile die Größe der Glieder, aus denen eine Ecke entsteht: das Maß für ihren Rechenfehler.
                far_side(1:3) = max(abs(real(low, real64)), abs(real(high, real64)))
                far_side(4) = 1.0_real64
                size_of = abs(real(view_projection(:, 4), real64))
                do k = 1, 4
                    do i = 1, 4
                        do j = 1, 3
                            size_of(i) = size_of(i) &
                                         + abs(real(view_projection(i, j), real64) * real(matrix(j, k), real64)) * far_side(k)
                        end do
                    end do
                end do
                reach = maxval(size_of)
                if (.not. reach < 1.0e30_real64) return
            end if
            left_most = NOWHERE
            right_most = -NOWHERE
            top_most = NOWHERE
            bottom_most = -NOWHERE
            margin = 0.0_real64
            do j = 0, 7
                if (.not. inside(j)) cycle
                call place(corner(:, j), reach, px(j), py(j), slack, fine)
                if (.not. fine) return
                call widen(px(j), py(j), slack, left_most, right_most, top_most, bottom_most, margin)
            end do
            ! Auswahl nach dem Rechteck im Bild. (Ein angeschnittener Quader bekommt seines erst mit den
            ! Schnittpunkten, unten.)
            if (all(inside)) then
                if (too_small(left_most, right_most, top_most, bottom_most, least_share)) return
            end if

            ! Die Ebenen der zugewandten Flächen. Gerechnet wird im Raum (x, y, w) der Projektion: Dort ist der
            ! Quader ein Spat, die Kamera der Ursprung, ein Bildpunkt die Gerade durch den Ursprung mit Richtung
            ! (X, Y, 1), und auf einer Ebene normal . q = value gilt 1/w = normal . (X, Y, 1) / value. Je Achse ist
            ! höchstens eine der beiden Flächen zugewandt; liegt die Kamera zwischen beiden, keine.
            planes = 0
            trim = 0.0_real64
            shape%base = NOWHERE
            shape%slope = 0.0_real64
            shape%rise = 0.0_real64
            shape%spread = 0.0_real64
            do axis = 1, 3
                call face_planes(start, edge, axis, reach, normal, weight, across, across_size, level, level_size)
                ! Ohne Rauminhalt im Raum der Projektion (platt, oder keine Zentralprojektion).
                if (.not. abs(across) * TOO_VAGUE > ROUNDING * across_size) return
                do side = 0, 1
                    value = level + real(side, real64) * across
                    doubt = ROUNDING * (level_size + real(side, real64) * across_size)
                    if (.not. abs(value) * TOO_VAGUE > doubt) then
                        ! Die Kamera liegt (auf den Rechenfehler genau) in der Ebene dieser Fläche: Weder ihre Seite
                        ! noch ihre Nähe ist sicher. Dann zählt ein um ein Weniges dünnerer Quader, dessen Fläche so
                        ! weit innen liegt, dass die Kamera sicher vor ihr steht (sonst fiele jeder Verdecker aus,
                        ! dessen Dach genau auf Augenhöhe liegt). Einmal; danach von vorn.
                        if (attempt == 2) return
                        doubt = 1.5_real64 * doubt / TOO_VAGUE
                        if (side == 0) then
                            trim(1, axis) = (2.0_real64 * doubt - value * sign(1.0_real64, across)) / abs(across)
                        else
                            trim(2, axis) = (2.0_real64 * doubt + value * sign(1.0_real64, across)) / abs(across)
                        end if
                        cycle
                    end if
                    if (side == 0 .neqv. value * across > 0.0_real64) cycle
                    planes = planes + 1
                    vague = doubt / abs(value) + ROUNDING
                    a = 2.0_real64 * normal(1) / (real(DEPTH_COLUMNS, real64) * value)
                    b = -2.0_real64 * normal(2) / (real(DEPTH_ROWS, real64) * value)
                    c = (normal(3) + normal(2) - normal(1)) / value
                    ! Der Rechenfehler der Ebene, an der Größe ihrer Glieder über das ganze Bild.
                    slack = vague * (3.0_real64 * weight(1) + 3.0_real64 * weight(2) + weight(3)) / abs(value)
                    shape%slope(planes) = a
                    shape%rise(planes) = b
                    ! Die Mitte des Felds (column, row) liegt bei (column - 0,5; row - 0,5); die untere Schranke über
                    ! das Feld ist der Wert dort weniger die halbe Steigung in beiden Richtungen.
                    shape%base(planes) = c - 0.5_real64 * (a + b) - 0.5_real64 * (abs(a) + abs(b)) - slack
                    shape%spread(planes) = abs(a) + abs(b) + 2.0_real64 * slack
                end do
                if (.not. trim(1, axis) + trim(2, axis) < 0.25_real64) return
            end do
            if (.not. any(trim > 0.0_real64)) exit
            do axis = 1, 3
                start = start + trim(1, axis) * edge(:, axis)
                edge(:, axis) = edge(:, axis) * (1.0_real64 - trim(1, axis) - trim(2, axis))
            end do
        end do
        ! Die Kamera steht im Quader.
        if (planes == 0) return

        ! Die Kanten des beschnittenen Körpers im Bild: die zwölf des Quaders, soweit sie hinter der Nah-Ebene
        ! liegen, und je angeschnittener Fläche die Strecke zwischen ihren beiden Schnittpunkten.
        segments = 0
        cut_count = 0
        farthest_cut = 0.0_real64
        do axis = 1, 3
            do j = 0, 7
                if (btest(j, axis - 1)) cycle
                k = ibset(j, axis - 1)
                if (inside(j) .and. inside(k)) then
                    segments = segments + 1
                    segment(:, segments) = [px(j), py(j), px(k), py(k)]
                else if (inside(j) .or. inside(k)) then
                    share = corner(3, j) / (corner(3, j) - corner(3, k))
                    share = min(max(share, 0.0_real64), 1.0_real64)
                    cut = corner(:, j) + share * (corner(:, k) - corner(:, j))
                    call place(cut, reach, x, y, slack, fine)
                    if (.not. fine) return
                    call widen(x, y, slack, left_most, right_most, top_most, bottom_most, margin)
                    farthest_cut = max(farthest_cut, cut(4))
                    segments = segments + 1
                    if (inside(j)) then
                        segment(:, segments) = [px(j), py(j), x, y]
                    else
                        segment(:, segments) = [px(k), py(k), x, y]
                    end if
                    do other = 1, 3
                        if (other == axis) cycle
                        face = 2 * other - 1 + merge(1, 0, btest(j, other - 1))
                        cut_count(face) = cut_count(face) + 1
                        if (cut_count(face) > 2) return
                        cuts(:, cut_count(face), face) = [x, y]
                    end do
                end if
            end do
        end do
        do face = 1, 6
            if (cut_count(face) == 0) cycle
            if (cut_count(face) /= 2) return
            segments = segments + 1
            segment(:, segments) = [cuts(:, 1, face), cuts(:, 2, face)]
        end do
        margin = margin + INSET
        if (.not. margin < 0.25_real64) return
        shape%cut = .not. all(inside)
        shape%cap = NOWHERE
        if (shape%cut) then
            if (too_small(left_most, right_most, top_most, bottom_most, least_share)) return
            shape%cap = KEEP / farthest_cut
        end if

        ! Der Umriss je Zeile. Jede Kante trägt bei, wo sie die obere Grenze einer Zeile (um margin darüber) und
        ! die untere (um margin darunter) kreuzt; das Vieleck ist konvex, also gilt je Grenze die Spanne zwischen
        ! dem kleinsten und dem größten Kreuzungspunkt, und für die Zeile der Schnitt ihrer beiden Grenzen.
        row_first = min(max(whole_down(top_most), 0), DEPTH_ROWS)
        row_last = min(max(whole_up(bottom_most), 0), DEPTH_ROWS) - 1
        upper_left(row_first:row_last + 1) = NOWHERE
        lower_left(row_first:row_last + 1) = NOWHERE
        upper_right(row_first:row_last + 1) = -NOWHERE
        lower_right(row_first:row_last + 1) = -NOWHERE
        do i = 1, segments
            x0 = segment(1, i)
            y0 = segment(2, i)
            x1 = segment(3, i)
            y1 = segment(4, i)
            ! Waagrechte Kanten kreuzen nichts; ihre Enden tragen die Nachbarn bei.
            if (.not. abs(y1 - y0) > 0.0_real64) cycle
            grade = (x1 - x0) / (y1 - y0)
            do row = max(row_first, whole_up(min(y0, y1) + margin)), min(row_last, whole_down(max(y0, y1) + margin))
                x = min(max(x0 + (real(row, real64) - margin - y0) * grade, min(x0, x1)), max(x0, x1))
                upper_left(row) = min(upper_left(row), x)
                upper_right(row) = max(upper_right(row), x)
            end do
            do row = max(row_first + 1, whole_up(min(y0, y1) - margin)), min(row_last + 1, whole_down(max(y0, y1) - margin))
                x = min(max(x0 + (real(row, real64) + margin - y0) * grade, min(x0, x1)), max(x0, x1))
                lower_left(row) = min(lower_left(row), x)
                lower_right(row) = max(lower_right(row), x)
            end do
        end do
        fields = 0
        first_used = DEPTH_ROWS + 1
        last_used = 0
        do row = row_first, row_last
            ! Leer, bis sich eine Spanne findet.
            shape%first_column(row + 1) = 1_int16
            shape%last_column(row + 1) = 0_int16
            left = max(upper_left(row), lower_left(row + 1)) + margin
            right = min(upper_right(row), lower_right(row + 1)) - margin
            if (.not. right - left >= 1.0_real64) cycle
            from = int(ceiling(max(left, 0.0_real64)))
            to = int(floor(min(right, real(DEPTH_COLUMNS, real64)))) - 1
            if (to < from) cycle
            ! Zeilen und Spalten der Gestalt zählen ab 1.
            shape%first_column(row + 1) = int(from + 1, int16)
            shape%last_column(row + 1) = int(to + 1, int16)
            fields = fields + to - from + 1
            first_used = min(first_used, row + 1)
            last_used = max(last_used, row + 1)
        end do
        if (fields == 0) return
        shape%first_row = first_used
        shape%last_row = last_used
        shape%fields = fields

    end subroutine prepare_occluder

    ! Die beiden Flächen des Spats start + Anteile der Kanten edge, die quer zur Achse axis liegen, im Raum (x, y, w)
    ! der Projektion: Auf der Fläche am Anfang gilt normal . q = level, auf der am Ende level + across; weight,
    ! across_size und level_size sind die Größen der Glieder, aus denen normal, across und level entstehen (reach:
    ! die der Ecke start), das Maß für ihren Rechenfehler.
    pure subroutine face_planes(start, edge, axis, reach, normal, weight, across, across_size, level, level_size)
        real(real64), intent(in) :: start(4), edge(4, 3), reach
        integer, intent(in) :: axis
        real(real64), intent(out) :: normal(3), weight(3), across, across_size, level, level_size

        integer, parameter :: FLAT(3) = [1, 2, 4]
        real(real64) :: u(3), v(3), t(3), o(3)

        u = edge(FLAT, mod(axis, 3) + 1)
        v = edge(FLAT, mod(axis + 1, 3) + 1)
        t = edge(FLAT, axis)
        o = start(FLAT)
        normal = [u(2) * v(3) - u(3) * v(2), u(3) * v(1) - u(1) * v(3), u(1) * v(2) - u(2) * v(1)]
        weight = [abs(u(2) * v(3)) + abs(u(3) * v(2)), abs(u(3) * v(1)) + abs(u(1) * v(3)), abs(u(1) * v(2)) + abs(u(2) * v(1))]
        across = dot_product(normal, t)
        across_size = dot_product(weight, abs(t))
        level = dot_product(normal, o)
        level_size = dot_product(weight, abs(o) + reach)
    end subroutine face_planes

    ! Die Auswahl: ob das Rechteck eines Verdeckers im Bild (in Feldern, auf das Bild begrenzt) kein ganzes Feld oder
    ! weniger als den Anteil least_share der Bildfläche deckt.
    pure function too_small(left_most, right_most, top_most, bottom_most, least_share) result(small)
        real(real64), intent(in) :: left_most, right_most, top_most, bottom_most
        real(c_float), intent(in) :: least_share
        logical :: small

        real(real64) :: wide, tall

        wide = min(right_most, real(DEPTH_COLUMNS, real64)) - max(left_most, 0.0_real64)
        tall = min(bottom_most, real(DEPTH_ROWS, real64)) - max(top_most, 0.0_real64)
        small = .not. (wide >= 1.0_real64 .and. tall >= 1.0_real64)
        if (.not. small) small = wide * tall < real(least_share, real64) * real(DEPTH_COLUMNS * DEPTH_ROWS, real64)
    end function too_small

    ! Nimmt einen Punkt des Umrisses in das Rechteck und den größten Rechenfehler auf.
    pure subroutine widen(x, y, slack, left_most, right_most, top_most, bottom_most, margin)
        real(real64), intent(in) :: x, y, slack
        real(real64), intent(inout) :: left_most, right_most, top_most, bottom_most, margin

        left_most = min(left_most, x)
        right_most = max(right_most, x)
        top_most = min(top_most, y)
        bottom_most = max(bottom_most, y)
        margin = max(margin, slack)
    end subroutine widen

    ! Der Ort eines Punkts (x, y, z, w nach der Projektion) im Bild, in Feldern ab 0 mit Bruchteil, und sein
    ! Rechenfehler in Feldern (reach: Größe der Glieder, aus denen der Punkt entstand). fine ist falsch, wenn er
    ! sich nicht abbilden lässt.
    pure subroutine place(clip, reach, x, y, slack, fine)
        real(real64), intent(in) :: clip(4), reach
        real(real64), intent(out) :: x, y, slack
        logical, intent(out) :: fine

        real(real64) :: across, up

        x = 0.0_real64
        y = 0.0_real64
        slack = 0.0_real64
        fine = clip(4) > tiny(1.0_c_float)
        if (.not. fine) return
        across = clip(1) / clip(4)
        up = clip(2) / clip(4)
        fine = abs(across) < 1.0e12_real64 .and. abs(up) < 1.0e12_real64
        if (.not. fine) return
        x = (0.5_real64 + 0.5_real64 * across) * real(DEPTH_COLUMNS, real64)
        y = (0.5_real64 - 0.5_real64 * up) * real(DEPTH_ROWS, real64)
        slack = ROUNDING * real(DEPTH_COLUMNS, real64) * (reach / clip(4)) * (1.0_real64 + abs(across) + abs(up))
    end subroutine place

    ! Die kleinste ganze Zahl ab value und die größte bis value, begrenzt auf einen Bereich, der sich als ganze
    ! Zahl darstellen lässt (Orte weit neben dem Bild sind riesig).
    pure function whole_up(value) result(number)
        real(real64), intent(in) :: value
        integer :: number

        number = int(ceiling(min(max(value, -2.0_real64), real(DEPTH_ROWS + 2, real64))))
    end function whole_up

    pure function whole_down(value) result(number)
        real(real64), intent(in) :: value
        integer :: number

        number = int(floor(min(max(value, -2.0_real64), real(DEPTH_ROWS + 2, real64))))
    end function whole_down

    ! Schaltet den Vorbehalt für die Tiefe der Grafikkarte ein (siehe Kopf): near ist die Nah-Ebene der Kamera,
    ! roundings die Zahl der Rundungen, mit der gerechnet wird (Vorgabe GPU_ROUNDINGS; 0 schaltet ihn ab). Nötig,
    ! wo das Ergebnis der Prüfung im Bild der Karte nicht zu sehen sein darf.
    pure subroutine expect_gpu(self, near, roundings)
        class(depth_image), intent(inout) :: self
        real(c_float), intent(in) :: near
        real(c_float), intent(in), optional :: roundings

        real(c_float) :: count

        count = GPU_ROUNDINGS
        if (present(roundings)) count = roundings
        ! 2^-24: die halbe Auflösung einfacher Genauigkeit.
        self%slack = 0.0_c_float
        if (near > 0.0_c_float) self%slack = max(count, 0.0_c_float) * 0.5_c_float * epsilon(1.0_c_float) / near
    end subroutine expect_gpu

    ! Die Nähe im Feld (column, row) der Stufe level, alle ab 1; für Prüfungen.
    pure function at(self, level, column, row) result(value)
        class(depth_image), intent(in) :: self
        integer, intent(in) :: level, column, row
        real(c_float) :: value

        value = self%nearness(self%first(level) + (row - 1) * (DEPTH_COLUMNS / 2**(level - 1)) + column)
    end function at

    ! Ob der Quader low..high (im Raum des Modells), mit matrix in die Welt gebracht, sicher verdeckt ist.
    ! view_projection ist Projektion mal Blick der Kamera. Von matrix zählen nur die oberen drei Zeilen (die letzte
    ! trägt bei Entities Kennzeichen für den Shader). Reicht eine Ecke bis an die Nah-Ebene oder davor, gilt der
    ! Quader als sichtbar; ebenso einer, der das Bild gar nicht berührt (das entscheidet der Sichtkegel).
    pure function hides(self, view_projection, matrix, low, high) result(hidden)
        class(depth_image), intent(in) :: self
        real(c_float), intent(in) :: view_projection(4, 4), matrix(4, 4), low(3), high(3)
        logical :: hidden

        type(probe_result) :: found

        found = self%probe(view_projection, matrix, low, high)
        hidden = found%outcome == PROBE_HIDDEN
    end function hides

    ! Dieselbe Prüfung wie hides, mit allem, woraus das Urteil folgt.
    pure function probe(self, view_projection, matrix, low, high) result(found)
        class(depth_image), intent(in) :: self
        real(c_float), intent(in) :: view_projection(4, 4), matrix(4, 4), low(3), high(3)
        type(probe_result) :: found

        real(real64) :: full(4, 4), start(4), edge(4, 3), clip(4), inverse, x, y, left, right, top, bottom, closest, needed
        real(real64) :: reach, doubt, middle(3), half(3)
        real(c_float) :: weakest
        integer :: k, axis, i, level, column, row, first_column, last_column, first_row, last_row, columns, base

        ! Gerechnet wird doppelt genau aus den einfach genauen Matrizen: In einfacher Genauigkeit lösen Orte um
        ! 20000 nur 2 mm auf, und ein Prüfling, der so dicht vor einem Verdecker steht, hieße verdeckt.
        found%outcome = PROBE_NEAR
        ! Projektion mal Blick mal Matrix (deren obere drei Zeilen); die Ecken sind die untere plus Kanten.
        do k = 1, 4
            do i = 1, 4
                full(i, k) = real(view_projection(i, 1), real64) * real(matrix(1, k), real64) &
                             + real(view_projection(i, 2), real64) * real(matrix(2, k), real64) &
                             + real(view_projection(i, 3), real64) * real(matrix(3, k), real64)
            end do
        end do
        full(:, 4) = full(:, 4) + real(view_projection(:, 4), real64)
        start = full(:, 1) * real(low(1), real64) + full(:, 2) * real(low(2), real64) + full(:, 3) * real(low(3), real64) &
                + full(:, 4)
        do axis = 1, 3
            edge(:, axis) = full(:, axis) * (real(high(axis), real64) - real(low(axis), real64))
        end do
        left = NOWHERE
        right = -NOWHERE
        top = NOWHERE
        bottom = -NOWHERE
        closest = 0.0_real64
        do k = 0, 7
            clip = start
            if (btest(k, 0)) clip = clip + edge(:, 1)
            if (btest(k, 1)) clip = clip + edge(:, 2)
            if (btest(k, 2)) clip = clip + edge(:, 3)
            ! Vor oder auf der Nah-Ebene (Tiefe 0), oder keine Zahl: nicht zu beurteilen, also sichtbar.
            if (.not. (clip(3) > 0.0_real64 .and. clip(4) > 0.0_real64)) return
            inverse = 1.0_real64 / clip(4)
            x = clip(1) * inverse
            y = clip(2) * inverse
            left = min(left, x)
            right = max(right, x)
            top = min(top, -y)
            bottom = max(bottom, -y)
            closest = max(closest, inverse)
        end do
        ! In Felder ab 0, mit Bruchteil.
        left = (0.5_real64 + 0.5_real64 * left) * real(DEPTH_COLUMNS, real64)
        right = (0.5_real64 + 0.5_real64 * right) * real(DEPTH_COLUMNS, real64)
        top = (0.5_real64 + 0.5_real64 * top) * real(DEPTH_ROWS, real64)
        bottom = (0.5_real64 + 0.5_real64 * bottom) * real(DEPTH_ROWS, real64)
        if (.not. (abs(left) < 1.0e9_real64 .and. abs(right) < 1.0e9_real64 .and. abs(top) < 1.0e9_real64 &
                   .and. abs(bottom) < 1.0e9_real64)) return
        ! Die Größe S der Glieder von clip.w (siehe Kopf), nur mit Vorbehalt gebraucht: je Achse der Welt der größte
        ! Betrag über den Quader (Mitte plus halbe Ausdehnung), das ist mindestens so viel wie an jeder Ecke.
        reach = 0.0_real64
        if (self%slack > 0.0_c_float) then
            middle = 0.5_real64 * (real(low, real64) + real(high, real64))
            half = 0.5_real64 * (real(high, real64) - real(low, real64))
            reach = abs(real(view_projection(4, 4), real64))
            do axis = 1, 3
                reach = reach + abs(real(view_projection(4, axis), real64)) &
                        * (abs(real(matrix(axis, 1), real64) * middle(1) + real(matrix(axis, 2), real64) * middle(2) &
                               + real(matrix(axis, 3), real64) * middle(3) + real(matrix(axis, 4), real64)) &
                           + abs(real(matrix(axis, 1), real64) * half(1)) + abs(real(matrix(axis, 2), real64) * half(2)) &
                           + abs(real(matrix(axis, 3), real64) * half(3)))
            end do
        end if
        ! Die größte Nähe einer Ecke, aufgerundet abgelegt.
        found%closest = real(closest, c_float)
        if (real(found%closest, real64) < closest) found%closest = nearest(found%closest, 1.0_c_float)
        ! Der Vorbehalt für die Tiefe der Karte, als Anteil der Nähe: für den Prüfling und, mit derselben Größe S,
        ! für das, was im Feld steht (es liegt zwischen Kamera und Prüfling).
        doubt = real(self%slack, real64) * reach
        found%doubt = real(doubt, c_float)
        ! Felder ab 0, nach außen gerundet und mit Rand; was über das Bild hinausragt, sieht ohnehin niemand.
        first_column = floor(left) - RIM
        last_column = floor(right) + RIM
        first_row = floor(top) - RIM
        last_row = floor(bottom) + RIM
        found%outcome = PROBE_OUTSIDE
        if (last_column < 0 .or. first_column >= DEPTH_COLUMNS .or. last_row < 0 .or. first_row >= DEPTH_ROWS) return
        first_column = max(first_column, 0)
        last_column = min(last_column, DEPTH_COLUMNS - 1)
        first_row = max(first_row, 0)
        last_row = min(last_row, DEPTH_ROWS - 1)
        ! Die feinste Stufe, in der das Rechteck höchstens PROBE_FIELDS Felder je Richtung deckt.
        level = 1
        do while (level < LEVELS)
            if (last_column - first_column < PROBE_FIELDS .and. last_row - first_row < PROBE_FIELDS) exit
            level = level + 1
            first_column = first_column / 2
            last_column = last_column / 2
            first_row = first_row / 2
            last_row = last_row / 2
        end do
        found%level = level
        found%first_column = first_column
        found%last_column = last_column
        found%first_row = first_row
        found%last_row = last_row
        columns = DEPTH_COLUMNS / 2**(level - 1)
        needed = closest * (1.0_real64 + real(CLOSER, real64)) * (1.0_real64 + doubt)
        weakest = huge(1.0_c_float)
        found%outcome = PROBE_HIDDEN
        do row = first_row, last_row
            base = self%first(level) + row * columns + 1
            do column = first_column, last_column
                ! So gefragt, dass auch ein Feld ohne brauchbare Zahl den Prüfling sichtbar lässt (und einer, dessen
                ! Vorbehalt 1 erreicht, nie verdeckt heißt).
                if (.not. real(self%nearness(base + column), real64) * (1.0_real64 - doubt) > needed) found%outcome = PROBE_OPEN
                weakest = min(weakest, self%nearness(base + column))
            end do
        end do
        found%weakest = weakest
    end function probe

end module occlusion
