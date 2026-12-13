! Formen der Zeichenliste der Oberfläche als Exemplare: Jedes Rechteck, jeder Schatten, jedes Bild, jede 9-Slice-Fläche,
! jedes Zeichen, jede Strecke und jedes Dreieck ist ein Exemplar zu UI_FLOATS Zahlen, das shaders/ui.vert über ein
! festes Viereck (sechs Eckpunkte, Instancing) aufspannt und shaders/ui.frag als Form mit glatter Kante zeichnet. Hier
! entstehen die Exemplare aus Lage und Pinsel (ui_pen), ohne GPU; ui_draw.f90 führt sie in Abschnitten.
!
! Aufbau eines Exemplars (Stellen AT_*, je vier Zahlen; Längen in Einheiten der Zeichenfläche oder, mit FLAG_PIXELS,
! in Bildpunkten des Ziels):
!   AT_GEOMETRY  Rechteck als Ecken x0, y0, x1, y1 (Rechteck, Schatten, Bild, 9-Slice, Zeichen), Strecke von (x0, y0)
!                nach (x1, y1), die ersten beiden Ecken eines Dreiecks
!   AT_SOURCE    Bild und 9-Slice: Ausschnitt der Quelle in Bildpunkten (x, y, Breite, Höhe; Breite 0: ganz);
!                Zeichen: Ecken im Atlas (u0, v0, u1, v1); Dreieck: dritte Ecke; Rechteck: Kante (Anteil oben,
!                Anteil unten, Breite in dp, frei)
!   AT_EXTRA     Rechteck, Schatten, Bild: Eckradien links oben, rechts oben, rechts unten, links unten;
!                9-Slice: Ränder der Quelle in Bildpunkten (links, oben, rechts, unten);
!                Zeichen mit FLAG_CLAMP: Ausschnitt in Bildpunkten, auf den die Abtastung geklemmt wird;
!                Zeichen mit FLAG_DARKENED: Stärke des Darkenings (1 dunkle Tinte bis 1/3 helle, type_faces)
!                Zeichen mit FLAG_SDF: Reichweite R des Felds in Texeln, Gewicht als Verschiebung in Texeln, Art des
!                Effekts (TEXT_EFFECT_*) und sein Maß in Texeln (Umrissbreite, Weichheit oder Leuchtreichweite)
!   AT_CLIP      Ausschnitt x, y, Breite, Höhe; Breite 0: keiner
!   AT_FILL      Farbe (linear) und Deckkraft; tönt Bilder und Zeichen
!   AT_BORDER    Farbe des Rands; bei einem SDF-Zeichen die Farbe des Umrisses; bei einem Symbol mit Schatten im
!                hellen Thema die Faktoren shade-mid, shade-low und die Schattenmaske (sonst 0)
!   (Verlauf: Quelle 4, Params 2 und 4 beim Rechteck; Fase SHAPE_SIDES: Quelle = links, rechts, Breite; Eckwinkel
!   SHAPE_CORNERS: Rand = Stärke, Maß = Länge; Form SHAPE_FORM: Quelle = Art, Merkmale, Einrückung, Maß = Strich)
!   AT_PARAMS    Breite des Rands, ein Maß der Form (Schatten: Weichheit; Strecke: Breite; 9-Slice: Maßstab der
!                Ränder), Art mit Merkmalen (SHAPE_* + FLAG_*), frei
module ui_shapes
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_null_ptr, c_ptr
    use :: type_faces, only: type_face, utf8_to_codes, utf8_to_latin1, kerning_of, shown_index, face_advance, &
                             darken_strength, sdf_weight_texels, sdf_length_texels, LINE_FEED, QUESTION_MARK, ATLAS_COLUMNS, &
                             ATLAS_ROWS, FIRST_CODE, GLYPH_ASPECT, builtin_block, face_block, rotated_rect, TEXT_ROTATE_NONE, &
                             TEXT_ROTATE_CCW, TEXT_ROTATE_CW
    implicit none
    private

    public :: ui_pen, ui_run, ui_batch, emit_rect, emit_line, emit_triangle, emit_text, emit_symbol, emit_blank, &
              emit_cell_glyph, face_metrics, add_run, emit_decor, emit_form, line_rect, form_kind

    ! Wie ein Bild gelesen wird (gleich den Nummern der Textschicht, text_overlay.f90 reicht sie weiter).
    integer, parameter, public :: FILTER_SMOOTH = 0, FILTER_SHARP = 1, FILTER_PIXEL = 2
    ! Mischart einer Form. 0 normal (Quelle mal Deckkraft über dem Ziel), 1 additiv (Ziel + Quelle mal
    ! Deckkraft), 2 multiplikativ (Ziel mal Quelle). Gemischt wird im sRGB-Ziel, also linear. Dieselben Nummern gelten
    ! für Kästen und Zeichnungen (ui_draw).
    integer, parameter, public :: BLEND_NORMAL = 0, BLEND_ADD = 1, BLEND_MULTIPLY = 2
    ! Vormultipliziert (Quelle plus Ziel mal eins minus Deckkraft), nur intern für Kästen mit dem Bild einer Bühne;
    ! kein Skript setzt sie.
    integer, parameter, public :: BLEND_PREMULTIPLIED = 3

    integer, parameter, public :: UI_FLOATS = 28
    integer, parameter, public :: AT_GEOMETRY = 1, AT_SOURCE = 5, AT_EXTRA = 9, AT_CLIP = 13, AT_FILL = 17, &
                                  AT_BORDER = 21, AT_PARAMS = 25
    ! Arten der Exemplare (in shaders/ui.frag dieselben Zahlen) und Merkmale, die dazu addiert werden.
    integer, parameter, public :: SHAPE_RECT = 1, SHAPE_SHADOW = 2, SHAPE_IMAGE = 3, SHAPE_SLICE = 4, SHAPE_GLYPH = 5, &
                                  SHAPE_PICTURE_GLYPH = 6, SHAPE_LINE = 7, SHAPE_TRIANGLE = 8, SHAPE_SYMBOL = 9
    ! Schattenton: Grenze der relativen Leuchtdichte (linear) einer Tönung, unter der Schatten abdunkeln (halbe
    ! Leuchtdichte der hellen Fläche).
    real(c_float), parameter, public :: SHADE_INK_LIMIT = 0.4_c_float
    ! Seitenbänder (Fase) und Eckwinkel liegen als eigenes Exemplar über dem Rechteck, die kleinen Formen (Dreiecke,
    ! Haken) sind ein eigenes Exemplar.
    integer, parameter, public :: SHAPE_SIDES = 10, SHAPE_CORNERS = 11, SHAPE_FORM = 12
    ! Kleine Formen (pen%form): 0 keine, 1 bis 4 Dreieck mit der Spitze nach links, rechts, unten, oben, 5 Haken.
    integer, parameter, public :: FORM_NONE = 0, FORM_LEFT = 1, FORM_RIGHT = 2, FORM_DOWN = 3, FORM_UP = 4, FORM_CHECK = 5
    integer, parameter, public :: FLAG_PIXELS = 16, FLAG_SNAP = 32, FLAG_CLAMP = 64, FLAG_COLORED = 128, &
                                  FLAG_DARKENED = 256
    ! Zeichen einer SDF-Schrift (type_face%sdf); der Shader rechnet die Deckung aus dem Abstandsfeld.
    integer, parameter, public :: FLAG_SDF = 512
    ! Zeichen um 90° gedreht (AT_GEOMETRY ist dann das umschließende Rechteck des gedrehten Zeichens; der
    ! Vertex-Shader ordnet die Ecken um, die Texturkoordinaten bleiben an ihren Ecken). In shaders/ui.vert gleich.
    integer, parameter, public :: FLAG_ROTATE_CCW = 1024, FLAG_ROTATE_CW = 2048
    ! Längen in Einheiten der 720 hohen Zeichenfläche, unabhängig von der Einheit der Oberfläche.
    integer, parameter, public :: FLAG_CANVAS = 4096
    integer, parameter, public :: UNITS_UI = 0, UNITS_PIXELS = 1, UNITS_CANVAS = 2
    ! Art eines Text-Effekts im Exemplar (AT_EXTRA + 2). Schatten und Leuchten sind ein eigenes Exemplar unter
    ! dem Text, der Umriss liegt im Exemplar der Füllung (Maß in AT_EXTRA + 3, Farbe in AT_BORDER).
    integer, parameter, public :: TEXT_EFFECT_NONE = 0, TEXT_EFFECT_SHADOW = 1, TEXT_EFFECT_GLOW = 2

    ! Was eine Form außer ihrer Lage braucht. Kästen tragen je einen, Zeichnungen einen, der sich zwischen den Formen
    ! ändern lässt. Farben linear; Längen in den Einheiten der Form.
    type :: ui_pen
        real(c_float) :: color(4) = 1.0_c_float
        real(c_float) :: border_color(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        real(c_float) :: border_width = 0.0_c_float
        real(c_float) :: radius(4) = 0.0_c_float            ! links oben, rechts oben, rechts unten, links unten
        real(c_float) :: shadow(4) = 0.0_c_float            ! Versatz x, y, Weichheit, Ausdehnung
        real(c_float) :: shadow_color(4) = 0.0_c_float      ! Deckkraft 0: kein Schatten
        ! Kante eines Rechtecks (Thema „Tiefe“): oben und unten je ein Anteil Richtung Weiß (positiv) oder Schwarz
        ! (negativ), Breite in dp. Der Fragment-Shader zeichnet die Bänder innerhalb der Füllung; ohne Anteile oder
        ! Breite gibt es keine. Der Platz AT_SOURCE ist bei einem Rechteck ohne Bild sonst unbenutzt.
        real(c_float) :: edge(4) = 0.0_c_float
        ! Verlauf der Füllung: Anteil oben, Anteil unten (Faktor 1 + Anteil auf die dargestellte Helligkeit, also
        ! sRGB), Zeilen in dp, über die er läuft (0: die ganze innere Höhe; darunter bleibt der untere Anteil), frei.
        ! Der Shader trägt die drei Zahlen in den freien Plätzen des Rechtecks; ohne Anteile kein Verlauf.
        real(c_float) :: gradient(4) = 0.0_c_float
        ! Fase: Anteil links und rechts Richtung Weiß (positiv) oder Schwarz (negativ), Breite in dp; als eigenes
        ! Exemplar über dem Rechteck (SHAPE_SIDES), sonst wie die Kante oben und unten.
        real(c_float) :: bevel(4) = 0.0_c_float
        ! Eckwinkel: Länge und Stärke in dp, dazu die Farbe; vier Winkel an den Ecken des Rechtecks als eigenes
        ! Exemplar (SHAPE_CORNERS). Länge 0: keine.
        real(c_float) :: corners(4) = 0.0_c_float
        real(c_float) :: corner_color(4) = 1.0_c_float
        ! Linie: Breite in dp; das Rechteck wird auf einen Streifen dieser Breite in der Mitte seiner kurzen
        ! Seite gekürzt (Teiler: Trefferzone breit, gezeichnet schmal). 0: ganzes Rechteck.
        real(c_float) :: line = 0.0_c_float
        ! Kleine Form: Art FORM_*, Umriss statt Füllung, harte Kante (ein Bildpunkt ganz oder gar nicht), Einrückung
        ! der Spitze in dp und Strichstärke in dp (0: 1, beim Haken 1,5).
        integer :: form = 0
        logical :: form_outline = .false., form_hard = .false.
        real(c_float) :: form_inset = 0.0_c_float, form_stroke = 0.0_c_float
        integer :: drawing_image = 0, file_image = 0
        type(c_ptr) :: image = c_null_ptr
        ! Symbol aus dem Symbolatlas. uv ist der Ausschnitt in seiner Seite; colored sagt, ob die Seite feste
        ! Farben trägt (dann tönt die Füllfarbe sie, sonst ist sie die Farbe der Deckung).
        type(c_ptr) :: symbol_texture = c_null_ptr
        real(c_float) :: symbol_uv(4) = 0.0_c_float
        logical :: symbol_colored = .false.
        ! Stufen eines einfarbigen Symbols: Deckkraft der 70-%- und der 40-%-Stufe der Datei und, mit 1 an dritter
        ! Stelle, die einfarbige Fassung für die volle Akzentfläche. Das Thema setzt sie (engine.set-symbol-stages,
        ! Stileigenschaft 23); die Vorgabe sind die Stufen der Datei.
        real(c_float) :: symbol_stages(3) = [0.7_c_float, 0.4_c_float, 0.0_c_float]
        integer :: symbol_size = 0                          ! Pixelgröße der Seite (für die Neuanlage nach einem Formatwechsel)
        ! Schattenton: Kanäle mit Schatten (symbol_entry%shade_mask, hängt an der Rastergröße) und
        ! die Faktoren des Themas auf die Tönung für Schatten der 70-%- und der 40-%-Stufe; 0 heißt: Schatten wie
        ! Nebenteil (dunkles Thema, Vorgabe).
        integer :: symbol_shade_mask = 0
        real(c_float) :: symbol_shade(2) = 0.0_c_float
        ! Name des Symbols, wie das Skript ihn gab (ohne Endung oder als Pfad): Ein Wechsel der hellen/dunklen
        ! Fassung löst ihn neu auf (api_boxes).
        character(len=:), allocatable :: symbol_name
        real(c_float) :: region(4) = 0.0_c_float            ! Ausschnitt der Quelle in Bildpunkten; Breite 0: ganz
        real(c_float) :: slice(4) = 0.0_c_float             ! Ränder für 9-Slice in Bildpunkten der Quelle; 0: keins
        real(c_float) :: slice_scale = 1.0_c_float          ! Ränder im Ziel: Rand der Quelle mal diesem Maß
        integer :: filter = FILTER_SMOOTH
        integer :: font = 0                                 ! 0: die eingebaute Schrift
        real(c_float) :: size = 28.0_c_float                ! Zeilenhöhe
        ! Gewicht des Texts in Geviert, nur bei einer SDF-Schrift (positiv fetter, negativ dünner; 0 wie
        ! gezeichnet). Bei anderen Schriften ohne Wirkung.
        real(c_float) :: text_weight = 0.0_c_float
        ! Drehung des Texts um 90° (TEXT_ROTATE_*); (x, y) bleibt die linke obere Ecke des gedrehten Blocks.
        integer :: rotation = TEXT_ROTATE_NONE
        ! Effekte des Texts, nur bei einer SDF-Schrift; Maße in Zeilenhöhen wie die Textgröße (`size`). Der
        ! Umriss liegt außen um die Füllung (Breite, Farbe), Schatten und Leuchten sind ein Exemplar unter dem Text.
        real(c_float) :: text_outline = 0.0_c_float
        real(c_float) :: text_outline_color(4) = 0.0_c_float
        real(c_float) :: text_shadow(3) = 0.0_c_float       ! Versatz x, y und Weichheit (Zeilenhöhen)
        real(c_float) :: text_shadow_color(4) = 0.0_c_float ! Deckkraft 0: kein Schatten
        real(c_float) :: text_glow = 0.0_c_float            ! Reichweite außen (Zeilenhöhen)
        real(c_float) :: text_glow_color(4) = 0.0_c_float   ! Deckkraft 0: kein Leuchten
        real(c_float) :: clip(4) = 0.0_c_float
        ! Einheit der Längen: UNITS_UI die der Oberfläche (set-ui-units), UNITS_PIXELS Bildpunkte des Ziels,
        ! UNITS_CANVAS immer die 720 hohe Zeichenfläche (auch wenn die Oberfläche in dp rechnet).
        integer :: units = UNITS_UI
        logical :: snap = .true.                            ! Kanten von Rechtecken auf ganze Bildpunkte
        integer :: blend = BLEND_NORMAL                     ! BLEND_NORMAL, BLEND_ADD oder BLEND_MULTIPLY
    end type ui_pen

    ! Ein Stück aufeinanderfolgender Exemplare, das mit einer Textur, einem Filter und einer Mischart in einem Aufruf
    ! gezeichnet wird. Formen ohne Bild (Rechteck, Schatten, Strecke, Dreieck) brauchen keine Textur und schließen an
    ! jedes Stück an; texture bleibt c_null_ptr, solange keine Form des Stücks eine braucht. Die Mischart gehört zum
    ! Stück, weil sie beim Zeichnen die Pipeline wählt: Sie trennt auch Formen ohne Bild.
    type :: ui_run
        integer :: first = 0                                ! ab 0, im Abschnitt
        integer :: count = 0
        type(c_ptr) :: texture = c_null_ptr
        integer :: filter = FILTER_SMOOTH
        integer :: blend = BLEND_NORMAL
        integer :: drawing_image = 0, file_image = 0
    end type ui_run

    ! Wachsende Folge von Exemplaren mit ihren Stücken.
    type :: ui_batch
        real(c_float), allocatable :: data(:, :)
        integer :: count = 0
        type(ui_run), allocatable :: runs(:)
        integer :: run_count = 0
    contains
        procedure :: reset => batch_reset
        procedure :: reserve => batch_reserve
    end type ui_batch

contains

    subroutine batch_reset(self)
        class(ui_batch), intent(inout) :: self

        self%count = 0
        self%run_count = 0
    end subroutine batch_reset

    ! Platz für n weitere Exemplare; wächst durch Verdoppeln.
    subroutine batch_reserve(self, n)
        class(ui_batch), intent(inout) :: self
        integer, intent(in) :: n

        real(c_float), allocatable :: grown(:, :)
        integer :: wanted

        if (.not. allocated(self%data)) allocate (self%data(UI_FLOATS, max(64, n)))
        if (self%count + n <= size(self%data, 2)) return
        wanted = size(self%data, 2)
        do while (wanted < self%count + n)
            wanted = 2 * wanted
        end do
        allocate (grown(UI_FLOATS, wanted))
        grown(:, :self%count) = self%data(:, :self%count)
        call move_alloc(grown, self%data)
    end subroutine batch_reserve

    ! Meldet count Exemplare ab first (im Batch oder Abschnitt) für die Stücke an: Ohne Textur schließen sie an das
    ! letzte Stück an; mit Textur an eines ohne oder mit derselben Textur und demselben Filter, sonst beginnt ein neues.
    ! Eine andere Mischart beginnt immer ein neues Stück (beim Zeichnen wechselt dort die Pipeline).
    subroutine add_run(runs, run_count, first, count, texture, filter, blend, drawing_image, file_image)
        type(ui_run), allocatable, intent(inout) :: runs(:)
        integer, intent(inout) :: run_count
        integer, intent(in) :: first, count
        type(c_ptr), intent(in) :: texture
        integer, intent(in) :: filter
        integer, intent(in), optional :: blend, drawing_image, file_image

        type(ui_run), allocatable :: grown(:)
        logical :: joins
        integer :: wanted_blend, image, file

        if (count <= 0) return
        image = 0
        if (present(drawing_image)) image = drawing_image
        file = 0
        if (present(file_image)) file = file_image
        wanted_blend = BLEND_NORMAL
        if (present(blend)) wanted_blend = blend
        if (.not. allocated(runs)) allocate (runs(8))
        if (run_count > 0) then
            associate (last => runs(run_count))
                joins = last%first + last%count == first .and. last%blend == wanted_blend .and. last%file_image == file
                ! Eigene Bilder bilden eigene Stücke. Bei Freigabe kann der Zeichner genau
                ! dieses Stück überspringen, ohne benachbarte Formen auszublenden.
                if (image /= 0 .or. last%drawing_image /= 0) then
                    joins = joins .and. image == last%drawing_image .and. filter == last%filter
                end if
                if (joins .and. c_associated(texture)) then
                    if (c_associated(last%texture)) then
                        joins = c_associated(last%texture, texture) .and. last%filter == filter
                    end if
                end if
                if (joins) then
                    if (c_associated(texture) .and. .not. c_associated(last%texture)) then
                        last%texture = texture
                        last%filter = filter
                    end if
                    last%count = last%count + count
                    return
                end if
            end associate
        end if
        if (run_count == size(runs)) then
            allocate (grown(2 * size(runs)))
            grown(:run_count) = runs(:run_count)
            call move_alloc(grown, runs)
        end if
        run_count = run_count + 1
        runs(run_count) = ui_run(first, count, texture, &
                                 merge(filter, FILTER_SMOOTH, c_associated(texture) .or. image /= 0), wanted_blend, image, file)
    end subroutine add_run

    ! Art mit Merkmalen als Zahl für AT_PARAMS + 2.
    pure function shape_code(shape, pen, snap) result(code)
        integer, intent(in) :: shape
        type(ui_pen), intent(in) :: pen
        logical, intent(in) :: snap
        real(c_float) :: code

        integer :: value

        value = shape
        if (pen%units == UNITS_PIXELS) value = value + FLAG_PIXELS
        if (pen%units == UNITS_CANVAS) value = value + FLAG_CANVAS
        if (snap .and. pen%snap) value = value + FLAG_SNAP
        code = real(value, c_float)
    end function shape_code

    ! Hängt ein Exemplar an, ohne es für die Stücke anzumelden (Zeichen eines Texts melden sich am Ende zusammen an).
    subroutine push_plain(batch, values)
        type(ui_batch), intent(inout) :: batch
        real(c_float), intent(in) :: values(UI_FLOATS)

        call batch%reserve(1)
        batch%count = batch%count + 1
        batch%data(:, batch%count) = values
    end subroutine push_plain

    ! Hängt ein Exemplar an; die Textur meldet es für die Stücke an.
    subroutine push(batch, values, texture, filter, blend, drawing_image, file_image)
        type(ui_batch), intent(inout) :: batch
        real(c_float), intent(in) :: values(UI_FLOATS)
        type(c_ptr), intent(in) :: texture
        integer, intent(in) :: filter
        integer, intent(in), optional :: blend, drawing_image, file_image

        call batch%reserve(1)
        batch%count = batch%count + 1
        batch%data(:, batch%count) = values
        call add_run(batch%runs, batch%run_count, batch%count - 1, 1, texture, filter, blend, drawing_image, file_image)
    end subroutine push

    ! Ein Rechteck x, y, Breite, Höhe mit dem Pinsel: vorher sein Schatten, wenn der Pinsel einen hat; mit Bild ein
    ! Bild (mit 9-Slice, wenn Ränder gesetzt sind). Ein Rechteck ohne Fläche ergibt nichts.
    subroutine emit_rect(batch, pen, x, y, width, height)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        real(c_float) :: values(UI_FLOATS), spread, radius(4)

        if (.not. (width > 0.0_c_float .and. height > 0.0_c_float)) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        if (pen%shadow_color(4) > 0.0_c_float) then
            spread = pen%shadow(4)
            radius = max(pen%radius + spread, 0.0_c_float)
            values = 0.0_c_float
            values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x + pen%shadow(1) - spread, y + pen%shadow(2) - spread, &
                                                   x + width + pen%shadow(1) + spread, y + height + pen%shadow(2) + spread]
            values(AT_EXTRA:AT_EXTRA + 3) = radius
            values(AT_CLIP:AT_CLIP + 3) = pen%clip
            values(AT_FILL:AT_FILL + 3) = pen%shadow_color
            values(AT_PARAMS + 1) = max(pen%shadow(3), 0.0_c_float)
            values(AT_PARAMS + 2) = shape_code(SHAPE_SHADOW, pen, .false.)
            call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
        end if
        values = 0.0_c_float
        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + width, y + height]
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_BORDER:AT_BORDER + 3) = pen%border_color
        values(AT_PARAMS) = max(pen%border_width, 0.0_c_float)
        if (.not. c_associated(pen%image) .and. pen%drawing_image == 0) then
            values(AT_EXTRA:AT_EXTRA + 3) = max(pen%radius, 0.0_c_float)
            values(AT_SOURCE:AT_SOURCE + 3) = pen%edge
            ! Verlauf in den freien Plätzen (Kante: Quelle 4; Rechteck: Maß und freie Stelle der Params).
            values(AT_SOURCE + 3) = pen%gradient(1)
            values(AT_PARAMS + 1) = pen%gradient(2)
            values(AT_PARAMS + 3) = max(pen%gradient(3), 0.0_c_float)
            values(AT_PARAMS + 2) = shape_code(SHAPE_RECT, pen, .true.)
            call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
        else if (any(pen%slice > 0.0_c_float)) then
            values(AT_SOURCE:AT_SOURCE + 3) = pen%region
            values(AT_EXTRA:AT_EXTRA + 3) = max(pen%slice, 0.0_c_float)
            values(AT_PARAMS + 1) = max(pen%slice_scale, 0.0_c_float)
            values(AT_PARAMS + 2) = shape_code(SHAPE_SLICE, pen, .true.)
            call push(batch, values, pen%image, pen%filter, pen%blend, pen%drawing_image, pen%file_image)
        else
            values(AT_SOURCE:AT_SOURCE + 3) = pen%region
            values(AT_EXTRA:AT_EXTRA + 3) = max(pen%radius, 0.0_c_float)
            values(AT_PARAMS + 2) = shape_code(SHAPE_IMAGE, pen, .true.)
            call push(batch, values, pen%image, pen%filter, pen%blend, pen%drawing_image, pen%file_image)
        end if
    end subroutine emit_rect

    ! Kürzt das Rechteck auf eine Linie der Breite line (dp) in der Mitte seiner kurzen Seite, wie ein Teiler:
    ! Die Trefferzone bleibt breit, gezeichnet wird ein schmaler Streifen. Beginn = (Breite - Linie + 1) / 2 abgerundet,
    ! bei Breite 7 und Linie 1 also 3 (floor(7 / 2)). Ein Quadrat oder line <= 0 bleibt, wie es war.
    pure subroutine line_rect(line, x, y, width, height)
        real(c_float), intent(in) :: line
        real(c_float), intent(inout) :: x, y, width, height

        real(c_float) :: shift

        if (.not. (line > 0.0_c_float)) return
        if (width < height) then
            if (line >= width) return
            shift = floor((width - line + 1.0_c_float) * 0.5_c_float)
            x = x + shift
            width = line
        else if (height < width) then
            if (line >= height) return
            shift = floor((height - line + 1.0_c_float) * 0.5_c_float)
            y = y + shift
            height = line
        end if
    end subroutine line_rect

    ! Seitenbänder (Fase) und Eckwinkel eines Rechtecks als Exemplare über dem Rechteck (nach emit_rect aufrufen, mit
    ! demselben Rechteck). Ohne Anteile und ohne Länge entsteht nichts.
    subroutine emit_decor(batch, pen, x, y, width, height)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        real(c_float) :: values(UI_FLOATS)

        if (.not. (width > 0.0_c_float .and. height > 0.0_c_float)) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        if (pen%bevel(3) > 0.0_c_float .and. (pen%bevel(1) /= 0.0_c_float .or. pen%bevel(2) /= 0.0_c_float)) then
            values = 0.0_c_float
            values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + width, y + height]
            values(AT_SOURCE:AT_SOURCE + 2) = pen%bevel(1:3)
            values(AT_EXTRA:AT_EXTRA + 3) = max(pen%radius, 0.0_c_float)
            values(AT_CLIP:AT_CLIP + 3) = pen%clip
            values(AT_PARAMS) = max(pen%border_width, 0.0_c_float)
            values(AT_PARAMS + 2) = shape_code(SHAPE_SIDES, pen, .true.)
            call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
        end if
        if (pen%corners(1) > 0.0_c_float .and. pen%corners(2) > 0.0_c_float .and. pen%corner_color(4) > 0.0_c_float) then
            values = 0.0_c_float
            values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + width, y + height]
            values(AT_CLIP:AT_CLIP + 3) = pen%clip
            values(AT_FILL:AT_FILL + 3) = pen%corner_color
            values(AT_PARAMS) = pen%corners(2)
            values(AT_PARAMS + 1) = pen%corners(1)
            values(AT_PARAMS + 2) = shape_code(SHAPE_CORNERS, pen, .true.)
            call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
        end if
    end subroutine emit_decor

    ! Eine kleine Form (Dreieck links, rechts, ab, auf; Haken) im Rechteck x, y, Breite, Höhe in der Farbe des
    ! Pinsels. Die Kanten liegen auf ganzen Bildpunkten (Rechteck gerundet), die Form selbst ist ein Abstandsfeld, das
    ! der Shader je Bildpunkt achtfach je Richtung abtastet (Flächendeckung); mit pen%form_hard gilt ein Bildpunkt ganz
    ! oder gar nicht (Deckung ab 50 %), also reine Pixelgrafik.
    subroutine emit_form(batch, pen, x, y, width, height)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        real(c_float) :: values(UI_FLOATS)

        if (pen%form < FORM_LEFT .or. pen%form > FORM_CHECK) return
        if (.not. (width > 0.0_c_float .and. height > 0.0_c_float)) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        values = 0.0_c_float
        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + width, y + height]
        values(AT_SOURCE) = real(pen%form, c_float)
        values(AT_SOURCE + 1) = real(merge(1, 0, pen%form_outline) + merge(2, 0, pen%form_hard), c_float)
        values(AT_SOURCE + 2) = max(pen%form_inset, 0.0_c_float)
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_PARAMS + 1) = max(pen%form_stroke, 0.0_c_float)
        values(AT_PARAMS + 2) = shape_code(SHAPE_FORM, pen, .true.)
        call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
    end subroutine emit_form

    ! Art einer kleinen Form aus ihrem Namen (triangle-left, -right, -down, -up, check); 0, wenn es sie nicht gibt.
    pure function form_kind(name) result(kind)
        character(len=*), intent(in) :: name
        integer :: kind

        select case (trim(name))
        case ('triangle-left')
            kind = FORM_LEFT
        case ('triangle-right')
            kind = FORM_RIGHT
        case ('triangle-down')
            kind = FORM_DOWN
        case ('triangle-up')
            kind = FORM_UP
        case ('check')
            kind = FORM_CHECK
        case default
            kind = FORM_NONE
        end select
    end function form_kind

    ! Eine Strecke von (x0, y0) nach (x1, y1), width breit, mit runden Enden und glatter Kante.
    subroutine emit_line(batch, pen, x0, y0, x1, y1, width)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x0, y0, x1, y1, width

        real(c_float) :: values(UI_FLOATS)

        if (.not. (width > 0.0_c_float)) return
        if (.not. all(abs([x0, y0, x1, y1, width]) <= huge(x0))) return
        values = 0.0_c_float
        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x0, y0, x1, y1]
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_PARAMS + 1) = width
        values(AT_PARAMS + 2) = shape_code(SHAPE_LINE, pen, .false.)
        call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
    end subroutine emit_line

    ! Ein Dreieck aus drei Ecken (x, y je Ecke), gefüllt, mit dem Rand des Pinsels nach innen.
    subroutine emit_triangle(batch, pen, corners)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: corners(6)

        real(c_float) :: values(UI_FLOATS)

        if (.not. all(abs(corners) <= huge(corners))) return
        values = 0.0_c_float
        values(AT_GEOMETRY:AT_GEOMETRY + 3) = corners(1:4)
        values(AT_SOURCE:AT_SOURCE + 1) = corners(5:6)
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_BORDER:AT_BORDER + 3) = pen%border_color
        values(AT_PARAMS) = max(pen%border_width, 0.0_c_float)
        values(AT_PARAMS + 2) = shape_code(SHAPE_TRIANGLE, pen, .false.)
        call push(batch, values, c_null_ptr, FILTER_SMOOTH, pen%blend)
    end subroutine emit_triangle

    ! Ein Symbol aus dem Symbolatlas in das Rechteck x, y, Breite, Höhe. Die Füllfarbe tönt die Deckung eines
    ! einfarbigen Symbols; ein mehrfarbiges trägt seine Farben selbst und wird mit ihr multipliziert (weiß: unverändert).
    subroutine emit_symbol(batch, pen, x, y, width, height)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        real(c_float) :: values(UI_FLOATS)
        integer :: mask

        if (.not. c_associated(pen%symbol_texture)) return
        if (.not. (width > 0.0_c_float .and. height > 0.0_c_float)) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        if (.not. all(abs(pen%symbol_uv) <= huge(x))) return
        values = 0.0_c_float
        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + width, y + height]
        values(AT_SOURCE:AT_SOURCE + 3) = pen%symbol_uv
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_EXTRA:AT_EXTRA + 2) = pen%symbol_stages
        ! Rastergröße des Eintrags im Atlas: ui.vert zeichnet das Symbol in genau dieser Größe auf ganzen Bildpunkten
        ! (mittig im Rechteck), damit jeder Bildpunkt des Atlas 1:1 abgetastet wird.
        values(AT_EXTRA + 3) = real(pen%symbol_size, c_float)
        ! Schattenton: nur mit Faktoren des Themas, einer Maske und einer dunklen Tönung. Die Richtung folgt der Tinte:
        ! Dunkle Tinte steht auf hellem Grund, dort dunkelt der Schatten ab; helle Tinte (auf dunklem Grund) behält die
        ! Deckung wie im dunklen Thema. Ohne die drei bleibt AT_BORDER 0.
        ! Nur Kanäle, deren Faktor gesetzt ist: Ein Faktor 0 heißt Schatten wie Nebenteil (nicht schwarz).
        if (.not. pen%symbol_colored) then
            mask = pen%symbol_shade_mask
            if (.not. (pen%symbol_shade(1) > 0.0_c_float)) mask = iand(mask, not(1))
            if (.not. (pen%symbol_shade(2) > 0.0_c_float)) mask = iand(mask, not(2))
            if (mask > 0) then
                if (tint_luminance(pen%color) < SHADE_INK_LIMIT) &
                    values(AT_BORDER:AT_BORDER + 2) = [pen%symbol_shade, real(mask, c_float)]
            end if
        end if
        values(AT_PARAMS + 2) = shape_code(SHAPE_SYMBOL, pen, .false.)
        if (pen%symbol_colored) values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_COLORED, c_float)
        call push(batch, values, pen%symbol_texture, FILTER_SMOOTH, pen%blend)
    end subroutine emit_symbol

    ! Relative Leuchtdichte (linear) einer Tönung, wie ui.frag sie nimmt: auf den hellsten Kanal 1 bezogen, wenn ein
    ! Kanal über 1 liegt.
    pure function tint_luminance(color) result(luminance)
        real(c_float), intent(in) :: color(4)
        real(c_float) :: luminance

        luminance = dot_product(color(1:3), [0.2126_c_float, 0.7152_c_float, 0.0722_c_float]) &
                    / max(1.0_c_float, maxval(color(1:3)))
    end function tint_luminance

    ! Text (UTF-8) mit der linken oberen Ecke der ersten Zeile bei (x, y), in Schrift und Zeilenhöhe des Pinsels: ein
    ! Exemplar je Zeichen mit Bild. Die Lage jedes Zeichens rechnet genau wie layout_text und layout_face der
    ! Textschicht (dieselben Ausdrücke in derselben Folge), damit Kasten und Beschriftung am selben Ort dieselben
    ! Bildpunkte decken. faces sind die Schriften ab Nummer 1; font_texture ist der Atlas der eingebauten Schrift.
    ! Eine Schrift, die es nicht gibt, ist die eingebaute.
    subroutine emit_text(batch, pen, faces, font_texture, x, y, text)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text

        if (.not. all(abs([x, y, pen%size]) <= huge(x))) return
        if (pen%font >= 1 .and. pen%font <= size(faces)) then
            call emit_face(batch, pen, faces(pen%font), x, y, utf8_to_codes(text))
        else
            call emit_builtin(batch, pen, font_texture, x, y, utf8_to_latin1(text))
        end if
    end subroutine emit_text

    subroutine emit_builtin(batch, pen, texture, x, y, codes)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        type(c_ptr), intent(in) :: texture
        real(c_float), intent(in) :: x, y
        integer, intent(in) :: codes(:)

        real(c_float) :: values(UI_FLOATS), pen_x, pen_y, advance, u, v, line
        real(c_float) :: block_width, block_height, x0, y0, x1, y1
        integer :: i, code, cell, first

        line = pen%size
        advance = line * GLYPH_ASPECT
        pen_x = x
        pen_y = y
        values = 0.0_c_float
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        values(AT_PARAMS + 2) = shape_code(SHAPE_GLYPH, pen, .false.)
        if (pen%rotation /= TEXT_ROTATE_NONE) then
            call builtin_block(codes, line, block_width, block_height)
            values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(rotation_flag(pen%rotation), c_float)
        end if
        call batch%reserve(size(codes))
        first = batch%count
        do i = 1, size(codes)
            code = codes(i)
            if (code == LINE_FEED) then
                pen_x = x
                pen_y = pen_y + line
                cycle
            end if
            ! Steuerzeichen haben kein Bild im Atlas; Leerzeichen rücken nur vor.
            if (code < FIRST_CODE .or. (code >= 127 .and. code < 160) .or. code > 255) code = QUESTION_MARK
            if (code /= FIRST_CODE .and. code /= 160) then
                cell = code - FIRST_CODE
                u = real(mod(cell, ATLAS_COLUMNS), c_float) / ATLAS_COLUMNS
                v = real(cell / ATLAS_COLUMNS, c_float) / ATLAS_ROWS
                if (pen%rotation == TEXT_ROTATE_NONE) then
                    values(AT_GEOMETRY:AT_GEOMETRY + 3) = [pen_x, pen_y, pen_x + 1.0_c_float * advance, &
                                                           pen_y + 1.0_c_float * line]
                else
                    ! Umschließendes Rechteck des gedrehten Zeichens; der Vertex-Shader ordnet die Ecken um.
                    call rotated_rect(pen%rotation, block_width, block_height, pen_x - x, pen_y - y, advance, line, &
                                      x0, y0, x1, y1)
                    values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x + x0, y + y0, x + x1, y + y1]
                end if
                values(AT_SOURCE:AT_SOURCE + 3) = [u, v, u + 1.0_c_float / ATLAS_COLUMNS, v + 1.0_c_float / ATLAS_ROWS]
                call push_plain(batch, values)
            end if
            pen_x = pen_x + advance
        end do
        call add_run(batch%runs, batch%run_count, first, batch%count - first, texture, FILTER_SMOOTH, pen%blend)
    end subroutine emit_builtin

    ! Merkmal der Drehung im Artfeld eines Zeichenexemplars (0 ohne Drehung).
    pure function rotation_flag(rotation) result(flag)
        integer, intent(in) :: rotation
        integer :: flag

        select case (rotation)
        case (TEXT_ROTATE_CCW)
            flag = FLAG_ROTATE_CCW
        case (TEXT_ROTATE_CW)
            flag = FLAG_ROTATE_CW
        case default
            flag = 0
        end select
    end function rotation_flag

    subroutine emit_face(batch, pen, face, x, y, codes)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        type(type_face), intent(in) :: face
        real(c_float), intent(in) :: x, y
        integer, intent(in) :: codes(:)

        real(c_float) :: weight, outline, blur, radius, shift(2)
        integer :: first

        ! Effekte gibt es nur bei einer SDF-Schrift; ohne Angabe bleibt es bei einem Durchgang. Alle Maße in
        ! Zeilenhöhen, in Texeln geklemmt: Umriss und Gewicht zusammen höchstens R, Weichheit und Leuchten je R.
        weight = 0.0_c_float
        outline = 0.0_c_float
        blur = 0.0_c_float
        radius = 0.0_c_float
        shift = 0.0_c_float
        if (face%sdf) then
            weight = sdf_weight_texels(face, pen%text_weight)
            if (pen%text_outline_color(4) > 0.0_c_float) then
                outline = min(max(sdf_length_texels(face, pen%text_outline), 0.0_c_float), &
                              max(face%sdf_range - max(weight, 0.0_c_float), 0.0_c_float))
            end if
            if (pen%text_shadow_color(4) > 0.0_c_float) then
                ! Die Rampe liegt zur Hälfte außen; damit sie im Feld ausläuft, höchstens 2 · (R − Gewicht), dazu R.
                blur = min(max(sdf_length_texels(face, pen%text_shadow(3)), 0.0_c_float), &
                           min(face%sdf_range, max(2.0_c_float * (face%sdf_range - max(weight, 0.0_c_float)), 0.0_c_float)))
                shift = pen%text_shadow(1:2) * pen%size
            end if
            if (pen%text_glow_color(4) > 0.0_c_float) then
                radius = min(max(sdf_length_texels(face, pen%text_glow), 0.0_c_float), &
                             max(face%sdf_range - max(weight, 0.0_c_float), 0.0_c_float))
            end if
        end if
        first = batch%count
        call batch%reserve(size(codes))
        ! Schatten und Leuchten liegen unter allen Zeichen des Texts, nicht je Zeichen unter dem nächsten.
        if (radius > 0.0_c_float) &
            call emit_face_pass(batch, pen, face, x, y, codes, TEXT_EFFECT_GLOW, radius, pen%text_glow_color, weight, &
                                [0.0_c_float, 0.0_c_float])
        if (face%sdf .and. pen%text_shadow_color(4) > 0.0_c_float) &
            call emit_face_pass(batch, pen, face, x, y, codes, TEXT_EFFECT_SHADOW, blur, pen%text_shadow_color, weight, &
                                shift)
        call emit_face_pass(batch, pen, face, x, y, codes, TEXT_EFFECT_NONE, outline, pen%color, weight, &
                            [0.0_c_float, 0.0_c_float])
        call add_run(batch%runs, batch%run_count, first, batch%count - first, face%texture, FILTER_SMOOTH, pen%blend)
    end subroutine emit_face

    ! Ein Durchgang über die Zeichen eines Texts: effect ist TEXT_EFFECT_NONE (Füllung und Umriss), SHADOW oder GLOW,
    ! param das Maß des Effekts in Texeln, ink seine Farbe, weight das Gewicht in Texeln, shift der Versatz (Einheiten
    ! der Zeichenfläche, nur beim Schatten).
    subroutine emit_face_pass(batch, pen, face, x, y, codes, effect, param, ink, weight, shift)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        type(type_face), intent(in) :: face
        real(c_float), intent(in) :: x, y, param, ink(4), weight, shift(2)
        integer, intent(in) :: codes(:)
        integer, intent(in) :: effect

        real(c_float) :: values(UI_FLOATS), pen_x, pen_y, left, top, scale, strength
        real(c_float) :: block_width, block_height, x0, y0, x1, y1
        integer :: i, code, before, at, kind

        scale = pen%size
        pen_x = x
        pen_y = y
        before = -1
        kind = merge(SHAPE_PICTURE_GLYPH, SHAPE_GLYPH, face%colored)
        values = 0.0_c_float
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = ink
        values(AT_PARAMS + 2) = shape_code(kind, pen, .false.)
        if (pen%rotation /= TEXT_ROTATE_NONE) then
            call face_block(face, codes, scale, block_width, block_height)
            values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(rotation_flag(pen%rotation), c_float)
        end if
        if (face%clamped) values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_CLAMP, c_float)
        ! Darkening je Textfarbe: Die Stärke steht im freien Feld; der Shader mischt damit die ungedunkelte
        ! (roter Kanal) und die gedunkelte Deckung (Alpha) der Seite.
        strength = 1.0_c_float
        if (face%darkened) then
            strength = darken_strength(pen%color, face%darken_scale)
            values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_DARKENED, c_float)
        end if
        if (face%sdf) values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_SDF, c_float)
        ! Der Umriss liegt im Exemplar der Füllung; seine Breite in Texeln steht als Maß des Effekts in
        ! AT_EXTRA + 3, seine Farbe in AT_BORDER (bei Zeichen sonst frei). ui.vert nullt AT_PARAMS für Zeichen.
        if (face%sdf .and. effect == TEXT_EFFECT_NONE .and. param > 0.0_c_float) &
            values(AT_BORDER:AT_BORDER + 3) = pen%text_outline_color
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) then
                pen_x = x
                pen_y = pen_y + scale * face%line
                before = -1
                cycle
            end if
            at = shown_index(face, codes(i))
            if (at == 0) cycle
            code = face%codes(at)
            if (before >= 0) pen_x = pen_x + scale * kerning_of(face, before, code)
            associate (glyph => face%glyphs(at))
                if (glyph%extent(1) > 0.0_c_float) then
                    left = pen_x + scale * glyph%offset(1)
                    top = pen_y + scale * glyph%offset(2)
                    if (pen%rotation == TEXT_ROTATE_NONE) then
                        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [left + shift(1), top + shift(2), &
                                                               left + 1.0_c_float * scale * glyph%extent(1) + shift(1), &
                                                               top + 1.0_c_float * scale * glyph%extent(2) + shift(2)]
                    else
                        ! Umschließendes Rechteck des gedrehten Zeichens; der Vertex-Shader ordnet die Ecken um.
                        call rotated_rect(pen%rotation, block_width, block_height, left - x, top - y, &
                                          scale * glyph%extent(1), scale * glyph%extent(2), x0, y0, x1, y1)
                        values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x + x0 + shift(1), y + y0 + shift(2), &
                                                               x + x1 + shift(1), y + y1 + shift(2)]
                    end if
                    values(AT_SOURCE:AT_SOURCE + 3) = [glyph%uv(1), glyph%uv(2), &
                                                       glyph%uv(1) + 1.0_c_float * (glyph%uv(3) - glyph%uv(1)), &
                                                       glyph%uv(2) + 1.0_c_float * (glyph%uv(4) - glyph%uv(2))]
                    values(AT_EXTRA:AT_EXTRA + 3) = glyph%sample_rect
                    ! Nur gedunkelte Seiten tragen eine Stärke; sample_rect gilt nur mit FLAG_CLAMP, das sie nie tragen.
                    if (face%darkened) values(AT_EXTRA) = strength
                    if (face%sdf) values(AT_EXTRA:AT_EXTRA + 3) = [face%sdf_range, weight, &
                                                                  real(effect, c_float), param]
                    call push_plain(batch, values)
                end if
                pen_x = pen_x + scale * glyph%advance
            end associate
            before = code
        end do
    end subroutine emit_face_pass

    ! Ein unsichtbares Exemplar (Rechteck ohne Fläche und Ausdehnung). Es hält die Zahl der Exemplare eines
    ! Zellrasters fest, damit ein Hintergrundplatz auch ohne Hintergrund einen Platz im Abschnitt hat. Es gehört zu
    ! den Stücken (ohne Textur), damit ein später eingefärbter Platz gezeichnet wird, ohne den Abschnitt neu
    ! aufzunehmen.
    subroutine emit_blank(batch)
        type(ui_batch), intent(inout) :: batch
        real(c_float) :: values(UI_FLOATS)

        values = 0.0_c_float
        values(AT_PARAMS + 2) = real(SHAPE_RECT, c_float)
        call push_plain(batch, values)
        call add_run(batch%runs, batch%run_count, batch%count - 1, 1, c_null_ptr, FILTER_SMOOTH)
    end subroutine emit_blank

    ! Genau ein Zeichenexemplar eines Zellrasters an fester Schreibstelle x (Vorschub advance, Zeilenhöhe pen%size):
    ! der Glyph, oder ein unsichtbares Exemplar für ein leeres Zeichen (code 0, Leerzeichen) und für ein Zeichen, das
    ! die Schrift nicht hat. So hat jede Zelle dieselbe Zahl von Exemplaren, und ein geänderter Bereich schreibt nur
    ! seine eigenen. Stücke meldet der Aufrufer einmal für alle Zeichen zusammen an (add_run).
    subroutine emit_cell_glyph(batch, pen, faces, font_texture, x, y, advance, code)
        type(ui_batch), intent(inout) :: batch
        type(ui_pen), intent(in) :: pen
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture
        real(c_float), intent(in) :: x, y, advance
        integer, intent(in) :: code

        real(c_float) :: values(UI_FLOATS), left, top, u, v, scale, strength
        integer :: at, cell, glyph_code, kind

        values = 0.0_c_float
        values(AT_CLIP:AT_CLIP + 3) = pen%clip
        values(AT_FILL:AT_FILL + 3) = pen%color
        if (pen%font >= 1 .and. pen%font <= size(faces)) then
            kind = merge(SHAPE_PICTURE_GLYPH, SHAPE_GLYPH, faces(pen%font)%colored)
            values(AT_PARAMS + 2) = shape_code(kind, pen, .false.)
            if (faces(pen%font)%clamped) values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_CLAMP, c_float)
            strength = 1.0_c_float
            if (faces(pen%font)%darkened) then
                strength = darken_strength(pen%color, faces(pen%font)%darken_scale)
                values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_DARKENED, c_float)
            end if
            if (faces(pen%font)%sdf) values(AT_PARAMS + 2) = values(AT_PARAMS + 2) + real(FLAG_SDF, c_float)
            if (code > 0) then
                at = shown_index(faces(pen%font), code)
                if (at /= 0) then
                    scale = pen%size
                    associate (glyph => faces(pen%font)%glyphs(at))
                        if (glyph%extent(1) > 0.0_c_float .and. glyph%extent(2) > 0.0_c_float) then
                            left = x + scale * glyph%offset(1)
                            top = y + scale * glyph%offset(2)
                            values(AT_GEOMETRY:AT_GEOMETRY + 3) = [left, top, left + scale * glyph%extent(1), &
                                                                   top + scale * glyph%extent(2)]
                            values(AT_SOURCE:AT_SOURCE + 3) = [glyph%uv(1), glyph%uv(2), glyph%uv(3), glyph%uv(4)]
                            values(AT_EXTRA:AT_EXTRA + 3) = glyph%sample_rect
                            if (faces(pen%font)%darkened) values(AT_EXTRA) = strength
                            if (faces(pen%font)%sdf) values(AT_EXTRA:AT_EXTRA + 3) = &
                                [faces(pen%font)%sdf_range, sdf_weight_texels(faces(pen%font), pen%text_weight), &
                                 0.0_c_float, 0.0_c_float]
                        end if
                    end associate
                end if
            end if
        else
            values(AT_PARAMS + 2) = shape_code(SHAPE_GLYPH, pen, .false.)
            glyph_code = code
            if (glyph_code > 0) then
                if (glyph_code == LINE_FEED .or. glyph_code < FIRST_CODE .or. (glyph_code >= 127 .and. glyph_code < 160) &
                    .or. glyph_code > 255) glyph_code = QUESTION_MARK
                if (glyph_code /= FIRST_CODE .and. glyph_code /= 160) then
                    cell = glyph_code - FIRST_CODE
                    u = real(mod(cell, ATLAS_COLUMNS), c_float) / ATLAS_COLUMNS
                    v = real(cell / ATLAS_COLUMNS, c_float) / ATLAS_ROWS
                    values(AT_GEOMETRY:AT_GEOMETRY + 3) = [x, y, x + advance, y + pen%size]
                    values(AT_SOURCE:AT_SOURCE + 3) = [u, v, u + 1.0_c_float / ATLAS_COLUMNS, &
                                                       v + 1.0_c_float / ATLAS_ROWS]
                end if
            end if
        end if
        call push_plain(batch, values)
    end subroutine emit_cell_glyph

    ! Vorschub und Zeilenhöhe einer Schrift bei der Zeilenhöhe size. Schrift 0 ist die eingebaute: halbe Zeichenbreite
    ! und die Zeilenhöhe selbst; eine andere Schrift nimmt ihren festen Vorschub und ihren Zeilenabstand.
    pure subroutine face_metrics(faces, font, pixel_height, advance, line_height)
        type(type_face), intent(in) :: faces(:)
        integer, intent(in) :: font
        real(c_float), intent(in) :: pixel_height
        real(c_float), intent(out) :: advance, line_height

        if (font >= 1 .and. font <= size(faces)) then
            advance = face_advance(faces(font), pixel_height)
            line_height = pixel_height * faces(font)%line
        else
            advance = GLYPH_ASPECT * pixel_height
            line_height = pixel_height
        end if
    end subroutine face_metrics

end module ui_shapes
