! Zeichenliste der Oberfläche: Formen als Exemplare (ui_shapes.f90) in Abschnitten eines Puffers, gezeichnet mit einer
! Pipeline über ein festes Viereck (shaders/ui.vert, ui.frag). Zwei Arten von Abschnitten:
!
! - Kästen (box): je ein Rechteck, eine Strecke, ein Dreieck oder ein Text mit eigenem Pinsel, angelegt und danach
!   nur geändert. Alle Kästen derselben Ebene und Reihenfolge bilden einen Abschnitt, in der Folge des Anlegens.
!   Ändert sich an einem Kasten nur, was die Zahl seiner Exemplare und seine Textur lässt (Lage, Farben, Rand,
!   Radien, Ausschnitt, Text gleicher Länge), werden nur seine Exemplare neu geschrieben und hochgeladen; sonst der
!   Abschnitt (neu aufgenommen).
! - Zeichnungen (drawing): ein Abschnitt, den das Skript selbst füllt, zwischen begin_drawing und end_drawing mit
!   einem Pinsel, der sich zwischen den Formen ändern lässt. Bis end_drawing bleibt der vorige Inhalt im Bild;
!   neu aufgenommen wird nur auf diese Meldung, nicht je Bild.
!
! Folge im Bild: je Ebene (0 bis UI_LAYERS - 1, dieselben wie die der Textschicht) nach der Reihenfolge der
! Abschnitte; bei gleicher Reihenfolge Kästen unter Zeichnungen, Zeichnungen in der Folge ihres Anlegens. Die
! Textschicht zeichnet je Ebene erst ihre Beschriftungen und Flächen, dann diese Abschnitte (text_overlay%draw).
!
! Kennungen wie bei Entities: Platz und Generation in einer Zahl (SLOT_BITS Bits für den Platz); ein entfernter
! Kasten oder eine entfernte Zeichnung gibt ihren Platz zurück, alte Kennungen gelten danach nicht mehr. Frei
! gewordene Plätze werden in fester Folge neu vergeben (zuletzt frei, zuerst vergeben).
!
! Der Puffer: ein Feld von Exemplaren auf der CPU (instances) und dasselbe auf der GPU. Jeder Abschnitt hat dort einen
! Bereich (start, room); wächst er darüber, kommt er ans Ende, und der alte Bereich ist ein Loch. Reicht der Platz
! nicht mehr oder ist mehr als die Hälfte Loch, wird verdichtet. Hochgeladen wird je Bild nur der geänderte Bereich.
module ui_draw
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_loc, c_null_ptr, c_ptr, &
                                           c_sizeof
    use, intrinsic :: iso_fortran_env, only: int64
    use :: textures, only: drawing_textures
    use :: elements, only: element_store, ELEMENT_CELLS, ELEMENT_DRAWING, ELEMENT_TEXT
    use :: ui_layout, only: layout_update, layout_transform
    use :: ui_text_data, only: text_edit_arrays
    use :: ui_text_layout, only: text_caret_position, text_line_rects
    use :: ui_style, only: style_effective, style_refresh
    use :: ui_style_data, only: style_values, STYLE_FILL, STYLE_BORDER, STYLE_BORDER_WIDTH, STYLE_RADIUS, STYLE_TEXT, &
                              STYLE_SHADOW, STYLE_SHADOW_COLOR, STYLE_EDGE, STYLE_DECO_FIRST, &
                              STYLE_DECO_COUNT
    use :: ui_pointer_data, only: UI_DISABLED
    use :: gpu_helpers, only: bind_vertex_buffers, load_shader
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_PIPELINES
    use :: runtime_limits, only: limit_miss
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_rect, only: sdl_rect
    use :: sdl3_stdinc, only: uint32
    use :: type_faces, only: type_face, face_block, builtin_block, utf8_to_codes, utf8_to_latin1, &
                             TEXT_ROTATE_NONE, TEXT_ROTATE_CCW, TEXT_ROTATE_CW
    use :: ui_cells_data, only: cells_band, cells_grid, CELL_BACKGROUND_INHERIT, CELL_CHARS
    use :: ui_style_data, only: STYLE_PALETTE_SIZE
    use :: ui_shapes, only: ui_batch, ui_pen, ui_run, add_run, emit_blank, emit_cell_glyph, emit_line, emit_rect, &
                            emit_symbol, emit_text, emit_triangle, emit_decor, emit_form, line_rect, face_metrics, &
                            FILTER_SMOOTH, FILTER_SHARP, FILTER_PIXEL, UI_FLOATS, BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY, &
                            BLEND_PREMULTIPLIED
    implicit none
    private

    public :: ui_draw_list, ui_pen

    integer, parameter, public :: UI_LAYERS = 8
    ! Höchstens so viele Ansichten (view) zugleich; Kästen nennen ihre Ansicht mit dem Platz 1 bis MAX_VIEWS.
    integer, parameter, public :: MAX_VIEWS = 8
    ! Formen eines Kastens.
    integer, parameter, public :: BOX_RECT = 1, BOX_LINE = 2, BOX_TRIANGLE = 3, BOX_TEXT = 4, BOX_SYMBOL = 5, BOX_FORM = 6
    ! Höchstens so viele Exemplare zugleich (gut 58 MB auf CPU und GPU); darüber fehlt der Rest und wird gemeldet.
    integer, parameter, public :: INSTANCE_LIMIT = 2**19
    ! Höchstens so viele Zeilen mit Markierung (oder Unterstreichung des Vorschlags) je Kasten; mehr fällt weg.
    integer, parameter :: MARK_RECTS = 32
    ! Was ui_stats liefert (Nummern ab 0, für Prüfungen und Messungen; 12 ist frei).
    integer, parameter, public :: STAT_BOXES = 0, STAT_DRAWINGS = 1, STAT_SECTIONS = 2, STAT_INSTANCES = 3, &
                                  STAT_TAIL = 4, STAT_HOLES = 5, STAT_CAPACITY = 6, STAT_COMPACTIONS = 7, &
                                  STAT_REBUILT = 8, STAT_PATCHED = 9, STAT_UPLOADED = 10, STAT_CALLS = 11, &
                                  STAT_BOX_SLOTS = 13
    integer, parameter :: SLOT_BITS = 20
    integer, parameter :: SLOT_LIMIT = 2**SLOT_BITS
    integer, parameter :: GENERATION_LIMIT = 2**(30 - SLOT_BITS) - 1
    integer, parameter :: ORDER_LIMIT = 1000000
    integer, parameter :: KIND_BOXES = 0, KIND_DRAWING = 1, KIND_CELLS = 2
    integer, parameter :: FLOAT_BYTES = 4
    integer, parameter :: FIRST_CAPACITY = 4096

    type :: ui_box
        integer :: element = 0
        integer :: shape = BOX_RECT
        real(c_float) :: place(6) = 0.0_c_float          ! Rechteck x, y, Breite, Höhe; Strecke x0, y0, x1, y1, Breite;
                                                         ! Dreieck drei Ecken; Text x, y
        type(ui_pen) :: pen
        character(len=:), allocatable :: text
        logical :: visible = .true.
        integer :: layer = 0
        integer :: order = 0
        integer(int64) :: serial = 0
        integer :: generation = 0
        logical :: alive = .false.
        logical :: retired = .false.
        logical :: window_owner = .false., element_owned = .false.
        ! Abschnitt, Nachbarn darin (Plätze, 0: keiner), Lage der Exemplare im Abschnitt, Textur der letzten Aufnahme.
        integer :: section = 0
        integer :: prev = 0
        integer :: next = 0
        integer :: first = 0
        integer :: count = 0
        type(c_ptr) :: texture = c_null_ptr
        integer :: filter = FILTER_SMOOTH
        ! Mischart der letzten Aufnahme; ändert sie sich, wird der Abschnitt neu aufgenommen (die Stücke trennen
        ! dann an dieser Stelle).
        integer :: blend = BLEND_NORMAL
        logical :: touched = .false.
        ! Ansicht statt Bild (Platz 1 bis MAX_VIEWS, 0 keine): Der Kasten trägt die aktuelle Textur dieser Ansicht und
        ! merkt sich den Filter, den das Aufheben wiederherstellt. Ohne Ansicht bleibt der Pinsel unverändert.
        integer :: view = 0
        integer :: saved_filter = FILTER_SMOOTH
        ! Der Kasten zeigt das Bild eines 3D-Rechtecks (Platz 1 bis 4) statt seines Bilds. Der Renderer legt die
        ! fertige Textur je Bild ab; so steht das Bild an seiner Stelle in der Reihenfolge der Oberfläche, statt vor
        ! ihr kopiert zu werden. 0: keine Ansicht.
        integer :: viewport = 0
        ! Marke, Markierung und Vorschlag eines bearbeiteten Textelements, in seinen eigenen Exemplaren: die
        ! Markierung vor dem Text, Marke und Unterstreichung des Vorschlags danach.
        integer :: mark_selection = 0, mark_underline = 0
        real(c_float) :: mark_rect(4, MARK_RECTS) = 0.0_c_float
        real(c_float) :: mark_caret(4) = 0.0_c_float
        logical :: mark_caret_visible = .false.
        real(c_float) :: caret_color(4) = 1.0_c_float
        real(c_float) :: selection_color(4) = [0.25_c_float, 0.45_c_float, 0.85_c_float, 0.45_c_float]
        ! An einen Weltpunkt angeheftet. Die Engine projiziert je Bild und legt das
        ! Ergebnis in world_point ab (Einheiten der Zeichenfläche); gezeichnet wird die Form um den Versatz dorthin,
        ! die eigene Lage place bleibt unberührt. world_offset ist der Punkt selbst, an einer Entity (world_entity,
        ! Vorgabe -1) in ihrem Raum. world_anchor sagt, welcher Punkt des Kastens am projizierten Punkt liegt
        ! (Anteile 0..1 seiner Ausdehnung, Vorgabe Mitte).
        logical :: world = .false.
        integer :: world_entity = -1
        real(c_float) :: world_offset(3) = 0.0_c_float
        real(c_float) :: world_anchor(2) = 0.5_c_float
        real(c_float) :: world_point(2) = 0.0_c_float
        logical :: world_shown = .true.
    end type ui_box

    type :: ui_section
        integer :: scroll_root = 0
        integer :: kind = KIND_BOXES
        integer :: layer = 0
        integer :: order = 0
        integer(int64) :: serial = 0
        integer :: generation = 0
        logical :: alive = .false.
        logical :: retired = .false.
        logical :: window_owner = .false., element_owned = .false.
        logical :: visible = .true.
        ! Bereich im Puffer (start ab 0) und wie viel davon belegt ist.
        integer :: start = 0
        integer :: room = 0
        integer :: count = 0
        type(ui_run), allocatable :: runs(:)
        integer :: run_count = 0
        logical :: rebuild = .false.
        ! Kästen: erste und letzte Kasten in der Folge des Anlegens.
        integer :: head = 0
        integer :: tail = 0
        integer :: members = 0
        ! Zeichnungen: was gezeigt wird (shown), was gerade entsteht (building), der Pinsel dabei.
        type(ui_batch) :: shown
        type(ui_batch) :: building
        logical :: open = .false.
        type(ui_pen) :: pen
        ! Zellraster: Element und der zuletzt aufgenommene sichtbare Bereich. Die Exemplare stehen an festen
        ! Plätzen: 0 die Elementfläche, danach je Zelle ein Hintergrund und CELL_CHARS Zeichen.
        integer :: cell_element = 0
        real(c_float) :: cell_rect(4) = 0.0_c_float
        integer :: cell_first_row = 0, cell_last_row = 0, cell_first_column = 0, cell_last_column = 0
        integer :: cell_columns = 0, cell_rows = 0
        logical :: cell_patch = .false.
        integer :: cell_patch_first_row = 0, cell_patch_last_row = 0
        integer :: cell_patch_first_column = 0, cell_patch_last_column = 0
    end type ui_section

    type :: layer_list
        integer, allocatable :: items(:)
        integer :: count = 0
    end type layer_list

    type :: ui_draw_list
        private
        type(drawing_textures), public :: images
        type(element_store), public :: elements
        type(ui_box), allocatable :: boxes(:)
        integer :: box_used = 0
        ! Zahl der Kästen, die an einem Weltpunkt hängen (engine_anchors fragt nur dann die Liste ab).
        integer :: box_world_count = 0
        integer, allocatable :: box_free(:)
        integer :: box_free_count = 0
        integer :: box_count = 0
        integer(int64) :: serial = 0
        type(ui_section), allocatable :: sections(:)
        integer :: section_used = 0
        integer, allocatable :: section_free(:)
        integer :: section_free_count = 0
        integer :: drawing_count = 0
        type(layer_list) :: layers(0:UI_LAYERS - 1)
        integer, allocatable :: touched(:)
        integer :: touched_count = 0
        integer :: pending = 0
        integer :: cell_patches = 0
        real(c_float), allocatable :: instances(:, :)
        integer :: tail = 0
        integer :: holes = 0
        integer :: dirty_low = huge(0)
        integer :: dirty_high = -1
        type(ui_batch) :: scratch
        ! GPU: angelegt erst, wenn es etwas zu zeichnen gibt (Spiele ohne Kästen zahlen nichts). Die Pipelines der
        ! Mischarten entstehen erst, wenn eine Form eine andere Art verlangt (set_box_blend/set_drawing_blend).
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: pipeline = c_null_ptr
        type(c_ptr) :: pipeline_add = c_null_ptr
        type(c_ptr) :: pipeline_multiply = c_null_ptr
        ! Vormultipliziert für Kästen mit dem Bild einer Bühne (ui_premultiplied.frag), erst beim ersten solchen Bild.
        type(c_ptr) :: pipeline_premultiplied = c_null_ptr
        logical :: view_premultiplied(MAX_VIEWS) = .false.
        logical :: premultiplied_used = .false.
        ! Ob je eine andere Mischart gesetzt wurde; ohne sie prüft das Zeichnen nichts je Stück (keine Mehrarbeit).
        logical :: blended = .false.
        ! Die Texturen der Ansichten (Platz 1 bis MAX_VIEWS), die Kästen mit view zeigen. Ein Wechsel der Textur
        ! (neu angelegt oder abgeschaltet) nimmt diese Kästen neu auf; neuer Inhalt derselben Textur kostet nichts.
        type(c_ptr) :: view_images(MAX_VIEWS) = c_null_ptr
        ! Die fertigen Bilder der bis zu vier 3D-Rechtecke, die Kästen mit viewport zeigen (Platz 1 bis 4).
        ! Der Renderer setzt sie nach dem Zeichnen der Rechtecke und vor dem Aufbereiten der Oberfläche.
        type(c_ptr) :: viewport_images(4) = c_null_ptr
        type(c_ptr) :: buffer = c_null_ptr
        type(c_ptr) :: transfer = c_null_ptr
        integer :: gpu_capacity = 0
        integer(c_int) :: color_format = 0
        integer(c_int) :: depth_format = 0
        logical :: pipeline_failed = .false.
        ! Zahlen der letzten Aufbereitung und insgesamt.
        integer :: compactions = 0
        integer :: last_rebuilt = 0
        integer :: last_patched = 0
        integer :: last_uploaded = 0
        integer :: last_calls = 0
    contains
        procedure :: init
        procedure :: destroy
        procedure :: clear
        procedure :: sync_elements
        procedure :: layout_elements
        procedure :: has_changes
        procedure :: mark_elements
        procedure :: apply_style_changes
        procedure :: remove_element
        procedure :: set_box_owner
        procedure :: set_drawing_owner
        procedure :: box_owner
        procedure :: drawing_owner
        procedure :: create_box
        procedure :: remove_box
        procedure :: box_slot
        procedure :: box_pen
        procedure :: box_element
        procedure :: touch_element
        procedure :: set_box_pen
        procedure :: set_box_blend
        procedure :: set_box_view
        procedure :: clear_box_views
        procedure :: set_view_image
        procedure :: set_view_premultiplied
        procedure :: view_box_size
        procedure :: set_box_viewport
        procedure :: set_viewport_image
        procedure :: viewport_shown
        procedure :: viewport_layer
        procedure :: replace_file_image
        procedure :: release_box_image
        procedure :: set_drawing_blend
        procedure :: set_box_rotation
        procedure :: set_element_rect
        procedure :: set_box_place
        procedure :: set_box_shape
        procedure :: relink_symbols
        procedure :: symbol_boxes
        ! Kästen an einem Weltpunkt (Projektion je Bild in engine_anchors).
        procedure :: world_boxes
        procedure :: box_world
        procedure :: attach_box_world
        procedure :: detach_box_world
        procedure :: set_box_world_entity
        procedure :: set_box_world_anchor
        procedure :: set_box_world_projection
        procedure :: set_box_text
        procedure :: set_box_string
        procedure :: set_box_position
        procedure :: box_shape_place
        procedure :: set_box_visible
        procedure :: set_box_layer
        procedure :: box_layer
        procedure :: create_drawing
        procedure :: remove_drawing
        procedure :: drawing_slot
        procedure :: create_cells
        procedure :: remove_cells
        procedure :: cells_slot
        procedure :: set_cells_owner
        procedure :: set_cells_layer
        procedure :: set_cells_visible
        procedure :: set_cells_rect
        procedure :: set_cells_metrics
        procedure :: cells_update
        procedure :: cells_touch_all
        procedure :: set_drawing_layer
        procedure :: drawing_layer
        procedure :: set_drawing_visible
        procedure :: begin_drawing
        procedure :: end_drawing
        procedure :: drawing_pen
        procedure :: set_drawing_pen
        procedure :: drawing_rect
        procedure :: drawing_line
        procedure :: drawing_triangle
        procedure :: drawing_text
        procedure :: drawing_symbol
        procedure :: drawing_form
        procedure :: settle
        procedure :: prepare
        procedure :: prepare_pipelines
        procedure :: shown_layers
        procedure :: draw_layer
        procedure :: stat
        procedure :: section_range
        procedure :: instance_values
    end type ui_draw_list

    ! Entspricht dem Uniform-Block "Canvas" in shaders/ui.vert: Zeichenfläche in Einheiten, Ziel in Bildpunkten.
    type, bind(C) :: canvas_uniform
        real(c_float) :: size(4)
        real(c_float) :: shift(4)
        real(c_float) :: clip(4)
    end type canvas_uniform

contains

    ! Merkt sich Gerät und Formate des Ziels; Pipeline und Puffer entstehen erst beim ersten Inhalt.
    subroutine init(self, device, color_format, depth_format)
        class(ui_draw_list), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format

        self%images%device = device
        self%device = device
        self%color_format = color_format
        self%depth_format = depth_format
    end subroutine init

    subroutine destroy(self)
        class(ui_draw_list), intent(inout) :: self

        call self%images%clear()
        self%images%device = c_null_ptr
        if (.not. c_associated(self%device)) return
        if (c_associated(self%pipeline)) call sdl_release_gpu_graphics_pipeline(self%device, self%pipeline)
        if (c_associated(self%pipeline_add)) call sdl_release_gpu_graphics_pipeline(self%device, self%pipeline_add)
        if (c_associated(self%pipeline_multiply)) &
            call sdl_release_gpu_graphics_pipeline(self%device, self%pipeline_multiply)
        if (c_associated(self%pipeline_premultiplied)) &
            call sdl_release_gpu_graphics_pipeline(self%device, self%pipeline_premultiplied)
        if (c_associated(self%buffer)) call sdl_release_gpu_buffer(self%device, self%buffer)
        if (c_associated(self%transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%transfer)
        self%pipeline = c_null_ptr
        self%pipeline_add = c_null_ptr
        self%pipeline_multiply = c_null_ptr
        self%pipeline_premultiplied = c_null_ptr
        self%buffer = c_null_ptr
        self%transfer = c_null_ptr
        self%gpu_capacity = 0
        self%device = c_null_ptr
    end subroutine destroy

    ! Beim Weltleeren bleiben window-Kästen, -Zeichnungen und -Elemente sowie die Puffergröße erhalten.
    ! Alle veränderlichen Zeichentexturen gehören der Welt. Ihre Kennungen verfallen auch in window-Zeichnungen.
    subroutine clear(self)
        class(ui_draw_list), intent(inout) :: self

        integer :: i, layer

        call self%images%clear()
        ! Nur mit window-Inhalt nehmen wir den selektiven Weg.
        if (any_window(self)) then
            do i = self%box_used, 1, -1
                if (.not. self%boxes(i)%alive .or. self%boxes(i)%window_owner) cycle
                call self%remove_box(handle_of(i, self%boxes(i)%generation))
            end do
            do i = self%section_used, 1, -1
                if (.not. self%sections(i)%alive .or. self%sections(i)%window_owner) cycle
                if (self%sections(i)%kind == KIND_DRAWING) then
                    call self%remove_drawing(handle_of(i, self%sections(i)%generation))
                else if (self%sections(i)%kind == KIND_CELLS) then
                    call self%remove_cells(handle_of(i, self%sections(i)%generation))
                end if
            end do
            call self%elements%clear_world()
            return
        end if
        call self%elements%clear_world()
        do i = self%box_used, 1, -1
            if (self%boxes(i)%alive) call kill_box(self, i)
        end do
        do i = self%section_used, 1, -1
            if (self%sections(i)%alive) call kill_section(self, i)
        end do
        ! Frei werden die Plätze in der Folge von unten nach oben, damit der erste neue Kasten den ersten Platz bekommt.
        self%box_free_count = 0
        do i = self%box_used, 1, -1
            if (.not. self%boxes(i)%retired) call push_free(self%box_free, self%box_free_count, i)
        end do
        self%section_free_count = 0
        do i = self%section_used, 1, -1
            if (.not. self%sections(i)%retired) call push_free(self%section_free, self%section_free_count, i)
        end do
        do layer = 0, UI_LAYERS - 1
            self%layers(layer)%count = 0
        end do
        self%touched_count = 0
        self%pending = 0
        self%cell_patches = 0
        self%tail = 0
        self%holes = 0
        self%dirty_low = huge(0)
        self%dirty_high = -1
    end subroutine clear

    logical function any_window(self) result(found)
        class(ui_draw_list), intent(in) :: self
        integer :: i
        found = .true.
        do i = 1, self%box_used
            if (self%boxes(i)%alive .and. self%boxes(i)%window_owner) return
        end do
        do i = 1, self%section_used
            if (self%sections(i)%alive .and. self%sections(i)%window_owner) return
        end do
        found = .false.
    end function any_window

    subroutine set_box_owner(self, handle, window, managed, element)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        logical, intent(in) :: window
        logical, intent(in), optional :: managed
        integer, intent(in), optional :: element
        integer :: s
        s = self%box_slot(handle)
        if (s == 0) return
        if (self%boxes(s)%element_owned) return
        self%boxes(s)%window_owner = window
        if (present(managed)) self%boxes(s)%element_owned = managed
        if (present(element)) self%boxes(s)%element = element
    end subroutine set_box_owner

    subroutine set_drawing_owner(self, handle, window, managed)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        logical, intent(in) :: window
        logical, intent(in), optional :: managed
        integer :: s
        s = self%drawing_slot(handle)
        if (s == 0) return
        if (self%sections(s)%element_owned) return
        self%sections(s)%window_owner = window
        if (present(managed)) self%sections(s)%element_owned = managed
    end subroutine set_drawing_owner

    integer function box_owner(self, handle) result(owner)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: handle
        integer :: s
        owner = -1
        s = self%box_slot(handle)
        if (s /= 0) owner = merge(1, 0, self%boxes(s)%window_owner)
    end function box_owner

    integer function drawing_owner(self, handle) result(owner)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: handle
        integer :: s
        owner = -1
        s = self%drawing_slot(handle)
        if (s /= 0) owner = merge(1, 0, self%sections(s)%window_owner)
    end function drawing_owner

    subroutine remove_element(self, handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: s, i, child
        s = self%elements%resolve(handle)
        if (s == 0) return
        call self%elements%preorder()
        do i = self%elements%subtree_end(s), self%elements%position(s), -1
            child = self%elements%order(i)
            select case (self%elements%kind(child))
            case (ELEMENT_DRAWING)
                call self%remove_drawing(self%elements%visual(child))
            case (ELEMENT_CELLS)
                call self%remove_cells(self%elements%visual(child))
            case default
                call self%remove_box(self%elements%visual(child))
            end select
        end do
        call self%elements%remove(handle)
    end subroutine remove_element

    ! Nur nach Strukturänderung: Kästen zusammenhängender Folgen teilen einen Abschnitt. Eine Zeichnung trennt
    ! die Folgen. Die neue Serienfolge stellt Eltern unter Kinder, auch nach Umhängen oder Wiedervergabe.
    subroutine sync_elements(self)
        class(ui_draw_list), intent(inout) :: self
        integer :: i, e, s, group_order, r, scroll, previous_scroll
        if (.not. self%elements%paint_order_dirty) return
        call self%elements%preorder()
        do i = 1, self%elements%count
            e = self%elements%order(i)
            if (self%elements%kind(e) == ELEMENT_DRAWING .or. self%elements%kind(e) == ELEMENT_CELLS) cycle
            s = self%box_slot(self%elements%visual(e))
            if (s /= 0) call leave_section(self, s)
        end do
        group_order = 1
        previous_scroll = 0
        do i = 1, self%elements%count
            e = self%elements%order(i)
            r = self%elements%root(e)
            scroll = self%elements%layout%scroll_parent(e)
            if (scroll /= previous_scroll) group_order = group_order + 1
            previous_scroll = scroll
            if (self%elements%kind(e) == ELEMENT_DRAWING) then
                s = self%drawing_slot(self%elements%visual(e))
                group_order = group_order + 1
                if (s /= 0) call self%set_drawing_layer(s, self%elements%layer(r), group_order)
                if (s /= 0) self%sections(s)%scroll_root = scroll
                group_order = group_order + 1
            else if (self%elements%kind(e) == ELEMENT_CELLS) then
                s = self%cells_slot(self%elements%visual(e))
                group_order = group_order + 1
                if (s /= 0) call self%set_cells_layer(s, self%elements%layer(r), group_order)
                ! Der eigene Bildlauf des Zellrasters ist der Rollbereich seines Abschnitts; äußere folgen.
                if (s /= 0) self%sections(s)%scroll_root = e
                group_order = group_order + 1
            else
                s = self%box_slot(self%elements%visual(e))
                if (s == 0) cycle
                self%serial = self%serial + 1
                self%boxes(s)%serial = self%serial
                self%boxes(s)%layer = self%elements%layer(r)
                self%boxes(s)%order = group_order
                call join_section(self, s)
                if (self%boxes(s)%section /= 0) self%sections(self%boxes(s)%section)%scroll_root = scroll
            end if
        end do
        self%elements%paint_order_dirty = .false.
    end subroutine sync_elements

    subroutine layout_elements(self, faces)
        class(ui_draw_list), intent(inout) :: self
        type(type_face), intent(in) :: faces(:)
        integer :: range, i, e, s
        call layout_update(self%elements, faces)
        do range = 1, self%elements%layout%changed_count
            do i = self%elements%layout%changed_first(range), self%elements%layout%changed_last(range)
                e = self%elements%order(i)
                ! Ein Text trägt Schrift und Größe aus seinen Layoutangaben (Rolle oder ausdrückliche Angabe). Der
                ! Pinsel folgt ihnen auch dann, wenn das Element keine Layout-Eigenschaft hat und deshalb nicht
                ! „aktiv“ ist; sonst bliebe er bei der Vorgabeschrift.
                if (self%elements%kind(e) == ELEMENT_TEXT) then
                    s = self%box_slot(self%elements%visual(e))
                    if (s /= 0) then
                        if (self%boxes(s)%pen%font /= self%elements%layout%font(e) .or. &
                            self%boxes(s)%pen%size /= self%elements%shown_size(e)) then
                            self%boxes(s)%pen%font = self%elements%layout%font(e)
                            self%boxes(s)%pen%size = self%elements%shown_size(e)
                            call self%set_box_text(s, self%elements%rect(1,e), self%elements%rect(2,e), &
                                                  self%elements%layout%text(e)%shown)
                            call touch(self, s)
                        end if
                    end if
                end if
                if (.not. self%elements%layout%active(e)) cycle
                if (self%elements%kind(e) == ELEMENT_DRAWING) then
                    s = self%drawing_slot(self%elements%visual(e))
                    if (s /= 0) call self%set_drawing_visible(s, self%elements%layout%shown(e))
                    cycle
                end if
                if (self%elements%kind(e) == ELEMENT_CELLS) then
                    s = self%cells_slot(self%elements%visual(e))
                    if (s == 0) cycle
                    call self%set_cells_rect(s, self%elements%rect(:,e))
                    call self%set_cells_visible(s, self%elements%layout%shown(e))
                    call self%set_cells_metrics(e, s, faces)
                    cycle
                end if
                s = self%box_slot(self%elements%visual(e))
                if (s == 0) cycle
                call self%set_element_rect(s, self%elements%rect(:,e))
                call self%set_box_visible(s, self%elements%layout%shown(e))
                if (self%elements%kind(e) == ELEMENT_TEXT) then
                    self%boxes(s)%pen%font = self%elements%layout%font(e)
                    self%boxes(s)%pen%size = self%elements%shown_size(e)
                    call self%set_box_text(s, self%elements%rect(1,e), self%elements%rect(2,e), &
                                          self%elements%layout%text(e)%shown)
                    call touch(self, s)
                end if
            end do
        end do
        call self%mark_elements(faces)
        call self%apply_style_changes()
        ! Ein Themenwechsel kann Schrift und Größe eines Zellrasters erst hier gesetzt haben; Maße nachziehen.
        do i = 1, self%elements%cells%member_count
            e = self%elements%cells%members(i)
            if (e < 1 .or. e > self%elements%used) cycle
            if (.not. self%elements%alive(e)) cycle
            s = self%cells_slot(self%elements%visual(e))
            if (s /= 0) call self%set_cells_metrics(e, s, faces)
        end do
        call self%sync_elements()
    end subroutine layout_elements

    ! Ob seit der letzten Aufbereitung etwas vorgemerkt ist, das sich im Bild zeigen muss (nach layout_elements):
    ! geänderte Kästen, neu aufzunehmende Abschnitte, Zellen, noch nicht hochgeladene Exemplare. Zeichnen nur bei
    ! Änderung fragt damit, ob die Oberfläche ein neues Bild braucht.
    function has_changes(self) result(yes)
        class(ui_draw_list), intent(in) :: self
        logical :: yes

        yes = self%touched_count > 0 .or. self%pending > 0 .or. self%cell_patches > 0 .or. self%dirty_high > self%dirty_low
    end function has_changes

    ! Elemente, deren Stilzustand sich geändert hat oder deren Stil neu geladen wurde, schreiben ihren Kasten neu.
    ! In Ruhe kostet das nur den Vergleich in style_refresh (dichte Liste der gestylten Elemente).
    subroutine apply_style_changes(self)
        class(ui_draw_list), intent(inout) :: self
        integer :: i, s, v

        call style_refresh(self%elements)
        associate (t => self%elements)
            do i = 1, t%style%member_count
                s = t%style%members(i)
                if (.not. t%style%dirty(s)) cycle
                t%style%dirty(s) = .false.
                if (t%kind(s) == ELEMENT_DRAWING) cycle
                if (.not. t%alive(s)) cycle
                if (t%kind(s) == ELEMENT_CELLS) then
                    v = self%cells_slot(t%visual(s))
                    if (v /= 0) call mark_rebuild(self, v)
                    cycle
                end if
                v = self%box_slot(t%visual(s))
                if (v /= 0) call touch(self, v)
            end do
        end associate
    end subroutine apply_style_changes

    ! Marke, Markierung und Vorschlag je bearbeitetem Textelement in dessen Kasten legen. Nur die Felder in der
    ! Liste der Bearbeitungsstände, also nicht alle Elemente; die Lage wird jedes Mal aus dem Textlayout gerechnet und
    ! nur bei Änderung neu aufgenommen.
    subroutine mark_elements(self, faces)
        class(ui_draw_list), intent(inout) :: self
        type(type_face), intent(in) :: faces(:)
        real(c_float) :: rects(4, MARK_RECTS), under(4, MARK_RECTS)
        real(c_float) :: caret_x, caret_top, line_height, thick
        integer :: i, e, s, n, underline, j
        logical :: visible

        associate (t => self%elements, te => self%elements%text_edit)
            ! Rückwärts, weil ein ausgetragener Platz die Liste verkürzt.
            do i = te%count, 1, -1
                e = te%slots(i)
                if (e < 1 .or. e > t%used) then
                    call te%drop(e)
                    cycle
                end if
                if (.not. t%alive(e)) then
                    call te%drop(e)
                    cycle
                end if
                if (.not. te%editing(e) .or. t%kind(e) /= ELEMENT_TEXT) then
                    ! Endgültig aufhören: alte Marken im Kasten abräumen, sonst blieben sie stehen.
                    s = self%box_slot(t%visual(e))
                    if (s /= 0) then
                        if (self%boxes(s)%mark_selection > 0 .or. self%boxes(s)%mark_underline > 0 .or. &
                            self%boxes(s)%mark_caret_visible) then
                            self%boxes(s)%mark_selection = 0
                            self%boxes(s)%mark_underline = 0
                            self%boxes(s)%mark_caret_visible = .false.
                            call touch(self, s)
                        end if
                    end if
                    call te%drop(e)
                    cycle
                end if
                s = self%box_slot(t%visual(e))
                if (s == 0) cycle
                associate (box => self%boxes(s), cache => t%layout%text(e))
                    n = 0
                    underline = 0
                    call text_line_rects(cache, t%layout%font(e), t%shown_size(e), faces, t%layout%widths(e), &
                                         t%layout%wrap(e), te%anchor(e), te%caret(e), rects, n)
                    do j = 1, n
                        rects(1, j) = rects(1, j) + box%place(1)
                        rects(2, j) = rects(2, j) + box%place(2)
                    end do
                    call text_caret_position(cache, t%layout%font(e), t%shown_size(e), faces, &
                                             t%layout%widths(e), t%layout%wrap(e), te%caret(e), caret_x, caret_top, &
                                             line_height)
                    visible = te%blink_on
                    ! Unterstreichung des Vorschlags: dünne Streifen am unteren Rand der betroffenen Zeilen.
                    thick = max(1.0_c_float, 0.08_c_float * t%shown_size(e))
                    call text_line_rects(cache, t%layout%font(e), t%shown_size(e), faces, t%layout%widths(e), &
                                         t%layout%wrap(e), te%composition_start(e), &
                                         te%composition_start(e) + te%composition_length(e), under, underline)
                    if (n + underline > MARK_RECTS) underline = max(0, MARK_RECTS - n)
                    do j = 1, underline
                        under(1, j) = under(1, j) + box%place(1)
                        under(2, j) = under(2, j) + box%place(2) + under(4, j) - thick
                        under(4, j) = thick
                    end do
                    if (changed(box, rects, n, under, underline, visible, box%place(1) + caret_x, &
                                box%place(2) + caret_top, line_height, te%caret_color(:, e), &
                                te%selection_color(:, e))) then
                        box%mark_selection = n
                        box%mark_underline = underline
                        if (n + underline > 0) box%mark_rect(:, 1:n + underline) = rects(:, 1:n + underline)
                        if (underline > 0) box%mark_rect(:, n + 1:n + underline) = under(:, 1:underline)
                        box%mark_caret = [box%place(1) + caret_x - 1.0_c_float, box%place(2) + caret_top + 1.0_c_float, &
                                          2.0_c_float, max(1.0_c_float, line_height - 2.0_c_float)]
                        box%mark_caret_visible = visible
                        box%caret_color = te%caret_color(:, e)
                        box%selection_color = te%selection_color(:, e)
                        call touch(self, s)
                    end if
                end associate
            end do
        end associate
    end subroutine mark_elements

    ! Ob Marken oder Marke sich gegenüber dem Kasten ändern würden.
    logical function changed(box, rects, count, under, underline, visible, caret_x, caret_y, caret_height, &
                             caret_color, selection_color) result(different)
        type(ui_box), intent(in) :: box
        real(c_float), intent(in) :: rects(:, :), under(:, :)
        integer, intent(in) :: count, underline
        logical, intent(in) :: visible
        real(c_float), intent(in) :: caret_x, caret_y, caret_height, caret_color(4), selection_color(4)

        different = .true.
        if (box%mark_selection /= count .or. box%mark_underline /= underline) return
        if (box%mark_caret_visible .neqv. visible) return
        if (count > 0) then
            if (.not. all(box%mark_rect(:, 1:count) == rects(:, 1:count))) return
        end if
        if (underline > 0) then
            if (.not. all(box%mark_rect(:, count + 1:count + underline) == under(:, 1:underline))) return
        end if
        if (visible .and. .not. all(box%mark_caret(1:2) == [caret_x - 1.0_c_float, caret_y + 1.0_c_float])) return
        if (visible .and. box%mark_caret(4) /= max(1.0_c_float, caret_height - 2.0_c_float)) return
        if (.not. all(box%caret_color == caret_color)) return
        if (.not. all(box%selection_color == selection_color)) return
        different = .false.
    end function changed

    ! Platz für einen neuen Kasten oder eine neue Zeichnung: zuletzt frei gewordener zuerst, sonst ein neuer.
    subroutine push_free(list, count, slot)
        integer, allocatable, intent(inout) :: list(:)
        integer, intent(inout) :: count
        integer, intent(in) :: slot

        integer, allocatable :: grown(:)

        if (.not. allocated(list)) allocate (list(64))
        if (count == size(list)) then
            allocate (grown(2 * size(list)))
            grown(:count) = list(:count)
            call move_alloc(grown, list)
        end if
        count = count + 1
        list(count) = slot
    end subroutine push_free

    pure function handle_of(slot, generation) result(handle)
        integer, intent(in) :: slot, generation
        integer :: handle

        handle = (slot - 1) + ishft(iand(generation, GENERATION_LIMIT), SLOT_BITS)
    end function handle_of

    ! Legt einen Kasten an (ein weißes Rechteck dieser Lage in Ebene 0, Reihenfolge 0) und liefert seine Kennung; -1,
    ! wenn kein Platz mehr ist.
    function create_box(self, x, y, width, height) result(handle)
        class(ui_draw_list), intent(inout) :: self
        real(c_float), intent(in) :: x, y, width, height
        integer :: handle

        type(ui_box), allocatable :: grown(:)
        integer :: slot, generation

        handle = -1
        if (self%box_free_count > 0) then
            slot = self%box_free(self%box_free_count)
            self%box_free_count = self%box_free_count - 1
        else
            if (self%box_used >= SLOT_LIMIT) then
                call limit_miss("Kästen", 1, SLOT_LIMIT)
                return
            end if
            if (.not. allocated(self%boxes)) allocate (self%boxes(256))
            if (self%box_used == size(self%boxes)) then
                allocate (grown(min(2 * size(self%boxes), SLOT_LIMIT)))
                grown(:self%box_used) = self%boxes(:self%box_used)
                call move_alloc(grown, self%boxes)
            end if
            self%box_used = self%box_used + 1
            slot = self%box_used
        end if
        generation = self%boxes(slot)%generation
        self%boxes(slot) = ui_box()
        self%boxes(slot)%generation = generation
        self%boxes(slot)%alive = .true.
        self%boxes(slot)%text = ""
        self%boxes(slot)%place(1:4) = [x, y, width, height]
        self%serial = self%serial + 1
        self%boxes(slot)%serial = self%serial
        self%box_count = self%box_count + 1
        call join_section(self, slot)
        handle = handle_of(slot, generation)
    end function create_box

    ! Platz (ab 1) des lebenden Kastens mit dieser Kennung; 0, wenn es ihn nicht oder nicht mehr gibt.
    pure function box_slot(self, handle) result(slot)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: handle
        integer :: slot

        slot = 0
        if (handle < 0) return
        slot = iand(handle, SLOT_LIMIT - 1) + 1
        if (slot > self%box_used) then
            slot = 0
        else if (.not. self%boxes(slot)%alive) then
            slot = 0
        else if (handle_of(slot, self%boxes(slot)%generation) /= handle) then
            slot = 0
        end if
    end function box_slot

    subroutine remove_box(self, handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle

        integer :: slot

        slot = self%box_slot(handle)
        if (slot == 0) return
        call kill_box(self, slot)
        if (.not. self%boxes(slot)%retired) call push_free(self%box_free, self%box_free_count, slot)
    end subroutine remove_box

    ! Nimmt den Kasten aus seinem Abschnitt und zählt seine Generation weiter (nach der letzten ist der Platz
    ! ausgemustert und lebt nie wieder).
    subroutine kill_box(self, slot)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot

        call leave_section(self, slot)
        self%boxes(slot)%alive = .false.
        if (self%boxes(slot)%world) then
            self%boxes(slot)%world = .false.
            self%box_world_count = max(0, self%box_world_count - 1)
        end if
        if (allocated(self%boxes(slot)%text)) deallocate (self%boxes(slot)%text)
        self%boxes(slot)%generation = self%boxes(slot)%generation + 1
        if (self%boxes(slot)%generation > GENERATION_LIMIT) self%boxes(slot)%retired = .true.
        self%box_count = self%box_count - 1
    end subroutine kill_box

    function box_pen(self, slot) result(pen)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot
        type(ui_pen) :: pen

        integer :: e

        pen = self%boxes(slot)%pen
        ! Für das Skript trägt der Pinsel eines Elements die Größe der Angabe, nicht die gezeigte (mal Faktor der
        ! Textgröße): Ein gelesener und zurückgegebener Pinsel ändert sie so nie, eine neue Größe gilt als Angabe.
        e = self%boxes(slot)%element
        if (e == 0) return
        if (self%elements%kind(e) == ELEMENT_TEXT) pen%size = self%elements%layout%size(e)
    end function box_pen

    ! Platz des Elements, dem der Kasten auf dem Platz slot gehört (0: keinem, ein freier Kasten).
    pure integer function box_element(self, slot) result(e)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot

        e = 0
        if (slot < 1 .or. slot > self%box_used) return
        e = self%boxes(slot)%element
    end function box_element

    ! Den Kasten des Elements e neu aufnehmen lassen (seine Schriftseite hat inzwischen Zeichen bekommen).
    subroutine touch_element(self, e)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: e
        integer :: s

        if (e < 1 .or. e > self%elements%used) return
        if (self%elements%kind(e) == ELEMENT_CELLS) then
            s = self%cells_slot(self%elements%visual(e))
            if (s /= 0) call mark_rebuild(self, s)
            return
        end if
        s = self%box_slot(self%elements%visual(e))
        if (s /= 0) call touch(self, s)
    end subroutine touch_element

    ! Neuer Pinsel des Kastens auf dem Platz slot (aus box_slot).
    subroutine set_box_pen(self, slot, pen)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        type(ui_pen), intent(in) :: pen
        integer :: e
        logical :: new_font

        e = self%boxes(slot)%element
        if (e /= 0) then
            new_font = pen%font /= self%elements%layout%font(e)
            ! box_pen gibt bei Texten die Größe der Angabe heraus (ohne Faktor der Textgröße).
            if (new_font .or. pen%size /= self%elements%layout%size(e)) then
                if (new_font) self%elements%layout%font(e) = pen%font
                self%elements%layout%size(e) = pen%size
                self%elements%layout%text(e)%dirty = .true.
                call self%elements%invalidate(e)
            end if
        end if
        if (self%boxes(slot)%pen%file_image /= pen%file_image .and. self%boxes(slot)%section /= 0) then
            call mark_rebuild(self,self%boxes(slot)%section)
        end if
        self%boxes(slot)%pen = pen
        ! Gezeichnet wird in der gezeigten Größe (Angabe mal Faktor der Textgröße).
        if (e /= 0) then
            if (self%elements%kind(e) == ELEMENT_TEXT) self%boxes(slot)%pen%size = self%elements%shown_size(e)
        end if
        call touch(self, slot)
    end subroutine set_box_pen

    ! Mischart des Kastens (BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY); sie gilt für alle seine Exemplare (Füllung,
    ! Rand, Schatten, Text, Symbol). Ein unbekannter Wert bleibt ohne Wirkung. Die erste andere Art sorgt dafür, dass
    ! prepare die beiden Pipelines anlegt; ohne sie entstehen sie nie.
    subroutine set_box_blend(self, slot, blend)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        integer, intent(in) :: blend

        if (slot < 1 .or. slot > self%box_used) return
        if (blend < BLEND_NORMAL .or. blend > BLEND_MULTIPLY) return
        if (self%boxes(slot)%pen%blend == blend) return
        self%boxes(slot)%pen%blend = blend
        if (blend /= BLEND_NORMAL) self%blended = .true.
        call touch(self, slot)
    end subroutine set_box_blend

    ! Der Kasten zeigt die Ansicht auf dem Platz place (1 bis MAX_VIEWS) statt seines Bilds; 0 hebt auf. Wie
    ! bei einer Fläche wird der bisherige Filter gemerkt und die Ansicht standardmäßig scharf gelesen; Aufheben stellt
    ! den Filter wieder her. Ein späterer box_set_filter gilt, solange die Ansicht an ist.
    subroutine set_box_view(self, slot, place)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, place

        if (slot < 1 .or. slot > self%box_used) return
        if (place < 0 .or. place > MAX_VIEWS) return
        if (self%boxes(slot)%view == place) return
        if (self%boxes(slot)%view == 0) then
            self%boxes(slot)%saved_filter = self%boxes(slot)%pen%filter
            self%boxes(slot)%pen%filter = FILTER_SHARP
        else if (place == 0) then
            self%boxes(slot)%pen%filter = self%boxes(slot)%saved_filter
        end if
        self%boxes(slot)%view = place
        call touch(self, slot)
    end subroutine set_box_view

    ! Kästen ohne die Ansicht auf dem Platz place (0: alle Ansichten; Weltleeren, Entfernen der Ansicht). Der
    ! gemerkte Filter kommt zurück.
    subroutine clear_box_views(self, place)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: place
        integer :: slot

        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive .or. self%boxes(slot)%view == 0) cycle
            if (place == 0 .or. self%boxes(slot)%view == place) call self%set_box_view(slot, 0)
        end do
    end subroutine clear_box_views

    ! Neue Textur der Ansicht auf dem Platz place. Nur der Wechsel nimmt Kästen mit dieser Ansicht neu auf; der
    ! Inhalt derselben Textur (je Bild) kostet keine Geometrie.
    subroutine set_view_image(self, place, image)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: place
        type(c_ptr), intent(in) :: image

        integer :: slot

        if (place < 1 .or. place > MAX_VIEWS) return
        if (c_associated(self%view_images(place), image)) return
        self%view_images(place) = image
        do slot = 1, self%box_used
            if (self%boxes(slot)%alive .and. self%boxes(slot)%view == place) call touch(self, slot)
        end do
    end subroutine set_view_image

    ! Ob das Bild der Ansicht place vormultipliziert ist (Bühne). Ein Wechsel nimmt die Kästen mit ihr neu auf; ohne
    ! Bühne entsteht keine Pipeline und keine Prüfung je Stück.
    subroutine set_view_premultiplied(self, place, on)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: place
        logical, intent(in) :: on

        integer :: slot

        if (place < 1 .or. place > MAX_VIEWS) return
        if (self%view_premultiplied(place) .eqv. on) return
        self%view_premultiplied(place) = on
        if (on) then
            self%premultiplied_used = .true.
            self%blended = .true.
        end if
        do slot = 1, self%box_used
            if (self%boxes(slot)%alive .and. self%boxes(slot)%view == place) call touch(self, slot)
        end do
    end subroutine set_view_premultiplied

    ! Größe (Einheiten der Zeichenliste) des ersten Kastens, der die Ansicht place zeigt und zu sehen ist, nach der
    ! letzten Aufbereitung; found falsch ohne einen solchen. Daran richtet sich eine Ansicht, deren Größe dem Kasten
    ! folgt (ein Bild Verzug, weil die Oberfläche nach der Szene aufbereitet wird).
    subroutine view_box_size(self, place, size, found)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: place
        real(c_float), intent(out) :: size(2)
        logical, intent(out) :: found

        integer :: slot

        size = 0.0_c_float
        found = .false.
        if (place < 1 .or. place > MAX_VIEWS) return
        do slot = 1, self%box_used
            if (self%boxes(slot)%view /= place) cycle
            if (.not. box_on_screen(self, slot)) cycle
            size = self%boxes(slot)%place(3:4)
            found = .true.
            return
        end do
    end subroutine view_box_size

    ! Der Kasten zeigt das Bild eines 3D-Rechtecks (Platz 1 bis 4) statt seines Bilds; 0 löst die Bindung.
    ! Wie bei der Nebenansicht wird der bisherige Filter gemerkt und die Ansicht scharf gelesen, weil Abbild und Textur
    ! dieselbe Größe haben; Aufheben stellt den Filter wieder her.
    subroutine set_box_viewport(self, slot, place)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, place

        if (slot < 1 .or. slot > self%box_used) return
        if (place < 0 .or. place > 4) return
        if (self%boxes(slot)%viewport == place) return
        if (self%boxes(slot)%viewport == 0 .and. place > 0) then
            self%boxes(slot)%saved_filter = self%boxes(slot)%pen%filter
            self%boxes(slot)%pen%filter = FILTER_SHARP
        else if (place == 0) then
            self%boxes(slot)%pen%filter = self%boxes(slot)%saved_filter
        end if
        self%boxes(slot)%viewport = place
        call touch(self, slot)
    end subroutine set_box_viewport

    ! Neues Bild eines 3D-Rechtecks (NULL: keines). Wie bei der Nebenansicht nimmt nur der Wechsel der
    ! Textur die Kästen mit dieser Ansicht neu auf; neuer Inhalt derselben Textur kostet keine Geometrie.
    subroutine set_viewport_image(self, place, image)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: place
        type(c_ptr), intent(in) :: image

        integer :: slot

        if (place < 1 .or. place > 4) return
        if (c_associated(self%viewport_images(place), image)) return
        self%viewport_images(place) = image
        do slot = 1, self%box_used
            if (self%boxes(slot)%alive .and. self%boxes(slot)%viewport == place) call touch(self, slot)
        end do
    end subroutine set_viewport_image

    ! Ob ein Kasten nach Sichtbarkeit und Ausschnitt wirklich zu sehen ist. Für die Frage, ob eine Ansicht schon
    ! gezeichnet wird, zählt nur das: Ein Kasten ganz außerhalb seines Ausschnitts zeigt das Bild nicht, und die Kopie
    ! ins Ziel darf dann nicht entfallen.
    logical function box_on_screen(self, slot, frame) result(shown)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in), optional :: frame(2)

        integer :: section
        real(c_float) :: shift(2), clip(4), low(2), high(2)

        shown = .false.
        if (.not. self%boxes(slot)%alive) return
        if (.not. self%boxes(slot)%visible) return
        if (self%boxes(slot)%layer <= 0) return
        section = self%boxes(slot)%section
        if (section == 0) return
        if (.not. self%sections(section)%alive) return
        if (.not. self%sections(section)%visible) return
        shift = 0.0_c_float
        clip = [-1e20_c_float, -1e20_c_float, 1e20_c_float, 1e20_c_float]
        if (self%sections(section)%scroll_root /= 0) &
            call layout_transform(self%elements, self%sections(section)%scroll_root, shift, clip)
        low = self%boxes(slot)%place(1:2) + shift
        high = low + self%boxes(slot)%place(3:4)
        if (present(frame)) then
            low = max(low, 0.0_c_float)
            high = min(high, frame)
        end if
        shown = min(high(1), clip(3)) - max(low(1), clip(1)) > 0.0_c_float
        if (.not. shown) return
        shown = min(high(2), clip(4)) - max(low(2), clip(2)) > 0.0_c_float
    end function box_on_screen

    ! Ob ein Kasten das Bild dieses 3D-Rechtecks zeigt, in der Zeichenliste steht und zu sehen ist. Dann entfällt die
    ! Kopie des Bildes ins Ziel; der Kasten zeichnet es an seiner Stelle in der Reihenfolge der Oberfläche
    ! (Rendererseite: viewport_shown vor dem Kopieren). Ein gerade erst angelegter Kasten bekommt Ebene und Reihenfolge
    ! erst beim nächsten Aufbereiten; bis dahin bleibt es bei der Kopie (ein Bild lang steht das Bild dann doppelt,
    ! deckungsgleich).
    logical function viewport_shown(self, place, frame) result(shown)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: place
        real(c_float), intent(in), optional :: frame(2)

        integer :: slot

        shown = .false.
        if (place < 1 .or. place > 4) return
        do slot = 1, self%box_used
            if (self%boxes(slot)%viewport /= place) cycle
            if (present(frame)) then
                if (box_on_screen(self, slot, frame)) then
                    shown = .true.
                    return
                end if
            else if (box_on_screen(self, slot)) then
                shown = .true.
                return
            end if
        end do
    end function viewport_shown

    ! Ebene und Reihenfolge des sichtbaren Kastens, der dieses 3D-Rechteck zeigt und das Ansichtsrechteck rect (in den
    ! Einheiten der Oberfläche) enthält oder mit ihm übereinstimmt; found falsch, wenn keiner es zeigt. Daran hängen
    ! Griff und Umriss: Sie gehören an die Stelle ihres Bildes und unter die Elemente, die nach dem Kasten kommen. Der
    ! höchste Kasten einer Ansicht ist es nicht: Ein zweiter Kasten anderswo zeigt dasselbe Bild, ohne dass der Griff
    ! dorthin gehört (er zeichnete sonst über ein Fenster, das ihn verdecken müsste).
    subroutine viewport_layer(self, place, rect, layer, order, found)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: place
        real(c_float), intent(in) :: rect(4)
        integer, intent(out) :: layer, order
        logical, intent(out) :: found

        integer :: slot
        real(c_float) :: shift(2), clip(4), at(4)
        real(c_float), parameter :: TOLERANCE = 1.0_c_float

        layer = 0
        order = 0
        found = .false.
        if (place < 1 .or. place > 4) return
        do slot = 1, self%box_used
            if (self%boxes(slot)%viewport /= place) cycle
            if (.not. box_on_screen(self, slot)) cycle
            shift = 0.0_c_float
            if (self%boxes(slot)%section /= 0) then
                clip = [-1e20_c_float, -1e20_c_float, 1e20_c_float, 1e20_c_float]
                if (self%sections(self%boxes(slot)%section)%scroll_root /= 0) &
                    call layout_transform(self%elements, self%sections(self%boxes(slot)%section)%scroll_root, shift, clip)
            end if
            at = self%boxes(slot)%place(1:4)
            at(1:2) = at(1:2) + shift
            ! Enthält der Kasten das Ansichtsrechteck (eine Flächentoleranz gegen Rundung)?
            if (at(1) > rect(1) + TOLERANCE) cycle
            if (at(2) > rect(2) + TOLERANCE) cycle
            if (at(1) + at(3) < rect(1) + rect(3) - TOLERANCE) cycle
            if (at(2) + at(4) < rect(2) + rect(4) - TOLERANCE) cycle
            if (found .and. self%boxes(slot)%layer < layer) cycle
            if (found .and. self%boxes(slot)%layer == layer .and. self%boxes(slot)%order <= order) cycle
            layer = self%boxes(slot)%layer
            order = self%boxes(slot)%order
            found = .true.
        end do
    end subroutine viewport_layer

    ! Eine Textur, die ihr Besitzer freigibt (Video), verlässt auch die Kästen: Sie werden wieder einfarbig, statt
    ! eine freigegebene Textur zu binden (Vorbild text_layer%release_image).
    subroutine release_box_image(self, image)
        class(ui_draw_list), intent(inout) :: self
        type(c_ptr), intent(in) :: image

        type(ui_pen) :: pen
        integer :: slot

        if (.not. c_associated(image)) return
        do slot = 1, MAX_VIEWS
            if (c_associated(self%view_images(slot), image)) call self%set_view_image(slot, c_null_ptr)
        end do
        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive) cycle
            if (.not. c_associated(self%boxes(slot)%pen%image, image)) cycle
            pen = self%boxes(slot)%pen
            pen%image = c_null_ptr
            pen%file_image = 0
            call self%set_box_pen(slot, pen)
        end do
    end subroutine release_box_image

    ! Dateibilder nach Vorratsplatz verfolgen: Zwei fehlende Bilder haben denselben
    ! GPU-Zeiger, aber verschiedene Besitzer. Auch stehende Zeichenstücke binden neu.
    subroutine replace_file_image(self, old, new, texture)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: old, new
        type(c_ptr), intent(in) :: texture
        integer :: i
        logical :: changed
        if (old == 0) return
        do i=1,self%box_used
            if (.not.self%boxes(i)%alive .or. self%boxes(i)%pen%file_image /= old) cycle
            self%boxes(i)%pen%file_image = new
            self%boxes(i)%pen%image = texture
            call touch(self,i)
        end do
        do i=1,self%section_used
            associate (sec => self%sections(i))
                if (.not.sec%alive) cycle
                if (sec%pen%file_image == old) then
                    sec%pen%file_image = new
                    sec%pen%image = texture
                end if
                changed = .false.
                call rebind(sec%shown%runs,sec%shown%run_count)
                call rebind(sec%building%runs,sec%building%run_count)
                call rebind(sec%runs,sec%run_count)
                if (changed) call mark_rebuild(self,i)
            end associate
        end do
    contains
        subroutine rebind(runs, count)
            type(ui_run), allocatable, intent(inout) :: runs(:)
            integer, intent(in) :: count
            integer :: r
            do r=1,count
                if (runs(r)%file_image /= old) cycle
                changed = .true.
                runs(r)%file_image = new
                runs(r)%texture = texture
            end do
        end subroutine
    end subroutine

    ! Nur die Drehung des Texts am Pinsel ändern (ohne die Schriftangaben des Elements anzufassen).
    subroutine set_box_rotation(self, slot, rotation)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, rotation

        if (slot < 1 .or. slot > self%box_used) return
        if (.not. self%boxes(slot)%alive) return
        if (self%boxes(slot)%pen%rotation == rotation) return
        self%boxes(slot)%pen%rotation = rotation
        call touch(self, slot)
    end subroutine set_box_rotation

    ! Form und Lage: BOX_RECT mit x, y, Breite, Höhe; BOX_LINE mit x0, y0, x1, y1, Breite; BOX_TRIANGLE mit drei Ecken.
    subroutine set_box_place(self, slot, shape, place)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, shape
        real(c_float), intent(in) :: place(6)

        if (.not. all(abs(place) <= huge(place))) return
        if (self%boxes(slot)%shape == shape .and. all(self%boxes(slot)%place == place)) return
        ! Eine neue eigene Lage löst die Anheftung an einen Weltpunkt, denn sie sagt, wo der Kasten stehen soll.
        if (self%boxes(slot)%world) self%box_world_count = max(0, self%box_world_count - 1)
        self%boxes(slot)%world = .false.
        self%boxes(slot)%world_shown = .true.
        self%boxes(slot)%world_entity = -1
        self%boxes(slot)%shape = shape
        self%boxes(slot)%place = place
        call touch(self, slot)
    end subroutine set_box_place

    ! Form eines Kastens wechseln, ohne seine Lage zu ändern (Symbol an oder aus). Der Pinsel trägt Textur und
    ! Ausschnitt des Symbols; ihn setzt der Aufrufer vorher mit set_box_pen.
    subroutine set_box_shape(self, slot, shape)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, shape

        if (shape < BOX_RECT .or. shape > BOX_FORM) return
        if (self%boxes(slot)%shape == shape) return
        self%boxes(slot)%shape = shape
        call touch(self, slot)
    end subroutine set_box_shape

    ! Nach einer Neuanlage der GPU-Objekte (etwa ein Wechsel des Tiefenformats) tragen die Kästen die neuen
    ! Texturen der Symbolseiten. sizes und textures gehören zu den Seiten der Textschicht, in deren Folge.
    subroutine relink_symbols(self, sizes, textures)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: sizes(:)
        type(c_ptr), intent(in) :: textures(:)
        integer :: slot, i

        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive) cycle
            if (self%boxes(slot)%shape /= BOX_SYMBOL) cycle
            do i = 1, min(size(sizes), size(textures))
                if (sizes(i) == self%boxes(slot)%pen%symbol_size) then
                    self%boxes(slot)%pen%symbol_texture = textures(i)
                    call touch(self, slot)
                    exit
                end if
            end do
        end do
    end subroutine relink_symbols

    ! Plätze aller lebenden Kästen, die ein Symbol tragen, samt dem Namen, den das Skript gab. Die API gibt ihnen
    ! nach einem Wechsel die Stufen des Themas (api_boxes%refresh_symbols).
    subroutine symbol_boxes(self, slots, count)
        class(ui_draw_list), intent(in) :: self
        integer, allocatable, intent(out) :: slots(:)
        integer, intent(out) :: count

        integer :: slot

        count = 0
        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive) cycle
            if (.not. allocated(self%boxes(slot)%pen%symbol_name)) cycle
            if (len_trim(self%boxes(slot)%pen%symbol_name) == 0) cycle
            count = count + 1
        end do
        allocate (slots(max(count, 1)))
        count = 0
        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive) cycle
            if (.not. allocated(self%boxes(slot)%pen%symbol_name)) cycle
            if (len_trim(self%boxes(slot)%pen%symbol_name) == 0) cycle
            count = count + 1
            slots(count) = slot
        end do
    end subroutine symbol_boxes

    ! Plätze aller lebenden Kästen, die an einem Weltpunkt hängen (engine_anchors projiziert sie je Bild).
    subroutine world_boxes(self, slots, count)
        class(ui_draw_list), intent(in) :: self
        integer, allocatable, intent(inout) :: slots(:)
        integer, intent(out) :: count

        integer :: slot

        count = 0
        if (self%box_world_count == 0) return
        if (allocated(slots)) then
            if (size(slots) < self%box_world_count) then
                deallocate (slots)
                allocate (slots(self%box_world_count))
            end if
        else
            allocate (slots(self%box_world_count))
        end if
        do slot = 1, self%box_used
            if (.not. self%boxes(slot)%alive) cycle
            if (.not. self%boxes(slot)%world) cycle
            count = count + 1
            slots(count) = slot
        end do
    end subroutine world_boxes

    ! Ob der Kasten an einem Weltpunkt hängt, dazu seine Entity (Kennung oder -1) und den Punkt (an einer Entity
    ! in ihrem Raum).
    pure subroutine box_world(self, slot, attached, entity, point)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot
        logical, intent(out) :: attached
        integer, intent(out) :: entity
        real(c_float), intent(out) :: point(3)

        attached = .false.
        entity = -1
        point = 0.0_c_float
        if (slot < 1 .or. slot > self%box_used) return
        if (.not. self%boxes(slot)%alive) return
        attached = self%boxes(slot)%world
        entity = self%boxes(slot)%world_entity
        point = self%boxes(slot)%world_offset
    end subroutine box_world

    ! Heftet den Kasten an den Weltpunkt; seine Lage place bleibt die eigene (der Versatz kommt erst beim
    ! Zeichnen dazu). An einer Entity ist der Punkt ein Versatz in ihrem Raum.
    subroutine attach_box_world(self, slot, point)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: point(3)

        if (slot < 1 .or. slot > self%box_used) return
        if (.not. self%boxes(slot)%alive) return
        if (.not. all(abs(point) <= huge(point))) return
        if (.not. self%boxes(slot)%world) then
            self%boxes(slot)%world = .true.
            self%boxes(slot)%world_shown = .true.
            self%box_world_count = self%box_world_count + 1
        end if
        self%boxes(slot)%world_offset = point
        call touch(self, slot)
    end subroutine attach_box_world

    ! Löst den Kasten vom Weltpunkt; er steht danach wieder an seiner eigenen Lage.
    subroutine detach_box_world(self, slot)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot

        if (slot < 1 .or. slot > self%box_used) return
        if (.not. self%boxes(slot)%world) return
        self%boxes(slot)%world = .false.
        self%boxes(slot)%world_shown = .true.
        self%boxes(slot)%world_entity = -1
        self%box_world_count = max(0, self%box_world_count - 1)
        call touch(self, slot)
    end subroutine detach_box_world

    ! Kennung der tragenden Entity (-1: keine).
    subroutine set_box_world_entity(self, slot, entity)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, entity

        if (slot < 1 .or. slot > self%box_used) return
        if (self%boxes(slot)%world_entity == entity) return
        self%boxes(slot)%world_entity = entity
        if (self%boxes(slot)%world) call touch(self, slot)
    end subroutine set_box_world_entity

    ! Welcher Punkt des Kastens am projizierten Punkt liegt (Anteile 0..1, Vorgabe 0,5 / 0,5).
    subroutine set_box_world_anchor(self, slot, x, y)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y

        if (slot < 1 .or. slot > self%box_used) return
        if (.not. all(abs([x, y]) <= huge(x))) return
        if (all(self%boxes(slot)%world_anchor == [x, y])) return
        self%boxes(slot)%world_anchor = [x, y]
        if (self%boxes(slot)%world) call touch(self, slot)
    end subroutine set_box_world_anchor

    ! Je Bild aus engine_anchors: der projizierte Punkt und ob er im Bild vor der Kamera liegt.
    subroutine set_box_world_projection(self, slot, x, y, shown)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y
        logical, intent(in) :: shown

        if (slot < 1 .or. slot > self%box_used) return
        if (.not. self%boxes(slot)%world) return
        ! .eqv. bindet schwächer als .and.: ohne Klammern bliebe ein einmal ausgeblendeter Kasten aus, sobald sein
        ! Punkt sich bewegt hätte.
        if ((self%boxes(slot)%world_shown .eqv. shown) .and. all(self%boxes(slot)%world_point == [x, y])) return
        self%boxes(slot)%world_point = [x, y]
        self%boxes(slot)%world_shown = shown
        call touch(self, slot)
    end subroutine set_box_world_projection

    ! Text behält seinen Inhalt, ein Rechteck übernimmt alle vier Maße. Ein Symbol ist ebenfalls ein
    ! Rechteck und nimmt alle vier Maße, ohne seine Form zu verlieren.
    subroutine set_element_rect(self, slot, rect)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: rect(4)
        if (self%boxes(slot)%shape == BOX_TEXT) then
            if (all(self%boxes(slot)%place(1:2) == rect(1:2))) return
            self%boxes(slot)%place(1:2) = rect(1:2)
            call touch(self, slot)
        else if (self%boxes(slot)%shape == BOX_SYMBOL .or. self%boxes(slot)%shape == BOX_FORM) then
            if (all(self%boxes(slot)%place(1:4) == rect)) return
            self%boxes(slot)%place(1:4) = rect
            call touch(self, slot)
        else
            call self%set_box_place(slot, BOX_RECT, [rect, 0.0_c_float, 0.0_c_float])
        end if
    end subroutine set_element_rect

    ! Text (UTF-8) mit der linken oberen Ecke der ersten Zeile bei (x, y); Schrift und Zeilenhöhe aus dem Pinsel.
    subroutine set_box_text(self, slot, x, y, text)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text

        if (.not. all(abs([x, y]) <= huge(x))) return
        associate (box => self%boxes(slot))
            if (box%shape == BOX_TEXT .and. box%place(1) == x .and. box%place(2) == y) then
                if (len(box%text) == len(text)) then
                    if (box%text == text) return
                end if
            end if
            box%shape = BOX_TEXT
            box%place = 0.0_c_float
            box%place(1:2) = [x, y]
            box%text = text
        end associate
        call touch(self, slot)
    end subroutine set_box_text

    ! Nur der Text eines Kastens, Lage und Pinsel bleiben (wie label.text in Godot). War der Kasten noch kein
    ! Text, wird er einer an seiner linken oberen Ecke (Rechteck aus box x y: Text bei x, y). Eine Anheftung an einen
    ! Weltpunkt bleibt bestehen.
    subroutine set_box_string(self, slot, text)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        character(len=*), intent(in) :: text

        associate (box => self%boxes(slot))
            if (box%shape == BOX_TEXT .and. allocated(box%text)) then
                if (len(box%text) == len(text)) then
                    if (box%text == text) return
                end if
            end if
            if (box%shape /= BOX_TEXT) then
                box%shape = BOX_TEXT
                box%place(3:) = 0.0_c_float
            end if
            box%text = text
        end associate
        call touch(self, slot)
    end subroutine set_box_string

    ! Verschiebt den Kasten, ohne Form, Größe oder Text zu ändern: Rechteck, Bild, Symbol und Text mit der
    ! linken oberen Ecke nach (x, y), Strecke und Dreieck so, dass ihr erster Punkt dort liegt. Löst wie jede neue
    ! eigene Lage eine Anheftung an einen Weltpunkt.
    subroutine set_box_position(self, slot, x, y)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y

        real(c_float) :: place(6), shift(2)

        if (.not. all(abs([x, y]) <= huge(x))) return
        place = self%boxes(slot)%place
        shift = [x, y] - place(1:2)
        select case (self%boxes(slot)%shape)
        case (BOX_LINE)
            place(1:4) = place(1:4) + [shift, shift]
        case (BOX_TRIANGLE)
            place = place + [shift, shift, shift]
        case default
            place(1:2) = [x, y]
        end select
        ! Form und Inhalt (auch ein Text) bleiben; eine Anheftung löst sich auch, wenn die Lage gleich bleibt
        ! (set_box_place kehrt bei gleicher Lage vorher zurück).
        if (all(self%boxes(slot)%place == place) .and. .not. self%boxes(slot)%world) return
        if (self%boxes(slot)%world) self%box_world_count = max(0, self%box_world_count - 1)
        self%boxes(slot)%world = .false.
        self%boxes(slot)%world_shown = .true.
        self%boxes(slot)%world_entity = -1
        self%boxes(slot)%place = place
        call touch(self, slot)
    end subroutine set_box_position

    ! Form und eigene Lage eines Kastens (BOX_*, place wie bei set_box_place), für Prüfungen.
    pure subroutine box_shape_place(self, slot, shape, place)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot
        integer, intent(out) :: shape
        real(c_float), intent(out) :: place(6)

        shape = self%boxes(slot)%shape
        place = self%boxes(slot)%place
    end subroutine box_shape_place

    subroutine set_box_visible(self, slot, visible)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: visible

        if (self%boxes(slot)%visible .eqv. visible) return
        self%boxes(slot)%visible = visible
        call touch(self, slot)
    end subroutine set_box_visible

    ! Ebene (0 bis UI_LAYERS - 1) und Reihenfolge darin; der Kasten wechselt in den Abschnitt dazu und kommt dort nach
    ! der Folge des Anlegens an seinen Platz.
    subroutine set_box_layer(self, slot, layer, order)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot, layer, order

        integer :: wanted_layer, wanted_order

        wanted_layer = min(max(layer, 0), UI_LAYERS - 1)
        wanted_order = min(max(order, -ORDER_LIMIT), ORDER_LIMIT)
        if (self%boxes(slot)%layer == wanted_layer .and. self%boxes(slot)%order == wanted_order) return
        call leave_section(self, slot)
        self%boxes(slot)%layer = wanted_layer
        self%boxes(slot)%order = wanted_order
        call join_section(self, slot)
    end subroutine set_box_layer

    subroutine box_layer(self, slot, layer, order)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: slot
        integer, intent(out) :: layer, order

        layer = self%boxes(slot)%layer
        order = self%boxes(slot)%order
    end subroutine box_layer

    ! Merkt den Kasten für die nächste Aufbereitung vor (nur seine Exemplare, wenn ihre Zahl und Textur bleiben).
    subroutine touch(self, slot)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot

        if (self%boxes(slot)%touched) return
        self%boxes(slot)%touched = .true.
        call push_free(self%touched, self%touched_count, slot)
    end subroutine touch

    subroutine mark_rebuild(self, section)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        if (self%sections(section)%rebuild) return
        self%sections(section)%rebuild = .true.
        self%pending = self%pending + 1
    end subroutine mark_rebuild

    ! Hängt den Kasten in den Abschnitt seiner Ebene und Reihenfolge (legt ihn an, wenn es ihn nicht gibt), nach der
    ! Folge des Anlegens.
    subroutine join_section(self, slot)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: section, at

        section = find_box_section(self, self%boxes(slot)%layer, self%boxes(slot)%order)
        if (section == 0) then
            section = new_section(self, KIND_BOXES, self%boxes(slot)%layer, self%boxes(slot)%order)
            if (section == 0) return
        end if
        associate (sec => self%sections(section))
            ! Von hinten suchen: Neue Kästen gehören fast immer ans Ende.
            at = sec%tail
            do while (at /= 0)
                if (self%boxes(at)%serial < self%boxes(slot)%serial) exit
                at = self%boxes(at)%prev
            end do
            self%boxes(slot)%prev = at
            if (at == 0) then
                self%boxes(slot)%next = sec%head
                sec%head = slot
            else
                self%boxes(slot)%next = self%boxes(at)%next
                self%boxes(at)%next = slot
            end if
            if (self%boxes(slot)%next == 0) then
                sec%tail = slot
            else
                self%boxes(self%boxes(slot)%next)%prev = slot
            end if
            sec%members = sec%members + 1
        end associate
        self%boxes(slot)%section = section
        call mark_rebuild(self, section)
    end subroutine join_section

    ! Nimmt den Kasten aus seinem Abschnitt; ein leerer Abschnitt verschwindet.
    subroutine leave_section(self, slot)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: section

        section = self%boxes(slot)%section
        if (section == 0) return
        associate (box => self%boxes(slot), sec => self%sections(section))
            if (box%prev == 0) then
                sec%head = box%next
            else
                self%boxes(box%prev)%next = box%next
            end if
            if (box%next == 0) then
                sec%tail = box%prev
            else
                self%boxes(box%next)%prev = box%prev
            end if
            box%prev = 0
            box%next = 0
            box%section = 0
            sec%members = sec%members - 1
        end associate
        if (self%sections(section)%members == 0) then
            call kill_section(self, section)
            if (.not. self%sections(section)%retired) &
                call push_free(self%section_free, self%section_free_count, section)
        else
            call mark_rebuild(self, section)
        end if
    end subroutine leave_section

    ! Abschnitt der Kästen dieser Ebene und Reihenfolge; 0, wenn es keinen gibt.
    pure function find_box_section(self, layer, order) result(section)
        type(ui_draw_list), intent(in) :: self
        integer, intent(in) :: layer, order
        integer :: section

        integer :: low, high, middle, candidate

        section = 0
        low = 1
        high = self%layers(layer)%count
        do while (low <= high)
            middle = (low + high) / 2
            candidate = self%layers(layer)%items(middle)
            if (before(self%sections(candidate), order, KIND_BOXES, 0_int64)) then
                low = middle + 1
            else
                high = middle - 1
            end if
        end do
        if (low > self%layers(layer)%count) return
        candidate = self%layers(layer)%items(low)
        if (self%sections(candidate)%kind == KIND_BOXES .and. self%sections(candidate)%order == order) section = candidate
    end function find_box_section

    ! Ob der Abschnitt in seiner Ebene vor (Reihenfolge, Art, Anlegen) liegt.
    pure function before(sec, order, kind, serial) result(earlier)
        type(ui_section), intent(in) :: sec
        integer, intent(in) :: order, kind
        integer(int64), intent(in) :: serial
        logical :: earlier

        if (sec%order /= order) then
            earlier = sec%order < order
        else if (sec%kind /= kind) then
            earlier = sec%kind < kind
        else
            earlier = sec%serial < serial
        end if
    end function before

    ! Legt einen Abschnitt an und ordnet ihn in seine Ebene ein; 0 ohne Platz.
    function new_section(self, kind, layer, order) result(section)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: kind, layer, order
        integer :: section

        type(ui_section), allocatable :: grown(:)
        integer :: generation

        section = 0
        if (self%section_free_count > 0) then
            section = self%section_free(self%section_free_count)
            self%section_free_count = self%section_free_count - 1
        else
            if (self%section_used >= SLOT_LIMIT) then
                call limit_miss("Abschnitte der Zeichenliste", 1, SLOT_LIMIT)
                return
            end if
            if (.not. allocated(self%sections)) allocate (self%sections(64))
            if (self%section_used == size(self%sections)) then
                allocate (grown(min(2 * size(self%sections), SLOT_LIMIT)))
                grown(:self%section_used) = self%sections(:self%section_used)
                call move_alloc(grown, self%sections)
            end if
            self%section_used = self%section_used + 1
            section = self%section_used
        end if
        generation = self%sections(section)%generation
        call reset_section(self%sections(section))
        self%sections(section)%generation = generation
        self%sections(section)%alive = .true.
        self%sections(section)%kind = kind
        self%sections(section)%layer = layer
        self%sections(section)%order = order
        self%serial = self%serial + 1
        self%sections(section)%serial = self%serial
        call insert_in_layer(self, section)
    end function new_section

    ! Setzt einen Abschnitt zurück, behält aber den Speicher seiner Stücke und Zeichnungen.
    subroutine reset_section(sec)
        type(ui_section), intent(inout) :: sec

        sec%window_owner = .false.
        sec%element_owned = .false.
        sec%scroll_root = 0
        sec%kind = KIND_BOXES
        sec%layer = 0
        sec%order = 0
        sec%serial = 0
        sec%alive = .false.
        sec%visible = .true.
        sec%start = 0
        sec%room = 0
        sec%count = 0
        sec%run_count = 0
        sec%rebuild = .false.
        sec%head = 0
        sec%tail = 0
        sec%members = 0
        call sec%shown%reset()
        call sec%building%reset()
        sec%open = .false.
        sec%pen = ui_pen()
        sec%cell_element = 0
        sec%cell_rect = 0.0_c_float
        sec%cell_first_row = 0
        sec%cell_last_row = 0
        sec%cell_first_column = 0
        sec%cell_last_column = 0
        sec%cell_columns = 0
        sec%cell_rows = 0
        sec%cell_patch = .false.
        sec%cell_patch_first_row = 0
        sec%cell_patch_last_row = 0
        sec%cell_patch_first_column = 0
        sec%cell_patch_last_column = 0
    end subroutine reset_section

    subroutine insert_in_layer(self, section)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        integer, allocatable :: grown(:)
        integer :: at, layer

        layer = self%sections(section)%layer
        associate (list => self%layers(layer))
            if (.not. allocated(list%items)) allocate (list%items(16))
            if (list%count == size(list%items)) then
                allocate (grown(2 * size(list%items)))
                grown(:list%count) = list%items(:list%count)
                call move_alloc(grown, list%items)
            end if
            at = list%count
            do while (at >= 1)
                if (before(self%sections(list%items(at)), self%sections(section)%order, self%sections(section)%kind, &
                           self%sections(section)%serial)) exit
                list%items(at + 1) = list%items(at)
                at = at - 1
            end do
            list%items(at + 1) = section
            list%count = list%count + 1
        end associate
    end subroutine insert_in_layer

    subroutine remove_from_layer(self, section)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        integer :: at, layer

        layer = self%sections(section)%layer
        associate (list => self%layers(layer))
            do at = 1, list%count
                if (list%items(at) == section) exit
            end do
            if (at > list%count) return
            list%items(at:list%count - 1) = list%items(at + 1:list%count)
            list%count = list%count - 1
        end associate
    end subroutine remove_from_layer

    ! Entfernt einen Abschnitt: sein Bereich wird ein Loch, seine Generation zählt weiter.
    subroutine kill_section(self, section)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        call remove_from_layer(self, section)
        associate (sec => self%sections(section))
            self%holes = self%holes + sec%room
            if (sec%rebuild) self%pending = self%pending - 1
            if (sec%cell_patch) self%cell_patches = max(0, self%cell_patches - 1)
            if (sec%kind == KIND_DRAWING) self%drawing_count = self%drawing_count - 1
            sec%alive = .false.
            sec%rebuild = .false.
            sec%cell_patch = .false.
            sec%room = 0
            sec%count = 0
            sec%generation = sec%generation + 1
            if (sec%generation > GENERATION_LIMIT) sec%retired = .true.
        end associate
    end subroutine kill_section

    ! Legt eine Zeichnung in dieser Ebene und Reihenfolge an (leer) und liefert ihre Kennung; -1 ohne Platz.
    function create_drawing(self, layer, order) result(handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: layer, order
        integer :: handle

        integer :: section

        handle = -1
        section = new_section(self, KIND_DRAWING, min(max(layer, 0), UI_LAYERS - 1), &
                              min(max(order, -ORDER_LIMIT), ORDER_LIMIT))
        if (section == 0) return
        self%drawing_count = self%drawing_count + 1
        handle = handle_of(section, self%sections(section)%generation)
    end function create_drawing

    ! Platz der lebenden Zeichnung mit dieser Kennung; 0, wenn es sie nicht oder nicht mehr gibt.
    pure function drawing_slot(self, handle) result(section)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: handle
        integer :: section

        section = 0
        if (handle < 0) return
        section = iand(handle, SLOT_LIMIT - 1) + 1
        if (section > self%section_used) then
            section = 0
        else if (.not. self%sections(section)%alive .or. self%sections(section)%kind /= KIND_DRAWING) then
            section = 0
        else if (handle_of(section, self%sections(section)%generation) /= handle) then
            section = 0
        end if
    end function drawing_slot

    subroutine remove_drawing(self, handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle

        integer :: section

        section = self%drawing_slot(handle)
        if (section == 0) return
        call kill_section(self, section)
        if (.not. self%sections(section)%retired) call push_free(self%section_free, self%section_free_count, section)
    end subroutine remove_drawing

    subroutine set_drawing_layer(self, section, layer, order)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section, layer, order

        integer :: wanted_layer, wanted_order

        wanted_layer = min(max(layer, 0), UI_LAYERS - 1)
        wanted_order = min(max(order, -ORDER_LIMIT), ORDER_LIMIT)
        if (self%sections(section)%layer == wanted_layer .and. self%sections(section)%order == wanted_order) return
        call remove_from_layer(self, section)
        self%sections(section)%layer = wanted_layer
        self%sections(section)%order = wanted_order
        call insert_in_layer(self, section)
    end subroutine set_drawing_layer

    subroutine drawing_layer(self, section, layer, order)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: section
        integer, intent(out) :: layer, order

        layer = self%sections(section)%layer
        order = self%sections(section)%order
    end subroutine drawing_layer

    subroutine set_drawing_visible(self, section, visible)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        logical, intent(in) :: visible

        self%sections(section)%visible = visible
    end subroutine set_drawing_visible

    ! Zellraster: ein Abschnitt je Element, den die Zeichenliste aus den Zellen füllt. Kennungen wie bei
    ! Zeichnungen.
    function create_cells(self, element) result(handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: element
        integer :: handle, section

        handle = -1
        section = new_section(self, KIND_CELLS, 0, 0)
        if (section == 0) return
        self%sections(section)%cell_element = element
        call mark_rebuild(self, section)
        handle = handle_of(section, self%sections(section)%generation)
    end function create_cells

    pure function cells_slot(self, handle) result(section)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: handle
        integer :: section

        section = 0
        if (handle < 0) return
        section = iand(handle, SLOT_LIMIT - 1) + 1
        if (section > self%section_used) then
            section = 0
        else if (.not. self%sections(section)%alive .or. self%sections(section)%kind /= KIND_CELLS) then
            section = 0
        else if (handle_of(section, self%sections(section)%generation) /= handle) then
            section = 0
        end if
    end function cells_slot

    subroutine remove_cells(self, handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: section

        section = self%cells_slot(handle)
        if (section == 0) return
        call kill_section(self, section)
        if (.not. self%sections(section)%retired) &
            call push_free(self%section_free, self%section_free_count, section)
    end subroutine remove_cells

    ! Besitzer des Abschnitts (window bleibt beim Weltleeren); Elementabschnitte sind verwaltet.
    subroutine set_cells_owner(self, handle, window)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        logical, intent(in) :: window
        integer :: section

        section = self%cells_slot(handle)
        if (section == 0) return
        self%sections(section)%window_owner = window
        self%sections(section)%element_owned = .true.
    end subroutine set_cells_owner

    subroutine set_cells_layer(self, section, layer, order)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section, layer, order
        integer :: wanted_layer, wanted_order

        wanted_layer = min(max(layer, 0), UI_LAYERS - 1)
        wanted_order = min(max(order, -ORDER_LIMIT), ORDER_LIMIT)
        if (self%sections(section)%layer == wanted_layer .and. self%sections(section)%order == wanted_order) return
        call remove_from_layer(self, section)
        self%sections(section)%layer = wanted_layer
        self%sections(section)%order = wanted_order
        call insert_in_layer(self, section)
    end subroutine set_cells_layer

    subroutine set_cells_visible(self, section, visible)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        logical, intent(in) :: visible

        self%sections(section)%visible = visible
    end subroutine set_cells_visible

    ! Neues Rechteck des Elements; der sichtbare Bereich hängt daran, also alles neu aufnehmen.
    subroutine set_cells_rect(self, section, rect)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        real(c_float), intent(in) :: rect(4)

        if (all(self%sections(section)%cell_rect == rect)) return
        self%sections(section)%cell_rect = rect
        call mark_rebuild(self, section)
    end subroutine set_cells_rect

    ! Schrift und Größe des Elements in die Maße des Gitters übernehmen (Vorschub und Zeilenhöhe). Wechseln sie,
    ! muss der Abschnitt neu aufgenommen werden.
    subroutine set_cells_metrics(self, element, section, faces)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: element, section
        type(type_face), intent(in) :: faces(:)
        integer :: g, font
        real(c_float) :: pixel_height, advance, line_height

        g = self%elements%cells%grid_of(element)
        if (g == 0) return
        font = self%elements%layout%font(element)
        pixel_height = self%elements%layout%size(element)
        associate (grid => self%elements%cells%grids(g))
            if (grid%font == font .and. grid%size == pixel_height .and. grid%metrics_known) return
            grid%font = font
            grid%size = pixel_height
            grid%metrics_known = .true.
        end associate
        call face_metrics(faces, font, pixel_height, advance, line_height)
        call self%elements%cells%set_metrics(element, advance, line_height)
        call mark_rebuild(self, section)
    end subroutine set_cells_metrics

    ! Nach einem geänderten Bereich im Gitter (Skript schreibt die Felder): Passt er in den aufgenommenen sichtbaren
    ! Bereich, merkt sich der Abschnitt nur diese Zellen (settle schreibt dann nur ihre Exemplare). Sonst, und wenn
    ! Spalten, Zeilen, Maße oder der Bildlauf den Bereich verschieben, wird alles neu aufgenommen.
    subroutine cells_update(self, handle)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: s, section, g, r1, r2, c1, c2, br1, br2, bc1, bc2, fr, lr, fc, lc, er1, er2, shift
        logical :: full

        s = self%elements%resolve(handle)
        if (s == 0) return
        if (self%elements%kind(s) /= ELEMENT_CELLS) return
        section = self%cells_slot(self%elements%visual(s))
        if (section == 0) return
        g = self%elements%cells%grid_of(s)
        if (g == 0) return
        call self%set_cells_rect(section, self%elements%rect(:,s))
        call self%elements%cells%take_changes(s, full, r1, r2, c1, c2)
        if (full) then
            call mark_rebuild(self, section)
            return
        end if
        associate (grid => self%elements%cells%grids(g), sec => self%sections(section))
            call cells_band(grid, sec%cell_rect(3), sec%cell_rect(4), br1, br2, bc1, bc2)
            if (br1 == 0 .or. sec%cell_first_row == 0) then
                call mark_rebuild(self, section)
                return
            end if
            if (br1 /= sec%cell_first_row .or. br2 /= sec%cell_last_row .or. &
                bc1 /= sec%cell_first_column .or. bc2 /= sec%cell_last_column) then
                ! Der sichtbare Bereich hat sich verschoben. Bei gleicher Zahl von Zeilen und Spalten bleiben die
                ! Zeilenplätze (Ring): Nur die neu sichtbaren Zeilen werden geschrieben, die übrigen behalten ihre
                ! Exemplare an ihren Inhaltsorten. Sonst (andere Zeilenzahl, andere Spalten) alles neu aufnehmen.
                if (bc1 /= sec%cell_first_column .or. bc2 /= sec%cell_last_column .or. &
                    br2 - br1 + 1 /= sec%cell_rows) then
                    call mark_rebuild(self, section)
                    return
                end if
                shift = abs(br1 - sec%cell_first_row)
                if (shift >= sec%cell_rows) then
                    call mark_rebuild(self, section)
                    return
                end if
                if (br1 > sec%cell_first_row) then
                    er1 = sec%cell_last_row + 1
                    er2 = br2
                else
                    er1 = br1
                    er2 = sec%cell_first_row - 1
                end if
                if (r1 > 0) then
                    fr = max(r1, br1)
                    lr = min(r2, br2)
                    fc = max(c1, bc1)
                    lc = min(c2, bc2)
                    if (fr <= lr .and. fc <= lc) then
                        fr = min(fr, er1)
                        lr = max(lr, er2)
                        fc = min(fc, sec%cell_first_column)
                        lc = max(lc, sec%cell_last_column)
                    else
                        fr = er1
                        lr = er2
                        fc = sec%cell_first_column
                        lc = sec%cell_last_column
                    end if
                else
                    fr = er1
                    lr = er2
                    fc = sec%cell_first_column
                    lc = sec%cell_last_column
                end if
                sec%cell_first_row = br1
                sec%cell_last_row = br2
                call add_cell_patch(self, section, fr, lr, fc, lc)
                return
            end if
            if (r1 == 0) return
            fr = max(r1, sec%cell_first_row)
            lr = min(r2, sec%cell_last_row)
            fc = max(c1, sec%cell_first_column)
            lc = min(c2, sec%cell_last_column)
            if (fr > lr .or. fc > lc) return
            call add_cell_patch(self, section, fr, lr, fc, lc)
        end associate
    end subroutine cells_update

    ! Merkt einen Bereich zum Schreiben nur seiner Exemplare vor; überlappende Bereiche werden zusammengefasst.
    subroutine add_cell_patch(self, section, first_row, last_row, first_column, last_column)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section, first_row, last_row, first_column, last_column

        associate (sec => self%sections(section))
            if (first_row > last_row .or. first_column > last_column) return
            if (sec%cell_patch) then
                sec%cell_patch_first_row = min(sec%cell_patch_first_row, first_row)
                sec%cell_patch_last_row = max(sec%cell_patch_last_row, last_row)
                sec%cell_patch_first_column = min(sec%cell_patch_first_column, first_column)
                sec%cell_patch_last_column = max(sec%cell_patch_last_column, last_column)
            else
                sec%cell_patch = .true.
                sec%cell_patch_first_row = first_row
                sec%cell_patch_last_row = last_row
                sec%cell_patch_first_column = first_column
                sec%cell_patch_last_column = last_column
                self%cell_patches = self%cell_patches + 1
            end if
        end associate
    end subroutine add_cell_patch

    ! Alle Zellraster neu aufnehmen (Palette oder Zeilen-/Spaltenmaße aller Gitter geändert).
    subroutine cells_touch_all(self)
        class(ui_draw_list), intent(inout) :: self
        integer :: i

        do i = 1, self%section_used
            if (.not. self%sections(i)%alive .or. self%sections(i)%kind /= KIND_CELLS) cycle
            call mark_rebuild(self, i)
        end do
    end subroutine cells_touch_all

    ! x, an dem eine Spalte im Inhalt beginnt, und y, an dem eine Zeile beginnt (Inhaltskoordinaten).
    pure real(c_float) function cell_column_x(grid, column) result(x)
        type(cells_grid), intent(in) :: grid
        integer, intent(in) :: column
        integer :: c

        x = 0.0_c_float
        do c = 1, column - 1
            if (grid%hidden(c) /= 0) cycle
            x = x + max(grid%column_chars(c), 0.0_c_float) * grid%advance
            x = x + max(grid%column_gap(c), 0.0_c_float) * grid%advance
        end do
    end function cell_column_x

    pure real(c_float) function cell_row_y(grid, row) result(y)
        type(cells_grid), intent(in) :: grid
        integer, intent(in) :: row
        integer :: r
        real(c_float) :: h

        y = 0.0_c_float
        do r = 1, row - 1
            h = grid%row_height(r)
            if (h <= 0.0_c_float) h = grid%line_height
            y = y + h
        end do
    end function cell_row_y

    ! Ein Hintergrundexemplar einer Zelle (auch unsichtbar, damit die Plätze fest bleiben).
    subroutine emit_cell_background(self, batch, grid, row, column, x, y, width, height)
        class(ui_draw_list), intent(in) :: self
        type(ui_batch), intent(inout) :: batch
        type(cells_grid), intent(in) :: grid
        integer, intent(in) :: row, column
        real(c_float), intent(in) :: x, y, width, height
        type(ui_pen) :: pen
        integer :: cell, index, before

        if (width <= 0.0_c_float .or. height <= 0.0_c_float) then
            call emit_blank(batch)
            return
        end if
        cell = (row - 1) * grid%columns + column
        index = grid%back(cell)
        if (index == CELL_BACKGROUND_INHERIT) index = grid%row_back(row)
        if (index < 0 .or. index >= STYLE_PALETTE_SIZE) then
            call emit_blank(batch)
            return
        end if
        before = batch%count
        pen = ui_pen()
        pen%font = grid%font
        pen%size = grid%size
        pen%color = self%elements%styles%palette_color(index)
        call emit_rect(batch, pen, x, y, width, height)
        if (batch%count == before) call emit_blank(batch)
    end subroutine emit_cell_background

    ! Die Zeichen einer Zelle an fester Schreibstelle; leere und abgeschnittene Plätze bleiben als unsichtbare
    ! Exemplare stehen.
    subroutine emit_cell_glyphs(self, batch, grid, row, column, faces, font_texture, x, y)
        class(ui_draw_list), intent(in) :: self
        type(ui_batch), intent(inout) :: batch
        type(cells_grid), intent(in) :: grid
        integer, intent(in) :: row, column
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture
        real(c_float), intent(in) :: x, y
        type(ui_pen) :: pen
        integer :: k, cell, index, code

        cell = (row - 1) * grid%columns + column
        pen = ui_pen()
        pen%font = grid%font
        pen%size = grid%size
        index = grid%fore(cell)
        if (index < 0 .or. index >= STYLE_PALETTE_SIZE) index = 0
        pen%color = self%elements%styles%palette_color(index)
        do k = 1, CELL_CHARS
            code = 0
            if (real(k, c_float) <= grid%column_chars(column)) code = grid%code(k, cell)
            call emit_cell_glyph(batch, pen, faces, font_texture, x + (k - 1) * grid%advance, y, grid%advance, code)
        end do
    end subroutine emit_cell_glyphs

    ! Die Elementfläche hinter den Zellen. Sie verschiebt sich nicht mit dem Inhalt: Ihre Lage ist um den Bildlauf
    ! vorausgenommen, den der Abschnitt als Uniform abzieht.
    subroutine emit_cells_background(self, batch, element, grid, rect)
        class(ui_draw_list), intent(in) :: self
        type(ui_batch), intent(inout) :: batch
        integer, intent(in) :: element
        type(cells_grid), intent(in) :: grid
        real(c_float), intent(in) :: rect(4)
        type(ui_box) :: box
        type(ui_pen) :: pen
        integer :: before

        if (.not. grid%background .or. rect(3) <= 0.0_c_float .or. rect(4) <= 0.0_c_float) then
            call emit_blank(batch)
            return
        end if
        before = batch%count
        box = ui_box()
        box%element = element
        box%shape = BOX_RECT
        box%place = 0.0_c_float
        box%place(1:4) = [rect(1) + grid%scroll_x, rect(2) + grid%scroll_y, rect(3), rect(4)]
        box%pen = ui_pen()
        pen = box%pen
        call element_pen(self, box, pen)
        call emit_rect(batch, pen, box%place(1), box%place(2), box%place(3), box%place(4))
        if (batch%count == before) call emit_blank(batch)
    end subroutine emit_cells_background

    ! Nimmt ein Zellraster neu auf: Elementfläche, je Zelle ein Hintergrund, danach je Zelle die Zeichen. Die
    ! Exemplarplätze sind fest (0 Fläche, 1 + L Hintergrund, 1 + N + 3 L Zeichen); so kann ein geänderter Bereich
    ! später nur seine eigenen Exemplare schreiben.
    subroutine rebuild_cells(self, section, faces, font_texture)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture
        integer :: e, g, r1, r2, c1, c2, row, column, slot, first_glyph
        real(c_float) :: rect(4), y, h, x, w
        type(c_ptr) :: texture

        call self%scratch%reset()
        associate (sec => self%sections(section))
            sec%cell_patch = .false.
            e = sec%cell_element
            g = 0
            if (e >= 1 .and. e <= self%elements%used) then
                if (self%elements%alive(e)) g = self%elements%cells%grid_of(e)
            end if
            if (g == 0) then
                sec%cell_first_row = 0
                sec%cell_last_row = 0
                sec%cell_first_column = 0
                sec%cell_last_column = 0
                sec%cell_columns = 0
                sec%cell_rows = 0
                call place(self, section, self%scratch)
                return
            end if
            rect = self%elements%rect(:,e)
            sec%cell_rect = rect
            associate (grid => self%elements%cells%grids(g))
                call cells_band(grid, rect(3), rect(4), r1, r2, c1, c2)
                sec%cell_first_row = r1
                sec%cell_last_row = r2
                sec%cell_first_column = c1
                sec%cell_last_column = c2
                sec%cell_rows = 0
                sec%cell_columns = 0
                if (r1 > 0) then
                    sec%cell_rows = r2 - r1 + 1
                    sec%cell_columns = count_visible_columns(grid, c1, c2)
                end if
                texture = c_null_ptr
                if (grid%font >= 1 .and. grid%font <= size(faces)) texture = faces(grid%font)%texture
                ! Ein Hintergrund und die drei Zeichen einer Zelle liegen zusammen an vier festen Plätzen; so
                ! schreibt ein geänderter Bereich einen zusammenhängenden Block. Die Zeilenplätze sind ein Ring:
                ! Zeile r liegt auf Platz modulo(r-1, S), damit beim Bildlauf die bleibenden Zeilen stehen bleiben.
                ! Die Inhaltskoordinaten beginnen an der Ecke des Elements; der Bildlauf kommt als Uniform hinzu.
                call emit_cells_background(self, self%scratch, e, grid, rect)
                if (r1 > 0) then
                    do slot = 0, sec%cell_rows - 1
                        row = r1 + modulo(slot - modulo(r1 - 1, sec%cell_rows) + sec%cell_rows, sec%cell_rows)
                        h = grid%row_height(row)
                        if (h <= 0.0_c_float) h = grid%line_height
                        y = rect(2) + cell_row_y(grid, row)
                        x = rect(1) + cell_column_x(grid, c1)
                        do column = c1, c2
                            if (grid%hidden(column) /= 0) cycle
                            w = max(grid%column_chars(column), 0.0_c_float) * grid%advance
                            call emit_cell_background(self, self%scratch, grid, row, column, x, y, w, h)
                            first_glyph = self%scratch%count
                            call emit_cell_glyphs(self, self%scratch, grid, row, column, faces, font_texture, x, y)
                            call add_run(self%scratch%runs, self%scratch%run_count, first_glyph, 3, texture, FILTER_SMOOTH)
                            x = x + w + max(grid%column_gap(column), 0.0_c_float) * grid%advance
                        end do
                    end do
                end if
            end associate
        end associate
        call place(self, section, self%scratch)
    end subroutine rebuild_cells

    ! Schreibt nur die Zellen des gemerkten Bereichs in ihre festen Plätze.
    subroutine patch_cells(self, section, faces, font_texture)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture
        integer :: e, g, r1, r2, c1, c2, row, column, k, cell, slot, base, n, count
        real(c_float) :: y, h, x, w

        associate (sec => self%sections(section))
            if (.not. sec%cell_patch) return
            sec%cell_patch = .false.
            self%cell_patches = max(0, self%cell_patches - 1)
            if (sec%rebuild) return
            e = sec%cell_element
            g = 0
            if (e >= 1 .and. e <= self%elements%used) then
                if (self%elements%alive(e)) g = self%elements%cells%grid_of(e)
            end if
            if (g == 0) return
            if (sec%cell_rows <= 0 .or. sec%cell_columns <= 0) return
            r1 = max(sec%cell_patch_first_row, sec%cell_first_row)
            r2 = min(sec%cell_patch_last_row, sec%cell_last_row)
            c1 = max(sec%cell_patch_first_column, sec%cell_first_column)
            c2 = min(sec%cell_patch_last_column, sec%cell_last_column)
            if (r1 > r2 .or. c1 > c2) return
            n = sec%cell_rows * sec%cell_columns
            if (sec%count < 1 + 4 * n) return
            associate (grid => self%elements%cells%grids(g))
                count = 0
                call self%scratch%reset()
                do row = r1, r2
                    y = sec%cell_rect(2) + cell_row_y(grid, row)
                    h = grid%row_height(row)
                    if (h <= 0.0_c_float) h = grid%line_height
                    slot = 0
                    do column = sec%cell_first_column, sec%cell_last_column
                        if (grid%hidden(column) /= 0) cycle
                        if (column < c1 .or. column > c2) then
                            slot = slot + 1
                            cycle
                        end if
                        x = sec%cell_rect(1) + cell_column_x(grid, column)
                        w = max(grid%column_chars(column), 0.0_c_float) * grid%advance
                        call emit_cell_background(self, self%scratch, grid, row, column, x, y, w, h)
                        call emit_cell_glyphs(self, self%scratch, grid, row, column, faces, font_texture, x, y)
                        base = modulo(row - 1, sec%cell_rows) * sec%cell_columns + slot
                        self%instances(:, sec%start + 2 + 4 * base) = self%scratch%data(:, self%scratch%count - 3)
                        self%instances(:, sec%start + 3 + 4 * base : sec%start + 5 + 4 * base) = &
                            self%scratch%data(:, self%scratch%count - 2:self%scratch%count)
                        call widen_dirty(self, sec%start + 1 + 4 * base, sec%start + 5 + 4 * base)
                        count = count + 1
                        slot = slot + 1
                    end do
                end do
                self%last_patched = self%last_patched + 1
                if (count == 0) self%last_patched = self%last_patched - 1
            end associate
        end associate
    end subroutine patch_cells

    ! Zahl der sichtbaren (nicht ausgeblendeten) Spalten von first bis last.
    pure integer function count_visible_columns(grid, first, last) result(count)
        type(cells_grid), intent(in) :: grid
        integer, intent(in) :: first, last
        integer :: column

        count = 0
        do column = first, last
            if (grid%hidden(column) == 0) count = count + 1
        end do
    end function count_visible_columns

    ! Beginnt den neuen Inhalt der Zeichnung mit dem Pinsel der Vorgabe; bis end_drawing bleibt der vorige im Bild.
    subroutine begin_drawing(self, section)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        call self%sections(section)%building%reset()
        self%sections(section)%pen = ui_pen()
        self%sections(section)%open = .true.
    end subroutine begin_drawing

    ! Zeigt, was seit begin_drawing gezeichnet wurde; ohne begin_drawing geschieht nichts.
    subroutine end_drawing(self, section)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section

        if (.not. self%sections(section)%open) return
        self%sections(section)%open = .false.
        call swap_batches(self%sections(section)%shown, self%sections(section)%building)
        call mark_rebuild(self, section)
    end subroutine end_drawing

    ! Tauscht zwei Batches, ohne zu kopieren: Der Speicher des vorigen Inhalts nimmt den nächsten auf.
    subroutine swap_batches(a, b)
        type(ui_batch), intent(inout) :: a, b

        real(c_float), allocatable :: data(:, :)
        type(ui_run), allocatable :: runs(:)
        integer :: count

        call move_alloc(a%data, data)
        call move_alloc(b%data, a%data)
        call move_alloc(data, b%data)
        call move_alloc(a%runs, runs)
        call move_alloc(b%runs, a%runs)
        call move_alloc(runs, b%runs)
        count = a%count
        a%count = b%count
        b%count = count
        count = a%run_count
        a%run_count = b%run_count
        b%run_count = count
    end subroutine swap_batches

    function drawing_pen(self, section) result(pen)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: section
        type(ui_pen) :: pen

        pen = self%sections(section)%pen
    end function drawing_pen

    subroutine set_drawing_pen(self, section, pen)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(ui_pen), intent(in) :: pen

        self%sections(section)%pen = pen
    end subroutine set_drawing_pen

    ! Mischart des Pinsels der Zeichnung für die folgenden Formen, wie set_box_blend. Ein Wechsel innerhalb einer
    ! Zeichnung trennt die Stücke; die Folge der Formen bleibt. Sichtbar wird es mit dem nächsten end_drawing.
    subroutine set_drawing_blend(self, section, blend)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        integer, intent(in) :: blend

        if (section < 1 .or. section > self%section_used) return
        if (blend < BLEND_NORMAL .or. blend > BLEND_MULTIPLY) return
        if (self%sections(section)%pen%blend == blend) return
        self%sections(section)%pen%blend = blend
        if (blend /= BLEND_NORMAL) self%blended = .true.
    end subroutine set_drawing_blend

    subroutine drawing_rect(self, section, x, y, width, height)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        real(c_float), intent(in) :: x, y, width, height

        if (.not. self%sections(section)%open) return
        call emit_rect(self%sections(section)%building, self%sections(section)%pen, x, y, width, height)
    end subroutine drawing_rect

    subroutine drawing_line(self, section, x0, y0, x1, y1, width)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        real(c_float), intent(in) :: x0, y0, x1, y1, width

        if (.not. self%sections(section)%open) return
        call emit_line(self%sections(section)%building, self%sections(section)%pen, x0, y0, x1, y1, width)
    end subroutine drawing_line

    subroutine drawing_triangle(self, section, corners)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        real(c_float), intent(in) :: corners(6)

        if (.not. self%sections(section)%open) return
        call emit_triangle(self%sections(section)%building, self%sections(section)%pen, corners)
    end subroutine drawing_triangle

    ! Symbol aus dem Symbolatlas im Rechteck; Textur, Ausschnitt und Farbigkeit stehen im Pinsel.
    subroutine drawing_symbol(self, section, pen, x, y, width, height)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        if (.not. self%sections(section)%open) return
        call emit_symbol(self%sections(section)%building, pen, x, y, width, height)
    end subroutine drawing_symbol

    ! Kleine Form (Dreieck, Haken) in das Rechteck; Art und Merkmale stehen im Pinsel (form, form_outline, ...).
    subroutine drawing_form(self, section, pen, x, y, width, height)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: x, y, width, height

        if (.not. self%sections(section)%open) return
        call emit_form(self%sections(section)%building, pen, x, y, width, height)
    end subroutine drawing_form

    ! Text in Schrift und Zeilenhöhe des Pinsels; faces und font_texture wie bei emit_text (die Textschicht reicht sie).
    subroutine drawing_text(self, section, x, y, text, faces, font_texture)
        class(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture

        if (.not. self%sections(section)%open) return
        call emit_text(self%sections(section)%building, self%sections(section)%pen, faces, font_texture, x, y, text)
    end subroutine drawing_text

    ! Exemplare eines Kastens in den Batch; danach weiß der Kasten Zahl, Textur und Filter seiner Exemplare.
    subroutine emit_box(self, box, batch, faces, font_texture)
        class(ui_draw_list), intent(in) :: self
        type(ui_box), intent(inout) :: box
        type(ui_batch), intent(inout) :: batch
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture

        integer :: before_count, i
        real(c_float) :: rect(4), placed(6), left, top, width, height, dx, dy
        type(ui_pen) :: pen, mark_pen
        logical :: visible

        before_count = batch%count
        box%texture = c_null_ptr
        box%filter = FILTER_SMOOTH
        pen = box%pen
        call element_pen(self, box, pen)
        ! Mit Ansicht trägt der Kasten die aktuelle Nebenbildtextur; ohne fertiges Bild wird er wie die Fläche
        ! schwarz (RGB der Füllfarbe 0, Deckkraft bleibt, text_overlay%prepare). Der Pinsel selbst bleibt unverändert,
        ! damit ein Abschalten Bild und Filter wiederherstellt. Dasselbe für das Bild eines 3D-Rechtecks.
        if (box%view > 0) then
            pen%file_image = 0
            pen%image = self%view_images(box%view)
            if (.not. c_associated(pen%image)) pen%color(1:3) = 0.0_c_float
            ! Das Bild einer Bühne ist vormultipliziert und durchsichtig; ohne Bild noch nichts (statt Schwarz).
            if (self%view_premultiplied(box%view)) then
                if (pen%blend == BLEND_NORMAL) pen%blend = BLEND_PREMULTIPLIED
                if (.not. c_associated(pen%image)) pen%color(4) = 0.0_c_float
            end if
        else if (box%viewport > 0) then
            pen%file_image = 0
            pen%image = self%viewport_images(box%viewport)
            if (.not. c_associated(pen%image)) pen%color(1:3) = 0.0_c_float
        end if
        box%blend = pen%blend
        visible = box%visible
        dx = 0.0_c_float
        dy = 0.0_c_float
        ! Angeheftet liegt der Anker des Kastens am projizierten Punkt; der Versatz kommt zu allen Formen und zum
        ! Text dazu. Ohne Anheftung bleibt dx/dy null.
        if (box%world) then
            visible = visible .and. box%world_shown
            if (visible) then
                call box_anchor_rect(box, pen, faces, left, top, width, height)
                dx = box%world_point(1) - (left + box%world_anchor(1) * width)
                dy = box%world_point(2) - (top + box%world_anchor(2) * height)
            end if
        end if
        if (visible) then
            select case (box%shape)
            case (BOX_LINE)
                call emit_line(batch, pen, box%place(1) + dx, box%place(2) + dy, box%place(3) + dx, &
                               box%place(4) + dy, box%place(5))
            case (BOX_TRIANGLE)
                placed = box%place
                placed(1) = placed(1) + dx
                placed(2) = placed(2) + dy
                placed(3) = placed(3) + dx
                placed(4) = placed(4) + dy
                placed(5) = placed(5) + dx
                placed(6) = placed(6) + dy
                call emit_triangle(batch, pen, placed)
            case (BOX_SYMBOL)
                call emit_symbol(batch, pen, box%place(1) + dx, box%place(2) + dy, box%place(3), box%place(4))
                if (c_associated(pen%symbol_texture)) box%texture = pen%symbol_texture
            case (BOX_FORM)
                call emit_form(batch, pen, box%place(1) + dx, box%place(2) + dy, box%place(3), box%place(4))
            case (BOX_TEXT)
                ! Markierung unter dem Text, Marke und Vorschlag darüber; alle im Abschnitt dieses Kastens, also in
                ! derselben Ebene und Reihenfolge wie der Text selbst. Die Marken tragen ihre eigenen Farben, nicht die
                ! des Stils.
                mark_pen = box%pen
                mark_pen%border_width = 0.0_c_float
                mark_pen%shadow_color = 0.0_c_float
                mark_pen%color = box%selection_color
                do i = 1, box%mark_selection
                    call emit_rect(batch, mark_pen, box%mark_rect(1, i) + dx, box%mark_rect(2, i) + dy, &
                                   box%mark_rect(3, i), box%mark_rect(4, i))
                end do
                call emit_text(batch, pen, faces, font_texture, box%place(1) + dx, box%place(2) + dy, box%text)
                mark_pen%color = box%caret_color
                do i = 1, box%mark_underline
                    call emit_rect(batch, mark_pen, box%mark_rect(1, box%mark_selection + i) + dx, &
                                   box%mark_rect(2, box%mark_selection + i) + dy, &
                                   box%mark_rect(3, box%mark_selection + i), box%mark_rect(4, box%mark_selection + i))
                end do
                if (box%mark_caret_visible) then
                    call emit_rect(batch, mark_pen, box%mark_caret(1) + dx, box%mark_caret(2) + dy, &
                                   box%mark_caret(3), box%mark_caret(4))
                end if
                if (pen%font >= 1 .and. pen%font <= size(faces)) then
                    box%texture = faces(pen%font)%texture
                else
                    box%texture = font_texture
                end if
            case default
                ! Linie statt ganzem Rechteck (Teiler); Fase und Eckwinkel über dem Rechteck.
                rect = box%place(1:4)
                rect(1) = rect(1) + dx
                rect(2) = rect(2) + dy
                if (pen%line > 0.0_c_float) call line_rect(pen%line, rect(1), rect(2), rect(3), rect(4))
                call emit_rect(batch, pen, rect(1), rect(2), rect(3), rect(4))
                call emit_decor(batch, pen, rect(1), rect(2), rect(3), rect(4))
                if (c_associated(pen%image)) then
                    box%texture = pen%image
                    box%filter = pen%filter
                end if
            end select
        end if
        box%count = batch%count - before_count
        if (box%count == 0) box%texture = c_null_ptr
    end subroutine emit_box

    ! Ausdehnung eines Kastens um seinen Anker: linke Kante, obere Kante, Breite und Höhe. Rechtecke, Symbole und
    ! Formen nehmen ihre Lage; Strecken und Dreiecke das umschließende Rechteck ihrer Punkte; Text den gemessenen
    ! Textblock (bei Drehung um 90° mit vertauschten Maßen, wie label in text_overlay).
    subroutine box_anchor_rect(box, pen, faces, left, top, width, height)
        type(ui_box), intent(in) :: box
        type(ui_pen), intent(in) :: pen
        type(type_face), intent(in) :: faces(:)
        real(c_float), intent(out) :: left, top, width, height

        real(c_float) :: right, bottom, block_width, block_height
        integer, allocatable :: codes(:)

        left = box%place(1)
        top = box%place(2)
        width = box%place(3)
        height = box%place(4)
        select case (box%shape)
        case (BOX_LINE)
            left = min(box%place(1), box%place(3))
            right = max(box%place(1), box%place(3))
            top = min(box%place(2), box%place(4))
            bottom = max(box%place(2), box%place(4))
            width = right - left
            height = bottom - top
        case (BOX_TRIANGLE)
            left = min(box%place(1), box%place(3), box%place(5))
            right = max(box%place(1), box%place(3), box%place(5))
            top = min(box%place(2), box%place(4), box%place(6))
            bottom = max(box%place(2), box%place(4), box%place(6))
            width = right - left
            height = bottom - top
        case (BOX_TEXT)
            if (.not. allocated(box%text)) then
                block_width = 0.0_c_float
                block_height = 0.0_c_float
            else if (pen%font >= 1 .and. pen%font <= size(faces)) then
                codes = utf8_to_codes(box%text)
                call face_block(faces(pen%font), codes, pen%size, block_width, block_height)
            else
                codes = utf8_to_latin1(box%text)
                call builtin_block(codes, pen%size, block_width, block_height)
            end if
            if (pen%rotation == TEXT_ROTATE_CCW .or. pen%rotation == TEXT_ROTATE_CW) then
                width = block_height
                height = block_width
            else
                width = block_width
                height = block_height
            end if
        end select
    end subroutine box_anchor_rect

    ! Der Pinsel eines Elements: erst der Pinsel des Kastens, dann die Werte der Rolle im Zustand des Elements, dann
    ! die ausdrücklichen Überschreibungen des Skripts (Farbe, Rand, Randbreite, Radius). Ohne Rolle bleibt der Pinsel.
    subroutine element_pen(self, box, pen)
        class(ui_draw_list), intent(in) :: self
        type(ui_box), intent(in) :: box
        type(ui_pen), intent(inout) :: pen

        type(style_values) :: values
        integer :: e, role, mask
        logical :: text_element, ink_element

        e = box%element
        if (e < 1 .or. e > self%elements%used) return
        text_element = box%shape == BOX_TEXT
        ! Die Drehung eines Textelements steht im Layout; sie gilt unabhängig vom Stil.
        if (text_element) pen%rotation = self%elements%layout%rotation(e)
        ! Ein Symbol ist Tinte wie Text und nimmt die Textfarbe der Rolle; Zustände tönen es damit.
        ink_element = text_element .or. box%shape == BOX_SYMBOL .or. box%shape == BOX_FORM
        role = self%elements%style%role(e)
        if (role > 0) then
            values = style_effective(self%elements%styles, role, self%elements%pointer%state(e), &
                                     iand(self%elements%pointer%flags(e), UI_DISABLED) /= 0)
            if (ink_element) then
                if (values%has_text) pen%color = values%text
            else if (values%has_fill) then
                pen%color = values%fill
            end if
            if (values%has_border) pen%border_color = values%border
            if (values%has_border_width) pen%border_width = values%border_width
            if (values%has_radius) pen%radius = values%radius
            ! Schattengeometrie und -farbe (Eigenschaften 8 und 9); Menü, Popup und Hinweis nehmen ihn aus dem Thema.
            if (values%has_shadow) pen%shadow = values%shadow
            if (values%has_shadow_color) pen%shadow_color = values%shadow_color
            ! Kante oben/unten als Daten des Themas; ein Rechteck zeichnet sie im Shader.
            if (values%has_edge) pen%edge = values%edge
            ! Verlauf, Fase, Eckwinkel (mit Farbe) und Linie (Eigenschaften 11 bis 15).
            if (values%has_deco(1)) pen%gradient = values%deco(:, 1)
            if (values%has_deco(2)) pen%bevel = values%deco(:, 2)
            if (values%has_deco(3)) pen%corners = values%deco(:, 3)
            if (values%has_deco(4)) pen%corner_color = values%deco(:, 4)
            if (values%has_deco(5)) pen%line = values%deco(1, 5)
            ! Text-Effekte (Eigenschaften 16 bis 22), nur bei einer SDF-Schrift wirksam (ui_shapes.f90).
            if (values%has_deco(6)) pen%text_weight = values%deco(1, 6)
            if (values%has_deco(7)) pen%text_outline = max(values%deco(1, 7), 0.0_c_float)
            if (values%has_deco(8)) pen%text_outline_color = values%deco(:, 8)
            if (values%has_deco(9)) pen%text_shadow = values%deco(1:3, 9)
            if (values%has_deco(10)) pen%text_shadow_color = values%deco(:, 10)
            if (values%has_deco(11)) pen%text_glow = max(values%deco(1, 11), 0.0_c_float)
            if (values%has_deco(12)) pen%text_glow_color = values%deco(:, 12)
            ! Stufen eines einfarbigen Symbols aus der Rolle (Eigenschaft 23).
            if (values%has_deco(13)) pen%symbol_stages = values%deco(1:3, 13)
        end if
        mask = self%elements%style%mask(e)
        if (ink_element) then
            if (iand(mask, ishft(1, STYLE_TEXT)) /= 0) pen%color = self%elements%style%text(:, e)
        else
            if (iand(mask, ishft(1, STYLE_FILL)) /= 0) pen%color = self%elements%style%fill(:, e)
        end if
        if (iand(mask, ishft(1, STYLE_BORDER)) /= 0) pen%border_color = self%elements%style%border(:, e)
        if (iand(mask, ishft(1, STYLE_BORDER_WIDTH)) /= 0) pen%border_width = self%elements%style%border_width(e)
        if (iand(mask, ishft(1, STYLE_RADIUS)) /= 0) pen%radius = self%elements%style%radius(:, e)
        if (iand(mask, ishft(1, STYLE_SHADOW)) /= 0) pen%shadow = self%elements%style%shadow(:, e)
        if (iand(mask, ishft(1, STYLE_SHADOW_COLOR)) /= 0) pen%shadow_color = self%elements%style%shadow_color(:, e)
        if (iand(mask, ishft(1, STYLE_EDGE)) /= 0) pen%edge = self%elements%style%edge(1:4, e)
        if (iand(mask, ishft(1, STYLE_DECO_FIRST)) /= 0) pen%gradient = self%elements%style%edge(5:8, e)
        if (iand(mask, ishft(1, STYLE_DECO_FIRST + 1)) /= 0) pen%bevel = self%elements%style%edge(9:12, e)
        if (iand(mask, ishft(1, STYLE_DECO_FIRST + 2)) /= 0) pen%corners = self%elements%style%edge(13:16, e)
        if (iand(mask, ishft(1, STYLE_DECO_FIRST + 3)) /= 0) pen%corner_color = self%elements%style%edge(17:20, e)
        if (iand(mask, ishft(1, STYLE_DECO_FIRST + 4)) /= 0) pen%line = self%elements%style%edge(21, e)
    end subroutine element_pen

    ! Führt alles Vorgemerkte nach, ohne GPU: geänderte Kästen schreiben ihre Exemplare an ihren Ort, wenn Zahl und
    ! Textur gleich bleiben; sonst und für neu gezeigte Zeichnungen wird der Abschnitt neu aufgenommen.
    subroutine settle(self, faces, font_texture)
        class(ui_draw_list), intent(inout) :: self
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture

        integer :: i, slot, section, layer, k, old_count
        type(c_ptr) :: old_texture
        integer :: old_filter, old_blend

        call self%layout_elements(faces)
        self%last_rebuilt = 0
        self%last_patched = 0
        do i = 1, self%touched_count
            slot = self%touched(i)
            if (.not. self%boxes(slot)%alive) cycle
            self%boxes(slot)%touched = .false.
            section = self%boxes(slot)%section
            if (section == 0) cycle
            if (self%sections(section)%rebuild) cycle
            associate (box => self%boxes(slot), sec => self%sections(section))
                old_count = box%count
                old_texture = box%texture
                old_filter = box%filter
                old_blend = box%blend
                call self%scratch%reset()
                call emit_box(self, box, self%scratch, faces, font_texture)
                ! Zahl, Textur, Filter und Mischart wie zuvor und der Platz im Abschnitt da: an Ort und Stelle schreiben.
                ! Eine andere Mischart verschiebt die Stücke, deshalb nur dann der ganze Abschnitt.
                if (box%count == old_count .and. (c_associated(box%texture) .eqv. c_associated(old_texture)) .and. &
                    box%filter == old_filter .and. box%blend == old_blend .and. box%first + box%count <= sec%count) then
                    if (c_associated(box%texture)) then
                        if (.not. c_associated(box%texture, old_texture)) then
                            call mark_rebuild(self, section)
                            cycle
                        end if
                    end if
                    if (box%count > 0) then
                        self%instances(:, sec%start + box%first + 1:sec%start + box%first + box%count) = &
                            self%scratch%data(:, :box%count)
                        call widen_dirty(self, sec%start + box%first, sec%start + box%first + box%count)
                    end if
                    self%last_patched = self%last_patched + 1
                else
                    call mark_rebuild(self, section)
                end if
            end associate
        end do
        self%touched_count = 0
        if (self%cell_patches > 0) then
            do layer = 0, UI_LAYERS - 1
                do k = 1, self%layers(layer)%count
                    section = self%layers(layer)%items(k)
                    if (self%sections(section)%kind /= KIND_CELLS) cycle
                    if (.not. self%sections(section)%cell_patch) cycle
                    if (self%sections(section)%rebuild) then
                        self%sections(section)%cell_patch = .false.
                        self%cell_patches = max(0, self%cell_patches - 1)
                    else
                        call patch_cells(self, section, faces, font_texture)
                    end if
                end do
            end do
        end if
        if (self%pending > 0) then
            do layer = 0, UI_LAYERS - 1
                do k = 1, self%layers(layer)%count
                    section = self%layers(layer)%items(k)
                    if (self%sections(section)%rebuild) call rebuild(self, section, faces, font_texture)
                end do
            end do
            self%pending = 0
        end if
        if (self%holes > FIRST_CAPACITY .and. 2 * self%holes > self%tail) call compact(self)
    end subroutine settle

    ! Nimmt einen Abschnitt neu auf: Kästen in der Folge des Anlegens, eine Zeichnung aus ihrem gezeigten Inhalt.
    subroutine rebuild(self, section, faces, font_texture)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture

        integer :: slot, first

        self%sections(section)%rebuild = .false.
        self%last_rebuilt = self%last_rebuilt + 1
        if (self%sections(section)%kind == KIND_DRAWING) then
            call place(self, section, self%sections(section)%shown)
            return
        end if
        if (self%sections(section)%kind == KIND_CELLS) then
            call rebuild_cells(self, section, faces, font_texture)
            return
        end if
        call self%scratch%reset()
        slot = self%sections(section)%head
        do while (slot /= 0)
            first = self%scratch%count
            call emit_box(self, self%boxes(slot), self%scratch, faces, font_texture)
            self%boxes(slot)%first = first
            slot = self%boxes(slot)%next
        end do
        call place(self, section, self%scratch)
    end subroutine rebuild

    ! Schreibt den Inhalt eines Abschnitts in seinen Bereich; reicht der nicht, bekommt er einen neuen am Ende (mit
    ! einem Achtel Luft), wenn nötig nach Verdichten oder Vergrößern des Puffers.
    subroutine place(self, section, batch)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: section
        type(ui_batch), intent(in) :: batch

        integer :: n, wanted, k

        n = batch%count
        if (n > self%sections(section)%room) then
            self%holes = self%holes + self%sections(section)%room
            self%sections(section)%room = 0
            self%sections(section)%count = 0
            wanted = n + n / 8 + 16
            if (.not. allocated(self%instances)) allocate (self%instances(UI_FLOATS, FIRST_CAPACITY))
            if (self%tail + wanted > size(self%instances, 2) .and. self%holes > 0) call compact(self)
            if (self%tail + wanted > size(self%instances, 2)) call grow(self, self%tail + wanted)
            if (self%tail + wanted > size(self%instances, 2)) then
                ! Mehr als INSTANCE_LIMIT: Was nicht passt, fehlt im Bild.
                call limit_miss("Exemplare der Zeichenliste", n - (size(self%instances, 2) - self%tail), INSTANCE_LIMIT)
                wanted = size(self%instances, 2) - self%tail
                n = min(n, wanted)
            end if
            self%sections(section)%start = self%tail
            self%sections(section)%room = wanted
            self%tail = self%tail + wanted
        end if
        associate (sec => self%sections(section))
            if (n > 0) then
                self%instances(:, sec%start + 1:sec%start + n) = batch%data(:, :n)
                call widen_dirty(self, sec%start, sec%start + n)
            end if
            sec%count = n
            sec%run_count = 0
            do k = 1, batch%run_count
                if (batch%runs(k)%first >= n) exit
                call add_run(sec%runs, sec%run_count, batch%runs(k)%first, min(batch%runs(k)%count, &
                             n - batch%runs(k)%first), batch%runs(k)%texture, batch%runs(k)%filter, &
                             batch%runs(k)%blend, batch%runs(k)%drawing_image, batch%runs(k)%file_image)
            end do
        end associate
    end subroutine place

    subroutine widen_dirty(self, low, high)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: low, high

        self%dirty_low = min(self%dirty_low, low)
        self%dirty_high = max(self%dirty_high, high)
    end subroutine widen_dirty

    ! Vergrößert den Puffer auf der CPU durch Verdoppeln, bis needed passt (höchstens INSTANCE_LIMIT).
    subroutine grow(self, needed)
        type(ui_draw_list), intent(inout) :: self
        integer, intent(in) :: needed

        real(c_float), allocatable :: grown(:, :)
        integer :: wanted

        wanted = size(self%instances, 2)
        do while (wanted < needed .and. wanted < INSTANCE_LIMIT)
            wanted = min(2 * wanted, INSTANCE_LIMIT)
        end do
        if (wanted == size(self%instances, 2)) return
        allocate (grown(UI_FLOATS, wanted))
        grown(:, :self%tail) = self%instances(:, :self%tail)
        call move_alloc(grown, self%instances)
    end subroutine grow

    ! Schiebt alle Abschnitte nach vorn zusammen (in der Folge ihrer Bereiche, also nur nach vorn) und behält je
    ! Abschnitt höchstens ein Achtel Luft. Danach gibt es keine Löcher, und der ganze Puffer wird neu hochgeladen.
    subroutine compact(self)
        type(ui_draw_list), intent(inout) :: self

        integer, allocatable :: order(:)
        integer :: i, k, n, held, at, start

        allocate (order(self%section_used))
        n = 0
        do i = 1, self%section_used
            if (self%sections(i)%alive .and. self%sections(i)%room > 0) then
                n = n + 1
                order(n) = i
            end if
        end do
        do i = 2, n
            held = order(i)
            k = i - 1
            do while (k >= 1)
                if (self%sections(order(k))%start <= self%sections(held)%start) exit
                order(k + 1) = order(k)
                k = k - 1
            end do
            order(k + 1) = held
        end do
        at = 0
        do i = 1, n
            associate (sec => self%sections(order(i)))
                start = sec%start
                if (start /= at .and. sec%count > 0) then
                    self%instances(:, at + 1:at + sec%count) = self%instances(:, start + 1:start + sec%count)
                end if
                sec%start = at
                sec%room = min(sec%room, sec%count + sec%count / 8 + 16)
                at = at + sec%room
            end associate
        end do
        self%tail = at
        self%holes = 0
        self%compactions = self%compactions + 1
        self%dirty_low = 0
        self%dirty_high = self%tail
    end subroutine compact

    ! Vor dem Render-Pass: führt nach (settle) und lädt den geänderten Bereich hoch. Pipeline und Puffer der GPU
    ! entstehen hier beim ersten Inhalt.
    subroutine prepare(self, command_buffer, faces, font_texture)
        class(ui_draw_list), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(type_face), intent(in) :: faces(:)
        type(c_ptr), intent(in) :: font_texture

        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped_address, copy_pass
        real(c_float), pointer :: mapped(:, :)
        integer :: low, high

        call self%layout_elements(faces)
        if (self%touched_count == 0 .and. self%pending == 0 .and. self%cell_patches == 0 .and. &
            self%dirty_high <= self%dirty_low) then
            self%last_uploaded = 0
            return
        end if
        call self%settle(faces, font_texture)
        self%last_uploaded = 0
        if (c_associated(self%device) .and. self%tail > 0) then
            if (ensure_gpu(self)) then
                low = max(self%dirty_low, 0)
                high = min(self%dirty_high, size(self%instances, 2))
                if (high > low) then
                    mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%transfer, .true._c_bool)
                    if (c_associated(mapped_address)) then
                        call c_f_pointer(mapped_address, mapped, [UI_FLOATS, self%gpu_capacity])
                        mapped(:, low + 1:high) = self%instances(:, low + 1:high)
                        call sdl_unmap_gpu_transfer_buffer(self%device, self%transfer)
                        source%transfer_buffer = self%transfer
                        source%offset = int(low * UI_FLOATS * FLOAT_BYTES, uint32)
                        destination%buffer = self%buffer
                        destination%offset = int(low * UI_FLOATS * FLOAT_BYTES, uint32)
                        destination%size = int((high - low) * UI_FLOATS * FLOAT_BYTES, uint32)
                        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .false._c_bool)
                        call sdl_end_gpu_copy_pass(copy_pass)
                        self%last_uploaded = high - low
                    end if
                end if
            end if
        end if
        self%dirty_low = huge(0)
        self%dirty_high = -1
    end subroutine prepare

    ! Die Pipelines, die ensure_gpu im Bild anlegte, schon vorher (renderer, prepare_frame): dieselben Bedingungen;
    ! eine Liste, die erst im Bild ihre Exemplare bekommt, zählt mit ihren Kästen und Zeichnungen. Ohne Puffer
    ! (gpu_capacity 0) zeichnet die Liste trotzdem erst nach ensure_gpu.
    ! staged: Eine Bühne kommt in diesem Bild dazu; set_view_premultiplied verlangt dann alle Mischarten.
    subroutine prepare_pipelines(self, staged)
        class(ui_draw_list), intent(inout) :: self
        logical, intent(in), optional :: staged

        logical :: blended, premultiplied

        if (self%pipeline_failed .or. .not. c_associated(self%device)) return
        if (self%tail <= 0 .and. self%box_used <= 0 .and. self%section_used <= 0) return
        if (.not. c_associated(self%pipeline)) then
            self%pipeline = create_pipeline(self%device, self%color_format, self%depth_format)
            if (.not. c_associated(self%pipeline)) then
                self%pipeline_failed = .true.
                return
            end if
        end if
        blended = self%blended
        premultiplied = self%premultiplied_used
        if (present(staged)) then
            blended = blended .or. staged
            premultiplied = premultiplied .or. staged
        end if
        ! Die beiden anderen Mischarten erst, wenn eine Form sie verlangt (self%blended).
        if (blended) then
            if (.not. c_associated(self%pipeline_add)) &
                self%pipeline_add = create_pipeline(self%device, self%color_format, self%depth_format, BLEND_ADD)
            if (.not. c_associated(self%pipeline_multiply)) &
                self%pipeline_multiply = create_pipeline(self%device, self%color_format, self%depth_format, &
                                                         BLEND_MULTIPLY)
        end if
        if (premultiplied .and. .not. c_associated(self%pipeline_premultiplied)) &
            self%pipeline_premultiplied = create_pipeline(self%device, self%color_format, self%depth_format, &
                                                          BLEND_PREMULTIPLIED)
    end subroutine prepare_pipelines

    ! Pipeline, Exemplarpuffer und Transferpuffer in der Größe des Puffers auf der CPU; ein neuer, größerer Puffer
    ! wird ganz hochgeladen.
    function ensure_gpu(self) result(ok)
        type(ui_draw_list), intent(inout) :: self
        logical :: ok

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        integer(uint32) :: byte_size

        ok = .false.
        call self%prepare_pipelines()
        if (self%pipeline_failed .or. .not. c_associated(self%pipeline)) return
        if (self%gpu_capacity < size(self%instances, 2)) then
            if (c_associated(self%buffer)) call sdl_release_gpu_buffer(self%device, self%buffer)
            if (c_associated(self%transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%transfer)
            byte_size = int(size(self%instances, 2) * UI_FLOATS * FLOAT_BYTES, uint32)
            buffer_info%usage = SDL_GPU_BUFFERUSAGE_VERTEX
            buffer_info%size = byte_size
            self%buffer = sdl_create_gpu_buffer(self%device, buffer_info)
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            transfer_info%size = byte_size
            self%transfer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
            if (.not. (c_associated(self%buffer) .and. c_associated(self%transfer))) then
                print '(2a)', "Zeichenliste: Puffer nicht anlegbar: ", sdl_get_error()
                self%gpu_capacity = 0
                return
            end if
            self%gpu_capacity = size(self%instances, 2)
            self%dirty_low = 0
            self%dirty_high = self%tail
        end if
        ok = .true.
    end function ensure_gpu

    ! Ob es in dieser Ebene etwas zu zeichnen gibt (nach der letzten Aufbereitung).
    function shown_layers(self) result(shown)
        class(ui_draw_list), intent(in) :: self
        logical :: shown(0:UI_LAYERS - 1)

        integer :: layer, k

        shown = .false.
        if (.not. c_associated(self%pipeline) .or. self%gpu_capacity == 0) return
        do layer = 0, UI_LAYERS - 1
            do k = 1, self%layers(layer)%count
                associate (sec => self%sections(self%layers(layer)%items(k)))
                    if (sec%visible .and. sec%count > 0) then
                        shown(layer) = .true.
                        exit
                    end if
                end associate
            end do
        end do
    end function shown_layers

    ! Zeichnet die Abschnitte einer Ebene in den laufenden Render-Pass. canvas_size: Zeichenfläche in Einheiten
    ! (Breite, Höhe) und Ziel in Bildpunkten; samplers nach FILTER_*; fallback ist die Textur für Stücke ohne eigene.
    subroutine draw_layer(self, command_buffer, render_pass, layer, canvas_size, samplers, fallback)
        class(ui_draw_list), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        integer, intent(in) :: layer
        real(c_float), intent(in) :: canvas_size(4)
        type(c_ptr), intent(in) :: samplers(0:2)
        type(c_ptr), intent(in) :: fallback

        type(sdl_gpu_buffer_binding) :: bindings(1)
        type(sdl_gpu_texture_sampler_binding) :: sampler_binding
        type(canvas_uniform), target :: canvas
        type(c_ptr) :: texture
        integer :: k, r, filter, bound_filter, bound_blend
        type(c_ptr) :: bound_texture

        if (.not. c_associated(self%pipeline) .or. self%gpu_capacity == 0) return
        canvas%size = canvas_size
        canvas%shift = 0
        canvas%clip = [-1e20_c_float, -1e20_c_float, 1e20_c_float, 1e20_c_float]
        bindings(1)%buffer = self%buffer
        call sdl_bind_gpu_graphics_pipeline(render_pass, self%pipeline)
        call bind_vertex_buffers(render_pass, 0_uint32, bindings, 1_uint32)
        call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(canvas), int(c_sizeof(canvas), uint32))
        call sdl_set_gpu_scissor(render_pass, sdl_rect(0, 0, int(canvas_size(3), c_int), int(canvas_size(4), c_int)))
        bound_texture = c_null_ptr
        bound_filter = -1
        bound_blend = BLEND_NORMAL
        do k = 1, self%layers(layer)%count
            associate (sec => self%sections(self%layers(layer)%items(k)))
                if (.not. sec%visible .or. sec%count == 0) cycle
                canvas%shift = 0
                canvas%clip = [-1e20_c_float, -1e20_c_float, 1e20_c_float, 1e20_c_float]
                if (sec%scroll_root /= 0) then
                    call layout_transform(self%elements, sec%scroll_root, canvas%shift(1:2), canvas%clip)
                    canvas%shift(3) = 1
                end if
                call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(canvas), &
                                                       int(c_sizeof(canvas), uint32))
                do r = 1, sec%run_count
                    ! Eine andere Mischart bindet ihre Pipeline; nur wenn je eine gesetzt wurde, wird geprüft.
                    if (self%blended .and. sec%runs(r)%blend /= bound_blend) then
                        call sdl_bind_gpu_graphics_pipeline(render_pass, pipeline_for(self, sec%runs(r)%blend))
                        bound_blend = sec%runs(r)%blend
                    end if
                    texture = sec%runs(r)%texture
                    if (sec%runs(r)%drawing_image /= 0) then
                        texture = self%images%get(sec%runs(r)%drawing_image)
                        if (.not. c_associated(texture)) cycle
                    end if
                    if (.not. c_associated(texture)) texture = fallback
                    filter = min(max(sec%runs(r)%filter, 0), 2)
                    if (.not. c_associated(texture, bound_texture) .or. filter /= bound_filter) then
                        sampler_binding%texture = texture
                        sampler_binding%sampler = samplers(filter)
                        call sdl_bind_gpu_fragment_samplers(render_pass, 0_uint32, sampler_binding, 1_uint32)
                        bound_texture = texture
                        bound_filter = filter
                    end if
                    call sdl_draw_gpu_primitives(render_pass, 6_uint32, int(sec%runs(r)%count, uint32), 0_uint32, &
                                                 int(sec%start + sec%runs(r)%first, uint32))
                end do
            end associate
        end do
    end subroutine draw_layer

    ! Die Pipeline einer Mischart (BLEND_NORMAL die normale).
    pure function pipeline_for(self, blend) result(pipeline)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: blend
        type(c_ptr) :: pipeline

        select case (blend)
        case (BLEND_ADD)
            pipeline = self%pipeline_add
        case (BLEND_MULTIPLY)
            pipeline = self%pipeline_multiply
        case (BLEND_PREMULTIPLIED)
            pipeline = self%pipeline_premultiplied
        case default
            pipeline = self%pipeline
        end select
    end function pipeline_for

    ! Zahlen für Prüfungen und Messungen (STAT_*).
    function stat(self, which) result(value)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: which
        integer :: value

        integer :: i

        value = 0
        select case (which)
        case (STAT_BOXES)
            value = self%box_count
        case (STAT_DRAWINGS)
            value = self%drawing_count
        case (STAT_SECTIONS)
            do i = 0, UI_LAYERS - 1
                value = value + self%layers(i)%count
            end do
        case (STAT_INSTANCES)
            do i = 1, self%section_used
                if (self%sections(i)%alive) value = value + self%sections(i)%count
            end do
        case (STAT_TAIL)
            value = self%tail
        case (STAT_HOLES)
            value = self%holes
        case (STAT_CAPACITY)
            if (allocated(self%instances)) value = size(self%instances, 2)
        case (STAT_COMPACTIONS)
            value = self%compactions
        case (STAT_REBUILT)
            value = self%last_rebuilt
        case (STAT_PATCHED)
            value = self%last_patched
        case (STAT_UPLOADED)
            value = self%last_uploaded
        case (STAT_CALLS)
            do i = 1, self%section_used
                if (self%sections(i)%alive .and. self%sections(i)%visible .and. self%sections(i)%count > 0) &
                    value = value + self%sections(i)%run_count
            end do
        case (STAT_BOX_SLOTS)
            value = self%box_used
        end select
    end function stat

    ! Bereich eines Abschnitts im Puffer (für den Modultest): Abschnitt des Kastens, wenn box > 0, sonst die Zeichnung.
    subroutine section_range(self, box, drawing, start, room, count, runs)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: box, drawing
        integer, intent(out) :: start, room, count, runs

        integer :: section

        start = -1
        room = 0
        count = 0
        runs = 0
        section = 0
        if (box > 0) then
            if (self%boxes(box)%alive) section = self%boxes(box)%section
        else
            section = drawing
        end if
        if (section == 0) return
        start = self%sections(section)%start
        room = self%sections(section)%room
        count = self%sections(section)%count
        runs = self%sections(section)%run_count
    end subroutine section_range

    ! Die Zahlen des Exemplars an Stelle index (ab 0) im Puffer (für den Modultest).
    function instance_values(self, index) result(values)
        class(ui_draw_list), intent(in) :: self
        integer, intent(in) :: index
        real(c_float) :: values(UI_FLOATS)

        values = 0.0_c_float
        if (.not. allocated(self%instances)) return
        if (index < 0 .or. index >= size(self%instances, 2)) return
        values = self%instances(:, index + 1)
    end function instance_values

    ! blend wählt die Mischung des Farbziels; ohne Angabe die normale (Quelle mal Deckkraft über dem Ziel).
    function create_pipeline(device, color_format, depth_format, blend) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        integer, intent(in), optional :: blend
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_vertex_buffer_description), target :: buffer_descriptions(1)
        type(sdl_gpu_vertex_attribute), target :: attributes(7)
        type(sdl_gpu_color_target_description), target :: color_targets(1)
        type(sdl_gpu_graphics_pipeline_create_info) :: info
        type(load_scope) :: load_watch
        integer :: i, wanted

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        wanted = BLEND_NORMAL
        if (present(blend)) wanted = blend
        vertex_shader = load_shader(device, "build/shaders/ui.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 1, 0)
        if (wanted == BLEND_PREMULTIPLIED) then
            fragment_shader = load_shader(device, "build/shaders/ui_premultiplied.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 1)
        else
            fragment_shader = load_shader(device, "build/shaders/ui.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 1)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            ! Ein Exemplar je Form: sieben Gruppen zu vier Zahlen, je Exemplar einmal gelesen.
            buffer_descriptions(1)%slot = 0
            buffer_descriptions(1)%pitch = int(UI_FLOATS * FLOAT_BYTES, uint32)
            buffer_descriptions(1)%input_rate = SDL_GPU_VERTEXINPUTRATE_INSTANCE
            do i = 1, 7
                attributes(i)%location = int(i - 1, uint32)
                attributes(i)%buffer_slot = 0
                attributes(i)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4
                attributes(i)%offset = int(4 * (i - 1) * FLOAT_BYTES, uint32)
            end do
            ! Gerade Deckkraft wie die Textschicht, damit Zeichen in beiden Wegen dieselben Bildpunkte ergeben.
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            select case (wanted)
            case (BLEND_ADD)
                ! Ziel bleibt ganz, dazu kommt die Quelle mal ihrer Deckkraft; die Deckkraft des Ziels bleibt.
                color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            case (BLEND_PREMULTIPLIED)
                ! Die Quelle ist schon mit ihrer Deckkraft malgenommen (Bild einer Bühne).
                color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            case (BLEND_MULTIPLY)
                ! Ziel mal Quelle; die Deckkraft des Ziels bleibt, wie sie war.
                color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_DST_COLOR
                color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            end select
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%vertex_input_state%vertex_buffer_descriptions = c_loc(buffer_descriptions)
            info%vertex_input_state%num_vertex_buffers = 1
            info%vertex_input_state%vertex_attributes = c_loc(attributes)
            info%vertex_input_state%num_vertex_attributes = int(size(attributes), uint32)
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            ! Wie der Text: immer vorn, ohne Tiefentest, im Render-Pass des letzten Durchgangs.
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = int(size(color_targets), uint32)
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Zeichenliste): ", &
                sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_pipeline

end module ui_draw
