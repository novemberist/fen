! Die Textschicht: Schriften (eingebaute gleich breite Schrift 0 aus einem Atlas, TrueType, Schriften je Pixelgröße,
! Abstandsfelder), der Symbolatlas, die Sampler und das Nebenbild, dazu die Zeichenliste der Oberfläche (boxes,
! ui_draw.f90: Kästen und Zeichnungen), die all das benutzt und je Ebene zeichnet. Schriften als Daten stehen in
! type_faces.f90 und werden hier unter denselben Namen weitergereicht.
! Die Zeichenfläche ist 720 Einheiten hoch und so breit, wie es das Seitenverhältnis des Fensters ergibt
! (1280 bei 16:9). Ihr Ursprung liegt links oben, y wächst nach unten.
module text_overlay
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int8_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: real64
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_rect, only: sdl_rect
    use :: sdl3_stdinc, only: uint32
    use :: type_faces, only: glyph_box, type_face, utf8_to_codes, utf8_to_latin1, glyph_index, pair_key, face_width, &
                             REPLACEMENT_CHARACTER, LINE_FEED, GLYPH_ASPECT, builtin_block, face_block, TEXT_ROTATE_CCW, &
                             TEXT_ROTATE_CW
    use :: ui_shapes, only: ui_pen, FILTER_SMOOTH, FILTER_SHARP, FILTER_PIXEL, BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY
    use :: ui_draw, only: ui_draw_list, UI_LAYERS, MAX_VIEWS
    use :: elements, only: ELEMENT_TEXT
    use :: ui_text_layout, only: text_caret_position, text_index_at, text_wrapped
    use :: font_size, only: font_page, page_load, page_ensure, page_take_dirty, PAGE_WIDTH, PAGE_HEIGHT
    use :: sdf_pages, only: sdf_page, sdf_page_load, sdf_page_ensure, sdf_page_take_dirty
    use :: symbol_pages, only: symbol_atlas, symbol_entry, MAX_SYMBOL_SIZES
    implicit none
    private

    public :: text_layer, utf8_to_latin1, utf8_to_codes, glyph_box, type_face, face_width
    public :: glyph_index, pair_key, REPLACEMENT_CHARACTER
    ! Wie das Bild eines Kastens gelesen wird: weich über die verkleinerten Stufen der Textur (Mipmaps; die Vorgabe),
    ! scharf nur aus dem Bild selbst (zwischen seinen Bildpunkten gemittelt), oder Bildpunkt für Bildpunkt ohne
    ! Mitteln (nächster Nachbar). Die Nummern stehen in ui_shapes.f90.
    public :: FILTER_SMOOTH, FILTER_SHARP, FILTER_PIXEL

    real(c_float), parameter, public :: CANVAS_HEIGHT = 720.0_c_float
    integer, parameter, public :: MAX_FONTS = 32
    integer, parameter, public :: UI_UNITS_CANVAS = 0, UI_UNITS_DP = 1, UI_UNITS_PIXELS = 2
    ! Mischart eines Kastens. 0 normal (Quelle mal Deckkraft über dem Ziel), 1 additiv
    ! (`Ziel + Quelle mal Deckkraft`), 2 multiplikativ (`Ziel mal Quelle`). Gemischt wird im sRGB-Ziel, also linear.
    ! Die Nummern stehen in ui_shapes und gelten für Kästen und Zeichnungen gleich.
    public :: BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY

    type :: text_layer
        private
        ! Höchste Ebene im internen Pixelbild des Hauptfensters; -1 zeichnet alle Ebenen im Fenster.
        integer, public :: scene_layer = -1
        ! Die Zeichenliste der Oberfläche (Kästen und Zeichnungen, ui_draw.f90): teilt Ebenen, Zeichenfläche und
        ! Schriften dieser Schicht; die Skript-API (api_boxes.f90) erreicht sie als hud%boxes.
        type(ui_draw_list), public :: boxes
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: sampler = c_null_ptr
        ! Für Bilder, die scharf bleiben sollen: ohne die verkleinerten Stufen, gemittelt und Bildpunkt für Bildpunkt.
        type(c_ptr) :: sharp_sampler = c_null_ptr
        type(c_ptr) :: pixel_sampler = c_null_ptr
        type(c_ptr) :: font = c_null_ptr
        type(type_face), allocatable :: faces(:)
        integer :: face_count = 0
        ! Schriften je Pixelgröße mit Zeichen auf Abruf (font_size.f90). pages(i) gehört zu faces(i);
        ! sized(i) sagt, ob diese Schrift so entstand. Die Seite liegt in einer eigenen Textur ohne Mipmaps.
        type(font_page), allocatable :: pages(:)
        logical, allocatable :: sized(:)
        ! Schriften als Abstandsfeld (sdf_pages.f90), ebenso je Nummer; sdf(i) sagt, ob faces(i) so entstand.
        ! Die Seite liegt in einer eigenen Textur mit einem Kanal (R8, 2048 x 2048), ohne Mipmaps.
        type(sdf_page), allocatable :: sdf_pages(:)
        logical, allocatable :: sdf(:)
        type(c_ptr) :: font_transfer = c_null_ptr
        integer :: font_transfer_size = 0
        ! Symbolatlas je Pixelgröße (symbol_atlas.f90); Texturen liegen wie bei den Schriftseiten hier, eine
        ! feste Seite 1024 x 1024 je Größe ohne Mipmaps. Der Übertragungspuffer der Schriften wird mitbenutzt.
        type(symbol_atlas) :: symbols
        type(c_ptr), allocatable :: symbol_textures(:)
        ! Einheit und Skalierung der Oberfläche für die Zeichenliste (dp) und die Größe der Seite.
        integer :: ui_units = UI_UNITS_CANVAS
        real(c_float) :: ui_scale = 1.0_c_float
        type(c_ptr) :: view_images(MAX_VIEWS) = c_null_ptr
    contains
        procedure :: layout_elements
        procedure :: layout_once
        procedure :: ensure_styled_fonts
        procedure :: element_caret
        procedure :: element_index_at
        procedure :: init
        procedure :: refresh
        procedure :: destroy
        procedure :: clear
        procedure :: add_font
        procedure :: create_sized_font
        procedure :: create_sdf_font
        procedure :: ensure_font_text
        procedure :: sdf_face
        procedure :: face_texture
        procedure :: ensure_symbol
        procedure :: set_ui_metrics
        procedure :: surface_units
        procedure :: text_width
        procedure :: text_extent
        procedure :: wrap_text
        procedure :: clear_views
        procedure :: set_view_image
        procedure :: set_view_premultiplied
        procedure :: view_box_pixels
        procedure :: release_image
        procedure :: prepare
        procedure :: prepare_pipelines
        procedure :: draw
        procedure :: draw_window
        procedure :: drawing_text
        procedure :: settle_boxes
        procedure :: changed
        procedure :: box_stat
        procedure, private :: create_gpu
        procedure, private :: upload_symbol_page
        procedure, private :: upload_pixels
        procedure, private :: upload_sdf_page
        procedure, private :: restore_symbol_pages
    end type text_layer

contains

    ! font ist die Textur mit dem Schriftatlas; die Formate sind die des Ziels, in das die Szene gezeichnet wird.
    function init(self, device, color_format, depth_format, font) result(ok)
        class(text_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: device, font
        integer(c_int), intent(in) :: color_format, depth_format
        logical :: ok

        self%device = device
        self%font = font
        allocate (self%faces(MAX_FONTS), self%pages(MAX_FONTS), self%sized(MAX_FONTS))
        self%sized = .false.
        allocate (self%sdf_pages(MAX_FONTS), self%sdf(MAX_FONTS))
        self%sdf = .false.
        allocate (self%symbol_textures(MAX_SYMBOL_SIZES))
        self%symbol_textures = c_null_ptr
        ok = self%create_gpu(device, color_format, depth_format)
        ! Ohne Gerät gibt es keine Schrifttextur; die Schicht führt Schriften und Kästen trotzdem.
        if (c_associated(device)) ok = ok .and. c_associated(font)
    end function init

    ! Legt die GPU-Objekte an (ohne die Felder der Schicht); die Arrays muss init angelegt haben.
    function create_gpu(self, device, color_format, depth_format) result(ok)
        class(text_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        logical :: ok

        type(sdl_gpu_sampler_create_info) :: sampler_info

        call self%boxes%init(device, color_format, depth_format)
        ! Ohne Gerät (--headless) führt die Schicht Schriften und Kästen wie sonst, zeichnet sie aber nicht.
        ok = .true.
        if (.not. c_associated(device)) return

        ! Ohne Wiederholung am Rand, damit Nachbarzeichen des Atlas nicht hereinscheinen.
        sampler_info%min_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mag_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_LINEAR
        sampler_info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%max_lod = 1000.0_c_float
        self%sampler = sdl_create_gpu_sampler(device, sampler_info)
        ! Dieselben ohne die verkleinerten Stufen: nur das Bild selbst.
        sampler_info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        sampler_info%max_lod = 0.0_c_float
        self%sharp_sampler = sdl_create_gpu_sampler(device, sampler_info)
        sampler_info%min_filter = SDL_GPU_FILTER_NEAREST
        sampler_info%mag_filter = SDL_GPU_FILTER_NEAREST
        self%pixel_sampler = sdl_create_gpu_sampler(device, sampler_info)

        ok = c_associated(self%sampler) .and. c_associated(self%sharp_sampler) .and. c_associated(self%pixel_sampler)
        if (.not. ok) print '(2a)', "Text im Bild: ", sdl_get_error()
    end function create_gpu

    ! Das Tiefenformat des Ziels hat gewechselt (die Tiefe der Szene bekam eine Schablone). Die GPU-Objekte
    ! werden mit dem neuen Format neu angelegt; Schriften und Kästen bleiben.
    subroutine refresh(self, device, color_format, depth_format)
        class(text_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format

        call self%destroy(keep_sdf=.true.)
        self%device = device
        if (.not. self%create_gpu(device, color_format, depth_format)) &
            print '(a)', "Text im Bild: Neuanlage nach dem Wechsel des Tiefenformats gescheitert."
        call self%restore_symbol_pages()
    end subroutine refresh

    ! Legt nach einer Neuanlage die Texturen der Symbolseiten wieder an, lädt ihren Inhalt und hängt sie den
    ! Kästen an; die Seiten selbst (CPU) blieben erhalten.
    subroutine restore_symbol_pages(self)
        class(text_layer), intent(inout) :: self

        integer, allocatable :: sizes(:)
        integer :: i

        if (.not. allocated(self%symbol_textures)) return
        if (.not. allocated(self%symbols%pages)) return
        allocate (sizes(self%symbols%count))
        do i = 1, self%symbols%count
            sizes(i) = self%symbols%pages(i)%raster_size
            if (c_associated(self%device)) then
                self%symbol_textures(i) = create_font_texture(self%device)
                if (c_associated(self%symbol_textures(i))) call self%upload_symbol_page(i, .true.)
            end if
        end do
        call self%boxes%relink_symbols(sizes, self%symbol_textures)
    end subroutine restore_symbol_pages

    ! Gibt die GPU-Objekte frei (die Schrifttextur gehört dem Textur-Cache). keep_sdf behält die Texturen der
    ! SDF-Schriften (Neuanlage nach einem Wechsel des Tiefenformats: Die Texturen hängen nicht davon ab, und die
    ! Schriften und Kästen behalten so ihre Zeiger).
    subroutine destroy(self, keep_sdf)
        class(text_layer), intent(inout) :: self
        logical, intent(in), optional :: keep_sdf

        integer :: i
        logical :: keep

        keep = .false.
        if (present(keep_sdf)) keep = keep_sdf
        if (allocated(self%sdf_pages) .and. .not. keep) then
            do i = 1, size(self%sdf_pages)
                if (c_associated(self%sdf_pages(i)%face%texture) .and. c_associated(self%device)) &
                    call sdl_release_gpu_texture(self%device, self%sdf_pages(i)%face%texture)
                self%sdf_pages(i)%face%texture = c_null_ptr
            end do
        end if
        call self%boxes%destroy()
        if (allocated(self%pages)) then
            do i = 1, size(self%pages)
                if (c_associated(self%pages(i)%face%texture) .and. c_associated(self%device)) &
                    call sdl_release_gpu_texture(self%device, self%pages(i)%face%texture)
                self%pages(i)%face%texture = c_null_ptr
            end do
        end if
        if (allocated(self%symbol_textures)) then
            do i = 1, size(self%symbol_textures)
                if (c_associated(self%symbol_textures(i)) .and. c_associated(self%device)) &
                    call sdl_release_gpu_texture(self%device, self%symbol_textures(i))
                self%symbol_textures(i) = c_null_ptr
            end do
        end if
        if (c_associated(self%font_transfer) .and. c_associated(self%device)) &
            call sdl_release_gpu_transfer_buffer(self%device, self%font_transfer)
        self%font_transfer = c_null_ptr
        self%font_transfer_size = 0
        if (.not. c_associated(self%device)) return
        if (c_associated(self%sampler)) call sdl_release_gpu_sampler(self%device, self%sampler)
        if (c_associated(self%sharp_sampler)) call sdl_release_gpu_sampler(self%device, self%sharp_sampler)
        if (c_associated(self%pixel_sampler)) call sdl_release_gpu_sampler(self%device, self%pixel_sampler)
        self%sharp_sampler = c_null_ptr
        self%pixel_sampler = c_null_ptr
        self%sampler = c_null_ptr
        self%device = c_null_ptr
    end subroutine destroy

    ! Weltleeren: Kästen und Zeichnungen der Welt gehen (ihre Kennungen gelten danach nicht mehr), Schriften bleiben
    ! geladen.
    subroutine clear(self)
        class(text_layer), intent(inout) :: self

        call self%boxes%clear()
    end subroutine clear

    ! Nimmt eine Schrift auf und liefert ihre Nummer ab 1; 0 (die eingebaute), wenn kein Platz mehr ist. Die Textur
    ! gehört weiter dem, der sie angelegt hat.
    function add_font(self, face) result(id)
        class(text_layer), intent(inout) :: self
        type(type_face), intent(in) :: face
        integer :: id

        id = 0
        if (.not. allocated(self%faces)) return
        ! Ohne Gerät gibt es keine Textur, die Maße der Zeichen gelten trotzdem.
        if (.not. c_associated(face%texture) .and. c_associated(self%device)) return
        if (self%face_count >= size(self%faces)) return
        self%face_count = self%face_count + 1
        self%faces(self%face_count) = face
        id = self%face_count
    end function add_font

    ! Lädt eine TrueType-Schrift als Seite in dieser Pixelgröße; ihre Zeichen entstehen beim ersten Gebrauch
    ! (font_size.f90). Liefert ihre Nummer wie add_font, 0 ohne Platz oder bei einem Lesefehler. axis_tags und
    ! axis_values wählen die Instanz einer variablen Schrift (font_size%page_load).
    function create_sized_font(self, path, pixels, darken, linear, dose, axis_tags, axis_values) result(id)
        class(text_layer), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: pixels
        logical, intent(in), optional :: darken, linear
        real(c_float), intent(in), optional :: dose
        character(len=4), intent(in), optional :: axis_tags(:)
        real(real64), intent(in), optional :: axis_values(:)
        integer :: id

        character(len=:), allocatable :: error
        integer :: slot

        id = 0
        if (.not. allocated(self%pages)) return
        if (self%face_count >= size(self%faces)) return
        slot = self%face_count + 1
        call page_load(self%pages(slot), path, pixels, error, darken, linear, dose, axis_tags, axis_values)
        if (.not. allocated(self%pages(slot)%pixels)) then
            print '(4a)', "font-size: ", path, ": ", error
            return
        end if
        if (c_associated(self%device)) then
            self%pages(slot)%face%texture = create_font_texture(self%device)
            if (.not. c_associated(self%pages(slot)%face%texture)) then
                print '(2a)', "font-size: Textur nicht anlegbar: ", path
                return
            end if
        end if
        id = self%add_font(self%pages(slot)%face)
        if (id == 0) then
            if (c_associated(self%pages(slot)%face%texture)) &
                call sdl_release_gpu_texture(self%device, self%pages(slot)%face%texture)
            self%pages(slot)%face%texture = c_null_ptr
            return
        end if
        self%sized(id) = .true.
        call upload_page(self, id, .true.)
    end function create_sized_font

    ! Lädt eine TrueType-Schrift als Abstandsfeld (sdf_pages.f90) mit em_pixels Atlas-Bildpunkten je Geviert
    ! und der Reichweite range; die Zeichen entstehen beim ersten Gebrauch. Liefert ihre Nummer wie add_font, 0 ohne
    ! Platz oder bei einem Fehler (mit Meldung). Die Seite geht einmal ganz in die Textur (die freien Texel sind 0,
    ! also ganz außen), danach nur ihr geänderter Bereich.
    function create_sdf_font(self, path, em_pixels, range) result(id)
        class(text_layer), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: em_pixels, range
        integer :: id

        character(len=:), allocatable :: error
        integer :: slot

        id = 0
        if (.not. allocated(self%sdf_pages)) return
        if (self%face_count >= size(self%faces)) return
        slot = self%face_count + 1
        call sdf_page_load(self%sdf_pages(slot), path, error, em_pixels, range)
        if (len(error) > 0 .or. .not. allocated(self%sdf_pages(slot)%pixels)) then
            print '(4a)', "font-sdf: ", path, ": ", error
            return
        end if
        associate (face => self%sdf_pages(slot)%face)
            face%sdf = .true.
            face%sdf_range = real(self%sdf_pages(slot)%range, c_float)
            face%sdf_em = real(self%sdf_pages(slot)%em_pixels, c_float)
            ! Atlas-Bildpunkte je Zeilenhöhe, wie store_glyph sie rechnet (ascent - descent in Geviert).
            face%sdf_line = real(self%sdf_pages(slot)%source%ascent - self%sdf_pages(slot)%source%descent, c_float) &
                            * face%sdf_em / real(self%sdf_pages(slot)%source%units_per_em, c_float)
            face%texture = c_null_ptr
            if (c_associated(self%device)) then
                face%texture = create_sdf_texture(self%device, self%sdf_pages(slot)%side)
                if (.not. c_associated(face%texture)) then
                    print '(2a)', "font-sdf: Textur nicht anlegbar: ", path
                    return
                end if
            end if
        end associate
        id = self%add_font(self%sdf_pages(slot)%face)
        if (id == 0) then
            if (c_associated(self%sdf_pages(slot)%face%texture)) &
                call sdl_release_gpu_texture(self%device, self%sdf_pages(slot)%face%texture)
            self%sdf_pages(slot)%face%texture = c_null_ptr
            return
        end if
        self%sdf(id) = .true.
        call self%upload_sdf_page(id, .true.)
    end function create_sdf_font

    ! Welttext: ob font eine SDF-Schrift ist, und dann eine Kopie ihrer Maße und Zeichen (zum Setzen eines
    ! Texts; nur bei Änderung gerufen).
    function sdf_face(self, font, face) result(ok)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: font
        type(type_face), intent(out) :: face
        logical :: ok

        ok = .false.
        if (font < 1 .or. font > self%face_count) return
        if (.not. allocated(self%sdf)) return
        if (.not. self%sdf(font)) return
        face = self%faces(font)
        ok = .true.
    end function sdf_face

    ! Welttext: die Textur der Schrift font (ohne Gerät oder ohne Schrift c_null_ptr).
    function face_texture(self, font) result(texture)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: font
        type(c_ptr) :: texture

        texture = c_null_ptr
        if (font < 1 .or. font > self%face_count) return
        texture = self%faces(font)%texture
    end function face_texture

    ! Holt die Zeichen von text in die Schrift font, sofern sie noch fehlen, und lädt den geänderten Bereich hoch.
    ! page_changed sagt, ob die Seite Zeichen dazubekommen hat (für den, der danach das Layout neu rechnen muss).
    subroutine ensure_font_text(self, font, text, page_changed)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: font
        character(len=*), intent(in) :: text
        logical, intent(out), optional :: page_changed

        logical :: changed
        integer :: added

        if (present(page_changed)) page_changed = .false.
        if (font < 1 .or. font > self%face_count) return
        if (allocated(self%sdf)) then
            if (self%sdf(font)) then
                ! Auch Zeichen ohne Bild (Leerzeichen) ändern die Schrift; hochgeladen wird nur bei neuem Bild.
                added = self%sdf_pages(font)%glyphs_added
                call sdf_page_ensure(self%sdf_pages(font), text, changed)
                if (self%sdf_pages(font)%glyphs_added == added) return
                self%faces(font) = self%sdf_pages(font)%face
                if (changed) call self%upload_sdf_page(font, .false.)
                if (present(page_changed)) page_changed = .true.
                return
            end if
        end if
        if (.not. allocated(self%sized)) return
        if (.not. self%sized(font)) return
        call page_ensure(self%pages(font), text, changed)
        if (.not. changed) return
        self%faces(font) = self%pages(font)%face
        call upload_page(self, font, .false.)
        if (present(page_changed)) page_changed = .true.
    end subroutine ensure_font_text

    ! Holt das Symbol path in der Pixelgröße raster_size in den Atlas (symbol_atlas.f90) und liefert seine Textur.
    ! Der Eintrag trägt Ausschnitt, Maße und ob es feste Farben hat; width 0 heißt, dass es nicht ging (Meldung).
    function ensure_symbol(self, raster_size, path, entry, staged) result(texture)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: raster_size
        character(len=*), intent(in) :: path
        type(symbol_entry), intent(out) :: entry
        logical, intent(in), optional :: staged
        type(c_ptr) :: texture

        character(len=:), allocatable :: error
        logical :: created, added

        texture = c_null_ptr
        entry%width = 0
        if (.not. allocated(self%symbol_textures)) return
        associate (index => self%symbols%page_for(raster_size, created))
            if (index <= 0) then
                print '(3a,i0,a)', "symbol: ", path, ": mehr als ", MAX_SYMBOL_SIZES, " Pixelgrößen im Vorrat"
                return
            end if
            ! Die Textur der Seite fehlt, wenn sie ohne Gerät angelegt wurde (etwa vor dem ersten Bild eines
            ! Laufs ohne GPU) oder wenn ihre Anlage einmal scheiterte. Ohne Textur bliebe jeder Kasten dieser
            ! Größe leer, auch beim erneuten Setzen je Bild; deshalb entsteht sie hier nachträglich. Trägt die
            ! Seite schon Einträge, geht sie ganz mit; eine frisch angelegte überträgt gleich ihr erstes Symbol
            ! nur im geänderten Bereich (sonst wichen Bilder an den Symbolrändern ab).
            if (c_associated(self%device) .and. .not. c_associated(self%symbol_textures(index))) then
                self%symbol_textures(index) = create_font_texture(self%device)
                if (.not. c_associated(self%symbol_textures(index))) then
                    print '(2a)', "symbol: Textur nicht anlegbar: ", path
                    return
                end if
                if (self%symbols%pages(index)%count > 0) call self%upload_symbol_page(index, .true.)
            end if
            entry = self%symbols%pages(index)%find(path)
            if (entry%width > 0) then
                texture = self%symbol_textures(index)
                return
            end if
            if (present(staged)) then
                call self%symbols%pages(index)%add(path, raster_size, entry, added, error, staged)
            else
                call self%symbols%pages(index)%add(path, raster_size, entry, added, error, .false.)
            end if
            if (len(error) > 0) then
                print '(4a)', "symbol: ", path, ": ", error
                entry%width = 0
                return
            end if
            if (added) call self%upload_symbol_page(index, .false.)
            texture = self%symbol_textures(index)
        end associate
    end function ensure_symbol

    ! Einheit (UI_UNITS_*) und Skalierung (Bildpunkte je dp) der Oberfläche; sie gelten für die Zeichenliste.
    subroutine set_ui_metrics(self, units, scale)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: units
        real(c_float), intent(in) :: scale

        self%ui_units = min(max(units, UI_UNITS_CANVAS), UI_UNITS_PIXELS)
        if (scale > 0.0_c_float) self%ui_scale = scale
    end subroutine set_ui_metrics

    ! Größe des Fensters in Einheiten der Zeichenliste (dp, Bildpunkte oder Zeichenfläche), dieselbe Rechnung wie in
    ! draw_window. Wer prüft, ob ein Kasten im Fenster liegt, vergleicht dessen Lage damit.
    function surface_units(self, width, height) result(size)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: width, height
        real(c_float) :: size(2)

        real(c_float) :: scale

        select case (self%ui_units)
        case (UI_UNITS_DP)
            scale = self%ui_scale
            size = [real(width, c_float) / scale, real(height, c_float) / scale]
        case (UI_UNITS_PIXELS)
            size = [real(width, c_float), real(height, c_float)]
        case default
            size = [CANVAS_HEIGHT * real(width, c_float) / real(height, c_float), CANVAS_HEIGHT]
        end select
    end function surface_units

    ! Überträgt die ganze Seite (whole) oder das seit dem letzten Mal geänderte Rechteck in die Textur.
    subroutine upload_page(self, font, whole)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: font
        logical, intent(in) :: whole

        integer :: x0, y0, x1, y1

        if (.not. allocated(self%pages)) return
        if (font < 1 .or. font > self%face_count) return
        if (whole) then
            x0 = 0
            y0 = 0
            x1 = PAGE_WIDTH
            y1 = PAGE_HEIGHT
        else
            call page_take_dirty(self%pages(font), x0, y0, x1, y1)
        end if
        call self%upload_pixels(self%pages(font)%pixels, self%pages(font)%face%texture, x0, y0, x1, y1)
    end subroutine upload_page

    ! Dasselbe für eine Symbolseite: dieselbe Größe und dasselbe Format wie eine Schriftseite.
    subroutine upload_symbol_page(self, index, whole)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: index
        logical, intent(in) :: whole

        integer :: x0, y0, x1, y1

        if (.not. allocated(self%symbols%pages)) return
        if (index < 1 .or. index > self%symbols%count) return
        if (whole) then
            x0 = 0
            y0 = 0
            x1 = PAGE_WIDTH
            y1 = PAGE_HEIGHT
        else
            call self%symbols%pages(index)%take_dirty(x0, y0, x1, y1)
        end if
        call self%upload_pixels(self%symbols%pages(index)%pixels, self%symbol_textures(index), x0, y0, x1, y1)
    end subroutine upload_symbol_page

    ! Überträgt ein Rechteck (0-basiert, halboffen) einer Seite in ihre Textur; ohne Gerät oder Textur geschieht
    ! nichts. Der Übertragungspuffer wächst nach Bedarf und bleibt für Schriften und Symbole derselbe.
    subroutine upload_pixels(self, pixels, texture, x0, y0, x1, y1)
        class(text_layer), intent(inout) :: self
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        type(c_ptr), intent(in) :: texture
        integer, intent(in) :: x0, y0, x1, y1

        type(sdl_gpu_transfer_buffer_create_info) :: info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: mapped_address, command_buffer, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :, :)
        integer :: w, h, i, j, c, needed
        logical(c_bool) :: submitted

        if (.not. c_associated(self%device) .or. .not. c_associated(texture)) return
        w = x1 - x0
        h = y1 - y0
        if (w <= 0 .or. h <= 0) return
        needed = 4 * w * h
        if (.not. c_associated(self%font_transfer) .or. self%font_transfer_size < needed) then
            if (c_associated(self%font_transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%font_transfer)
            info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            info%size = int(max(needed, 4 * PAGE_WIDTH * PAGE_HEIGHT), uint32)
            self%font_transfer = sdl_create_gpu_transfer_buffer(self%device, info)
            self%font_transfer_size = int(max(needed, 4 * PAGE_WIDTH * PAGE_HEIGHT))
            if (.not. c_associated(self%font_transfer)) return
        end if
        mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%font_transfer, .true._c_bool)
        if (.not. c_associated(mapped_address)) return
        call c_f_pointer(mapped_address, mapped, [4, w, h])
        do j = 1, h
            do i = 1, w
                do c = 1, 4
                    mapped(c, i, j) = pixels(c, x0 + i, y0 + j)
                end do
            end do
        end do
        call sdl_unmap_gpu_transfer_buffer(self%device, self%font_transfer)
        source%transfer_buffer = self%font_transfer
        source%offset = 0
        source%pixels_per_row = int(w, uint32)
        source%rows_per_layer = int(h, uint32)
        destination%texture = texture
        destination%x = int(x0, uint32)
        destination%y = int(y0, uint32)
        destination%w = int(w, uint32)
        destination%h = int(h, uint32)
        destination%d = 1
        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        submitted = sdl_submit_gpu_command_buffer(command_buffer)
    end subroutine upload_pixels

    ! Überträgt die ganze SDF-Seite (whole) oder ihr seit dem letzten Mal geändertes Rechteck in ihre Textur
    ! (ein Byte je Texel). Der Übertragungspuffer ist derselbe wie für Schrift- und Symbolseiten.
    subroutine upload_sdf_page(self, font, whole)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: font
        logical, intent(in) :: whole

        type(sdl_gpu_transfer_buffer_create_info) :: info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: mapped_address, command_buffer, copy_pass, texture
        integer(c_int8_t), pointer :: mapped(:, :)
        integer :: x0, y0, x1, y1, w, h, j, needed
        logical(c_bool) :: submitted

        if (.not. allocated(self%sdf_pages)) return
        if (font < 1 .or. font > self%face_count) return
        if (.not. allocated(self%sdf_pages(font)%pixels)) return
        if (whole) then
            x0 = 0
            y0 = 0
            x1 = self%sdf_pages(font)%side
            y1 = self%sdf_pages(font)%side
            ! Was bis hier geschrieben ist, geht mit; der Bereich gilt danach als übertragen.
            call sdf_page_take_dirty(self%sdf_pages(font), w, h, j, needed)
        else
            call sdf_page_take_dirty(self%sdf_pages(font), x0, y0, x1, y1)
        end if
        texture = self%sdf_pages(font)%face%texture
        if (.not. c_associated(self%device) .or. .not. c_associated(texture)) return
        w = x1 - x0
        h = y1 - y0
        if (w <= 0 .or. h <= 0) return
        needed = w * h
        if (.not. c_associated(self%font_transfer) .or. self%font_transfer_size < needed) then
            if (c_associated(self%font_transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%font_transfer)
            info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            info%size = int(max(needed, 4 * PAGE_WIDTH * PAGE_HEIGHT), uint32)
            self%font_transfer = sdl_create_gpu_transfer_buffer(self%device, info)
            self%font_transfer_size = int(max(needed, 4 * PAGE_WIDTH * PAGE_HEIGHT))
            if (.not. c_associated(self%font_transfer)) then
                self%font_transfer_size = 0
                return
            end if
        end if
        mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%font_transfer, .true._c_bool)
        if (.not. c_associated(mapped_address)) return
        call c_f_pointer(mapped_address, mapped, [w, h])
        do j = 1, h
            mapped(:, j) = self%sdf_pages(font)%pixels(x0 + 1:x1, y0 + j)
        end do
        call sdl_unmap_gpu_transfer_buffer(self%device, self%font_transfer)
        source%transfer_buffer = self%font_transfer
        source%offset = 0
        source%pixels_per_row = int(w, uint32)
        source%rows_per_layer = int(h, uint32)
        destination%texture = texture
        destination%x = int(x0, uint32)
        destination%y = int(y0, uint32)
        destination%w = int(w, uint32)
        destination%h = int(h, uint32)
        destination%d = 1
        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        submitted = sdl_submit_gpu_command_buffer(command_buffer)
    end subroutine upload_sdf_page

    ! Textur einer SDF-Seite: ein Kanal (R8), eine Stufe, nur zum Abtasten.
    function create_sdf_texture(device, side) result(texture)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: side
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = SDL_GPU_TEXTUREFORMAT_R8_UNORM
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(side, uint32)
        info%height = int(side, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
    end function create_sdf_texture

    ! Textur einer Schriftseite: eine Stufe, nur zum Abtasten; die Zeichen kommen mit upload_page hinein.
    function create_font_texture(device) result(texture)
        type(c_ptr), intent(in) :: device
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(PAGE_WIDTH, uint32)
        info%height = int(PAGE_HEIGHT, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
    end function create_font_texture

    ! Breite der längsten Zeile von text (UTF-8) in der Schrift font bei der Zeilenhöhe size.
    function text_width(self, font, text, size) result(width)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: font
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size
        real(c_float) :: width

        integer, allocatable :: codes(:)
        integer :: i, run

        if (font >= 1 .and. font <= self%face_count) then
            width = face_width(self%faces(font), utf8_to_codes(text), size)
            return
        end if
        codes = utf8_to_latin1(text)
        width = 0.0_c_float
        run = 0
        do i = 1, ubound(codes, 1)
            run = merge(0, run + 1, codes(i) == LINE_FEED)
            width = max(width, real(run, c_float) * size * GLYPH_ASPECT)
        end do
    end function text_width

    ! Die Zeilen, die das native Layout bei :wrap true aus text bildet, mit Zeilenwechseln verbunden (für ui.wrap
    ! im Skript). Dieselben Maße wie das Layout: Schrift mit Unterschneidung, eingebaute Schrift, UTF-8.
    function wrap_text(self, font, text, size, width) result(joined)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: font
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size, width
        character(len=:), allocatable :: joined

        type(type_face) :: none(0)

        if (allocated(self%faces)) then
            call text_wrapped(text, font, size, self%faces(:self%face_count), width, joined)
        else
            call text_wrapped(text, font, size, none, width, joined)
        end if
    end function wrap_text

    ! Waagerechte Ausdehnung von text nach einer Drehung. Ungedreht ist das die Breite der längsten Zeile,
    ! gedreht um 90° die Höhe des Blocks (Zeilenzahl mal Zeilenabstand); die senkrechte Ausdehnung ist entsprechend
    ! die jeweils andere Zahl (Breite und Höhe sind vertauscht).
    function text_extent(self, font, text, size, rotation) result(width)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: font, rotation
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size
        real(c_float) :: width

        integer, allocatable :: codes(:)
        real(c_float) :: block_width, block_height

        if (rotation == TEXT_ROTATE_CCW .or. rotation == TEXT_ROTATE_CW) then
            if (font >= 1 .and. font <= self%face_count) then
                codes = utf8_to_codes(text)
                call face_block(self%faces(font), codes, size, block_width, block_height)
            else
                codes = utf8_to_latin1(text)
                call builtin_block(codes, size, block_width, block_height)
            end if
            width = block_height
            return
        end if
        width = self%text_width(font, text, size)
    end function text_extent

    ! Kästen ohne die Ansicht auf dem Platz place (0: alle); sie werden wieder einfarbig.
    subroutine clear_views(self, place)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: place
        integer :: k
        do k = 1, MAX_VIEWS
            if (place == 0 .or. place == k) call self%set_view_image(k, c_null_ptr)
        end do
        call self%boxes%clear_box_views(place)
    end subroutine clear_views

    ! Textur der Ansicht auf dem Platz place. Nur ein Quellenwechsel macht Geometrie neu, niemals der neue Inhalt
    ! derselben GPU-Textur.
    subroutine set_view_image(self, place, image)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: place
        type(c_ptr), intent(in) :: image
        if (place < 1 .or. place > MAX_VIEWS) return
        if (c_associated(self%view_images(place), image)) return
        if (.not. c_associated(self%view_images(place)) .and. .not. c_associated(image)) return
        self%view_images(place) = image
        ! Kästen mit dieser Ansicht tragen dieselbe Textur; ein Wechsel nimmt sie neu auf.
        call self%boxes%set_view_image(place, image)
    end subroutine set_view_image

    ! Ob das Bild der Ansicht place vormultipliziert mit Deckung im Alpha ist (eine Bühne); die Kästen mischen es dann
    ! so.
    subroutine set_view_premultiplied(self, place, on)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: place
        logical, intent(in) :: on
        call self%boxes%set_view_premultiplied(place, on)
    end subroutine set_view_premultiplied

    ! Größe in Bildpunkten des Fensters (window_height hoch) des ersten sichtbaren Kastens, der die Ansicht
    ! place zeigt, auf ganze Bildpunkte gerundet; 0, 0 ohne einen solchen. Umgerechnet wie in draw_window: Zeichenfläche
    ! mit der Höhe des Fensters, dp mit der Skalierung, Bildpunkte unverändert.
    function view_box_pixels(self, place, window_height) result(pixels)
        class(text_layer), intent(in) :: self
        integer, intent(in) :: place, window_height
        integer :: pixels(2)

        real(c_float) :: size(2), scale
        logical :: found

        pixels = 0
        call self%boxes%view_box_size(place, size, found)
        if (.not. found .or. window_height <= 0) return
        select case (self%ui_units)
        case (UI_UNITS_DP)
            scale = self%ui_scale
        case (UI_UNITS_PIXELS)
            scale = 1.0_c_float
        case default
            scale = real(window_height, c_float) / CANVAS_HEIGHT
        end select
        ! Begrenzt vor nint: nint einer riesigen Zahl läuft über.
        pixels = nint(min(max(size * scale, 0.0_c_float), 1.0e6_c_float))
    end function view_box_pixels

    ! Eine Textur, die ihr Besitzer freigeben will, verlässt vorher die Schicht: Kästen, die sie zeigen (Video),
    ! werden einfarbig, und kein Stück bindet sie danach noch. Ohne diesen Schritt band SDL nach dem Schließen eines
    ! Videos dessen freigegebene Textur.
    subroutine release_image(self, image)
        class(text_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: image

        if (.not. c_associated(image)) return
        call self%boxes%release_box_image(image)
    end subroutine release_image

    ! Lädt hoch, was sich an der Zeichenliste geändert hat (ohne Kästen und Zeichnungen: nichts).
    subroutine prepare(self, command_buffer)
        class(text_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer

        if (.not. allocated(self%faces) .or. .not. c_associated(self%device)) return
        ! Das Layout wird vor dem Hochladen nachgeführt: Ein Themenwechsel legt Texte auf eine andere Schriftseite,
        ! deren Zeichen erst layout_elements anfordert; ohne diese Stelle bliebe die Glyphe nach einem Themenwechsel
        ! leer.
        call self%layout_elements()
        call self%boxes%prepare(command_buffer, self%faces(:self%face_count), self%font)
    end subroutine prepare

    ! Legt die Pipelines der Zeichenliste vor dem Bild an (renderer, prepare_frame); staged: eine Bühne ist im Bild.
    subroutine prepare_pipelines(self, staged)
        class(text_layer), intent(inout) :: self
        logical, intent(in) :: staged

        if (.not. allocated(self%faces) .or. .not. c_associated(self%device)) return
        call self%boxes%prepare_pipelines(staged)
    end subroutine prepare_pipelines

    ! Zeichnet die Zeichenliste des Hauptfensters in den laufenden Render-Pass, dessen Ziel width x height Pixel hat:
    ! je Ebene ihre Abschnitte, Ebene 0 zuerst.
    subroutine draw(self, command_buffer, render_pass, width, height)
        class(text_layer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        integer, intent(in) :: width, height

        call self%draw_window(command_buffer, render_pass, width, height)
    end subroutine draw

    ! Die Oberfläche in den laufenden Render-Pass, dessen Ziel width x height Bildpunkte hat: je Ebene die Abschnitte
    ! der Zeichenliste, mit der Zeichenfläche dieses Ziels; first_layer und last_layer begrenzen die Ebenen,
    ! scene_pixels zeichnet in Bildpunkten.
    subroutine draw_window(self, command_buffer, render_pass, width, height, first_layer, last_layer, scene_pixels)
        class(text_layer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        integer, intent(in) :: width, height

        integer, optional, intent(in) :: first_layer,last_layer
        logical, optional, intent(in) :: scene_pixels
        integer :: first,last,units
        type(c_ptr) :: samplers(0:2)
        real(c_float) :: sizes(4), canvas_width, scale
        logical :: boxed(0:UI_LAYERS - 1)
        integer :: layer

        if (.not. c_associated(self%device)) return
        boxed = self%boxes%shown_layers()
        first=0
        last=UI_LAYERS-1
        if (present(first_layer)) first=max(first,first_layer)
        if (present(last_layer)) last=min(last,last_layer)
        if (first>last) return
        if (.not. any(boxed(first:last))) return
        units=self%ui_units
        if (present(scene_pixels)) then
            if (scene_pixels) units=UI_UNITS_PIXELS
        end if
        canvas_width = CANVAS_HEIGHT * real(width, c_float) / real(height, c_float)
        select case (units)
        case (UI_UNITS_DP)
            scale = self%ui_scale
            sizes = [real(width, c_float) / scale, real(height, c_float) / scale, &
                     real(width, c_float), real(height, c_float)]
        case (UI_UNITS_PIXELS)
            sizes = [real(width, c_float), real(height, c_float), real(width, c_float), real(height, c_float)]
        case default
            sizes = [canvas_width, CANVAS_HEIGHT, real(width, c_float), real(height, c_float)]
        end select
        samplers = [self%sampler, self%sharp_sampler, self%pixel_sampler]
        do layer = first,last
            if (boxed(layer)) call self%boxes%draw_layer(command_buffer, render_pass, layer, sizes, samplers, &
                                                         self%font)
        end do
        call sdl_set_gpu_scissor(render_pass, sdl_rect(0, 0, int(width, c_int), int(height, c_int)))
    end subroutine draw_window

    ! Text in eine offene Zeichnung (Kennung drawing) mit Schrift und Zeilenhöhe ihres Pinsels; hier, weil die
    ! Schriften dieser Schicht gehören.
    subroutine drawing_text(self, drawing, x, y, text)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: drawing
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text

        type(type_face) :: none(0)
        type(ui_pen) :: pen
        integer :: section

        section = self%boxes%drawing_slot(drawing)
        if (section == 0) return
        pen = self%boxes%drawing_pen(section)
        call self%ensure_font_text(pen%font, text)
        if (allocated(self%faces)) then
            call self%boxes%drawing_text(section, x, y, text, self%faces(:self%face_count), self%font)
        else
            call self%boxes%drawing_text(section, x, y, text, none, self%font)
        end if
    end subroutine drawing_text

    ! Layout auch ohne Bild/GPU, etwa für Rechteckabfragen im selben Skriptschritt.
    subroutine layout_elements(self)
        class(text_layer), intent(inout) :: self
        call self%layout_once()
        ! Ein Themenwechsel kann die Schrift eines Texts auf eine andere Seite gelegt haben (style%font_changed): Dort
        ! fehlen seine Zeichen noch. Sie werden hier angefordert; hat eine Seite Zeichen dazubekommen, rechnet das
        ! Layout mit den vollständigen Maßen erneut. In Ruhe ist die Liste leer und es bleibt bei einem Durchgang.
        if (self%ensure_styled_fonts()) call self%layout_once()
    end subroutine layout_elements

    subroutine layout_once(self)
        class(text_layer), intent(inout) :: self
        type(type_face) :: none(0)
        if (allocated(self%faces)) then
            call self%boxes%layout_elements(self%faces(:self%face_count))
        else
            call self%boxes%layout_elements(none)
        end if
    end subroutine layout_once

    ! Zeichen der Texte anfordern, deren Layoutschrift der Stil gewechselt hat (dieselbe Anforderung wie
    ! ensure_element_text in api_ui.f90: Schrift des Elements und Quelltext). Danach ist die Vormerkliste leer.
    ! Liefert wahr, wenn eine Seite Zeichen dazubekommen hat.
    function ensure_styled_fonts(self) result(changed)
        class(text_layer), intent(inout) :: self
        logical :: changed

        integer :: i, s, font
        logical :: page_changed

        changed = .false.
        associate (t => self%boxes%elements)
            do i = 1, t%style%font_change_count
                s = t%style%font_changed(i)
                if (s < 1 .or. s > t%used) cycle
                if (.not. t%alive(s)) cycle
                if (t%kind(s) /= ELEMENT_TEXT) cycle
                font = t%layout%font(s)
                if (font < 1 .or. font > self%face_count) cycle
                if (.not. allocated(t%layout%text(s)%source)) cycle
                call self%ensure_font_text(font, t%layout%text(s)%source, page_changed)
                changed = changed .or. page_changed
            end do
            t%style%font_change_count = 0
        end associate
    end function ensure_styled_fonts

    ! Lage der Schreibmarke eines Textelements an der Byteposition index: x ab seinem linken Rand, Oberkante der Zeile
    ! und Zeilenhöhe (Einheiten der Zeichenfläche). Text, Schrift, Größe, Breite und Umbruch kommen aus dem Layout;
    ! Ungültiges liefert Nullen.
    subroutine element_caret(self, handle, index, x, top, height)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: handle, index
        real(c_float), intent(out) :: x, top, height

        integer :: s

        x = 0
        top = 0
        height = 0
        if (.not. allocated(self%faces)) return
        call self%layout_elements()
        s = self%boxes%elements%resolve(handle)
        if (s == 0) return
        if (self%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        call text_caret_position(self%boxes%elements%layout%text(s), self%boxes%elements%layout%font(s), &
                                 self%boxes%elements%shown_size(s), self%faces(:self%face_count), &
                                 self%boxes%elements%layout%widths(s), self%boxes%elements%layout%wrap(s), index, &
                                 x, top, height)
    end subroutine element_caret

    ! Byteposition im Text eines Textelements, deren Schreibmarke dem Punkt (x, y) ab seinem linken oberen Rand am
    ! nächsten liegt; 0 bei ungültiger Kennung oder fremder Art.
    function element_index_at(self, handle, point_x, point_y) result(index)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: handle
        real(c_float), intent(in) :: point_x, point_y
        integer :: index

        integer :: s

        index = 0
        if (.not. allocated(self%faces)) return
        call self%layout_elements()
        s = self%boxes%elements%resolve(handle)
        if (s == 0) return
        if (self%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        index = text_index_at(self%boxes%elements%layout%text(s), self%boxes%elements%layout%font(s), &
                              self%boxes%elements%shown_size(s), self%faces(:self%face_count), &
                              self%boxes%elements%layout%widths(s), self%boxes%elements%layout%wrap(s), &
                              point_x, point_y)
    end function element_index_at

    ! Führt alles Vorgemerkte der Zeichenliste nach, ohne GPU: dasselbe settle, das der Renderer mit Gerät über
    ! text_layer%prepare je Bild ausführt. Ohne Gerät (--headless) ruft das Hauptprogramm es an derselben Stelle des
    ! Bildes auf, damit die Zahlen aus box_stat mit und ohne Gerät denselben Zeitraum meinen.
    subroutine settle_boxes(self)
        class(text_layer), intent(inout) :: self

        type(type_face) :: none(0)

        if (allocated(self%faces)) then
            call self%boxes%settle(self%faces(:self%face_count), self%font)
        else
            call self%boxes%settle(none, self%font)
        end if
    end subroutine settle_boxes

    ! Ob die Zeichenliste der Oberfläche etwas hat, das noch nicht gezeichnet ist
    ! (Zeichnen nur bei Änderung). Führt vorher das Layout nach, das ohnehin nötig wäre.
    function changed(self) result(yes)
        class(text_layer), intent(inout) :: self
        logical :: yes

        if (allocated(self%faces)) call self%layout_elements()
        yes = self%boxes%has_changes()
    end function changed

    ! Eine Zahl der Zeichenliste (STAT_* in ui_draw.f90) nach dem Nachführen alles Vorgemerkten, auch ohne GPU.
    function box_stat(self, which) result(value)
        class(text_layer), intent(inout) :: self
        integer, intent(in) :: which
        integer :: value

        call self%settle_boxes()
        value = self%boxes%stat(which)
    end function box_stat

end module text_overlay
