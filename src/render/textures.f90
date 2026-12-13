! Texturen aus Bilddateien: Laden über SDL3_image, Hochladen mit Mipmaps und ein Cache nach Pfad.
! Texturkoordinaten: (0, 0) ist die linke obere Ecke des Bildes, v wächst nach unten.
! Auch Würfeltexturen (Programmkarte 3) aus einem Bild mit sechs gleich großen Flächen untereinander (+X −X +Y −Y +Z
! −Z, oberste Zeile jeder Fläche zuerst; get_cube, create_cube_texture).
! Decals folgen F6 (refresh_images, decal_follow): Decal-Plätze vergleichen ihren Inhalt wie Modellplätze; ein brauchbarer
! Kandidat übernimmt über den Rückruf decal_follow alle Halter, der alte Platz wird frei.
module textures
    use :: image_sources
    use :: images, only: snapshot_image
    use, intrinsic :: iso_c_binding, only: c_float, c_associated, c_bool, c_f_pointer, c_int, c_int8_t, c_loc, c_null_ptr, c_ptr, &
                                           c_size_t, c_intptr_t
    use :: images, only: CHANNELS, decoded_image, decode_bytes, decode_file, embedded_name, image_key
    use :: material_png, only: contains_source, observed_image, is_watched, clear_png_sources
    use :: mip_format, only: MIP_FORMAT_RGBA16F
    use :: prefetch, only: prefetch_forget_image, prefetch_take_image
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: string_map_module, only: string_map
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_UPLOAD, LOAD_TIME_MIPMAPS, LOAD_TIME_DECODE
    implicit none
    private

    public :: texture_cache, create_cube_texture, create_cube_pair_texture, create_probe_array, release_probe_array
    public :: create_empty_layers

    public :: upload_lookup_texture

    integer, parameter :: FALLBACK_SIZE = 64
    integer, parameter :: FALLBACK_CELL = 8
    ! Lädt jede Datei höchstens einmal. Fehlt eine Datei oder ist sie defekt, gibt es einmal eine Meldung
    ! und danach das Ersatzbild (Schachbrett), damit die Stelle im Bild auffällt.
    ! Bytes aller Texturen, die angelegt wurden (mit ihren verkleinerten Stufen; ohne Gerät: so viele wären es) und
    ! ihre Zahl: für Messungen des Speichers (Streaming).
    integer(int64), public, protected :: resident_texture_bytes = 0
    integer, public, protected :: resident_textures = 0
    ! Schichtbilder mit mehr als einer Schicht (Programmkarten 1 und 2): Zahl, Schichten, geschätzte Bytes auf der
    ! Karte (Bildpunkte · 4 · 4/3 für die Stufen, wie resident_texture_bytes) und ebenso geschätzt die Bytes ihrer
    ! Einzelbilder vor dem Angleichen; für die Zeile in report.
    integer, public, protected :: layered_textures = 0, layered_layers = 0
    integer(int64), public, protected :: layered_bytes = 0, layered_source_bytes = 0
    ! Schlüsselanfang der Programmkarten von Decals in index_by_decal (nur release_decal gibt sie frei).
    character(len=*), parameter, public :: DECAL_LAYERS = 'decal-array:'

    ! Veränderliche Zeichentexturen gehören genau einer Zeichenliste. Kennungen bleiben bei
    ! Wiederverwendung ungültig, auch wenn SDL dieselbe Adresse nochmals vergibt.
    integer, parameter :: UI_TEXTURE_SLOTS = 256
    type :: drawing_texture
        type(c_ptr) :: gpu = c_null_ptr
        integer :: width = 0, height = 0, generation = 0
    end type
    type, public :: drawing_textures
        private
        type(drawing_texture) :: slots(UI_TEXTURE_SLOTS)
        type(c_ptr), public :: device = c_null_ptr
    contains
        procedure :: write => write_drawing_texture
        procedure :: resolve => drawing_texture_slot
        procedure :: get => get_drawing_texture
        procedure :: release => release_drawing_texture
        procedure :: clear => clear_drawing_textures
    end type

    integer, parameter :: IMAGE_FLAT=1, IMAGE_LAYERS=2, IMAGE_CUBE=3, IMAGE_PAIR=4
    ! Der Modellbau hält nur die Verwendung und ihre Inhalte. GPU-Plätze können
    ! nach einem gescheiterten Bau oder einer Rücknahme erneut vergeben werden.
    type, public :: built_image
        integer :: channel=0, kind=0
        character(:), allocatable :: key
        type(source_list) :: origin
    end type

    type :: texture_key
        character(len=:), allocatable :: text
        ! Ob der Platz eine brauchbare Textur führt. Bei einer fehlenden oder falschen Datei steht hier das
        ! Ersatzbild; wer eine Karte zur Laufzeit binden will, darf das nicht als Erfolg nehmen.
        type(source_list) :: origin, observed
        character(:), allocatable :: partner
        logical :: linear=.false., second_linear=.false., model_source=.false.
        integer :: kind=0, layer_count=0
        integer(int64) :: layer_source_bytes=0
        logical :: round_target=.false.
        character(len=:), allocatable :: source_path
        logical :: ui_file = .false., retired = .false.
        ! Karte eines Decals: ihr Schlüssel steht in index_by_decal.
        logical :: of_decal = .false.
        integer :: extent(2) = 0
        logical :: usable = .true.
    end type texture_key

    abstract interface
        subroutine external_image_slots(slots)
            integer, pointer, intent(out) :: slots(:)
        end subroutine
        ! Decals folgen F6: hängt jeden Halter des Decal-Platzes old (Bildplätze, Programmkarten, Flecken) auf den Platz new
        ! mit der Textur texture um. Ändert nur die Halter, nie den Vorrat: Der Aufrufer ist der Vorrat selbst.
        subroutine decal_slot_follow(old, new, texture)
            import :: c_ptr
            integer, intent(in) :: old, new
            type(c_ptr), intent(in) :: texture
        end subroutine
    end interface

    type :: texture_cache
        private
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: fallback = c_null_ptr
        ! Ersatz für einen Würfel, dessen Bild fehlt oder nicht sechs Flächen hat (Schachbrett je Fläche); erst beim
        ! ersten Würfel angelegt. Dasselbe für das Paar zweier Würfel (zwölf Flächen).
        type(c_ptr) :: fallback_cube = c_null_ptr
        type(c_ptr) :: fallback_cube_pair = c_null_ptr
        ! Ersatz für ein Schichtbild (eine Schicht Schachbrett; jede gelesene Schicht zeigt sie).
        type(c_ptr) :: fallback_layers = c_null_ptr
        type(c_ptr) :: white_texture = c_null_ptr
        type(c_ptr) :: flat_normal_texture = c_null_ptr
        ! Dateien, eingebettete und abgeleitete Karten nach Name; Karten der Textursätze (from_pixels mit of_set) und der
        ! Decals (get und get_layers mit decal) in eigenen Tabellen: Kein Name erreicht sie, und sie nie einen Dateiplatz.
        type(string_map) :: index_by_path, index_by_set, index_by_decal
        type(c_ptr), allocatable :: loaded(:)
        logical, allocatable :: translucent(:)
        ! Mittlere Farbe jeder Textur (linear), für grobe Rechnungen wie das indirekte Licht.
        real(c_float), allocatable :: mean(:, :)
        ! Je Textur: ihr Schlüssel (nicht belegt: der Platz ist frei), ihre Bytes auf der Grafikkarte, ob jemand
        ! anderes als ein Modell sie verlangt hat (dann wird sie nie freigegeben), und ob sie beim laufenden
        ! Durchzählen ein Modell braucht.
        type(texture_key), allocatable :: keys(:)
        integer(int64), allocatable :: bytes(:)
        logical, allocatable :: foreign(:), used(:)
        integer, allocatable :: free(:)
        integer :: free_count = 0
        ! Prüfweg ohne Gerät (init mit tokens): Jeder Platz und die festen Texturen bekommen einen eigenen, nie
        ! wiederholten Zeiger statt c_null_ptr, damit Modultests Bindungen unterscheiden können. Nie an SDL übergeben.
        logical :: tokens = .false.
        integer(c_intptr_t) :: next_token = 0
        ! Gesetzt, solange ein Modell gebaut wird: Was dabei verlangt wird, gehört Modellen.
        procedure(external_image_slots), pointer, nopass, public :: entity_images => null()
        ! Gesetzt, sobald jemand Decal-Plätze hält (api_textures); ohne ihn gibt refresh_images keinen Decal-Platz frei.
        procedure(decal_slot_follow), pointer, nopass, public :: decal_follow => null()
        logical, public :: for_models = .false.
        ! Nummer der zuletzt gelieferten Textur (0: das Ersatzbild ohne eigenen Platz).
        integer, public :: last = 0
        logical :: collect_images = .false.
        integer :: loaded_count = 0
        integer :: requests = 0
        integer :: cache_hits = 0
        integer :: fallbacks = 0
    contains
        procedure :: init
        procedure :: get
        procedure :: finish_images, refresh_images, image_due, images_touched, image_origin, remember_image
        procedure :: source_changed
        procedure :: get_cube
        procedure :: get_cube_pair
        procedure :: get_layers
        procedure :: release_decal
        procedure :: get_embedded
        procedure :: cached
        procedure :: set_generated_mean
        procedure :: erase_generated
        procedure :: from_pixels
        procedure, private :: remember
        procedure :: mean_color
        procedure :: placeholder
        procedure, private :: shared
        procedure :: has_device
        procedure :: white
        procedure :: flat_normal
        procedure :: report
        procedure :: destroy
        procedure :: adopt
        procedure :: storage_bytes
        procedure :: mean_of
        procedure :: usable_of
        procedure :: live_of
        procedure :: live_count
        procedure, private :: token
        procedure :: holds
        procedure :: decal_holds
        procedure :: begin_marking
        procedure :: mark
        procedure :: release_unmarked
        procedure, private :: note
    end type texture_cache

contains

    integer function drawing_texture_slot(self, id) result(slot)
        class(drawing_textures), intent(in) :: self
        integer, intent(in) :: id
        slot = 0
        if (id < 1) return
        slot = modulo(id-1, UI_TEXTURE_SLOTS)+1
        if (self%slots(slot)%width == 0 .or. self%slots(slot)%generation /= (id-1)/UI_TEXTURE_SLOTS) slot = 0
    end function

    function get_drawing_texture(self, id) result(texture)
        class(drawing_textures), intent(in) :: self
        integer, intent(in) :: id
        type(c_ptr) :: texture
        integer :: slot
        texture = c_null_ptr
        slot = self%resolve(id)
        if (slot > 0) texture = self%slots(slot)%gpu
    end function

    ! id=0 legt an. Sonst müssen Besitz und Maße stimmen. Auch beim Ersetzen werden alle
    ! Mipstufen im selben Befehlsstapel nach der neuen Grundstufe erzeugt.
    integer function write_drawing_texture(self, id, pixels) result(handle)
        class(drawing_textures), intent(inout) :: self
        integer, intent(in) :: id
        integer(c_int8_t), intent(in) :: pixels(:,:,:)
        integer :: slot, width, height, levels

        handle = -1
        width = size(pixels,2)
        height = size(pixels,3)
        if (size(pixels,1) /= 4 .or. min(width,height)<1 .or. max(width,height)>128) return
        if (id /= 0) then
            slot = self%resolve(id)
            if (slot == 0) return
            associate (entry => self%slots(slot))
                if (width /= entry%width .or. height /= entry%height) return
                if (c_associated(self%device)) then
                    levels = bit_size(0)-leadz(max(width,height))
                    if (.not. upload_texture(self%device, entry%gpu, pixels, width, height, levels, 0)) return
                end if
            end associate
            handle = id
            return
        end if
        do slot=1,UI_TEXTURE_SLOTS
            associate (entry => self%slots(slot))
                if (entry%width /= 0 .or. entry%generation >= huge(0)/UI_TEXTURE_SLOTS) cycle
                entry%gpu = create_texture(self%device, pixels, .false., counted=.false.)
                if (c_associated(self%device) .and. .not. c_associated(entry%gpu)) return
                entry%width = width
                entry%height = height
                resident_texture_bytes = resident_texture_bytes + int(size(pixels),int64)*4/3
                resident_textures = resident_textures + 1
                handle = entry%generation*UI_TEXTURE_SLOTS + slot
                return
            end associate
        end do
    end function

    logical function release_drawing_texture(self, id) result(ok)
        class(drawing_textures), intent(inout) :: self
        integer, intent(in) :: id
        integer :: slot
        slot = self%resolve(id)
        ok = slot > 0
        if (.not. ok) return
        associate (entry => self%slots(slot))
            if (c_associated(entry%gpu)) call sdl_release_gpu_texture(self%device,entry%gpu)
            resident_textures = resident_textures - 1
            resident_texture_bytes = resident_texture_bytes - int(entry%width,int64)*entry%height*4*4/3
            entry%gpu = c_null_ptr
            entry%width = 0
            entry%generation = entry%generation+1
        end associate
    end function

    subroutine clear_drawing_textures(self)
        class(drawing_textures), intent(inout) :: self
        integer :: slot
        do slot=1,UI_TEXTURE_SLOTS
            if (self%slots(slot)%width > 0) then
                if (self%release(self%slots(slot)%generation*UI_TEXTURE_SLOTS+slot)) continue
            end if
        end do
    end subroutine

    ! Bereits gezählte Residenz einschließlich gelieferter Mips; auch ohne Gerät gültig.
    pure function storage_bytes(self,index) result(bytes)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: index
        integer(int64) :: bytes
        bytes=0
        if(index<1.or.index>self%loaded_count) return
        bytes=self%bytes(index)
    end function

    function init(self, device, tokens) result(ok)
        class(texture_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical, intent(in), optional :: tokens
        logical :: ok

        ! Vorzeichenbehaftete Bytes: -1 entspricht 255.
        integer(c_int8_t), parameter :: LIGHT = -1_c_int8_t, DARK = 96_c_int8_t
        ! Das Byte 128; als vorzeichenbehaftete Zahl ist das -128.
        integer(c_int8_t), parameter :: HALF = int(-128, c_int8_t)
        integer(c_int8_t) :: pixels(CHANNELS, FALLBACK_SIZE, FALLBACK_SIZE)
        logical :: is_light(FALLBACK_SIZE, FALLBACK_SIZE)
        integer :: column, row

        self%device = device
        allocate (self%loaded(16), self%translucent(16), self%mean(3, 16))
        allocate (self%keys(16), self%bytes(16), self%foreign(16), self%used(16), self%free(16))
        self%bytes = 0
        self%foreign = .false.
        self%used = .false.
        self%mean = 1.0_c_float

        is_light = reshape([((mod((column - 1) / FALLBACK_CELL + (row - 1) / FALLBACK_CELL, 2) == 0, &
                             column = 1, FALLBACK_SIZE), row = 1, FALLBACK_SIZE)], shape(is_light))
        pixels(1:3, :, :) = spread(merge(LIGHT, DARK, is_light), 1, 3)
        pixels(4, :, :) = LIGHT
        self%fallback = create_texture(device, pixels, linear=.false.)
        self%white_texture = create_texture(device, reshape(spread(LIGHT, 1, CHANNELS), [CHANNELS, 1, 1]), linear=.true.)
        ! Normale genau senkrecht zur Fläche: (0.5, 0.5, 1) als Bytes 128, 128, 255.
        self%flat_normal_texture = create_texture(device, reshape([HALF, HALF, LIGHT, LIGHT], &
                                                                  [CHANNELS, 1, 1]), linear=.true.)
        ok = c_associated(self%fallback) .and. c_associated(self%white_texture) .and. c_associated(self%flat_normal_texture)
        if (.not. c_associated(device)) ok = .true.
        if (present(tokens)) self%tokens = tokens .and. .not. c_associated(device)
        if (self%tokens) then
            self%fallback = self%token()
            self%white_texture = self%token()
            self%flat_normal_texture = self%token()
        end if
    end function init

    ! Nächster Prüfzeiger (nur mit tokens ohne Gerät).
    function token(self) result(texture)
        class(texture_cache), intent(inout) :: self
        type(c_ptr) :: texture

        self%next_token = self%next_token + 1
        texture = transfer(int(z'7F000000', c_intptr_t) + 16_c_intptr_t * self%next_token, texture)
    end function token

    ! Liefert die Textur zur Bilddatei path; bei Fehlern das Ersatzbild. has_alpha sagt, ob das Bild
    ! Pixel enthält, die nicht voll deckend sind. Mit linear werden die Werte des Bildes unverändert als Zahlen
    ! gelesen (für Normalen, Rauheit und Ähnliches); ohne die Angabe gilt das Bild als Farbe im sRGB-Raum.
    function get(self, path, has_alpha, linear, decal, extent, ui_file) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(out), optional :: has_alpha
        logical, intent(in), optional :: linear
        logical, intent(in), optional :: decal, ui_file
        integer, intent(out), optional :: extent(2)
        type(c_ptr) :: texture

        type(decoded_image) :: image
        integer :: index
        integer(int64) :: before
        character(len=:), allocatable :: key
        logical :: as_numbers, of_decal, found, flat
        type(c_ptr) :: flat_upload

        call begin_images()
        as_numbers = .false.
        if (present(linear)) as_numbers = linear
        of_decal = .false.
        if (present(decal)) of_decal = decal
        ! Eigene Karte: Modelle/HUD dürfen dieselbe Datei unabhängig weiter benutzen.
        key = image_key(path, as_numbers)
        if (of_decal) key = 'decal-file:' // key
        self%requests = self%requests + 1
        if (of_decal) then
            found = self%index_by_decal%find(key, index)
        else
            found = self%index_by_path%find(key, index)
        end if
        if (found) then
            self%cache_hits = self%cache_hits + 1
            ! Ein Bild, das der Hintergrund dafür noch entpackt hat, wird nicht mehr gebraucht.
            if (prefetch_take_image(image_key(path, as_numbers), image)) call image%release()
        else
            ! Hat das Laden im Hintergrund das Bild schon entpackt, bleibt hier nur das Hochladen.
            call load_source(path, as_numbers, image,self%for_models)
            before = resident_texture_bytes
            ! Ersatzbild mit Quelle für eine Würfel-FMIP; wird die Datei wieder flach, folgt sie beim nächsten F6.
            ! Erst hochladen, dann merken: flat darf nicht in derselben Anweisung entstehen und gelesen werden.
            flat_upload = flat_texture(self%device, path, image, as_numbers, flat)
            index = self%remember(key, flat_upload, flat, image%translucent, &
                                  image%mean, of_decal=of_decal)
            self%keys(index)%kind=IMAGE_FLAT
            self%keys(index)%linear=as_numbers
            self%keys(index)%source_path=path
            self%keys(index)%origin=image%origin
            self%bytes(index) = resident_texture_bytes - before
            self%keys(index)%extent = [image%width, image%height]
            call image%release()
        end if
        if (.not.allocated(self%keys(index)%source_path)) self%keys(index)%source_path = path
        if (present(ui_file)) then
            self%keys(index)%ui_file = ui_file .or. self%keys(index)%ui_file
            self%last = index
        else
            call self%note(index)
        end if
        if(self%for_models) self%keys(index)%model_source=.true.
        texture = self%loaded(index)
        if (present(has_alpha)) has_alpha = self%translucent(index)
        if (present(extent)) extent = self%keys(index)%extent
        call end_images()
    end function get

    ! Die alte Generation kann noch in Modellen stehen. Erst deren reguläre
    ! Markierung gibt sie frei; der nächste Aufbau findet nur den neuen Eintrag.
    subroutine load_source(path, linear, image, model_file)
        character(*), intent(in) :: path
        logical, intent(in) :: linear
        type(decoded_image), intent(out) :: image
        logical, intent(in) :: model_file
        integer :: i
        logical :: received
        if(observing_images().and.(model_file.or..not.is_watched(path))) then
            received=prefetch_take_image(image_key(path,linear),image)
            if(received.and.allocated(image%origin%files)) then
                do i=1,size(image%origin%files)
                    if(compared_source(image%origin%files(i),keep_missing=.not.image_round)) exit
                end do
                if(i>size(image%origin%files)) return
            end if
            if(received) call image%release()
            image=decode_file(path,snapshot_image)
        else if (is_watched(path)) then
            image = decode_file(path, observed_image)
        else if (.not.prefetch_take_image(image_key(path,linear),image)) then
            image = decode_file(path)
        end if
    end subroutine

    subroutine source_changed(self, path, old_ui, new_ui, texture, retired,channel)
        logical, optional, intent(in) :: channel
        class(texture_cache), intent(inout) :: self
        character(*), intent(in) :: path
        integer, intent(out) :: old_ui, new_ui
        type(c_ptr), intent(out) :: texture
        logical, intent(out) :: retired
        integer :: i
        logical :: removed
        retired = .false.
        old_ui = 0
        new_ui = 0
        texture = c_null_ptr
        if(present(channel)) then
            if(channel.and.observing_images()) then
                do i=1,self%loaded_count
                    if(.not.self%keys(i)%ui_file.or.self%keys(i)%retired) cycle
                    if(self%keys(i)%source_path==path) old_ui=i
                end do
                call begin_images()
                call self%refresh_images(path)
                call end_images()
                if(old_ui/=0) then
                    if(self%keys(old_ui)%retired) then
                        self%keys(old_ui)%ui_file=.false.
                        texture=self%get(path,ui_file=.true.)
                        new_ui=self%last
                    else
                        old_ui=0
                    end if
                end if
                retired=.true.
                return
            end if
        end if
        call prefetch_forget_image(image_key(path,.false.))
        call prefetch_forget_image(image_key(path,.true.))
        do i=1,self%loaded_count
            associate (entry => self%keys(i))
                if (.not.allocated(entry%text) .or. .not.allocated(entry%source_path) .or. entry%retired) cycle
                if (.not.contains_source(entry%source_path,path)) cycle
                call prefetch_forget_image(image_key(entry%source_path,.false.))
                call prefetch_forget_image(image_key(entry%source_path,.true.))
                if (entry%of_decal) then
                    removed = self%index_by_decal%remove(entry%text)
                else
                    removed = self%index_by_path%remove(entry%text)
                end if
                entry%retired = .true.
                retired = .true.
                if (entry%ui_file) old_ui = i
                entry%ui_file = .false.
            end associate
        end do
        if (old_ui /= 0) then
            texture = self%get(path,ui_file=.true.)
            new_ui = self%last
        end if
    end subroutine

    ! Ein Byte je ursprünglichem Palettenindex. Derselbe Pfad kann auch als gewöhnliche Farbtextur im Vorrat liegen.
    function image_origin(self,slot) result(origin)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: slot
        type(source_list) :: origin
        if(self%live_of(slot)) origin=self%keys(slot)%origin
    end function

    logical function images_touched(self) result(changed)
        class(texture_cache), intent(inout) :: self
        integer :: i,k
        changed=.false.
        do i=1,self%loaded_count
            associate(entry=>self%keys(i))
                if(.not.allocated(entry%text)) cycle
                ! Ein ausgemusterter Decal-Platz (Kanalweg) lebt bei seinen Haltern; beobachtet ab dem Stand des Kanal-PNG.
                if(entry%retired.and..not.entry%of_decal) cycle
                if(.not.entry%model_source.and..not.entry%of_decal) cycle
                if(.not.allocated(entry%origin%files)) cycle
                if(.not.allocated(entry%observed%files)) entry%observed=entry%origin
                do k=1,size(entry%observed%files)
                    associate(file=>entry%observed%files(k))
                        if(watch_source(file)) changed=.true.
                    end associate
                end do
            end associate
        end do
    end function

    ! Der Schlüssel bezeichnet eine Ladeart. Erst ein vollständig brauchbarer Kandidat
    ! löst seine alte Fassung ab. Fehlgeschlagene Versuche verlieren ihren Rundenhalter.
    ! Decals folgen F6 (ohne channel_path, nur mit gesetztem decal_follow): Ein Decal-Platz vergleicht wie ein Modellplatz;
    ! ein brauchbarer Kandidat übernimmt alle Halter, der alte Platz wird frei; abgelehnt bleibt der alte, der Kandidat
    ! fällt. Ein zweiter Durchgang holt ausgemusterte Decal-Plätze (nach material-png-state) auf die geltende Fassung
    ! ihres Schlüssels: Lebend heißt belegt, denn ein Decal-Platz wird mit seinem letzten Halter frei (release_decal).
    ! Mit channel_path (material-png-state): Der Kandidat fällt, die alte Fassung bleibt bei ihren Decals.
    ! Die Meldung über eine unbrauchbare Fassung kommt einmal je Pfad und Aufruf, nicht je Platz.
    subroutine refresh_images(self,channel_path)
        character(*), optional, intent(in) :: channel_path
        class(texture_cache), intent(inout) :: self
        type(texture_key) :: old
        type(image_bytes), pointer :: target
        type(c_ptr) :: texture
        integer :: i,k,limit,next
        integer(int64) :: foreign_bytes,budget
        character(:), allocatable :: told
        logical :: changed,previous,removed,follows,created
        if(.not.observing_images()) return
        told=''
        follows=.not.present(channel_path).and.associated(self%decal_follow)
        limit=self%loaded_count
        previous=self%for_models
        self%for_models=.true.
        budget=256_int64*1024*1024
        foreign_bytes=0
        do i=1,limit
            if(self%foreign(i).and.self%keys(i)%retired.and..not.self%keys(i)%of_decal) foreign_bytes=foreign_bytes+self%bytes(i)
        end do
        do i=1,limit
            if(.not.allocated(self%keys(i)%text)) cycle
            if(self%keys(i)%of_decal.and.(self%keys(i)%retired.or..not.(follows.or.present(channel_path)))) cycle
            if(self%keys(i)%retired) then
                if(.not.self%foreign(i)) self%collect_images=.true.
                if(.not.self%keys(i)%model_source) cycle
                if(self%index_by_path%find(self%keys(i)%text,next)) cycle
                ! Nur ein alter Halter lebt noch, etwa nach einem gescheiterten Modellbau.
                call self%index_by_path%set(self%keys(i)%text,i)
                self%keys(i)%retired=.false.
                if(self%foreign(i)) foreign_bytes=foreign_bytes-self%bytes(i)
            end if
            if(present(channel_path)) then
                if(.not.allocated(self%keys(i)%origin%files)) cycle
                do k=1,size(self%keys(i)%origin%files)
                    if(self%keys(i)%origin%files(k)%path==channel_path) exit
                end do
                if(k>size(self%keys(i)%origin%files)) cycle
            else if(.not.self%keys(i)%model_source.and..not.self%keys(i)%of_decal) then
                cycle
            end if
            if(.not.allocated(self%keys(i)%origin%files)) cycle
            changed=.false.
            do k=1,size(self%keys(i)%origin%files)
                associate(file=>self%keys(i)%origin%files(k))
                    target=>snapshot(file%path,file)
                    if(target%source%content%hash/=file%content%hash.or.target%source%content%length/=file%content%length) then
                        changed=.true.
                    else
                        file%stamp=target%source%stamp
                    end if
                end associate
            end do
            if(.not.changed) cycle
            old=self%keys(i)
            if(self%foreign(i).and..not.old%of_decal.and.foreign_bytes+self%bytes(i)>budget) then
                print '(3a,i0,a)', 'Bild ',old%source_path,': Speichergrenze für fremde Texturen (',budget,' Bytes) erreicht.'
                cycle
            end if
            if(old%of_decal) then
                removed=self%index_by_decal%remove(old%text)
            else
                removed=self%index_by_path%remove(old%text)
            end if
            call load_kind()
            if(self%usable_of(next)) then
                self%keys(i)%retired=.true.
                self%keys(next)%round_target=image_round
                if(self%foreign(i).and..not.old%of_decal) foreign_bytes=foreign_bytes+self%bytes(i)
            else
                call tell(old%source_path)
                if(.not.old%of_decal) then
                    self%keys(next)%retired=.true.
                    call self%index_by_path%set(old%text,i)
                end if
            end if
            if(old%of_decal) then
                if(follows.and.self%keys(i)%retired) then
                    ! Alle Halter nehmen die neue Fassung; die alte ist ausgemustert (die Tabelle nennt next) und fällt.
                    call self%decal_follow(i,next,self%loaded(next))
                    call self%release_decal(i)
                else
                    ! Abgelehnt oder Kanalweg: Ein Decal erhält seine Halte-ID erst beim ausdrücklichen Binden. Ausgemustert
                    ! beobachtet der Wächter ab dem Stand, den das Kanal-PNG gelesen hat: erst eine spätere Änderung lädt.
                    if(self%keys(i)%retired) self%keys(i)%observed=self%keys(next)%origin
                    call self%release_decal(next)
                    if(.not.self%keys(i)%retired) call self%index_by_decal%set(old%text,i)
                end if
            end if
        end do
        ! Zweiter Durchgang: ausgemusterte Decal-Plätze (Kanalweg) auf die geltende Fassung ihres Schlüssels.
        if(follows) then
            do i=1,limit
                if(.not.allocated(self%keys(i)%text)) cycle
                if(.not.self%keys(i)%of_decal.or..not.self%keys(i)%retired) cycle
                old=self%keys(i)
                if(old%kind/=IMAGE_FLAT.and.old%kind/=IMAGE_LAYERS) cycle
                created=.not.self%index_by_decal%find(old%text,next)
                call load_kind()
                if(self%usable_of(next)) then
                    call self%decal_follow(i,next,self%loaded(next))
                    call self%release_decal(i)
                else if(created) then
                    ! Unbrauchbar: Der alte Platz bleibt bei seinen Haltern, jedes F6 versucht es wieder.
                    call tell(old%source_path)
                    call self%release_decal(next)
                end if
            end do
        end if
        self%for_models=previous
    contains
        ! Lädt den Schlüssel von old mit dem Lader seiner Ladeart neu; next: der Platz des Kandidaten.
        subroutine load_kind()
            select case(old%kind)
            case(IMAGE_FLAT)
                texture=self%get(old%source_path,linear=old%linear,decal=old%of_decal)
            case(IMAGE_LAYERS)
                texture=self%get_layers(old%source_path,old%linear,decal=old%of_decal)
            case(IMAGE_CUBE)
                texture=self%get_cube(old%source_path,old%linear)
            case(IMAGE_PAIR)
                texture=self%get_cube_pair(old%source_path,old%partner,old%linear,old%second_linear)
            end select
            next=self%last
            self%collect_images=.true.
        end subroutine
        subroutine tell(path)
            character(*), intent(in) :: path
            if(index(told,char(0)//path//char(0))>0) return
            told=told//char(0)//path//char(0)
            print '(3a)', 'Bild ',path,': neue Fassung nicht brauchbar, bisheriger Stand gilt.'
        end subroutine
    end subroutine

    subroutine finish_images(self,collect)
        class(texture_cache), intent(inout) :: self
        logical, intent(inout) :: collect
        if(.not.self%collect_images) return
        collect=.true.
        self%collect_images=.false.
        if(allocated(self%keys)) self%keys(:self%loaded_count)%round_target=.false.
    end subroutine

    subroutine remember_image(self,slot,channel,uses)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: slot,channel
        type(built_image), allocatable, intent(inout) :: uses(:)
        type(built_image) :: built
        if (.not.self%live_of(slot)) return
        associate(entry=>self%keys(slot))
            if (.not.allocated(entry%origin%files)) return
            built%channel=channel
            built%kind=entry%kind
            built%key=entry%text
            built%origin=entry%origin
        end associate
        if (.not.allocated(uses)) allocate(uses(0))
        uses=[uses,built]
    end subroutine

    logical function image_due(self,built) result(changed)
        class(texture_cache), intent(in) :: self
        type(built_image), intent(in) :: built
        integer :: current,k
        changed=.false.
        if (.not.self%index_by_path%find(built%key,current)) return
        associate(new=>self%keys(current))
            if (.not.allocated(new%origin%files)) return
            changed=built%kind/=new%kind.or.size(built%origin%files)/=size(new%origin%files)
            if (changed) return
            do k=1,size(built%origin%files)
                associate(old=>built%origin%files(k),target=>new%origin%files(k))
                    changed=old%path/=target%path.or.old%content%hash/=target%content%hash.or. &
                            old%content%length/=target%content%length
                end associate
                if (changed) return
            end do
        end associate
    end function

    ! Würfeltextur zur Bilddatei path (sechs gleich große Flächen untereinander, Höhe gleich sechsmal die Breite,
    ! Folge +X −X +Y −Y +Z −Z), mit Mipmaps je Fläche; linear wie bei get. Eigener Schlüssel neben derselben Datei als
    ! 2D-Textur. Hat das Bild nicht diese Form oder fehlt es, gibt es einmal eine Meldung und den Ersatzwürfel.
    function get_cube(self, path, linear, usable) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: linear
        ! false, wenn die Datei fehlt oder keine Würfelform hat (dann zeigt der Platz das Ersatzbild).
        logical, intent(out), optional :: usable
        type(c_ptr) :: texture

        type(decoded_image) :: image
        integer :: index
        integer(int64) :: before
        character(len=:), allocatable :: key
        logical :: as_numbers, fits

        call begin_images()
        as_numbers = .false.
        if (present(linear)) as_numbers = linear
        if (.not. c_associated(self%fallback_cube) .and. c_associated(self%device)) call make_fallback_cube()
        key = 'cube:' // image_key(path, as_numbers)
        self%requests = self%requests + 1
        if (self%index_by_path%find(key, index)) then
            self%cache_hits = self%cache_hits + 1
        else
            call load_source(path,as_numbers,image,self%for_models)
            before = resident_texture_bytes
            fits = image%valid()
            texture = c_null_ptr
            if (fits) then
                if (image%mips%valid) then
                    if (image%mips%cube) then
                        ! Würfel als FMIP mit sechs Flächen je Ebene und gelieferten Mipketten.
                        texture = create_mip_texture(self%device, image, as_numbers)
                    else
                        fits = .false.
                        print '(3a)', 'Würfel nicht ladbar: ', path, ' ist eine zweidimensionale Mipkette (FMIP), ' // &
                            'verlangt sind sechs gleich große Flächen je Ebene; Ersatzwürfel.'
                    end if
                else if (image%height == 6 * image%width) then
                    texture = create_cube_texture(self%device, reshape(image%rows(:CHANNELS * image%width, :), &
                                                          [CHANNELS, image%width, image%height]), as_numbers)
                else
                    fits = .false.
                    print '(3a, i0, a, i0, a)', 'Würfel nicht ladbar: ', path, ' ist ', image%width, ' × ', image%height, &
                        ' Bildpunkte, verlangt sind sechs gleich große Flächen untereinander (Höhe sechsmal die Breite); ' // &
                        'Ersatzwürfel.'
                end if
            end if
            index = self%remember(key, texture, fits, .false., image%mean, cube=.true.)
            self%keys(index)%kind=IMAGE_CUBE
            self%keys(index)%linear=as_numbers
            self%keys(index)%source_path=path
            self%keys(index)%origin=image%origin
            self%bytes(index) = resident_texture_bytes - before
            call image%release()
        end if
        call self%note(index)
        if(self%for_models) self%keys(index)%model_source=.true.
        texture = self%loaded(index)
        if (present(usable)) usable = self%keys(index)%usable
        call end_images()
    contains
        ! Schachbrett wie das Ersatzbild auf allen sechs Flächen (nicht in den Zahlen der Texturen des Caches).
        subroutine make_fallback_cube()
            integer(c_int8_t) :: pixels(CHANNELS, FALLBACK_SIZE, 6 * FALLBACK_SIZE)
            integer :: column, row
            do row = 1, 6 * FALLBACK_SIZE
                do column = 1, FALLBACK_SIZE
                    pixels(1:3, column, row) = merge(-1_c_int8_t, 96_c_int8_t, &
                        mod((column - 1) / FALLBACK_CELL + mod(row - 1, FALLBACK_SIZE) / FALLBACK_CELL, 2) == 0)
                    pixels(4, column, row) = -1_c_int8_t
                end do
            end do
            self%fallback_cube = create_cube_texture(self%device, pixels, .false., counted=.false.)
        end subroutine make_fallback_cube
    end function get_cube

    ! Die zwei Würfelplätze eines Teils als ein Cube-Array. path_a darf leer sein (nur Platz 4 gelesen);
    ! dann füllt derselbe Würfel auch die Schichten 0..5, die kein Programm liest. Beide Formen müssen zusammenpassen:
    ! zwei Bilder mit sechs Flächen untereinander (Mips erzeugt die Karte) oder zwei FMIP-Würfel mit gleichen Maßen,
    ! Ebenen und Texelformat (gelieferte Mips). linear_a/linear_b sind der Farbraum der jeweiligen Regel (bei FMIP
    ! bestimmt ihn die Datei). Eigener Schlüssel; Ersatz ist ein Schachbrettpaar.
    function get_cube_pair(self, path_a, path_b, linear_a, linear_b, usable) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: path_a, path_b
        logical, intent(in), optional :: linear_a, linear_b
        ! false, wenn eine Datei fehlt, keine Würfelform hat oder die beiden nicht zusammenpassen.
        logical, intent(out), optional :: usable
        type(c_ptr) :: texture

        type(decoded_image) :: image_a, image_b
        integer :: index
        integer(int64) :: before
        character(len=:), allocatable :: key
        logical :: as_numbers_a, as_numbers_b, fits, mips_a, mips_b, duplicate
        type(load_scope) :: decode_watch

        call begin_images()
        as_numbers_a = .false.; as_numbers_b = .false.
        if (present(linear_a)) as_numbers_a = linear_a
        if (present(linear_b)) as_numbers_b = linear_b
        duplicate = len(path_a) == 0
        if (duplicate) then
            as_numbers_a = as_numbers_b
            key = 'cube-pair:|' // image_key(path_b, as_numbers_b)
        else
            key = 'cube-pair:' // image_key(path_a, as_numbers_a) // '|' // image_key(path_b, as_numbers_b)
        end if
        if (.not. c_associated(self%fallback_cube_pair) .and. c_associated(self%device)) call make_fallback_cube_pair()
        self%requests = self%requests + 1
        if (self%index_by_path%find(key, index)) then
            self%cache_hits = self%cache_hits + 1
        else
            call load_enter(decode_watch, LOAD_TIME_DECODE)
            if (duplicate) then
                image_a = decode_cube_source(path_b, as_numbers_b)
                image_b = image_a
            else
                image_a = decode_cube_source(path_a, as_numbers_a)
                image_b = decode_cube_source(path_b, as_numbers_b)
            end if
            before = resident_texture_bytes
            fits = image_a%valid() .and. image_b%valid()
            texture = c_null_ptr
            if (fits) then
                mips_a = image_a%mips%valid; mips_b = image_b%mips%valid
                if (mips_a .neqv. mips_b) then
                    fits = .false.
                    print '(3a)', 'Würfelpaar nicht ladbar: ', trim(path_a), &
                        ' und die zweite Karte sind nicht beide gelieferte Mipketten oder beide Bilder; Ersatzwürfel.'
                else if (mips_a) then
                    if (.not. image_a%mips%cube .or. .not. image_b%mips%cube) then
                        fits = .false.
                        print '(3a)', 'Würfelpaar nicht ladbar: ', trim(path_a), &
                            ' und die zweite Karte sind keine zweidimensionalen FMIP-Würfel; Ersatzwürfel.'
                    else if (image_a%mips%format /= image_b%mips%format .or. &
                             image_a%mips%levels /= image_b%mips%levels .or. &
                             image_a%mips%width /= image_b%mips%width .or. &
                             image_a%mips%height /= image_b%mips%height) then
                        fits = .false.
                        print '(3a)', 'Würfelpaar nicht ladbar: ', trim(path_a), &
                            ' und die zweite Karte haben verschiedene Maße, Ebenen oder Texelformate; Ersatzwürfel.'
                    else
                        texture = create_mip_cube_pair_texture(self%device, image_a, image_b, as_numbers_a)
                    end if
                else if (as_numbers_a .neqv. as_numbers_b) then
                    fits = .false.
                    print '(3a)', 'Würfelpaar nicht ladbar: ', trim(path_a), &
                        ' und die zweite Karte haben verschiedene Farbräume; Ersatzwürfel.'
                else if (image_a%width /= image_b%width .or. image_a%height /= 6 * image_a%width .or. &
                         image_b%height /= 6 * image_b%width) then
                    fits = .false.
                    print '(3a)', 'Würfelpaar nicht ladbar: ', trim(path_a), &
                        ' und die zweite Karte sind nicht beide sechs gleich große Flächen gleicher Seitenlänge; ' // &
                        'Ersatzwürfel.'
                else
                    texture = create_cube_pair_texture(self%device, &
                        reshape(image_a%rows(:CHANNELS * image_a%width, :), [CHANNELS, image_a%width, image_a%height]), &
                        reshape(image_b%rows(:CHANNELS * image_b%width, :), [CHANNELS, image_b%width, image_b%height]), &
                        as_numbers_a)
                end if
            end if
            index = self%remember(key, texture, fits, .false., image_a%mean, cube_pair=.true.)
            self%keys(index)%kind=IMAGE_PAIR
            self%keys(index)%linear=as_numbers_a
            self%keys(index)%source_path=path_a
            self%keys(index)%origin=image_a%origin
            self%keys(index)%partner=path_b
            self%keys(index)%second_linear=as_numbers_b
            if (.not.duplicate.and.allocated(image_b%origin%files)) then
                if(.not.allocated(self%keys(index)%origin%files)) allocate(self%keys(index)%origin%files(0))
                self%keys(index)%origin%files=[self%keys(index)%origin%files,image_b%origin%files]
            end if
            self%bytes(index) = resident_texture_bytes - before
            call image_a%release()
            if (.not. duplicate) call image_b%release()
        end if
        call self%note(index)
        if(self%for_models) self%keys(index)%model_source=.true.
        texture = self%loaded(index)
        if (present(usable)) usable = self%keys(index)%usable
        call end_images()
    contains
        function decode_cube_source(path, as_numbers) result(image)
            character(len=*), intent(in) :: path
            logical, intent(in) :: as_numbers
            type(decoded_image) :: image
            call load_source(path,as_numbers,image,self%for_models)
        end function decode_cube_source
        subroutine make_fallback_cube_pair()
            integer(c_int8_t) :: pixels(CHANNELS, FALLBACK_SIZE, 6 * FALLBACK_SIZE)
            integer :: column, row
            do row = 1, 6 * FALLBACK_SIZE
                do column = 1, FALLBACK_SIZE
                    pixels(1:3, column, row) = merge(-1_c_int8_t, 96_c_int8_t, &
                        mod((column - 1) / FALLBACK_CELL + mod(row - 1, FALLBACK_SIZE) / FALLBACK_CELL, 2) == 0)
                    pixels(4, column, row) = -1_c_int8_t
                end do
            end do
            self%fallback_cube_pair = create_cube_pair_texture(self%device, pixels, pixels, .false., counted=.false.)
        end subroutine make_fallback_cube_pair
    end function get_cube_pair

    ! Programmkarte 1 oder 2 als Schichtbild (2D-Array) zur Bilddatei path oder zur Liste layers:<a>|<b>|…
    ! (images.decode_layers), linear wie bei get. Eine einzelne Datei wird ein Schichtbild mit einer
    ! Schicht (auch eine FMIP-Kette); eigener Schlüssel neben derselben Datei als 2D-Textur. Fehlt ein Bild oder verletzt
    ! die Liste die Speicherregel, zeigt der Platz das Ersatzbild (eine Schicht Schachbrett).
    ! Mit decal liegt das Schichtbild in der Tabelle der Decals unter decal-array: (Programmkarten), das nur
    ! release_decal freigibt; den Platz dafür nennt last.
    function get_layers(self, path, linear, usable, decal) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: linear, decal
        logical, intent(out), optional :: usable
        type(c_ptr) :: texture

        type(decoded_image) :: image
        integer :: index
        integer(int64) :: before
        character(len=:), allocatable :: key
        logical :: as_numbers, fits, of_decal, found

        call begin_images()
        as_numbers = .false.
        if (present(linear)) as_numbers = linear
        of_decal = .false.
        if (present(decal)) of_decal = decal
        if (.not. c_associated(self%fallback_layers) .and. c_associated(self%device)) call make_fallback_layers()
        key = 'array:' // image_key(path, as_numbers)
        if (of_decal) key = DECAL_LAYERS // image_key(path, as_numbers)
        self%requests = self%requests + 1
        if (of_decal) then
            found = self%index_by_decal%find(key, index)
        else
            found = self%index_by_path%find(key, index)
        end if
        if (found) then
            self%cache_hits = self%cache_hits + 1
            ! Ein Bild, das der Hintergrund dafür noch entpackt hat, wird nicht mehr gebraucht (wie get).
            if (prefetch_take_image(image_key(path, as_numbers), image)) call image%release()
        else
            call load_source(path, as_numbers, image,self%for_models)
            before = resident_texture_bytes
            fits = image%valid()
            texture = c_null_ptr
            if (fits) then
                if (image%mips%valid) then
                    if (image%mips%cube) then
                        fits = .false.
                        print '(3a)', 'Programmkarte nicht ladbar: ', path, ' ist ein Würfel (FMIP), verlangt ist ' // &
                            'ein zweidimensionales Bild; Ersatzbild.'
                    else
                        texture = create_mip_texture(self%device, image, as_numbers, array=.true.)
                    end if
                else
                    texture = create_texture(self%device, reshape(image%rows(:CHANNELS * image%width, :), &
                        [CHANNELS, image%width, image%height]), as_numbers, layers=image%layers)
                end if
            end if
            index = self%remember(key, texture, fits, image%translucent, image%mean, layered=.true., &
                                  of_decal=of_decal)
            self%keys(index)%kind=IMAGE_LAYERS
            self%keys(index)%linear=as_numbers
            self%keys(index)%source_path=path
            self%keys(index)%origin=image%origin
            self%bytes(index) = resident_texture_bytes - before
            self%keys(index)%extent = [image%width, image%height / max(1, image%layers)]
            if (fits .and. image%layers > 1) then
                self%keys(index)%layer_count=image%layers
                self%keys(index)%layer_source_bytes=image%layer_source_pixels * CHANNELS * 4 / 3
                layered_textures = layered_textures + 1
                layered_layers = layered_layers + image%layers
                layered_bytes = layered_bytes + self%bytes(index)
                layered_source_bytes = layered_source_bytes + image%layer_source_pixels * CHANNELS * 4 / 3
            end if
            call image%release()
        end if
        call self%note(index)
        if(self%for_models) self%keys(index)%model_source=.true.
        texture = self%loaded(index)
        if (.not.allocated(self%keys(index)%source_path)) self%keys(index)%source_path = path
        if (present(usable)) usable = self%keys(index)%usable
        call end_images()
    contains
        ! Schachbrett wie das Ersatzbild als Schichtbild mit einer Schicht (nicht in den Zahlen der Texturen).
        subroutine make_fallback_layers()
            integer(c_int8_t) :: pixels(CHANNELS, FALLBACK_SIZE, FALLBACK_SIZE)
            integer :: column, row
            do row = 1, FALLBACK_SIZE
                do column = 1, FALLBACK_SIZE
                    pixels(1:3, column, row) = merge(-1_c_int8_t, 96_c_int8_t, &
                        mod((column - 1) / FALLBACK_CELL + (row - 1) / FALLBACK_CELL, 2) == 0)
                    pixels(4, column, row) = -1_c_int8_t
                end do
            end do
            self%fallback_layers = create_texture(self%device, pixels, .false., layers=1, counted=.false.)
        end subroutine make_fallback_layers
    end function get_layers

    ! Gibt die Karte eines Decals frei: den Platz slot, den last nach get oder get_layers mit decal nannte. Nach Platz, nicht
    ! nach Schlüssel: Nach einer geänderten Datei gibt es mehrere Fassungen zum selben Schlüssel, und nur die geltende steht
    ! noch in der Tabelle. Der Aufrufer prüft vorher, dass kein lebendes Decal den Platz noch nennt. Andere Plätze (freie,
    ! gewöhnliche Bilder, geliehene Modell- und HUD-Texturen) bleiben unberührt.
    subroutine release_decal(self, slot)
        class(texture_cache), intent(inout) :: self
        integer, intent(in) :: slot
        logical :: ignored

        if (slot < 1 .or. slot > self%loaded_count) return
        if (.not. allocated(self%keys(slot)%text)) return
        if (.not. self%keys(slot)%of_decal) return
        if (c_associated(self%device) .and. c_associated(self%loaded(slot)) &
            .and. .not. self%shared(self%loaded(slot))) then
            call sdl_release_gpu_texture(self%device, self%loaded(slot))
        end if
        call forget_counts(self, slot)
        ! Eine ausgemusterte Fassung steht nicht mehr in der Tabelle; unter ihrem Schlüssel steht dort die neue.
        if (.not. self%keys(slot)%retired) then
            ! Der Hintergrund führt das Bild unter dem Bildschlüssel ohne Namensraum.
            call prefetch_forget_image(self%keys(slot)%text(index(self%keys(slot)%text, ':') + 1:))
            ignored = self%index_by_decal%remove(self%keys(slot)%text)
        end if
        self%keys(slot)=texture_key()
        self%loaded(slot) = c_null_ptr
        self%bytes(slot) = 0
        self%foreign(slot) = .false.
        self%used(slot) = .false.
        self%free_count = self%free_count + 1
        self%free(self%free_count) = slot
    end subroutine release_decal

    ! Zähler eines Platzes beim Freigeben zurücknehmen: Ein Platz mit eigenem Bild zählt als
    ! Textur, einer mit dem Ersatzbild als Ersatz; nicht über bytes, das ohne Gerät für Brauchbares auch 0 sein kann.
    subroutine forget_counts(self, slot)
        class(texture_cache), intent(inout) :: self
        integer, intent(in) :: slot

        if (self%keys(slot)%layer_count>0) then
            layered_textures=layered_textures-1
            layered_layers=layered_layers-self%keys(slot)%layer_count
            layered_bytes=layered_bytes-self%bytes(slot)
            layered_source_bytes=layered_source_bytes-self%keys(slot)%layer_source_bytes
        end if
        if (self%keys(slot)%usable) then
            if (self%bytes(slot) > 0) resident_textures = resident_textures - 1
        else
            self%fallbacks = self%fallbacks - 1
        end if
        resident_texture_bytes = max(0_int64, resident_texture_bytes - self%bytes(slot))
    end subroutine forget_counts

    ! Wie get, aber für ein Bild, dessen Dateiinhalt (PNG, JPG, ...) schon im Speicher liegt, etwa eingebettet in
    ! ein Modell. name ist ein eindeutiger Name, unter dem der Cache die Textur führt. by_content (Modelle): geführt
    ! nach Name und Inhalt (embedded_name), wie der Vorladefaden das Bild entpackt; neue Bytes unter altem Namen sind
    ! dann eine andere Textur. Ohne by_content allein nach dem Namen.
    function get_embedded(self, name, bytes, has_alpha, linear, by_content) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: name
        integer(c_int8_t), intent(in), target :: bytes(:)
        logical, intent(out), optional :: has_alpha
        logical, intent(in), optional :: linear, by_content
        type(c_ptr) :: texture

        type(decoded_image) :: image
        character(len=:), allocatable :: key
        integer :: index
        integer(int64) :: before
        logical :: as_numbers, flat
        type(c_ptr) :: flat_upload

        as_numbers = .false.
        if (present(linear)) as_numbers = linear
        key = image_key(name, as_numbers)
        if (present(by_content)) then
            if (by_content) key = image_key(embedded_name(name, bytes), as_numbers)
        end if
        self%requests = self%requests + 1
        if (self%index_by_path%find(key, index)) then
            self%cache_hits = self%cache_hits + 1
            ! Ein Bild, das der Hintergrund dafür noch entpackt hat, wird nicht mehr gebraucht.
            if (prefetch_take_image(key, image)) call image%release()
        else
            if (.not. prefetch_take_image(key, image)) image = decode_bytes(name, bytes)
            before = resident_texture_bytes
            flat_upload = flat_texture(self%device, name, image, as_numbers, flat)
            index = self%remember(key, flat_upload, flat, &
                                  image%translucent, image%mean)
            self%bytes(index) = resident_texture_bytes - before
            call image%release()
        end if
        call self%note(index)
        texture = self%loaded(index)
        if (present(has_alpha)) has_alpha = self%translucent(index)
    end function get_embedded

    ! Sucht eine berechnete Karte, ohne sie neu zu rechnen oder zu laden. Treffer gehört dem aktuellen Nutzer.
    function cached(self, key, texture) result(found)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        type(c_ptr), intent(out) :: texture
        logical :: found
        integer :: index

        texture = c_null_ptr
        found = self%index_by_path%find(key, index)
        if (.not. found) return
        texture = self%loaded(index)
        call self%note(index)
    end function cached

    ! Legt Zahlen als Textur an; optional linear=false lädt sRGB-Farbe. Ohne Angabe bleibt der Zahlenweg.
    ! Derselbe key liefert die vorhandene Textur; c_null_ptr bei einem fehlgeschlagenen GPU-Upload.
    ! of_set: Karte eines Textursatzes, gesucht und eingetragen nur in der Satztabelle (frei über erase_generated).
    function from_pixels(self, key, pixels, linear, mip_bytes, of_set) result(texture)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        logical, intent(in), optional :: linear, of_set
        integer(c_int8_t), optional, intent(in), target :: mip_bytes(:)
        type(decoded_image) :: supplied
        character(len=:), allocatable :: cache_key
        logical :: as_numbers, in_sets, found
        real(c_float) :: color(3)
        type(c_ptr) :: texture

        integer :: index, before_count
        integer(int64) :: before

        cache_key = key
        in_sets = .false.
        if (present(of_set)) in_sets = of_set
        if (in_sets) then
            found = self%index_by_set%find(cache_key, index)
        else
            found = self%index_by_path%find(cache_key, index)
        end if
        if (found) then
            texture = self%loaded(index)
            call self%note(index)
            return
        end if
        as_numbers = .true.
        if (present(linear)) as_numbers = linear
        color = 1.0_c_float
        if (.not. as_numbers) color = pixel_mean(pixels)
        before = resident_texture_bytes
        before_count = resident_textures
        self%last = 0
        if(present(mip_bytes)) then
            supplied=decode_bytes(key,mip_bytes)
            texture=c_null_ptr
            if(.not.supplied%valid().or..not.supplied%mips%valid) then
                call supplied%release();return
            end if
            texture=texture_from_image(self%device,supplied,as_numbers)
            call supplied%release()
        else
            texture = create_texture(self%device, pixels, linear=as_numbers)
        end if
        if (c_associated(texture) .or. .not. c_associated(self%device)) then
            index = self%remember(cache_key, texture, .true., as_numbers.or.any(pixels(4,:,:) /= -1_c_int8_t), color, &
                                  of_set=in_sets)
            self%bytes(index) = resident_texture_bytes - before
            call self%note(index)
            if (self%tokens) texture = self%loaded(index)
        else
            ! create_texture zählt den Versuch vor dem GPU-Aufruf, create_mip_texture nimmt ihn selbst zurück; ein
            ! fehlgeschlagener Versuch bleibt nicht resident.
            resident_texture_bytes = before
            resident_textures = before_count
        end if
    end function from_pixels

    ! Wie images: höchstens 65.536 Proben, Schritt teilerfremd zur Breite, Exponent nur je Bytewert.
    pure function pixel_mean(pixels) result(color)
        integer(c_int8_t), intent(in) :: pixels(:,:,:)
        real(c_float) :: color(3)
        integer :: x,y,c,i,count,step,a,b,rest,samples,level
        integer(int64) :: histogram(0:255,3)
        real(real64) :: total
        count=size(pixels,2)*size(pixels,3)
        step=max(1,(count+65535)/65536)
        if(step>1) then
            do
                a=step
                b=size(pixels,2)
                do while(b/=0)
                    rest=modulo(a,b)
                    a=b
                    b=rest
                end do
                if(a==1) exit
                step=step+1
            end do
        end if
        histogram=0
        samples=0
        do i=0,count-1,step
            x=modulo(i,size(pixels,2))+1
            y=i/size(pixels,2)+1
            do c=1,3
                level=iand(int(pixels(c,x,y)),255)
                histogram(level,c)=histogram(level,c)+1
            end do
            samples=samples+1
        end do
        do c=1,3
            total=0
            do level=0,255
                total=total+real(histogram(level,c),real64)*(real(level,real64)/255.0_real64)**2.2_real64
            end do
            color(c)=real(total/real(max(1,samples),real64),c_float)
        end do
    end function pixel_mean

    ! Mittlere lineare Farbe eines berechneten Rezepts für die bestehenden groben Lichtrechnungen.
    subroutine set_generated_mean(self,key,color)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        real(c_float), intent(in) :: color(3)
        integer :: slot
        if(index(key,'procedural-v1:')/=1) return
        if(.not.self%index_by_set%find(key,slot)) return
        self%mean(:,slot)=color
    end subroutine set_generated_mean

    ! Explizites Freigeben eines Textursatzes. Der Aufrufer muss vorher alle Materialbindungen lösen.
    ! Sucht nur in der Satztabelle, gleich wie der Schlüssel beginnt; set_generated_mean nimmt weiterhin nur procedural-v1:.
    subroutine erase_generated(self, key)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        integer :: slot
        logical :: ignored
        if(.not.self%index_by_set%find(key,slot)) return
        if(c_associated(self%device).and.c_associated(self%loaded(slot))) &
            call sdl_release_gpu_texture(self%device,self%loaded(slot))
        resident_texture_bytes=max(0_int64,resident_texture_bytes-self%bytes(slot))
        resident_textures=max(0,resident_textures-1)
        ignored=self%index_by_set%remove(key)
        self%keys(slot)=texture_key()
        self%loaded(slot)=c_null_ptr
        self%bytes(slot)=0
        self%foreign(slot)=.false.
        self%used(slot)=.false.
        self%free_count=self%free_count+1
        self%free(self%free_count)=slot
    end subroutine erase_generated

    ! Trägt eine frisch geladene Textur (oder bei c_null_ptr das Ersatzbild) unter key ein und liefert ihre Nummer.
    ! valid sagt, ob das Bild lesbar war: Ohne Gerät (--headless) gibt es keine Texturen, und der Cache führt dann nur
    ! Deckkraft und mittlere Farbe, zählt aber gleich wie mit Gerät.
    function remember(self, key, texture, valid, translucent, mean, cube, cube_pair, layered, of_set, of_decal) result(index)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        type(c_ptr), intent(in) :: texture
        logical, intent(in) :: valid, translucent
        real(c_float), intent(in) :: mean(3)
        ! Ein Würfel bekommt als Ersatz den Ersatzwürfel, ein Würfelpaar den Ersatz für zwei.
        logical, intent(in), optional :: cube, cube_pair
        ! Ein Schichtbild bekommt das Ersatzschichtbild.
        logical, intent(in), optional :: layered
        ! Karte eines Textursatzes oder eines Decals: Eintrag in deren Tabelle.
        logical, intent(in), optional :: of_set, of_decal
        integer :: index

        type(c_ptr), allocatable :: larger(:)
        logical, allocatable :: larger_flags(:)
        real(c_float), allocatable :: larger_mean(:, :)
        type(texture_key), allocatable :: larger_keys(:)
        integer(int64), allocatable :: larger_bytes(:)
        integer, allocatable :: larger_free(:)
        integer :: old
        logical :: in_sets

        if (self%free_count > 0) then
            ! Ein Platz, den eine freigegebene Textur hinterlassen hat.
            index = self%free(self%free_count)
            self%free_count = self%free_count - 1
        else
            if (self%loaded_count == size(self%loaded)) then
                old = size(self%loaded)
                allocate (larger(2 * old), larger_flags(2 * old), larger_mean(3, 2 * old))
                larger(:old) = self%loaded
                larger_flags(:old) = self%translucent
                larger_mean(:, :old) = self%mean(:, :old)
                call move_alloc(larger, self%loaded)
                call move_alloc(larger_flags, self%translucent)
                call move_alloc(larger_mean, self%mean)
                allocate (larger_keys(2 * old), larger_bytes(2 * old), larger_free(2 * old))
                larger_keys(:old) = self%keys
                larger_bytes = 0
                larger_bytes(:old) = self%bytes
                larger_free(:old) = self%free
                call move_alloc(larger_keys, self%keys)
                call move_alloc(larger_bytes, self%bytes)
                call move_alloc(larger_free, self%free)
                allocate (larger_flags(2 * old))
                larger_flags = .false.
                larger_flags(:old) = self%foreign
                call move_alloc(larger_flags, self%foreign)
                allocate (larger_flags(2 * old))
                larger_flags = .false.
                call move_alloc(larger_flags, self%used)
            end if
            self%loaded_count = self%loaded_count + 1
            index = self%loaded_count
        end if
        self%keys(index)=texture_key()
        self%keys(index)%extent = 0
        self%keys(index)%retired = .false.
        self%keys(index)%ui_file = .false.
        self%keys(index)%of_decal = .false.
        if (present(of_decal)) self%keys(index)%of_decal = of_decal
        if (allocated(self%keys(index)%source_path)) deallocate(self%keys(index)%source_path)
        self%keys(index)%text = key
        self%bytes(index) = 0
        self%foreign(index) = .false.
        self%keys(index)%usable = valid .and. (c_associated(texture) .or. .not. c_associated(self%device))
        if (valid .and. (c_associated(texture) .or. .not. c_associated(self%device))) then
            self%loaded(index) = texture
            if (self%tokens) self%loaded(index) = self%token()
            self%translucent(index) = translucent
            self%mean(:, index) = mean
        else
            self%loaded(index) = self%fallback
            if (present(cube)) then
                if (cube) self%loaded(index) = self%fallback_cube
            end if
            if (present(cube_pair)) then
                if (cube_pair) self%loaded(index) = self%fallback_cube_pair
            end if
            if (present(layered)) then
                if (layered) self%loaded(index) = self%fallback_layers
            end if
            self%translucent(index) = .false.
            self%mean(:, index) = 0.5_c_float
            self%fallbacks = self%fallbacks + 1
        end if
        in_sets = .false.
        if (present(of_set)) in_sets = of_set
        if (in_sets) then
            call self%index_by_set%set(key, index)
        else if (self%keys(index)%of_decal) then
            call self%index_by_decal%set(key, index)
        else
            call self%index_by_path%set(key, index)
        end if
    end function remember

    ! Lädt das Bild hoch, das das Laden im Hintergrund unter key entpackt hat, wenn der Cache es noch nicht führt;
    ! liefert, ob etwas hochgeladen wurde. Für das Fertigstellen gelesener Modelle in Stücken: Ihr späterer Bau
    ! findet die Textur dann schon vor. Die Textur gehört Modellen.
    function adopt(self, key, linear) result(uploaded)
        class(texture_cache), intent(inout) :: self
        character(len=*), intent(in) :: key
        logical, intent(in) :: linear
        logical :: uploaded

        type(decoded_image) :: image
        integer(int64) :: before
        integer :: index, k
        logical :: stale, flat
        type(c_ptr) :: flat_upload

        uploaded = .false.
        if (.not. prefetch_take_image(key, image)) return
        if (allocated(image%origin%files) .and. observing_images()) then
            call begin_images()
            stale = .false.
            do k = 1, size(image%origin%files)
                if (compared_source(image%origin%files(k),keep_missing=.not.image_round)) stale = .true.
            end do
            call end_images()
            if (stale) then
                call image%release()
                call prefetch_forget_image(key)
                return
            end if
        end if
        if (.not. self%index_by_path%find(key, index) .and. .not.is_watched(key)) then
            before = resident_texture_bytes
            flat_upload = flat_texture(self%device, key, image, linear, flat)
            index = self%remember(key, flat_upload, flat, image%translucent, &
                                  image%mean)
            self%bytes(index) = resident_texture_bytes - before
            self%keys(index)%extent = [image%width, image%height]
            self%keys(index)%source_path = key
            if (linear .and. len(key)>7) then
                if (key(len(key)-6:)=='#linear') self%keys(index)%source_path = key(:len(key)-7)
            end if
            self%keys(index)%kind=IMAGE_FLAT
            self%keys(index)%model_source=.true.
            self%keys(index)%linear=linear
            self%keys(index)%origin=image%origin
            uploaded = .true.
        end if
        call image%release()
    end function adopt

    ! Ob die Textur mit dieser Nummer (wie last sie nennt) ein brauchbares Bild führt; falsch für 0, unbekannte und
    ! Plätze mit dem Ersatzbild (Datei fehlt oder ließ sich nicht entpacken).
    pure function usable_of(self, index) result(usable)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: index
        logical :: usable

        usable = .false.
        if (index >= 1 .and. index <= self%loaded_count) then
            if (allocated(self%keys(index)%text)) usable = self%keys(index)%usable
        end if
    end function usable_of

    ! Ob der Platz mit dieser Nummer belegt ist (nicht freigegeben); für Prüfungen der Halte-IDs.
    pure function live_of(self, index) result(live)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: index
        logical :: live

        live = .false.
        if (index >= 1 .and. index <= self%loaded_count) live = allocated(self%keys(index)%text)
    end function live_of

    ! Zahl der belegten Plätze (für Prüfungen auf verwaiste Halte-IDs, auch ohne Gerät).
    pure function live_count(self) result(count)
        class(texture_cache), intent(in) :: self
        integer :: count

        integer :: i

        count = 0
        do i = 1, self%loaded_count
            if (allocated(self%keys(i)%text)) count = count + 1
        end do
    end function live_count

    ! Ob texture eine Textur eines belegten Platzes oder eine der festen (weiß, flache Normale, Ersatzbild) ist; für
    ! Prüfungen, dass keine freigegebene Textur gebunden bleibt (mit Gerät, sonst sind alle Zeiger c_null_ptr).
    function holds(self, texture) result(held)
        class(texture_cache), intent(in) :: self
        type(c_ptr), intent(in) :: texture
        logical :: held

        integer :: i

        held = c_associated(texture, self%white_texture) .or. c_associated(texture, self%flat_normal_texture) &
               .or. c_associated(texture, self%fallback)
        if (held) return
        do i = 1, self%loaded_count
            if (.not. allocated(self%keys(i)%text)) cycle
            if (c_associated(texture, self%loaded(i))) then
                held = .true.
                return
            end if
        end do
    end function holds

    ! Ob der Decal-Platz index belegt ist und texture führt (Abzug der Welt): Ein frei gewordener, ein von
    ! einer anderen Karte belegter oder ein Platz mit anderer Textur zählt nicht, auch wenn texture das Ersatzbild ist.
    pure function decal_holds(self, index, texture) result(held)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: index
        type(c_ptr), intent(in) :: texture
        logical :: held

        held = self%live_of(index)
        if (held) held = self%keys(index)%of_decal .and. c_associated(self%loaded(index), texture)
    end function decal_holds

    ! Mittlere Farbe der Textur mit dieser Nummer (wie last sie nennt); weiß für 0 und unbekannte.
    pure function mean_of(self, index) result(color)
        class(texture_cache), intent(in) :: self
        integer, intent(in) :: index
        real(c_float) :: color(3)

        color = 1.0_c_float
        if (index >= 1 .and. index <= self%loaded_count) then
            if (allocated(self%keys(index)%text)) color = self%mean(:, index)
        end if
    end function mean_of

    ! Merkt sich die gelieferte Textur als letzte, und ob jemand anderes als ein Modell sie verlangt hat.
    subroutine note(self, index)
        class(texture_cache), intent(inout) :: self
        integer, intent(in) :: index

        self%last = index
        if (image_round.and.self%for_models) self%collect_images=.true.
        if (.not. self%for_models) self%foreign(index) = .true.
    end subroutine note

    ! Freigeben, was kein Modell mehr braucht, in drei Schritten: begin_marking, dann mark für jede Textur, die ein
    ! geladenes Modell benutzt (ihre Nummer, wie last sie nach get nennt), dann release_unmarked.
    subroutine begin_marking(self)
        class(texture_cache), intent(inout) :: self

        integer, pointer :: external(:)

        self%used = .false.
        if (associated(self%entity_images)) then
            call self%entity_images(external)
            self%used(external) = .true.
        end if
    end subroutine begin_marking

    subroutine mark(self, index)
        class(texture_cache), intent(inout) :: self
        integer, intent(in) :: index

        if (index >= 1 .and. index <= self%loaded_count) self%used(index) = .true.
    end subroutine mark

    ! Gibt jede Textur frei, die nur Modelle verlangt hatten und die jetzt keines mehr braucht; freed zählt sie.
    ! Texturen, die sonst jemand verlangt hat (Anzeigen, Decals, Masken), bleiben immer.
    subroutine release_unmarked(self, freed)
        class(texture_cache), intent(inout) :: self
        integer, intent(out) :: freed

        integer :: i
        logical :: ignored

        freed = 0
        do i = 1, self%loaded_count
            if (.not. allocated(self%keys(i)%text)) cycle
            if (self%used(i) .or. self%foreign(i) .or. self%keys(i)%ui_file .or. self%keys(i)%round_target) cycle
            ! Decal-Plätze gibt nur release_decal frei (ein Kandidat aus refresh_images ist nicht fremd).
            if (self%keys(i)%of_decal) cycle
            if (c_associated(self%device) .and. c_associated(self%loaded(i)) &
                .and. .not. self%shared(self%loaded(i))) then
                call sdl_release_gpu_texture(self%device, self%loaded(i))
            end if
            call forget_counts(self,i)
            ! Der Hintergrund darf das Bild wieder entpacken, wenn sein Modell erneut angefordert wird.
            if (.not.self%keys(i)%retired) then
                call prefetch_forget_image(self%keys(i)%text)
                ignored = self%index_by_path%remove(self%keys(i)%text)
            end if
            self%keys(i)=texture_key()
            self%loaded(i) = c_null_ptr
            self%bytes(i) = 0
            self%free_count = self%free_count + 1
            self%free(self%free_count) = i
            freed = freed + 1
        end do
    end subroutine release_unmarked

    ! Das Ersatzbild (Schachbrett), das auch get bei Fehlern liefert.
    ! Mittlere Farbe der Textur (linear); weiß für die weiße Textur und für unbekannte.
    pure function mean_color(self, texture) result(color)
        class(texture_cache), intent(in) :: self
        type(c_ptr), intent(in) :: texture
        real(c_float) :: color(3)

        integer :: i

        color = 1.0_c_float
        do i = 1, self%loaded_count
            if (c_associated(self%loaded(i), texture)) then
                color = self%mean(:, i)
                return
            end if
        end do
    end function mean_color

    ! Ob der Cache Texturen anlegt; ohne Gerät (--headless) sind alle c_null_ptr.
    pure function has_device(self) result(flag)
        class(texture_cache), intent(in) :: self
        logical :: flag

        flag = c_associated(self%device)
    end function has_device

    pure function placeholder(self) result(texture)
        class(texture_cache), intent(in) :: self
        type(c_ptr) :: texture

        texture = self%fallback
    end function placeholder

    ! Ob texture ein Ersatz ist, den der Cache selbst hält (nie mit einem Platz freigeben).
    pure logical function shared(self, texture) result(yes)
        class(texture_cache), intent(in) :: self
        type(c_ptr), intent(in) :: texture
        yes = c_associated(texture, self%fallback)
        if (.not. yes .and. c_associated(self%fallback_cube)) yes = c_associated(texture, self%fallback_cube)
        if (.not. yes .and. c_associated(self%fallback_cube_pair)) yes = c_associated(texture, self%fallback_cube_pair)
        if (.not. yes .and. c_associated(self%fallback_layers)) yes = c_associated(texture, self%fallback_layers)
    end function shared

    ! Weiße Textur für Material ohne Bild: Die Grundfarbe bleibt dann unverändert.
    pure function white(self) result(texture)
        class(texture_cache), intent(in) :: self
        type(c_ptr) :: texture

        texture = self%white_texture
    end function white

    ! Textur, die als Normalenkarte nichts verändert: für Material ohne eigene.
    pure function flat_normal(self) result(texture)
        class(texture_cache), intent(in) :: self
        type(c_ptr) :: texture

        texture = self%flat_normal_texture
    end function flat_normal

    subroutine report(self)
        class(texture_cache), intent(in) :: self

        print '(a, i0, a, i0, a, i0, a, i0, a)', "Texturen: ", self%requests, " Anfragen, ", &
            self%loaded_count - self%fallbacks, " geladen, ", self%cache_hits, " aus dem Cache, ", self%fallbacks, " Ersatz"
        ! Nur, wenn es Schichtbilder mit mehr als einer Schicht gibt.
        if (layered_textures > 0) &
            print '(a, i0, a, i0, a, f0.1, a, f0.1, a)', "Schichtbilder: ", layered_textures, " mit ", layered_layers, &
                " Schichten, geschätzt ", real(layered_bytes, real64) / 1048576.0_real64, " MiB (Einzelbilder ", &
                real(layered_source_bytes, real64) / 1048576.0_real64, " MiB)"
    end subroutine report

    ! Gibt alle Texturen frei; vor game_window%close aufrufen.
    subroutine destroy(self)
        class(texture_cache), intent(inout) :: self

        integer :: i

        if (.not. c_associated(self%device)) return
        do i = 1, self%loaded_count
            if (.not. c_associated(self%loaded(i))) cycle
            if (.not. self%shared(self%loaded(i))) call sdl_release_gpu_texture(self%device, self%loaded(i))
        end do
        if (c_associated(self%fallback)) call sdl_release_gpu_texture(self%device, self%fallback)
        if (c_associated(self%fallback_cube)) call sdl_release_gpu_texture(self%device, self%fallback_cube)
        self%fallback_cube = c_null_ptr
        if (c_associated(self%fallback_cube_pair)) call sdl_release_gpu_texture(self%device, self%fallback_cube_pair)

        if (c_associated(self%fallback_layers)) call sdl_release_gpu_texture(self%device, self%fallback_layers)
        self%fallback_cube_pair = c_null_ptr
        self%fallback_layers = c_null_ptr
        if (c_associated(self%white_texture)) call sdl_release_gpu_texture(self%device, self%white_texture)
        if (c_associated(self%flat_normal_texture)) call sdl_release_gpu_texture(self%device, self%flat_normal_texture)
        self%flat_normal_texture = c_null_ptr
        self%white_texture = c_null_ptr
        self%loaded_count = 0
        self%fallback = c_null_ptr
        self%device = c_null_ptr
        call clear_png_sources()
    end subroutine destroy

    ! Lädt ein entpacktes Bild als Textur hoch; c_null_ptr, wenn es ungültig ist (die Meldung dazu gab es beim
    ! Entpacken).
    function texture_from_image(device, image, linear) result(texture)
        type(c_ptr), intent(in) :: device
        type(decoded_image), intent(in) :: image
        logical, intent(in) :: linear
        type(c_ptr) :: texture

        texture = c_null_ptr
        ! Eine Zeile kann länger sein als das Bild breit ist; hochgeladen wird ohne den Rest.
        if (image%valid()) then
            if(image%mips%valid) then
                texture=create_mip_texture(device,image,linear)
            else
                texture = create_texture(device, reshape(image%rows(:CHANNELS * image%width, :), &
                                                         [CHANNELS, image%width, image%height]), linear)
            end if
        end if
    end function texture_from_image

    ! Flaches Bild für get, get_embedded und adopt: lehnt eine Würfel-FMIP ab wie get_layers, am 2D-Sampler läge sonst
    ! ein Würfel. flat: brauchbar; sonst c_null_ptr (der Aufrufer merkt das Ersatzbild).
    function flat_texture(device, name, image, linear, flat) result(texture)
        type(c_ptr), intent(in) :: device
        character(*), intent(in) :: name
        type(decoded_image), intent(in) :: image
        logical, intent(in) :: linear
        logical, intent(out) :: flat
        type(c_ptr) :: texture

        texture = c_null_ptr
        flat = image%valid()
        if (flat) flat = .not. (image%mips%valid .and. image%mips%cube)
        if (flat) then
            texture = texture_from_image(device, image, linear)
        else if (image%valid()) then
            print '(3a)', 'Bild nicht ladbar: ', name, ' ist ein Würfel (FMIP), verlangt ist ein zweidimensionales Bild; Ersatzbild.'
        end if
    end function flat_texture

    ! Übernimmt ausschließlich die gelieferten Ebenen. Keine GPU-Miperzeugung und
    ! kein zusätzlich reservierter Rest bis1x1 bei einer absichtlich endlichen Kette.
    ! RGBA16F nach R16G16B16A16_FLOAT ohne Farbraum, Würfel als Cube-Array mit sechs Flächen je Ebene.
    function create_mip_texture(device,image,linear,array) result(texture)
        type(c_ptr), intent(in) :: device
        type(decoded_image), intent(in) :: image
        logical, intent(in) :: linear
        ! Als Schichtbild mit einer Schicht (Programmkarten 1 und 2).
        logical, intent(in), optional :: array
        type(c_ptr) :: texture
        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer,mapped_address,command,copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        integer :: level,face,faces,face_bytes
        logical :: ok,ignored,half
        type(load_scope) :: upload_watch
        texture=c_null_ptr; transfer=c_null_ptr; command=c_null_ptr
        if(.not.image%valid().or..not.image%mips%valid) return
        half=image%mips%format==MIP_FORMAT_RGBA16F
        faces=1
        if(image%mips%cube) faces=6
        resident_texture_bytes=resident_texture_bytes+image%mips%payload_bytes
        resident_textures=resident_textures+1
        if(.not.c_associated(device)) return
        call load_enter(upload_watch,LOAD_TIME_UPLOAD)
        ok=.false.
        if(image%mips%cube) then
            info%type=SDL_GPU_TEXTURETYPE_CUBE_ARRAY
        else
            info%type=SDL_GPU_TEXTURETYPE_2D
            if(present(array)) then
                if(array) info%type=SDL_GPU_TEXTURETYPE_2D_ARRAY
            end if
        end if
        if(half) then
            info%format=SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
        else
            info%format=merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM,SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB,linear)
        end if
        info%usage=SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width=int(image%width,uint32); info%height=int(image%height,uint32)
        info%layer_count_or_depth=int(faces,uint32); info%num_levels=int(image%mips%levels,uint32)
        texture=sdl_create_gpu_texture(device,info)
        if(.not.c_associated(texture)) goto 900
        transfer_info%usage=SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size=int(image%mips%payload_bytes,uint32)
        transfer=sdl_create_gpu_transfer_buffer(device,transfer_info)
        if(.not.c_associated(transfer)) goto 900
        mapped_address=sdl_map_gpu_transfer_buffer(device,transfer,.false._c_bool)
        if(.not.c_associated(mapped_address)) goto 900
        call c_f_pointer(mapped_address,mapped,[int(image%mips%payload_bytes)])
        mapped=image%mip_pixels
        call sdl_unmap_gpu_transfer_buffer(device,transfer)
        command=sdl_acquire_gpu_command_buffer(device)
        if(.not.c_associated(command)) goto 900
        copy_pass=sdl_begin_gpu_copy_pass(command)
        if(.not.c_associated(copy_pass)) goto 900
        source%transfer_buffer=transfer; destination%texture=texture; destination%d=1
        do level=1,image%mips%levels
            face_bytes=int(image%mips%dimensions(1,level),uint32)*image%mips%dimensions(2,level)
            if(half) then
                face_bytes=face_bytes*8
            else
                face_bytes=face_bytes*4
            end if
            do face=0,faces-1
                source%offset=int(image%mips%offsets(level),uint32)+int(face*face_bytes,uint32)
                source%pixels_per_row=int(image%mips%dimensions(1,level),uint32)
                source%rows_per_layer=int(image%mips%dimensions(2,level),uint32)
                destination%mip_level=int(level-1,uint32)
                destination%w=source%pixels_per_row; destination%h=source%rows_per_layer
                if(faces>1) destination%layer=int(face,uint32)
                call sdl_upload_to_gpu_texture(copy_pass,source,destination,.false._c_bool)
            end do
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        ok=sdl_submit_gpu_command_buffer(command)
        command=c_null_ptr
900     if(c_associated(command)) ignored=sdl_cancel_gpu_command_buffer(command)
        if(c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device,transfer)
        if(.not.ok) then
            print '(2a)', 'Mip-Textur anlegen: ',sdl_get_error()
            if(c_associated(texture)) call sdl_release_gpu_texture(device,texture)
            texture=c_null_ptr
            resident_texture_bytes=resident_texture_bytes-image%mips%payload_bytes
            resident_textures=resident_textures-1
        end if
    end function create_mip_texture

    ! Legt eine Textur mit allen Mipmap-Stufen an. pixels: (Kanal, Spalte, Zeile), oberste Zeile zuerst.
    ! linear: Die Werte sind Zahlen und werden unverändert gelesen; sonst sind sie Farben im sRGB-Raum.
    ! Mit layers ein Schichtbild (2D-Array) aus layers gleich hohen Schichten untereinander, jede mit allen Stufen;
    ! counted false zählt es nicht in resident_texture_bytes (Ersatz). Ohne layers eine 2D-Textur.
    function create_texture(device, pixels, linear, layers, counted) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        logical, intent(in) :: linear
        integer, intent(in), optional :: layers
        logical, intent(in), optional :: counted
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: texture_info
        integer :: width, height, levels, count
        logical :: ok, counting

        count = 0
        if (present(layers)) count = max(1, layers)
        counting = .true.
        if (present(counted)) counting = counted
        texture = c_null_ptr
        ! Mit allen Stufen belegt ein Bild rund vier Drittel seiner Bytes.
        if (counting) then
            resident_texture_bytes = resident_texture_bytes + int(size(pixels), int64) * 4 / 3
            resident_textures = resident_textures + 1
        end if
        if (.not. c_associated(device)) return
        width = size(pixels, 2)
        height = size(pixels, 3) / max(1, count)
        ! Stufen bis hinunter auf 1x1.
        levels = bit_size(0) - leadz(max(width, height))

        block
            type(load_scope) :: upload_watch
            call load_enter(upload_watch, LOAD_TIME_UPLOAD)
            texture_info%type = SDL_GPU_TEXTURETYPE_2D
            if (count > 0) texture_info%type = SDL_GPU_TEXTURETYPE_2D_ARRAY
            texture_info%format = merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB, linear)
            ! Die Mipmap-Erzeugung zeichnet in die Textur und braucht sie deshalb auch als Farbziel.
            texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_COLOR_TARGET)
            texture_info%width = int(width, uint32)
            texture_info%height = int(height, uint32)
            texture_info%layer_count_or_depth = int(max(1, count), uint32)
            texture_info%num_levels = int(levels, uint32)
            texture = sdl_create_gpu_texture(device, texture_info)

            ok = upload_texture(device, texture, pixels, width, height, levels, count)
            if (.not. ok) then
                print '(2a)', "Textur anlegen: ", sdl_get_error()
                if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
                texture = c_null_ptr
            end if
        end block
    end function create_texture

    logical function upload_texture(device, texture, pixels, width, height, levels, count) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer(c_int8_t), intent(in) :: pixels(:,:,:)
        integer, intent(in) :: width, height, levels, count
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :, :)
        integer :: layer

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(size(pixels), uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)

        mapped_address = c_null_ptr
        if (c_associated(texture) .and. c_associated(transfer_buffer)) then
            mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        end if
        ok = c_associated(mapped_address)

        if (ok) then
            call c_f_pointer(mapped_address, mapped, shape(pixels))
            mapped = pixels
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)

            source%transfer_buffer = transfer_buffer
            source%pixels_per_row = int(width, uint32)
            source%rows_per_layer = int(height, uint32)
            destination%texture = texture
            destination%w = int(width, uint32)
            destination%h = int(height, uint32)
            destination%d = 1
            command_buffer = sdl_acquire_gpu_command_buffer(device)
            if (.not. c_associated(command_buffer)) then
                call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
                ok = .false.
                return
            end if
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            if (.not. c_associated(copy_pass)) then
                if (sdl_cancel_gpu_command_buffer(command_buffer)) continue
                call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
                ok = .false.
                return
            end if
            if (count > 1) then
                ! Je Schicht ein Auftrag aus ihrem Stück des Puffers.
                do layer = 0, count - 1
                    source%offset = int(int(CHANNELS, int64) * width * height * layer, uint32)
                    destination%layer = int(layer, uint32)
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
            else
                call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
            end if
            call sdl_end_gpu_copy_pass(copy_pass)
            if (levels > 1) then
                block
                    type(load_scope) :: mipmap_watch
                    call load_enter(mipmap_watch, LOAD_TIME_MIPMAPS)
                    call generate_mips(command_buffer, texture, width, height, levels, max(1, count))
                end block
            end if
            ok = sdl_submit_gpu_command_buffer(command_buffer)
        end if

        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
    end function

    ! Schichtbild mit einer weißen Schicht 1 × 1 (nicht gezählt) für Aufträge ohne Programmkarte 1 oder 2: Der
    ! Platz sampler2DArray braucht ein Schichtbild; kein Programm liest es.
    function create_empty_layers(device) result(texture)
        type(c_ptr), intent(in) :: device
        type(c_ptr) :: texture
        texture = create_texture(device, reshape([integer(c_int8_t) :: -1, -1, -1, -1], [CHANNELS, 1, 1]), .true., &
                                 layers=1, counted=.false.)
    end function create_empty_layers

    ! Alle Mipstufen je Schicht (Würfel: je Fläche) über eigene Blits, jede Stufe aus der vorherigen, jede Achse
    ! max(1, Größe/2), linear gefiltert. Nicht über SDL_GenerateMipmapsForGPUTexture: Dessen Vulkan-Weg (SDL bis
    ! mindestens 3.4.22) halbiert jede Achse ohne Untergrenze eins, bei Rechtecken bekam die letzte Stufe einen Blit mit
    ! Höhe oder Breite null (blieb ungefüllt) und die Prüfschicht ab 1.4.363 meldet ihn als Fehler
    ! (VUID-vkCmdBlitImage-dstOffsets-12518/12519). Bei Quadraten sind es dieselben Blits in derselben Folge wie dort.
    subroutine generate_mips(commands, texture, width, height, levels, layers)
        type(c_ptr), intent(in) :: commands, texture
        integer, intent(in) :: width, height, levels, layers
        type(sdl_gpu_blit_info) :: blit
        integer :: layer, level, source_width, source_height, target_width, target_height
        blit%source%texture = texture
        blit%destination%texture = texture
        blit%load_op = SDL_GPU_LOADOP_DONT_CARE
        blit%filter = SDL_GPU_FILTER_LINEAR
        blit%cycle = .false._c_bool
        ! Stufe außen, Schicht innen: aufeinanderfolgende Blits lesen nicht die eben geschriebene Stufe (bei 8 bis 12
        ! Schichten messbar schneller).
        source_width = width; source_height = height
        do level = 1, levels - 1
            target_width = max(1, source_width / 2)
            target_height = max(1, source_height / 2)
            blit%source%mip_level = int(level - 1, uint32)
            blit%source%w = int(source_width, uint32); blit%source%h = int(source_height, uint32)
            blit%destination%mip_level = int(level, uint32)
            blit%destination%w = int(target_width, uint32); blit%destination%h = int(target_height, uint32)
            do layer = 0, layers - 1
                blit%source%layer_or_depth_plane = int(layer, uint32)
                blit%destination%layer_or_depth_plane = int(layer, uint32)
                call sdl_blit_gpu_texture(commands, blit)
            end do
            source_width = target_width; source_height = target_height
        end do
    end subroutine generate_mips

    ! Würfeltextur aus pixels (Kanal, Spalte, Zeile) mit sechs gleich großen Flächen untereinander (Höhe gleich
    ! sechsmal die Breite, Folge +X −X +Y −Y +Z −Z = Schicht 0..5, oberste Zeile jeder Fläche zuerst), mit allen
    ! Mipmap-Stufen je Fläche; linear wie bei create_texture. c_null_ptr bei Fehler (mit Meldung) oder ohne Gerät.
    ! counted false: nicht in resident_texture_bytes und resident_textures (Ersatz und leere Würfel des Renderers).
    ! Als Cube-Array mit sechs Flächen, damit ein zweiter Würfelplatz ohne zusätzliche Bindung auskommt (SDL erlaubt
    ! 16 Sampler je Stufe); Fläche 0 des Arrays ist +X.
    function create_cube_texture(device, pixels, linear, counted) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int8_t), intent(in) :: pixels(:, :, :)
        logical, intent(in) :: linear
        logical, intent(in), optional :: counted
        type(c_ptr) :: texture
        logical :: counting

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :, :)
        integer :: side, levels, face
        logical :: ok

        texture = c_null_ptr
        side = size(pixels, 2)
        if (size(pixels, 1) /= CHANNELS .or. side < 1 .or. size(pixels, 3) /= 6 * side) return
        counting = .true.
        if (present(counted)) counting = counted
        if (counting) then
            resident_texture_bytes = resident_texture_bytes + int(size(pixels), int64) * 4 / 3
            resident_textures = resident_textures + 1
        end if
        if (.not. c_associated(device)) return
        levels = bit_size(0) - leadz(side)
        block
            type(load_scope) :: upload_watch
            call load_enter(upload_watch, LOAD_TIME_UPLOAD)
            texture_info%type = SDL_GPU_TEXTURETYPE_CUBE_ARRAY
            texture_info%format = merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB, linear)
            texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_COLOR_TARGET)
            texture_info%width = int(side, uint32)
            texture_info%height = int(side, uint32)
            texture_info%layer_count_or_depth = 6
            texture_info%num_levels = int(levels, uint32)
            texture = sdl_create_gpu_texture(device, texture_info)
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            transfer_info%size = int(size(pixels), uint32)
            transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)
            mapped_address = c_null_ptr
            if (c_associated(texture) .and. c_associated(transfer_buffer)) then
                mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
            end if
            ok = c_associated(mapped_address)
            if (ok) then
                call c_f_pointer(mapped_address, mapped, shape(pixels))
                mapped = pixels
                call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
                command_buffer = sdl_acquire_gpu_command_buffer(device)
                copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                source%transfer_buffer = transfer_buffer
                source%pixels_per_row = int(side, uint32)
                source%rows_per_layer = int(side, uint32)
                destination%texture = texture
                destination%w = int(side, uint32)
                destination%h = int(side, uint32)
                destination%d = 1
                do face = 0, 5
                    source%offset = int(CHANNELS * side * side * face, uint32)
                    destination%layer = int(face, uint32)
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
                call sdl_end_gpu_copy_pass(copy_pass)
                if (levels > 1) call generate_mips(command_buffer, texture, side, side, levels, 6)
                ok = sdl_submit_gpu_command_buffer(command_buffer)
            end if
            if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
            if (.not. ok) then
                print '(2a)', "Würfeltextur anlegen: ", sdl_get_error()
                if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
                texture = c_null_ptr
            end if
        end block
    end function create_cube_texture

    ! Zwei Würfel in einem Cube-Array mit zwölf Flächen (erst Platz 3 = Schicht 0..5, dann Platz 4 =
    ! Schicht 6..11), damit ein Programm beide in einem Zug abtasten kann und die Bindung derselbe eine Sampler
    ! bleibt. Beide Bilder haben dieselbe Seitenlänge und denselben Farbraum; die Mips entstehen je Fläche.
    function create_cube_pair_texture(device, pixels_a, pixels_b, linear, counted) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int8_t), intent(in) :: pixels_a(:, :, :), pixels_b(:, :, :)
        logical, intent(in) :: linear
        logical, intent(in), optional :: counted
        type(c_ptr) :: texture
        logical :: counting

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :)
        integer(c_int8_t), allocatable :: joined(:, :)
        integer :: side, levels, face, row
        logical :: ok

        texture = c_null_ptr
        side = size(pixels_a, 2)
        if (size(pixels_a, 1) /= CHANNELS .or. side < 1 .or. size(pixels_a, 3) /= 6 * side) return
        if (size(pixels_b, 1) /= CHANNELS .or. size(pixels_b, 2) /= side .or. size(pixels_b, 3) /= 6 * side) return
        counting = .true.
        if (present(counted)) counting = counted
        if (counting) then
            resident_texture_bytes = resident_texture_bytes + int(size(pixels_a) + size(pixels_b), int64) * 4 / 3
            resident_textures = resident_textures + 1
        end if
        if (.not. c_associated(device)) return
        allocate (joined(CHANNELS * side, 12 * side))
        do row = 1, 6 * side
            joined(:, row) = reshape(pixels_a(:, :, row), [CHANNELS * side])
            joined(:, 6 * side + row) = reshape(pixels_b(:, :, row), [CHANNELS * side])
        end do
        levels = bit_size(0) - leadz(side)
        block
            type(load_scope) :: upload_watch
            call load_enter(upload_watch, LOAD_TIME_UPLOAD)
            texture_info%type = SDL_GPU_TEXTURETYPE_CUBE_ARRAY
            texture_info%format = merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB, linear)
            texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_COLOR_TARGET)
            texture_info%width = int(side, uint32)
            texture_info%height = int(side, uint32)
            texture_info%layer_count_or_depth = 12
            texture_info%num_levels = int(levels, uint32)
            texture = sdl_create_gpu_texture(device, texture_info)
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            transfer_info%size = int(size(joined), uint32)
            transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)
            mapped_address = c_null_ptr
            if (c_associated(texture) .and. c_associated(transfer_buffer)) then
                mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
            end if
            ok = c_associated(mapped_address)
            if (ok) then
                call c_f_pointer(mapped_address, mapped, shape(joined))
                mapped = joined
                call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
                command_buffer = sdl_acquire_gpu_command_buffer(device)
                copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                source%transfer_buffer = transfer_buffer
                source%pixels_per_row = int(side, uint32)
                source%rows_per_layer = int(side, uint32)
                destination%texture = texture
                destination%w = int(side, uint32)
                destination%h = int(side, uint32)
                destination%d = 1
                do face = 0, 11
                    source%offset = int(CHANNELS * side * side * face, uint32)
                    destination%layer = int(face, uint32)
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
                call sdl_end_gpu_copy_pass(copy_pass)
                if (levels > 1) call generate_mips(command_buffer, texture, side, side, levels, 12)
                ok = sdl_submit_gpu_command_buffer(command_buffer)
            end if
            if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
            if (.not. ok) then
                print '(2a)', "Würfelpaar anlegen: ", sdl_get_error()
                if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
                texture = c_null_ptr
            end if
        end block
    end function create_cube_pair_texture

    ! Zwei FMIP-Würfel (gelieferte Mipketten, RGBA8 oder RGBA16F) als ein Cube-Array mit zwölf Flächen
    ! je Ebene; keine Neuberechnung der Stufen. Maße, Ebenen und Texelformat müssen übereinstimmen.
    function create_mip_cube_pair_texture(device,image_a,image_b,linear) result(texture)
        type(c_ptr), intent(in) :: device
        type(decoded_image), intent(in) :: image_a, image_b
        logical, intent(in) :: linear
        type(c_ptr) :: texture
        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer,mapped_address,command,copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        integer(c_int8_t), allocatable :: joined(:)
        integer :: level,face,w,h,face_bytes,at,level_at,total,texel_bytes
        logical :: ok,ignored,half
        type(load_scope) :: upload_watch
        texture=c_null_ptr; transfer=c_null_ptr; command=c_null_ptr
        if(.not.image_a%valid().or..not.image_b%valid()) return
        if(.not.image_a%mips%valid.or..not.image_b%mips%valid) return
        if(.not.image_a%mips%cube.or..not.image_b%mips%cube) return
        if(image_a%mips%format/=image_b%mips%format.or.image_a%mips%levels/=image_b%mips%levels.or. &
           image_a%mips%width/=image_b%mips%width.or.image_a%mips%height/=image_b%mips%height) return
        half=image_a%mips%format==MIP_FORMAT_RGBA16F
        texel_bytes=4
        if(half) texel_bytes=8
        total=0
        do level=1,image_a%mips%levels
            total=total+12*texel_bytes*image_a%mips%dimensions(1,level)*image_a%mips%dimensions(2,level)
        end do
        allocate(joined(total))
        at=0
        do level=1,image_a%mips%levels
            w=image_a%mips%dimensions(1,level); h=image_a%mips%dimensions(2,level)
            face_bytes=texel_bytes*w*h
            do face=0,5
                level_at=int(image_a%mips%offsets(level))+face*face_bytes
                joined(at+1:at+face_bytes)=image_a%mip_pixels(level_at+1:level_at+face_bytes)
                at=at+face_bytes
            end do
            do face=0,5
                level_at=int(image_b%mips%offsets(level))+face*face_bytes
                joined(at+1:at+face_bytes)=image_b%mip_pixels(level_at+1:level_at+face_bytes)
                at=at+face_bytes
            end do
        end do
        resident_texture_bytes=resident_texture_bytes+int(total,int64)
        resident_textures=resident_textures+1
        if(.not.c_associated(device)) return
        call load_enter(upload_watch,LOAD_TIME_UPLOAD)
        ok=.false.
        info%type=SDL_GPU_TEXTURETYPE_CUBE_ARRAY
        if(half) then
            info%format=SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
        else
            info%format=merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM,SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB,linear)
        end if
        info%usage=SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width=int(image_a%mips%width,uint32); info%height=int(image_a%mips%height,uint32)
        info%layer_count_or_depth=12; info%num_levels=int(image_a%mips%levels,uint32)
        texture=sdl_create_gpu_texture(device,info)
        if(.not.c_associated(texture)) goto 900
        transfer_info%usage=SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size=int(total,uint32)
        transfer=sdl_create_gpu_transfer_buffer(device,transfer_info)
        if(.not.c_associated(transfer)) goto 900
        mapped_address=sdl_map_gpu_transfer_buffer(device,transfer,.false._c_bool)
        if(.not.c_associated(mapped_address)) goto 900
        call c_f_pointer(mapped_address,mapped,[total])
        mapped=joined
        call sdl_unmap_gpu_transfer_buffer(device,transfer)
        command=sdl_acquire_gpu_command_buffer(device)
        if(.not.c_associated(command)) goto 900
        copy_pass=sdl_begin_gpu_copy_pass(command)
        if(.not.c_associated(copy_pass)) goto 900
        source%transfer_buffer=transfer; destination%texture=texture; destination%d=1
        at=0
        do level=1,image_a%mips%levels
            w=image_a%mips%dimensions(1,level); h=image_a%mips%dimensions(2,level)
            face_bytes=texel_bytes*w*h
            do face=0,11
                source%offset=int(at,uint32)
                source%pixels_per_row=int(w,uint32)
                source%rows_per_layer=int(h,uint32)
                destination%mip_level=int(level-1,uint32)
                destination%layer=int(face,uint32)
                destination%w=source%pixels_per_row; destination%h=source%rows_per_layer
                call sdl_upload_to_gpu_texture(copy_pass,source,destination,.false._c_bool)
                at=at+face_bytes
            end do
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        ok=sdl_submit_gpu_command_buffer(command)
        command=c_null_ptr
900     if(c_associated(command)) ignored=sdl_cancel_gpu_command_buffer(command)
        if(c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device,transfer)
        if(.not.ok) then
            print '(2a)', 'Mip-Würfelpaar anlegen: ',sdl_get_error()
            if(c_associated(texture)) call sdl_release_gpu_texture(device,texture)
            texture=c_null_ptr
            resident_texture_bytes=resident_texture_bytes-int(total,int64)
            resident_textures=resident_textures-1
        end if
    end function create_mip_cube_pair_texture

    ! Reflexionsproben: die FMIP-Würfel images (volle Ketten, geprüft mit cube_refusal) als ein Cube-Array in RGBA16F, je
    ! Bild sechs Schichten. Die Kante ist die größte; die Kette eines kleineren Würfels beginnt entsprechend weiter hinten,
    ! seine oberen Stufen bleiben ungelesen (reflection_probe.glsl). bytes: Speicher auf der Karte. Ohne Gerät nichts.
    function create_probe_array(device,images,levels,bytes) result(texture)
        type(c_ptr), intent(in) :: device
        type(decoded_image), intent(in) :: images(:)
        integer, intent(in) :: levels
        integer(int64), intent(out) :: bytes
        type(c_ptr) :: texture
        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer,mapped_address,command,copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        integer(int64) :: payload,at
        integer :: k,level,face,edge,side,face_bytes,skipped
        logical :: ok,ignored
        texture=c_null_ptr; transfer=c_null_ptr; command=c_null_ptr
        bytes=0
        if(.not.c_associated(device).or.size(images)==0) return
        edge=maxval(images%width)
        payload=sum(images%mips%payload_bytes)
        ok=.false.
        info%type=SDL_GPU_TEXTURETYPE_CUBE_ARRAY
        info%format=SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
        info%usage=SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width=int(edge,uint32); info%height=int(edge,uint32)
        info%layer_count_or_depth=int(6*size(images),uint32); info%num_levels=int(levels,uint32)
        texture=sdl_create_gpu_texture(device,info)
        if(.not.c_associated(texture)) goto 900
        transfer_info%usage=SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size=int(payload,uint32)
        transfer=sdl_create_gpu_transfer_buffer(device,transfer_info)
        if(.not.c_associated(transfer)) goto 900
        mapped_address=sdl_map_gpu_transfer_buffer(device,transfer,.false._c_bool)
        if(.not.c_associated(mapped_address)) goto 900
        call c_f_pointer(mapped_address,mapped,[payload])
        at=0
        do k=1,size(images)
            mapped(at+1:at+images(k)%mips%payload_bytes)=images(k)%mip_pixels
            at=at+images(k)%mips%payload_bytes
        end do
        call sdl_unmap_gpu_transfer_buffer(device,transfer)
        command=sdl_acquire_gpu_command_buffer(device)
        if(.not.c_associated(command)) goto 900
        copy_pass=sdl_begin_gpu_copy_pass(command)
        if(.not.c_associated(copy_pass)) goto 900
        source%transfer_buffer=transfer; destination%texture=texture; destination%d=1
        at=0
        do k=1,size(images)
            skipped=levels-images(k)%mips%levels
            do level=1,images(k)%mips%levels
                side=images(k)%mips%dimensions(1,level)
                face_bytes=8*side*side
                do face=0,5
                    source%offset=int(at+images(k)%mips%offsets(level)+face*face_bytes,uint32)
                    source%pixels_per_row=int(side,uint32); source%rows_per_layer=int(side,uint32)
                    destination%mip_level=int(level-1+skipped,uint32)
                    destination%layer=int(6*(k-1)+face,uint32)
                    destination%w=int(side,uint32); destination%h=int(side,uint32)
                    call sdl_upload_to_gpu_texture(copy_pass,source,destination,.false._c_bool)
                end do
            end do
            at=at+images(k)%mips%payload_bytes
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        ok=sdl_submit_gpu_command_buffer(command)
        command=c_null_ptr
900     if(c_associated(command)) ignored=sdl_cancel_gpu_command_buffer(command)
        if(c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device,transfer)
        if(ok) then
            bytes=0
            side=edge
            do level=1,levels
                bytes=bytes+48_int64*size(images)*side*side
                side=max(1,side/2)
            end do
            resident_texture_bytes=resident_texture_bytes+bytes
            resident_textures=resident_textures+1
        else
            print '(2a)', 'Reflexionsproben anlegen: ',sdl_get_error()
            if(c_associated(texture)) call sdl_release_gpu_texture(device,texture)
            texture=c_null_ptr
        end if
    end function create_probe_array

    subroutine release_probe_array(device,texture,bytes)
        type(c_ptr), intent(in) :: device
        type(c_ptr), intent(inout) :: texture
        integer(int64), intent(in) :: bytes
        if(.not.c_associated(texture)) return
        call sdl_release_gpu_texture(device,texture)
        texture=c_null_ptr
        resident_texture_bytes=resident_texture_bytes-bytes
        resident_textures=resident_textures-1
    end subroutine release_probe_array

    ! Eine 2D-Textur zum Lesen mit den Bytes data (Zeile für Zeile von oben), über einen eigenen Befehlspuffer.
    function upload_lookup_texture(device, format, width, height, data) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: format
        integer, intent(in) :: width, height
        integer(c_int8_t), intent(in) :: data(:)
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        logical(c_bool) :: done

        transfer = c_null_ptr
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = format
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(size(data), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        done = c_associated(transfer)
        if (done) then
            address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            done = c_associated(address)
        end if
        if (done) then
            call c_f_pointer(address, mapped, [size(data)])
            mapped = data
            call sdl_unmap_gpu_transfer_buffer(device, transfer)
            source%transfer_buffer = transfer
            source%pixels_per_row = int(width, uint32)
            source%rows_per_layer = int(height, uint32)
            destination%texture = texture
            destination%w = int(width, uint32)
            destination%h = int(height, uint32)
            destination%d = 1
            commands = sdl_acquire_gpu_command_buffer(device)
            done = c_associated(commands)
        end if
        if (done) then
            copy_pass = sdl_begin_gpu_copy_pass(commands)
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
            call sdl_end_gpu_copy_pass(copy_pass)
            done = sdl_submit_gpu_command_buffer(commands)
        end if
        if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
        if (.not. done) then
            call sdl_release_gpu_texture(device, texture)
            texture = c_null_ptr
        end if
    end function upload_lookup_texture

end module textures
