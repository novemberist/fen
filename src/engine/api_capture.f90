! Bild aus dem Lauf: Skripte (screenshot) und das Hauptprogramm (--screenshot-at) merken hier Bildschirmfotos vor,
! die das Hauptprogramm nach dem Bild des laufenden Schritts speichert. Die Prozeduren api_<name> setzen
! api/script_api.txt um; sie dürfen keine Lua-Fehler auslösen.
!
! Grundsatz: Ein Foto ändert nichts an den folgenden Bildern (das Foto am Laufende, --screenshot, geht denselben
! Weg: save_photo in app/main.f90). Es entsteht deshalb aus genau der Zusammenstellung der Szene, die das Fenster
! gerade gezeigt hat (kein zweites engine_collect_scene: Das rückte das indirekte Licht zur Laufzeit um eine Runde
! weiter), und der Renderer zeichnet es als Standbild (ohne die anpassende Belichtung fortzuschreiben). Das Modul
! hält nur die Liste der Wünsche; es fasst nichts vom Zustand der Welt an.
!
! Wohin Skripte schreiben: nur in das Verzeichnis der Bildschirmfotos, mit Schreibwurzel (Paket: Benutzerordner aus
! FEN_WRITE_DIR; Projekt außerhalb der Engine: dessen build/) <Schreibwurzel>/screenshots/, sonst im Entwicklungsmodus
! build/screenshots/ und mit --release screenshots/ im Arbeitsverzeichnis; der Name darf Unterverzeichnisse nennen,
! aber weder nach oben noch nach außen führen. So überschreibt kein Skript ein Asset oder ein Vergleichsbild.
module api_capture
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_float, c_int, c_loc, c_ptr
    use :: images, only: CHANNELS, decoded_image, decode_file
    use :: project, only: write_root_directory
    implicit none
    private

    public :: api_screenshot, api_image_pixel, api_screenshot_scene
    public :: capture_setup, capture_request, capture_request_scene, capture_count, capture_path, capture_clear, capture_directory
    public :: capture_scene, capture_size, capture_camera
    public :: capture_request_view, capture_view, capture_view_id, capture_ticket, capture_note_view, capture_view_state
    ! Stand eines Bilds aus view-save (view_save_state); 0 heißt unbekannt.
    integer, parameter, public :: VIEW_SAVE_QUEUED = 1, VIEW_SAVE_PENDING = 2, VIEW_SAVE_DONE = 3, VIEW_SAVE_FAILED = 4

    ! Höchstens so viele Fotos je Bild; mehr als eines ist selten (zwei Skriptschichten im selben Schritt).
    integer, parameter :: MAX_PENDING = 8
    integer, parameter :: PATH_LENGTH = 1024
    ! Kleinste und größte Kante eines Bilds der Szene allein.
    integer, parameter :: SCENE_MIN = 16, SCENE_MAX = 2048
    character(len=*), parameter :: DEV_DIRECTORY = "build/screenshots/", RELEASE_DIRECTORY = "screenshots/"
    character(len=*), parameter :: NAME_CHARACTERS = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._-/"

    character(len=PATH_LENGTH) :: pending(MAX_PENDING)
    ! Bild der Szene allein (Szene ohne Oberfläche, eigene Kamera und Größe) statt des Gezeigten.
    logical :: pending_scene(MAX_PENDING) = .false.
    integer :: pending_size(2, MAX_PENDING) = 0
    real(c_float), save :: pending_camera(6, MAX_PENDING) = 0.0_c_float
    ! Bild einer Ansicht (Platz 1..8, view-save) statt des Gezeigten; 0 keines.
    integer :: pending_view(MAX_PENDING) = 0
    ! Nummer des Wunschs aus view-save (0 bei anderen Fotos); die Stände der letzten TICKET_MEMORY Nummern.
    integer :: pending_ticket(MAX_PENDING) = 0
    ! Kennung der Ansicht (Platz und Generation); das Hauptprogramm prüft, ob der Platz noch ihr gehört.
    integer :: pending_view_id(MAX_PENDING) = 0
    integer, parameter :: TICKET_MEMORY = 256
    integer :: ticket_ids(TICKET_MEMORY) = 0, ticket_states(TICKET_MEMORY) = 0
    integer :: last_ticket = 0
    integer :: pending_count = 0
    logical :: released = .false., blind = .false., told_blind = .false.

contains

    ! Vom Hauptprogramm nach dem Lesen der Optionen: ob mit --release gestartet wurde und ob ohne Grafik.
    subroutine capture_setup(release, headless)
        logical, intent(in) :: release, headless

        released = release
        blind = headless
    end subroutine capture_setup

    ! Das Verzeichnis, in das Skripte ihre Fotos schreiben (mit Schrägstrich am Ende).
    function capture_directory() result(directory)
        character(len=:), allocatable :: directory

        if (len(write_root_directory()) > 0) then
            ! Mit Schreibwurzel in beiden Modi W/screenshots/.
            directory = write_root_directory() // "/screenshots/"
        else if (released) then
            directory = RELEASE_DIRECTORY
        else
            directory = DEV_DIRECTORY
        end if
    end function capture_directory

    ! Skript: merkt ein Foto des laufenden Schritts vor. name ist eine Datei unter dem Verzeichnis der
    ! Bildschirmfotos und endet auf .png. Liefert, ob das Foto entstehen wird.
    function api_screenshot(name) result(ok)
        character(len=*), intent(in) :: name
        logical(c_bool) :: ok

        integer :: length

        ok = .false.
        length = len_trim(name)
        if (blind) then
            ! Ohne Grafik entsteht kein Bild; ein Drehbuch soll daran nicht scheitern und das Terminal nicht fluten.
            if (.not. told_blind) print '(a)', "screenshot: Ohne Grafik (--headless) entsteht kein Bild."
            told_blind = .true.
            return
        end if
        if (.not. valid_name(name(:length))) then
            print '(5a)', "screenshot: „", name(:length), "“ ist kein gültiger Name: eine Datei mit der Endung .png unter ", &
                capture_directory(), ", nur aus Buchstaben, Ziffern und . _ - /, ohne „..“ und ohne / am Anfang"
            return
        end if
        ok = capture_request(capture_directory() // name(:length))
    end function api_screenshot

    ! Skript: ein Bildpunkt aus einem Bildschirmfoto (Pipette des Editors). fx und fy sind Anteile 0 bis 1 der
    ! Breite und Höhe, links oben. Liefert vier Zahlen rot, grün, blau, Deckkraft (0 bis 255) oder viermal -1.
    ! Das Foto entsteht nach dem Bild des Schritts, in dem screenshot gerufen wurde; lesbar ist es deshalb erst im
    ! nächsten Schritt. Ein eigener Zeichenweg entfällt: Das fertige Bild des Fensters (Szene, Nachbearbeitung,
    ! Oberfläche) ist genau das, was screenshot zeigt.
    function api_image_pixel(name, fx, fy) result(address)
        character(len=*), intent(in) :: name
        real(c_float), intent(in) :: fx, fy
        type(c_ptr) :: address

        integer(c_int), save, target :: pixel(CHANNELS) = -1_c_int
        type(decoded_image) :: image
        integer :: x, y, at, channel

        address = c_loc(pixel)
        pixel = -1_c_int
        if (blind) return
        if (.not. valid_name(name)) return
        if (fx < 0.0_c_float .or. fx > 1.0_c_float .or. fy < 0.0_c_float .or. fy > 1.0_c_float) return
        image = decode_file(capture_directory() // trim(name))
        if (.not. image%valid()) return
        x = min(int(real(fx, c_double) * real(image%width, c_double), c_int), int(image%width, c_int) - 1)
        y = min(int(real(fy, c_double) * real(image%height, c_double), c_int), int(image%height, c_int) - 1)
        at = CHANNELS * x + 1
        do channel = 1, CHANNELS
            pixel(channel) = iand(int(image%rows(at + channel - 1, y + 1), c_int), int(255, c_int))
        end do
        call image%release()
    end function api_image_pixel


    ! Skript: ein Bild der Szene allein (ohne Oberfläche) mit eigener Kamera und Größe. Der Materialbrowser
    ! zeichnet damit seine Kleinbilder über denselben Bildweg wie das Spiel; die gezeigte Ansicht bleibt, wie sie ist.
    function api_screenshot_scene(name, width, height, eye_x, eye_y, eye_z, target_x, target_y, target_z) result(ok)
        character(len=*), intent(in) :: name
        integer(c_int), intent(in) :: width, height
        real(c_float), intent(in) :: eye_x, eye_y, eye_z, target_x, target_y, target_z
        logical(c_bool) :: ok

        integer :: length
        real(c_float) :: camera(6)

        ok = .false.
        if (blind) then
            if (.not. told_blind) print '(a)', "screenshot_scene: Ohne Grafik (--headless) entsteht kein Bild."
            told_blind = .true.
            return
        end if
        length = len_trim(name)
        if (.not. valid_name(name(:length))) then
            print '(5a)', "screenshot_scene: „", name(:length), "“ ist kein gültiger Name: eine Datei mit der Endung .png unter ", &
                capture_directory(), ", nur aus Buchstaben, Ziffern und . _ - /, ohne „..“ und ohne / am Anfang"
            return
        end if
        if (width < SCENE_MIN .or. width > SCENE_MAX .or. height < SCENE_MIN .or. height > SCENE_MAX) then
            print '(3a, i0, a, i0, a)', "screenshot_scene: ", name(:length), ": Größe ", width, " x ", height, &
                " liegt außerhalb von 16 bis 2048 je Seite"
            return
        end if
        camera = [eye_x, eye_y, eye_z, target_x, target_y, target_z]
        if (any(camera /= camera) .or. any(abs(camera) > 1.0e6_c_float)) then
            print '(2a)', "screenshot_scene: ", name(:length) // ": Kamera enthält keine gültige Zahl"
            return
        end if
        ok = capture_request_scene(capture_directory() // name(:length), int(width, c_int), int(height, c_int), camera)
    end function api_screenshot_scene

    function capture_request(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok

        ok = pending_count < MAX_PENDING .and. len_trim(path) <= PATH_LENGTH
        if (.not. ok) then
            print '(a, i0, 2a)', "screenshot: mehr als ", MAX_PENDING, " Fotos in einem Bild oder Pfad zu lang; ausgelassen: ", &
                trim(path)
            return
        end if
        pending_count = pending_count + 1
        pending(pending_count) = path
        pending_scene(pending_count) = .false.
        pending_view(pending_count) = 0
        pending_ticket(pending_count) = 0
        pending_size(:, pending_count) = 0
    end function capture_request

    ! Das fertige Bild der Ansicht auf dem Platz place nach dem Bild des Schritts als PNG (name wie bei screenshot,
    ! unter dem Verzeichnis der Bildschirmfotos). Eine Bühne behält ihre Deckung im Alpha. what nennt die Funktion in
    ! Meldungen. Liefert die Nummer des Wunschs (größer 0, Stand vorgemerkt) oder 0.
    function capture_request_view(name, place, id, what) result(ticket)
        character(len=*), intent(in) :: name, what
        integer, intent(in) :: place, id
        integer :: ticket

        integer :: length

        ticket = 0
        if (blind) return
        length = len_trim(name)
        if (.not. valid_name(name(:length))) then
            print '(5a)', what, ": „", name(:length), "“ ist kein gültiger Name (wie bei screenshot)", ""
            return
        end if
        if (.not. capture_request(capture_directory() // name(:length))) return
        ! Nach 2^31 - 1 Wünschen beginnt die Zählung wieder bei 1 (eine alte Nummer ist dann längst vergessen).
        if (last_ticket == huge(last_ticket)) last_ticket = 0
        last_ticket = last_ticket + 1
        ticket = last_ticket
        pending_view(pending_count) = place
        pending_view_id(pending_count) = id
        pending_ticket(pending_count) = ticket
        call capture_note_view(ticket, VIEW_SAVE_QUEUED)
    end function capture_request_view

    ! Kennung der Ansicht des Wunschs index (0: kein Bild einer Ansicht).
    pure function capture_view_id(index) result(id)
        integer, intent(in) :: index
        integer :: id

        id = pending_view_id(index)
    end function capture_view_id

    ! Nummer des Wunschs index aus view-save (0: ein anderes Foto).
    pure function capture_ticket(index) result(ticket)
        integer, intent(in) :: index
        integer :: ticket

        ticket = pending_ticket(index)
    end function capture_ticket

    ! Neuer Stand (VIEW_SAVE_*) eines Bilds aus view-save; das Hauptprogramm meldet Abgabe und Schreiben.
    subroutine capture_note_view(ticket, state)
        integer, intent(in) :: ticket, state

        integer :: at

        if (ticket <= 0) return
        at = 1 + mod(ticket - 1, TICKET_MEMORY)
        ticket_ids(at) = ticket
        ticket_states(at) = state
    end subroutine capture_note_view

    ! Stand eines Bilds aus view-save; 0 für eine unbekannte oder zu alte Nummer.
    function capture_view_state(ticket) result(state)
        integer, intent(in) :: ticket
        integer :: state

        integer :: at

        state = 0
        if (ticket <= 0) return
        at = 1 + mod(ticket - 1, TICKET_MEMORY)
        if (ticket_ids(at) == ticket) state = ticket_states(at)
    end function capture_view_state

    ! Platz der Ansicht, deren Bild der Wunsch index speichert (0: kein solcher).
    pure function capture_view(index) result(place)
        integer, intent(in) :: index
        integer :: place

        place = pending_view(index)
    end function capture_view

    ! Ein Bild der Szene allein mit Größe und Kamera (Standort, Blickziel). Die Ablage ist dieselbe wie bei
    ! capture_request; app/main unterscheidet über capture_scene.
    function capture_request_scene(path, width, height, camera) result(ok)
        character(len=*), intent(in) :: path
        integer, intent(in) :: width, height
        real(c_float), intent(in) :: camera(6)
        logical :: ok

        ok = pending_count < MAX_PENDING .and. len_trim(path) <= PATH_LENGTH .and. width >= SCENE_MIN .and. &
             width <= SCENE_MAX .and. height >= SCENE_MIN .and. height <= SCENE_MAX
        if (.not. ok) then
            print '(a, i0, 2a)', "screenshot_scene: mehr als ", MAX_PENDING, " Fotos in einem Bild oder ungültige Angaben; ausgelassen: ", &
                trim(path)
            return
        end if
        pending_count = pending_count + 1
        pending(pending_count) = path
        pending_scene(pending_count) = .true.
        pending_view(pending_count) = 0
        pending_ticket(pending_count) = 0
        pending_size(1, pending_count) = width
        pending_size(2, pending_count) = height
        pending_camera(:, pending_count) = camera
    end function capture_request_scene

    ! Ob der Wunsch index ein Bild der Szene allein ist.
    pure function capture_scene(index) result(scene_only)
        integer, intent(in) :: index
        logical :: scene_only

        scene_only = pending_scene(index)
    end function capture_scene

    ! Größe (Breite, Höhe) eines Bilds der Szene allein.
    pure function capture_size(index) result(size)
        integer, intent(in) :: index
        integer :: size(2)

        size = pending_size(:, index)
    end function capture_size

    ! Kamera eines Bilds der Szene allein (Standort 1..3, Blickziel 4..6).
    function capture_camera(index) result(camera)
        integer, intent(in) :: index
        real(c_float) :: camera(6)

        camera = pending_camera(:, index)
    end function capture_camera

    pure function capture_count() result(count)
        integer :: count

        count = pending_count
    end function capture_count

    function capture_path(index) result(path)
        integer, intent(in) :: index
        character(len=:), allocatable :: path

        path = trim(pending(index))
    end function capture_path

    subroutine capture_clear()
        pending_count = 0
    end subroutine capture_clear

    ! Ob name als Datei unter dem Verzeichnis der Bildschirmfotos taugt.
    pure function valid_name(name) result(valid)
        character(len=*), intent(in) :: name
        logical :: valid

        valid = .false.
        if (len(name) < 5 .or. len(name) > PATH_LENGTH - len(DEV_DIRECTORY)) return
        if (name(len(name) - 3:) /= ".png") return
        if (verify(name, NAME_CHARACTERS) /= 0) return
        if (name(1:1) == "/" .or. index(name, "..") > 0 .or. index(name, "//") > 0) return
        ! Die Datei selbst braucht einen Namen vor der Endung.
        if (name(len(name) - 4:len(name) - 4) == "/") return
        valid = .true.
    end function valid_name

end module api_capture
