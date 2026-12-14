! Area: audio
! Modultest für den Vorbis-Decoder an der eingecheckten Testdatei: Kopfdaten, Länge, und Abtastwert für Abtastwert
! der Vergleich mit dem, was ffmpeg aus derselben Datei entpackt; dazu Zurückspulen und Dateien, die abgelehnt werden
! müssen. Die Testdatei ist eine Sekunde Stereo bei 44100 Hz, mit ffmpeg aus Formeln erzeugt (aevalsrc, libvorbis
! -q:a 4 -bitexact): links ein Ton mit kurzen Rauschstößen (sie erzwingen kurze Blöcke), rechts ein anderer Ton, der
! anschwillt. Die Vergleichsdaten sind, was ffmpeg daraus entpackt (Gleitkomma mit 32 Bit, Kanäle verschränkt).
! Zuletzt beschädigte Fassungen der Testdatei aus einer festen Zufallsfolge: kein Abbruch, ein absehbares Ende und nur
! endliche Abtastwerte.
program vorbis_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: files, only: read_binary_file
    use :: audio_output, only: audio_start, audio_stop, audio_load, audio_sound_seconds
    use :: vorbis
    use :: sdl3_hints, only: SDL_HINT_AUDIO_DRIVER, SDL_HINT_OVERRIDE, sdl_set_hint_with_priority
    implicit none

    character(len=*), parameter :: SOUND = "test/reference/test_vorbis.ogg", EXPECTED = "test/reference/test_vorbis.f32"
    type(vorbis_stream) :: stream, broken
    character(len=:), allocatable :: error
    integer(c_int8_t), allocatable :: raw(:), bytes(:)
    real(c_float), allocatable :: wanted(:, :), all_samples(:, :), again(:, :), block(:, :)
    real(c_float) :: worst, level
    integer :: failures, frames, got, count, blocks, shortest, longest
    logical :: finished
    ! Zustand der festen Zufallsfolge für die beschädigten Fassungen.
    integer(int64) :: state

    failures = 0
    call stream%open_file(SOUND, error)
    call check("die Testdatei lässt sich öffnen", stream%ready .and. len(error) == 0)
    if (.not. stream%ready) then
        print '(2a)', "vorbis_check: ", error
        error stop 1
    end if
    call check("zwei Kanäle bei 44100 Hz", stream%channels == 2 .and. stream%rate == 44100)
    call check("eine Sekunde lang", stream%total == 44100_int64)

    if (.not. read_binary_file(EXPECTED, raw)) then
        print '(a)', "vorbis_check: Vergleichsdaten fehlen"
        error stop 1
    end if
    frames = size(raw) / 8
    allocate (wanted(2, frames))
    wanted = reshape(transfer(raw, [1.0_c_float]), [2, frames])

    call decode_all(all_samples, got, blocks, shortest, longest)
    call check("so viele Abtastwerte wie ffmpeg", got == frames)
    call check("kurze und lange Blöcke kommen vor", shortest < longest .and. blocks > 20)
    if (got == frames) then
        worst = maxval(abs(all_samples(:, :got) - wanted))
        level = sqrt(sum(wanted**2) / real(size(wanted)))
        print '(a, i0, a, i0, a, es9.2, a, f0.3)', "Abtastwerte: ", got, " in ", blocks, " Blöcken, größte Abweichung von ffmpeg ", &
            worst, ", Pegel (RMS) ", level
        call check("der Ton ist nicht stumm", level > 0.05_c_float)
        call check("Abtastwert für Abtastwert wie ffmpeg", worst < 2.0e-4_c_float)
    end if
    call check("am Ende steht die Lesestelle bei der Länge", stream%position == stream%total)

    ! Zurückspulen: derselbe Ton noch einmal, bitgleich.
    call stream%rewind()
    call decode_all(again, count, blocks, shortest, longest)
    call check("nach dem Zurückspulen kommt dasselbe", count == got .and. all(again(:, :count) == all_samples(:, :got)))

    ! Schließen gibt Datei und Rechenfelder frei; der Strom ist danach zu und lässt sich neu öffnen.
    call stream%close()
    call check("nach dem Schließen ist der Strom zu", .not. stream%ready .and. stream%total == -1_int64)
    call stream%open_file(SOUND, error)
    call check("nach dem Schließen lässt er sich neu öffnen", stream%ready .and. stream%total == 44100_int64)
    call stream%close()
    call check("zweites Schließen tut nichts", .not. stream%ready)

    ! Kaputtes und Fremdes.
    if (read_binary_file(SOUND, bytes)) then
        call open_vorbis_limited(broken, bytes, error, 16384_int64)
        call check("gemeinsame Speichergrenze gilt auch für gültige Codebücher", &
                   .not. broken%ready .and. index(error, "Speichergrenze für Vorbis-Codebücher") > 0)
        call broken%open(bytes(:3 * size(bytes) / 4), error)
        call check("eine abgeschnittene Datei lässt sich öffnen, wenn die Kopfdaten da sind", broken%ready)
        if (broken%ready) then
            allocate (block(broken%channels, broken%largest_block()))
            count = 0
            do
                call broken%read(block, got, finished)
                if (finished) exit
                count = count + got
            end do
            call check("und liefert nur, was auf ganzen Seiten steht", count >= 0 .and. count < 44100)
        end if
        call broken%open(bytes(:60), error)
        call check("ein Stummel ist kein Strom", .not. broken%ready .and. len(error) > 0)
        bytes(30:35) = 0_c_int8_t
        call broken%open(bytes, error)
        call check("ohne die Kennung vorbis auch nicht", .not. broken%ready .and. len(error) > 0)
    end if
    call broken%open_file("test/reference/does_not_exist.ogg", error)
    call check("eine fehlende Datei wird gemeldet", .not. broken%ready .and. len(error) > 0)
    call broken%open_file("assets/fonts/AdwaitaSans-Regular.ttf", error)
    call check("eine Schrift ist kein Ton", .not. broken%ready .and. len(error) > 0)
    call check_granule()
    call check_damaged()

    if (failures > 0) then
        print '(a, i0, a)', "vorbis_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "vorbis_check: alle Prüfungen bestanden"

contains

    subroutine check_granule()
        character(len=*), parameter :: PATH = "build/tmp/vorbis_granule_check.ogg"
        integer(c_int8_t), allocatable :: input(:)
        integer :: page, last_page, segments, unit, status, sound_id

        if (.not. read_binary_file(SOUND, input)) then
            call check("Datei für die Granule-Prüfung ist lesbar", .false.)
            return
        end if
        page = 1
        last_page = 0
        do while (page + 26 <= size(input))
            segments = iand(int(input(page + 26)), 255)
            if (page + 26 + segments > size(input)) exit
            last_page = page
            page = page + 27 + segments + sum(iand(int(input(page + 27:page + 26 + segments)), 255))
        end do
        if (last_page == 0 .or. page /= size(input) + 1) then
            call check("letzte Ogg-Seite gefunden", .false.)
            return
        end if
        input(last_page + 6:last_page + 13) = [0_c_int8_t, 0_c_int8_t, 0_c_int8_t, 64_c_int8_t, &
                                             0_c_int8_t, 0_c_int8_t, 0_c_int8_t, 0_c_int8_t]
        open (newunit=unit, file=PATH, status="replace", access="stream", form="unformatted", iostat=status)
        if (status /= 0) then
            call check("geänderte Ogg-Datei lässt sich anlegen", .false.)
            return
        end if
        write (unit, iostat=status) input
        close (unit)
        if (status == 0) then
            ! Ohne Tonausgabe: der Dummy-Treiber von SDL.
            if (.not. sdl_set_hint_with_priority(SDL_HINT_AUDIO_DRIVER, "dummy", int(SDL_HINT_OVERRIDE))) &
                call check("Dummy-Treiber wählbar", .false.)
            call audio_start()
            sound_id = audio_load(PATH)
            call check("unplausible Granule bestimmt weder Reservierung noch Klangdauer", &
                       sound_id > 0 .and. abs(audio_sound_seconds(sound_id) - 1.0_c_float) < 0.05_c_float)
            call audio_stop()
        else
            call check("geänderte Ogg-Datei lässt sich schreiben", .false.)
        end if
        open (newunit=unit, file=PATH, status="old", iostat=status)
        if (status == 0) close (unit, status="delete")
    end subroutine check_granule

    ! Die Testdatei wird mit einer festen Zufallsfolge verändert (einzelne Bytes überall, gezielt in der Einrichtung und
    ! im Ton, abgeschnitten) und jedes Mal geöffnet und, wenn das geht, ganz entpackt. Erwartet wird kein Abbruch, ein
    ! Ende nach absehbar vielen Blöcken (unverändert sind es 79) und nur endliche Abtastwerte.
    subroutine check_damaged()
        integer, parameter :: ROUNDS = 40, MAX_BLOCKS = 2000
        integer(c_int8_t), allocatable :: original(:), changed(:)
        integer(c_int8_t) :: mark(4)
        type(vorbis_stream) :: damaged
        real(c_float), allocatable :: piece(:, :)
        character(len=:), allocatable :: reason
        integer :: round, kind, changes, change, at, n, pieces, opened, decoded, setup_first, audio_first, bad
        logical :: done

        if (.not. read_binary_file(SOUND, original)) then
            call check("beschädigt: Testdatei lesbar", .false.)
            return
        end if
        ! Die zweite Ogg-Seite trägt Kommentare und Einrichtung, die dritte den Ton.
        mark = transfer("OggS", mark)
        setup_first = 0
        audio_first = 0
        do at = 2, size(original) - 3
            if (.not. all(original(at:at + 3) == mark)) cycle
            if (setup_first == 0) then
                setup_first = at
            else if (at > setup_first + 4) then
                audio_first = at
                exit
            end if
        end do
        if (setup_first == 0 .or. audio_first == 0) then
            call check("beschädigt: Seiten der Testdatei gefunden", .false.)
            return
        end if
        state = 2463534242_int64
        opened = 0
        decoded = 0
        bad = 0
        do round = 1, ROUNDS
            changed = original
            kind = below(4)
            changes = 1 + below(4)
            select case (kind)
            case (0)
                do change = 1, changes
                    changed(1 + below(size(changed))) = int(below(256) - 128, c_int8_t)
                end do
            case (1)
                ! In der Einrichtung, hinter dem Kopf der Seite: Dort stehen Codebücher, Floors und Residuen.
                do change = 1, changes
                    at = setup_first + 60 + below(audio_first - setup_first - 60)
                    changed(at) = ieor(changed(at), int(2**below(7), c_int8_t))
                end do
            case (2)
                do change = 1, changes
                    at = audio_first + 60 + below(size(changed) - audio_first - 60)
                    changed(at) = ieor(changed(at), int(2**below(7), c_int8_t))
                end do
            case default
                changed = changed(:1 + below(size(changed)))
            end select
            call damaged%open(changed, reason)
            if (.not. damaged%ready) then
                if (len(reason) == 0) bad = bad + 1
                cycle
            end if
            opened = opened + 1
            if (allocated(piece)) deallocate (piece)
            allocate (piece(damaged%channels, damaged%largest_block()))
            pieces = 0
            do
                call damaged%read(piece, n, done)
                if (done) exit
                pieces = pieces + 1
                if (n < 1 .or. n > size(piece, 2) .or. pieces > MAX_BLOCKS) then
                    bad = bad + 1
                    exit
                end if
                if (.not. all(abs(piece(:, :n)) < huge(1.0_c_float))) then
                    bad = bad + 1
                    exit
                end if
            end do
            if (pieces > 0) decoded = decoded + 1
        end do
        call check("beschädigt: jede Fassung wird mit Grund abgelehnt oder endet mit endlichen Blöcken", bad == 0)
        ! Ohne Fassungen, die sich trotz Änderung noch öffnen und entpacken lassen, prüfte das nur das Ablehnen.
        call check("beschädigt: genug Fassungen lassen sich öffnen und entpacken", opened >= ROUNDS / 4 .and. &
                   decoded >= ROUNDS / 8)
    end subroutine check_damaged

    ! Zufallszahl von 0 bis limit - 1 aus einer festen Folge.
    function below(limit) result(value)
        integer, intent(in) :: limit
        integer :: value

        state = ieor(state, shiftl(state, 13))
        state = ieor(state, shiftr(state, 7))
        state = ieor(state, shiftl(state, 17))
        value = int(modulo(shiftr(state, 11), int(max(limit, 1), int64)))
    end function below


    subroutine decode_all(samples, total, block_count, smallest, largest)
        real(c_float), allocatable, intent(out) :: samples(:, :)
        integer, intent(out) :: total, block_count, smallest, largest

        real(c_float), allocatable :: piece(:, :)
        integer :: n
        logical :: done

        allocate (samples(stream%channels, 2 * 44100 + 8192), piece(stream%channels, stream%largest_block()))
        total = 0
        block_count = 0
        smallest = huge(0)
        largest = 0
        do
            call stream%read(piece, n, done)
            if (done) exit
            if (total + n > size(samples, 2)) exit
            samples(:, total + 1:total + n) = piece(:, :n)
            total = total + n
            block_count = block_count + 1
            smallest = min(smallest, n)
            largest = max(largest, n)
        end do
    end subroutine decode_all

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program vorbis_check
