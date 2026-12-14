! Area: assets
! Modultest für avi_file am eingecheckten Testvideo: Verzeichnis der Bilder, Maße, Takt und Ton; dazu Dateien, die
! abgelehnt werden müssen.
program avi_check
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use :: avi_file
    implicit none

    character(len=*), parameter :: VIDEO = "assets/videos/test.avi", BROKEN = "build/avi_check_broken.avi"
    type(avi_movie) :: movie, other
    character(len=:), allocatable :: error
    integer(c_int8_t), allocatable :: frame(:), whole(:)
    integer :: failures, unit, n, file_size
    logical :: all_jpeg

    failures = 0
    call movie%open(VIDEO, error)
    call check("das Testvideo lässt sich öffnen", movie%ready .and. len(error) == 0)
    if (.not. movie%ready) then
        print '(2a)', "avi_check: ", error
        error stop 1
    end if
    call check("Maße und Zahl der Bilder", movie%width == 320 .and. movie%height == 240 .and. movie%frame_count == 30)
    call check("fünfzehn Bilder je Sekunde, zwei Sekunden", abs(movie%frame_seconds - 1.0 / 15.0) < 1.0e-5 &
               .and. abs(movie%seconds() - 2.0) < 1.0e-3)
    call check("Ton: 44100 Hz, ein Kanal, 16 Bit, zwei Sekunden", movie%audio_rate == 44100 .and. movie%audio_channels == 1 &
               .and. movie%audio_bits == 16 .and. size(movie%audio) == 2 * 44100 * 2)
    call check("der Ton ist nicht stumm", any(movie%audio /= 0_c_int8_t))
    all_jpeg = .true.
    do n = 1, movie%frame_count
        call movie%read_frame(n, frame)
        ! Jedes Bild ist eine JPEG-Datei: Sie beginnt mit FF D8 und endet mit FF D9.
        if (size(frame) < 100) then
            all_jpeg = .false.
        else if (frame(1) /= -1_c_int8_t .or. frame(2) /= -40_c_int8_t .or. frame(size(frame) - 1) /= -1_c_int8_t &
                 .or. frame(size(frame)) /= -39_c_int8_t) then
            all_jpeg = .false.
        end if
    end do
    call check("jedes Bild ist eine vollständige JPEG-Datei", all_jpeg)
    call movie%read_frame(0, frame)
    call check("ein Bild vor dem ersten gibt es nicht", size(frame) == 0)
    call movie%read_frame(31, frame)
    call check("und keines nach dem letzten", size(frame) == 0)

    ! Abgeschnitten: Die Bilder bis dahin gelten. Mit vertauschter Kennung der Kompression: abgelehnt.
    open (newunit=unit, file=VIDEO, access="stream", form="unformatted", status="old", action="read")
    inquire (unit=unit, size=file_size)
    allocate (whole(file_size))
    read (unit) whole
    close (unit)
    call write_file(whole(:file_size / 2))
    call other%open(BROKEN, error)
    call check("eine abgeschnittene Datei spielt bis zum Schnitt", other%ready .and. other%frame_count > 5 &
               .and. other%frame_count < 30)
    call other%read_frame(other%frame_count, frame)
    call check("auch ihr letztes Bild ist ganz", size(frame) > 100)
    ! Höhe −2 hoch 31: int und abs dürfen dabei nicht überlaufen; die Datei gilt als kaputt.
    n = find(whole, "strf")
    call check("der Bildkopf steht in der Datei", n > 0)
    if (n > 0) then
        whole(n + 16:n + 19) = [0_c_int8_t, 0_c_int8_t, 0_c_int8_t, -127_c_int8_t - 1_c_int8_t]
        call write_file(whole)
        call other%open(BROKEN, error)
        call check("eine Höhe von -2 hoch 31 wird abgelehnt", .not. other%ready)
        ! Den unveränderten Stand für die folgenden Fälle wiederherstellen.
        open (newunit=unit, file=VIDEO, access="stream", form="unformatted", status="old", action="read")
        read (unit) whole
        close (unit)
    end if
    n = find(whole, "MJPG")
    call check("die Kennung der Kompression steht in der Datei", n > 0)
    if (n > 0) then
        whole(n:n + 3) = transfer("H264", whole(1:4))
        n = find(whole, "MJPG")
        if (n > 0) whole(n:n + 3) = transfer("H264", whole(1:4))
        call write_file(whole)
        call other%open(BROKEN, error)
        call check("andere Kompression wird beim Namen abgelehnt", .not. other%ready .and. index(error, "H264") > 0)
    end if
    call write_file(whole(:40))
    call other%open(BROKEN, error)
    call check("ein Stummel ist kein Video", .not. other%ready .and. len(error) > 0)
    whole(1:4) = transfer("RIFX", whole(1:4))
    call write_file(whole)
    call other%open(BROKEN, error)
    call check("ohne die Kennung RIFF auch nicht", .not. other%ready)
    call other%open("assets/videos/does_not_exist.avi", error)
    call check("eine fehlende Datei wird gemeldet", .not. other%ready .and. len(error) > 0)
    call movie%close()
    call check("nach dem Schließen ist nichts mehr da", .not. movie%ready .and. movie%frame_count == 0)

    open (newunit=unit, file=BROKEN, status="old", iostat=n)
    if (n == 0) close (unit, status="delete")
    if (failures > 0) then
        print '(a, i0, a)', "avi_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "avi_check: alle Prüfungen bestanden"

contains

    subroutine write_file(bytes)
        integer(c_int8_t), intent(in) :: bytes(:)

        integer :: out

        call other%close()
        open (newunit=out, file=BROKEN, access="stream", form="unformatted", status="replace", action="write")
        write (out) bytes
        close (out)
    end subroutine write_file

    ! Erste Stelle der vier Zeichen text in bytes, oder 0.
    function find(bytes, text) result(place)
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=4), intent(in) :: text
        integer :: place

        integer(c_int8_t) :: wanted(4)

        wanted = transfer(text, wanted)
        do place = 1, size(bytes) - 3
            if (all(bytes(place:place + 3) == wanted)) return
        end do
        place = 0
    end function find

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program avi_check
