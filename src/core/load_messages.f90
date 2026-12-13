! Ladeausgabe: zwei Beispiele je Art und Abschnittssummen; nur der Hauptthread meldet.
module load_messages
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private
    public :: note_load, note_file_load, load_stamp, flush_load_messages
    public :: LOAD_NOTE_MODEL, LOAD_NOTE_PART, LOAD_NOTE_MADE, LOAD_NOTE_SOUND, LOAD_NOTE_BITMAP, LOAD_NOTE_FONT, LOAD_NOTE_SCENE, LOAD_NOTE_VIDEO, LOAD_NOTE_PROBES, LOAD_NOTE_MUSIC
    integer, parameter :: LOAD_NOTE_MODEL=1, LOAD_NOTE_PART=2, LOAD_NOTE_MADE=3, LOAD_NOTE_SOUND=4, LOAD_NOTE_BITMAP=5, LOAD_NOTE_FONT=6, &
                          LOAD_NOTE_SCENE=7, LOAD_NOTE_VIDEO=8, LOAD_NOTE_PROBES=9, LOAD_NOTE_MUSIC=10
    integer, parameter :: EXAMPLES=2
    character(len=40), parameter :: LABELS(*) = [character(len=40) :: &
        "Modelle geladen: ", "Teile von Szenen geladen: ", "Erzeugte Modelle geladen: ", "Klänge geladen: ", &
        "Bitmapschriften geladen: ", "Schriften geladen: ", "Szenen geladen: ", "Videos geladen: ", &
        "Messpunktdateien geladen: ", "Musikstücke geöffnet: "]
    integer, save :: shown(size(LABELS))=0, pending(size(LABELS))=0
    integer(int64), save :: sizes(size(LABELS))=0_int64
    real(real64), save :: seconds(size(LABELS))=0.0_real64
contains
    function load_stamp() result(stamp)
        integer(int64) :: stamp
        call system_clock(stamp)
    end function load_stamp

    subroutine note_load(kind, line, bytes, duration)
        integer, intent(in) :: kind
        character(len=*), intent(in) :: line
        integer(int64), intent(in) :: bytes
        real(real64), intent(in) :: duration
        if (shown(kind) < EXAMPLES) then
            print '(a)', trim(line)
            shown(kind)=shown(kind)+1
        else
            pending(kind)=pending(kind)+1
            sizes(kind)=sizes(kind)+max(0_int64, bytes)
            seconds(kind)=seconds(kind)+max(0.0_real64, duration)
        end if
    end subroutine note_load

    ! Dateigröße der Quelle, keine Schätzung des Hauptspeichers; Cachetreffer melden sich nicht.
    subroutine note_file_load(kind, line, path, started)
        integer, intent(in) :: kind
        character(len=*), intent(in) :: line, path
        integer(int64), intent(in) :: started
        integer(int64) :: bytes, finished, rate
        integer :: status
        call system_clock(finished, rate)
        inquire(file=path, size=bytes, iostat=status)
        if (status /= 0) bytes=0_int64
        call note_load(kind, line, bytes, real(finished-started,real64)/real(rate,real64))
    end subroutine note_file_load

    ! Erster Bildaufbau und Laufende: nur seit dem vorigen Abschluss unterdrückte Dateien zählen.
    ! Die Zahl der Einzelbeispiele bleibt über Neuladen (F5), Weltleeren und weitere Abschlüsse hinweg begrenzt.
    subroutine flush_load_messages()
        integer :: kind
        do kind=1,size(LABELS)
            if (pending(kind)==0) cycle
            print '(a,i0,a,i0,a,f0.3,a)', trim(LABELS(kind))//' ', pending(kind), &
                " weitere, ", sizes(kind), " Bytes, ", seconds(kind), " s"
            pending(kind)=0
            sizes(kind)=0_int64
            seconds(kind)=0.0_real64
        end do
    end subroutine flush_load_messages
end module load_messages
