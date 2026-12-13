! Mischer für Klänge: bis zu MAX_VOICES Stimmen spielen gleichzeitig je einen Klang ab; die MAX_HEARD lautesten
! (nach Lautstärke und Entfernung zum Hörer) werden zu einem Stereosignal addiert, die übrigen laufen stumm mit:
! Ihr Lesezeiger rückt vor, als wären sie zu hören, und wer lauter wird als eine hörbare, tauscht mit ihr, beide
! über einen Block ein- und ausgeblendet. So kann ein Spiel viele Schleifen (Feuer, Maschinen, Wasser) anlegen und
! muss nicht selbst wählen, welche gerade zählen. Das Modul rechnet nur; die Ausgabe an das Audiogerät liegt in audio_output.
! Alle Klänge liegen als Mono oder Stereo mit MIX_RATE Abtastwerten pro Sekunde vor.
! Räumliche Stimmen haben einen Ort: Sie werden mit der Entfernung zum Hörer leiser und je nach Lage nach links
! oder rechts verschoben.
module audio_mixer
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_levels, only: level_history, level_delay
    use :: audio_rate, only: MIX_RATE
    use :: audio_sum, only: voice_stage, LONGEST_SECONDS
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: sound_data, voice, listener_view, mixer, voice_gains, square_sum

    integer, parameter, public :: MAX_VOICES = 256
    integer, parameter, public :: MAX_HEARD = 32
    ! Höchste Generation einer Stimme, deren Kennung (Platz - 1 + Generation * MAX_VOICES) noch in 32 Bit passt.
    ! Ist eine Stimme mit ihr verklungen, ist der Platz ausgemustert: play nimmt ihn nie wieder, damit keine
    ! Kennung überläuft und keine alte wieder passt.
    integer, parameter, public :: LAST_VOICE_GENERATION = (huge(0) - (MAX_VOICES - 1)) / MAX_VOICES
    public :: MIX_RATE
    ! Länger ist das Fenster nicht, über das der Pegel einer Stimme gemessen wird (level): eine Zehntelsekunde.
    integer, parameter, public :: LEVEL_FRAMES = MIX_RATE / 10
    ! Zustand einer Stimmenkennung (mixer%state): nie vergeben, beendet (verklungen, abgebrochen, ausblendend),
    ! spielt (auch stumm mitlaufend), angehalten.
    integer, parameter, public :: VOICE_INVALID = -1, VOICE_ENDED = 0, VOICE_PLAYING = 1, VOICE_PAUSED = 2
    ! Tonhöhe einer Stimme: Faktor auf die Lesegeschwindigkeit, 1 unverändert. Außerhalb wird geklemmt.
    real(c_float), parameter, public :: PITCH_LOWEST = 0.25_c_float, PITCH_HIGHEST = 4.0_c_float
    ! Abfallkurve einer räumlichen Stimme: natürlich (Vorgabe) oder geradlinig.
    integer, parameter, public :: FALLOFF_NATURAL = 0, FALLOFF_LINEAR = 1

    type :: sound_data
        logical :: retained = .false.                ! Ein geöffnetes Video braucht den Ton auch ohne Stimme
        character(len=:), allocatable :: path         ! Cache-Pfad; leer bei übernommenen Abtastwerten
        character(len=:), allocatable :: synth_key    ! Eigener Cache-Schlüssel prozeduraler Klänge
        real(c_float), allocatable :: samples(:, :)    ! (1 oder 2, Abtastwerte): Mono oder links, rechts
    end type sound_data

    type :: voice
        integer :: sound = 0                 ! Nummer des Klangs; 0: die Stimme ist frei
        integer :: generation = 0            ! zählt hoch, wenn die Stimme frei wird; macht alte Kennungen ungültig
        integer :: cursor = 0                ! so viele Abtastwerte sind schon gespielt
        logical :: loop = .false.
        logical :: looped = .false.          ! Die Schleife hat schon einmal von vorn begonnen (für level)
        logical :: spatial = .false.
        real(c_float) :: volume = 1.0_c_float
        real(c_float) :: position(3) = 0.0_c_float
        integer :: follow = -1               ! Entity, deren Ort die Stimme übernimmt (das erledigt die Engine); -1: keine
        ! Bis zur Entfernung reference ist der Klang voll da, dahinter fällt er mit eins durch Entfernung ab und ist
        ! bei maximum ganz verklungen (falloff natürlich; die Kurve rechnet mit reference nicht unter 0,01). Mit
        ! falloff geradlinig fällt er zwischen reference und maximum gleichmäßig auf null, reference darf 0 sein.
        real(c_float) :: reference = 2.0_c_float
        real(c_float) :: maximum = 40.0_c_float
        integer :: falloff = FALLOFF_NATURAL
        real(c_float) :: gain(2) = 0.0_c_float   ! Lautstärke links und rechts am Ende des zuletzt gemischten Blocks
        ! Abgebrochen: Die Stimme blendet noch über einen Block aus (ein harter Schnitt knackt) und wird dann frei.
        logical :: stopping = .false.
        type(voice_stage) :: stage             ! Tiefpass und Dämpfung ausschließlich dieser Stimme
        logical :: fresh = .true.            ! noch nichts gemischt: Der erste Block beginnt gleich mit der Ziellautstärke
        ! Angehalten (pause): Eine hörbare Stimme blendet im nächsten Block aus, danach steht ihr Lesezeiger und sie
        ! mischt nichts, bis resume sie wieder einblendet. Die Stimme bleibt belegt, ihr Klang benutzt.
        logical :: paused = .false.
        ! So viele Abtastwerte hat der Mischer für diese Stimme seit dem Start verarbeitet, hörbar oder stumm; zählt
        ! über die Schleifennaht weiter (anders als cursor), steht in der Pause.
        integer(int64) :: played = 0_int64
        ! Tonhöhe: Solange niemand sie setzt, liest die Stimme ganzzahlig (Bitgleichheit); danach gebrochen mit linearer
        ! Zwischenlage. read_position ist die gebrochene Stelle, cursor ihr ganzzahliger Teil; in real64 genau bis 2^53
        ! Abtastwerte (über 68 Tage Laufzeit). Der Faktor gleitet wie die Dämpfung, gezählt in
        ! Ausgabe-Abtastwerten (pitch_at über alle Blöcke), damit keine Blockgrenze ein Bit ändert.
        logical :: pitched = .false.
        real(real64) :: pitch = 1.0_real64
        real(real64) :: pitch_goal = 1.0_real64
        real(real64) :: pitch_start = 1.0_real64
        real(real64) :: pitch_step = 0.0_real64
        integer :: pitch_left = 0
        integer :: pitch_at = 0
        real(real64) :: read_position = 0.0_real64
    contains
        procedure :: set_pitch
    end type voice

    ! Ort des Hörers und die Richtung, die für ihn rechts ist (Länge 1).
    type :: listener_view
        real(c_float) :: position(3) = 0.0_c_float
        real(c_float) :: right(3) = [1.0_c_float, 0.0_c_float, 0.0_c_float]
    end type listener_view

    type :: mixer
        type(voice) :: voices(MAX_VOICES)
        real(c_float) :: master = 1.0_c_float
        type(level_history) :: levels(MAX_VOICES)
        integer :: level_handles(MAX_VOICES) = -1
    contains
        procedure :: play
        procedure :: stop
        procedure :: stop_all
        procedure :: slot_of
        procedure :: state
        procedure :: pause_voice
        procedure :: resume_voice
        procedure :: progress
        procedure :: offset
        procedure :: active_count
        procedure :: release_sound
        procedure :: level
        procedure :: mix
    end type mixer

contains

    ! Startet den Klang mit der Nummer sound auf einer freien Stimme und liefert deren Kennung (ab 0); -1, wenn
    ! alle Stimmen belegt oder ausgemustert sind.
    function play(self, sound, volume, loop) result(handle)
        class(mixer), intent(inout) :: self
        integer, intent(in) :: sound
        real(c_float), intent(in) :: volume
        logical, intent(in) :: loop
        integer :: handle

        integer :: slot, generation

        handle = -1
        if (sound < 1) return
        do slot = 1, MAX_VOICES
            if (self%voices(slot)%sound /= 0) cycle
            generation = self%voices(slot)%generation
            if (generation > LAST_VOICE_GENERATION) cycle
            self%voices(slot) = voice()
            self%level_handles(slot) = -1
            call self%levels(slot)%reset()
            self%voices(slot)%generation = generation
            self%voices(slot)%sound = sound
            self%voices(slot)%volume = volume
            self%voices(slot)%loop = loop
            handle = slot - 1 + generation * MAX_VOICES
            return
        end do
        call limit_miss("Stimmen", 1, MAX_VOICES - count(self%voices%generation > LAST_VOICE_GENERATION))
    end function play

    ! Platz der Stimme mit dieser Kennung (ab 1); 0, wenn sie verklungen oder abgebrochen ist oder es sie nie gab.
    pure function slot_of(self, handle) result(slot)
        class(mixer), intent(in) :: self
        integer, intent(in) :: handle
        integer :: slot

        slot = 0
        if (handle < 0) return
        slot = modulo(handle, MAX_VOICES) + 1
        if (self%voices(slot)%sound == 0 .or. self%voices(slot)%stopping &
            .or. self%voices(slot)%generation /= handle / MAX_VOICES) slot = 0
    end function slot_of

    ! Zustand der Kennung (VOICE_*). Beendet heißt: Die Kennung wurde vergeben und gilt nicht mehr (die Generation
    ! ihres Platzes ist weitergezählt, oder die Stimme blendet nach stop aus); ungültig: negativ oder nie vergeben.
    pure function state(self, handle) result(status)
        class(mixer), intent(in) :: self
        integer, intent(in) :: handle
        integer :: status

        integer :: slot, generation

        status = VOICE_INVALID
        if (handle < 0) return
        slot = modulo(handle, MAX_VOICES) + 1
        generation = handle / MAX_VOICES
        associate (this => self%voices(slot))
            if (generation < this%generation) then
                status = VOICE_ENDED
            else if (generation == this%generation .and. this%sound /= 0) then
                status = VOICE_PLAYING
                if (this%stopping) then
                    status = VOICE_ENDED
                else if (this%paused) then
                    status = VOICE_PAUSED
                end if
            end if
        end associate
    end function state

    ! Hält die Stimme an; wahr, wenn es sie gibt (auch schon angehalten). Wirkt mit dem nächsten Block (mix).
    function pause_voice(self, handle) result(done)
        class(mixer), intent(inout) :: self
        integer, intent(in) :: handle
        logical :: done

        integer :: slot

        slot = self%slot_of(handle)
        done = slot > 0
        if (done) self%voices(slot)%paused = .true.
    end function pause_voice

    ! Setzt eine angehaltene Stimme an ihrer Stelle fort; wahr, wenn es sie gibt (auch wenn sie schon spielte).
    function resume_voice(self, handle) result(done)
        class(mixer), intent(inout) :: self
        integer, intent(in) :: handle
        logical :: done

        integer :: slot

        slot = self%slot_of(handle)
        done = slot > 0
        if (done) self%voices(slot)%paused = .false.
    end function resume_voice

    ! Verarbeitete Abtastwerte seit dem Start (über die Schleifennaht hinweg); -1, wenn die Kennung nicht gilt.
    pure function progress(self, handle) result(frames)
        class(mixer), intent(in) :: self
        integer, intent(in) :: handle
        integer(int64) :: frames

        integer :: slot

        frames = -1_int64
        slot = self%slot_of(handle)
        if (slot > 0) frames = self%voices(slot)%played
    end function progress

    ! Stelle im Klang in Abtastwerten (in einer Schleife ab der Naht wieder von 0); -1, wenn die Kennung nicht gilt.
    ! Endet ein Block genau an der Naht, steht cursor auf der Länge und springt erst im nächsten Block auf 0 (level
    ! liest ihn so); die Stelle nennt dann schon 0. Ohne Schleife bleibt das Ende als Länge stehen, bis die Stimme frei wird.
    pure function offset(self, sounds, handle) result(frames)
        class(mixer), intent(in) :: self
        type(sound_data), intent(in) :: sounds(:)
        integer, intent(in) :: handle
        integer :: frames

        integer :: slot, length

        frames = -1
        slot = self%slot_of(handle)
        if (slot == 0) return
        associate (this => self%voices(slot))
            frames = this%cursor
            if (this%sound > size(sounds)) return
            if (.not. allocated(sounds(this%sound)%samples)) return
            length = size(sounds(this%sound)%samples, 2)
            if (length < 1) return
            if (this%loop) then
                frames = modulo(this%cursor, length)
            else
                ! Eine Stimme mit Tonhöhe kann am Blockende bis zu einem Schritt hinter dem Ende stehen.
                frames = min(this%cursor, length)
            end if
        end associate
    end function offset

    subroutine stop(self, handle)
        class(mixer), intent(inout) :: self
        integer, intent(in) :: handle

        integer :: slot

        slot = self%slot_of(handle)
        if (slot == 0) return
        if (self%voices(slot)%fresh) then
            ! Noch nichts zu hören gewesen: nichts auszublenden.
            call release(self%voices(slot))
        else
            self%voices(slot)%stopping = .true.
        end if
    end subroutine stop

    ! Bricht alle Stimmen ab: Was zu hören war, blendet über einen Block aus, der Rest ist sofort frei.
    subroutine stop_all(self)
        class(mixer), intent(inout) :: self

        integer :: slot

        do slot = 1, MAX_VOICES
            if (self%voices(slot)%sound == 0) cycle
            if (self%voices(slot)%fresh) then
                call release(self%voices(slot))
            else
                self%voices(slot)%stopping = .true.
            end if
        end do
    end subroutine stop_all

    pure function active_count(self) result(active)
        class(mixer), intent(in) :: self
        integer :: active

        active = count(self%voices%sound /= 0 .and. .not. self%voices%stopping)
    end function active_count

    ! Gibt nur einen unbenutzten Klang frei, einschließlich stummer und noch ausblendender Stimmen.
    ! Sein Platz bleibt leer und wird vom Lader nie neu vergeben: Alte Nummern bleiben ungültig.
    function release_sound(self, sounds, index) result(freed)
        class(mixer), intent(in) :: self
        type(sound_data), intent(inout) :: sounds(:)
        integer, intent(in) :: index
        logical :: freed

        freed = .false.
        if (index < 1 .or. index > size(sounds)) return
        if (.not. allocated(sounds(index)%samples)) return
        if (sounds(index)%retained) return
        if (any(self%voices%sound == index)) return
        deallocate (sounds(index)%samples)
        freed = .true.
    end function release_sound

    pure subroutine release(this)
        type(voice), intent(inout) :: this

        this%stage = voice_stage()
        this%pitched = .false.
        this%pitch = 1.0_real64
        this%pitch_goal = 1.0_real64
        this%pitch_step = 0.0_real64
        this%pitch_left = 0
        this%pitch_at = 0
        this%read_position = 0.0_real64
        this%sound = 0
        this%generation = this%generation + 1
    end subroutine release

    ! Verlangt die Tonhöhe factor (0,25 bis 4, geklemmt) für diese Stimme; sie gleitet in seconds dorthin (0 sofort).
    ! Nicht endlich: abgewiesen. Die erste Setzung beginnt an der bisherigen ganzzahligen Stelle; von da an liest die
    ! Stimme gebrochen, auch bei Faktor 1. Angehalten und stumm mitlaufend rücken die Übergänge wie bei der Dämpfung
    ! mit dem Mischen vor; in der Pause stehen sie.
    pure subroutine set_pitch(self, factor, seconds)
        class(voice), intent(inout) :: self
        real(c_float), intent(in) :: factor, seconds

        real(c_float) :: used
        real(real64) :: goal
        integer :: frames

        if (.not. ieee_is_finite(factor)) return
        goal = real(min(max(factor, PITCH_LOWEST), PITCH_HIGHEST), real64)
        if (.not. self%pitched) then
            self%pitched = .true.
            self%read_position = real(self%cursor, real64)
        end if
        used = 0.0_c_float
        if (seconds > 0.0_c_float) used = min(seconds, LONGEST_SECONDS)
        frames = 0
        if (used > 0.0_c_float) frames = max(nint(used * real(MIX_RATE, c_float)), 1)
        self%pitch_goal = goal
        self%pitch_left = 0
        self%pitch_at = 0
        if (frames > 0 .and. goal /= self%pitch) then
            self%pitch_start = self%pitch
            self%pitch_step = (goal - self%pitch) / real(frames, real64)
            self%pitch_left = frames
        else
            self%pitch = goal
        end if
    end subroutine set_pitch

    ! Vor jedem Ausgabe-Abtastwert einer Stimme mit Tonhöhe: Steht die Stelle am Ende? Bei einer Schleife springt sie
    ! dort an den Anfang (looped gesetzt), ohne Schleife ist die Stimme fertig (ok falsch) und es wird nichts hinter
    ! dem Ende gelesen. Am Blockende kann die Stelle bis zu einem Schritt (höchstens 4) hinter der Länge stehen;
    ! `offset` klemmt sie auf die Länge, `level` liest mit min(cursor, Länge).
    pure subroutine pitch_ready(this, length, ok)
        type(voice), intent(inout) :: this
        integer, intent(in) :: length
        logical, intent(out) :: ok

        real(real64) :: span

        ok = .true.
        if (this%read_position < real(length, real64)) return
        if (.not. this%loop) then
            ok = .false.
            return
        end if
        span = real(length, real64)
        do while (this%read_position >= span)
            this%read_position = this%read_position - span
        end do
        this%looped = .true.
    end subroutine pitch_ready

    ! Ein Ausgabe-Abtastwert: Der Faktor gleitet (pitch_at zählt über Blöcke und Stücke hinweg, wie volume_at bei der
    ! Dämpfung) und die Stelle rückt um ihn vor.
    pure subroutine pitch_advance(this)
        type(voice), intent(inout) :: this

        if (this%pitch_left > 0) then
            this%pitch_at = this%pitch_at + 1
            this%pitch_left = this%pitch_left - 1
            if (this%pitch_left == 0) then
                this%pitch = this%pitch_goal
            else
                this%pitch = this%pitch_start + this%pitch_step * real(this%pitch_at, real64)
            end if
        end if
        this%read_position = this%read_position + this%pitch
    end subroutine pitch_advance

    ! Liest bis zu count Ausgabe-Abtastwerte einer Stimme mit Tonhöhe in den festen Zwischenpuffer: linear zwischen
    ! zwei Quellabtastwerten, Mono auf beide Kanäle. Die erste Stelle ist cursor + 1; bei einer Schleife liegt hinter
    ! dem letzten Abtastwert der erste, ohne Schleife hält das Ende den letzten Wert. Faktor 1 bleibt exakt der
    ! Quellwert (keine Multiplikation mit 1, keine negative null): Der Weg ist dann bitgleich dem ganzzahligen.
    pure subroutine read_pitched(this, samples, length, right, out, count, filled)
        type(voice), intent(inout) :: this
        real(c_float), contiguous, intent(in) :: samples(:, :)
        integer, intent(in) :: length, right, count
        real(c_float), intent(out) :: out(:, :)
        integer, intent(out) :: filled

        real(real64) :: weight
        integer :: i, first, second
        logical :: ok

        filled = 0
        do i = 1, count
            call pitch_ready(this, length, ok)
            if (.not. ok) return
            first = int(this%read_position) + 1
            weight = this%read_position - real(first - 1, real64)
            second = first + 1
            if (second > length) second = merge(1, length, this%loop)
            if (weight == 0.0_real64) then
                out(1, i) = samples(1, first)
                out(2, i) = samples(right, first)
            else
                out(1, i) = real(real(samples(1, first), real64) * (1.0_real64 - weight) &
                                 + real(samples(1, second), real64) * weight, c_float)
                out(2, i) = real(real(samples(right, first), real64) * (1.0_real64 - weight) &
                                 + real(samples(right, second), real64) * weight, c_float)
            end if
            call pitch_advance(this)
            filled = i
        end do
    end subroutine read_pitched

    ! Stumm mitlaufende Stimme: dieselben Schritte wie read_pitched, ohne Signal zu lesen. Damit stimmen Stelle,
    ! Schleifennaht und Ende mit dem überein, was zu hören wäre.
    pure subroutine advance_pitched(this, length, steps)
        type(voice), intent(inout) :: this
        integer, intent(in) :: length, steps

        integer :: i
        logical :: ok

        do i = 1, steps
            call pitch_ready(this, length, ok)
            if (.not. ok) return
            call pitch_advance(this)
        end do
    end subroutine advance_pitched

    ! Pegel der Stimme mit dieser Kennung: der Effektivwert der letzten seconds Sekunden ihres Klangs (höchstens
    ! LEVEL_FRAMES Abtastwerte, über beide Kanäle), gemessen am Klang selbst, vor Lautstärke, Entfernung und Lage; ohne Ausgleich 0,
    ! wenn es die Stimme nicht mehr gibt. Ohne Ausgleich bis zum Lesezeiger gelesen: Das kostet nur, wenn jemand
    ! fragt, gilt genauso für Stimmen, die stumm mitlaufen, und ist in festen Schritten in jedem Lauf dasselbe. Vor
    ! dem Anfang des Klangs war Stille; in einer Schleife zählt nach dem ersten Durchgang ihr Ende.
    ! Der Effektivwert und nicht die Spitze: Er folgt der gehörten Lautstärke und hängt nicht daran, wo im Fenster
    ! die Wellenberge liegen. Das Fenster soll dafür mindestens zwei Schwingungen des tiefsten Tons fassen (30 ms
    ! für eine Stimme ab 70 Hz), sonst schwankt der Wert im Takt der Tonhöhe.
    ! Mit Ausgleich stattdessen den zeitlich versetzten Energiering lesen, auch kurz nach Ende/Stop.
    pure function level(self, sounds, handle, seconds) result(effective)
        class(mixer), intent(in) :: self
        type(sound_data), intent(in) :: sounds(:)
        integer, intent(in) :: handle
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective

        integer :: slot, frames, window, last, first
        real(c_float) :: squares

        effective = 0.0_c_float
        if (level_delay() > 0.0_c_float) then
            if (handle < 0) return
            slot = modulo(handle, MAX_VOICES) + 1
            if (self%level_handles(slot) == handle) effective = self%levels(slot)%read(seconds)
            return
        end if
        slot = self%slot_of(handle)
        if (slot == 0) return
        associate (this => self%voices(slot))
            if (this%sound > size(sounds)) return
            ! Angehalten und ausgeblendet: Es klingt nichts.
            if (this%paused .and. all(this%gain == 0.0_c_float)) return
            if (.not. allocated(sounds(this%sound)%samples)) return
            frames = size(sounds(this%sound)%samples, 2)
            if (frames == 0) return
            window = LEVEL_FRAMES
            if (seconds < real(LEVEL_FRAMES, c_float) / real(MIX_RATE, c_float)) then
                window = max(nint(seconds * real(MIX_RATE, c_float)), 1)
            end if
            window = min(window, frames)
            last = min(this%cursor, frames)
            first = last - window + 1
            squares = 0.0_c_float
            if (last >= 1) squares = square_sum(sounds(this%sound)%samples(:, max(first, 1):last))
            if (first < 1 .and. this%looped) then
                squares = squares + square_sum(sounds(this%sound)%samples(:, frames + first:frames))
            end if
            effective = sqrt(squares / real(2 * window, c_float))
        end associate
    end function level

    ! Summe der Quadrate aller Abtastwerte beider Kanäle.
    pure function square_sum(samples) result(total)
        real(c_float), contiguous, intent(in) :: samples(:, :)
        real(c_float) :: total

        integer :: i, right

        right = min(2, size(samples, 1))
        total = 0.0_c_float
        do i = 1, size(samples, 2)
            total = total + samples(1, i) * samples(1, i) + samples(right, i) * samples(right, i)
        end do
    end function square_sum

    ! Lautstärke links und rechts, auf die eine Stimme zusteuert.
    pure function voice_gains(this, listener, master) result(gain)
        type(voice), intent(in) :: this
        type(listener_view), intent(in) :: listener
        real(c_float), intent(in) :: master
        real(c_float) :: gain(2)

        ! Ganz zur Seite gedreht bliebe ein Ohr stumm; das klingt über Kopfhörer unnatürlich.
        real(c_float), parameter :: WIDEST = 0.85_c_float
        real(c_float), parameter :: QUARTER_TURN = atan(1.0_c_float)
        real(c_float) :: offset(3), distance, level, side, near

        level = this%volume * master
        if (.not. this%spatial) then
            gain = level
            return
        end if

        offset = this%position - listener%position
        distance = norm2(offset)
        if (distance >= this%maximum) then
            gain = 0.0_c_float
            return
        end if
        if (this%falloff == FALLOFF_LINEAR) then
            if (distance > this%reference) &
                level = level * (this%maximum - distance) / (this%maximum - this%reference)
        else
            near = max(this%reference, 0.01_c_float)
            if (distance > near) level = level * near / distance * (this%maximum - distance) / (this%maximum - near)
        end if
        side = 0.0_c_float
        if (distance > 1.0e-4_c_float) side = WIDEST * dot_product(offset, listener%right) / distance
        ! Gleiche Leistung in jeder Lage; in der Mitte beide Seiten mit vollem Pegel.
        gain(1) = level * sqrt(2.0_c_float) * cos((side + 1.0_c_float) * QUARTER_TURN)
        gain(2) = level * sqrt(2.0_c_float) * sin((side + 1.0_c_float) * QUARTER_TURN)
    end function voice_gains

    ! Mischt die nächsten size(output, 2) Abtastwerte aller Stimmen nach output (2, Anzahl) und rückt die Stimmen
    ! entsprechend vor. Die Lautstärke jeder Stimme geht über den Block geradlinig vom alten auf den neuen Wert
    ! über; ein Sprung wäre als Knacken zu hören. Verklungene Stimmen werden frei.
    subroutine mix(self, sounds, listener, output)
        class(mixer), intent(inout) :: self
        type(sound_data), intent(in) :: sounds(:)
        type(listener_view), intent(in) :: listener
        real(c_float), contiguous, intent(out) :: output(:, :)

        real(c_float) :: target(2), start(2), slope(2), segment_gain(2)
        integer, parameter :: FILTER_CHUNK = 128
        real(c_float) :: filtered(2, FILTER_CHUNK)
        integer :: slot, total, done, count, frames, j, right, filled
        logical :: heard(MAX_VOICES)

        total = size(output, 2)
        output = 0.0_c_float
        if (total == 0) return
        if (level_delay() > 0.0_c_float) call remember_levels(self, sounds, total)
        call choose_heard(self, listener, heard)

        do slot = 1, MAX_VOICES
            associate (this => self%voices(slot))
                if (this%sound == 0) cycle
                if (this%sound > size(sounds)) then
                    call release(this)
                    cycle
                end if
                frames = 0
                if (allocated(sounds(this%sound)%samples)) frames = size(sounds(this%sound)%samples, 2)
                if (frames == 0) then
                    call release(this)
                    cycle
                end if

                target = 0.0_c_float
                if (heard(slot)) target = voice_gains(this, listener, self%master)
                if (this%paused .and. all(this%gain == 0.0_c_float)) then
                    ! Angehalten und schon ausgeblendet (oder nie gemischt): Der Lesezeiger steht, fresh bleibt.
                    call this%stage%suspend()
                    if (this%stopping) call release(this)
                    cycle
                end if
                if (.not. heard(slot) .and. all(this%gain == 0.0_c_float)) then
                    ! Stumm: nichts zu mischen, auch nichts auszublenden; die Stimme läuft nur weiter.
                    call this%stage%suspend()
                    this%fresh = .false.
                    if (this%stopping) then
                        call release(this)
                    else if (this%pitched) then
                        ! Die Stelle rückt um die Summe der Faktoren vor; Schleife und Ende wie beim Hören.
                        call advance_pitched(this, frames, total)
                        this%cursor = int(this%read_position)
                        this%played = this%played + total
                        if (.not. this%loop .and. this%read_position >= real(frames, real64)) call release(this)
                    else if (this%loop) then
                        if (this%cursor + total >= frames) this%looped = .true.
                        this%cursor = modulo(this%cursor + total, frames)
                        this%played = this%played + total
                    else
                        this%cursor = this%cursor + total
                        this%played = this%played + total
                        if (this%cursor >= frames) call release(this)
                    end if
                    cycle
                end if
                start = merge(target, this%gain, this%fresh)
                slope = (target - start) / real(total, c_float)
                this%fresh = .false.
                this%gain = target

                done = 0
                if (this%pitched) then
                    ! Gebrochene Stelle, linear zwischen zwei Quellabtastwerten. Der Zwischenpuffer ist fest wie beim
                    ! Filterweg; die Leseschleife ist seriell (jeder Wert hängt an der Stelle), Filter und Summe danach
                    ! gehen wie dort über den Puffer. filled < count heißt: ohne Schleife am Ende angekommen.
                    do while (done < total)
                        count = min(total - done, FILTER_CHUNK)
                        right = min(2, size(sounds(this%sound)%samples, 1))
                        call read_pitched(this, sounds(this%sound)%samples, frames, right, filtered, count, filled)
                        if (filled > 0) then
                            if (.not. this%stage%idle()) call this%stage%process_voice(filtered(:, :filled))
                            segment_gain = start + slope * real(done, c_float)
                            call add_kernel(filtered(:, :filled), output(:, done + 1:done + filled), &
                                            segment_gain, slope, this%spatial)
                            this%cursor = int(this%read_position)
                            this%played = this%played + filled
                            done = done + filled
                        end if
                        if (filled < count) then
                            ! Ende ohne Schleife: Die Stelle hat die Länge erreicht, nichts dahinter wird gelesen.
                            call release(this)
                            exit
                        end if
                    end do
                else
                    do while (done < total)
                        if (this%cursor >= frames) then
                            if (.not. this%loop) then
                                call release(this)
                                exit
                            end if
                            this%cursor = 0
                            this%looped = .true.
                        end if
                        count = min(frames - this%cursor, total - done)
                        if (this%stage%idle()) then
                            call add_kernel(sounds(this%sound)%samples(:, this%cursor + 1:this%cursor + count), &
                                            output(:, done + 1:done + count), start + slope * real(done, c_float), slope, &
                                            this%spatial)
                        else
                            count = min(count, FILTER_CHUNK)
                            right = min(2, size(sounds(this%sound)%samples, 1))
                            ! Mono ausdrücklich auf beide Kanäle verteilen; add_kernel behält seine Rechenfolge.
                            do concurrent (j = 1:count)
                                filtered(1, j) = sounds(this%sound)%samples(1, this%cursor + j)
                                filtered(2, j) = sounds(this%sound)%samples(right, this%cursor + j)
                            end do
                            call this%stage%process_voice(filtered(:, :count))
                            segment_gain = start + slope * real(done, c_float)
                            call add_kernel(filtered(:, :count), output(:, done + 1:done + count), &
                                            segment_gain, slope, this%spatial)
                        end if
                        this%cursor = this%cursor + count
                        this%played = this%played + count
                        done = done + count
                    end do
                end if
                if (this%stopping .and. this%sound /= 0) call release(this)
            end associate
        end do

        call limit_kernel(output)
    end subroutine mix

    ! Nur mit eingeschaltetem Ausgleich: Rohenergie speichern, auch für stumm mitlaufende Stimmen.
    ! Beendete Kennungen behalten ihren Ausklang bis zur Wiedervergabe des Platzes.
    subroutine remember_levels(self, sounds, frames)
        class(mixer), intent(inout) :: self
        type(sound_data), intent(in) :: sounds(:)
        integer, intent(in) :: frames
        integer :: slot, handle, sound

        do slot = 1, MAX_VOICES
            associate (this => self%voices(slot))
                sound = this%sound
                if (sound > 0 .and. sound <= size(sounds)) then
                    handle = slot - 1 + this%generation * MAX_VOICES
                    if (self%level_handles(slot) /= handle) then
                        call self%levels(slot)%reset()
                        self%level_handles(slot) = handle
                    end if
                    if (.not. this%stopping .and. .not. (this%paused .and. all(this%gain == 0.0_c_float))) then
                        if (allocated(sounds(sound)%samples)) then
                            call self%levels(slot)%push(sounds(sound)%samples, frames, this%cursor, this%loop)
                            cycle
                        end if
                    end if
                end if
                if (self%level_handles(slot) >= 0) call self%levels(slot)%silence(frames)
            end associate
        end do
    end subroutine remember_levels

    ! Wählt die Stimmen, die in diesem Block zu hören sind: die MAX_HEARD mit dem höchsten Pegel am Hörer; bei
    ! gleichem Pegel die mit dem kleineren Platz, damit jeder Lauf dasselbe ergibt. Wer am Hörer keinen Pegel hat
    ! (außer Reichweite, Lautstärke 0), abgebrochen oder angehalten ist, zählt nicht.
    pure subroutine choose_heard(self, listener, heard)
        type(mixer), intent(in) :: self
        type(listener_view), intent(in) :: listener
        logical, intent(out) :: heard(MAX_VOICES)

        real(c_float) :: level(MAX_VOICES), least
        integer :: slot, chosen, weakest

        heard = .false.
        chosen = 0
        do slot = 1, MAX_VOICES
            level(slot) = 0.0_c_float
            if (self%voices(slot)%sound == 0 .or. self%voices(slot)%stopping .or. self%voices(slot)%paused) cycle
            level(slot) = maxval(voice_gains(self%voices(slot), listener, self%master))
            ! Auch NaN zählt nicht (der Vergleich ist dann falsch).
            if (.not. (level(slot) > 0.0_c_float)) cycle
            heard(slot) = .true.
            chosen = chosen + 1
        end do
        ! Zu viele: die leiseste streichen, bis es passt; von gleich leisen die mit dem größten Platz. Die Suche
        ! beginnt beim ersten gewählten Platz (von oben), nicht bei einer Schranke: Ein Pegel +Inf läge nie unter ihr.
        do while (chosen > MAX_HEARD)
            weakest = 0
            do slot = MAX_VOICES, 1, -1
                if (.not. heard(slot)) cycle
                if (weakest == 0) then
                    weakest = slot
                    least = level(slot)
                else if (level(slot) < least) then
                    least = level(slot)
                    weakest = slot
                end if
            end do
            heard(weakest) = .false.
            chosen = chosen - 1
        end do
    end subroutine choose_heard

    ! Addiert source mit einer Lautstärke, die bei gain beginnt und pro Abtastwert um slope wächst. Räumliche
    ! Stimmen geben die Mitte aus linkem und rechtem Kanal auf beide Seiten.
    pure subroutine add_kernel(source, output, gain, slope, spatial)
        real(c_float), contiguous, intent(in) :: source(:, :)
        real(c_float), contiguous, intent(inout) :: output(:, :)
        real(c_float), intent(in) :: gain(2), slope(2)
        logical, intent(in) :: spatial

        integer :: i, right

        ! Kanalindex einmal je Aufruf; die Schleife und ihre Rechenfolge bleiben gleich.
        right = min(2, size(source, 1))
        if (spatial) then
            do concurrent (i = 1:size(source, 2))
                output(1, i) = output(1, i) + 0.5_c_float * (source(1, i) + source(right, i)) &
                               * (gain(1) + slope(1) * real(i - 1, c_float))
                output(2, i) = output(2, i) + 0.5_c_float * (source(1, i) + source(right, i)) &
                               * (gain(2) + slope(2) * real(i - 1, c_float))
            end do
        else
            do concurrent (i = 1:size(source, 2))
                output(1, i) = output(1, i) + source(1, i) * (gain(1) + slope(1) * real(i - 1, c_float))
                output(2, i) = output(2, i) + source(right, i) * (gain(2) + slope(2) * real(i - 1, c_float))
            end do
        end if
    end subroutine add_kernel

    ! Hält die Summe im Bereich, den das Audiogerät darstellen kann.
    pure subroutine limit_kernel(output)
        real(c_float), contiguous, intent(inout) :: output(:, :)

        integer :: i

        do concurrent (i = 1:size(output, 2))
            output(1, i) = min(max(output(1, i), -1.0_c_float), 1.0_c_float)
            output(2, i) = min(max(output(2, i), -1.0_c_float), 1.0_c_float)
        end do
    end subroutine limit_kernel

end module audio_mixer
