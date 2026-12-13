! Area: audio
! Modultest für audio_mixer: Stimmen vergeben, Lautstärke, Schleife, Ende, räumliche Lage und Entfernung, weiche
! Übergänge der Lautstärke; Anhalten und Fortsetzen einer Stimme, Tonhöhe, Tiefpass je Stimme.
program audio_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_positive_inf, ieee_quiet_nan
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use :: audio_mixer
    use :: audio_sum, only: lowpass_response
    implicit none

    type(mixer) :: mix
    type(sound_data) :: sounds(2)
    type(listener_view) :: listener
    type(voice) :: probe
    real(c_float) :: output(2, 8), gain(2)
    integer :: failures, first, second, i, handles(MAX_VOICES), many(40), near(MAX_HEARD), heard_now
    type(mixer) :: few
    real(c_float) :: wanted(2, 8)

    failures = 0
    ! Klang 1: vier Abtastwerte, links 1, 2, 3, 4 Zehntel, rechts das Negative. Klang 2: sechs mal 0,5 auf beiden Seiten.
    allocate (sounds(1)%samples(2, 4), sounds(2)%samples(2, 6))
    sounds(1)%samples(1, :) = [0.1, 0.2, 0.3, 0.4]
    sounds(1)%samples(2, :) = -sounds(1)%samples(1, :)
    sounds(2)%samples = 0.5_c_float

    first = mix%play(1, 0.5_c_float, .false.)
    call check("erste Stimme bekommt die Kennung 0", first == 0 .and. mix%active_count() == 1)
    call mix%mix(sounds, listener, output)
    call check("halbe Lautstärke, links und rechts getrennt", close_to(output(1, 1:4), [0.05, 0.1, 0.15, 0.2]) .and. &
               close_to(output(2, 1:4), [-0.05, -0.1, -0.15, -0.2]))
    call check("nach dem Ende des Klangs Stille", all(output(:, 5:8) == 0.0_c_float))
    call check("verklungene Stimme ist frei, ihre Kennung ungültig", mix%active_count() == 0 .and. mix%slot_of(first) == 0)

    second = mix%play(1, 1.0_c_float, .true.)
    call check("neue Stimme auf altem Platz hat eine andere Kennung", second /= first .and. mix%slot_of(second) == 1)
    call mix%mix(sounds, listener, output)
    call check("Schleife beginnt ohne Lücke von vorn", close_to(output(1, :), [0.1, 0.2, 0.3, 0.4, 0.1, 0.2, 0.3, 0.4]))
    call mix%mix(sounds, listener, output(:, 1:2))
    call mix%mix(sounds, listener, output(:, 3:8))
    call check("Schleife über Blockgrenzen hinweg", close_to(output(1, :), [0.1, 0.2, 0.3, 0.4, 0.1, 0.2, 0.3, 0.4]))
    call mix%stop(second)
    call mix%stop(second)
    call check("Anhalten macht die Kennung ungültig, zweimal schadet nicht", mix%active_count() == 0 .and. &
               mix%slot_of(second) == 0)
    call mix%mix(sounds, listener, output)
    call check("abgebrochene Stimme blendet über einen Block aus", close_to(output(1, 1:2), [0.1, 0.175]) .and. &
               abs(output(1, 8)) < 0.06_c_float .and. output(1, 8) > 0.0_c_float)
    call mix%mix(sounds, listener, output)
    first = mix%play(2, 0.0_c_float, .false.)
    call check("danach ist sie verstummt und ihr Platz frei", all(output == 0.0_c_float) .and. mix%slot_of(first) == 1)
    call mix%mix(sounds, listener, output)

    ! Zwei Stimmen zugleich werden addiert; zu laute Summen werden begrenzt.
    first = mix%play(2, 1.0_c_float, .false.)
    second = mix%play(2, 0.5_c_float, .false.)
    call mix%mix(sounds, listener, output)
    call check("Stimmen addieren sich", close_to(output(1, 1:6), [0.75, 0.75, 0.75, 0.75, 0.75, 0.75]))
    first = mix%play(2, 2.0_c_float, .false.)
    second = mix%play(2, 2.0_c_float, .false.)
    call mix%mix(sounds, listener, output)
    call check("Summe über 1 wird begrenzt", close_to(output(1, 1:6), [1.0, 1.0, 1.0, 1.0, 1.0, 1.0]))

    ! Geänderte Lautstärke wirkt nicht schlagartig, sondern über den Block verteilt.
    first = mix%play(2, 1.0_c_float, .true.)
    call mix%mix(sounds, listener, output)
    mix%voices(mix%slot_of(first))%volume = 0.0_c_float
    call mix%mix(sounds, listener, output)
    call check("Lautstärke fällt gleichmäßig über den Block", close_to(output(1, 1:3), [0.5, 0.4375, 0.375]) .and. &
               output(1, 8) > 0.0_c_float)
    call mix%mix(sounds, listener, output)
    call check("danach ist die Stimme stumm", all(output == 0.0_c_float))
    call mix%stop(first)
    mix%master = 0.5_c_float
    first = mix%play(2, 1.0_c_float, .false.)
    call mix%mix(sounds, listener, output)
    call check("Gesamtlautstärke wirkt auf alle Stimmen", close_to(output(1, 1:2), [0.25, 0.25]))
    mix%master = 1.0_c_float

    ! Räumliche Stimmen: Hörer im Ursprung, rechts ist +x.
    probe%spatial = .true.
    probe%reference = 2.0_c_float
    probe%maximum = 10.0_c_float
    probe%position = [0.0_c_float, 0.0_c_float, -1.0_c_float]
    gain = voice_gains(probe, listener, 1.0_c_float)
    call check("geradeaus und nah: beide Seiten voll", close_to(gain, [1.0, 1.0]))
    probe%position = [1.5_c_float, 0.0_c_float, 0.0_c_float]
    gain = voice_gains(probe, listener, 1.0_c_float)
    call check("rechts ist rechts lauter, links nicht stumm", gain(2) > 2.0_c_float * gain(1) .and. gain(1) > 0.05_c_float)
    call check("gleiche Leistung in jeder Lage", abs(sum(gain**2) - 2.0_c_float) < 1.0e-4_c_float)
    probe%position = [-1.5_c_float, 0.0_c_float, 0.0_c_float]
    call check("links gespiegelt", close_to(voice_gains(probe, listener, 1.0_c_float), [gain(2), gain(1)]))
    probe%position = [0.0_c_float, 0.0_c_float, -4.0_c_float]
    gain = voice_gains(probe, listener, 1.0_c_float)
    ! Doppelte Bezugsentfernung: halber Pegel, dazu der Anteil der verbleibenden Strecke bis zum Verklingen (6 von 8).
    call check("leiser mit der Entfernung", close_to(gain, [0.375, 0.375]))
    probe%position = [0.0_c_float, 0.0_c_float, -10.0_c_float]
    call check("an der Hörgrenze stumm", all(voice_gains(probe, listener, 1.0_c_float) == 0.0_c_float))
    listener%position = [0.0_c_float, 0.0_c_float, -9.0_c_float]
    call check("der Hörer kann hingehen", close_to(voice_gains(probe, listener, 1.0_c_float), [1.0, 1.0]))
    listener%position = 0.0_c_float
    listener%right = [0.0_c_float, 0.0_c_float, -1.0_c_float]
    probe%position = [0.0_c_float, 0.0_c_float, -1.5_c_float]
    gain = voice_gains(probe, listener, 1.0_c_float)
    call check("dreht sich der Hörer, wandert der Klang", gain(2) > 2.0_c_float * gain(1))

    ! Räumliche Stimmen geben die Mitte beider Kanäle aus: Klang 1 hebt sich dabei auf.
    listener = listener_view()
    call mix%stop(first)
    first = mix%play(1, 1.0_c_float, .false.)
    mix%voices(mix%slot_of(first))%spatial = .true.
    call mix%mix(sounds, listener, output)
    call check("räumlich: Mitte aus links und rechts", all(abs(output) < 1.0e-6_c_float))

    do i = 1, MAX_VOICES
        handles(i) = mix%play(2, 0.01_c_float, .true.)
    end do
    call check("alle Stimmen lassen sich belegen", all(handles >= 0) .and. mix%active_count() == MAX_VOICES)
    call check("ist keine frei, gibt es -1", mix%play(2, 1.0_c_float, .false.) == -1)
    call check("unbekannter Klang gibt -1", mix%play(0, 1.0_c_float, .false.) == -1)

    ! Mehr Stimmen, als zu hören sind: 40 leise Schleifen in wachsender Entfernung (leise, damit die Summe nicht an
    ! die Grenze stößt und der Vergleich etwas sagt). Zu hören sind die 32 nächsten, bitgleich
    ! mit einem Mischer, der nur diese hat; die acht fernen laufen stumm mit.
    mix = mixer()
    few = mixer()
    listener = listener_view()
    do i = 1, 40
        many(i) = mix%play(2, 0.1_c_float, .true.)
        call place(mix, many(i), real(2 + i, c_float))
        if (i <= MAX_HEARD) then
            near(i) = few%play(2, 0.1_c_float, .true.)
            call place(few, near(i), real(2 + i, c_float))
        end if
    end do
    call mix%mix(sounds, listener, output)
    call few%mix(sounds, listener, wanted)
    call check("zu hören sind genau die nächsten Stimmen", all(output == wanted) .and. maxval(abs(output)) > 0.05_c_float &
               .and. maxval(abs(output)) < 0.9_c_float)
    call check("die fernen sind stumm und laufen doch weiter", all(mix%voices(mix%slot_of(many(40)))%gain == 0.0_c_float) &
               .and. mix%voices(mix%slot_of(many(40)))%cursor == modulo(8, 6))
    ! Der Hörer geht ans andere Ende: Jetzt sind die fernen die nächsten. Der Tausch geht über einen Block, die neue
    ! Stimme beginnt bei null, die alte endet dort.
    listener%position = [0.0_c_float, 0.0_c_float, 44.0_c_float]
    call mix%mix(sounds, listener, output)
    call check("rückt der Hörer, tauschen die Stimmen", all(mix%voices(mix%slot_of(many(40)))%gain > 0.0_c_float) &
               .and. all(mix%voices(mix%slot_of(many(1)))%gain == 0.0_c_float))
    call check("der Tausch beginnt ohne Sprung beim Pegel davor", maxval(abs(output(:, 1) - wanted(:, 8))) < 1.0e-5_c_float &
               .and. maxval(abs(output(:, 8) - wanted(:, 8))) > 1.0e-3_c_float)
    heard_now = 0
    do i = 1, 40
        if (any(mix%voices(mix%slot_of(many(i)))%gain > 0.0_c_float)) heard_now = heard_now + 1
    end do
    call check("und es bleiben so viele zu hören wie erlaubt", heard_now == MAX_HEARD)
    ! Ein einzelner Klang, der stumm bleibt (außer Reichweite), endet trotzdem nach seiner Länge.
    first = mix%play(1, 1.0_c_float, .false.)
    call place(mix, first, 500.0_c_float)
    call mix%mix(sounds, listener, output)
    call check("ein stummer Klang ohne Schleife endet nach seiner Länge", mix%slot_of(first) == 0)

    call check_infinite_master(sounds)

    call check_mono_and_release()

    call check_voice_pause()

    call check_pitch()

    call check_voice_lowpass()

    if (failures > 0) then
        print '(a, i0, a)', "audio_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "audio_check: alle Prüfungen bestanden"

contains

    ! Gesamtlautstärke +Inf (über die API abgewiesen, hier direkt gesetzt): Alle Pegel sind +Inf, keiner liegt unter
    ! einer Schranke. Die Wahl der Hörbaren muss trotzdem genau MAX_HEARD Stimmen behalten, ohne außerhalb ihrer
    ! Felder zu schreiben; NaN zählt als nicht hörbar. Der Mischer liegt auf dem Haufen: Ein weiterer auf dem Stapel
    ! sprengte im Profil sanitize den Stapel des Hauptprogramms.
    subroutine check_infinite_master(sounds)
        type(sound_data), intent(in) :: sounds(:)

        type(mixer), allocatable :: loud
        type(listener_view) :: here
        real(c_float) :: block(2, 8)
        integer :: k, audible, voices(MAX_HEARD + 1)

        allocate (loud)
        here = listener_view()
        do k = 1, MAX_HEARD + 1
            voices(k) = loud%play(2, 1.0_c_float, .true.)
        end do
        loud%master = ieee_value(1.0_c_float, ieee_positive_inf)
        call loud%mix(sounds, here, block)
        audible = 0
        do k = 1, MAX_HEARD + 1
            if (any(loud%voices(loud%slot_of(voices(k)))%gain > 0.0_c_float)) audible = audible + 1
        end do
        call check("Pegel +Inf: genau so viele zu hören wie erlaubt", audible == MAX_HEARD)
        loud%master = ieee_value(1.0_c_float, ieee_quiet_nan)
        call loud%mix(sounds, here, block)
        call check("Pegel NaN: der Mischer läuft weiter", loud%active_count() == MAX_HEARD + 1)
    end subroutine check_infinite_master

    subroutine check_mono_and_release()
        type(sound_data) :: mono(2), stereo(2)
        type(mixer) :: one, two
        type(listener_view) :: ear
        real(c_float) :: a(2, 8), b(2, 8), la, lb
        integer :: h1, h2, round, mode
        logical :: freed

        allocate (mono(1)%samples(1, 7), stereo(1)%samples(2, 7))
        mono(1)%samples(1, :) = [0.1_c_float, -0.27_c_float, 0.0_c_float, -0.0_c_float, &
                                0.33_c_float, 0.7_c_float, -0.09_c_float]
        stereo(1)%samples(1, :) = mono(1)%samples(1, :)
        stereo(1)%samples(2, :) = mono(1)%samples(1, :)
        do mode = 1, 3
            one = mixer()
            two = mixer()
            h1 = one%play(1, 0.31_c_float, .true.)
            h2 = two%play(1, 0.31_c_float, .true.)
            if (mode == 2) then
                one%voices(1)%spatial = .true.
                one%voices(1)%position = [3.0_c_float, 1.0_c_float, -4.0_c_float]
                two%voices(1) = one%voices(1)
            end if
            if (mode == 3) then
                one%voices(1)%volume = 0.0_c_float
                two%voices(1)%volume = 0.0_c_float
            end if
            do round = 1, 4
                call one%mix(mono, ear, a)
                call two%mix(stereo, ear, b)
                call check("Mono und Stereo mischen bitgleich, auch räumlich und stumm", &
                           all(transfer(a, [0_int32], size(a)) == transfer(b, [0_int32], size(b))))
                la = one%level(mono, h1, 0.03_c_float)
                lb = two%level(stereo, h2, 0.03_c_float)
                call check("Mono-Pegel bitgleich, auch über die Schleifennaht und stumm", &
                           transfer(la, 0_int32) == transfer(lb, 0_int32))
                one%voices(1)%volume = 0.17_c_float
                two%voices(1)%volume = 0.17_c_float
            end do
            freed = one%release_sound(mono, 1)
            call check("laufende Stimme verhindert Freigabe", .not. freed .and. allocated(mono(1)%samples))
            call one%stop(h1)
            freed = one%release_sound(mono, 1)
            call check("auch ausblendende Stimme verhindert Freigabe", .not. freed)
            call one%mix(mono, ear, a)
        end do
        mono(1)%retained = .true.
        freed = one%release_sound(mono, 1)
        call check("geöffnetes Video hält Klang auch ohne Stimme", .not. freed)
        mono(1)%retained = .false.
        freed = one%release_sound(mono, 1)
        call check("nach dem Ausblenden ist der Klangspeicher frei", freed .and. .not. allocated(mono(1)%samples))
        freed = one%release_sound(mono, 1)
        call check("zweite Freigabe und unbekannte Nummer sind harmlos", .not. freed)
        freed = one%release_sound(mono, 0)
        call check("Nummer null wird nicht freigegeben", .not. freed)
        ! Wiederladen verwendet einen neuen Platz; eine Stimme mit alter Nummer hört keinen neuen Klang.
        allocate (mono(2)%samples(1, 7))
        mono(2)%samples = 0.25_c_float
        one = mixer()
        h1 = one%play(1, 1.0_c_float, .false.)
        call one%mix(mono, ear, a)
        call check("alte Klangnummer zeigt nicht auf den neuen Klang", all(a == 0.0_c_float) .and. one%slot_of(h1) == 0)
        h2 = one%play(2, 1.0_c_float, .false.)
        call one%mix(mono, ear, a)
        call check("wieder geladener Klang auf neuer Nummer spielt", all(a(:, :7) == 0.25_c_float))
    end subroutine check_mono_and_release

    ! Anhalten und Fortsetzen einer Stimme: Klang 1 (Schleife) klingt nur links, Klang 2 nur rechts; so trennt die
    ! Ausgabe beide Stimmen Bit für Bit. Verglichen wird mit Mischern ohne Pause, die an derselben Stelle weiterspielen.
    subroutine check_voice_pause()
        integer, parameter :: BLOCK = 8, LOOP_FRAMES = 37
        type(sound_data) :: clips(2)
        type(mixer), allocatable :: paused, reference, only_b
        type(listener_view) :: ear
        real(c_float) :: out(2, BLOCK), want(2, BLOCK), b_only(2, BLOCK)
        integer :: a, b, a_ref, b_ref, step, k
        logical :: same_b, silent, steady

        allocate (paused, reference, only_b)
        allocate (clips(1)%samples(2, LOOP_FRAMES), clips(2)%samples(2, 100))
        clips(1)%samples(1, :) = [(0.01_c_float * real(k, c_float), k = 1, LOOP_FRAMES)]
        clips(1)%samples(2, :) = 0.0_c_float
        clips(2)%samples(1, :) = 0.0_c_float
        clips(2)%samples(2, :) = [(-0.003_c_float * real(k, c_float), k = 1, 100)]
        a = paused%play(1, 1.0_c_float, .true.)
        b = paused%play(2, 0.5_c_float, .true.)
        a_ref = reference%play(1, 1.0_c_float, .true.)
        b_ref = only_b%play(2, 0.5_c_float, .true.)
        call check("Pause: vor dem ersten Block Fortschritt 0", paused%progress(a) == 0_int64 .and. b_ref >= 0)
        same_b = .true.
        do step = 1, 3
            call paused%mix(clips, ear, out)
            call reference%mix(clips, ear, want)
            call only_b%mix(clips, ear, b_only)
            same_b = same_b .and. all(out(2, :) == b_only(2, :))
        end do
        call check("Pause: vor dem Anhalten wie ohne, drei Blöcke Fortschritt", all(out(1, :) == want(1, :)) .and. &
                   paused%progress(a) == 3 * BLOCK)
        call check("Pause: anhalten gelingt, Kennung bleibt belegt", paused%pause_voice(a) .and. &
                   paused%state(a) == VOICE_PAUSED .and. paused%slot_of(a) > 0)
        ! Ausblendblock: Die Stimme klingt noch und rückt um ihn vor.
        call paused%mix(clips, ear, out)
        call reference%mix(clips, ear, want)
        call only_b%mix(clips, ear, b_only)
        same_b = same_b .and. all(out(2, :) == b_only(2, :))
        call check("Pause: Ausblendblock beginnt wie ohne Pause und wird leiser", out(1, 1) == want(1, 1) .and. &
                   abs(out(1, BLOCK)) < abs(want(1, BLOCK)) .and. paused%progress(a) == 4 * BLOCK)
        silent = .true.
        steady = .true.
        do step = 1, 5
            call paused%mix(clips, ear, out)
            call only_b%mix(clips, ear, b_only)
            same_b = same_b .and. all(out(2, :) == b_only(2, :))
            silent = silent .and. all(out(1, :) == 0.0_c_float)
            steady = steady .and. paused%progress(a) == 4 * BLOCK .and. paused%offset(clips, a) == 4 * BLOCK
        end do
        call check("Pause: angehalten still, Fortschritt steht", silent .and. steady)
        call check("Pause: angehaltene Stimme hält ihren Klang", .not. paused%release_sound(clips, 1))
        call check("Pause: fortsetzen gelingt", paused%resume_voice(a) .and. paused%state(a) == VOICE_PLAYING)
        ! Einblendblock, danach Bit für Bit wie die Stimme ohne Pause ab derselben Stelle (über die Naht bei 37).
        call paused%mix(clips, ear, out)
        call reference%mix(clips, ear, want)
        call only_b%mix(clips, ear, b_only)
        same_b = same_b .and. all(out(2, :) == b_only(2, :))
        call check("Pause: Einblendblock wird lauter", out(1, 1) == 0.0_c_float .and. out(1, BLOCK) > 0.0_c_float)
        steady = .true.
        do step = 1, 6
            call paused%mix(clips, ear, out)
            call reference%mix(clips, ear, want)
            call only_b%mix(clips, ear, b_only)
            same_b = same_b .and. all(out(2, :) == b_only(2, :))
            steady = steady .and. all(out(1, :) == want(1, :)) .and. paused%progress(a) == reference%progress(a_ref) &
                     .and. paused%offset(clips, a) == reference%offset(clips, a_ref)
        end do
        call check("Pause: fortgesetzt an derselben Stelle, auch über die Schleifennaht", steady .and. &
                   paused%progress(a) == 11 * BLOCK .and. paused%offset(clips, a) == modulo(11 * BLOCK, LOOP_FRAMES))
        call check("Pause: die andere Stimme lief unverändert weiter", same_b .and. paused%progress(b) == 16 * BLOCK)

    end subroutine check_voice_pause

    ! Tonhöhe: Faktor 1 ergibt Bit für Bit dasselbe wie gar kein Aufruf; Faktor 2 verdoppelt die Frequenz
    ! (Nulldurchgänge eines 300-Hz-Tons) und halbiert die Dauer eines Klangs ohne Schleife.
    subroutine check_pitch()
        integer, parameter :: BLOCK = 64, FRAMES = 4800
        real(real64), parameter :: TAU = 2.0_real64 * acos(-1.0_real64)
        type(sound_data) :: clips(2)
        type(mixer), allocatable :: plain, fixed
        type(listener_view) :: ear
        real(c_float) :: a(2, BLOCK), b(2, BLOCK), values(FRAMES), hundred(2, 100)
        integer :: h, step, k, crossings
        integer(int64) :: last
        logical :: same

        allocate (plain, fixed)
        allocate (clips(1)%samples(2, FRAMES), clips(2)%samples(1, FRAMES))
        do k = 1, FRAMES
            clips(1)%samples(1, k) = real(0.5_real64 * sin(TAU * 300.0_real64 * (k - 1) / MIX_RATE), c_float)
            clips(1)%samples(2, k) = real(0.5_real64 * sin(TAU * 500.0_real64 * (k - 1) / MIX_RATE), c_float)
        end do
        clips(2)%samples(1, :) = clips(1)%samples(1, :)
        h = plain%play(1, 1.0_c_float, .true.)
        h = fixed%play(1, 1.0_c_float, .true.)
        call fixed%voices(fixed%slot_of(h))%set_pitch(1.0_c_float, 0.0_c_float)
        same = .true.
        do step = 1, 80
            call plain%mix(clips, ear, a)
            call fixed%mix(clips, ear, b)
            same = same .and. all(a == b)
        end do
        call check("Tonhöhe: Faktor 1 bitgleich zum Weg ohne Aufruf", same)

        plain = mixer()
        h = plain%play(1, 1.0_c_float, .true.)
        call plain%voices(plain%slot_of(h))%set_pitch(2.0_c_float, 0.0_c_float)
        do step = 1, FRAMES / BLOCK
            call plain%mix(clips, ear, a)
            values((step - 1) * BLOCK + 1:step * BLOCK) = a(1, :)
        end do
        crossings = 0
        do k = 2, FRAMES
            if (values(k - 1) < 0.0_c_float .and. values(k) >= 0.0_c_float) crossings = crossings + 1
            if (values(k - 1) > 0.0_c_float .and. values(k) <= 0.0_c_float) crossings = crossings + 1
        end do
        ! 0,1 s bei 600 Hz: 120 Nulldurchgänge.
        call check("Tonhöhe: Faktor 2 verdoppelt die Frequenz", abs(crossings - 120) <= 2)

        plain = mixer()
        h = plain%play(2, 1.0_c_float, .false.)
        call plain%voices(plain%slot_of(h))%set_pitch(2.0_c_float, 0.0_c_float)
        last = 0_int64
        do step = 1, FRAMES / 100
            call plain%mix(clips, ear, hundred)
            if (plain%state(h) == VOICE_ENDED) exit
            last = plain%progress(h)
        end do
        call check("Tonhöhe: Faktor 2 halbiert die Dauer", last == FRAMES / 2)
    end subroutine check_pitch

    ! Tiefpass je Stimme: Frequenzgang einer Mono-Stimme gegen die Formel (Töne bei und über der Grenzfrequenz), Mono
    ! auf beiden Kanälen bitgleich; Filter und Dämpfung hängen nicht von der Blocklänge ab.
    subroutine check_voice_lowpass()
        type(sound_data) :: clips(1)
        type(mixer), allocatable :: one, split
        type(listener_view) :: ear
        real(c_float), allocatable :: a(:, :), b(:, :)
        real(c_float) :: frequency, cutoff, got, wanted
        integer :: h, i, j, first

        allocate (one, split, clips(1)%samples(1, MIX_RATE), a(2, MIX_RATE), b(2, MIX_RATE))
        do j = 1, 2
            cutoff = real(200 * 4**(j - 1), c_float)
            do i = 1, 3
                frequency = cutoff * real(i, c_float)
                call tone(clips(1), frequency)
                one = mixer()
                h = one%play(1, 1.0_c_float, .true.)
                call one%voices(1)%stage%set_lowpass(cutoff, 0.0_c_float)
                call one%mix(clips, ear, a)
                got = amplitude(a(1, MIX_RATE / 2 + 1:), frequency) / 0.2_c_float
                wanted = lowpass_response(frequency, cutoff)
                call check("Tiefpass: Frequenzgang der Stimme gegen die Formel", &
                           abs(got - wanted) < 0.002_c_float * wanted)
                call check("Tiefpass: Mono liefert beide Kanäle bitgleich", &
                           all(transfer(a(1, :), [0_int32]) == transfer(a(2, :), [0_int32])))
            end do
        end do

        call tone(clips(1), 1200.0_c_float)
        one = mixer()
        h = one%play(1, 1.0_c_float, .true.)
        call one%voices(1)%stage%set_lowpass(700.0_c_float, 0.05_c_float)
        call one%voices(1)%stage%set_volume(0.3_c_float, 0.07_c_float)
        split = one
        call one%mix(clips, ear, a)
        do first = 1, MIX_RATE, 37
            call split%mix(clips, ear, b(:, first:min(first + 36, MIX_RATE)))
        end do
        call check("Tiefpass: Filter und Dämpfung unabhängig von der Blocklänge", &
                   all(transfer(a, [0_int32], size(a)) == transfer(b, [0_int32], size(b))))
    end subroutine check_voice_lowpass

    ! Sinuston mit Amplitude 0,2 über eine Sekunde.
    subroutine tone(clip, hertz)
        type(sound_data), intent(inout) :: clip
        real(c_float), intent(in) :: hertz

        real(real64), parameter :: TAU = 2.0_real64 * acos(-1.0_real64)
        integer :: n

        do n = 1, size(clip%samples, 2)
            clip%samples(1, n) = real(0.2_real64 * sin(TAU * real(hertz, real64) * (n - 1) / MIX_RATE), c_float)
        end do
    end subroutine tone

    ! Amplitude des Anteils mit dieser Frequenz (Projektion auf Sinus und Kosinus).
    function amplitude(values, hertz) result(value)
        real(c_float), intent(in) :: values(:), hertz
        real(c_float) :: value

        real(real64), parameter :: TAU = 2.0_real64 * acos(-1.0_real64)
        real(real64) :: x, y, angle
        integer :: n

        x = 0.0_real64
        y = 0.0_real64
        do n = 1, size(values)
            angle = TAU * real(hertz, real64) * (n - 1) / MIX_RATE
            x = x + real(values(n), real64) * sin(angle)
            y = y + real(values(n), real64) * cos(angle)
        end do
        value = real(2 * sqrt(x * x + y * y) / size(values), c_float)
    end function amplitude

    ! Macht die Stimme räumlich und stellt sie in dieser Entfernung vor den Hörer am Ursprung (entlang z).
    subroutine place(target, handle, away)
        type(mixer), intent(inout) :: target
        integer, intent(in) :: handle
        real(c_float), intent(in) :: away

        associate (this => target%voices(target%slot_of(handle)))
            this%spatial = .true.
            this%position = [0.0_c_float, 0.0_c_float, away]
            this%maximum = 60.0_c_float
        end associate
    end subroutine place

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-5_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program audio_check
