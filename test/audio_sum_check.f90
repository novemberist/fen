! Area: audio
! Modultest für audio_sum (Tiefpass und Dämpfung auf die Summe des Mischers) und für den Pegel einer Stimme
! (mixer%level): Frequenzgang gegen die Formel, Gleiten und Ein- und Ausschalten ohne Sprung, „aus“ Bit für Bit,
! Stabilität bei extremen Einstellungen, kein Rest nach dem Verstummen, Pegel bekannter Wellen.
program audio_sum_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_quiet_nan, ieee_value
    use :: audio_mixer
    use :: audio_sum
    implicit none

    real(real64), parameter :: PI = 3.14159265358979323846_real64
    integer, parameter :: BLOCK = 800

    integer :: failures

    failures = 0
    call check_response()
    call check_off_is_untouched()
    call check_glides()
    call check_extremes()
    call check_volume()
    call check_levels()

    if (failures > 0) then
        print '(a, i0, a)', "audio_sum_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "audio_sum_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    ! Ein Sinus mit Ausschlag amplitude auf dem linken Kanal, rechts dasselbe mit halbem Ausschlag.
    pure function sine(frequency, amplitude, count) result(samples)
        real(c_float), intent(in) :: frequency, amplitude
        integer, intent(in) :: count
        real(c_float) :: samples(2, count)

        integer :: i

        do i = 1, count
            samples(1, i) = amplitude * real(sin(2.0_real64 * PI * real(frequency, real64) * real(i - 1, real64) / MIX_RATE), c_float)
            samples(2, i) = 0.5_c_float * samples(1, i)
        end do
    end function sine

    ! Ausschlag des Tons frequency in values (über ganze Schwingungen gemessen, wenn die Länge passt).
    pure function amplitude_of(values, frequency, offset) result(amplitude)
        real(c_float), intent(in) :: values(:), frequency
        integer, intent(in) :: offset
        real(c_float) :: amplitude

        real(real64) :: along, across, angle
        integer :: i

        along = 0.0_real64
        across = 0.0_real64
        do i = 1, size(values)
            angle = 2.0_real64 * PI * real(frequency, real64) * real(offset + i - 1, real64) / MIX_RATE
            along = along + real(values(i), real64) * sin(angle)
            across = across + real(values(i), real64) * cos(angle)
        end do
        amplitude = real(2.0_real64 * sqrt(along**2 + across**2) / real(size(values), real64), c_float)
    end function amplitude_of

    ! Führt samples in Blöcken der Länge size_of_block durch die Stufe.
    subroutine run(stage, samples, size_of_block)
        type(sum_stage), intent(inout) :: stage
        real(c_float), contiguous, intent(inout) :: samples(:, :)
        integer, intent(in) :: size_of_block

        integer :: done, count

        done = 0
        do while (done < size(samples, 2))
            count = min(size_of_block, size(samples, 2) - done)
            if (.not. stage%idle()) call stage%process(samples(:, done + 1:done + count))
            done = done + count
        end do
    end subroutine run

    pure function largest_step(values) result(step)
        real(c_float), intent(in) :: values(:)
        real(c_float) :: step

        step = maxval(abs(values(2:) - values(:size(values) - 1)))
    end function largest_step

    ! Eingeschwungen bleibt von einem Ton, was die Formel sagt: unter, bei und über der Grenzfrequenz.
    subroutine check_response()
        real(c_float), parameter :: CUTOFFS(3) = [200.0_c_float, 1000.0_c_float, 4000.0_c_float]
        real(c_float), parameter :: RELATIVE(5) = [0.25_c_float, 0.5_c_float, 1.0_c_float, 2.0_c_float, 4.0_c_float]
        type(sum_stage) :: stage
        real(c_float), allocatable :: samples(:, :), other(:, :)
        real(c_float) :: frequency, wanted, got, worst
        integer :: c, r
        character(len=96) :: label

        worst = 0.0_c_float
        do c = 1, size(CUTOFFS)
            do r = 1, size(RELATIVE)
                frequency = CUTOFFS(c) * RELATIVE(r)
                stage = sum_stage()
                call stage%set_lowpass(CUTOFFS(c), 0.0_c_float)
                samples = sine(frequency, 0.8_c_float, MIX_RATE)
                call run(stage, samples, BLOCK)
                ! Die zweite halbe Sekunde: eingeschwungen, und bei diesen Frequenzen ganze Schwingungen.
                got = amplitude_of(samples(1, MIX_RATE / 2 + 1:), frequency, MIX_RATE / 2) / 0.8_c_float
                wanted = lowpass_response(frequency, CUTOFFS(c))
                worst = max(worst, abs(got - wanted) / wanted)
                write (label, '(a, f0.0, a, f0.0, a, f0.4, a, f0.4)') "Frequenzgang: Ton ", frequency, " Hz bei Grenze ", &
                    CUTOFFS(c), " Hz: ", got, " statt ", wanted
                call check(trim(label), abs(got - wanted) < 0.002_c_float * wanted)
                if (r == 3) call check("an der Grenzfrequenz bleiben 3 dB weniger (0,7071)", abs(got - sqrt(0.5_c_float)) < 0.002_c_float)
                got = amplitude_of(samples(2, MIX_RATE / 2 + 1:), frequency, MIX_RATE / 2) / 0.4_c_float
                call check("der rechte Kanal folgt derselben Formel", abs(got - wanted) < 0.002_c_float * wanted)
            end do
        end do
        print '(a, f0.3, a)', "Frequenzgang: größte Abweichung von der Formel ", 100.0_c_float * worst, " %"
        ! Zwei Oktaven über der Grenze: 12 dB je Oktave, also rund ein Sechzehntel.
        call check("zwei Oktaven darüber rund ein Sechzehntel", abs(lowpass_response(800.0_c_float, 200.0_c_float) - 1.0_c_float / 16.0_c_float) < 0.003_c_float)

        ! Die Kanäle rechnen getrennt: links ein Ton, rechts Stille bleibt Stille.
        stage = sum_stage()
        call stage%set_lowpass(500.0_c_float, 0.0_c_float)
        samples = sine(300.0_c_float, 0.8_c_float, 4 * BLOCK)
        samples(2, :) = 0.0_c_float
        call run(stage, samples, BLOCK)
        call check("Stille auf einem Kanal bleibt Stille", all(samples(2, :) == 0.0_c_float) .and. any(samples(1, :) /= 0.0_c_float))

        ! Die Länge der Blöcke ändert nichts: 800 am Stück oder in Stücken von 37, auch während des Gleitens.
        stage = sum_stage()
        call stage%set_lowpass(700.0_c_float, 0.05_c_float)
        samples = sine(900.0_c_float, 0.8_c_float, 6 * BLOCK)
        call run(stage, samples, BLOCK)
        stage = sum_stage()
        call stage%set_lowpass(700.0_c_float, 0.05_c_float)
        other = sine(900.0_c_float, 0.8_c_float, 6 * BLOCK)
        call run(stage, other, 37)
        call check("die Länge der Blöcke ändert kein Bit", all(samples == other))
    end subroutine check_response

    ! „Aus“ heißt unberührt: vor dem ersten Einschalten und wieder nach dem Ausschalten.
    subroutine check_off_is_untouched()
        type(sum_stage) :: stage
        real(c_float), allocatable :: samples(:, :), plain(:, :)
        integer :: blocks

        plain = sine(3000.0_c_float, 0.8_c_float, 10 * BLOCK)
        samples = plain
        call check("ohne Auftrag bleibt die Summe unberührt", stage%idle())
        call stage%set_lowpass(0.0_c_float, 0.5_c_float)
        call stage%set_lowpass(25000.0_c_float, 0.5_c_float)
        call stage%set_volume(1.0_c_float, 0.5_c_float)
        call check("„aus“ verlangt, wo nichts an ist: weiter unberührt", stage%idle())

        call stage%set_lowpass(400.0_c_float, 0.05_c_float)
        call check("eingeschaltet liegt das Filter im Weg", .not. stage%idle() .and. stage%lowpass_goal() == 400.0_c_float)
        call run(stage, samples, BLOCK)
        call check("und dämpft den hohen Ton", maxval(abs(samples(1, 8 * BLOCK:))) < 0.05_c_float)

        ! Ausschalten in 0,05 s: 2400 Abtastwerte gleiten, 480 blenden, also ist nach vier Blöcken alles vorbei.
        call stage%set_lowpass(0.0_c_float, 0.05_c_float)
        call check("beim Ausgehen nennt die Abfrage schon „aus“", stage%lowpass_goal() == 0.0_c_float)
        blocks = 0
        do while (.not. stage%idle() .and. blocks < 20)
            samples(:, :BLOCK) = plain(:, :BLOCK)
            call stage%process(samples(:, :BLOCK))
            blocks = blocks + 1
        end do
        call check("nach Gleiten und Blenden liegt das Filter nicht mehr im Weg", stage%idle() .and. blocks == 4)
        ! Der letzte Block endete bei Abtastwert 3200; ab 2880 war der Anteil des Gefilterten schon null.
        call check("die letzten Abtastwerte davor sind schon Bit für Bit die Eingabe", &
                   all(samples(:, 2881 - 3 * BLOCK:BLOCK) == plain(:, 2881 - 3 * BLOCK:BLOCK)))
        call check("das Gedächtnis des Filters ist leer", all(stage%memory == 0.0_real64))
        samples = plain
        call run(stage, samples, BLOCK)
        call check("danach bleibt jeder Block Bit für Bit, wie er war", all(samples == plain))
    end subroutine check_off_is_untouched

    ! Nichts springt: beim Einschalten, beim Wechsel der Grenzfrequenz, beim Ausschalten, auch in der kürzesten Zeit.
    ! Schranke: Ein Filter mit Stoßantwort h ändert sich je Abtastwert höchstens um die Summe der Beträge von h mal
    ! den größten Schritt der Eingabe; für Butterworth zweiter Ordnung ist die Summe 1,09 (die Sprungantwort schwingt
    ! um 4,3 % über). Dazu das Überblenden: je Abtastwert 1/BLEND_FRAMES des Unterschieds beider Signale.
    subroutine check_glides()
        real(c_float), parameter :: AMPLITUDE = 0.8_c_float, TONE = 3000.0_c_float, SPREAD = 1.09_c_float
        type(sum_stage) :: stage
        real(c_float), allocatable :: samples(:, :), plain(:, :)
        real(real64) :: memory(2, 2)
        real(real64), allocatable :: factors(:)
        real(c_float), allocatable :: blends(:)
        real(c_float) :: bound, step
        character(len=96) :: label
        integer :: peak

        plain = sine(TONE, AMPLITUDE, MIX_RATE)
        bound = SPREAD * largest_step(plain(1, :)) + (1.0_c_float + SPREAD) * AMPLITUDE / real(BLEND_FRAMES, c_float)

        ! Je eine Sekunde: bei 0,1 s ein, bei 0,4 s auf eine andere Grenze, bei 0,7 s aus; einmal gemächlich, einmal
        ! in der kürzesten Zeit (verlangt ist 0).
        samples = plain
        call run(stage, samples(:, :4800), BLOCK)
        call stage%set_lowpass(300.0_c_float, 0.2_c_float)
        call run(stage, samples(:, 4801:19200), BLOCK)
        call stage%set_lowpass(5000.0_c_float, 0.2_c_float)
        call run(stage, samples(:, 19201:33600), BLOCK)
        call stage%set_lowpass(0.0_c_float, 0.2_c_float)
        call run(stage, samples(:, 33601:), BLOCK)
        step = largest_step(samples(1, :))
        write (label, '(a, f0.4, a, f0.4)') "Gleiten über 0,2 s ohne Sprung: größter Schritt ", step, ", Schranke ", bound
        call check(trim(label), step <= bound)
        print '(a, f0.4, a, f0.4, a, f0.4)', "Gleiten über 0,2 s: größter Schritt ", step, ", Eingabe allein ", &
            largest_step(plain(1, :)), ", Schranke ", bound
        call check("dabei ist der Ton bei 300 Hz Grenze fast weg und am Ende wieder ganz da", &
                   maxval(abs(samples(1, 16800:19200))) < 0.02_c_float .and. all(samples(:, 45601:) == plain(:, 45601:)))

        stage = sum_stage()
        samples = plain
        call run(stage, samples(:, :4800), BLOCK)
        call stage%set_lowpass(300.0_c_float, 0.0_c_float)
        call run(stage, samples(:, 4801:19200), BLOCK)
        call stage%set_lowpass(5000.0_c_float, 0.0_c_float)
        call run(stage, samples(:, 19201:33600), BLOCK)
        call stage%set_lowpass(0.0_c_float, 0.0_c_float)
        call run(stage, samples(:, 33601:), BLOCK)
        step = largest_step(samples(1, :))
        write (label, '(a, f0.4, a, f0.4)') "die kürzeste Zeit ohne Sprung: größter Schritt ", step, ", Schranke ", bound
        call check(trim(label), step <= bound)
        print '(a, f0.4)', "in der kürzesten Zeit: größter Schritt ", step
        call check("die kürzeste Zeit sind 0,02 s Gleiten und 0,01 s Blenden", stage%idle() .and. &
                   any(samples(:, 33601 + 1300:33601 + 1438) /= plain(:, 33601 + 1300:33601 + 1438)) .and. &
                   all(samples(:, 33601 + 1440:) == plain(:, 33601 + 1440:)))

        ! Mitten im Ausgehen wieder ein: Der Anteil des Gefilterten kehrt um, nichts springt.
        stage = sum_stage()
        samples = plain
        call stage%set_lowpass(300.0_c_float, 0.0_c_float)
        call run(stage, samples(:, :9600), BLOCK)
        call stage%set_lowpass(0.0_c_float, 0.0_c_float)
        call run(stage, samples(:, 9601:9600 + 1200), 1200)
        call stage%set_lowpass(300.0_c_float, 0.0_c_float)
        call run(stage, samples(:, 9600 + 1201:), BLOCK)
        call check("mitten im Ausgehen wieder ein: ohne Sprung", largest_step(samples(1, :)) <= bound .and. &
                   .not. stage%idle() .and. maxval(abs(samples(1, 40000:))) < 0.02_c_float)

        ! Die Gegenprobe: ohne Überblenden hart auf ein Filter mit leerem Gedächtnis geschaltet, auf einem Wellenberg.
        ! Das muss die Schranke reißen, sonst prüfte sie nichts.
        samples = plain
        peak = 4 * (MIX_RATE / nint(TONE)) + MIX_RATE / nint(TONE) / 4 + 1
        allocate (factors(size(samples, 2) - peak + 1), blends(size(samples, 2) - peak + 1))
        factors = tan(PI * 300.0_real64 / MIX_RATE)
        blends = 1.0_c_float
        memory = 0.0_real64
        call lowpass_kernel(samples(:, peak:), factors, blends, memory)
        call check("Gegenprobe: hart geschaltet reißt die Schranke", largest_step(samples(1, :)) > 2.0_c_float * bound)
        print '(a, f0.4)', "Gegenprobe, hart geschaltet: größter Schritt ", largest_step(samples(1, :))
    end subroutine check_glides

    ! Extreme Einstellungen: Grenzen des Bereichs, Wechsel in jedem Block, lautes Rauschen, unsinnige Zahlen. Alles
    ! bleibt endlich und im Rahmen, und nach dem Verstummen bleibt kein Rest.
    subroutine check_extremes()
        type(sum_stage) :: stage
        real(c_float), allocatable :: samples(:, :)
        real(c_float) :: largest, not_a_number
        integer :: round, i, seed
        logical :: finite

        not_a_number = ieee_value(1.0_c_float, ieee_quiet_nan)
        allocate (samples(2, BLOCK))
        seed = 12345
        largest = 0.0_c_float
        finite = .true.
        do round = 1, 600
            do i = 1, BLOCK
                seed = modulo(seed * 1103 + 12345, 65536)
                samples(1, i) = real(seed, c_float) / 32768.0_c_float - 1.0_c_float
                samples(2, i) = merge(1.0_c_float, -1.0_c_float, modulo(i / (1 + modulo(round, 7)), 2) == 0)
            end do
            select case (modulo(round, 8))
            case (0); call stage%set_lowpass(0.001_c_float, 0.0_c_float)
            case (1); call stage%set_lowpass(19999.9_c_float, 0.0_c_float)
            case (2); call stage%set_lowpass(20.0_c_float, -5.0_c_float)
            case (3); call stage%set_lowpass(not_a_number, 0.01_c_float)
            case (4); call stage%set_lowpass(12000.0_c_float, not_a_number)
            case (5); call stage%set_lowpass(-3.0_c_float, huge(1.0_c_float))
            case (6); call stage%set_lowpass(50.0_c_float, 1.0e-30_c_float)
            case (7); call stage%set_volume(not_a_number, not_a_number)
            end select
            if (modulo(round, 5) == 0) call stage%set_volume(real(modulo(round, 3), c_float), 0.0_c_float)
            call run(stage, samples, BLOCK)
            finite = finite .and. all(ieee_is_finite(samples))
            largest = max(largest, maxval(abs(samples)))
        end do
        call check("extreme Einstellungen: alles bleibt endlich", finite)
        ! Eingabe im Bereich -1 bis 1: mehr als das 1,09-fache kommt eingeschwungen nicht heraus; mit Wechseln der
        ! Grenzfrequenz in jedem Block bleibt es unter dem Doppelten.
        call check("und im Rahmen (unter dem Doppelten der Eingabe)", largest < 2.0_c_float)
        call check("die Grenzfrequenz bleibt im Bereich", stage%cutoff >= real(LOWPASS_LOWEST, real64) .and. &
                   stage%cutoff <= real(LOWPASS_OPEN, real64))

        ! Stille nach lautem Rauschen, mit der tiefsten und einer hohen Grenze: Das Gedächtnis fällt auf genau null,
        ! statt in immer kleineren Zahlen weiterzurechnen.
        call stage%set_volume(1.0_c_float, 0.0_c_float)
        call stage%set_lowpass(15000.0_c_float, 0.0_c_float)
        do round = 1, 60
            samples = 0.0_c_float
            call run(stage, samples, BLOCK)
        end do
        call check("nach einer Sekunde Stille ist das Gedächtnis genau null (hohe Grenze)", all(stage%memory == 0.0_real64) .and. &
                   all(samples == 0.0_c_float))
        samples = 1.0_c_float
        call run(stage, samples, BLOCK)
        call stage%set_lowpass(20.0_c_float, 0.0_c_float)
        do round = 1, 3000
            samples = 0.0_c_float
            call run(stage, samples, BLOCK)
        end do
        call check("und nach fünfzig Sekunden auch mit der tiefsten Grenze", all(stage%memory == 0.0_real64) .and. &
                   all(samples == 0.0_c_float))
    end subroutine check_extremes

    ! Die Dämpfung gleitet geradlinig und endet genau am Ziel; bei 1 ist die Summe wieder unberührt.
    subroutine check_volume()
        type(sum_stage) :: stage
        real(c_float), allocatable :: samples(:, :)

        allocate (samples(2, 12 * BLOCK))
        samples = 1.0_c_float
        call stage%set_volume(0.25_c_float, 0.1_c_float)
        call check("gedämpft ist die Summe nicht mehr unberührt", .not. stage%idle())
        call run(stage, samples, BLOCK)
        call check("die Dämpfung fällt in 0,1 s geradlinig", abs(samples(1, 2400) - 0.625_c_float) < 1.0e-4_c_float .and. &
                   abs(largest_step(samples(1, :)) - 0.75_c_float / 4800.0_c_float) < 1.0e-6_c_float)
        call check("und endet genau am Ziel", all(samples(:, 4801:) == 0.25_c_float))
        samples = 1.0_c_float
        call stage%set_volume(7.0_c_float, 0.0_c_float)
        call run(stage, samples, 700)
        call check("mehr als 1 gibt es nicht; zurück in der kürzesten Zeit (0,02 s)", samples(1, 1) > 0.25_c_float .and. &
                   samples(1, 959) < 1.0_c_float .and. all(samples(:, 961:) == 1.0_c_float) .and. stage%idle())
        call stage%set_volume(-2.0_c_float, 0.0_c_float)
        samples = 1.0_c_float
        call run(stage, samples, BLOCK)
        call check("weniger als 0 auch nicht: stumm", abs(samples(1, 960)) < 1.0e-6_c_float .and. all(samples(:, 961:) == 0.0_c_float) .and. stage%volume_goal == 0.0_c_float)
    end subroutine check_volume

    ! Pegel einer Stimme: Sinus, Rechteck, Stille; vor Lautstärke und Lage, auch stumm mitlaufend; Anfang und Schleife.
    subroutine check_levels()
        type(mixer) :: mix
        type(sound_data) :: sounds(3)
        type(listener_view) :: listener
        real(c_float), allocatable :: output(:, :)
        real(c_float) :: got
        integer :: wave, square, silence, far, muted, i, many(MAX_HEARD + 1)

        ! Klang 1: Sinus 480 Hz (100 Abtastwerte je Schwingung), Ausschlag 0,8, eine Sekunde. Klang 2: Rechteck mit
        ! Ausschlag 0,5. Klang 3: Stille.
        allocate (sounds(1)%samples(2, MIX_RATE), sounds(2)%samples(2, MIX_RATE), sounds(3)%samples(2, MIX_RATE))
        sounds(1)%samples = sine(480.0_c_float, 0.8_c_float, MIX_RATE)
        sounds(1)%samples(2, :) = sounds(1)%samples(1, :)
        do i = 1, MIX_RATE
            sounds(2)%samples(:, i) = merge(0.5_c_float, -0.5_c_float, modulo((i - 1) / 50, 2) == 0)
        end do
        sounds(3)%samples = 0.0_c_float
        allocate (output(2, BLOCK))

        wave = mix%play(1, 1.0_c_float, .false.)
        square = mix%play(2, 0.2_c_float, .true.)
        silence = mix%play(3, 1.0_c_float, .false.)
        ! Dieselbe Welle weit weg (kaum zu hören) und mit Lautstärke 0 (läuft stumm mit).
        far = mix%play(1, 1.0_c_float, .false.)
        mix%voices(mix%slot_of(far))%spatial = .true.
        mix%voices(mix%slot_of(far))%position = [30.0_c_float, 0.0_c_float, 0.0_c_float]
        muted = mix%play(1, 0.0_c_float, .false.)
        call check("vor dem ersten Block ist der Pegel 0", mix%level(sounds, wave, 0.05_c_float) == 0.0_c_float)

        call mix%mix(sounds, listener, output(:, :600))
        ! 600 von 2400 Abtastwerten des Fensters sind gespielt, davor war Stille: die Hälfte des vollen Pegels.
        got = mix%level(sounds, wave, 0.05_c_float)
        call check("am Anfang zählt die Stille davor mit", abs(got - 0.5_c_float * 0.8_c_float / sqrt(2.0_c_float)) < 1.0e-4_c_float)
        do i = 1, 4
            call mix%mix(sounds, listener, output)
        end do
        got = mix%level(sounds, wave, 0.05_c_float)
        call check("Sinus mit Ausschlag 0,8: Effektivwert 0,5657", abs(got - 0.8_c_float / sqrt(2.0_c_float)) < 1.0e-4_c_float)
        call check("ein Fenster von 30 ms trifft ihn auf 1 %", &
                   abs(mix%level(sounds, wave, 0.03_c_float) - 0.8_c_float / sqrt(2.0_c_float)) < 0.006_c_float)
        call check("Rechteck mit Ausschlag 0,5: Effektivwert 0,5, gleich mit welcher Lautstärke es spielt", &
                   abs(mix%level(sounds, square, 0.05_c_float) - 0.5_c_float) < 1.0e-5_c_float)
        call check("Stille: 0", mix%level(sounds, silence, 0.05_c_float) == 0.0_c_float)
        call check("weit weg derselbe Pegel wie nah (vor Entfernung und Lage gemessen)", &
                   mix%level(sounds, far, 0.05_c_float) == got)
        call check("stumm mitlaufend derselbe Pegel", mix%level(sounds, muted, 0.05_c_float) == got .and. &
                   all(mix%voices(mix%slot_of(muted))%gain == 0.0_c_float))
        call check("das Fenster ist höchstens eine Zehntelsekunde, mindestens ein Abtastwert", &
                   abs(mix%level(sounds, wave, 5.0_c_float) - mix%level(sounds, wave, 0.1_c_float)) == 0.0_c_float .and. &
                   abs(mix%level(sounds, square, 0.0_c_float) - 0.5_c_float) < 1.0e-6_c_float)

        ! Die Schleife über ihr Ende hinaus: Das Fenster reicht über die Naht, der Pegel bleibt.
        do i = 1, 56
            call mix%mix(sounds, listener, output)
        end do
        call check("die einmaligen Stimmen sind zu Ende: Pegel 0", mix%level(sounds, wave, 0.05_c_float) == 0.0_c_float .and. &
                   mix%slot_of(wave) == 0)
        call check("die Schleife hat von vorn begonnen", mix%voices(mix%slot_of(square))%cursor == 600 .and. &
                   mix%voices(mix%slot_of(square))%looped)
        call check("über die Naht der Schleife bleibt der Pegel", abs(mix%level(sounds, square, 0.05_c_float) - 0.5_c_float) < 1.0e-5_c_float)
        call mix%stop(square)
        call check("abgebrochen: Pegel 0", mix%level(sounds, square, 0.05_c_float) == 0.0_c_float)

        ! Mehr Stimmen, als zu hören sind: Auch die verdrängte, die stumm mitläuft, hat ihren Pegel, und ihre
        ! Schleife merkt sich das Ende.
        do i = 1, size(many)
            many(i) = mix%play(2, merge(0.1_c_float, 1.0_c_float, i == 1), .true.)
        end do
        do i = 1, 61
            call mix%mix(sounds, listener, output)
        end do
        call check("eine verdrängte Stimme läuft stumm mit und hat ihren Pegel, auch über die Naht", &
                   all(mix%voices(mix%slot_of(many(1)))%gain == 0.0_c_float) .and. mix%voices(mix%slot_of(many(1)))%looped .and. &
                   abs(mix%level(sounds, many(1), 0.05_c_float) - 0.5_c_float) < 1.0e-5_c_float)
    end subroutine check_levels

end program audio_sum_check
