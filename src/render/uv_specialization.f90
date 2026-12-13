! Spezialisierte UV-Programme: Aus dem gepackten Vorrat (uv_program_pool%gpu_words) und dem Vierer eines Teils
! (UvDraw.maps) entstehen die Werte der Spezialisierungskonstanten von shaders/uv_program_special.glsl, die spirv_patch
! vor dem Anlegen der Pipeline in die SPIR-V schreibt. Der Interpreter (uv_program.glsl) bleibt Rückfall und Orakel.
! Dazu ein zweiter, kürzerer Strom für die Eckpunktprogramme des Teils (UvDraw.vertices) im Eckpunkt-Shader. Das
! Farbprogramm des Teils (Wort 9) steht als letztes im Strom des Fragments, seine Ausgabeschritte tragen die Art
! (4 albedo, 5 emission, 6 final), und ein Eckpunktergebnis kann einen weiteren Ausgang eines Programms nennen (Platz
! plus Ausgang · 65536). Ein dritter Strom von 24 Schritten trägt das Lichtprogramm des Teils (Wort 10), das mesh.frag
! je direktem Licht rechnet; es gibt kein Lichtprogramm im Interpreter. Die Werte nennen keinen Platz im Vorrat
! (Konstanten über eine Auswahl): Programme gleicher Struktur teilen eine Pipeline, gleich welche Zahlen sie tragen.
! Die Familie *_uvspecproc hat 128 Schritte.
module uv_specialization
    use, intrinsic :: iso_c_binding, only: c_int32_t
    implicit none
    private
    public :: specialize_uv_programs, uv_special_length

    ! Schritte des Stroms im Shader (UV_SPECIAL_STEPS in uv_program_special.glsl): alle Anweisungen der verschiedenen
    ! Programme eines Teils plus je Programm ein Ausgabeschritt. Die Familien *_uvspec und *_uvlit haben 64 Schritte,
    ! *_uvspecshort hat 48 Plätze. *_uvspecproc nimmt prozedurale Überläufe und lange Ströme ohne Lichtprogramm
    ! mit bis zu 128 Schritten auf. Darüber rechnet der Interpreter.
    integer, parameter, public :: UV_SPECIAL_STEPS = 64
    integer, parameter, public :: UV_SHORT_STEPS = 48
    ! Schritte des Fragmentstroms der Familie *_uvspecproc (UV_SPECIAL_LONG), ohne Lichtprogramm; darüber rechnet
    ! der Teil mit dem Interpreter.
    integer, parameter, public :: MAX_UV_PROC_STEPS = 128
    ! Strom des Lichtprogramms (uv_special_light_run in uv_program_special.glsl): so lang wie das längste
    ! Lichtprogramm (MAX_UV_LIGHT_INSTRUCTIONS), ohne Ausgabeschritt; vier Konstanten je Schritt ab UV_LIGHT_FIRST,
    ! dahinter das Register des Ausgangs diffuse plus 1 (0 kein Lichtprogramm), der Glanz der Engine (0/1) und die
    ! Teilkarten, die es liest (Bit k für map k: mesh.frag liest sie vor den Lichtern).
    integer, parameter, public :: UV_LIGHT_SPECIAL_STEPS = 24
    ! Die *_uvspec-Shader enden vor dem Strom des Lichtprogramms (UV_LIGHT_FIRST Konstanten); nur die *_uvlit-Shader
    ! (UV_LIGHT_PROGRAMS) tragen ihn, für Teile mit Lichtprogramm (Familie lit).
    integer, parameter, public :: UV_LIGHT_FIRST = 4 * UV_SPECIAL_STEPS + 7
    ! Spezialisierungskonstanten: vier je Schritt, dahinter je Karte (sechs) ihr Ausgang und die Ausgänge des
    ! Farbprogramms (Bit 0 albedo, 1 emission, 2 final), dann der Strom des Lichtprogramms und seine drei Werte.
    ! So viele hat ein *_uvlit-Shader; ein *_uvspec-Shader die ersten UV_LIGHT_FIRST.
    integer, parameter, public :: UV_SPECIAL_CONSTANTS = UV_LIGHT_FIRST + 4 * UV_LIGHT_SPECIAL_STEPS + 3
    ! Die Familie *_uvspecproc hat 128 Schritte, dahinter die sieben Werte der Karten und des Farbprogramms (kein
    ! Lichtstrom). Der Puffer der Werte hat immer diese Länge (alle Aufrufer); patchen nur uv_special_length(family).
    integer, parameter, public :: UV_SPECIAL_VALUES = 4 * MAX_UV_PROC_STEPS + 7
    ! Familie der Fragmentshader, die specialize_uv_programs einmal bestimmt und die die Pipelinekette ausdrücklich
    ! weiterreicht (pipelines.f90: create_pipeline, pipeline_recipe, clip_twin, field_twin; renderer_uv_special.f90):
    ! spec (64 Schritte), lit (64 Schritte und Lichtstrom), proc (128 Schritte) und short (48 Plätze, acht schwere).
    ! Aus den Werten wird sie nie abgeleitet (Index 359 ist in proc der 90. Schritt).
    integer, parameter, public :: UV_FAMILY_NONE = 0, UV_FAMILY_SPEC = 1, UV_FAMILY_LIT = 2, UV_FAMILY_PROC = 3
    integer, parameter, public :: UV_FAMILY_SHORT = 4
    ! Strom der Eckpunktprogramme (UV_SPECIAL_STEPS mit UV_SPECIAL_VERTEX in uv_program_special.glsl): je
    ! verschiedenem Programm seine Anweisungen und je Ergebnis, das es liefert, ein Ausgabeschritt; vier Konstanten je
    ! Schritt, keine Karten. Der schmale Strom hat 32 Schritte; braucht eine Kombination mehr (der
    ! BSP-Normalenweg mit 33/37 Anweisungen je Programm und einer getrennten Distanz-UV), entsteht der breite Strom
    ! von 96 Schritten (*_uvspecwide-Shader, UV_VERTEX_WIDE in uv_program_special.glsl) nur für diesen Teil. Mehr als
    ! 96 rechnet der Teil mit dem Interpreter (beide Stufen).
    integer, parameter, public :: UV_VERTEX_SPECIAL_STEPS = 32
    integer, parameter, public :: UV_VERTEX_SPECIAL_CONSTANTS = 4 * UV_VERTEX_SPECIAL_STEPS
    ! Breiter Eckpunktstrom; der Aufrufer stellt dafür einen Puffer dieser Länge bereit.
    integer, parameter, public :: UV_VERTEX_WIDE_STEPS = 96
    integer, parameter, public :: UV_VERTEX_WIDE_CONSTANTS = 4 * UV_VERTEX_WIDE_STEPS
    ! Gründe, aus denen eine Kombination beim Interpreter bleibt.
    integer, parameter, public :: UV_SPECIAL_OK = 0, UV_SPECIAL_TOO_LONG = 1, UV_SPECIAL_BROKEN = 2
    ! Dieselben Nummern wie UV_OP_CONST und UV_OP_TIME in src/assets/uv_programs.f90 (der Renderer liest die Module der
    ! Lader nicht; der GPU-Test der UV-Programme vergleicht beide). EMIT gibt es nur im spezialisierten Strom.
    integer, parameter :: OP_CONST = 2, OP_TIME = 5, OP_EMIT = 32
    ! UV_OP_MAP für die Teilkarten des Lichtprogramms; der GPU-Test vergleicht auch diese Nummer.
    integer, parameter, public :: UV_SPECIAL_MAP = 30
    ! Die Nummer des Ausgabeschritts hält uv_programs.f90 als UV_OP_EMIT frei; der Test der UV-Programme
    ! vergleicht beide.
    integer, parameter, public :: UV_SPECIAL_EMIT = OP_EMIT
    ! UV_OP_RAMP (59), das Rauschen (58) und das Muster (60) tragen den Konstantenverweis in den Bits 0–16 ihrer Angabe
    ! (spezialisiert Auswahl · 256 + Vierer wie const, höchstens 3.135), darüber Felder, die stehen bleiben. Ein Strom
    ! mit einer davon braucht short oder proc. Der GPU-Test vergleicht die Nummern.
    integer, parameter, public :: UV_SPECIAL_NOISE = 58, UV_SPECIAL_RAMP = 59, UV_SPECIAL_PATTERN = 60
    ! uv-frame (61) ist ebenso ein schwerer Schritt der Stufe 2 (short oder proc), ohne Konstantenverweis.
    integer, parameter, public :: UV_SPECIAL_UV_FRAME = 61
    integer, parameter :: AT_FIELD = 131072
    integer, parameter :: HEADS = 256, MAP_COUNT = 6, OUTPUTS = 4
    ! Auswahl der Konstanten (Angabe Auswahl · 256 + Vierer): Sie nennt das Wort des Teils (UvDraw), in dem der Platz
    ! des Programms je Auftrag steht, nie den Platz selbst; so teilen Programme gleicher Struktur auf verschiedenen
    ! Plätzen eine Pipeline. 1..6 Karte 0..5 (die erste, die den Platz nennt), 7 Farbprogramm (Wort 9), 8 Lichtprogramm
    ! (Wort 10), 9..12 Eckpunktergebnis 1..4 (das erste, das den Platz nennt). Der Shader liest das Wort über
    ! uv_program_slot (mesh.frag, mesh.vert, Prüfkerne) immer auf 16 Bit maskiert (darüber Nebel, Arten, Glanz, Ausgang).
    integer, parameter :: SELECT_COLOR = 7, SELECT_LIGHT = 8, SELECT_VERTEX = 8
    ! Arten albedo, final und diffuse (UV_OUT_ALBEDO, UV_OUT_FINAL, UV_OUT_DIFFUSE in uv_programs.f90; emission liegt
    ! zwischen albedo und final), surface und normal (UV_OUT_SURFACE, UV_OUT_NORMAL) und normal-world
    ! (UV_OUT_NORMAL_WORLD; Ausgabeschritt mit Angabe 11, Bit 7 in uv_special_color).
    integer, parameter :: OUT_ALBEDO = 2, OUT_FINAL = 4, OUT_DIFFUSE = 5, OUT_SURFACE = 7, OUT_NORMAL = 8, &
        OUT_NORMAL_WORLD = 9

contains

    ! words: der gepackte Vorrat (Köpfe der Plätze 1..256, Anweisungen, Konstanten; Indizes in Vierern ab 0). maps: die
    ! Wörter des Teils (Plätze je Karte zu 16 Bit, Uhrmaske; Plätze der Eckpunktprogramme, ab Bit 16 deren Ausgang;
    ! als neuntes, wenn vorhanden, das Farbprogramm, als zehntes das Lichtprogramm mit dem Glanz ab
    ! Bit 16). values: die Spezialisierungskonstanten des Fragment-Shaders ab SpecId 0 (immer UV_SPECIAL_VALUES lang;
    ! gepatcht werden uv_special_length(family)), vertex_values die des Eckpunkt-Shaders, family die Familie
    ! (UV_FAMILY_*, bei Fehlschlag UV_FAMILY_NONE). Programme in der Folge ihrer ersten Karte, das Farbprogramm zuletzt;
    ! bei Konstanten trägt die Angabe zusätzlich die Auswahl (Auswahl · 256 + Vierer; oben), bei Uhren deren
    ! Stelle unter den Uhren der Maske. vertex_values fasst so viele Schritte, wie sein Puffer hergibt: 128 Werte sind
    ! der schmale Strom (32 Schritte), 384 der breite (96); vertex_wide sagt, welchen der Teil braucht.
    ! Der Fragmentstrom entsteht in bis zu 128 logischen Schritten. Prozedurale Ströme belegt zuerst short,
    ! bei Überlauf proc. Gewöhnliche Ströme wählen spec, bei mehr als 64 Schritten proc, mit Lichtprogramm lit.
    ! Lichtprogramm neben prozeduralen Schritten ist UV_SPECIAL_BROKEN, neben mehr als 64
    ! Schritten UV_SPECIAL_TOO_LONG (beides, bevor ein Wert ab UV_LIGHT_FIRST steht; der Ladeweg weist es schon ab).
    ! Kartenausgänge und Ausgänge des Farbprogramms stehen erst nach der Wahl der Familie an 4 · Schritte + 0..6.
    subroutine specialize_uv_programs(words, maps, values, status, vertex_values, vertex_wide, family, allow_short)
        integer(c_int32_t), intent(in) :: words(:, :)
        integer(c_int32_t), intent(in) :: maps(:)
        integer(c_int32_t), intent(out) :: values(0:UV_SPECIAL_VALUES - 1)
        integer, intent(out) :: status
        integer(c_int32_t), intent(out), optional :: vertex_values(0:)
        logical, intent(out), optional :: vertex_wide
        integer, intent(out), optional :: family
        logical, intent(in), optional :: allow_short

        integer :: slots(OUTPUTS), selectors(OUTPUTS), used, map, slot, k, i, step, first, count, op, given, clock, color
        integer :: kinds, head, kind, emits(OUTPUTS), registers(OUTPUTS), n, light, used_maps, j, steps, chosen
        integer(c_int32_t) :: stream(0:4 * MAX_UV_PROC_STEPS - 1), tail(0:MAP_COUNT)
        logical :: long, procedural, try_short

        values = 0
        stream = 0
        tail = 0
        if (present(vertex_values)) vertex_values = 0
        if (present(vertex_wide)) vertex_wide = .false.
        if (present(family)) family = UV_FAMILY_NONE
        status = UV_SPECIAL_BROKEN
        used = 0
        do map = 0, MAP_COUNT - 1
            slot = int(iand(ishft(maps(map / 2 + 1), -16 * mod(map, 2)), 65535_c_int32_t))
            if (slot == 0) cycle
            if (slot > HEADS .or. slot > size(words, 2)) return
            k = findloc(slots(:used), slot, 1)
            if (k == 0) then
                if (used == OUTPUTS) return
                used = used + 1
                slots(used) = slot
                selectors(used) = map + 1
                k = used
            end if
            tail(map) = int(k, c_int32_t)
        end do
        status = UV_SPECIAL_OK
        step = 0
        do k = 1, used
            call append(stream, slots(k), selectors(k), [k - 1], [register_of(slots(k), 0)], status)
            if (status /= UV_SPECIAL_OK) then
                values = 0
                return
            end if
        end do
        ! Das Farbprogramm zuletzt, je Ausgang albedo/emission/final ein Ausgabeschritt mit der Art als Angabe.
        color = 0
        if (size(maps) >= 9) color = int(iand(maps(9), 65535_c_int32_t))
        if (color /= 0) then
            status = UV_SPECIAL_BROKEN
            if (color > HEADS .or. color > size(words, 2)) then
                values = 0
                return
            end if
            head = int(words(4, color))
            n = 0; kinds = 0
            do k = 0, OUTPUTS - 1
                kind = modulo(head / 256**k, 256) / 8
                if ((kind < OUT_ALBEDO .or. kind > OUT_FINAL) .and. kind /= OUT_SURFACE .and. kind /= OUT_NORMAL .and. &
                    kind /= OUT_NORMAL_WORLD) cycle
                n = n + 1
                ! Angabe des Ausgabeschritts: Art + 2 (albedo 4, emission 5, final 6, surface 9, normal 10,
                ! normal-world 11).
                emits(n) = 4 + kind - OUT_ALBEDO
                registers(n) = modulo(head / 256**k, 8)
                kinds = ior(kinds, 2**(kind - OUT_ALBEDO))
            end do
            if (n == 0 .or. head < 8) then
                values = 0
                return
            end if
            call append(stream, color, SELECT_COLOR, emits(:n), registers(:n), status)
            if (status /= UV_SPECIAL_OK) then
                values = 0
                return
            end if
            tail(MAP_COUNT) = int(kinds, c_int32_t)
        end if
        ! Die Familie hängt von allen Anweisungen einschließlich der Ausgaben des Teils ab.
        procedural = .false.
        do k = 0, step - 1
            if (any(stream(4 * k) == [UV_SPECIAL_RAMP, UV_SPECIAL_NOISE, UV_SPECIAL_PATTERN, UV_SPECIAL_UV_FRAME])) &
                procedural = .true.
        end do
        long = procedural .or. step > UV_SPECIAL_STEPS
        light = 0
        if (size(maps) >= 10) light = int(iand(maps(10), 65535_c_int32_t))
        ! Schutz: Ein Lichtprogramm gibt es nur in *_uvlit (64 Schritte, ohne Rampe); der Ladeweg weist beides schon ab,
        ! hier gilt es für jeden Aufrufer, bevor ein Wert ab UV_LIGHT_FIRST steht.
        if (light /= 0 .and. long) then
            status = merge(UV_SPECIAL_BROKEN, UV_SPECIAL_TOO_LONG, procedural)
            values = 0
            return
        end if
        chosen = merge(UV_FAMILY_PROC, merge(UV_FAMILY_LIT, UV_FAMILY_SPEC, light /= 0), long)
        steps = merge(MAX_UV_PROC_STEPS, UV_SPECIAL_STEPS, long)
        try_short = procedural
        if (present(allow_short)) try_short = try_short .and. allow_short
        if (try_short) then
            if (pack_short(stream, step, values)) then
                chosen = UV_FAMILY_SHORT
                steps = UV_SHORT_STEPS
            end if
        end if
        if (chosen /= UV_FAMILY_SHORT) values(0:4 * steps - 1) = stream(0:4 * steps - 1)
        values(4 * steps:4 * steps + MAP_COUNT) = tail
        ! Das Lichtprogramm in seinem eigenen Strom (ohne Ausgabeschritt), dahinter Register plus 1, Glanz und die
        ! Teilkarten, die es liest.
        if (light /= 0) then
            status = UV_SPECIAL_BROKEN
            if (light > HEADS .or. light > size(words, 2)) then
                values = 0
                return
            end if
            head = int(words(4, light))
            if (head < 8 .or. modulo(head, 256) / 8 /= OUT_DIFFUSE) then
                values = 0
                return
            end if
            step = 0
            call append(values(UV_LIGHT_FIRST:UV_LIGHT_FIRST + 4 * UV_LIGHT_SPECIAL_STEPS - 1), light, SELECT_LIGHT, &
                        [integer ::], [integer ::], status)
            if (status /= UV_SPECIAL_OK) then
                values = 0
                return
            end if
            used_maps = 0
            first = int(words(1, light))
            do j = 1, int(words(2, light))
                if (words(1, first + j) == UV_SPECIAL_MAP) used_maps = ior(used_maps, 2**int(words(4, first + j)))
            end do
            values(UV_LIGHT_FIRST + 4 * UV_LIGHT_SPECIAL_STEPS) = int(modulo(head, 8) + 1, c_int32_t)
            values(UV_LIGHT_FIRST + 4 * UV_LIGHT_SPECIAL_STEPS + 1) = merge(1_c_int32_t, 0_c_int32_t, btest(maps(10), 16))
            values(UV_LIGHT_FIRST + 4 * UV_LIGHT_SPECIAL_STEPS + 2) = int(used_maps, c_int32_t)
        end if
        ! Eckpunktprogramme: je verschiedenem Platz einmal gerechnet, dahinter je Ergebnis, das ihn nennt, ein
        ! Ausgabeschritt mit dem Register des genannten Ausgangs. Ohne vertex_values (Prüfungen des Fragmentstroms)
        ! bleiben sie unbeachtet. Wie weit der Strom reicht, sagt die Länge des Puffers (128 schmal, 384 breit);
        ! vertex_wide nennt dem Renderer, ob die breiten Shader nötig sind.
        if (.not. present(vertex_values)) then
            if (present(family)) family = chosen
            return
        end if
        step = 0
        do k = 1, OUTPUTS
            slot = int(iand(maps(4 + k), 65535_c_int32_t))
            if (maps(4 + k) == 0) cycle
            if (slot <= 0 .or. slot > HEADS .or. slot > size(words, 2) .or. maps(4 + k) < 0 .or. &
                ishft(maps(4 + k), -16) >= OUTPUTS) then
                status = UV_SPECIAL_BROKEN
            else if (any(iand(maps(5:4 + k - 1), 65535_c_int32_t) == slot)) then
                cycle
            else
                n = 0
                do i = k, OUTPUTS
                    if (iand(maps(4 + i), 65535_c_int32_t) /= slot) cycle
                    n = n + 1
                    emits(n) = i - 1
                    registers(n) = register_of(slot, int(ishft(maps(4 + i), -16)))
                end do
                ! Auswahl 9..12: das erste Ergebnis k, das den Platz nennt (die früheren tun es nicht, oben).
                call append(vertex_values, slot, SELECT_VERTEX + k, emits(:n), registers(:n), status)
            end if
            if (status /= UV_SPECIAL_OK) then
                values = 0
                vertex_values = 0
                return
            end if
        end do
        if (present(vertex_wide)) vertex_wide = step > UV_VERTEX_SPECIAL_STEPS
        if (present(family)) family = chosen

    contains

        ! Register des Ausgangs output (0..3) des Programms auf Platz at: Unter 8 ist das vierte Wort des Kopfs das eine
        ! Ergebnisregister (UV-Programme), sonst das Ausgangswort eines Materialprogramms.
        integer function register_of(at, output) result(reg)
            integer, intent(in) :: at, output
            reg = int(words(4, at))
            if (reg >= 8) reg = modulo(reg / 256**output, 8)
        end function register_of

        ! Hängt das Programm auf Platz at an den Strom stream an (ab Schritt step), dahinter je Ausgang in outputs einen
        ! Ausgabeschritt (Quelle das Register in sources, Angabe der Ausgang). selector: die Auswahl seiner Konstanten
        ! (oben). Zu lang: UV_SPECIAL_TOO_LONG; kaputter Kopf oder Uhr außerhalb der Maske: UV_SPECIAL_BROKEN.
        subroutine append(stream, at, selector, outputs, sources, outcome)
            integer(c_int32_t), intent(inout) :: stream(0:)
            integer, intent(in) :: at, selector, outputs(:), sources(:)
            integer, intent(out) :: outcome
            integer :: j, n

            outcome = UV_SPECIAL_BROKEN
            first = int(words(1, at))
            count = int(words(2, at))
            if (count <= 0 .or. first < HEADS .or. first + count > size(words, 2)) return
            outcome = UV_SPECIAL_TOO_LONG
            if (4 * (step + count + size(outputs)) > size(stream)) return
            outcome = UV_SPECIAL_BROKEN
            do j = 1, count
                op = int(words(1, first + j))
                given = int(words(4, first + j))
                if (op == OP_CONST) given = selector * 256 + given
                if (op == UV_SPECIAL_RAMP .or. op == UV_SPECIAL_NOISE .or. op == UV_SPECIAL_PATTERN) &
                    given = (given / AT_FIELD) * AT_FIELD + selector * 256 + modulo(given, AT_FIELD)
                if (op == OP_TIME) then
                    clock = given
                    if (clock < 0 .or. clock > 15) return
                    if (.not. btest(maps(4), clock)) return
                    given = popcnt(iand(maps(4), int(2**clock - 1, c_int32_t)))
                end if
                stream(4 * step:4 * step + 3) = [words(1, first + j), words(2, first + j), words(3, first + j), &
                                                 int(given, c_int32_t)]
                step = step + 1
            end do
            do n = 1, size(outputs)
                stream(4 * step:4 * step + 3) = int([OP_EMIT, 0, sources(n), outputs(n)], c_int32_t)
                step = step + 1
            end do
            outcome = UV_SPECIAL_OK
        end subroutine append
    end subroutine specialize_uv_programs

    ! Wählt für jede Anweisung den frühesten freien Platz ihrer Art. Bei Überlauf übernimmt der Aufrufer
    ! den unveränderten logischen Strom. Der ganze Puffer (auch hinter dem letzten Ausgang) gehört zum Schlüssel.
    logical function pack_short(stream, count, values) result(fits)
        integer(c_int32_t), intent(in) :: stream(0:)
        integer, intent(in) :: count
        integer(c_int32_t), intent(out) :: values(0:)
        integer :: slot, used
        logical :: heavy
        values = 0
        used = 0
        do slot = 0, UV_SHORT_STEPS - 1
            if (used == count) exit
            heavy = any(stream(4 * used) == [UV_SPECIAL_NOISE, UV_SPECIAL_RAMP, UV_SPECIAL_PATTERN, UV_SPECIAL_UV_FRAME])
            if (heavy .neqv. (slot < 40 .and. mod(slot, 5) == 4)) cycle
            values(4 * slot:4 * slot + 3) = stream(4 * used:4 * used + 3)
            used = used + 1
        end do
        fits = used == count
    end function pack_short

    ! Vertragslänge für create_pipeline: spec 263, lit 362, proc 519, short 199.
    pure integer function uv_special_length(family) result(length)
        integer, intent(in) :: family
        select case (family)
        case (UV_FAMILY_SHORT)
            length = 4 * UV_SHORT_STEPS + 7
        case (UV_FAMILY_LIT)
            length = UV_SPECIAL_CONSTANTS
        case (UV_FAMILY_PROC)
            length = UV_SPECIAL_VALUES
        case default
            length = UV_LIGHT_FIRST
        end select
    end function uv_special_length

end module uv_specialization
