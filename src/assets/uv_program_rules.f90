! Zuweisung von UV-Programmen je Modell, Material und Karte: dauerhafte Regeln vor dem Laden, die ihre Programme
! festhalten. Der Ladeweg (models.f90) liest sie über describe in einen Vierer je Teil, den der Fragment-Shader als
! UvDraw.maps bekommt; Weltleeren und F5 erhalten sie wie andere Modellregeln. Der Vierer dahinter nennt die
! Eckpunktprogramme des Teils (UvDraw.vertices): Die Liste :vertex einer Karte sind die Eckpunktergebnisse 0..3 des
! ganzen Teils; alle Karten eines Teils, die eine nennen, nennen dieselbe. Dazu je Modell und Material die
! Abhängigkeitskarte für `sample 0` (Bilddatei, Farbraum, Rand, Filter, Mips) und je Teil eine Basiswahl für `basis`,
! außerdem je Modell und Material eine Materialregel (Farb-, Licht- und Eckpunktprogramme, Glanz, Nebel, vier
! Parametervierer) und die Programmkarten 1..3. Der Ladeweg liest eine Materialregel in dieselben Wörter je Teil
! (Wort 9: Farbprogramm, 13..28: Parameter). Es wirken Farbprogramm, Eckpunktprogramme, Programmkarten (3 als Würfel),
! rohe Attribute _MP_k, die Modellmatrix und das Lichtprogramm (Wort 10: Platz, Glanz der Engine ab Bit 16; Wort 9
! Bit 22), das nur spezialisiert läuft: Der Ladeweg weist einen Teil ab, dessen Programme nicht in die Ströme der
! Spezialisierung passen.
module uv_program_rules
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: uv_programs
    use :: uv_program_maps, only: UV_COLOR_NUMERIC, UV_COLOR_SRGB, UV_WRAP_REPEAT, UV_WRAP_BORDER, &
        UV_MIP_FOLLOW, UV_MIP_NEAREST, UV_MIP_LINEAR
    use :: model_rules, only: model_rule_index
    use :: image_names, only: MAX_IMAGE_NAME, longest_image_name
    implicit none
    private
    integer, parameter, public :: UV_MAPS = 6 ! Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission.
    integer, parameter, public :: UV_MAP_COLOR = 0, UV_MAP_NORMAL = 1, UV_MAP_SURFACE = 2, UV_MAP_SPECULAR = 3, &
        UV_MAP_SPECULAR_COLOR = 4, UV_MAP_EMISSION = 5
    integer, parameter, public :: UV_BASIS_NONE = 0, UV_BASIS_NATIVE = UV_FRAME_NATIVE, UV_BASIS_ENGINE = UV_FRAME_ENGINE
    ! Die Basis des Teils steht im vierten Wort des Vierers ab diesem Bit (UvDraw.maps.w in mesh.frag).
    integer, parameter, public :: UV_BASIS_SHIFT = 20
    integer, parameter, public :: MAX_UV_RULES = 256 ! Setzer liefert false und lässt den alten Stand bestehen.
    integer, parameter, public :: MAX_UV_PART_FRAGMENTS = 4 ! Verschiedene Fragmentprogramme je Teil; false.
    ! Eckpunktprogramme je Teil (eines je Eckpunktergebnis 0..3): Die Liste einer Regel ist nie länger; was über
    ! die Karten eines Teils nicht zusammenpasst, weist der Ladeweg ab (describe).
    integer, parameter, public :: MAX_UV_PART_VERTICES = UV_VERTEX_RESULTS
    ! Ganzzahlen je Teil für den Shader (model_part%uv_program, draw_batch%uv_program): vier für UvDraw.maps, vier
    ! für UvDraw.vertices (ab Bit 16 der Ausgang eines Eckpunktprogramms mit mehreren Ausgängen), vier für
    ! UvDraw.color (Platz des Farbprogramms, Nebel ab Bit 16, Ausgänge ab Bit 18), sechzehn für die
    ! Materialparameter (Float32-Bits, UvDraw.params) und zwölf für die zusätzlichen Materialvierer je Entity
    ! (UvDraw.dynamic, Wörter 29..40). Nur die ersten zwölf bestimmen die Pipeline.
    integer, parameter, public :: UV_PART_WORDS = 40, UV_PART_COLOR = 9, UV_PART_PARAMS = 13, UV_PART_EXTRA = 29, &
        UV_PART_PIPELINE = 12
    integer, parameter, public :: UV_COLOR_FOG_SHIFT = 16, UV_COLOR_KINDS_SHIFT = 18
    ! Wort 9, Bit 24 und 25 die Ausgänge surface und normal des Farbprogramms (Bit 18..20
    ! tragen albedo, emission, final; 21..23 sind belegt).
    integer, parameter, public :: UV_COLOR_KINDS2_SHIFT = 24
    ! Wort 9, Bit 21: Ein Programm des Teils braucht die Stufe 1 des Interpreters (uv_program%extended).
    integer, parameter, public :: UV_PART_EXTENDED_BIT = 21
    ! Wort 10 (UvDraw.color.y) das Lichtprogramm, Platz in Bit 0..15, ab Bit 16 der Glanz der Engine (:specular);
    ! Wort 9 Bit 22 sagt, dass der Teil eines hat (so zählt ein Teil mit Lichtprogramm ohne Farbprogramm überall als
    ! Teil mit Programm, wo Wort 9 gefragt wird).
    integer, parameter, public :: UV_PART_LIGHT = 10, UV_LIGHT_SPECULAR_SHIFT = 16, UV_PART_LIGHT_BIT = 22
    ! Wort 9, Bit 23: Der Teil bekommt die Tiefenkopie nach dem deckenden Durchgang (Materialregel :scene-depth);
    ! der Renderer wählt daran die Shadervariante mit dem Tiefensampler und macht die Kopie.
    integer, parameter, public :: UV_PART_SCENE_DEPTH_BIT = 23
    ! Wort 9, Bit 26 „Vertexfarbe getrennt“: Ein Programm der Materialregel liest vertex-color. Die Grundfarbe des
    ! Teils (in_base_color, base-color) ist dann Faktor mal Tönung ohne COLOR_0; die Eckpunktfarbe wirkt nur über die
    ! Operation. Ohne Bit unverändert (glTF: COLOR_0 multipliziert die Grundfarbe).
    integer, parameter, public :: UV_PART_VERTEX_COLOR_BIT = 26
    ! Wort 9, Bit 27 „Stufe 2“: Das Farbprogramm rechnet live Prozedurales (etwa ramp). Der Renderer
    ! zeichnet den Teil spezialisiert mit der Familie *_uvspecproc, im Rückfall mit der Stufe 2 des Interpreters
    ! (SpecId 0 = 2, eigene Pipelineachse). Ein Teil mit Lichtprogramm kann es nicht haben (die *_uvlit-Fassungen
    ! tragen den Code nicht; die Materialregel weist es ab).
    integer, parameter, public :: UV_PART_PROCEDURAL_BIT = 27
    ! Wort 9, Bit 28: Das Farbprogramm gibt eine Normale in der Welt aus (Ausgang normal-world; Bit 24/25 tragen
    ! surface und normal, 26 und 27 sind belegt). mesh.frag nimmt sie ohne Tangentenbasis als Schattierungsnormale.
    integer, parameter, public :: UV_PART_NORMAL_WORLD_BIT = 28
    ! Schritte der Ströme der Spezialisierung (UV_SPECIAL_STEPS, UV_VERTEX_SPECIAL_STEPS in
    ! src/render/uv_specialization.f90; der Lader liest die Module des Renderers nicht, beide müssen übereinstimmen).
    ! Ein Lichtprogramm gibt es nur spezialisiert: Passen die Programme eines Teils mit Lichtprogramm nicht hinein,
    ! weist der Ladeweg ihn ab. Der Eckpunktstrom nimmt bei Bedarf die breite
    ! Fassung mit 96 Schritten (UV_VERTEX_WIDE_STEPS); die Grenze des Ladewegs ist deshalb 96.
    integer, parameter, public :: UV_FRAGMENT_STREAM = 64, UV_VERTEX_STREAM = 32, UV_VERTEX_WIDE_STREAM = 96
    ! Ohne Lichtprogramm nimmt die Familie *_uvspecproc bis 128 Schritte (MAX_UV_PROC_STEPS im Renderer; beide müssen
    ! übereinstimmen). Mit Lichtprogramm bleibt UV_FRAGMENT_STREAM die Grenze des Ladewegs.
    integer, parameter, public :: UV_FRAGMENT_LONG_STREAM = 128
    ! Verschiedene Materialuhren, die die Fragment- und Eckpunktprogramme eines Teils zusammen lesen: Ihre Werte reisen
    ! in drei Vierern des Blocks UvDraw (80 Bytes in beiden Stufen). Setzer liefert false, der Ladeweg
    ! weist das Modell ab.
    integer, parameter, public :: MAX_UV_PART_CLOCKS = 12
    ! Programme, die nur eine Materialregel annimmt (uv_program%material).
    character(len=*), parameter :: MATERIAL_ONLY = 'UV-Programm: Ein Materialprogramm (Stufe Licht, andere Ausgänge ' // &
        'als ein uv oder vertex, map, param, sample 1 und 2, cube, shading_normal, light, attribute, model) nimmt ' // &
        'keine Kartenregel, nur eine Materialregel (set-model-material-program).'
    ! Materialregel: direkter Glanz neben einem Lichtprogramm, Nebel des Ausgangs final, bis zu zwei
    ! Eckpunktprogramme (zusammen höchstens vier Ausgänge), vier Parametervierer für `param 0..3`.
    integer, parameter, public :: MATERIAL_SPECULAR_NONE = 0, MATERIAL_SPECULAR_ENGINE = 1
    integer, parameter, public :: MATERIAL_FOG_NONE = 0, MATERIAL_FOG_ATTENUATE = 1, MATERIAL_FOG_FULL = 2
    integer, parameter, public :: MATERIAL_VERTEX_PROGRAMS = 2
    ! Programmkarten der Materialregel: 1 und 2 zweidimensional, 3 und 4 Würfel; 0 ist die Abhängigkeitskarte.
    integer, parameter, public :: FIRST_PROGRAM_MAP = 1, LAST_PROGRAM_MAP = UV_CUBE_MAP2
    ! color, light und vertex 0 heißen keins; alle drei 0 ist die ausdrückliche Angabe „kein Materialprogramm“.
    ! Die Regel trägt dazu die Basis des Teils für `from-basis` (0 keine, 1 native, 2 engine); sie muss mit
    ! den Kartenregeln desselben Teils übereinstimmen (describe).
    type, public :: material_assignment
        integer :: color = 0, light = 0
        integer :: vertex(MATERIAL_VERTEX_PROGRAMS) = 0
        integer :: specular = MATERIAL_SPECULAR_NONE
        integer :: fog = MATERIAL_FOG_ATTENUATE
        integer :: basis = UV_BASIS_NONE
        ! Der Teil liest nach dem deckenden Durchgang die Tiefenkopie (`scene-depth` oder `scene-distance`). Genau
        ! dann, wenn eines seiner Programme das Bit UV_READS_SCENE_DEPTH trägt; nur auf durchscheinend gezeichneten
        ! Teilen (der Ladeweg weist eine deckende Mischart ab). Steht als Bit im Wort 9 des Teils.
        logical :: scene_depth = .false.
        real(c_float) :: params(4, UV_PARAMS) = 0
        ! Programm der Maske im Schatten (nur Ausgang surface, Maske in z, 4 in w), 0 keins. Es teilt
        ! Parameter, Uhren und Programmkarten mit dem Farbprogramm und wirkt nur, wenn der Teil ausgestanzt ist.
        integer :: shadow = 0
    end type
    type :: material_rule
        character(len=:), allocatable :: path, material
        type(material_assignment) :: assignment
    end type
    ! fragment 0 ist die ausdrückliche Angabe „kein Programm“ (sperrt eine Modellregel für dieses Material).
    type, public :: uv_assignment
        integer :: fragment = 0
        integer :: vertex(UV_VERTEX_RESULTS) = 0
        integer :: basis = UV_BASIS_NONE
    end type
    type :: uv_rule
        character(len=:), allocatable :: path, material
        integer :: map = -1
        type(uv_assignment) :: assignment
    end type
    ! Abhängigkeitskarte: Bilddatei (aufgelöster Pfad; leer heißt ausdrücklich keine und sperrt die Modellregel für
    ! dieses Material), Farbraum ausdrücklich (UV_COLOR_NUMERIC Zahlen ohne Kurve, UV_COLOR_SRGB Farbe), Rand je Achse
    ! (1 wiederholen, 2 Rand, 3 spiegeln), nächster Nachbar oder linear, Mips. mip_filter 0 folgt dem Filter,
    ! 1 nimmt die nächste Stufe, 2 mischt linear; unabhängig vom Filter innerhalb einer Stufe.
    type, public :: uv_dependent_map
        character(len=:), allocatable :: image
        integer :: color_space = UV_COLOR_NUMERIC
        integer :: wrap(2) = UV_WRAP_REPEAT
        integer :: anisotropy = 0 ! Ausdrücklich 2/4/8/16, 0 behält den Sampler der Vorgabe.
        logical :: nearest = .false., mips = .true.
        integer :: mip_filter = UV_MIP_FOLLOW ! 0 wie der Filter, 1 nächste Stufe, 2 linear.
    end type
    type :: uv_dependent_rule
        character(len=:), allocatable :: path, material
        type(uv_dependent_map) :: map
    end type
    ! Programmkarte: dieselbe Angabe wie die Abhängigkeitskarte, je Platz 1..3.
    type :: program_map_rule
        character(len=:), allocatable :: path, material
        integer :: slot = 0
        type(uv_dependent_map) :: map
    end type
    type, public :: uv_program_registry
        type(uv_program_pool) :: programs
        ! Zählt die Teile, die beim Bauen eines Modells ein Programm bekamen (models.f90): Danach sucht die Engine die
        ! Teile mit Programm neu zusammen, deren spezialisierte Pipelines der Renderer vorab anlegt.
        integer :: built = 0
        type(uv_rule), private :: rules(MAX_UV_RULES)
        type(model_rule_index), private :: index, dependent_index
        type(uv_dependent_rule), private :: dependents(MAX_UV_RULES)
        type(model_rule_index), private :: material_index, program_map_index
        type(material_rule), private :: materials(MAX_UV_RULES)
        type(program_map_rule), private :: program_maps(MAX_UV_RULES)
    contains
        procedure :: set => set_rule
        procedure :: get => get_rule
        procedure :: set_dependent
        procedure :: get_dependent
        procedure :: dependent_count
        procedure :: set_material
        procedure :: get_material
        procedure :: set_material_params, accept_part_params
        procedure :: material_params
        procedure :: rule_governs
        procedure :: material_count
        procedure :: set_program_map
        procedure :: get_program_map
        procedure :: program_map_count
        procedure :: rule_count
        procedure :: has_programs
        procedure :: describe
        procedure :: destroy => destroy_registry
    end type
    public :: check_assignment, check_material, map_mip_nearest, uv_map_layers
contains
    ! Prüft eine Zuweisung gegen den Vorrat: Stufen, gelesene Eckpunktergebnisse, Basiswahl.
    subroutine check_assignment(pool, a, error)
        type(uv_program_pool), intent(in) :: pool
        type(uv_assignment), intent(in) :: a
        character(len=:), allocatable, intent(out) :: error
        type(uv_program) :: fragment, vertex
        logical :: found
        integer :: k
        error = ''
        if (a%fragment == 0) then
            error = 'UV-Programm: „kein Programm“ nimmt weder Eckpunktprogramme noch Basis.'
            if (any(a%vertex /= 0) .or. a%basis /= UV_BASIS_NONE) return
            error = ''
            return
        end if
        call pool%fetch(a%fragment, fragment, found)
        error = 'UV-Programm: Fragmentprogramm unbekannt oder freigegeben.'
        if (.not. found) return
        error = 'UV-Programm: Das Programm einer Karte muss ein Fragmentprogramm sein.'
        if (fragment%stage /= UV_STAGE_FRAGMENT) return
        error = MATERIAL_ONLY
        if (fragment%material) return
        ! Die Liste hat keine Lücken: Ergebnis k gehört dem k-ten Programm.
        error = 'UV-Programm: Die Liste der Eckpunktprogramme hat eine Lücke.'
        do k = 2, UV_VERTEX_RESULTS
            if (a%vertex(k) /= 0 .and. a%vertex(k - 1) == 0) return
        end do
        do k = 1, UV_VERTEX_RESULTS
            if (a%vertex(k) /= 0) then
                call pool%fetch(a%vertex(k), vertex, found)
                error = 'UV-Programm: Eckpunktprogramm unbekannt oder freigegeben.'
                if (.not. found) return
                error = 'UV-Programm: Eckpunktergebnis braucht ein Eckpunktprogramm.'
                if (vertex%stage /= UV_STAGE_VERTEX) return
                error = MATERIAL_ONLY
                if (vertex%material) return
            end if
            ! Jedes gelesene Ergebnis braucht ein Programm. Ein Programm der Liste, das diese Karte nicht liest, darf
            ! eine andere Karte des Teils lesen (die Liste gilt dem ganzen Teil; describe prüft beim Laden).
            error = 'UV-Programm: Das Fragmentprogramm liest ein Eckpunktergebnis (vertex 0..3) ohne Eckpunktprogramm.'
            if (a%vertex(k) == 0 .and. iand(fragment%inputs, UV_USES_VERTEX(k - 1)) /= 0) return
        end do
        error = 'UV-Programm: Basis 0 (keine), 1 (native) oder 2 (engine), genau dann ungleich 0, wenn basis oder ' // &
                'from-basis gelesen wird.'
        if (a%basis < UV_BASIS_NONE .or. a%basis > UV_BASIS_ENGINE) return
        if ((a%basis /= UV_BASIS_NONE) .neqv. &
            (iand(fragment%inputs, ior(UV_USES_BASIS, UV_USES_FROM_BASIS)) /= 0)) return
        error = ''
    end subroutine check_assignment

    ! Vollständiger Ersatz der Regel für (Pfad, Material, Karte); inherit nimmt die eigene Regel zurück.
    ! Atomar: Bei Fehler bleiben Regeln und Halter unverändert und error nennt den Grund.
    logical function set_rule(self, path, material, map, inherit, a, error) result(ok)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: map
        logical, intent(in) :: inherit
        type(uv_assignment), intent(in) :: a
        character(len=:), allocatable, intent(out) :: error
        type(uv_rule) :: candidate(MAX_UV_RULES)
        type(model_rule_index) :: candidate_index
        type(uv_assignment) :: old
        integer :: i, selected, k
        integer :: ids(1 + UV_VERTEX_RESULTS)
        ok = .false.; selected = 0
        error = 'UV-Programm: Pfad 1..1024 und Materialname bis 1024 Zeichen.'
        if (len(path) == 0 .or. len(path) > 1024 .or. len(material) > 1024) return
        error = 'UV-Programm: Karte 0..5 (Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission).'
        if (map < 0 .or. map >= UV_MAPS) return
        if (.not. inherit) then
            call check_assignment(self%programs, a, error)
            if (len(error) > 0) return
        end if
        selected = self%index%exact(path, material, map)
        error = ''
        if (selected == 0) then
            ok = inherit
            if (inherit) return
            selected = self%index%vacant(MAX_UV_RULES)
        end if
        error = 'UV-Programm: Vorrat von 256 Regeln erschöpft.'
        if (selected == 0) return
        candidate = self%rules
        candidate_index = self%index
        old = candidate(selected)%assignment
        candidate(selected) = uv_rule()
        if (inherit) then
            call candidate_index%remove(path, material, map)
        else
            call candidate_index%put(path, material, selected, map)
            candidate(selected)%path = path
            candidate(selected)%material = material
            candidate(selected)%map = map
            candidate(selected)%assignment = a
        end if
        error = 'UV-Programm: Je Teil höchstens 4 verschiedene Fragment- und 4 verschiedene Eckpunktprogramme, ' // &
                'zusammen höchstens 12 Materialuhren.'
        if (.not. limits_ok(candidate, candidate_index, self%programs, path)) return
        ! Neue Halter vor dem Lösen der alten: Dieselbe Kennung in alter und neuer Regel bleibt so am Leben.
        ids = [a%fragment, a%vertex]
        if (.not. inherit) then
            do k = 1, size(ids)
                if (ids(k) == 0) cycle
                if (.not. self%programs%retain(ids(k))) then
                    do i = 1, k - 1
                        if (ids(i) /= 0) call self%programs%drop(ids(i))
                    end do
                    error = 'UV-Programm: Halter nicht verfügbar.'
                    return
                end if
            end do
        end if
        if (old%fragment /= 0) call self%programs%drop(old%fragment)
        do k = 1, UV_VERTEX_RESULTS
            if (old%vertex(k) /= 0) call self%programs%drop(old%vertex(k))
        end do
        self%rules = candidate
        self%index = candidate_index
        error = ''
        ok = .true.
    end function set_rule

    ! Wirksame Zuweisung je Karte: Materialregel vor Modellregel (Material leer). found trennt Vererbung von einer
    ! ausdrücklichen Regel; deren fragment 0 heißt „kein Programm“.
    subroutine get_rule(self, path, material, map, a, found)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: map
        type(uv_assignment), intent(out) :: a
        logical, intent(out) :: found
        integer :: selected
        selected = self%index%effective(path, material, map)
        found = selected > 0
        a = uv_assignment()
        if (found) a = self%rules(selected)%assignment
    end subroutine get_rule

    ! Für den Pfad: das Modell ohne Materialnamen und jedes Material mit eigener Regel einzeln zählen.
    logical function limits_ok(rules, index, pool, path) result(ok)
        type(uv_rule), intent(in) :: rules(:)
        type(model_rule_index), intent(in) :: index
        type(uv_program_pool), intent(in) :: pool
        character(len=*), intent(in) :: path
        integer :: i
        ok = part_ok(rules, index, pool, path, '')
        do i = 1, size(rules)
            if (.not. ok) return
            if (.not. allocated(rules(i)%path)) cycle
            if (rules(i)%path /= path .or. rules(i)%material == '') cycle
            ok = part_ok(rules, index, pool, path, rules(i)%material)
        end do
    end function
    logical function part_ok(rules, index, pool, path, material) result(ok)
        type(uv_rule), intent(in) :: rules(:)
        type(model_rule_index), intent(in) :: index
        type(uv_program_pool), intent(in) :: pool
        character(len=*), intent(in) :: path, material
        integer :: fragments(UV_MAPS), vertices(UV_MAPS * UV_VERTEX_RESULTS)
        integer :: map, s, k, nf, nv, clocks
        type(uv_program) :: program
        logical :: found
        ! Verschiedene Eckpunktprogramme zählen nur für die Uhren: Dass alle Karten dieselbe Liste nennen (höchstens
        ! vier), prüft erst das Laden, damit sich eine Liste Karte für Karte umstellen lässt.
        nf = 0; nv = 0; clocks = 0
        do map = 0, UV_MAPS - 1
            s = index%effective(path, material, map)
            if (s == 0) cycle
            associate (a => rules(s)%assignment)
                if (a%fragment /= 0) then
                    if (.not. any(fragments(1:nf) == a%fragment)) then
                        nf = nf + 1; fragments(nf) = a%fragment
                        call pool%fetch(a%fragment, program, found)
                        if (found) clocks = ior(clocks, program%clocks)
                    end if
                end if
                do k = 1, UV_VERTEX_RESULTS
                    if (a%vertex(k) == 0) cycle
                    if (any(vertices(1:nv) == a%vertex(k))) cycle
                    nv = nv + 1; vertices(nv) = a%vertex(k)
                    call pool%fetch(a%vertex(k), program, found)
                    if (found) clocks = ior(clocks, program%clocks)
                end do
            end associate
        end do
        ok = nf <= MAX_UV_PART_FRAGMENTS .and. popcnt(clocks) <= MAX_UV_PART_CLOCKS
    end function

    ! Ob für den Pfad irgendeine Karte ein Programm nennt oder eine Materialregel ein Farb- oder Lichtprogramm (nur
    ! dann liest der Lader die Eingaben der Programme).
    logical function has_programs(self, path) result(yes)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path
        integer :: i
        yes = .false.
        do i = 1, MAX_UV_RULES
            if (.not. allocated(self%rules(i)%path)) cycle
            if (self%rules(i)%path /= path .or. self%rules(i)%assignment%fragment == 0) cycle
            yes = .true.
            return
        end do
        do i = 1, MAX_UV_RULES
            if (.not. allocated(self%materials(i)%path)) cycle
            if (self%materials(i)%path /= path) cycle
            if (self%materials(i)%assignment%color == 0 .and. self%materials(i)%assignment%light == 0) cycle
            yes = .true.
            return
        end do
    end function

    ! Wirksame Programme eines geladenen Teils für den Shader (UvDraw.maps und UvDraw.vertices): Plätze der
    ! Fragmentprogramme je Karte zu 16 Bit (Karte 0 und 1 im ersten Wort, 2 und 3 im zweiten, 4 und 5 im dritten; 0
    ! keins), im vierten Wort die Maske der Materialuhren, die Fragment- und Eckpunktprogramme zusammen lesen, und ab Bit
    ! 20 (UV_BASIS_SHIFT) die Basis des Teils; Wort 5..8 die Plätze der Eckpunktprogramme für die Ergebnisse 0..3
    ! maps sind die Karten mit Programm (Bit k für Karte k, Bit 6 für ein Farbprogramm), inputs die
    ! Eingaben aller Programme (UV_USES_*). Was über die Karten nicht zusammenpasst (verschiedene Listen der
    ! Eckpunktprogramme, ein Eckpunktprogramm, das keine Karte liest, verschiedene Basen), weist error ab; sonst ist
    ! error leer. Ohne Programm ist descriptor null. Ob es die Abhängigkeitskarte und Tangenten gibt, prüft der Ladeweg
    ! (models.f90, describe_programs).
    ! Eine Materialregel mit Farbprogramm, die schon im Bild wirkt, kommt dazu: Wort 9 (UV_PART_COLOR) Platz des
    ! Farbprogramms, Nebel ab Bit 16, Ausgänge ab Bit 18 (albedo, emission, final); Wort 13..28 die Parameter als
    ! Float32-Bits, Wort 29..40 die zusätzlichen Materialvierer je Entity (Vorgabe null), Bit 21 von Wort 9,
    ! wenn ein Programm des Teils die Stufe 1 des Interpreters braucht (auch ohne
    ! Farbprogramm); ihre Eckpunktprogramme füllen Wort 5..8 (Platz plus Ausgang · 65536, in Listenfolge) oder müssen
    ! dieselbe Liste ergeben wie die Kartenregeln. color_reads nennt, was das Farbprogramm liest (UV_READS_*), final
    ! ob es final ausgibt. vertex_reads nennt, was die Eckpunktprogramme der Materialregel lesen (UV_READS_*:
    ! Attribute, Modellmatrix). Das Lichtprogramm steht in Wort 10 (Platz, Glanz ab Bit 16) mit Bit 22 in Wort 9 und
    ! Bit 7 in maps; light_reads nennt, was es liest. Ein Teil mit Lichtprogramm, dessen Programme nicht in die Ströme
    ! der Spezialisierung passen (UV_FRAGMENT_STREAM, UV_VERTEX_STREAM), weist error ab: Lichtprogramme gibt es nur
    ! spezialisiert.
    ! shadow_word ist das Wort 9 für den Schatten des Teils (Platz des Schattenprogramms, Ausgang surface,
    ! Stufe des Interpreters, Bit 26 wie im Bild), 0 ohne Schattenprogramm.
    subroutine describe(self, path, material, descriptor, maps, inputs, error, color_reads, final, vertex_reads, &
                        light_reads, sample_layers, shadow_word)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer(c_int32_t), intent(out) :: descriptor(UV_PART_WORDS)
        integer, intent(out) :: maps, inputs
        character(len=:), allocatable, intent(out) :: error
        integer, intent(out), optional :: color_reads, vertex_reads, light_reads
        logical, intent(out), optional :: final
        ! Je Programmkarte 1 und 2 die Zahl der Schichten, die Farb- und Lichtprogramm mindestens brauchen.
        integer, intent(out), optional :: sample_layers(UV_SAMPLE_MAPS - 1)
        integer(c_int32_t), intent(out), optional :: shadow_word
        type(uv_assignment) :: a
        type(material_assignment) :: rule
        type(uv_program) :: program
        logical :: found, listed, ruled
        integer :: map, slot, clocks, k, j, read_results, basis, kinds, kinds2, n, steps
        integer :: vertices(UV_VERTEX_RESULTS), seen(UV_MAPS + 1)
        character(len=300) :: reason
        integer(c_int32_t) :: from_rule(UV_VERTEX_RESULTS)
        logical :: extended, procedural
        descriptor = 0; maps = 0; inputs = 0; clocks = 0; basis = UV_BASIS_NONE; extended = .false.
        procedural = .false.
        vertices = 0; listed = .false.; read_results = 0
        if (present(color_reads)) color_reads = 0
        if (present(vertex_reads)) vertex_reads = 0
        if (present(final)) final = .false.
        if (present(light_reads)) light_reads = 0
        if (present(sample_layers)) sample_layers = 0
        if (present(shadow_word)) shadow_word = 0
        error = ''
        do map = 0, UV_MAPS - 1
            call self%get(path, material, map, a, found)
            if (.not. found .or. a%fragment == 0) cycle
            slot = self%programs%resolve(a%fragment)
            call self%programs%fetch(a%fragment, program, found)
            if (slot == 0 .or. .not. found) then
                error = 'UV-Programm: Fragmentprogramm unbekannt oder freigegeben.'
                return
            end if
            ! Eine Basis je Teil (der Shader baut sie einmal je Bildpunkt); Karten ohne basis wählen keine.
            if (a%basis /= UV_BASIS_NONE) then
                if (basis /= UV_BASIS_NONE .and. basis /= a%basis) then
                    error = 'UV-Programm: Die Karten eines Teils wählen verschiedene Basen (:basis).'
                    descriptor = 0; maps = 0; inputs = 0
                    return
                end if
                basis = a%basis
            end if
            if (any(a%vertex /= 0)) then
                if (listed .and. any(a%vertex /= vertices)) then
                    error = 'UV-Programm: Die Karten eines Teils nennen verschiedene Eckpunktprogramme (:vertex).'
                    return
                end if
                listed = .true.; vertices = a%vertex
            end if
            do k = 0, UV_VERTEX_RESULTS - 1
                if (iand(program%inputs, UV_USES_VERTEX(k)) /= 0) read_results = ior(read_results, 2**k)
            end do
            maps = ior(maps, 2**map)
            inputs = ior(inputs, program%inputs)
            clocks = ior(clocks, program%clocks)
            extended = extended .or. program%extended
            descriptor(map / 2 + 1) = descriptor(map / 2 + 1) + int(slot * 65536**mod(map, 2), c_int32_t)
        end do
        ! Die Materialregel (Farbprogramm und seine Eckpunktprogramme), auch mit Lichtprogramm allein.
        call self%get_material(path, material, rule, ruled)
        if (ruled) ruled = rule%color /= 0 .or. rule%light /= 0
        from_rule = 0
        if (ruled .and. rule%color /= 0) then
            slot = self%programs%resolve(rule%color)
            call self%programs%fetch(rule%color, program, found)
            if (slot == 0 .or. .not. found) then
                error = 'Materialregel: Farbprogramm unbekannt oder freigegeben.'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            kinds = 0; kinds2 = 0
            do k = 1, program%outputs
                if (program%output_kind(k) == UV_OUT_NORMAL_WORLD) then
                    kinds2 = ior(kinds2, 2**(UV_PART_NORMAL_WORLD_BIT - UV_COLOR_KINDS2_SHIFT))
                else if (program%output_kind(k) >= UV_OUT_SURFACE) then
                    kinds2 = ior(kinds2, 2**(program%output_kind(k) - UV_OUT_SURFACE))
                else
                    kinds = ior(kinds, 2**(program%output_kind(k) - UV_OUT_ALBEDO))
                end if
            end do
            do k = 0, UV_VERTEX_RESULTS - 1
                if (iand(program%inputs, UV_USES_VERTEX(k)) /= 0) read_results = ior(read_results, 2**k)
            end do
            extended = .true.
            procedural = program%procedural
            if (present(color_reads)) color_reads = program%reads
            if (present(sample_layers)) sample_layers = max(sample_layers, program%layers)
            if (present(final)) final = btest(kinds, UV_OUT_FINAL - UV_OUT_ALBEDO)
            maps = ior(maps, 64)
            inputs = ior(inputs, program%inputs)
            clocks = ior(clocks, program%clocks)
            descriptor(UV_PART_COLOR) = int(slot + rule%fog * 2**UV_COLOR_FOG_SHIFT + kinds * 2**UV_COLOR_KINDS_SHIFT + &
                                            kinds2 * 2**UV_COLOR_KINDS2_SHIFT, c_int32_t)
        end if
        ! Das Lichtprogramm (nur spezialisiert; die Stufe 1 des Interpreters braucht es nicht).
        if (ruled .and. rule%light /= 0) then
            slot = self%programs%resolve(rule%light)
            call self%programs%fetch(rule%light, program, found)
            if (slot == 0 .or. .not. found) then
                error = 'Materialregel: Lichtprogramm unbekannt oder freigegeben.'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            do k = 0, UV_VERTEX_RESULTS - 1
                if (iand(program%inputs, UV_USES_VERTEX(k)) /= 0) read_results = ior(read_results, 2**k)
            end do
            if (present(light_reads)) light_reads = program%reads
            if (present(sample_layers)) sample_layers = max(sample_layers, program%layers)
            maps = ior(maps, 128)
            inputs = ior(inputs, program%inputs)
            clocks = ior(clocks, program%clocks)
            descriptor(UV_PART_LIGHT) = int(slot + rule%specular * 2**UV_LIGHT_SPECULAR_SHIFT, c_int32_t)
            descriptor(UV_PART_COLOR) = ibset(descriptor(UV_PART_COLOR), UV_PART_LIGHT_BIT)
        end if
        if (ruled) then
            ! Die Szenentiefe des Teils (Bit 23 in Wort 9); die Materialregel verlangt es genau dann, wenn ein
            ! Programm scene-depth oder scene-distance liest, und der Ladeweg weist deckende Teile ab.
            if (rule%scene_depth) descriptor(UV_PART_COLOR) = ibset(descriptor(UV_PART_COLOR), UV_PART_SCENE_DEPTH_BIT)
            descriptor(UV_PART_PARAMS:UV_PART_PARAMS + 15) = transfer(reshape(rule%params, [16]), 0_c_int32_t, 16)
            ! Die Eckpunktausgänge der Regel in Listenfolge, je Platz plus Ausgang · 65536.
            n = 0
            do k = 1, MATERIAL_VERTEX_PROGRAMS
                if (rule%vertex(k) == 0) cycle
                slot = self%programs%resolve(rule%vertex(k))
                call self%programs%fetch(rule%vertex(k), program, found)
                if (slot == 0 .or. .not. found) then
                    error = 'Materialregel: Eckpunktprogramm unbekannt oder freigegeben.'
                    descriptor = 0; maps = 0; inputs = 0
                    return
                end if
                inputs = ior(inputs, program%inputs)
                clocks = ior(clocks, program%clocks)
                extended = extended .or. program%extended
                if (present(vertex_reads)) vertex_reads = ior(vertex_reads, program%reads)
                do j = 1, program%outputs
                    n = n + 1
                    if (n <= UV_VERTEX_RESULTS) from_rule(n) = int(slot + (j - 1) * 65536, c_int32_t)
                end do
            end do
        end if
        do k = 1, UV_VERTEX_RESULTS
            if (vertices(k) == 0) cycle
            if (.not. btest(read_results, k - 1)) then
                error = 'UV-Programm: Ein Eckpunktprogramm des Teils wird von keiner Karte gelesen (vertex 0..3).'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            slot = self%programs%resolve(vertices(k))
            call self%programs%fetch(vertices(k), program, found)
            if (slot == 0 .or. .not. found) then
                error = 'UV-Programm: Eckpunktprogramm unbekannt oder freigegeben.'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            ! Was die Eckpunktprogramme lesen (UV-Lagen, Farbe, Normale), muss das Modell ebenso mitbringen.
            inputs = ior(inputs, program%inputs)
            clocks = ior(clocks, program%clocks)
            extended = extended .or. program%extended
            descriptor(4 + k) = int(slot, c_int32_t)
        end do
        ! Kartenregeln und Materialregel eines Teils nennen dieselben Eckpunktausgänge, oder nur eine von beiden.
        if (any(from_rule /= 0)) then
            if (any(descriptor(5:8) /= 0) .and. any(descriptor(5:8) /= from_rule)) then
                error = 'Materialregel: Ihre Eckpunktprogramme ergeben andere Eckpunktausgänge als die Liste :vertex ' // &
                        'der UV-Regeln desselben Teils.'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            descriptor(5:8) = from_rule
        end if
        if (popcnt(clocks) > MAX_UV_PART_CLOCKS) then
            error = 'UV-Programm: Die Programme eines Teils lesen zusammen mehr als 12 Materialuhren.'
            descriptor = 0; maps = 0; inputs = 0
            return
        end if
        ! Die Basis der Materialregel (from-basis) gilt demselben Teil; mit Kartenregeln desselben Teils muss sie
        ! übereinstimmen, sonst weist das Laden ab.
        if (ruled .and. rule%basis /= UV_BASIS_NONE) then
            if (basis /= UV_BASIS_NONE .and. basis /= rule%basis) then
                error = 'Materialregel: Die Karten und die Materialregel wählen verschiedene Basen (:basis).'
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
            basis = rule%basis
        end if
        descriptor(4) = int(ior(clocks, ishft(basis, UV_BASIS_SHIFT)), c_int32_t)
        if (extended) descriptor(UV_PART_COLOR) = ibset(descriptor(UV_PART_COLOR), UV_PART_EXTENDED_BIT)
        if (procedural) descriptor(UV_PART_COLOR) = ibset(descriptor(UV_PART_COLOR), UV_PART_PROCEDURAL_BIT)
        ! Liest ein Programm des Teils vertex-color, trennt der Teil die Eckpunktfarbe von der Grundfarbe.
        if (iand(inputs, UV_USES_VERTEX_COLOR) /= 0) &
            descriptor(UV_PART_COLOR) = ibset(descriptor(UV_PART_COLOR), UV_PART_VERTEX_COLOR_BIT)
        ! Das Schattenprogramm (Ausgang surface); Bit 26 folgt dem Teil, damit Grundfarbe und Eckpunktfarbe im
        ! Schatten dieselben sind wie im Bild.
        if (present(shadow_word) .and. ruled .and. rule%shadow /= 0 .and. rule%color /= 0) then
            slot = self%programs%resolve(rule%shadow)
            call self%programs%fetch(rule%shadow, program, found)
            if (slot /= 0 .and. found) then
                shadow_word = int(slot + 2**UV_COLOR_KINDS2_SHIFT, c_int32_t)
                shadow_word = ibset(shadow_word, UV_PART_EXTENDED_BIT)
                if (program%procedural) shadow_word = ibset(shadow_word, UV_PART_PROCEDURAL_BIT)
                if (btest(descriptor(UV_PART_COLOR), UV_PART_VERTEX_COLOR_BIT)) &
                    shadow_word = ibset(shadow_word, UV_PART_VERTEX_COLOR_BIT)
            end if
        end if
        ! Ein Lichtprogramm gibt es nur spezialisiert. Die Ströme: je verschiedenem UV-Programm seine
        ! Anweisungen und ein Ausgabeschritt, das Farbprogramm mit einem je Ausgang (Fragment); je verschiedenem
        ! Eckpunktprogramm seine Anweisungen und je Ergebnis, das es nennt, einer (Eckpunkt). Das Lichtprogramm hat
        ! seinen eigenen Strom (24 Schritte, so lang wie das längste Lichtprogramm).
        if (descriptor(UV_PART_LIGHT) /= 0) then
            steps = 0; n = 0
            do map = 0, UV_MAPS - 1
                slot = int(iand(ishft(descriptor(map / 2 + 1), -16 * mod(map, 2)), 65535_c_int32_t))
                if (slot == 0 .or. any(seen(:n) == slot)) cycle
                n = n + 1; seen(n) = slot
                steps = steps + self%programs%slot_instructions(slot) + 1
            end do
            slot = int(iand(descriptor(UV_PART_COLOR), 65535_c_int32_t))
            ! Je Ausgang ein Ausgabeschritt: albedo, emission, final (Bit 18..20), surface, normal, normal-world (Bit 24,
            ! 25 und 28, Maske 19 ab Bit 24).
            if (slot /= 0) steps = steps + self%programs%slot_instructions(slot) + &
                                   popcnt(iand(ishft(descriptor(UV_PART_COLOR), -UV_COLOR_KINDS_SHIFT), 7_c_int32_t)) + &
                                   popcnt(iand(ishft(descriptor(UV_PART_COLOR), -UV_COLOR_KINDS2_SHIFT), 19_c_int32_t))
            if (steps > UV_FRAGMENT_STREAM) then
                write (reason, '(a, i0, a, i0, a)') 'Materialregel: Ein Lichtprogramm gibt es nur spezialisiert; ' // &
                    'die UV- und Farbprogramme des Teils brauchen ', steps, ' Schritte, mehr als die ', UV_FRAGMENT_STREAM, &
                    ' des Stroms (Lichtprogramm zu lang für die Spezialisierung).'
                error = trim(reason)
            end if
            steps = 0
            do k = 1, UV_VERTEX_RESULTS
                slot = int(iand(descriptor(4 + k), 65535_c_int32_t))
                if (slot == 0) cycle
                steps = steps + 1
                if (any(iand(descriptor(5:4 + k - 1), 65535_c_int32_t) == slot)) cycle
                steps = steps + self%programs%slot_instructions(slot)
            end do
            if (steps > UV_VERTEX_WIDE_STREAM .and. len(error) == 0) then
                write (reason, '(a, i0, a, i0, a)') 'Materialregel: Ein Lichtprogramm gibt es nur spezialisiert; ' // &
                    'die Eckpunktprogramme des Teils brauchen ', steps, ' Schritte, mehr als die ', UV_VERTEX_WIDE_STREAM, &
                    ' des breiten Stroms (Lichtprogramm zu lang für die Spezialisierung).'
                error = trim(reason)
            end if
            if (len(error) > 0) then
                descriptor = 0; maps = 0; inputs = 0
                return
            end if
        end if
    end subroutine describe

    ! Abhängigkeitskarte für (Pfad, Material) setzen: vollständiger Ersatz, inherit nimmt die eigene Regel zurück,
    ! ein leeres image sperrt die Modellregel für dieses Material. Atomar: Bei Fehler bleibt alles, error nennt den Grund.
    logical function set_dependent(self, path, material, inherit, map, error) result(ok)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit
        type(uv_dependent_map), intent(in) :: map
        character(len=:), allocatable, intent(out) :: error
        integer :: selected
        ok = .false.; selected = 0
        error = 'Abhängigkeitskarte: Pfad 1..1024 und Materialname bis 1024 Zeichen.'
        if (len(path) == 0 .or. len(path) > 1024 .or. len(material) > 1024) return
        if (.not. inherit) then
            call check_map(map, 'Abhängigkeitskarte', error)
            if (len(error) > 0) return
        end if
        selected = self%dependent_index%exact(path, material)
        error = ''
        if (inherit) then
            if (selected > 0) then
                call self%dependent_index%remove(path, material)
                self%dependents(selected) = uv_dependent_rule()
            end if
            ok = .true.
            return
        end if
        if (selected == 0) selected = self%dependent_index%vacant(MAX_UV_RULES)
        error = 'Abhängigkeitskarte: Vorrat von 256 Regeln erschöpft.'
        if (selected == 0) return
        call self%dependent_index%put(path, material, selected)
        self%dependents(selected)%path = path
        self%dependents(selected)%material = material
        self%dependents(selected)%map = map
        error = ''
        ok = .true.
    end function set_dependent

    ! Angabe einer Abhängigkeits- oder Programmkarte (mit Anisotropie); error leer, wenn sie gilt.
    subroutine check_map(map, label, error)
        type(uv_dependent_map), intent(in) :: map
        character(len=*), intent(in) :: label
        character(len=:), allocatable, intent(out) :: error
        ! Grenzen nur gegen Unsinn aus Skripten (MAX_IMAGE_NAME je Bild, auch je Glied einer Liste).
        error = label // ': Bildpfad bis 16384 Zeichen je Bild (Schichtbild bis 8 · 16384 + 64).'
        if (.not. allocated(map%image)) return
        if (len(map%image) > 8 * MAX_IMAGE_NAME + 64) return
        if (longest_image_name(map%image) > MAX_IMAGE_NAME + len('layers:')) return
        ! Ein Schichtbild aus mehreren Bildern nimmt keinen eigenen Randweg (den hat nur eine Schicht).
        error = label // ': Ein Schichtbild hat höchstens 8 Schichten (Bilder in :image).'
        if (uv_map_layers(map%image) > UV_SAMPLE_LAYERS) return
        error = label // ': Ein Schichtbild aus mehreren Bildern nimmt kein :border. Nur ein Bild hat einen Randweg.'
        if (uv_map_layers(map%image) > 1 .and. any(map%wrap == UV_WRAP_BORDER)) return
        error = label // ': Farbraum :numeric oder :color ausdrücklich wählen.'
        if (map%color_space /= UV_COLOR_NUMERIC .and. map%color_space /= UV_COLOR_SRGB) return
        error = label // ': Rand je Achse :repeat, :clamp, :mirror oder :border.'
        if (any(map%wrap < UV_WRAP_REPEAT) .or. any(map%wrap > UV_WRAP_BORDER)) return
        error = label // ': Anisotropie nur 0 (aus), 2, 4, 8 oder 16.'
        if (.not. any(map%anisotropy == [0, 2, 4, 8, 16])) return
        error = label // ': Anisotropie verlangt :filter :linear (auch Vergrößerung und Mipfilter).'
        if (map%anisotropy /= 0 .and. map%nearest) return
        error = label // ': Mipfilter :nearest, :linear oder ohne Angabe (:follow).'
        if (map%mip_filter < UV_MIP_FOLLOW .or. map%mip_filter > UV_MIP_LINEAR) return
        error = label // ': :border wählt die Mipstufe im eigenen Weg nach dem Filter; ein abweichender ' // &
            'Mipfilter braucht eine Shader-Fassung, die es noch nicht gibt (ohne :border geht er).'
        if (any(map%wrap == UV_WRAP_BORDER) .and. map%mip_filter /= UV_MIP_FOLLOW .and. &
            ((map%mip_filter == UV_MIP_NEAREST) .neqv. map%nearest)) return
        error = label // ': :border unterstützt keine Anisotropie; :filter :linear oder :nearest wählen.'
        if (any(map%wrap == UV_WRAP_BORDER) .and. map%anisotropy /= 0) return
        error = ''
    end subroutine check_map

    ! Zahl der Schichten einer Programmkarte: ein Bild 1 (auch leer), layers:<a>|<b>|… so viele wie Bilder.
    pure integer function uv_map_layers(image) result(count)
        character(len=*), intent(in) :: image
        integer :: k
        count = 1
        if (len(image) < 7) return
        if (image(:7) /= 'layers:') return
        do k = 8, len(image)
            if (image(k:k) == '|') count = count + 1
        end do
    end function uv_map_layers

    ! Wirksamer Mipfilter einer Karte, nächstere Stufe (.true.) oder linear (.false.). Ohne eigene Angabe folgt er
    ! dem Filter; :mips false bleibt Stufe 0 und macht ihn wirkungslos.
    pure logical function map_mip_nearest(map) result(nearest)
        type(uv_dependent_map), intent(in) :: map
        nearest = map%nearest
        if (map%mip_filter == UV_MIP_NEAREST) nearest = .true.
        if (map%mip_filter == UV_MIP_LINEAR) nearest = .false.
    end function map_mip_nearest

    ! Wirksame Abhängigkeitskarte eines Teils: Materialregel vor Modellregel. found ohne Regel falsch; eine Regel mit
    ! leerem image heißt ausdrücklich keine Karte.
    subroutine get_dependent(self, path, material, map, found)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        type(uv_dependent_map), intent(out) :: map
        logical, intent(out) :: found
        integer :: selected
        selected = self%dependent_index%effective(path, material)
        found = selected > 0
        if (found) map = self%dependents(selected)%map
    end subroutine get_dependent

    pure integer function dependent_count(self) result(n)
        class(uv_program_registry), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_RULES
            if (allocated(self%dependents(i)%path)) n = n + 1
        end do
    end function

    pure integer function rule_count(self) result(n)
        class(uv_program_registry), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_RULES
            if (allocated(self%rules(i)%path)) n = n + 1
        end do
    end function

    ! Prüft eine Materialregel gegen den Vorrat (atomar beim Setzen). Was erst am geladenen Teil feststeht
    ! (Teilkarten für map, Programmkarten für sample und cube, Attribute _MP_k, Haut, Mischart, Eckpunktliste der
    ! UV-Regeln), prüft der Ladeweg.
    subroutine check_material(pool, a, error)
        type(uv_program_pool), intent(in) :: pool
        type(material_assignment), intent(in) :: a
        character(len=:), allocatable, intent(out) :: error
        type(uv_program) :: program
        logical :: found, final
        integer :: k, results, reading, clocks, pixel_reads, color_inputs, color_reads, vertex_bits
        integer :: color_layers(UV_SAMPLE_MAPS - 1)
        error = 'Materialregel: Glanz 0 (:none) oder 1 (:engine), Nebel 0 (:none), 1 (:attenuate) oder 2 (:full).'
        if (a%specular < MATERIAL_SPECULAR_NONE .or. a%specular > MATERIAL_SPECULAR_ENGINE) return
        if (a%fog < MATERIAL_FOG_NONE .or. a%fog > MATERIAL_FOG_FULL) return
        error = 'Materialregel: Parameter nicht endlich.'
        if (.not. all(ieee_is_finite(a%params))) return
        if (a%color == 0 .and. a%light == 0) then
            error = 'Materialregel: Eckpunktprogramme brauchen ein Farb- oder Lichtprogramm.'
            if (any(a%vertex /= 0)) return
            error = 'Materialregel: „kein Materialprogramm“ nimmt weder Glanz, Nebel, Parameter, eine Basis noch ' // &
                    'Szenentiefe.'
            if (a%specular /= MATERIAL_SPECULAR_NONE .or. a%fog /= MATERIAL_FOG_ATTENUATE .or. any(a%params /= 0) .or. &
                a%basis /= UV_BASIS_NONE .or. a%scene_depth .or. a%shadow /= 0) return
            error = ''
            return
        end if
        reading = 0; clocks = 0; results = 0; final = .false.; pixel_reads = 0
        color_inputs = 0; color_reads = 0; color_layers = 0
        if (a%color /= 0) then
            call pool%fetch(a%color, program, found)
            error = 'Materialregel: Farbprogramm unbekannt oder freigegeben.'
            if (.not. found) return
            error = 'Materialregel: Das Farbprogramm ist ein Fragmentprogramm mit albedo, emission, surface, normal oder final.'
            if (program%stage /= UV_STAGE_FRAGMENT) return
            if (any(program%output_kind(:program%outputs) == UV_OUT_UV)) return
            final = any(program%output_kind(:program%outputs) == UV_OUT_FINAL)
            reading = ior(reading, program%inputs); clocks = ior(clocks, program%clocks)
            pixel_reads = ior(pixel_reads, program%reads)
            color_inputs = program%inputs; color_reads = program%reads; color_layers = program%layers
        end if
        if (a%shadow /= 0) then
            call pool%fetch(a%shadow, program, found)
            error = 'Materialregel: Schattenprogramm unbekannt oder freigegeben.'
            if (.not. found) return
            ! Nur die Maske (Ausgang surface), mit nichts, was das Farbprogramm dem Teil nicht schon bringt.
            ! Eckpunktausgänge liest sie wie das Farbprogramm (Prüfung unten mit reading).
            error = 'Materialregel: Das Schattenprogramm ist ein Fragmentprogramm mit genau dem Ausgang surface ' // &
                    'neben einem Farbprogramm; es liest keine Attribute, Szenentiefe oder Schattierungsnormale und ' // &
                    'keine Uhr, die das Farbprogramm nicht liest.'
            if (program%stage /= UV_STAGE_FRAGMENT .or. program%outputs /= 1 .or. a%color == 0) return
            if (program%output_kind(1) /= UV_OUT_SURFACE) return
            if (iand(program%reads, ior(ior(sum(UV_READS_ATTRIBUTE), UV_READS_SCENE_DEPTH), &
                                        ior(UV_READS_SHADING_NORMAL, UV_READS_LIGHT))) /= 0) return
            ! Im Schatten gibt es keine Kamera (wie die Meldung des Graphen); Blickrichtung, Bildschirmlage, clip und
            ! Projektion lieferten dort sonst still Nullen.
            error = 'Materialregel: Das Schattenprogramm liest die Kamera (view, screen-uv, clip oder projection); ' // &
                    'im Schatten gibt es keine Kamera.'
            if (iand(program%inputs, UV_USES_VIEW) /= 0) return
            if (allocated(program%code)) then
                do k = 1, size(program%code, 2)
                    select case (int(program%code(1, k)))
                    case (UV_OP_SCREEN_UV, UV_OP_CLIP, UV_OP_PROJECTION)
                        return
                    end select
                end do
            end if
            error = 'Materialregel: Das Schattenprogramm ist ein Fragmentprogramm mit genau dem Ausgang surface ' // &
                    'neben einem Farbprogramm; es liest keine Attribute, Szenentiefe oder Schattierungsnormale und ' // &
                    'keine Uhr, die das Farbprogramm nicht liest.'
            vertex_bits = 0
            do k = 0, UV_VERTEX_RESULTS - 1
                reading = ior(reading, iand(program%inputs, UV_USES_VERTEX(k)))
                vertex_bits = ior(vertex_bits, UV_USES_VERTEX(k))
            end do
            if (iand(program%clocks, not(clocks)) /= 0) return
            ! Eingaben (UV, Normale, Farbe …), Abtastungen und Kartenschichten bringt dem Teil nur das Farbprogramm
            ! (describe, Extras des Netzes); was die Maske darüber hinaus liest, fehlte sonst im Schatten still.
            ! Eckpunktausgänge zählen oben mit reading.
            error = 'Materialregel: Das Schattenprogramm liest etwas, das das Farbprogramm nicht liest (Eingabe, ' // &
                    'Abtastung oder Kartenschicht); die Maske darf nur lesen, was das Farbprogramm dem Teil bringt.'
            if (iand(iand(program%inputs, not(vertex_bits)), not(color_inputs)) /= 0) return
            if (iand(program%reads, not(color_reads)) /= 0) return
            if (any(program%layers > color_layers)) return
        end if
        if (a%light /= 0) then
            call pool%fetch(a%light, program, found)
            error = 'Materialregel: Lichtprogramm unbekannt oder freigegeben.'
            if (.not. found) return
            error = 'Materialregel: Das Lichtprogramm braucht die Stufe Licht (Ausgang diffuse).'
            if (program%stage /= UV_STAGE_LIGHT) return
            reading = ior(reading, program%inputs); clocks = ior(clocks, program%clocks)
            pixel_reads = ior(pixel_reads, program%reads)
        end if
        ! Rohe Attribute liest im Bild nur ein Eckpunktprogramm; ein Farb- oder Lichtprogramm bekommt sie über einen
        ! Eckpunktausgang (dasselbe, perspektivisch korrekt interpoliert). Fürs Orakel bleibt attribute in allen Stufen.
        error = 'Materialregel: Ein Farb- oder Lichtprogramm liest attribute k; rohe Attribute _MP_k liest nur ein ' // &
                'Eckpunktprogramm (über einen Eckpunktausgang weiterreichen).'
        if (iand(pixel_reads, sum(UV_READS_ATTRIBUTE)) /= 0) return
        ! Die Schattierungsnormale gibt es im Bild nur in der Stufe Licht (das Farbprogramm läuft vor der Normale der
        ! Engine); final ist die ganze Farbe ohne Licht der Engine, ein Lichtprogramm wirkte daneben nicht.
        error = 'Materialregel: Ein Farbprogramm liest shading_normal; die Schattierungsnormale liest im Bild nur ' // &
                'ein Lichtprogramm.'
        if (a%color /= 0) then
            call pool%fetch(a%color, program, found)
            if (iand(program%reads, UV_READS_SHADING_NORMAL) /= 0) return
        end if
        error = 'Materialregel: final ist die ganze Farbe ohne das Licht der Engine; ein Lichtprogramm wirkt daneben ' // &
                'nicht.'
        if (final .and. a%light /= 0) return
        ! Rampen (Stufe 2) rechnen nur die Familie *_uvspecproc und der Interpreter; die *_uvlit-Fassungen eines
        ! Teils mit Lichtprogramm tragen den Code nicht.
        error = 'Materialregel: Ein Farbprogramm mit ramp, noise oder pattern (live) geht nicht neben einem Lichtprogramm.'
        if (a%color /= 0 .and. a%light /= 0) then
            call pool%fetch(a%color, program, found)
            if (program%procedural) return
        end if
        error = 'Materialregel: Die Liste der Eckpunktprogramme hat eine Lücke.'
        if (a%vertex(2) /= 0 .and. a%vertex(1) == 0) return
        do k = 1, MATERIAL_VERTEX_PROGRAMS
            if (a%vertex(k) == 0) cycle
            call pool%fetch(a%vertex(k), program, found)
            error = 'Materialregel: Eckpunktprogramm unbekannt oder freigegeben.'
            if (.not. found) return
            error = 'Materialregel: Die Liste :vertex nennt Eckpunktprogramme.'
            if (program%stage /= UV_STAGE_VERTEX) return
            results = results + program%outputs
            clocks = ior(clocks, program%clocks)
        end do
        error = 'Materialregel: Die Eckpunktprogramme liefern zusammen höchstens vier Ausgänge.'
        if (results > UV_VERTEX_RESULTS) return
        ! Die Eckpunktausgänge zählen in der Folge der Liste und darin in der Folge der Ausgänge.
        error = 'Materialregel: Ein Farb- oder Lichtprogramm liest vertex k ohne Eckpunktausgang k.'
        do k = 0, UV_VERTEX_RESULTS - 1
            if (iand(reading, UV_USES_VERTEX(k)) /= 0 .and. k >= results) return
        end do
        error = 'Materialregel: basis liest nur ein UV-Programm einer Karte (Basiswahl je Teil); die Materialregel ' // &
                'nimmt from-basis an.'
        if (iand(reading, UV_USES_BASIS) /= 0) return
        error = 'Materialregel: Basis 0 (keine), 1 (native) oder 2 (engine), genau dann ungleich 0, wenn from-basis ' // &
                'gelesen wird.'
        if (a%basis < UV_BASIS_NONE .or. a%basis > UV_BASIS_ENGINE) return
        if ((a%basis /= UV_BASIS_NONE) .neqv. (iand(reading, UV_USES_FROM_BASIS) /= 0)) return
        ! Die Szenentiefe gibt es nur auf ausdrückliche Angabe (sie kostet eine Tiefenkopie je Bild); liest ein
        ! Programm sie, ohne dass die Regel sie erlaubt, bliebe der Tiefensampler ungebunden.
        error = 'Materialregel: :scene-depth genau dann, wenn ein Programm scene-depth oder scene-distance liest ' // &
                '(und nur im Farbprogramm).'
        if (a%scene_depth .neqv. (iand(pixel_reads, UV_READS_SCENE_DEPTH) /= 0)) return
        ! Die Tiefenkopie steht am Samplerplatz des Würfels (16 Sampler je Stufe bei SDL); beides zugleich geht nicht.
        error = 'Materialregel: :scene-depth und cube (Würfel-Programmkarte) schließen sich aus.'
        if (a%scene_depth .and. iand(pixel_reads, ior(UV_READS_CUBE, UV_READS_CUBE2)) /= 0) return
        error = 'Materialregel: Die Programme lesen zusammen mehr als 12 Materialuhren.'
        if (popcnt(clocks) > MAX_UV_PART_CLOCKS) return
        error = 'Materialregel: :specular :engine verlangt ein Lichtprogramm.'
        if (a%specular == MATERIAL_SPECULAR_ENGINE .and. a%light == 0) return
        error = 'Materialregel: :fog gilt nur für ein Farbprogramm mit dem Ausgang final.'
        if (a%fog /= MATERIAL_FOG_ATTENUATE .and. .not. final) return
        error = ''
    end subroutine check_material

    ! Materialregel für (Pfad, Material) setzen: vollständiger Ersatz, inherit nimmt die eigene Regel zurück,
    ! eine Regel ohne Programme sperrt die Modellregel für dieses Material. Hält ihre Programme wie die Kartenregeln.
    ! Atomar: Bei Fehler bleibt alles, error nennt den Grund.
    logical function set_material(self, path, material, inherit, a, error) result(ok)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit
        type(material_assignment), intent(in) :: a
        character(len=:), allocatable, intent(out) :: error
        type(material_assignment) :: old
        integer :: selected, k, i
        integer :: ids(3 + MATERIAL_VERTEX_PROGRAMS)
        ok = .false.
        error = 'Materialregel: Pfad 1..1024 und Materialname bis 1024 Zeichen.'
        if (len(path) == 0 .or. len(path) > 1024 .or. len(material) > 1024) return
        if (.not. inherit) then
            call check_material(self%programs, a, error)
            if (len(error) > 0) return
        end if
        selected = self%material_index%exact(path, material)
        error = ''
        if (inherit) then
            if (selected > 0) then
                old = self%materials(selected)%assignment
                call self%material_index%remove(path, material)
                self%materials(selected) = material_rule()
                call release(old)
            end if
            ok = .true.
            return
        end if
        if (selected == 0) selected = self%material_index%vacant(MAX_UV_RULES)
        error = 'Materialregel: Vorrat von 256 Regeln erschöpft.'
        if (selected == 0) return
        ! Neue Halter vor dem Lösen der alten: Dieselbe Kennung in alter und neuer Regel bleibt so am Leben.
        ids = [a%color, a%light, a%vertex, a%shadow]
        do k = 1, size(ids)
            if (ids(k) == 0) cycle
            if (.not. self%programs%retain(ids(k))) then
                do i = 1, k - 1
                    if (ids(i) /= 0) call self%programs%drop(ids(i))
                end do
                error = 'Materialregel: Halter nicht verfügbar.'
                return
            end if
        end do
        old = self%materials(selected)%assignment
        call self%material_index%put(path, material, selected)
        self%materials(selected)%path = path
        self%materials(selected)%material = material
        self%materials(selected)%assignment = a
        call release(old)
        error = ''
        ok = .true.
    contains
        subroutine release(rule)
            type(material_assignment), intent(in) :: rule
            integer :: j
            if (rule%color /= 0) call self%programs%drop(rule%color)
            if (rule%light /= 0) call self%programs%drop(rule%light)
            if (rule%shadow /= 0) call self%programs%drop(rule%shadow)
            do j = 1, MATERIAL_VERTEX_PROGRAMS
                if (rule%vertex(j) /= 0) call self%programs%drop(rule%vertex(j))
            end do
        end subroutine
    end function set_material

    ! Wirksame Materialregel eines Teils: Materialregel vor Modellregel. found ohne Regel falsch; eine Regel ohne
    ! Programme heißt ausdrücklich keine.
    subroutine get_material(self, path, material, a, found)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        type(material_assignment), intent(out) :: a
        logical, intent(out) :: found
        integer :: selected
        selected = self%material_index%effective(path, material)
        found = selected > 0
        if (found) a = self%materials(selected)%assignment
    end subroutine get_material

    ! Ändert den Parametervierer quad (0..UV_PARAMS-1) der Materialregel, die für (Pfad, Material) ausdrücklich
    ! gesetzt ist (Material leer: die Regel des Modells), ohne sonst etwas an ihr zu ändern. Falsch, wenn es diese
    ! Regel nicht gibt oder sie weder Farb- noch Lichtprogramm hat (dann läse kein Programm den Wert).
    logical function set_material_params(self, path, material, quad, values, validate_only) result(ok)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: quad
        real(c_float), intent(in) :: values(4)
        logical, intent(in), optional :: validate_only
        integer :: selected
        ok = .false.
        if (quad < 0 .or. quad >= UV_PARAMS) return
        selected = self%material_index%exact(path, material)
        if (selected == 0) return
        if (self%materials(selected)%assignment%color == 0 .and. self%materials(selected)%assignment%light == 0) return
        ok = .true.
        if (present(validate_only)) then
            if (validate_only) return
        end if
        self%materials(selected)%assignment%params(:, quad + 1) = values
    end function set_material_params

    ! Der angenommene Teil schreibt seine vier Vierer in die wirksame Regel zurück.
    subroutine accept_part_params(self, path, material, words)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer(c_int32_t), intent(in) :: words(16)
        integer :: selected

        selected = self%material_index%effective(path, material)
        if (selected > 0) self%materials(selected)%assignment%params = reshape(transfer(words, 0.0_c_float, 16), [4,4])
    end subroutine accept_part_params

    ! Der Parametervierer quad der ausdrücklichen Materialregel (Pfad, Material); found falsch ohne sie.
    subroutine material_params(self, path, material, quad, values, found)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: quad
        real(c_float), intent(out) :: values(4)
        logical, intent(out) :: found
        integer :: selected
        values = 0
        found = .false.
        if (quad < 0 .or. quad >= UV_PARAMS) return
        selected = self%material_index%exact(path, material)
        if (selected == 0) return
        values = self%materials(selected)%assignment%params(:, quad + 1)
        found = .true.
    end subroutine material_params

    ! Ob ein Teil mit dem Material part_material von der ausdrücklichen Regel (Pfad, rule_material) bestimmt wird
    ! (Material vor Modell: die Regel des Modells bestimmt jeden Teil ohne eigene Materialregel).
    logical function rule_governs(self, path, rule_material, part_material) result(governs)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, rule_material, part_material
        integer :: selected
        selected = self%material_index%exact(path, rule_material)
        governs = selected /= 0
        if (governs) governs = self%material_index%effective(path, part_material) == selected
    end function rule_governs

    pure integer function material_count(self) result(n)
        class(uv_program_registry), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_RULES
            if (allocated(self%materials(i)%path)) n = n + 1
        end do
    end function

    ! Programmkarte slot (1, 2 zweidimensional, 3 Würfel aus sechs untereinander liegenden Flächen) für (Pfad,
    ! Material): dieselbe Angabe wie die Abhängigkeitskarte (Farbraum ausdrücklich, Rand, Filter, Mips, Anisotropie),
    ! der Würfel ohne Rand. Vollständiger Ersatz, inherit nimmt zurück, ein leeres image sperrt die Modellregel.
    logical function set_program_map(self, path, material, slot, inherit, map, error) result(ok)
        class(uv_program_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: slot
        logical, intent(in) :: inherit
        type(uv_dependent_map), intent(in) :: map
        character(len=:), allocatable, intent(out) :: error
        integer :: selected
        ok = .false.
        error = 'Programmkarte: Pfad 1..1024 und Materialname bis 1024 Zeichen.'
        if (len(path) == 0 .or. len(path) > 1024 .or. len(material) > 1024) return
        error = 'Programmkarte: Platz 1 oder 2 (zweidimensional) oder 3/4 (Würfel); Platz 0 ist die ' // &
                'Abhängigkeitskarte (set-model-dependent-map).'
        if (slot < FIRST_PROGRAM_MAP .or. slot > LAST_PROGRAM_MAP) return
        if (.not. inherit) then
            call check_map(map, 'Programmkarte', error)
            if (len(error) > 0) return
            error = 'Programmkarte 3/4 (Würfel): kein Rand je Achse (Vulkan filtert über die Flächenkanten).'
            if (slot >= UV_CUBE_MAP .and. any(map%wrap /= UV_WRAP_REPEAT)) return
        end if
        selected = self%program_map_index%exact(path, material, slot)
        error = ''
        if (inherit) then
            if (selected > 0) then
                call self%program_map_index%remove(path, material, slot)
                self%program_maps(selected) = program_map_rule()
            end if
            ok = .true.
            return
        end if
        if (selected == 0) selected = self%program_map_index%vacant(MAX_UV_RULES)
        error = 'Programmkarte: Vorrat von 256 Regeln erschöpft.'
        if (selected == 0) return
        call self%program_map_index%put(path, material, selected, slot)
        self%program_maps(selected)%path = path
        self%program_maps(selected)%material = material
        self%program_maps(selected)%slot = slot
        self%program_maps(selected)%map = map
        error = ''
        ok = .true.
    end function set_program_map

    ! Wirksame Programmkarte slot eines Teils: Materialregel vor Modellregel; leeres image heißt ausdrücklich keine.
    subroutine get_program_map(self, path, material, slot, map, found)
        class(uv_program_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: slot
        type(uv_dependent_map), intent(out) :: map
        logical, intent(out) :: found
        integer :: selected
        found = .false.
        if (slot < FIRST_PROGRAM_MAP .or. slot > LAST_PROGRAM_MAP) return
        selected = self%program_map_index%effective(path, material, slot)
        found = selected > 0
        if (found) map = self%program_maps(selected)%map
    end subroutine get_program_map

    pure integer function program_map_count(self) result(n)
        class(uv_program_registry), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_RULES
            if (allocated(self%program_maps(i)%path)) n = n + 1
        end do
    end function

    ! Nur Abbau des Caches, nie Weltleeren: alle Kennungen werden ungültig.
    subroutine destroy_registry(self)
        class(uv_program_registry), intent(inout) :: self
        integer :: i
        do i = 1, MAX_UV_RULES
            self%rules(i) = uv_rule()
            self%dependents(i) = uv_dependent_rule()
            self%materials(i) = material_rule()
            self%program_maps(i) = program_map_rule()
        end do
        call self%index%clear()
        call self%dependent_index%clear()
        call self%material_index%clear()
        call self%program_map_index%clear()
        call self%programs%destroy()
    end subroutine
end module uv_program_rules
