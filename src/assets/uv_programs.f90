! UV-Programme je Materialkarte: Datenformat, Prüfer, Vorrat mit Kennungen, Materialuhren und das CPU-Orakel in
! Double und schrittweise in Float32. Der Vorrat packt sich für den Speicher-Buffer des Fragment-Shaders (gpu_words);
! der Shaderweg (shaders/uv_program.glsl) wird gegen diese Rechnung geprüft. Eckpunktprogramme liefern einen vollen
! Vierer (bis zu vier je Teil) und kennen view, normalize, dot3 und cross. `sample` tastet eine als Daten gelieferte
! Abhängigkeitskarte ab (uv_program_maps.f90). Materialprogramme haben bis zu vier Ausgänge je Programm (uv, albedo,
! emission, final, diffuse, vertex), die Stufe Licht, die Operationen 23 und 25..38 und Fehlerergebnisse je Ausgang
! (Orakel und Prüfer); Farbprogramme wirken im Bild, der Kopf eines Materialprogramms im GPU-Vorrat trägt sein
! Ausgangswort (uv_output_word). Operation 40 (byte_quantize) quantisiert Float32-Richtungen über das niedrigste Byte
! ihrer Bits zu byte/255. Operation 41 (dyn k) liest einen zusätzlichen, je Entity und Materialteil zur Laufzeit
! gesetzten Vierer (drei Projektorspalten, Vorgabe null); die vier Parameter einer Materialregel bleiben unverändert.
! Operation 44 (scene_depth) liest die Tiefenkopie des Bildes an einer Bildschirm-UV, 45 (clip) die homogene
! Bildschirmlage des Bildpunkts und 46 (projection) die Größen der Projektion.
module uv_programs
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: uv_program_maps, only: uv_sample_map, sample_map64, sample_map32, uv_srgb_decode, uv_cube_texels, &
        sample_cube64, sample_cube32, uv_sample_table, sample_table32
    use :: procedural_recipe, only: hsv_of
    use :: uv_procedural, only: derive_noise, uv_noise32, uv_noise_fields, uv_noise_reads, UV_NOISE_VECTORS
    use :: uv_pattern, only: derive_pattern, uv_pattern32, uv_pattern_fields, UV_PATTERN_VECTORS
    implicit none
    private
    integer, parameter, public :: UV_STAGE_FRAGMENT = 0, UV_STAGE_VERTEX = 1, UV_STAGE_LIGHT = 2
    integer, parameter, public :: UV_REGISTERS = 8
    ! Was mit seinen Ausgabeschritten über 64 Schritte kommt, rechnet spezialisiert die Familie
    ! *_uvspecproc mit 128 Schritten (ohne Lichtprogramm), Decals im Interpreter.
    integer, parameter, public :: MAX_UV_FRAGMENT_INSTRUCTIONS = 112 ! uv_program liefert -1 mit Grund.
    ! Ein zusammenhängender BSP-Normalenweg braucht 33 beziehungsweise 37 Anweisungen je Eckpunktprogramm; ein
    ! erweiterter Strom entsteht in der Spezialisierung nur für Teile, die ihn brauchen (UV_VERTEX_WIDE_STEPS).
    integer, parameter, public :: MAX_UV_VERTEX_INSTRUCTIONS = 64 ! uv_program liefert -1 mit Grund.
    integer, parameter, public :: MAX_UV_LIGHT_INSTRUCTIONS = 24 ! material_program liefert -1 mit Grund.
    integer, parameter, public :: MAX_UV_OUTPUTS = 4 ! Ausgänge je Programm; material_program liefert -1 mit Grund.
    ! Abtastungen (sample, cube, cube-bias) je Materialprogramm; -1 mit Grund.
    ! Ein reiner UV-Ausgang ist von dieser Grenze ausgenommen.
    ! Die Programmkarten behalten bis zu acht Schichten.
    integer, parameter, public :: MAX_UV_SAMPLES = 12
    ! Arten der Ausgänge. Eckpunktausgänge tragen keine Nummer: Die Eckpunktausgänge eines Teils zählen in der
    ! Folge der Liste seiner Eckpunktprogramme und darin in der Folge ihrer Ausgänge (0..3).
    ! surface (Rauheit, Metall, Deckkraft und in w die Maske der gesetzten Anteile, Bit 0 Rauheit,
    ! 1 Metall, 2 Deckkraft) und normal (Normale im Tangentenraum, xyz), beide nur im Farbprogramm neben albedo/emission.
    ! normal-world (Normale in der Welt, xyz; schließt normal aus), wie normal nur im Farbprogramm.
    integer, parameter, public :: UV_OUT_UV = 1, UV_OUT_ALBEDO = 2, UV_OUT_EMISSION = 3, UV_OUT_FINAL = 4, &
        UV_OUT_DIFFUSE = 5, UV_OUT_VERTEX = 6, UV_OUT_SURFACE = 7, UV_OUT_NORMAL = 8, UV_OUT_NORMAL_WORLD = 9
    integer, parameter, public :: MAX_UV_CONSTANTS = 64 ! Konstantenvierer je Programm; uv_program liefert -1.
    integer, parameter, public :: MAX_UV_PROGRAMS = 256 ! Lebende Programme; uv_program liefert -1 mit Grund.
    integer, parameter, public :: MAX_UV_POOL_INSTRUCTIONS = 8192 ! Anweisungen aller Programme; -1 mit Grund.
    integer, parameter, public :: MAX_UV_POOL_CONSTANTS = 4096 ! Konstantenvierer aller Programme; -1 mit Grund.
    ! Eckpunktergebnisse je Teil: bis zu vier volle Vierer, die Fragmentprogramme mit `vertex 0..3` lesen.
    integer, parameter, public :: UV_CLOCKS = 16, UV_LAYERS = 3, UV_VERTEX_RESULTS = 4, UV_DEPENDENT_MAPS = 1
    ! Teilkarten für `map` (Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission), Programmkarten für
    ! `sample` (0 ist die Abhängigkeitskarte, 1 und 2 zweidimensional) und der Würfel `cube` auf Platz 3,
    ! Materialparameter und rohe Eckpunktattribute _MP_0.._MP_3.
    integer, parameter, public :: UV_PART_MAPS = 6, UV_SAMPLE_MAPS = 3, UV_CUBE_MAP = 3, UV_CUBE_MAP2 = 4, &
        UV_PARAMS = 4, UV_ATTRIBUTES = 4
    ! Die Programmkarten 1 und 2 sind Schichtbilder (sampler2DArray) mit bis zu acht Schichten. Die Angabe von
    ! `sample` ist Platz + 4 · Schicht (Platz 0..2, Schicht 0..7; Platz 0, die Abhängigkeitskarte, hat nur Schicht 0).
    ! Mit Schicht 0 ist die Angabe der Platz selbst (0, 1, 2).
    integer, parameter, public :: UV_SAMPLE_LAYERS = 8
    ! Weitere Vierer eines Materialteils, die kein Wert einer Materialregel sind, sondern je Entity und Teil zur
    ! Laufzeit gesetzt werden (drei Projektorspalten); Vorgabe null. `dyn k` liest sie (k 0..2).
    integer, parameter, public :: UV_DYNAMICS = 3
    integer, parameter, public :: UV_OK = 0, UV_FAILED = 1
    ! Operationen (erstes Wort einer Anweisung). Null ist keine Operation, damit ein leerer Arbeitsbereich scheitert.
    integer, parameter, public :: UV_OP_UV = 1, UV_OP_CONST = 2, UV_OP_COLOR = 3, UV_OP_NORMAL = 4, UV_OP_TIME = 5, &
        UV_OP_VERTEX = 6, UV_OP_ADD = 7, UV_OP_SUB = 8, UV_OP_MUL = 9, UV_OP_DIV = 10, UV_OP_FRAC = 11, &
        UV_OP_FLOOR = 12, UV_OP_ABS = 13, UV_OP_SIN = 14, UV_OP_COS = 15, UV_OP_SWIZZLE = 16, UV_OP_COMBINE = 17, &
        UV_OP_SAMPLE = 18, UV_OP_VIEW = 19, UV_OP_BASIS = 20, UV_OP_NORMALIZE = 21
    ! Dreierprodukt und Kreuzprodukt in fester Folge.
    integer, parameter, public :: UV_OP_DOT3 = 22, UV_OP_CROSS = 24
    ! 32 belegt der Ausgabeschritt EMIT des spezialisierten Stroms (uv_specialization.f90); in einem Programm ist es
    ! eine unbekannte Operation, die Operationen ab base_color überspringen die Nummer.
    integer, parameter, public :: UV_OP_DOT4 = 23, UV_OP_MIN = 25, UV_OP_MAX = 26, UV_OP_SATURATE = 27, &
        UV_OP_TO_LINEAR = 28, UV_OP_CUBE = 29, UV_OP_MAP = 30, UV_OP_PARAM = 31, UV_OP_EMIT = 32, &
        UV_OP_BASE_COLOR = 33, UV_OP_SHADING_NORMAL = 34, UV_OP_LIGHT = 35, UV_OP_ATTRIBUTE = 36, UV_OP_MODEL = 37, &
        UV_OP_SELECT = 38, UV_OP_SKIN_DIRECTION = 39
    ! Bytequantisierung einer aktuellen Richtung; drei Quellen (Wert, Skalierung, Bias) wie select.
    integer, parameter, public :: UV_OP_BYTE_QUANTIZE = 40
    ! Zusätzlicher, je Entity und Materialteil gesetzter Materialvierer k (0..2, UV_DYNAMICS); keine
    ! Quelle, keine Angabe außer dem Platz. In allen Stufen, nur über eine Materialregel.
    integer, parameter, public :: UV_OP_DYN = 41
    ! Eine Richtung aus dem Tangentenraum in die Welt, r = a.x·T + a.y·B + a.z·N der Basis des
    ! Teils, w = 0, ohne Normieren (Gegenrichtung zu `basis`).
    integer, parameter, public :: UV_OP_FROM_BASIS = 42
    ! Würfelabtastung mit b.x als Mip-Bias zusätzlich zur impliziten Ableitung; Quelle a die
    ! Richtung, Quelle b der Bias (nur x). In Fragment und Licht (dort Stufe 0 ohne Ableitungen), nie im Eckpunkt.
    integer, parameter, public :: UV_OP_CUBE_BIAS = 43
    ! Szenentiefe und Bildschirmlage des Bildpunkts, nur im Fragment und nur über eine Materialregel
    ! mit :scene-depth (dieselbe Angabe bindet die Tiefenkopie, wählt die Shadervariante und wird beim Laden an einer
    ! deckenden Mischart abgewiesen). scene-depth (44) tastet die Tiefenkopie an der UV der Quelle xy ab und liefert den
    ! rohen Wert in r.x; clip (45) ist die homogene Bildschirmlage des Bildpunkts (x, y, z, w), projection (46) Nah- und
    ! Ferngrenze sowie der Ausschnitt (near, far, aspect, 0).
    integer, parameter, public :: UV_OP_SCENE_DEPTH = 44, UV_OP_CLIP = 45, UV_OP_PROJECTION = 46
    ! Texturkoordinaten („Objekt“, „Welt“, „Normale“): Ort des Eckpunkts im Raum des Modells
    ! (object, 47, nach Morphs und vor Haut und Matrix), Ort in der Welt (world, 48, der Float32-Weltort, den auch das
    ! Licht nimmt) und die Normale in der Welt (world-normal, 49, interpoliert, nicht normiert); je (x, y, z, 0), ohne
    ! Quelle und ohne Angabe, in allen Stufen, nur über eine Materialregel.
    integer, parameter, public :: UV_OP_OBJECT = 47, UV_OP_WORLD = 48, UV_OP_WORLD_NORMAL = 49
    ! Rechnen und Bausteine: Potenz, Wurzel, e-Funktion, natürlicher Logarithmus und atan2 komponentenweise in
    ! allen Stufen, mit Fehlerbits an den Eingangsbits (Bereich, nicht endlich, Überlauf von pow über z = b·log2 a > 126)
    ! und Flush to zero für Eingaben und Ergebnisse; die rohe Eckpunktfarbe COLOR_0 (vertex-color, ohne (1, 1, 1, 1)), die
    ! Bildschirm-UV des Bildpunkts (screen-uv, 0..1, v nach unten) und der Abstand der Szene hinter dem Bildpunkt
    ! (scene-distance: lineare Tiefe der Tiefenkopie minus eigene, entlang der Blickachse).
    integer, parameter, public :: UV_OP_POW = 50, UV_OP_SQRT = 51, UV_OP_EXP = 52, UV_OP_LOG = 53, UV_OP_ATAN2 = 54, &
        UV_OP_VERTEX_COLOR = 55, UV_OP_SCREEN_UV = 56, UV_OP_SCENE_DISTANCE = 57
    ! Farbrampe live (ramp, 59) mit bis zu acht Punkten als Konstanten, nur im Fragment, nur über eine Materialregel,
    ! in der Stufe 2 des Interpreters (Wort 9, Bit 27). Rauschen (noise, 58; Wert, Perlin und Worley; Kern in
    ! uv_procedural.f90) ebenso.
    integer, parameter, public :: UV_OP_NOISE = 58, UV_OP_RAMP = 59
    ! Muster live (pattern, 60: brick, tile, hex, checker, stripes, dots, radial; Kern in uv_pattern.f90), wie das
    ! Rauschen.
    integer, parameter, public :: UV_OP_PATTERN = 60
    ! Richtung aus dem Tangentenraum einer Koordinate in die Welt (uv-frame, 61; Quellen Richtung, Koordinate,
    ! Normale; Rahmen aus den Ableitungen des Bildpunkts wie die Ableitungsbasis der Engine), nur im Fragment, nur über
    ! eine Materialregel, Stufe 2. Ohne Nachbarn (Orakel, Prüfkern) die normierte Normale.
    integer, parameter, public :: UV_OP_UV_FRAME = 61
    integer, parameter :: LAST_OP = 61, RESERVED_OP = UV_OP_EMIT
    ! Angabe der Rampe: Bits 0–16 der Konstantenverweis (im Interpreter der erste Vierer im Programm, spezialisiert
    ! Auswahl · 256 + Vierer wie bei const), 17–20 die Punktzahl 2..8, 21–22 der Übergang (UV_RAMP_LINEAR, _CONSTANT,
    ! _EASE), 23 HSV; darüber nichts.
    integer, parameter, public :: UV_RAMP_AT_MASK = 131071, UV_RAMP_LINEAR = 0, UV_RAMP_CONSTANT = 1, UV_RAMP_EASE = 2
    ! Zahl der Quellregister je Operation; die Felder dahinter müssen null sein.
    integer, parameter :: ARITY(LAST_OP) = [0, 0, 0, 0, 0, 0, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 4, 1, 0, 1, 1, 2, 2, 2, &
                                            2, 2, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 1, 3, 0, 3, 0, 1, 2, 1, 0, 0, 0, 0, 0, &
                                            2, 1, 1, 1, 2, 0, 0, 0, 1, 1, 1, 3]
    ! Stufen je Operation als Bits (1 Fragment, 2 Eckpunkt, 4 Licht).
    integer, parameter :: IN_FRAGMENT = 1, IN_VERTEX = 2, IN_LIGHT = 4, IN_ALL = 7, IN_PIXEL = IN_FRAGMENT + IN_LIGHT
    integer, parameter :: STAGES(LAST_OP) = [IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_PIXEL, &
        IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, &
        IN_PIXEL, IN_ALL, IN_PIXEL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, &
        IN_PIXEL, IN_PIXEL, IN_PIXEL, IN_ALL, 0, IN_FRAGMENT, IN_PIXEL, IN_LIGHT, IN_ALL, IN_VERTEX, IN_ALL, IN_VERTEX, &
        IN_ALL, IN_ALL, IN_PIXEL, IN_PIXEL, IN_FRAGMENT, IN_FRAGMENT, IN_FRAGMENT, IN_ALL, IN_ALL, IN_ALL, &
        IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_ALL, IN_FRAGMENT, IN_FRAGMENT, IN_FRAGMENT, IN_FRAGMENT, IN_FRAGMENT, &
        IN_FRAGMENT]
    ! Eingaben eines Programms als Bits (uv_program%inputs); die Uhren stehen getrennt in uv_program%clocks.
    ! UV_USES_FROM_BASIS unterscheidet die Vorwärtsrechnung von `basis`: Die Materialregel nimmt `from-basis`
    ! an, `basis` bleibt bei den Kartenregeln.
    integer, parameter, public :: UV_USES_UV0 = 1, UV_USES_UV1 = 2, UV_USES_UV2 = 4, UV_USES_COLOR = 8, &
        UV_USES_NORMAL = 16, UV_USES_VERTEX0 = 32, UV_USES_VERTEX1 = 64, UV_USES_SAMPLE = 128, UV_USES_VIEW = 256, &
        UV_USES_BASIS = 512, UV_USES_VERTEX2 = 1024, UV_USES_VERTEX3 = 2048, UV_USES_FROM_BASIS = 4096
    ! Das Programm liest die rohe Eckpunktfarbe (vertex-color); die Materialregel trennt sie dann von der Grundfarbe
    ! (Wort 9, UV_PART_VERTEX_COLOR_BIT in uv_program_rules.f90).
    integer, parameter, public :: UV_USES_VERTEX_COLOR = 8192
    ! Bit von `vertex k` in uv_program%inputs (die Bits liegen nicht hintereinander).
    integer, parameter, public :: UV_USES_VERTEX(0:UV_VERTEX_RESULTS-1) = &
        [UV_USES_VERTEX0, UV_USES_VERTEX1, UV_USES_VERTEX2, UV_USES_VERTEX3]
    ! Weitere Eingaben als Bits in uv_program%reads (inputs behält die Bits der UV-Programme): Teilkarte k (map),
    ! Parameter k, Attribut k, Programmkarte 1 und 2 (sample), Würfel, Lichtrichtung, Modellmatrix, Grundfarbe,
    ! Schattierungsnormale.
    integer, parameter, public :: UV_READS_MAP(0:UV_PART_MAPS-1) = [1, 2, 4, 8, 16, 32]
    integer, parameter, public :: UV_READS_PARAM(0:UV_PARAMS-1) = [64, 128, 256, 512]
    integer, parameter, public :: UV_READS_ATTRIBUTE(0:UV_ATTRIBUTES-1) = [1024, 2048, 4096, 8192]
    integer, parameter, public :: UV_READS_SAMPLE(1:UV_SAMPLE_MAPS-1) = [16384, 32768]
    integer, parameter, public :: UV_READS_CUBE = 65536, UV_READS_CUBE2 = 67108864, &
        UV_READS_LIGHT = 131072, UV_READS_MODEL = 262144, &
        UV_READS_BASE_COLOR = 524288, UV_READS_SHADING_NORMAL = 1048576
    integer, parameter, public :: UV_READS_SKIN_DIRECTION(0:1) = [2097152, 4194304]
    ! Zusätzlicher Materialvierer k (dyn k), gesetzt je Entity und Materialteil.
    integer, parameter, public :: UV_READS_DYN(0:UV_DYNAMICS-1) = [8388608, 16777216, 33554432]
    ! Das Programm liest die Tiefenkopie (`scene-depth` oder `scene-distance`). Die Materialregel verlangt die Angabe
    ! :scene-depth genau dann, wenn dieses Bit gesetzt ist; `clip` und `projection` setzen es nicht (sie gibt es auf
    ! jedem Teil mit Programm).
    integer, parameter, public :: UV_READS_SCENE_DEPTH = 134217728
    ! Ort im Raum des Modells, Ort und Normale in der Welt (object, world, world-normal).
    integer, parameter, public :: UV_READS_OBJECT = 268435456, UV_READS_WORLD = 536870912, &
        UV_READS_WORLD_NORMAL = 1073741824
    ! Float32-Faktor für das niedrigste Byte als Zahl: der gerundete Kehrwert 1/255 (0x3B808081). Die Division
    ! durch 255 sichert Vulkan nicht zu (bis 2,5 ULP, auf dem Prüfgerät eine Stufe daneben); eine Float32-
    ! Multiplikation ist auf GPU und CPU gleich gerundet. Ergebnis ist damit Float32(byte · Float32(1/255)).
    real(c_float), parameter, public :: UV_BYTE_SCALE = 0.003921568859368563_c_float

    type, public :: uv_program
        integer :: stage = -1
        integer(c_int32_t), allocatable :: code(:,:)
        real(c_float), allocatable :: constants(:,:)
        ! Register des ersten Ausgangs; bei einem UV-Programm (Kurzform) das Ergebnisregister der Kurzform.
        integer :: result = 0
        integer :: inputs = 0
        integer :: clocks = 0
        ! Ausgänge in ihrer Folge (Art UV_OUT_*, Register), weitere Eingaben (UV_READS_*), und ob das Programm
        ! nur über eine Materialregel wirken kann (material: Stufe Licht, andere Ausgänge als ein einzelnes uv oder
        ! vertex, map, param, sample 1 und 2, cube, shading_normal, light, attribute, model). Solche Programme nimmt
        ! keine Kartenregel an. dot4, min, max, saturate, to_linear, base_color und select auch in
        ! UV-Programmen erlaubt (Interpreter und Strom kennen sie).
        integer :: outputs = 0
        integer :: output_kind(MAX_UV_OUTPUTS) = 0, output_register(MAX_UV_OUTPUTS) = 0
        integer :: reads = 0
        logical :: material = .false.
        ! Ob das Programm Schritte braucht, die der Interpreter nur in seiner Stufe 1 kennt (Materialprogramm,
        ! dot4, min, max, saturate, to_linear, map, param, base_color, select, sample 1/2): Teil-Wort 9, Bit 21.
        logical :: extended = .false.
        ! Je Programmkarte 1 und 2 die Zahl der Schichten, die das Programm mindestens braucht (höchste gelesene
        ! Schicht + 1; 0 liest den Platz nicht). Das Laden prüft sie gegen das Schichtbild der Regel.
        integer :: layers(UV_SAMPLE_MAPS-1) = 0
        ! Das Programm braucht die Stufe 2 des Interpreters (etwa ramp): Teil-Wort 9, Bit 27, und die
        ! spezialisierte Familie *_uvspecproc.
        logical :: procedural = .false.
    contains
        procedure :: valid => program_valid
        procedure :: instruction_count
        procedure :: constant_count
    end type

    ! Was ein Programm liest. Spalten von basis: T, B, N; `basis a` rechnet den Zeilenvektor a.xyz mal diese Matrix.
    ! sampled ist das Ergebnis jeder Abtastung, wenn kein Abtastdienst übergeben ist. vertex: die interpolierten
    ! Eckpunktergebnisse des Teils, volle Vierer; im Eckpunkt ist view der Ort des Eckpunkts minus Kamera.
    type, public :: uv_inputs
        real(real64) :: uv(2,0:UV_LAYERS-1) = 0
        real(real64) :: color(4) = 0, normal(3) = 0, view(3) = 0
        real(real64) :: vertex(4,0:UV_VERTEX_RESULTS-1) = 0
        real(real64) :: basis(3,3) = 0
        real(real64) :: sampled(4) = 0
        real(real64) :: clocks(0:UV_CLOCKS-1) = 0
        ! Texel der Teilkarten, wie die Engine sie las (map), Materialparameter, Attribute _MP_k (im Eckpunkt
        ! roh, im Fragment interpoliert), interpolierte Grundfarbe, Schattierungsnormale, Richtung zum Licht,
        ! lineare Modellmatrix (Zeile, Spalte), Ergebnis von cube und von sample 1/2 ohne Dienst.
        real(real64) :: maps(4,0:UV_PART_MAPS-1) = 0
        real(real64) :: params(4,0:UV_PARAMS-1) = 0
        real(real64) :: attributes(4,0:UV_ATTRIBUTES-1) = 0
        real(real64) :: base_color(4) = 0, shading_normal(3) = 0, light(3) = 0
        real(real64) :: model(3,3) = 0
        real(real64) :: cubed(4) = 0
        ! Dasselbe für den zweiten Würfelplatz (4).
        real(real64) :: cubed2(4) = 0
        real(real64) :: sampled_maps(4,1:UV_SAMPLE_MAPS-1) = 0
        ! Die drei zusätzlichen Materialvierer (dyn k, Vorgabe null).
        real(real64) :: dynamic(4,0:UV_DYNAMICS-1) = 0
        ! Homogene Bildschirmlage des Bildpunkts (`clip`, Projektion mal Weltort mit w = 1), Nah- und Ferngrenze
        ! sowie der Ausschnitt (near, far, aspect, 0; `projection`) und der feste Wert, den `scene-depth` ohne Dienst
        ! liefert (das Orakel kennt keine Tiefenkarte; wie inputs%sampled für `sample`).
        real(real64) :: clip(4) = 0, projection(4) = 0, scene_depth = 0
        ! Ort im Raum des Modells, Ort in der Welt, Normale in der Welt (object, world,
        ! world-normal); im Eckpunkt die des Eckpunkts, im Fragment interpoliert.
        real(real64) :: object(3) = 0, world(3) = 0, world_normal(3) = 0
        ! Rohe Eckpunktfarbe (vertex-color; ohne COLOR_0 (1, 1, 1, 1)), Bildschirm-UV des Bildpunkts (screen-uv)
        ! und der feste Abstand, den scene-distance liefert (das Orakel kennt keine Tiefenkarte, wie bei scene_depth).
        real(real64) :: vertex_color(4) = 1, screen_uv(2) = 0, scene_distance = 0
        ! Größe des Bildpunkts in Zellen der ersten Oktave für noise (im Bild aus den Ableitungen der Koordinate;
        ! 0 volle Schärfe), damit die Blende in der Ferne prüfbar ist.
        real(real64) :: footprint = 0
    end type

    ! Die 16 globalen Materialuhren: Wert in Double, Rate je Sekunde Bildzeit; ohne Kürzen.
    type, public :: uv_clock_set
        real(real64) :: value(0:UV_CLOCKS-1) = 0, rate(0:UV_CLOCKS-1) = 0
    contains
        procedure :: set => clock_set
        procedure :: advance => clock_advance
        procedure :: reset => clock_reset
    end type

    type :: uv_slot
        type(uv_program) :: program
        integer :: generation = 0, holders = 0
        logical :: owner = .false.
    end type
    type, public :: uv_program_pool
        private
        type(uv_slot) :: slots(MAX_UV_PROGRAMS)
        ! Zählt jede Änderung der Belegung (Anlegen, Freigeben): Der Renderer lädt den Buffer nur danach neu.
        integer :: changes = 0
    contains
        procedure :: publish
        procedure :: resolve
        procedure :: retain
        procedure :: drop
        procedure :: remove
        procedure :: fetch
        procedure :: slot_instructions
        procedure :: count => pool_count
        procedure :: instructions => pool_instructions
        procedure :: constant_vectors => pool_constants
        procedure :: destroy => pool_destroy
        procedure :: version => pool_version
        procedure :: gpu_words
    end type

    abstract interface
        ! Abtastdienst für `sample`: Karte map an uv, RGBA. Damit liefert die Prüfung echte Texelwerte.
        function uv_sampler(map, uv) result(rgba)
            import :: real64
            integer, intent(in) :: map
            real(real64), intent(in) :: uv(2)
            real(real64) :: rgba(4)
        end function
        ! Würfeldienst für `cube`/`cube-bias`: RGBA der Würfelkarte slot (3 oder 4) in Richtung direction
        ! (nicht null, endlich). Der Dienst tastet ohne Ableitungen Stufe 0 ab, wie das Orakel.
        function uv_cube_sampler(slot, direction) result(rgba)
            import :: real64
            integer, intent(in) :: slot
            real(real64), intent(in) :: direction(3)
            real(real64) :: rgba(4)
        end function
    end interface
    public :: uv_sampler, make_uv_program, evaluate_uv64, evaluate_uv32, uv_floor64, uv_floor32, uv_frame32
    public :: uv_sample_slot, uv_sample_layer
    public :: uv_cube_sampler, make_material_program, evaluate_program64, evaluate_program32, uv_output_word, &
        uv_output_failure, uv_to_linear64
    public :: uv_ramp_given, uv_ramp_fields, uv_ramp_vectors, uv_ramp32, uv_normal32
    ! Basis für `basis`, je Teil gewählt (uv_assignment%basis): native aus Tangente und Normale wie gegeben,
    ! engine die Basis, mit der die Engine die Normalenkarte des Teils dreht (uv_frame32).
    integer, parameter, public :: UV_FRAME_NATIVE = 1, UV_FRAME_ENGINE = 2
contains
    pure logical function program_valid(self) result(ok)
        class(uv_program), intent(in) :: self
        ok = allocated(self%code)
    end function
    pure integer function instruction_count(self) result(n)
        class(uv_program), intent(in) :: self
        n = 0
        if (allocated(self%code)) n = size(self%code, 2)
    end function
    pure integer function constant_count(self) result(n)
        class(uv_program), intent(in) :: self
        n = 0
        if (allocated(self%constants)) n = size(self%constants, 2)
    end function

    ! floor ohne Umweg über eine Ganzzahl (sonst liefe ein großer Wert über).
    elemental real(real64) function uv_floor64(x) result(y)
        real(real64), intent(in) :: x
        y = aint(x)
        if (y > x) y = y - 1
    end function
    elemental real(c_float) function uv_floor32(x) result(y)
        real(c_float), intent(in) :: x
        y = aint(x)
        if (y > x) y = y - 1
    end function

    ! Feld k (ab 1) einer Packung zur Basis 8.
    pure integer function field(word, k) result(v)
        integer(c_int32_t), intent(in) :: word
        integer, intent(in) :: k
        v = modulo(int(word) / 8**(k - 1), 8)
    end function

    ! Konstantenfaltung für den Prüfer: nur, um Teilen durch eine feste Null zu erkennen.
    pure real(c_float) function fold(op, x, y) result(z)
        integer, intent(in) :: op
        real(c_float), intent(in) :: x, y
        z = 0
        select case (op)
        case (UV_OP_ADD); z = x + y
        case (UV_OP_SUB); z = x - y
        case (UV_OP_MUL); z = x * y
        case (UV_OP_DIV); if (y /= 0) z = x / y
        case (UV_OP_FRAC); z = x - uv_floor32(x)
        case (UV_OP_FLOOR); z = uv_floor32(x)
        case (UV_OP_ABS); z = abs(x)
        case (UV_OP_SIN); z = real(sin(real(x, real64)), c_float)
        case (UV_OP_COS); z = real(cos(real(x, real64)), c_float)
        case (UV_OP_MIN); z = min32(x, y)
        case (UV_OP_MAX); z = max32(x, y)
        case (UV_OP_SATURATE); z = min32(max32(x, 0.0_c_float), 1.0_c_float)
        end select
    end function

    ! Skalarprodukt der xyz in Float32, jeder Schritt einzeln gerundet: ((x·a + y·b) + z·c) wie im Shader.
    ! Nicht pure: volatile hält auch -march=native vom Zusammenziehen ab (in pure nicht erlaubt).
    real(c_float) function dot3_32(a, b) result(d)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float), volatile :: s, q
        s = a(1) * b(1)
        q = a(2) * b(2)
        s = s + q
        q = a(3) * b(3)
        d = s + q
    end function
    ! Komponente k (1..3) des Kreuzprodukts in Float32: beide Produkte einzeln gerundet, dann die Differenz.
    real(c_float) function cross32(a, b, k) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        integer, intent(in) :: k
        real(c_float), volatile :: s, q
        integer :: i, j
        i = modulo(k, 3) + 1
        j = modulo(k + 1, 3) + 1
        s = a(i) * b(j)
        q = a(j) * b(i)
        c = s - q
    end function
    ! Viererprodukt in Float32, ((x·a + y·b) + z·c) + w·d, jeder Schritt einzeln gerundet.
    real(c_float) function dot4_32(a, b) result(d)
        real(c_float), intent(in) :: a(4), b(4)
        real(c_float), volatile :: s, q
        s = dot3_32(a(1:3), b(1:3))
        q = a(4) * b(4)
        d = s + q
    end function
    ! Nicht normale Werte gelten als null (Flush to zero), auch ein nicht normales Zwischenergebnis. Vulkan
    ! sichert Denormale nicht zu, und die Zielgeräte (Intel/Mesa) rechnen sie nicht; ausdrücklich hier, damit Orakel
    ! und GPU bitgleich bleiben. ±0 wird +0.
    elemental real(c_float) function uv_normal32(x) result(y)
        real(c_float), intent(in) :: x
        integer(c_int32_t) :: bits
        bits = transfer(x, 0_c_int32_t)
        y = x
        if (iand(bits, int(z'7f800000', c_int32_t)) == 0) y = 0.0_c_float
    end function
    ! x·s, dann +b, je einmal in Float32 gerundet und nicht normale Zwischenwerte auf null (volatile hält auch
    ! -march=native vom Zusammenziehen zu FMA ab); aus den Bits des Ergebnisses das niedrigste Byte als vorzeichenlose
    ! Zahl, danach mal UV_BYTE_SCALE. Nicht endlich (NaN, ±Unendlich aus nicht endlichem Eingang, s, b oder Überlauf)
    ! scheitert; der Wert ist dann 0.
    real(c_float) function byte_quantize32(x, s, b, failed) result(y)
        real(c_float), intent(in) :: x, s, b
        logical, intent(out) :: failed
        real(c_float), volatile :: product, total
        integer(c_int32_t) :: bits
        product = uv_normal32(uv_normal32(x) * uv_normal32(s))
        total = uv_normal32(product + uv_normal32(b))
        failed = .not. ieee_is_finite(total)
        y = 0
        if (failed) return
        bits = transfer(total, 0_c_int32_t)
        y = real(iand(bits, 255_c_int32_t), c_float) * UV_BYTE_SCALE
    end function
    ! Dasselbe für das Double-Orakel: Die Operation ist durch Float32-Bits bestimmt, deshalb werden Eingaben und beide
    ! Rechenschritte ausdrücklich nach Float32 gerundet (mit Flush to zero); Ergebnis ist der Float32-Wert in Double,
    ! also genau das, was run32 liefert.
    real(real64) function byte_quantize64(x, s, b, failed) result(y)
        real(real64), intent(in) :: x, s, b
        logical, intent(out) :: failed
        real(c_float), volatile :: product, total
        integer(c_int32_t) :: bits
        product = uv_normal32(uv_normal32(real(x, c_float)) * uv_normal32(real(s, c_float)))
        total = uv_normal32(product + uv_normal32(real(b, c_float)))
        failed = .not. ieee_is_finite(total)
        y = 0
        if (failed) return
        bits = transfer(total, 0_c_int32_t)
        y = real(real(iand(bits, 255_c_int32_t), c_float) * UV_BYTE_SCALE, real64)
    end function
    ! min und max wie GLSL: min(x, y) = y < x ? y : x, max(x, y) = x < y ? y : x (ein NaN in x bleibt, eines in y
    ! nicht). saturate ist min(max(x, 0), 1), behält −0.
    elemental real(real64) function min64(x, y) result(z)
        real(real64), intent(in) :: x, y
        z = x
        if (y < x) z = y
    end function
    elemental real(real64) function max64(x, y) result(z)
        real(real64), intent(in) :: x, y
        z = x
        if (x < y) z = y
    end function
    elemental real(c_float) function min32(x, y) result(z)
        real(c_float), intent(in) :: x, y
        z = x
        if (y < x) z = y
    end function
    elemental real(c_float) function max32(x, y) result(z)
        real(c_float), intent(in) :: x, y
        z = x
        if (x < y) z = y
    end function
    ! to_linear: sRGB nach linear (IEC 61966-2-1) mit gespiegelter Kurve für negative Werte, damit nichts still
    ! auf null fällt; in Float32 das einmal gerundete Double (Toleranzklasse wie sin/cos).
    elemental real(real64) function uv_to_linear64(x) result(y)
        real(real64), intent(in) :: x
        y = sign(uv_srgb_decode(abs(x)), x)
    end function
    ! select: Ist cond endlich und mindestens null (auch −0), der zweite Operand, sonst (NaN, ±Unendlich,
    ! negativ) der dritte.
    elemental logical function chooses_second(cond) result(yes)
        real(real64), intent(in) :: cond
        yes = .false.
        if (ieee_is_finite(cond)) yes = cond >= 0
    end function

    ! Flush to zero in Double nach der Float32-Grenze (Beträge unter der kleinsten normalen Float32-Zahl, auch −0,
    ! werden +0), wie uv_normal32 im Float32-Weg und uv_program_normal im Shader.
    elemental real(real64) function uv_normal64(x) result(y)
        real(real64), intent(in) :: x
        y = x
        if (abs(x) < real(tiny(1.0_c_float), real64)) y = 0
    end function
    ! pow, sqrt, exp, log und atan2 einer Komponente in Double (a, b schon nach Flush to zero). failed: der
    ! Bereich der Operation ist verlassen (pow: a < 0, a = 0 mit b ≤ 0, z = b·log2 a über 126; sqrt: a < 0; exp: a über
    ! 88; log: a ≤ 0; atan2: a = b = 0) oder eine Eingabe nicht endlich; der Wert ist dann 0. pow(0, b > 0) ist 0, ein
    ! Ergebnis unter der kleinsten Normalen 0 (z unter −126 bei pow, a unter −88 bei exp).
    subroutine math_kernel(op, a, b, y, failed)
        integer, intent(in) :: op
        real(real64), intent(in) :: a, b
        real(real64), intent(out) :: y
        logical, intent(out) :: failed
        real(real64) :: z
        y = 0
        failed = .not. ieee_is_finite(a)
        if (ARITY(op) == 2) failed = failed .or. .not. ieee_is_finite(b)
        if (failed) return
        select case (op)
        case (UV_OP_POW)
            failed = a < 0 .or. (a == 0 .and. b <= 0)
            if (failed .or. a == 0) return
            z = b * (log(a) / log(2.0_real64))
            failed = z > 126
            if (failed .or. z < -126) return
            y = 2.0_real64**z
        case (UV_OP_SQRT)
            failed = a < 0
            if (.not. failed) y = sqrt(a)
        case (UV_OP_EXP)
            failed = a > 88
            if (.not. failed .and. a >= -88) y = exp(a)
        case (UV_OP_LOG)
            failed = .not. (a > 0)
            if (.not. failed) y = log(a)
        case (UV_OP_ATAN2)
            failed = a == 0 .and. b == 0
            if (.not. failed) y = atan2(a, b)
        end select
        y = uv_normal64(y)
    end subroutine math_kernel
    subroutine math64(op, a, b, y, failed)
        integer, intent(in) :: op
        real(real64), intent(in) :: a, b
        real(real64), intent(out) :: y
        logical, intent(out) :: failed
        call math_kernel(op, uv_normal64(a), uv_normal64(b), y, failed)
    end subroutine math64
    real(c_float) function math32(op, a, b, failed) result(y)
        integer, intent(in) :: op
        real(c_float), intent(in) :: a, b
        logical, intent(out) :: failed
        real(real64) :: wide
        call math_kernel(op, real(uv_normal32(a), real64), real(uv_normal32(b), real64), wide, failed)
        y = uv_normal32(real(wide, c_float))
    end function math32

    ! xyz / Länge in Float32 wie der Shader: Längenquadrat links nach rechts, Wurzel, Teilen je Komponente; zero bei
    ! Längenquadrat null (dann unverändert).
    subroutine normalized32(v, zero)
        real(c_float), intent(inout) :: v(3)
        logical, intent(out) :: zero
        real(c_float), volatile :: s, q
        integer :: k
        s = dot3_32(v, v)
        zero = s == 0
        if (zero) return
        q = sqrt(s)
        do k = 1, 3
            v(k) = v(k) / q
        end do
    end subroutine

    ! Basis mit den Spalten T, B, N aus der interpolierten Normale und Tangente (xyz, w), Schritt für Schritt in Float32
    ! wie uv_program_frame in shaders/uv_program.glsl. kind UV_FRAME_NATIVE: N und T je normiert, B = (N × T) · w
    ! mit dem interpolierten w, ohne Orthogonalisieren. UV_FRAME_ENGINE: die Basis der Normalenkarte (mapped_normal in
    ! mesh.frag): T gegen N orthogonalisiert und normiert, B = (N × T) · w mit interpolierter Händigkeit (interpolated),
    ! sonst · sign(w); ungültig, wenn T an N verschwindet (Längenquadrat höchstens 1e-12) oder ohne interpolated
    ! |w| ≤ 0,5. bad: Nullrichtung oder ungültig; `basis` scheitert dann (Fehlerbits, festes Fehlerergebnis).
    subroutine uv_frame32(kind, normal, tangent, interpolated, basis, bad)
        integer, intent(in) :: kind
        real(c_float), intent(in) :: normal(3), tangent(4)
        logical, intent(in) :: interpolated
        real(c_float), intent(out) :: basis(3, 3)
        logical, intent(out) :: bad
        real(c_float) :: n(3), t(3), b(3), w
        real(c_float), volatile :: d, q
        logical :: zero
        integer :: k
        basis = 0
        n = normal; t = tangent(1:3); w = tangent(4)
        call normalized32(n, bad)
        if (bad) return
        if (kind == UV_FRAME_ENGINE) then
            d = dot3_32(n, t)
            do k = 1, 3
                q = n(k) * d
                t(k) = t(k) - q
            end do
            bad = .not. (dot3_32(t, t) > 1.0e-12_c_float)
            if (.not. interpolated) then
                bad = bad .or. .not. (abs(w) > 0.5_c_float)
                w = sign(1.0_c_float, w)
            end if
            if (bad) return
        end if
        call normalized32(t, zero)
        bad = zero
        if (bad) return
        do k = 1, 3
            b(k) = cross32(n, t, k)
            b(k) = b(k) * w
        end do
        basis(:, 1) = t; basis(:, 2) = b; basis(:, 3) = n
    end subroutine uv_frame32

    ! Prüft und übernimmt ein UV-Programm (Kurzform): code(4,n) mit Operation, Ziel, Quellen, Angabe;
    ! constants(4,m); result ist das Register des Ergebnisses: im Fragment dessen xy (ein Ausgang uv), im Eckpunkt
    ! der ganze Vierer (ein Ausgang vertex). Atomar: Bei Fehler bleibt program leer und error nennt den ersten Grund.
    subroutine make_uv_program(stage, code, constants, result, program, error)
        integer, intent(in) :: stage, result
        integer(c_int32_t), intent(in) :: code(:,:)
        real(c_float), intent(in) :: constants(:,:)
        type(uv_program), intent(out) :: program
        character(len=:), allocatable, intent(out) :: error
        integer :: kind
        error = 'UV-Programm: Stufe muss 0 (Fragment) oder 1 (Eckpunkt) sein.'
        if (stage /= UV_STAGE_FRAGMENT .and. stage /= UV_STAGE_VERTEX) return
        kind = UV_OUT_UV
        if (stage == UV_STAGE_VERTEX) kind = UV_OUT_VERTEX
        call build_program(stage, code, constants, [kind], [result], .true., program, error)
    end subroutine make_uv_program

    ! Ein Materialprogramm mit 1..4 Ausgängen (kinds UV_OUT_*, registers 0..7, in dieser Folge). Stufe 0 Fragment
    ! (uv allein, sonst albedo, emission, surface, normal oder normal-world, oder final allein), 1 Eckpunkt (vertex, auch
    ! mehrfach), 2 Licht (diffuse). Sonst wie make_uv_program, dazu höchstens 4 Abtastungen (sample, cube) außer im
    ! UV-Programm mit dem einen Ausgang uv.
    subroutine make_material_program(stage, code, constants, kinds, registers, program, error)
        integer, intent(in) :: stage, kinds(:), registers(:)
        integer(c_int32_t), intent(in) :: code(:,:)
        real(c_float), intent(in) :: constants(:,:)
        type(uv_program), intent(out) :: program
        character(len=:), allocatable, intent(out) :: error
        call build_program(stage, code, constants, kinds, registers, .false., program, error)
    end subroutine make_material_program

    ! Gemeinsamer Prüfer. short: Kurzform mit den Meldungen der UV-Programme.
    subroutine build_program(stage, code, constants, kinds, registers, short, program, error)
        integer, intent(in) :: stage, kinds(:), registers(:)
        integer(c_int32_t), intent(in) :: code(:,:)
        real(c_float), intent(in) :: constants(:,:)
        logical, intent(in) :: short
        type(uv_program), intent(out) :: program
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: prefix
        integer :: n, m, i, k, op, d, p, sel, limit, inputs, clocks, reads, samples, outputs, chosen
        integer :: src(4), layers(UV_SAMPLE_MAPS-1)
        logical :: written(0:UV_REGISTERS-1), known(4,0:UV_REGISTERS-1), live(4,0:UV_REGISTERS-1)
        logical :: zero_divisor(4,size(code,2)), zero_direction(size(code,2)), need(4), tk(4), qbad(4), material, extended
        logical :: procedural
        real(c_float) :: kv(4,0:UV_REGISTERS-1), tv(4)
        ! Die Konstanten mit den Werten, die die Engine für Rampen ableitet (derive_ramp); so faltet der Prüfer
        ! const auf denselben Werten, die Orakel und GPU lesen.
        real(c_float), allocatable :: work(:,:)
        character(len=:), allocatable :: reason
        character(len=160) :: line
        n = size(code, 2); m = size(constants, 2); outputs = size(kinds)
        prefix = 'UV-Programm: '
        if (.not. short) prefix = 'Materialprogramm: '
        error = prefix // 'Stufe muss 0 (Fragment), 1 (Eckpunkt) oder 2 (Licht) sein.'
        if (stage < UV_STAGE_FRAGMENT .or. stage > UV_STAGE_LIGHT) return
        limit = MAX_UV_FRAGMENT_INSTRUCTIONS
        if (stage == UV_STAGE_VERTEX) limit = MAX_UV_VERTEX_INSTRUCTIONS
        if (stage == UV_STAGE_LIGHT) limit = MAX_UV_LIGHT_INSTRUCTIONS
        write (line, '(2a,i0,a)') prefix, 'Zahl der Anweisungen außerhalb 1..', limit, '.'
        error = trim(line)
        if (size(code, 1) /= 4 .or. n < 1 .or. n > limit) return
        error = prefix // 'Zahl der Konstantenvierer außerhalb 0..64.'
        if (size(constants, 1) /= 4 .or. m > MAX_UV_CONSTANTS) return
        error = prefix // 'Zahl der Ausgänge außerhalb 1..4.'
        if (outputs < 1 .or. outputs > MAX_UV_OUTPUTS .or. size(registers) /= outputs) return
        do k = 1, outputs
            error = 'Materialprogramm: Register eines Ausgangs außerhalb 0..7.'
            if (short) error = 'UV-Programm: Ergebnisregister außerhalb 0..7.'
            if (registers(k) < 0 .or. registers(k) >= UV_REGISTERS) return
            error = prefix // 'Ausgang in dieser Stufe nicht erlaubt (Fragment uv, albedo, emission, final, surface, ' // &
                    'normal, normal-world; ' // &
                    'Eckpunkt vertex; Licht diffuse).'
            if (.not. kind_allowed(kinds(k), stage)) return
            error = prefix // 'Ausgang doppelt (nur vertex darf mehrfach stehen).'
            if (kinds(k) /= UV_OUT_VERTEX .and. any(kinds(:k - 1) == kinds(k))) return
        end do
        error = prefix // 'Der Ausgang uv steht allein.'
        if (any(kinds == UV_OUT_UV) .and. outputs > 1) return
        error = prefix // 'final schließt albedo, emission, surface und normal aus.'
        if (any(kinds == UV_OUT_FINAL) .and. (any(kinds == UV_OUT_ALBEDO) .or. any(kinds == UV_OUT_EMISSION) .or. &
            any(kinds == UV_OUT_SURFACE) .or. any(kinds == UV_OUT_NORMAL) .or. any(kinds == UV_OUT_NORMAL_WORLD))) return
        ! Eine Normale je Programm, im Tangentenraum oder in der Welt.
        error = prefix // 'normal und normal-world schließen sich aus.'
        if (any(kinds == UV_OUT_NORMAL) .and. any(kinds == UV_OUT_NORMAL_WORLD)) return
        if (m > 0) then
            error = prefix // 'Konstante nicht endlich.'
            if (.not. all(ieee_is_finite(constants))) return
        end if
        material = stage == UV_STAGE_LIGHT .or. outputs > 1 .or. &
                   (kinds(1) /= UV_OUT_UV .and. kinds(1) /= UV_OUT_VERTEX)
        ! Rampen zuerst: ihre Konstanten prüfen und die abgeleiteten schreiben, bevor const sie liest.
        work = constants
        if (.not. derive_ramps(code, stage, work)) return
        ! Vorwärts: Felder, Stufe, gelesene Register, bekannte Werte (Konstanten und feste Nullen der Eingaben).
        written = .false.; known = .false.; kv = 0; inputs = 0; clocks = 0; reads = 0; samples = 0; layers = 0
        extended = .false.; procedural = .false.
        zero_divisor = .false.; zero_direction = .false.
        do i = 1, n
            op = int(code(1, i)); d = int(code(2, i)); p = int(code(4, i))
            if (op < 1 .or. op > LAST_OP .or. op == RESERVED_OP) then
                call fail(i, 'unbekannte Operation')
                return
            end if
            if (iand(STAGES(op), 2**stage) == 0) then
                call fail(i, stage_reason(STAGES(op)))
                return
            end if
            if (d < 0 .or. d >= UV_REGISTERS) then
                call fail(i, 'Zielregister außerhalb 0..7')
                return
            end if
            if (code(3, i) < 0 .or. int(code(3, i)) >= 8**ARITY(op)) then
                call fail(i, 'Quellfeld außerhalb der Quellen dieser Operation')
                return
            end if
            do k = 1, ARITY(op)
                src(k) = field(code(3, i), k)
                if (.not. written(src(k))) then
                    call fail(i, 'liest ein ungeschriebenes Register')
                    return
                end if
            end do
            if (.not. parameter_ok(op, p, m)) then
                call fail(i, 'Angabe außerhalb ihres Bereichs')
                return
            end if
            if (any(op == [UV_OP_CUBE, UV_OP_CUBE_BIAS, UV_OP_MAP, UV_OP_PARAM, UV_OP_SHADING_NORMAL, UV_OP_LIGHT, &
                           UV_OP_ATTRIBUTE, UV_OP_MODEL, UV_OP_SKIN_DIRECTION, UV_OP_DYN, UV_OP_SCENE_DEPTH, UV_OP_CLIP, &
                           UV_OP_PROJECTION, UV_OP_OBJECT, UV_OP_WORLD, UV_OP_WORLD_NORMAL, UV_OP_VERTEX_COLOR, &
                           UV_OP_SCREEN_UV, UV_OP_SCENE_DISTANCE, UV_OP_RAMP, UV_OP_NOISE, UV_OP_PATTERN, &
                           UV_OP_UV_FRAME])) material = .true.
            if (op == UV_OP_DOT4 .or. op >= UV_OP_MIN .or. (op == UV_OP_SAMPLE .and. p > 0)) extended = .true.
            tk = .false.; tv = 0
            select case (op)
            case (UV_OP_UV)
                inputs = ior(inputs, 2**p)
                tk(3:4) = .true.
            case (UV_OP_CONST)
                tk = .true.; tv = work(:, p + 1)
            case (UV_OP_COLOR)
                inputs = ior(inputs, UV_USES_COLOR)
            case (UV_OP_NORMAL)
                inputs = ior(inputs, UV_USES_NORMAL)
                tk(4) = .true.
            case (UV_OP_TIME)
                clocks = ior(clocks, 2**p)
            case (UV_OP_VERTEX)
                inputs = ior(inputs, UV_USES_VERTEX(p))
            case (UV_OP_ADD, UV_OP_SUB, UV_OP_MUL, UV_OP_DIV, UV_OP_MIN, UV_OP_MAX)
                do k = 1, 4
                    tk(k) = known(k, src(1)) .and. known(k, src(2))
                    if (op == UV_OP_DIV) then
                        if (known(k, src(2))) zero_divisor(k, i) = kv(k, src(2)) == 0
                        if (zero_divisor(k, i)) tk(k) = .false.
                    end if
                    if (tk(k)) tv(k) = fold(op, kv(k, src(1)), kv(k, src(2)))
                end do
            case (UV_OP_FRAC, UV_OP_FLOOR, UV_OP_ABS, UV_OP_SIN, UV_OP_COS, UV_OP_SATURATE)
                tk = known(:, src(1))
                do k = 1, 4
                    if (tk(k)) tv(k) = fold(op, kv(k, src(1)), 0.0_c_float)
                end do
            case (UV_OP_SWIZZLE)
                do k = 1, 4
                    sel = field(code(4, i), k)
                    if (sel <= 3) then
                        tk(k) = known(sel + 1, src(1)); tv(k) = kv(sel + 1, src(1))
                    else
                        tk(k) = .true.; tv(k) = real(sel - 4, c_float)
                    end if
                end do
            case (UV_OP_COMBINE)
                do k = 1, 4
                    sel = field(code(4, i), k)
                    tk(k) = known(sel + 1, src(k)); tv(k) = kv(sel + 1, src(k))
                end do
            case (UV_OP_SAMPLE)
                samples = samples + 1
                if (p == 0) then
                    inputs = ior(inputs, UV_USES_SAMPLE)
                else
                    reads = ior(reads, UV_READS_SAMPLE(uv_sample_slot(p))); material = .true.
                    layers(uv_sample_slot(p)) = max(layers(uv_sample_slot(p)), uv_sample_layer(p) + 1)
                end if
            case (UV_OP_VIEW)
                inputs = ior(inputs, UV_USES_VIEW)
                tk(4) = .true.
            case (UV_OP_BASIS)
                inputs = ior(inputs, UV_USES_BASIS)
                tk(4) = .true.
            case (UV_OP_FROM_BASIS)
                inputs = ior(inputs, UV_USES_FROM_BASIS)
                tk(4) = .true.
            case (UV_OP_NORMALIZE)
                zero_direction(i) = all(known(1:3, src(1)))
                if (zero_direction(i)) zero_direction(i) = all(kv(1:3, src(1)) == 0)
                tk(4) = .true.
            case (UV_OP_CUBE, UV_OP_CUBE_BIAS)
                zero_direction(i) = all(known(1:3, src(1)))
                if (zero_direction(i)) zero_direction(i) = all(kv(1:3, src(1)) == 0)
                samples = samples + 1
                if (p == UV_CUBE_MAP2) then
                    reads = ior(reads, UV_READS_CUBE2)
                else
                    reads = ior(reads, UV_READS_CUBE)
                end if
                ! Der Bias (b.x) belegt keinen festen Wert für die Nullperiodenprüfung; nur die Richtung zählt.
                if (op == UV_OP_CUBE_BIAS) tk = .false.
            case (UV_OP_DOT3)
                if (all(known(1:3, src(1))) .and. all(known(1:3, src(2)))) then
                    tk = .true.; tv = dot3_32(kv(1:3, src(1)), kv(1:3, src(2)))
                end if
            case (UV_OP_DOT4)
                if (all(known(:, src(1))) .and. all(known(:, src(2)))) then
                    tk = .true.; tv = dot4_32(kv(:, src(1)), kv(:, src(2)))
                end if
            case (UV_OP_CROSS)
                tk(4) = .true.
                do k = 1, 3
                    tk(k) = all(known(1:3, src(1))) .and. all(known(1:3, src(2)))
                    if (tk(k)) tv(k) = cross32(kv(1:3, src(1)), kv(1:3, src(2)), k)
                end do
            case (UV_OP_TO_LINEAR)
                tk(4) = known(4, src(1)); tv(4) = kv(4, src(1))
            case (UV_OP_MAP)
                reads = ior(reads, UV_READS_MAP(p))
            case (UV_OP_PARAM)
                reads = ior(reads, UV_READS_PARAM(p))
            case (UV_OP_DYN)
                reads = ior(reads, UV_READS_DYN(p))
            case (UV_OP_BASE_COLOR)
                reads = ior(reads, UV_READS_BASE_COLOR)
            case (UV_OP_SHADING_NORMAL)
                reads = ior(reads, UV_READS_SHADING_NORMAL)
                tk(4) = .true.
            case (UV_OP_LIGHT)
                reads = ior(reads, UV_READS_LIGHT)
                tk(4) = .true.
            case (UV_OP_ATTRIBUTE)
                reads = ior(reads, UV_READS_ATTRIBUTE(p))
            case (UV_OP_SKIN_DIRECTION)
                reads = ior(reads, UV_READS_SKIN_DIRECTION(p))
                tk(4) = .true.
            case (UV_OP_MODEL)
                reads = ior(reads, UV_READS_MODEL)
                tk(4) = .true.
            case (UV_OP_SELECT)
                ! Bekannt, wenn die Bedingung und der gewählte Operand es sind.
                do k = 1, 4
                    if (.not. known(k, src(1))) cycle
                    chosen = src(3)
                    if (chooses_second(real(kv(k, src(1)), real64))) chosen = src(2)
                    tk(k) = known(k, chosen); tv(k) = kv(k, chosen)
                end do
            case (UV_OP_BYTE_QUANTIZE)
                ! xyz aus den drei Quellen bekannt; w ist fest 0. Ein nicht endlicher fester Wert ist nicht bekannt
                ! (er scheitert zur Laufzeit), damit die Nullperiodenprüfung ihn nicht als Null liest.
                qbad = .false.
                do k = 1, 3
                    tk(k) = known(k, src(1)) .and. known(k, src(2)) .and. known(k, src(3))
                    if (tk(k)) tv(k) = byte_quantize32(kv(k, src(1)), kv(k, src(2)), kv(k, src(3)), qbad(k))
                    if (tk(k)) tk(k) = .not. qbad(k)
                end do
                tk(4) = .true.; tv(4) = 0
            case (UV_OP_SCENE_DEPTH)
                ! Die Tiefe hängt am Koordinatenpaar und am Bild; nichts davon ist eine Konstante. w = 0.
                reads = ior(reads, UV_READS_SCENE_DEPTH)
                tk(4) = .true.; tv(4) = 0
            case (UV_OP_CLIP, UV_OP_PROJECTION)
                ! Größen des Bildes dieser Kamera; w von clip ist die homogene Tiefe, von projection fest 0. Ohne
                ! Tiefenkopie (kein Eingabebit).
            case (UV_OP_VERTEX_COLOR)
                inputs = ior(inputs, UV_USES_VERTEX_COLOR)
            case (UV_OP_SCREEN_UV)
                ! (u, v, 0, 0).
                tk(3:4) = .true.
            case (UV_OP_SCENE_DISTANCE)
                ! Abstand in x, y bis w fest 0; liest die Tiefenkopie wie scene-depth.
                reads = ior(reads, UV_READS_SCENE_DEPTH)
                tk(2:4) = .true.
            case (UV_OP_OBJECT)
                reads = ior(reads, UV_READS_OBJECT)
                tk(4) = .true.
            case (UV_OP_WORLD)
                reads = ior(reads, UV_READS_WORLD)
                tk(4) = .true.
            case (UV_OP_WORLD_NORMAL)
                reads = ior(reads, UV_READS_WORLD_NORMAL)
                tk(4) = .true.
            case (UV_OP_RAMP)
                ! (r, g, b, 1); nie gefaltet (wie sin/cos im Übersetzer), w ist eine feste 1.
                procedural = .true.
                tk(4) = .true.; tv(4) = 1
            case (UV_OP_NOISE)
                ! (v, v, v, v); nie gefaltet (die Blende hängt an den Ableitungen des Bildpunkts).
                procedural = .true.
            case (UV_OP_PATTERN)
                ! (out, mortar, cell, out); nie gefaltet (wie noise).
                procedural = .true.
            case (UV_OP_UV_FRAME)
                ! Nie gefaltet (der Rahmen hängt an den Ableitungen des Bildpunkts); w ist eine feste 0.
                procedural = .true.
                tk(4) = .true.
            end select
            written(d) = .true.; known(:, d) = tk; kv(:, d) = tv
        end do
        do k = 1, outputs
            error = 'Materialprogramm: Register eines Ausgangs wird nie geschrieben.'
            if (short) error = 'UV-Programm: Ergebnisregister wird nie geschrieben.'
            if (.not. written(registers(k))) return
        end do
        if (samples > MAX_UV_SAMPLES .and. .not. (outputs == 1 .and. kinds(1) == UV_OUT_UV)) then
            error = 'Materialprogramm: höchstens 12 Abtastungen (sample, cube, cube-bias) je Programm.'
            return
        end if
        ! Rückwärts: Nur Komponenten, die einen Ausgang erreichen (uv xy, emission und diffuse xyz, sonst alle vier),
        ! zählen für feste Nullen beim Teilen, Normieren und beim Würfel.
        live = .false.
        do k = 1, outputs
            live(:, registers(k)) = live(:, registers(k)) .or. output_reach(kinds(k))
        end do
        do i = n, 1, -1
            op = int(code(1, i)); d = int(code(2, i))
            need = live(:, d)
            live(:, d) = .false.
            if (.not. any(need)) cycle
            do k = 1, ARITY(op)
                src(k) = field(code(3, i), k)
            end do
            select case (op)
            case (UV_OP_ADD, UV_OP_SUB, UV_OP_MUL, UV_OP_DIV, UV_OP_MIN, UV_OP_MAX, UV_OP_POW, UV_OP_ATAN2)
                if (op == UV_OP_DIV) then
                    if (any(need .and. zero_divisor(:, i))) then
                        call fail(i, 'teilt durch eine feste Null (Nullperiode)')
                        return
                    end if
                end if
                live(:, src(1)) = live(:, src(1)) .or. need
                live(:, src(2)) = live(:, src(2)) .or. need
            case (UV_OP_FRAC, UV_OP_FLOOR, UV_OP_ABS, UV_OP_SIN, UV_OP_COS, UV_OP_SATURATE, UV_OP_TO_LINEAR, &
                  UV_OP_SQRT, UV_OP_EXP, UV_OP_LOG)
                live(:, src(1)) = live(:, src(1)) .or. need
            case (UV_OP_SWIZZLE)
                do k = 1, 4
                    sel = field(code(4, i), k)
                    if (need(k) .and. sel <= 3) live(sel + 1, src(1)) = .true.
                end do
            case (UV_OP_COMBINE)
                do k = 1, 4
                    sel = field(code(4, i), k)
                    if (need(k)) live(sel + 1, src(k)) = .true.
                end do
            case (UV_OP_SAMPLE)
                live(1:2, src(1)) = .true.
            case (UV_OP_BASIS, UV_OP_FROM_BASIS, UV_OP_MODEL)
                if (any(need(1:3))) live(1:3, src(1)) = .true.
            case (UV_OP_NORMALIZE)
                if (any(need(1:3))) then
                    if (zero_direction(i)) then
                        call fail(i, 'normiert eine feste Nullrichtung')
                        return
                    end if
                    live(1:3, src(1)) = .true.
                end if
            case (UV_OP_CUBE, UV_OP_CUBE_BIAS)
                if (zero_direction(i)) then
                    call fail(i, 'tastet den Würfel in einer festen Nullrichtung ab')
                    return
                end if
                live(1:3, src(1)) = .true.
                if (op == UV_OP_CUBE_BIAS) live(1, src(2)) = .true.
            case (UV_OP_DOT3)
                live(1:3, src(1)) = .true.; live(1:3, src(2)) = .true.
            case (UV_OP_DOT4)
                live(:, src(1)) = .true.; live(:, src(2)) = .true.
            case (UV_OP_CROSS)
                ! Komponente k liest die beiden anderen Komponenten beider Quellen.
                do k = 1, 3
                    if (.not. need(k)) cycle
                    live(modulo(k, 3) + 1, src(1)) = .true.; live(modulo(k + 1, 3) + 1, src(1)) = .true.
                    live(modulo(k, 3) + 1, src(2)) = .true.; live(modulo(k + 1, 3) + 1, src(2)) = .true.
                end do
            case (UV_OP_SELECT)
                do k = 1, 3
                    live(:, src(k)) = live(:, src(k)) .or. need
                end do
            case (UV_OP_BYTE_QUANTIZE)
                ! Nur xyz der drei Quellen werden gelesen; w der Quellen und das feste w des Ergebnisses nicht.
                do k = 1, 3
                    live(1:3, src(k)) = live(1:3, src(k)) .or. need(1:3)
                end do
            case (UV_OP_SCENE_DEPTH)
                ! Gelesen wird das Koordinatenpaar der Quelle.
                live(1:2, src(1)) = .true.
            case (UV_OP_RAMP)
                ! Gelesen wird nur x (t = saturate(a.x)).
                live(1, src(1)) = .true.
            case (UV_OP_NOISE)
                ! Gelesen werden xy, mit 3D xyz.
                live(1:uv_noise_reads(int(code(4, i))), src(1)) = .true.
            case (UV_OP_PATTERN)
                ! Gelesen werden xy.
                live(1:2, src(1)) = .true.
            case (UV_OP_UV_FRAME)
                ! Richtung xyz, Koordinate xy, Normale xyz.
                live(1:3, src(1)) = .true.; live(1:2, src(2)) = .true.; live(1:3, src(3)) = .true.
            end select
        end do
        program%stage = stage
        program%code = code
        if (m > 0) then
            program%constants = work
        else
            allocate (program%constants(4, 0))
        end if
        program%result = registers(1)
        program%inputs = inputs
        program%clocks = clocks
        program%outputs = outputs
        program%output_kind(:outputs) = kinds
        program%output_register(:outputs) = registers
        program%reads = reads
        program%layers = layers
        program%material = material
        program%extended = extended .or. material
        program%procedural = procedural
        error = ''
    contains
        subroutine fail(instruction, reason)
            integer, intent(in) :: instruction
            character(len=*), intent(in) :: reason
            write (line, '(2a,i0,2a)') prefix, 'Anweisung ', instruction, ': ', reason
            error = trim(line) // '.'
        end subroutine

        ! Jede Rampe (Operation 59) im Fragment: Angabe, Platz der Vierer, Werte; die Blöcke verschiedener Rampen
        ! dürfen sich nicht überschneiden (die Engine schreibt in ihre abgeleiteten Vierer). false mit error. Ebenso
        ! jedes Rauschen (Operation 58, drei Vierer, derive_noise); Rampen und Rauschen teilen keine Vierer. Ebenso
        ! jedes Muster (Operation 60, vier Vierer, derive_pattern).
        logical function derive_ramps(code, stage, work) result(ok)
            integer(c_int32_t), intent(in) :: code(:,:)
            integer, intent(in) :: stage
            real(c_float), intent(inout) :: work(:,:)
            logical :: claimed(size(work, 2))
            integer :: given(size(code, 2)), made(size(code, 2)), j, at, points, blend, total, done, kind, octaves, mode
            logical :: hsv, fine, three, warp
            ok = .false.
            claimed = .false.; done = 0
            do j = 1, size(code, 2)
                if (all(code(1, j) /= [UV_OP_RAMP, UV_OP_NOISE, UV_OP_PATTERN]) .or. stage /= UV_STAGE_FRAGMENT) cycle
                if (any(given(:done) == code(4, j) .and. made(:done) == code(1, j))) cycle
                total = 0
                if (code(1, j) == UV_OP_RAMP) then
                    call uv_ramp_fields(int(code(4, j)), at, points, blend, hsv, fine)
                    if (fine) total = uv_ramp_vectors(points, hsv)
                else if (code(1, j) == UV_OP_NOISE) then
                    call uv_noise_fields(int(code(4, j)), at, kind, three, octaves, mode, warp, fine)
                    total = UV_NOISE_VECTORS
                else
                    call uv_pattern_fields(int(code(4, j)), at, kind, fine)
                    total = UV_PATTERN_VECTORS
                end if
                if (.not. fine .or. at + total > size(work, 2)) then
                    call fail(j, 'Angabe außerhalb ihres Bereichs')
                    return
                end if
                if (any(claimed(at + 1:at + total))) then
                    call fail(j, 'Konstanten der Rampe, des Rauschens oder des Musters überschneiden sich mit anderen')
                    return
                end if
                if (code(1, j) == UV_OP_RAMP) then
                    call derive_ramp(int(code(4, j)), work, reason)
                else if (code(1, j) == UV_OP_NOISE) then
                    call derive_noise(int(code(4, j)), work, reason)
                else
                    call derive_pattern(int(code(4, j)), work, reason)
                end if
                if (len(reason) > 0) then
                    call fail(j, reason)
                    return
                end if
                claimed(at + 1:at + total) = .true.
                done = done + 1; given(done) = int(code(4, j)); made(done) = int(code(1, j))
            end do
            ok = .true.
        end function derive_ramps
    end subroutine build_program

    ! Angabe einer Rampe zerlegen (Bits 0–16 Konstantenverweis, 17–20 Punktzahl, 21–22 Übergang, 23 HSV). ok:
    ! Punktzahl 2..8, Übergang 0..2, nichts über Bit 23, nicht negativ.
    pure subroutine uv_ramp_fields(p, at, points, blend, hsv, ok)
        integer, intent(in) :: p
        integer, intent(out) :: at, points, blend
        logical, intent(out) :: hsv, ok
        at = iand(p, UV_RAMP_AT_MASK)
        points = iand(ishft(p, -17), 15)
        blend = iand(ishft(p, -21), 3)
        hsv = btest(p, 23)
        ok = p >= 0 .and. ishft(p, -24) == 0 .and. points >= 2 .and. points <= 8 .and. blend <= UV_RAMP_EASE
    end subroutine uv_ramp_fields

    ! Die Angabe aus ihren Feldern (at: erster Vierer ab 0).
    pure integer function uv_ramp_given(at, points, blend, hsv) result(p)
        integer, intent(in) :: at, points, blend
        logical, intent(in) :: hsv
        p = at + points * 2**17 + blend * 2**21 + merge(2**23, 0, hsv)
    end function uv_ramp_given

    ! Vierer einer Rampe ab ihrem Verweis: ⌈n/4⌉ Lagen, ⌈(n−1)/4⌉ Kehrwerte, n Farben (r, g, b, ·), mit HSV
    ! dahinter n Vierer (h, s, v, 1).
    pure integer function uv_ramp_vectors(points, hsv) result(n)
        integer, intent(in) :: points
        logical, intent(in) :: hsv
        n = (points + 3) / 4 + (points + 2) / 4 + points * merge(2, 1, hsv)
    end function uv_ramp_vectors

    ! Prüft die Konstanten der Rampe mit Angabe p in work (Spalten ab 1; Verweis ab 0) und schreibt, was die
    ! Engine ableitet: nicht normale Lagen und Farben werden null (Flush to zero wie im Shader), die Kehrwerte
    ! 1/(p_i − p_{i−1}) in Float32 (eine korrekt gerundete Teilung auf der CPU; der Shader teilt nie) und bei HSV die
    ! Punkte als (h, s, v, 1) wie hsv_of im Rezeptkern. Abgewiesen: Lagen nicht streng steigend, erste nicht 0, letzte
    ! nicht 1, eine Lücke unter der kleinsten Normalen; Farben über 2^64 im Betrag, mit HSV außerhalb 0..1.
    subroutine derive_ramp(p, work, reason)
        integer, intent(in) :: p
        real(c_float), intent(inout) :: work(:,:)
        character(len=:), allocatable, intent(out) :: reason
        real(c_float), parameter :: LARGEST = 2.0_c_float**64
        real(c_float) :: lags(8), gap
        integer :: at, points, blend, i, first_inverse, first_color
        logical :: hsv, fine
        call uv_ramp_fields(p, at, points, blend, hsv, fine)
        reason = 'Angabe der Rampe außerhalb ihres Bereichs'
        if (.not. fine) return
        first_inverse = at + (points + 3) / 4
        first_color = first_inverse + (points + 2) / 4
        do i = 0, points - 1
            lags(i + 1) = uv_normal32(work(modulo(i, 4) + 1, at + i / 4 + 1))
            work(modulo(i, 4) + 1, at + i / 4 + 1) = lags(i + 1)
        end do
        reason = 'Lagen der Rampe: erste 0, letzte 1, streng steigend'
        if (lags(1) /= 0 .or. lags(points) /= 1) return
        do i = 2, points
            gap = lags(i) - lags(i - 1)
            if (.not. (gap >= tiny(1.0_c_float))) return
        end do
        reason = 'Farben der Rampe: höchstens 2^64 im Betrag, mit HSV in 0..1'
        do i = 0, points - 1
            associate (color => work(1:3, first_color + i + 1))
                if (.not. all(abs(color) <= LARGEST)) return
                if (hsv .and. .not. all(color >= 0 .and. color <= 1)) return
                color = uv_normal32(color)
            end associate
        end do
        do i = 1, points - 1
            gap = lags(i + 1) - lags(i)
            work(modulo(i - 1, 4) + 1, first_inverse + (i - 1) / 4 + 1) = uv_normal32(1.0_c_float / gap)
        end do
        if (hsv) then
            do i = 0, points - 1
                work(:, first_color + points + i + 1) = [uv_normal32(hsv_of(work(1:3, first_color + i + 1))), &
                                                         1.0_c_float]
            end do
        end if
        reason = ''
    end subroutine derive_ramp

    ! Die Rampe in Float32 wie uv_procedural_ramp im Shader (uv_procedural.glsl), jeder Schritt einzeln gerundet
    ! und mit Flush to zero (volatile hält auch -march=native vom Zusammenziehen ab). t = saturate(x); Abschnitt mit
    ! p_{i−1} < t ≤ p_i (der erste schließt 0 ein); l = t − p_{i−1}; linear und weich s = min(l · k_i, 1) mit dem Kehrwert
    ! k_i der Engine (am rechten Stützpunkt, t = p_i, genau 1), weich danach (s·s)·(3 − 2s); konstant s = 1, wenn l ≥ p_i − p_{i−1} (gleich dem Rezeptkern, der
    ! teilt), sonst 0. RGB: c_{i−1}·(1 − s) + c_i·s je Kanal; HSV über die Punkte (h, s, v) wie ramp_color im Rezeptkern,
    ! mit modulo 6 als Abzug von 6 (für 0 ≤ x < 10 dasselbe). Ergebnis (r, g, b, 1). constants und p wie im Programm.
    function uv_ramp32(constants, p, x) result(rgba)
        real(c_float), intent(in) :: constants(:,:)
        integer, intent(in) :: p
        real(c_float), intent(in) :: x
        real(c_float) :: rgba(4)
        real(c_float), volatile :: t, l, s, u, a, b, gap, hue, sat, val, w, q
        real(c_float) :: left, right, inverse, ca(3), cb(3), ha(3), hb(3)
        real(c_float), parameter :: OFFSETS(3) = [0.0_c_float, 4.0_c_float, 2.0_c_float]
        integer :: at, points, blend, first_inverse, first_color, segment, i, k
        logical :: hsv, fine
        call uv_ramp_fields(p, at, points, blend, hsv, fine)
        rgba = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (.not. fine) return
        first_inverse = at + (points + 3) / 4
        first_color = first_inverse + (points + 2) / 4
        t = uv_normal32(min32(max32(x, 0.0_c_float), 1.0_c_float))
        segment = 1
        do i = 1, points - 2
            if (t > lag(i)) segment = i + 1
        end do
        left = lag(segment - 1); right = lag(segment)
        inverse = constants(modulo(segment - 1, 4) + 1, first_inverse + (segment - 1) / 4 + 1)
        l = uv_normal32(t - left)
        gap = uv_normal32(right - left)
        if (blend == UV_RAMP_CONSTANT) then
            s = merge(1.0_c_float, 0.0_c_float, l >= gap)
        else
            ! Am rechten Stützpunkt (t = p_i) genau 1; l · k_i ergäbe dort 1 − 2⁻²⁴, wenn k_i abgerundet ist, und
            ! eine große linke Farbe schlüge durch (2²⁴ · 2⁻²⁴ = 1 statt 0). Verglichen wird t selbst, nicht l mit der
            ! Lücke: Deren Rundung macht auch den Float32-Wert vor p_i gleich.
            s = uv_normal32(l * inverse)
            s = min32(s, 1.0_c_float)
            if (t >= right) s = 1.0_c_float
            if (blend == UV_RAMP_EASE) then
                q = uv_normal32(s * s)
                w = uv_normal32(2.0_c_float * s)
                w = uv_normal32(3.0_c_float - w)
                s = uv_normal32(q * w)
            end if
        end if
        u = uv_normal32(1.0_c_float - s)
        if (.not. hsv) then
            ca = constants(1:3, first_color + segment); cb = constants(1:3, first_color + segment + 1)
            do k = 1, 3
                a = uv_normal32(ca(k) * u)
                b = uv_normal32(cb(k) * s)
                rgba(k) = uv_normal32(a + b)
            end do
            return
        end if
        ha = constants(1:3, first_color + points + segment); hb = constants(1:3, first_color + points + segment + 1)
        gap = uv_normal32(hb(1) - ha(1))
        if (gap > 0.5_c_float) ha(1) = uv_normal32(ha(1) + 1.0_c_float)
        gap = uv_normal32(ha(1) - hb(1))
        if (gap > 0.5_c_float) hb(1) = uv_normal32(hb(1) + 1.0_c_float)
        a = uv_normal32(ha(1) * u); b = uv_normal32(hb(1) * s); hue = uv_normal32(a + b)
        a = uv_normal32(ha(2) * u); b = uv_normal32(hb(2) * s); sat = uv_normal32(a + b)
        a = uv_normal32(ha(3) * u); b = uv_normal32(hb(3) * s); val = uv_normal32(a + b)
        hue = uv_normal32(hue - uv_floor32(hue))
        do k = 1, 3
            w = uv_normal32(hue * 6.0_c_float)
            w = uv_normal32(w + OFFSETS(k))
            if (w >= 6.0_c_float) w = uv_normal32(w - 6.0_c_float)
            w = uv_normal32(abs(uv_normal32(w - 3.0_c_float)) - 1.0_c_float)
            w = min32(max32(w, 0.0_c_float), 1.0_c_float)
            w = uv_normal32(1.0_c_float - w)
            w = uv_normal32(sat * w)
            w = uv_normal32(1.0_c_float - w)
            w = uv_normal32(val * w)
            rgba(k) = min32(max32(w, 0.0_c_float), 1.0_c_float)
        end do
    contains
        real(c_float) function lag(i) result(v)
            integer, intent(in) :: i
            v = constants(modulo(i, 4) + 1, at + i / 4 + 1)
        end function lag
    end function uv_ramp32

    ! Warum eine Operation in einer Stufe fehlt, nach ihren Stufen.
    pure function stage_reason(stages_of) result(reason)
        integer, intent(in) :: stages_of
        character(len=:), allocatable :: reason
        select case (stages_of)
        case (IN_FRAGMENT); reason = 'Operation nur im Fragmentprogramm'
        case (IN_PIXEL); reason = 'Operation nur im Fragmentprogramm oder Lichtprogramm'
        case (IN_LIGHT); reason = 'Operation nur im Lichtprogramm'
        case default; reason = 'Operation nur im Eckpunktprogramm'
        end select
    end function

    ! Arten der Ausgänge je Stufe.
    pure logical function kind_allowed(kind, stage) result(ok)
        integer, intent(in) :: kind, stage
        select case (stage)
        case (UV_STAGE_FRAGMENT)
            ok = kind == UV_OUT_UV .or. kind == UV_OUT_ALBEDO .or. kind == UV_OUT_EMISSION .or. kind == UV_OUT_FINAL &
                 .or. kind == UV_OUT_SURFACE .or. kind == UV_OUT_NORMAL .or. kind == UV_OUT_NORMAL_WORLD
        case (UV_STAGE_VERTEX); ok = kind == UV_OUT_VERTEX
        case default; ok = kind == UV_OUT_DIFFUSE
        end select
    end function

    ! Komponenten, die einen Ausgang dieser Art erreichen: uv xy, emission, diffuse, normal und normal-world xyz, albedo, final,
    ! vertex und surface alle vier.
    pure function output_reach(kind) result(reach)
        integer, intent(in) :: kind
        logical :: reach(4)
        reach = .true.
        if (kind == UV_OUT_UV) reach(3:4) = .false.
        if (kind == UV_OUT_EMISSION .or. kind == UV_OUT_DIFFUSE .or. kind == UV_OUT_NORMAL .or. &
            kind == UV_OUT_NORMAL_WORLD) reach(4) = .false.
    end function

    ! Festes Fehlerergebnis je Ausgang: albedo schwarz und deckend (0, 0, 0, 1), alle übrigen null
    ! (uv (0, 0), emission und diffuse kein Licht, final trägt nichts bei, vertex eine feste Null; surface mit der Maske
    ! 0 ersetzt nichts, normal und normal-world (0, 0, 0) lassen die Normale der Engine stehen).
    pure function uv_output_failure(kind) result(value)
        integer, intent(in) :: kind
        real(real64) :: value(4)
        value = 0
        if (kind == UV_OUT_ALBEDO) value(4) = 1
    end function

    ! Die Ausgänge als ein Wort, je Ausgang 8 Bit (Art · 8 + Register, erster Ausgang im niedrigsten Byte): so nimmt
    ! material_program der Skript-API sie entgegen, und so trägt der Kopf eines Materialprogramms im GPU-Vorrat sie
    ! (ein UV-Programm behält dort sein Ergebnisregister, das Wort ist dann kleiner als 8).
    pure integer function uv_output_word(program) result(word)
        type(uv_program), intent(in) :: program
        integer :: k
        word = 0
        do k = program%outputs, 1, -1
            word = word * 256 + program%output_kind(k) * 8 + program%output_register(k)
        end do
    end function

    ! Platz (0..2) und Schicht (0..7) aus der Angabe von `sample` (Platz + 4 · Schicht).
    elemental integer function uv_sample_slot(p) result(slot)
        integer, intent(in) :: p
        slot = modulo(p, 4)
    end function uv_sample_slot

    elemental integer function uv_sample_layer(p) result(layer)
        integer, intent(in) :: p
        layer = p / 4
    end function uv_sample_layer

    pure logical function parameter_ok(op, p, constants) result(ok)
        integer, intent(in) :: op, p, constants
        integer :: k, at, points, blend, kind, octaves, mode
        logical :: hsv, three, warp
        select case (op)
        case (UV_OP_UV); ok = p >= 0 .and. p < UV_LAYERS
        case (UV_OP_CONST); ok = p >= 0 .and. p < constants
        case (UV_OP_TIME); ok = p >= 0 .and. p < UV_CLOCKS
        case (UV_OP_VERTEX); ok = p >= 0 .and. p < UV_VERTEX_RESULTS
        case (UV_OP_SAMPLE)
            ok = p >= 0 .and. modulo(p, 4) < UV_SAMPLE_MAPS .and. p / 4 < UV_SAMPLE_LAYERS
            if (ok .and. p / 4 > 0) ok = modulo(p, 4) > 0
        case (UV_OP_CUBE, UV_OP_CUBE_BIAS); ok = p == UV_CUBE_MAP .or. p == UV_CUBE_MAP2
        case (UV_OP_MAP); ok = p >= 0 .and. p < UV_PART_MAPS
        case (UV_OP_PARAM); ok = p >= 0 .and. p < UV_PARAMS
        case (UV_OP_DYN); ok = p >= 0 .and. p < UV_DYNAMICS
        case (UV_OP_ATTRIBUTE); ok = p >= 0 .and. p < UV_ATTRIBUTES
        case (UV_OP_SKIN_DIRECTION); ok = p >= 0 .and. p < 2
        case (UV_OP_RAMP)
            ! Felder und Platz der Vierer prüft derive_ramps schon vor dem Durchgang; hier nur die Form.
            call uv_ramp_fields(p, at, points, blend, hsv, ok)
            if (ok) ok = at + uv_ramp_vectors(points, hsv) <= constants
        case (UV_OP_NOISE)
            ! Felder und Werte prüft derive_noise vor dem Durchgang; hier nur die Form.
            call uv_noise_fields(p, at, kind, three, octaves, mode, warp, ok)
            if (ok) ok = at + UV_NOISE_VECTORS <= constants
        case (UV_OP_PATTERN)
            ! Felder und Werte prüft derive_pattern vor dem Durchgang; hier nur die Form.
            call uv_pattern_fields(p, at, kind, ok)
            if (ok) ok = at + UV_PATTERN_VECTORS <= constants
        case (UV_OP_SWIZZLE, UV_OP_COMBINE)
            ok = p >= 0 .and. p < 8**4
            if (.not. ok) return
            do k = 1, 4
                if (op == UV_OP_SWIZZLE) then
                    if (modulo(p / 8**(k - 1), 8) > 5) ok = .false.
                else
                    if (modulo(p / 8**(k - 1), 8) > 3) ok = .false.
                end if
            end do
        case default; ok = p == 0
        end select
    end function

    ! Double-Orakel: dieselbe Folge wie evaluate_uv32, jede Operation in doppelter Genauigkeit. Fehler je Komponente
    ! (Teilen durch null, Normieren der Nullrichtung) reisen mit; erreicht einer das Ergebnis (im Fragment xy, im
    ! Eckpunkt alle vier Komponenten) oder ist es nicht endlich, liefert das Programm das feste Fehlerergebnis (0, 0)
    ! beziehungsweise (0, 0, 0, 0) mit status UV_FAILED. whole: der ganze Vierer des Ergebnisregisters (bei Fehler das
    ! Fehlerergebnis des ersten Ausgangs). `sample` liest den Abtastdienst sampler, sonst die Karte texels (nur
    ! sample 0), sonst den festen Wert inputs%sampled; an einer nicht endlichen Koordinate liefert es (0, 0, 0, 0) mit
    ! Fehlerbits in allen Komponenten. Bei einem Materialprogramm gilt das für seinen ersten Ausgang.
    subroutine evaluate_uv64(program, inputs, uv, status, sampler, whole, texels, cube)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(real64), intent(out) :: uv(2)
        integer, intent(out) :: status
        procedure(uv_sampler), optional :: sampler
        real(real64), intent(out), optional :: whole(4)
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        real(real64) :: values(4, MAX_UV_OUTPUTS)
        integer :: states(MAX_UV_OUTPUTS)
        call run64(program, inputs, values, states, sampler, texels, cube)
        status = states(1)
        uv = 0
        if (status == UV_OK) uv = values(1:2, 1)
        if (present(whole)) whole = values(:, 1)
    end subroutine evaluate_uv64

    ! Float32 Schritt für Schritt wie im Shader mit `precise`: jede Operation einzeln gerundet, keine
    ! zusammengezogenen Multiplikationen und Additionen (volatile hält auch -march=native davon ab), Skalarprodukte
    ! und Längenquadrate links nach rechts ((x·a + y·b) + z·c). sin/cos und to_linear runden das doppelt genaue
    ! Ergebnis. Fehler, whole und die Quellen von `sample` wie evaluate_uv64; die Karte tastet in Float32 ab.
    subroutine evaluate_uv32(program, inputs, uv, status, sampler, whole, texels, cube)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(c_float), intent(out) :: uv(2)
        integer, intent(out) :: status
        procedure(uv_sampler), optional :: sampler
        real(c_float), intent(out), optional :: whole(4)
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        real(c_float) :: values(4, MAX_UV_OUTPUTS)
        integer :: states(MAX_UV_OUTPUTS)
        call run32(program, inputs, values, states, sampler, texels, cube)
        status = states(1)
        uv = 0
        if (status == UV_OK) uv = values(1:2, 1)
        if (present(whole)) whole = values(:, 1)
    end subroutine evaluate_uv32

    ! Alle Ausgänge eines Programms. values(:, k) ist der Vierer des Registers von Ausgang k oder dessen festes
    ! Fehlerergebnis (uv_output_failure), wenn eine Komponente, die ihn erreicht, ein Fehlerbit trägt oder nicht endlich
    ! ist; status(k) UV_OK oder UV_FAILED (auch hinter dem letzten Ausgang und für ein leeres Programm). cube liest den
    ! Würfeldienst, sonst den Würfel als Daten cubes (uv_program_maps, sample_cube64/32), sonst inputs%cubed;
    ! sample 1 und 2 den Abtastdienst, sonst inputs%sampled_maps. Mit table (nur Float32) liest jedes sample
    ! die gebundene Quelle der Tabelle; eine fehlende Bindung setzt das Fehlerbit, und jedes nicht endliche
    ! Zwischenergebnis gilt als Fehler (NaN ginge sonst still durch min, max und select).
    subroutine evaluate_program64(program, inputs, values, status, sampler, texels, cube, cubes)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(real64), intent(out) :: values(4, MAX_UV_OUTPUTS)
        integer, intent(out) :: status(MAX_UV_OUTPUTS)
        procedure(uv_sampler), optional :: sampler
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        type(uv_cube_texels), intent(in), optional :: cubes(:)
        call run64(program, inputs, values, status, sampler, texels, cube, cubes)
    end subroutine evaluate_program64
    subroutine evaluate_program32(program, inputs, values, status, sampler, texels, cube, cubes, table)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(c_float), intent(out) :: values(4, MAX_UV_OUTPUTS)
        integer, intent(out) :: status(MAX_UV_OUTPUTS)
        procedure(uv_sampler), optional :: sampler
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        type(uv_cube_texels), intent(in), optional :: cubes(:)
        type(uv_sample_table), intent(in), optional :: table
        call run32(program, inputs, values, status, sampler, texels, cube, cubes, table)
    end subroutine evaluate_program32

    ! Ohne Dienst und ohne Würfeldaten liest cube den festen Vierer des Platzes (3: cubed, 4: cubed2).
    pure function cube_fallback(inputs,slot) result(rgba)
        type(uv_inputs), intent(in) :: inputs
        integer, intent(in) :: slot
        real(real64) :: rgba(4)
        if (slot == UV_CUBE_MAP2) then
            rgba = inputs%cubed2
        else
            rgba = inputs%cubed
        end if
    end function

    subroutine run64(program, inputs, values, status, sampler, texels, cube, cubes)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(real64), intent(out) :: values(4, MAX_UV_OUTPUTS)
        integer, intent(out) :: status(MAX_UV_OUTPUTS)
        procedure(uv_sampler), optional :: sampler
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        type(uv_cube_texels), intent(in), optional :: cubes(:)
        real(real64) :: r(4,0:UV_REGISTERS-1), t(4), a(4), b(4), c(4), length
        real(c_float) :: noise_at(3)
        logical :: bad(4,0:UV_REGISTERS-1), tb(4), reach(4)
        integer :: i, k, op, d, p, sel, src(4), reg
        values = 0; status = UV_FAILED
        if (.not. program%valid()) return
        r = 0; bad = .false.
        do i = 1, size(program%code, 2)
            op = int(program%code(1, i)); d = int(program%code(2, i)); p = int(program%code(4, i))
            src = 0
            do k = 1, ARITY(op)
                src(k) = field(program%code(3, i), k)
            end do
            a = r(:, src(1)); b = r(:, src(2)); c = r(:, src(3))
            t = 0; tb = .false.
            select case (op)
            case (UV_OP_UV); t(1:2) = inputs%uv(:, p)
            case (UV_OP_CONST); t = real(program%constants(:, p + 1), real64)
            case (UV_OP_COLOR); t = inputs%color
            case (UV_OP_NORMAL); t(1:3) = inputs%normal
            case (UV_OP_TIME); t = inputs%clocks(p)
            case (UV_OP_VERTEX); t = inputs%vertex(:, p)
            case (UV_OP_ADD); t = a + b; tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_SUB); t = a - b; tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_MUL); t = a * b; tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_DIV)
                tb = bad(:, src(1)) .or. bad(:, src(2))
                do k = 1, 4
                    if (b(k) == 0) then
                        tb(k) = .true.
                    else
                        t(k) = a(k) / b(k)
                    end if
                end do
            case (UV_OP_FRAC); t = a - uv_floor64(a); tb = bad(:, src(1))
            case (UV_OP_FLOOR); t = uv_floor64(a); tb = bad(:, src(1))
            case (UV_OP_ABS); t = abs(a); tb = bad(:, src(1))
            case (UV_OP_SIN); t = sin(a); tb = bad(:, src(1))
            case (UV_OP_COS); t = cos(a); tb = bad(:, src(1))
            case (UV_OP_SWIZZLE)
                do k = 1, 4
                    sel = field(program%code(4, i), k)
                    if (sel <= 3) then
                        t(k) = a(sel + 1); tb(k) = bad(sel + 1, src(1))
                    else
                        t(k) = real(sel - 4, real64)
                    end if
                end do
            case (UV_OP_COMBINE)
                do k = 1, 4
                    sel = field(program%code(4, i), k)
                    t(k) = r(sel + 1, src(k)); tb(k) = bad(sel + 1, src(k))
                end do
            case (UV_OP_SAMPLE)
                tb = any(bad(1:2, src(1)))
                if (.not. all(ieee_is_finite(a(1:2)))) then
                    tb = .true.
                else if (present(sampler)) then
                    t = sampler(p, a(1:2))
                else if (p > 0) then
                    t = inputs%sampled_maps(:, uv_sample_slot(p))
                else if (present(texels)) then
                    t = sample_map64(texels, a(1:2))
                else
                    t = inputs%sampled
                end if
            case (UV_OP_VIEW); t(1:3) = inputs%view
            case (UV_OP_BASIS)
                do k = 1, 3
                    t(k) = a(1) * inputs%basis(1, k) + a(2) * inputs%basis(2, k) + a(3) * inputs%basis(3, k)
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_FROM_BASIS)
                ! Gegenrichtung zu basis, r = a.x·T + a.y·B + a.z·N (Spalten 1..3), w = 0, ohne Normieren.
                do k = 1, 3
                    t(k) = a(1) * inputs%basis(k, 1) + a(2) * inputs%basis(k, 2) + a(3) * inputs%basis(k, 3)
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_NORMALIZE)
                length = sqrt(a(1) * a(1) + a(2) * a(2) + a(3) * a(3))
                tb(1:3) = any(bad(1:3, src(1)))
                if (length == 0) then
                    tb(1:3) = .true.
                else
                    t(1:3) = a(1:3) / length
                end if
            case (UV_OP_DOT3)
                t = (a(1) * b(1) + a(2) * b(2)) + a(3) * b(3)
                tb = any(bad(1:3, src(1))) .or. any(bad(1:3, src(2)))
            case (UV_OP_CROSS)
                do k = 1, 3
                    t(k) = a(modulo(k, 3) + 1) * b(modulo(k + 1, 3) + 1) - a(modulo(k + 1, 3) + 1) * b(modulo(k, 3) + 1)
                    tb(k) = bad(modulo(k, 3) + 1, src(1)) .or. bad(modulo(k + 1, 3) + 1, src(1)) .or. &
                            bad(modulo(k, 3) + 1, src(2)) .or. bad(modulo(k + 1, 3) + 1, src(2))
                end do
            case (UV_OP_DOT4)
                t = ((a(1) * b(1) + a(2) * b(2)) + a(3) * b(3)) + a(4) * b(4)
                tb = any(bad(:, src(1))) .or. any(bad(:, src(2)))
            case (UV_OP_MIN); t = min64(a, b); tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_MAX); t = max64(a, b); tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_SATURATE); t = min64(max64(a, 0.0_real64), 1.0_real64); tb = bad(:, src(1))
            case (UV_OP_TO_LINEAR); t(1:3) = uv_to_linear64(a(1:3)); t(4) = a(4); tb = bad(:, src(1))
            case (UV_OP_CUBE, UV_OP_CUBE_BIAS)
                tb = any(bad(1:3, src(1)))
                if (op == UV_OP_CUBE_BIAS) tb = tb .or. bad(1, src(2))
                if (.not. all(ieee_is_finite(a(1:3)))) then
                    tb = .true.
                else if (op == UV_OP_CUBE_BIAS) then
                    if (.not. ieee_is_finite(b(1))) tb = .true.
                end if
                if (all(tb)) then
                    ! Nichts mehr zu tun: die Abtastung wird verworfen.
                else if (a(1) * a(1) + a(2) * a(2) + a(3) * a(3) == 0) then
                    tb = .true.
                else if (present(cube)) then
                    t = cube(p, a(1:3))
                else if (present(cubes)) then
                    if (p - UV_CUBE_MAP + 1 <= size(cubes)) then
                        t = sample_cube64(cubes(p - UV_CUBE_MAP + 1), a(1:3))
                    else
                        t = cube_fallback(inputs, p)
                    end if
                else
                    t = cube_fallback(inputs, p)
                end if
            case (UV_OP_MAP); t = inputs%maps(:, p)
            case (UV_OP_PARAM); t = inputs%params(:, p)
            case (UV_OP_DYN); t = inputs%dynamic(:, p)
            case (UV_OP_BASE_COLOR); t = inputs%base_color
            case (UV_OP_SHADING_NORMAL); t(1:3) = inputs%shading_normal
            case (UV_OP_LIGHT); t(1:3) = inputs%light
            case (UV_OP_ATTRIBUTE); t = inputs%attributes(:, p)
            ! Das Orakel erhält die Richtung nach Haut, wie es auch vertex-Ergebnisse als Eingaben erhält.
            case (UV_OP_SKIN_DIRECTION); t(1:3) = inputs%attributes(1:3, p); t(4) = 0
            case (UV_OP_MODEL)
                do k = 1, 3
                    t(k) = (inputs%model(k, 1) * a(1) + inputs%model(k, 2) * a(2)) + inputs%model(k, 3) * a(3)
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_SELECT)
                do k = 1, 4
                    if (chooses_second(a(k))) then
                        t(k) = b(k); tb(k) = bad(k, src(1)) .or. bad(k, src(2))
                    else
                        t(k) = c(k); tb(k) = bad(k, src(1)) .or. bad(k, src(3))
                    end if
                end do
            case (UV_OP_BYTE_QUANTIZE)
                ! Je xyz x·s, dann +b (beide in Float32), Bits, niedrigstes Byte / 255; w ist 0. Fehlerbits der drei
                ! Quellen und nicht endliche Zwischenwerte reisen mit.
                do k = 1, 3
                    t(k) = byte_quantize64(a(k), b(k), c(k), tb(k))
                    tb(k) = tb(k) .or. bad(k, src(1)) .or. bad(k, src(2)) .or. bad(k, src(3))
                end do
            case (UV_OP_SCENE_DEPTH)
                ! Die Tiefe an der Koordinate a.xy; das Orakel kennt keine Tiefenkarte und liest den festen Wert
                ! inputs%scene_depth (wie inputs%sampled bei `sample`). An einer nicht endlichen Koordinate scheitert die
                ! Abtastung wie `sample` in allen vier Komponenten; sonst w = 0.
                tb = any(bad(1:2, src(1)))
                if (.not. all(ieee_is_finite(a(1:2)))) then
                    tb = .true.
                else
                    t(1) = inputs%scene_depth
                end if
            case (UV_OP_CLIP)
                ! Homogene Bildschirmlage des Bildpunkts; ohne Fehlerbits.
                t = inputs%clip
            case (UV_OP_PROJECTION)
                ! Nah- und Ferngrenze sowie der Ausschnitt.
                t = inputs%projection
            case (UV_OP_OBJECT); t(1:3) = inputs%object
            case (UV_OP_WORLD); t(1:3) = inputs%world
            case (UV_OP_WORLD_NORMAL); t(1:3) = inputs%world_normal
            case (UV_OP_POW, UV_OP_SQRT, UV_OP_EXP, UV_OP_LOG, UV_OP_ATAN2)
                ! Je Komponente in Double, Fehler an den Eingangswerten (math64), dazu die Bits der Quellen.
                do k = 1, 4
                    call math64(op, a(k), b(k), t(k), tb(k))
                end do
                tb = tb .or. bad(:, src(1))
                if (ARITY(op) == 2) tb = tb .or. bad(:, src(2))
            case (UV_OP_VERTEX_COLOR); t = inputs%vertex_color
            case (UV_OP_SCREEN_UV); t(1:2) = inputs%screen_uv
            case (UV_OP_SCENE_DISTANCE); t(1) = inputs%scene_distance
            case (UV_OP_RAMP)
                ! Der Float32-Kern (wie byte-quantize); nicht endliches x (nach Float32) oder sein Bit scheitern
                ! in allen vier. Ab 2^128 − 2^103 (Mitte zwischen huge und 2^128; die Mitte rundet zur geraden Mantisse,
                ! also nach ∞) rundet x nach Float32 zu ∞: genau dann scheitert auch run32, Double = Float32.
                tb = bad(1, src(1))
                if (.not. tb(1)) tb = .not. ieee_is_finite(a(1)) .or. abs(a(1)) >= 2.0_real64**128 - 2.0_real64**103
                if (.not. tb(1)) t = real(uv_ramp32(program%constants, p, real(a(1), c_float)), real64)
            case (UV_OP_NOISE)
                ! Der Float32-Kern wie bei ramp; eine nicht endliche gelesene Komponente (nach Float32) oder ihr
                ! Bit scheitern in allen vier.
                k = uv_noise_reads(p)
                tb = any(bad(1:k, src(1)))
                if (.not. tb(1)) tb = .not. all(ieee_is_finite(a(1:k))) .or. &
                    any(abs(a(1:k)) >= 2.0_real64**128 - 2.0_real64**103)
                ! In 2D wird z nicht gelesen (und nicht nach Float32 gewandelt, es darf groß sein).
                if (.not. tb(1)) then
                    noise_at = 0
                    noise_at(1:k) = real(a(1:k), c_float)
                    t = real(uv_noise32(program%constants, p, noise_at, real(inputs%footprint, c_float)), real64)
                end if
            case (UV_OP_PATTERN)
                ! Der Float32-Kern wie bei noise; gelesen werden xy.
                tb = any(bad(1:2, src(1)))
                if (.not. tb(1)) tb = .not. all(ieee_is_finite(a(1:2))) .or. &
                    any(abs(a(1:2)) >= 2.0_real64**128 - 2.0_real64**103)
                if (.not. tb(1)) t = real(uv_pattern32(program%constants, p, real(a(1:2), c_float), &
                    real(inputs%footprint, c_float)), real64)
            case (UV_OP_UV_FRAME)
                ! Ohne Nachbarn kein Rahmen: die normierte Normale (dritte Quelle), w = 0, über den größten
                ! Betrag normiert wie im Shader. Ein Bit oder ein nicht endlicher Wert in a.xyz, b.xy, c.xyz oder eine
                ! Nullnormale scheitern in allen vier.
                tb = any(bad(1:3, src(1))) .or. any(bad(1:2, src(2))) .or. any(bad(1:3, src(3))) .or. &
                     .not. (all(ieee_is_finite(a(1:3))) .and. all(ieee_is_finite(b(1:2))) .and. &
                            all(ieee_is_finite(c(1:3))))
                if (.not. tb(1)) then
                    length = maxval(abs(c(1:3)))
                    if (length == 0) then
                        tb = .true.
                    else
                        t(1:3) = c(1:3) / length
                        t(1:3) = t(1:3) / sqrt(t(1) * t(1) + t(2) * t(2) + t(3) * t(3))
                    end if
                end if
            end select
            r(:, d) = t; bad(:, d) = tb
        end do
        do k = 1, program%outputs
            reg = program%output_register(k)
            reach = output_reach(program%output_kind(k))
            if (any(bad(:, reg) .and. reach) .or. .not. all(ieee_is_finite(r(:, reg)) .or. .not. reach)) then
                values(:, k) = uv_output_failure(program%output_kind(k))
            else
                values(:, k) = r(:, reg); status(k) = UV_OK
            end if
        end do
    end subroutine run64

    subroutine run32(program, inputs, values, status, sampler, texels, cube, cubes, table)
        type(uv_program), intent(in) :: program
        type(uv_inputs), intent(in) :: inputs
        real(c_float), intent(out) :: values(4, MAX_UV_OUTPUTS)
        integer, intent(out) :: status(MAX_UV_OUTPUTS)
        procedure(uv_sampler), optional :: sampler
        type(uv_sample_map), intent(in), optional :: texels
        procedure(uv_cube_sampler), optional :: cube
        type(uv_cube_texels), intent(in), optional :: cubes(:)
        type(uv_sample_table), intent(in), optional :: table
        real(c_float), volatile :: r(4,0:UV_REGISTERS-1), t(4), s, q
        real(c_float) :: a(4), b(4), c(4), m(3,3), mm(3,3), e(4)
        real(real64) :: picked(4)
        logical :: bad(4,0:UV_REGISTERS-1), tb(4), reach(4), bound, strict
        integer :: i, k, op, d, p, sel, src(4), reg
        values = 0; status = UV_FAILED
        if (.not. program%valid()) return
        r = 0; bad = .false.
        strict = present(table)
        m = real(inputs%basis, c_float)
        mm = real(inputs%model, c_float)
        do i = 1, size(program%code, 2)
            op = int(program%code(1, i)); d = int(program%code(2, i)); p = int(program%code(4, i))
            src = 0
            do k = 1, ARITY(op)
                src(k) = field(program%code(3, i), k)
            end do
            a = r(:, src(1)); b = r(:, src(2)); c = r(:, src(3))
            t = 0; tb = .false.
            select case (op)
            case (UV_OP_UV); t(1:2) = real(inputs%uv(:, p), c_float)
            case (UV_OP_CONST); t = program%constants(:, p + 1)
            case (UV_OP_COLOR); t = real(inputs%color, c_float)
            case (UV_OP_NORMAL); t(1:3) = real(inputs%normal, c_float)
            case (UV_OP_TIME); t = real(inputs%clocks(p), c_float)
            case (UV_OP_VERTEX); t = real(inputs%vertex(:, p), c_float)
            case (UV_OP_ADD)
                do k = 1, 4
                    t(k) = a(k) + b(k)
                end do
                tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_SUB)
                do k = 1, 4
                    t(k) = a(k) - b(k)
                end do
                tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_MUL)
                do k = 1, 4
                    t(k) = a(k) * b(k)
                end do
                tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_DIV)
                tb = bad(:, src(1)) .or. bad(:, src(2))
                do k = 1, 4
                    if (b(k) == 0) then
                        tb(k) = .true.
                    else
                        t(k) = a(k) / b(k)
                    end if
                end do
            case (UV_OP_FRAC)
                do k = 1, 4
                    s = uv_floor32(a(k))
                    t(k) = a(k) - s
                end do
                tb = bad(:, src(1))
            case (UV_OP_FLOOR); t = uv_floor32(a); tb = bad(:, src(1))
            case (UV_OP_ABS); t = abs(a); tb = bad(:, src(1))
            case (UV_OP_SIN); t = real(sin(real(a, real64)), c_float); tb = bad(:, src(1))
            case (UV_OP_COS); t = real(cos(real(a, real64)), c_float); tb = bad(:, src(1))
            case (UV_OP_SWIZZLE)
                do k = 1, 4
                    sel = field(program%code(4, i), k)
                    if (sel <= 3) then
                        t(k) = a(sel + 1); tb(k) = bad(sel + 1, src(1))
                    else
                        t(k) = real(sel - 4, c_float)
                    end if
                end do
            case (UV_OP_COMBINE)
                do k = 1, 4
                    sel = field(program%code(4, i), k)
                    t(k) = r(sel + 1, src(k)); tb(k) = bad(sel + 1, src(k))
                end do
            case (UV_OP_SAMPLE)
                tb = any(bad(1:2, src(1)))
                if (.not. all(ieee_is_finite(a(1:2)))) then
                    tb = .true.
                else if (strict) then
                    call sample_table32(table, p, real(a(1:2), real64), picked, bound)
                    if (bound) then
                        t = real(picked, c_float)
                    else
                        tb = .true.
                    end if
                else if (present(sampler)) then
                    t = real(sampler(p, real(a(1:2), real64)), c_float)
                else if (p > 0) then
                    t = real(inputs%sampled_maps(:, uv_sample_slot(p)), c_float)
                else if (present(texels)) then
                    t = real(sample_map32(texels, real(a(1:2), real64)), c_float)
                else
                    t = real(inputs%sampled, c_float)
                end if
            case (UV_OP_VIEW); t(1:3) = real(inputs%view, c_float)
            case (UV_OP_BASIS)
                do k = 1, 3
                    s = a(1) * m(1, k)
                    q = a(2) * m(2, k)
                    s = s + q
                    q = a(3) * m(3, k)
                    t(k) = s + q
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_FROM_BASIS)
                ! Wie der Shader: je Komponente a.x·T + a.y·B + a.z·N, jeder Schritt einzeln gerundet, w = 0.
                do k = 1, 3
                    s = a(1) * m(k, 1)
                    q = a(2) * m(k, 2)
                    s = s + q
                    q = a(3) * m(k, 3)
                    t(k) = s + q
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_NORMALIZE)
                s = a(1) * a(1)
                q = a(2) * a(2)
                s = s + q
                q = a(3) * a(3)
                s = s + q
                tb(1:3) = any(bad(1:3, src(1)))
                if (s == 0) then
                    tb(1:3) = .true.
                else
                    q = sqrt(s)
                    do k = 1, 3
                        t(k) = a(k) / q
                    end do
                end if
            case (UV_OP_DOT3)
                t = dot3_32(a(1:3), b(1:3))
                tb = any(bad(1:3, src(1))) .or. any(bad(1:3, src(2)))
            case (UV_OP_CROSS)
                do k = 1, 3
                    t(k) = cross32(a(1:3), b(1:3), k)
                    tb(k) = bad(modulo(k, 3) + 1, src(1)) .or. bad(modulo(k + 1, 3) + 1, src(1)) .or. &
                            bad(modulo(k, 3) + 1, src(2)) .or. bad(modulo(k + 1, 3) + 1, src(2))
                end do
            case (UV_OP_DOT4)
                t = dot4_32(a, b)
                tb = any(bad(:, src(1))) .or. any(bad(:, src(2)))
            case (UV_OP_MIN); t = min32(a, b); tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_MAX); t = max32(a, b); tb = bad(:, src(1)) .or. bad(:, src(2))
            case (UV_OP_SATURATE); t = min32(max32(a, 0.0_c_float), 1.0_c_float); tb = bad(:, src(1))
            case (UV_OP_TO_LINEAR)
                t(1:3) = real(uv_to_linear64(real(a(1:3), real64)), c_float); t(4) = a(4); tb = bad(:, src(1))
            case (UV_OP_CUBE, UV_OP_CUBE_BIAS)
                tb = any(bad(1:3, src(1)))
                if (op == UV_OP_CUBE_BIAS) tb = tb .or. bad(1, src(2))
                s = dot3_32(a(1:3), a(1:3))
                if (.not. all(ieee_is_finite(a(1:3)))) then
                    tb = .true.
                else if (op == UV_OP_CUBE_BIAS) then
                    if (.not. ieee_is_finite(b(1))) tb = .true.
                end if
                if (all(tb)) then
                    ! verworfen
                else if (s == 0) then
                    tb = .true.
                else if (present(cube)) then
                    t = real(cube(p, real(a(1:3), real64)), c_float)
                else if (present(cubes)) then
                    if (p - UV_CUBE_MAP + 1 <= size(cubes)) then
                        t = real(sample_cube32(cubes(p - UV_CUBE_MAP + 1), real(a(1:3), real64)), c_float)
                    else
                        t = real(cube_fallback(inputs, p), c_float)
                    end if
                else
                    t = real(cube_fallback(inputs, p), c_float)
                end if
            case (UV_OP_MAP); t = real(inputs%maps(:, p), c_float)
            case (UV_OP_PARAM); t = real(inputs%params(:, p), c_float)
            case (UV_OP_DYN); t = real(inputs%dynamic(:, p), c_float)
            case (UV_OP_BASE_COLOR); t = real(inputs%base_color, c_float)
            case (UV_OP_SHADING_NORMAL); t(1:3) = real(inputs%shading_normal, c_float)
            case (UV_OP_LIGHT); t(1:3) = real(inputs%light, c_float)
            case (UV_OP_ATTRIBUTE); t = real(inputs%attributes(:, p), c_float)
            case (UV_OP_SKIN_DIRECTION); t(1:3) = real(inputs%attributes(1:3, p), c_float); t(4) = 0
            case (UV_OP_MODEL)
                do k = 1, 3
                    s = mm(k, 1) * a(1)
                    q = mm(k, 2) * a(2)
                    s = s + q
                    q = mm(k, 3) * a(3)
                    t(k) = s + q
                end do
                tb(1:3) = any(bad(1:3, src(1)))
            case (UV_OP_SELECT)
                do k = 1, 4
                    if (chooses_second(real(a(k), real64))) then
                        t(k) = b(k); tb(k) = bad(k, src(1)) .or. bad(k, src(2))
                    else
                        t(k) = c(k); tb(k) = bad(k, src(1)) .or. bad(k, src(3))
                    end if
                end do
            case (UV_OP_BYTE_QUANTIZE)
                do k = 1, 3
                    t(k) = byte_quantize32(a(k), b(k), c(k), tb(k))
                    tb(k) = tb(k) .or. bad(k, src(1)) .or. bad(k, src(2)) .or. bad(k, src(3))
                end do
                t(4) = 0
            case (UV_OP_SCENE_DEPTH)
                ! Wie run64: fester Tiefenwert des Orakels an a.xy, w = 0; nicht endliche Koordinate scheitert.
                tb = any(bad(1:2, src(1)))
                if (.not. all(ieee_is_finite(a(1:2)))) then
                    tb = .true.
                else
                    t(1) = real(inputs%scene_depth, c_float)
                end if
            case (UV_OP_CLIP); t = real(inputs%clip, c_float)
            case (UV_OP_PROJECTION); t = real(inputs%projection, c_float)
            case (UV_OP_OBJECT); t(1:3) = real(inputs%object, c_float)
            case (UV_OP_WORLD); t(1:3) = real(inputs%world, c_float)
            case (UV_OP_WORLD_NORMAL); t(1:3) = real(inputs%world_normal, c_float)
            case (UV_OP_POW, UV_OP_SQRT, UV_OP_EXP, UV_OP_LOG, UV_OP_ATAN2)
                ! Das einmal gerundete Double der Float32-Eingaben (wie sin/cos), Eingaben und Ergebnis mit Flush
                ! to zero; Fehler an den Float32-Eingaben.
                do k = 1, 4
                    t(k) = math32(op, a(k), b(k), tb(k))
                end do
                tb = tb .or. bad(:, src(1))
                if (ARITY(op) == 2) tb = tb .or. bad(:, src(2))
            case (UV_OP_VERTEX_COLOR); t = real(inputs%vertex_color, c_float)
            case (UV_OP_SCREEN_UV); t(1:2) = real(inputs%screen_uv, c_float)
            case (UV_OP_SCENE_DISTANCE); t(1) = real(inputs%scene_distance, c_float)
            case (UV_OP_RAMP)
                tb = bad(1, src(1)) .or. .not. ieee_is_finite(a(1))
                if (.not. tb(1)) t = uv_ramp32(program%constants, p, a(1))
            case (UV_OP_NOISE)
                k = uv_noise_reads(p)
                tb = any(bad(1:k, src(1))) .or. .not. all(ieee_is_finite(a(1:k)))
                if (.not. tb(1)) t = uv_noise32(program%constants, p, a(1:3), real(inputs%footprint, c_float))
            case (UV_OP_PATTERN)
                tb = any(bad(1:2, src(1))) .or. .not. all(ieee_is_finite(a(1:2)))
                if (.not. tb(1)) t = uv_pattern32(program%constants, p, a(1:2), real(inputs%footprint, c_float))
            case (UV_OP_UV_FRAME)
                ! Wie im Double-Orakel die normierte Normale; erst durch den größten Betrag geteilt, dann die
                ! Summe der Quadrate in Float32 der Reihe nach wie im Shader.
                tb = any(bad(1:3, src(1))) .or. any(bad(1:2, src(2))) .or. any(bad(1:3, src(3))) .or. &
                     .not. (all(ieee_is_finite(a(1:3))) .and. all(ieee_is_finite(b(1:2))) .and. &
                            all(ieee_is_finite(c(1:3))))
                if (.not. tb(1)) then
                    q = max(max(abs(c(1)), abs(c(2))), abs(c(3)))
                    if (q == 0) then
                        tb = .true.
                    else
                        do k = 1, 3
                            t(k) = c(k) / q
                        end do
                        s = t(1) * t(1)
                        q = t(2) * t(2)
                        s = s + q
                        q = t(3) * t(3)
                        s = s + q
                        q = sqrt(s)
                        do k = 1, 3
                            t(k) = t(k) / q
                        end do
                    end if
                end if
            end select
            if (strict) then
                do k = 1, 4
                    if (.not. ieee_is_finite(t(k))) tb(k) = .true.
                end do
            end if
            r(:, d) = t; bad(:, d) = tb
        end do
        do k = 1, program%outputs
            reg = program%output_register(k)
            reach = output_reach(program%output_kind(k))
            e = r(:, reg)
            if (any(bad(:, reg) .and. reach) .or. .not. all(ieee_is_finite(e) .or. .not. reach)) then
                values(:, k) = real(uv_output_failure(program%output_kind(k)), c_float)
            else
                values(:, k) = e; status(k) = UV_OK
            end if
        end do
    end subroutine run32

    ! Uhr clock auf Wert und Rate setzen; nicht endliche oder für Float32 zu große Werte ändern nichts.
    logical function clock_set(self, clock, value, rate) result(ok)
        class(uv_clock_set), intent(inout) :: self
        integer, intent(in) :: clock
        real(real64), intent(in) :: value, rate
        real(real64), parameter :: LARGEST = real(huge(1.0_c_float), real64)
        ok = .false.
        if (clock < 0 .or. clock >= UV_CLOCKS) return
        if (.not. (ieee_is_finite(value) .and. ieee_is_finite(rate))) return
        if (abs(value) > LARGEST .or. abs(rate) > LARGEST) return
        self%value(clock) = value; self%rate(clock) = rate
        ok = .true.
    end function
    ! Mit der Bildzeit, ohne Kürzen auf eine Periode; der Aufrufer ruft es nur außerhalb der Pause.
    subroutine clock_advance(self, dt)
        class(uv_clock_set), intent(inout) :: self
        real(real64), intent(in) :: dt
        integer :: i
        do i = 0, UV_CLOCKS - 1
            if (self%rate(i) /= 0) self%value(i) = self%value(i) + self%rate(i) * dt
        end do
    end subroutine
    subroutine clock_reset(self)
        class(uv_clock_set), intent(inout) :: self
        self%value = 0; self%rate = 0
    end subroutine

    pure integer function resolve(self, id) result(slot)
        class(uv_program_pool), intent(in) :: self
        integer, intent(in) :: id
        slot = 0
        if (id <= 0) return
        slot = modulo(id - 1, MAX_UV_PROGRAMS) + 1
        if (.not. self%slots(slot)%program%valid()) then
            slot = 0
            return
        end if
        if ((id - 1) / MAX_UV_PROGRAMS /= self%slots(slot)%generation) slot = 0
    end function
    ! Zahl der Anweisungen des Programms auf Platz slot (1..256; 0 ohne Programm), für die Länge der Ströme der
    ! Spezialisierung, die der Ladeweg je Teil mit Lichtprogramm prüft.
    pure integer function slot_instructions(self, slot) result(n)
        class(uv_program_pool), intent(in) :: self
        integer, intent(in) :: slot
        n = 0
        if (slot < 1 .or. slot > MAX_UV_PROGRAMS) return
        n = self%slots(slot)%program%instruction_count()
    end function
    pure integer function pool_count(self) result(n)
        class(uv_program_pool), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_PROGRAMS
            if (self%slots(i)%program%valid()) n = n + 1
        end do
    end function
    pure integer function pool_instructions(self) result(n)
        class(uv_program_pool), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_PROGRAMS
            n = n + self%slots(i)%program%instruction_count()
        end do
    end function
    pure integer function pool_constants(self) result(n)
        class(uv_program_pool), intent(in) :: self
        integer :: i
        n = 0
        do i = 1, MAX_UV_PROGRAMS
            n = n + self%slots(i)%program%constant_count()
        end do
    end function
    ! Übernimmt ein geprüftes Programm; Kennung = Generation × 256 + Platz, -1 bei vollem Vorrat.
    integer function publish(self, program, error) result(id)
        class(uv_program_pool), intent(inout) :: self
        type(uv_program), intent(in) :: program
        character(len=:), allocatable, intent(out) :: error
        integer :: i, s
        id = -1; s = 0
        error = 'UV-Programm: ungültiges Programm.'
        if (.not. program%valid()) return
        do i = 1, MAX_UV_PROGRAMS
            if (self%slots(i)%program%valid()) cycle
            if (self%slots(i)%generation > (huge(id) - MAX_UV_PROGRAMS) / MAX_UV_PROGRAMS - 1) cycle
            s = i
            exit
        end do
        error = 'UV-Programm: Vorrat von 256 Programmen erschöpft.'
        if (s == 0) return
        error = 'UV-Programm: Vorrat von 8192 Anweisungen erschöpft.'
        if (self%instructions() + program%instruction_count() > MAX_UV_POOL_INSTRUCTIONS) return
        error = 'UV-Programm: Vorrat von 4096 Konstantenvierern erschöpft.'
        if (self%constant_vectors() + program%constant_count() > MAX_UV_POOL_CONSTANTS) return
        self%slots(s)%program = program
        self%changes = self%changes + 1
        self%slots(s)%owner = .true.
        self%slots(s)%holders = 0
        id = self%slots(s)%generation * MAX_UV_PROGRAMS + s
        error = ''
    end function
    logical function retain(self, id) result(ok)
        class(uv_program_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s = self%resolve(id); ok = .false.
        if (s == 0) return
        if (self%slots(s)%holders == huge(0)) return
        self%slots(s)%holders = self%slots(s)%holders + 1
        ok = .true.
    end function
    subroutine collect(self, s)
        class(uv_program_pool), intent(inout) :: self
        integer, intent(in) :: s
        if (self%slots(s)%owner .or. self%slots(s)%holders > 0) return
        self%slots(s)%program = uv_program()
        self%slots(s)%generation = self%slots(s)%generation + 1
        self%changes = self%changes + 1
    end subroutine
    subroutine drop(self, id)
        class(uv_program_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s = self%resolve(id)
        if (s == 0) return
        self%slots(s)%holders = max(0, self%slots(s)%holders - 1)
        call collect(self, s)
    end subroutine
    ! Löst nur den Besitz des Skripts; Regeln, die das Programm nennen, halten es bis zu ihrer Rücknahme.
    subroutine remove(self, id)
        class(uv_program_pool), intent(inout) :: self
        integer, intent(in) :: id
        integer :: s
        s = self%resolve(id)
        if (s == 0) return
        self%slots(s)%owner = .false.
        call collect(self, s)
    end subroutine
    subroutine fetch(self, id, program, found)
        class(uv_program_pool), intent(in) :: self
        integer, intent(in) :: id
        type(uv_program), intent(out) :: program
        logical, intent(out) :: found
        integer :: s
        s = self%resolve(id)
        found = s > 0
        if (found) program = self%slots(s)%program
    end subroutine
    ! Nur Abbau des Caches, nie Weltleeren; die Generationen laufen weiter.
    subroutine pool_destroy(self)
        class(uv_program_pool), intent(inout) :: self
        integer :: i
        do i = 1, MAX_UV_PROGRAMS
            if (.not. self%slots(i)%program%valid()) cycle
            self%slots(i)%owner = .false.
            self%slots(i)%holders = 0
            call collect(self, i)
        end do
    end subroutine

    pure integer function pool_version(self) result(n)
        class(uv_program_pool), intent(in) :: self
        n = self%changes
    end function

    ! Der Vorrat als Vierer für den Speicher-Buffer UvPrograms (shaders/uv_program.glsl): zuerst je Platz 1..256 ein
    ! Kopf (Index der ersten Anweisung, Zahl der Anweisungen, Index des ersten Konstantenvierers, Ergebnisregister;
    ! bei einem Materialprogramm statt dessen das Ausgangswort, uv_output_word, immer mindestens 8; leere
    ! Plätze null), dann alle Anweisungen, dann alle Konstanten als Float32-Bits, unverändert. Indizes zählen Vierer ab
    ! 0 vom Anfang des Buffers.
    subroutine gpu_words(self, words)
        class(uv_program_pool), intent(in) :: self
        integer(c_int32_t), allocatable, intent(out) :: words(:,:)
        integer :: s, code_at, constant_at, n, m
        allocate (words(4, MAX_UV_PROGRAMS + self%instructions() + self%constant_vectors()))
        words = 0
        code_at = MAX_UV_PROGRAMS
        constant_at = MAX_UV_PROGRAMS + self%instructions()
        do s = 1, MAX_UV_PROGRAMS
            associate (program => self%slots(s)%program)
                if (.not. program%valid()) cycle
                n = program%instruction_count(); m = program%constant_count()
                if (program%material) then
                    words(:, s) = int([code_at, n, constant_at, uv_output_word(program)], c_int32_t)
                else
                    words(:, s) = int([code_at, n, constant_at, program%result], c_int32_t)
                end if
                words(:, code_at + 1:code_at + n) = program%code
                if (m > 0) words(:, constant_at + 1:constant_at + m) = &
                    reshape(transfer(program%constants, 0_c_int32_t, 4 * m), [4, m])
                code_at = code_at + n; constant_at = constant_at + m
            end associate
        end do
    end subroutine gpu_words
end module uv_programs
