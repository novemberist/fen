! Feste Körper für Spielfiguren und Hindernisse: Kugeln, achsenparallele Quader und aufrechte Kapseln, die sich nicht
! durchdringen, dazu unbewegliche Dreiecksnetze. Hier steht die Welt der Körper und ihr Schritt (bewegen, Paare
! suchen, Berührungen auflösen, Spielfiguren, Schlaf); die Geometrie einzelner Formen steht in body_shapes, die
! Listen gemeldeter Paare in pair_lists.
! Bewegliche Körper haben eine Geschwindigkeit, fallen unter der Schwerkraft und werden von anderen Körpern
! weggeschoben; unbewegliche stehen, wo ihre Entity steht (Boden, Wände, Plattformen).
! Ohne weiteres drehen sich Körper nicht: Ein Quader bleibt an den Achsen ausgerichtet, gleich wie die Entity
! gedreht ist; eine Kugel kann fürs Auge rollen (rolls), ohne dass es ihre Bewegung ändert.
! Quader, Kugeln und Kapseln mit Masse können stattdessen frei drehen (turns): Sie kippen, purzeln und rollen, Stöße
! und Reibung greifen am Ort der Berührung an. Ihre Lage steht als Quaternion in spin, die Drehgeschwindigkeit in
! angular; die Berührungen dazu liefert rigid_contacts, aufgelöst werden sie in apply_rigid (bodies_contacts).
! Die Strecke einer Kapsel liegt entlang der y-Achse ihrer Lage; Spielfiguren drehen nie frei und bleiben aufrecht.
! Die Arrays sind nach Plätzen der Entities geordnet (Platz ist Entity-Nummer plus 1); die Orte selbst gehören dem
! Entity-Speicher und werden dem Schritt übergeben.
module bodies
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: body_filters, only: body_filter, filters_match
    use :: broadphase, only: sphere_contacts, ray_grid
    use :: body_shapes, only: MARGIN, SHAPE_BOX, SHAPE_CAPSULE, SHAPE_MESH, SHAPE_SPHERE, collide, cross_product, ray_box, &
        ray_capsule, ray_sphere, triangle_contact, turn
    use :: collision_mesh, only: triangle_mesh, prepared_mesh_tree
    use :: physics_diagnostics
    use :: pair_lists, only: merge_pairs, unique_pairs
    use :: parallel, only: chunk_count, chunk_range
    use :: rigid_contacts, only: MAX_POINTS, box_box, box_sphere, box_triangle, capsule_box, capsule_capsule, &
        capsule_sphere, capsule_triangle, rotation_matrix
    use :: impact_events, only: impact_store
    use :: wind, only: wind_at, wind_state
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: body_world, ray_hit, ray_pass, merge_pairs, vehicle, connected, rigid, carrier_teleported
    public :: SHAPE_BOX, SHAPE_CAPSULE, SHAPE_MESH, SHAPE_SPHERE

    integer, parameter, public :: BODY_NONE = 0, BODY_STATIC = 1, BODY_DYNAMIC = 2
    ! Wie die Reibung zweier Körper zusammengeht (friction_combine je Körper); die höhere Regel des Paars gilt.
    integer, parameter, public :: FRICTION_GEOMETRIC = 0, FRICTION_AVERAGE = 1, FRICTION_MULTIPLY = 2
    ! Bodenstand eines beweglichen Körpers als Bits (footing, restore_footing; für den Abzug einer Entity): steht auf
    ! etwas, stand im Teilschritt davor, klettert an einer Leiter, ein geführter Körper trägt ihn, liegt auf.
    integer, parameter, public :: FOOTING_GROUNDED = 1, FOOTING_WAS_GROUNDED = 2, FOOTING_CLIMBING = 4, &
        FOOTING_CARRIED = 8, FOOTING_SUPPORTED = 16, FOOTING_FLIGHT = 32
    ! Berührungen eines Wegs von move_figure als Bits, wie NxController und CharacterController (CollisionFlags):
    ! zur Seite, von oben (Decke), von unten (Boden).
    integer, parameter, public :: SWEEP_SIDE = 1, SWEEP_UP = 2, SWEEP_DOWN = 4
    ! Gelenke: Kugelgelenk (ein gemeinsamer Punkt), Scharnier (dazu eine gemeinsame Achse) und Kegelgelenk (der
    ! Punkt, dazu ein Kegel, in dem die Achse des ersten Körpers bleibt, und eine Grenze seiner Verdrehung).
    integer, parameter, public :: JOINT_NONE = 0, JOINT_BALL = 1, JOINT_HINGE = 2, JOINT_CONE = 3
    integer, parameter :: JOINT_CAPACITY = 2048
    ! Welche Gelenke ein Durchgang löst (solve_joints): alle, nur die zwischen Körpern, die erst fallen und dann
    ! aufgelöst werden, oder nur die an Körpern, die aufliegen (late).
    integer, parameter :: JOINTS_ALL = 0, JOINTS_EARLY = 1, JOINTS_LATE = 2
    ! Anteil des Winkelfehlers eines Gelenks (Achsen des Scharniers, Grenzen), der je Teilschritt über die
    ! Geschwindigkeit ausgeglichen wird: Zu viel auf einmal schaukelt auf.
    real(c_float), parameter :: JOINT_PULL = 0.2_c_float
    ! Der Abstand der Ankerpunkte wird auf Lageebene ausgeglichen (settle_joints): je Runde der Anteil
    ! JOINT_SETTLE, höchstens mit dem Tempo JOINT_SPEED; unter JOINT_SLACK bleibt er, wie er ist.
    real(c_float), parameter :: JOINT_SETTLE = 0.8_c_float
    real(c_float), parameter :: JOINT_SPEED = 4.0_c_float
    ! So oft lösen die Gelenke vor dem Bewegen der Körper auf und so viele Runden hat ihr Ausgleich auf Lageebene:
    ! mehr als ITERATIONS, weil eine Kette ihre Last nur ein Gelenk je Durchgang weiterreicht. Das gilt nur für
    ! Gelenke; nach dem Bewegen laufen sie mit den Berührungen in deren ITERATIONS Durchgängen.
    integer, parameter :: JOINT_ROUNDS = 8, SETTLE_ROUNDS = 4
    real(c_float), parameter :: JOINT_SLACK = 1.0e-4_c_float
    ! Ab diesem Abstand der Ankerpunkte gilt ein Gelenk als klaffend; was daran hängt, schläft dann nicht ein.
    real(c_float), parameter :: JOINT_GAPING = 2.0e-3_c_float
    ! So viele Dreiecke eines Netzes prüft ein Körper pro Durchgang höchstens; weitere werden einmal je Lauf gemeldet.
    integer, parameter :: MAX_NEAR_TRIANGLES = 96

    ! Ein Frame wird in Schritte von höchstens dieser Länge geteilt; so fällt auch bei langsamen Frames nichts durch
    ! dünne Böden.
    real(c_float), parameter :: SUBSTEP = 1.0_c_float / 120.0_c_float
    integer, parameter :: MAX_SUBSTEPS = 8
    ! So oft werden die Berührungen eines Schritts nacheinander aufgelöst; mehr Durchgänge machen Stapel ruhiger.
    integer, parameter :: ITERATIONS = 4
    ! So tief dürfen Körper ineinander stehen bleiben; ohne diese Duldung zittern ruhende Körper.
    real(c_float), parameter, public :: SLOP = 0.002_c_float
    ! Ab dieser Neigung der Berührung nach oben steht ein Körper auf etwas.
    real(c_float), parameter :: GROUND_NORMAL = 0.7_c_float
    ! Kein Körper hat eine eigene begehbare Neigung (slope_override): größer als jeder Kosinus, min ändert nichts.
    real(c_float), parameter, public :: NO_SLOPE = 2.0_c_float
    ! Ab dieser Neigung trägt eine Berührung den Körper so weit, dass er auf ihr einschlafen darf (eine Kugel im
    ! Haufen liegt oft nur auf schrägen Nachbarn).
    real(c_float), parameter :: SUPPORT_NORMAL = 0.3_c_float
    ! Zwei geführte Körper unter einer Spielfigur, deren Auflagen sich in der Höhe um weniger unterscheiden, gelten
    ! als gleich hoch; dann trägt der mit dem kleineren Platz (carry).
    real(c_float), parameter :: CARRIER_TIE = 1.0e-4_c_float
    ! Schlaf: unter diesem Tempo gilt ein aufliegender Körper als ruhig, nach dieser Zeit schläft er ein. Ein
    ! Schlafender sieht alle RECHECK_STEPS Schritte für RECHECK_TIME nach, ob er noch aufliegt (jeder zu seiner
    ! eigenen Zeit); kommt ihm etwas näher, das schneller ist als WAKE_SPEED, wacht er auf.
    real(c_float), parameter :: SLEEP_SPEED = 0.12_c_float
    real(c_float), parameter :: SLEEP_AFTER = 0.5_c_float
    ! Was nur an Gelenken hängt, schläft erst ein, wenn es sich in der Ruhezeit nicht weiter als so vom Fleck bewegt.
    real(c_float), parameter :: HANG_DRIFT = 0.005_c_float
    ! Ruhe nach Gruppe: Sind GROUP_STILL lang alle Glieder einer Gruppe so langsam, wie ein Schlafender sein muss
    ! (SLEEP_SPEED, auch für die Drehung), schläft die Gruppe ein, auch wenn einzelne Glieder für sich nicht als
    ! ruhig gelten (ein Gelenk klafft vor dem Ausgleich, ein Glied hängt nur an Gelenken und wandert). Eine liegende
    ! Gliederpuppe arbeitet sonst ohne Ende in sich, kriecht dabei mit wenigen Zentimetern je Sekunde über den
    ! Boden und schläft nie ein.
    real(c_float), parameter :: GROUP_STILL = 1.0_c_float
    real(c_float), parameter :: WAKE_SPEED = 0.2_c_float
    real(c_float), parameter :: WAKE_AHEAD = 1.0_c_float / 30.0_c_float
    integer, parameter :: RECHECK_STEPS = 64
    integer, parameter, public :: SLEEP_STATE_SIZE = 8
    real(c_float), parameter :: RECHECK_TIME = 0.05_c_float
    ! Wie weit vor und über einer Kante eine Spielfigur nach der nächsten Stufe tastet.
    real(c_float), parameter :: STEP_REACH = 0.05_c_float
    ! So weit hinter dem berührten Absatz liegt die Probe; Kosinus der halben Teilung des Rings aus 16 Strahlen
    ! (perch_on_ledge), also der Anteil des Radius, den er sicher erreicht; so viel mehr als die Neigung unter der Mitte
    ! ergibt, muss ein Boden am Rand höher liegen, um als Absatz zu gelten.
    real(c_float), parameter :: LEDGE_SEAT = 0.02_c_float, LEDGE_RING_COSINE = 0.98_c_float, LEDGE_RISE = 0.02_c_float
    ! So tief muss ein Tritt bis zur nächsten Setzstufe sein; flacher ist eine Wand mit Sprossen, keine Treppe.
    real(c_float), parameter :: LEDGE_TREAD = 0.08_c_float
    integer, parameter :: CANDIDATE_CAPACITY = 262144
    ! Ab so vielen Körpern laufen Strahlen über das Grobphasengitter (vorläufige Schwelle).
    integer, parameter :: RAY_GRID_THRESHOLD = 512
    ! Schwellen fürs Verteilen auf mehrere Kerne: so viele Körper oder Prüfungen gegen Unbewegliches je Thread.
    integer, parameter :: BODIES_PER_THREAD = 1024
    integer, parameter :: STATIC_TESTS_PER_THREAD = 16384
    ! Platz für Paare aus beweglichem und unbeweglichem Körper, im Mittel je beweglichem Körper eines Bereichs.
    integer, parameter :: STATIC_PER_BODY = 8
    integer, parameter :: MAX_CHUNKS = 256
    ! Gruppen von Paaren ohne gemeinsamen Körper; die letzte nimmt den Rest. Unter PAIRS_PER_THREAD Paaren je Thread
    ! lohnt das Verteilen einer Gruppe nicht.
    integer, parameter :: MAX_COLORS = 48
    integer, parameter :: PAIRS_PER_THREAD = 256
    ! Vorgabe der Winkeldämpfung je Körper (spin_drag): Ein frei drehender Körper verliert je Sekunde diesen Anteil
    ! seiner Drehung. Was aufliegt, verliert dazu SPIN_REST (Bogenmaß pro Sekunde) je Sekunde; ohne das rollte eine
    ! Kugel auf ebenem Boden ewig.
    real(c_float), parameter :: DEFAULT_SPIN_DRAG = 0.1_c_float
    real(c_float), parameter :: SPIN_REST = 1.0_c_float
    ! So oft geht apply_rigid über die Auflagepunkte einer Berührung.
    integer, parameter :: MANIFOLD_ROUNDS = 4
    ! Ändert eine Runde die Geschwindigkeit an keinem Punkt um mehr als das, entfallen die weiteren.
    real(c_float), parameter :: SETTLED = 1.0e-3_c_float
    ! Für so viele Paare merkt sich ein Teilschritt die Berührung seines ersten Durchgangs.
    integer, parameter :: KEPT_CONTACTS = 32768
    ! Plätze der Tabelle, in der der Druck jeder Berührung auf den nächsten Teilschritt wartet (Zweierpotenz).
    integer, parameter :: REMEMBERED = 65536
    ! So ähnlich (Kosinus) muss die Richtung einer Berührung der vom vorigen Teilschritt sein, damit deren Druck gilt.
    real(c_float), parameter :: SAME_CONTACT = 0.98_c_float

    ! Fahrzeuge: so viele gibt es höchstens, mit so vielen Rädern.
    integer, parameter, public :: MAX_VEHICLES = 64, MAX_WHEELS = 8
    ! Länge des Stands eines Fahrzeugs als Zahlenreihe (vehicle_state in bodies_vehicles.f90).
    integer, parameter, public :: VEHICLE_STATE_FLOATS = 6 + 3 * MAX_WHEELS
    ! So weit unter der Unterseite einer Leiter darf der Fuß einer Figur noch liegen (Rundung des Bodens, Einrasten).
    real(c_float), parameter :: LADDER_FOOT = 0.05_c_float

    ! Ein Fahrzeug: ein frei drehender Quader als Aufbau, unter dem Räder an Federn sitzen. Die Räder sind keine
    ! Körper: Von jedem Aufhängepunkt fällt ein Strahl nach unten (im Sinn des Aufbaus); wo er Boden trifft, drückt
    ! die Feder den Aufbau hoch, und der Reifen überträgt Antrieb, Bremse und Seitenführung (bodies_vehicles.f90).
    ! Vorn ist +z des Aufbaus.
    type :: vehicle
        logical :: used = .false.
        integer :: body = 0
        integer :: wheels = 0
        ! Je Rad: Aufhängepunkt im Raum des Aufbaus, Radius, Federweg (Länge der entspannten Feder), ob es lenkt
        ! und ob es antreibt.
        real(c_float) :: anchor(3, MAX_WHEELS) = 0.0_c_float
        real(c_float) :: radius(MAX_WHEELS) = 0.3_c_float
        real(c_float) :: travel(MAX_WHEELS) = 0.3_c_float
        logical :: steers(MAX_WHEELS) = .false.
        logical :: drives(MAX_WHEELS) = .true.
        ! Federung: Eigenfrequenz in Schwingungen je Sekunde (1 weich, 3 hart) und Dämpfung (1: schwingt gerade
        ! nicht nach). Unabhängig von der Masse des Aufbaus.
        real(c_float) :: frequency = 1.6_c_float
        real(c_float) :: damping = 0.7_c_float
        ! Antrieb und Bremse als Beschleunigung, Höchsttempo; Haftung der Reifen quer und längs (Anteil der Last,
        ! den sie übertragen); wie hoch über dem Boden die Seitenkraft angreift (0 am Boden: kippt in Kurven wie ein
        ! hoher Wagen, 1 in Höhe der Mitte: kippt nie).
        real(c_float) :: acceleration = 6.0_c_float
        real(c_float) :: braking = 12.0_c_float
        real(c_float) :: top_speed = 30.0_c_float
        real(c_float) :: grip_side = 1.4_c_float
        real(c_float) :: grip_forward = 1.2_c_float
        real(c_float) :: lean = 0.6_c_float
        ! Was der Fahrer will: Gas von -1 (rückwärts) bis 1, Lenkwinkel im Bogenmaß (positiv: nach links), Bremse 0 bis 1.
        real(c_float) :: throttle = 0.0_c_float
        real(c_float) :: steer = 0.0_c_float
        real(c_float) :: brake = 0.0_c_float
        ! Stand je Rad für Bild und Skript: Länge der Feder, ob es aufsteht, wie weit es sich gedreht hat.
        real(c_float) :: length(MAX_WHEELS) = 0.3_c_float
        logical :: grounded(MAX_WHEELS) = .false.
        real(c_float) :: roll(MAX_WHEELS) = 0.0_c_float
        ! Verschiebt den Takt, in dem die Reifen abwechselnd von vorn und von hinten gerechnet werden, gegen die
        ! Schrittnummer der Welt (0 oder 1). Nur restore_vehicle setzt es: Ein geladenes Fahrzeug fährt im Takt
        ! weiter, in dem es gespeichert wurde, auch wenn die Welt inzwischen anders zählt.
        integer :: phase = 0
    end type vehicle

    type :: ray_hit
        integer :: entity = -1                       ! getroffene Entity (ab 0) oder -1
        real(c_float) :: distance = 0.0_c_float
        real(c_float) :: point(3) = 0.0_c_float
        real(c_float) :: normal(3) = 0.0_c_float     ! zeigt von der getroffenen Fläche weg
        ! Bei Netzen: von hinten getroffen (die Unterseite einer Decke, die Innenseite einer Hülle); mit solid
        ! auch ein Quader, in dem der Strahl beginnt.
        logical :: back = .false.
        ! Untergrund des getroffenen Körpers (siehe surface).
        integer :: part = 0 ! Teilnummer des Modelldreiecks, sonst 0
        integer :: surface = 0
    end type ray_hit

    ! Ein Durchgang eines Strahls durch einen Körper (raycast_all): der Treffer am Eintritt und der Weg durch den
    ! Körper bis zum Austritt. normal zeigt dem Strahl entgegen. Mit back liegt der Treffer an einer Fläche, die von
    ! innen getroffen wurde: der Austritt aus einer Form, in der der Strahl beginnt, oder ein Dreieck eines Netzes
    ! von hinten, zu dem es keinen Eintritt davor gibt; die Dicke ist dann nicht bestimmbar.
    type, extends(ray_hit) :: ray_pass
        real(c_float) :: thickness = -1.0_c_float    ! -1: nicht bestimmbar
    end type ray_pass

    type :: carrier_contact
        integer :: figure = 0
        real(c_float) :: level = -huge(0.0_c_float), anchor(3) = 0.0_c_float
    end type carrier_contact

    type :: body_world
        ! Neue Filter werden nur über den ausdrücklichen Setzer wirksam. Keine Ableitung aus clique.
        type(body_filter), allocatable :: filters(:)
        logical :: filters_active = .false.
        integer, allocatable :: kind(:), shape(:)
        ! Halbe Kantenlängen eines Quaders; bei einer Kugel steht der Radius in allen dreien; bei einer Kapsel der
        ! Radius, die halbe Länge ihrer Strecke und noch einmal der Radius. Vor der Skalierung der Entity.
        real(c_float), allocatable :: half(:, :)
        ! Netze: mesh_index nennt zu einem Platz sein Netz in meshes (0: keines). Ein Netz liegt in Weltkoordinaten
        ! fest; bewegt sich seine Entity, bewegt es sich nicht mit.
        integer, allocatable :: mesh_index(:)
        type(triangle_mesh), allocatable :: meshes(:)
        integer :: mesh_count = 0
        ! Geführte Netze (guide_mesh): Plätze, deren Netz mit ihrer Entity mitgeht. Sie sind bewegliche
        ! Körper ohne Masse wie ein geführter Quader; vor jedem Schritt und nach jedem Bewegen stellt follow_meshes ihre
        ! Dreiecke in die Welt, wo die Entity steht (Ort, volle Drehung, Größe). Kontakte, Strahlen und Abfragen
        ! rechnen dann gegen dieselben Weltdreiecke wie bei einem unbeweglichen Netz.
        integer, allocatable :: led_meshes(:)
        integer :: led_mesh_count = 0
        ! Spielfiguren: Sie rutschen auf begehbarem Boden nicht, steigen Stufen bis step_height und bleiben beim
        ! Hinabgehen am Boden. walk_cosine ist der Kosinus der steilsten begehbaren Neigung.
        logical, allocatable :: character(:), was_grounded(:)
        integer :: character_count = 0
        ! Für Spielfiguren: der Platz des geführten Körpers (ohne Masse, vom Skript bewegt), auf dem sie zuletzt
        ! stand, oder 0. Er nimmt sie im nächsten Teilschritt mit. Berührt sie mehrere, trägt der mit der höchsten
        ! Auflage (carrier_level: die Höhe, auf die seine Berührung die Mitte der Figur stellt), bei gleicher Höhe der
        ! mit dem kleineren Platz (carry in bodies_contacts); so nennen der laufende Schritt und find_carriers
        ! denselben, und er hängt nicht daran, in welcher Folge die Paare aufgelöst werden.
        integer, allocatable :: carrier(:)
        ! Bewohner des Trägerplatzes, als carry ihn eintrug (occupant_revision): Ein neu besetzter Platz trägt nicht
        ! mehr. Geprüft in refresh, bevor der Schritt den Träger liest.
        integer(int64), allocatable :: carrier_occupant(:)
        real(c_float), allocatable :: carrier_level(:)
        ! Auflagepunkt im Raum des Trägers und sein Entity-Ort am Ende des letzten Teilschritts.
        real(c_float), allocatable :: carrier_anchor(:, :), carrier_origin(:, :)
        logical, allocatable :: carrier_origin_valid(:)
        logical, allocatable :: carrier_saved(:)
        ! Jeder Kontaktkandidat schreibt seinen Platz; gewählt wird nach der letzten Löserrunde.
        type(carrier_contact), allocatable :: carrier_contacts(:)
        logical :: collect_carriers = .false.
        ! Geführte Körper ohne Poseziel: Drehung vom vorigen Schritt und Giergeschwindigkeit für diesen.
        real(c_float), allocatable :: guided_yaw(:), guided_spin(:)
        integer, allocatable :: guided_yaw_step(:)
        ! Das Tempo, mit dem der Träger in diesem Teilschritt fährt (nach seiner Dämpfung und Tempogrenze), vor dem
        ! Bewegen für alle Getragenen bestimmt (step): move_range liest so von fremden Körpern nichts, was sich im
        ! selben Durchgang ändert.
        real(c_float), allocatable :: carrier_pace(:, :)
        ! Träger, mit dem die Figur im letzten Teilschritt fuhr (0: keinen), für den Wechsel in diesem Schritt:
        ! Wer ihn verlässt (Sprung, Fall über die Kante, Abgehen), übernimmt sein waagerechtes Tempo; wer auf einem
        ! neuen landet, rechnet sein eigenes Tempo wieder gegen diesen (release_carrier in step).
        integer, allocatable :: carrier_base(:)
        ! Ob die Figur einen Träger verlassen hat und seither in der Luft ist: Ihr eigenes Tempo trägt dann das des
        ! Trägers (Welt), und beim nächsten Boden wird es gegen diesen gerechnet, damit die Fahrt nicht doppelt zählt.
        ! Wer von festem Boden auf einen Träger kommt, trägt dessen Tempo ohne Umrechnung.
        logical, allocatable :: carrier_flight(:)
        ! Ob seit dem letzten Bewegen eine Figur einen Träger bekam: find_carriers und der serielle
        ! Durchgang nach der Kontaktauflösung leiten es aus carrier ab; carry schreibt nur je Figur.
        logical :: any_carried = .false.
        ! -1 in carrier heißt: Ein Träger ist gemeint, aber noch nicht gefunden (restore_footing; ein Abzug nennt
        ! keine fremde Entity). seek_carriers sagt, dass es solche Plätze gibt; der nächste Schritt sucht sie, bevor
        ! sich etwas bewegt (find_carriers).
        logical :: seek_carriers = .false.
        ! Leitern: Quader (untere und obere Ecke), in denen für Spielfiguren die Schwerkraft ruht; die Steuerung bewegt
        ! sie dort über die Geschwindigkeit hinauf und hinab. Eine Figur klettert (climbing), solange die Mitte ihres
        ! Grundrisses im Quader liegt und ihr Fuß zwischen seiner Unter- und Oberseite; über der Oberseite gilt die
        ! Schwerkraft wieder, deshalb reicht eine Leiter ein Stück über den Boden, auf dem sie endet. Eine entfernte
        ! Leiter hat eine obere Ecke unter der unteren.
        real(c_float), allocatable :: ladder_low(:, :), ladder_high(:, :)
        integer :: ladder_count = 0
        logical, allocatable :: climbing(:)
        ! Drehung der Entity um die Hochachse (Bogenmaß), vom Aufrufer vor jedem Schritt gesetzt. Sie gilt für
        ! Quader, die unbeweglich sind oder geführt werden (ohne Masse); alle anderen Körper bleiben an den
        ! Achsen ausgerichtet.
        real(c_float), allocatable :: yaw(:)
        ! Drehung der Entity um x (pitch) und um z (roll), Bogenmaß. Sie gilt nur für geführte Netze
        ! und wird nur für sie gesetzt (take_tilts vor jedem Schritt und Strahl, guide_mesh); Vorgabe 0.
        real(c_float), allocatable :: pitch(:), roll(:)
        real(c_float), allocatable :: step_height(:), walk_cosine(:)
        ! Wie Unreals „Walkable Slope Override“ im Modus „erhöhen“: Kosinus der steilsten Neigung, bis zu der eine
        ! Spielfigur auf diesem Körper steht, auch wenn ihre eigene Grenze (walk_cosine) flacher ist; NO_SLOPE
        ! (Vorgabe): keine eigene Grenze. Gilt nur für Spielfiguren (walk_limit) und für das Gitter der Wegfindung
        ! (api_nav). set_walkable_slope setzt sie, clear nimmt sie weg.
        real(c_float), allocatable :: slope_override(:)
        ! Ausdrückliche Wahl (set_narrow_steps): Die Figur prüft den Aufstieg am berührten Absatz statt an einem
        ! festen Vorlauf und steht auf allem, was unter dem Grundriss ihrer Kapsel liegt (narrow_step_up, perch_on_ledge).
        logical, allocatable :: narrow_steps(:)
        real(c_float), allocatable :: velocity_x(:), velocity_y(:), velocity_z(:)
        ! Kehrwert der Masse; 0: Der Körper lässt sich von nichts schieben und fällt nicht.
        real(c_float), allocatable :: inverse_mass(:)
        real(c_float), allocatable :: bounce(:), friction(:), gravity_scale(:)
        ! Regel je Körper für die Reibung eines Kontakts (FRICTION_*; Vorgabe FRICTION_GEOMETRIC, die Wurzel
        ! aus dem Produkt wie bis dahin fest). combined_friction rechnet sie aus.
        integer, allocatable :: friction_combine(:)
        ! Grenzen je Körper: das größte Tempo (speed_cap) und die größte Drehgeschwindigkeit (spin_cap, Bogenmaß
        ! pro Sekunde), mit denen er sich bewegt; 0: keine. Für dünne Glieder, die sonst durch Böden schlagen, und
        ! gegen Aufschaukeln. inertia_scale macht einen frei drehenden Körper träger gegen Drehen, als seine Form
        ! und Masse es ergeben (Vorgabe 1): Leichte Glieder an schweren zappeln damit weniger. inertia_floor hebt
        ! die kleinen Trägheiten eines Körpers an: Jede ist mindestens dieser Anteil der größten (0: wie die Form es
        ! ergibt, 1: um jede Achse gleich wie bei einer Kugel). Ein dünnes Glied dreht sich sonst um seine eigene
        ! Achse fast ohne Widerstand, und ein Gelenk, das daran dreht, kommt mit dem Glied daneben nicht zur Ruhe.
        real(c_float), allocatable :: speed_cap(:), spin_cap(:), inertia_scale(:), inertia_floor(:)
        ! Dämpfung je Körper: Der Körper verliert je Sekunde diesen Anteil seines Tempos (drag, Vorgabe 0) und seiner
        ! Drehung (spin_drag, Vorgabe DEFAULT_SPIN_DRAG; die einzige Winkeldämpfung, frei drehend in slow_spin,
        ! sonst, etwa rollend, in accelerate). Für die Glieder einer Gliederpuppe: Dünne Kapseln rollen und pendeln
        ! sonst lange nach, und die Puppe kommt nicht zur Ruhe.
        real(c_float), allocatable :: drag(:), spin_drag(:)
        logical, allocatable :: grounded(:), supported(:)
        ! Untergründe: eine kleine Nummer je Körper (Holz, Stein, Metall: was sie bedeutet, legt das Spiel fest;
        ! Vorgabe 0). ground_surface ist die des Körpers, auf dem ein Körper zuletzt stand (gilt, solange grounded).
        integer, allocatable :: surface(:), ground_surface(:), ground_part(:), ground_body(:)
        ! Herkunft gilt nur für diese Anlage des Bodenkörpers, auch bei wiederverwendetem Platz.
        integer(int64), allocatable :: body_revision(:), ground_revision(:)
        ! Bewohner je Platz (new_occupant): Angelegt und entfernt wird eine Entity anderswo; bleibt ein Platz eine
        ! Weile leer oder bekommt er im selben Schritt einen neuen Körper, ändert sich body_revision schon beim
        ! Neuanlegen des Körpers für dieselbe Entity. Diese Nummer steigt nur, wenn eine andere Entity auf den Platz
        ! kommt. Reste, die einen Platz nennen (ruhende Berührungen, gemerkter Druck, Träger), gelten nur für den
        ! Bewohner, der sie anlegte.
        integer(int64), allocatable :: occupant_revision(:)
        ! Wind: Der Aufrufer setzt air vor dem Schritt. wind_share sagt je Körper, wie stark ihn die Luft mitnimmt
        ! (je Sekunde der Anteil des Unterschieds zwischen Wind und eigener Bewegung; 0: gar nicht). Solche Körper
        ! schlafen nicht ein, solange es weht.
        type(wind_state) :: air
        real(c_float), allocatable :: wind_share(:)
        ! Ein frei drehender Körper, den in diesem Schritt etwas Unruhiges berührt hat, schläft nicht ein: Sonst
        ! schliefe die unterste Kiste eines Stapels, während er über ihr noch schwankt, und mit ihr ginge verloren,
        ! was sich der Löser über den Druck auf dem Boden gemerkt hat.
        logical, allocatable :: restless(:)
        ! Rollende Kugeln: Drehung als Quaternion (x, y, z, w) und Drehgeschwindigkeit als Achse mal Winkel pro Sekunde.
        logical, allocatable :: rolls(:)
        ! Frei drehende Körper (Quader, Kugeln und Kapseln mit Masse, keine Spielfiguren): spin ist ihre Lage,
        ! angular wirkt auf die Bewegung.
        logical, allocatable :: turns(:)
        ! Poseziele (pose_to, set_posed): ein geführter Körper ohne Masse, der frei dreht (turns) und dessen Lage
        ! das Skript als Ziel setzt. posed_target hält Ort der Entity und Lage (x, y, z, qx, qy, qz, qw) des letzten
        ! Ziels, posed_pending, ob es noch aussteht. Der Schritt fährt ihn in seinen Teilschritten geradlinig und mit
        ! gleichmäßiger Drehung dorthin (aim_posed, place_posed) und rechnet seine Berührungen als frei drehender Körper
        ! ohne Masse: mit Drehtempo am Berührpunkt, er schiebt und bleibt selbst unbeeinflusst. Ohne Ziel steht er.
        ! posed_from/posed_to (Mitte, Lage) und posed_turn (Drehung des ganzen Schritts) gelten nur in einem Schritt.
        logical, allocatable :: posed(:), posed_pending(:)
        real(c_float), allocatable :: posed_target(:, :), posed_from(:, :), posed_to(:, :), posed_turn(:, :)
        integer :: posed_count = 0
        ! Figur synchron bewegen (move_figure in bodies_sweep.f90): Solange sweep_slot gesetzt ist, gilt nur dieser
        ! Platz als beweglich (movable); alles andere ist Hindernis und bekommt keinen Schritt. sweep_flags sammelt die
        ! Berührungen der Seite und von oben (SWEEP_SIDE, SWEEP_UP; unten folgt aus grounded).
        integer :: sweep_slot = 0, sweep_flags = 0
        ! Arbeitsliste von move_figure: alle anderen Körper; sie steht für die Dauer des Wegs an der Stelle von
        ! static_list, damit Stufen, Einrasten und Absätze (probe_down) dieselben Hindernisse sehen wie die Berührungen.
        integer, allocatable :: sweep_list(:)
        ! Formversatz (bodies_offsets.f90): Die Form eines Platzes liegt um offset (Raum der Entity, vor ihrer
        ! Skalierung) neben dem Ort der Entity; die Körperwelt rechnet weiter nur mit Formmitten. offset_slots nennt die
        ! offset_count Plätze mit Versatz; ohne sie gehen alle Aufrufe den Weg ohne Umrechnung. offset_kept merkt je
        ! Platz die zuletzt benutzte Mitte (offset_center) samt Ort, Hochachse, Größe (offset_origin) und Lage
        ! (offset_spin, offset_spun: ob spin dabei zählte) der Entity dazu: Steht die Entity bitgleich dort, gilt die
        ! gemerkte Mitte weiter, und ein ruhender Körper rundet nicht hin und her. Der Schritt setzt nur die versetzten
        ! Plätze für seine Dauer auf ihre Mitte (enter_centers, leave_centers); Strahlen und Abfragen rechnen die Mitte
        ! je geprüftem Körper, shifted sagt ihnen, wo.
        real(c_float), allocatable :: offset(:, :), offset_center(:, :), offset_origin(:, :), offset_spin(:, :)
        ! shifted: ob der Platz einen Versatz hat (ein Byte je Platz für die Strahlen und Abfragen, die je Kandidat fragen).
        logical, allocatable :: offset_kept(:), offset_spun(:), shifted(:)
        integer, allocatable :: offset_slots(:)
        integer :: offset_count = 0
        ! CCD besitzt nur bei eingeschalteten Körpern Arbeit im Schritt.
        logical, allocatable :: ccd(:)
        integer :: ccd_count = 0
        real(c_float), allocatable :: ccd_origin(:, :), ccd_pace(:, :)
        integer(c_int32_t), allocatable :: ccd_handles(:)
        ! Gelenke: joint_a ist ein beweglicher Körper, joint_b der andere oder 0 für die Welt. Die Ankerpunkte und
        ! Achsen stehen im Raum des jeweiligen Körpers (bei der Welt in der Welt). jointed: Der Platz hängt an
        ! mindestens einem Gelenk.
        integer, allocatable :: joint_kind(:), joint_a(:), joint_b(:)
        real(c_float), allocatable :: joint_at_a(:, :), joint_at_b(:, :), joint_axis_a(:, :), joint_axis_b(:, :)
        ! Anschläge eines Scharniers: Der Winkel des ersten Körpers gegen den zweiten um die Achse bleibt zwischen
        ! joint_low und joint_high (Bogenmaß; ohne Anschlag low größer als high). Gemessen wird er zwischen zwei
        ! Richtungen quer zur Achse, die beim Anlegen übereinanderlagen (joint_mark_*).
        real(c_float), allocatable :: joint_low(:), joint_high(:), joint_mark_a(:, :), joint_mark_b(:, :)
        ! Feder (Ruhewinkel, Härte, Dämpfung) und Antrieb (Tempo, höchstes Drehmoment) eines Scharniers; 0: keins.
        real(c_float), allocatable :: joint_rest(:), joint_stiffness(:), joint_damping(:), joint_speed(:), joint_torque(:)
        ! Kegelgelenk: joint_cone_b ist die Kegelachse im Raum des zweiten Körpers (joint_axis_b, gekippt), um die
        ! die Achse des ersten höchstens joint_swing schwenkt (Bogenmaß; ab Pi ohne Grenze); die Verdrehung um die
        ! eigene Achse begrenzen joint_low und joint_high wie die Anschläge des Scharniers.
        real(c_float), allocatable :: joint_cone_b(:, :), joint_swing(:)
        ! Die Marke des zweiten Körpers für die Verdrehung im Kegelgelenk: joint_mark_b, auf kürzestem Weg von
        ! joint_axis_b auf die Kegelachse mitgeschwenkt. Die Verdrehung misst sich an ihr, von der Kegelachse aus
        ! geschwenkt: So liegt die eine Richtung, in der sie nicht bestimmt ist, der Kegelachse gegenüber und damit
        ! außerhalb des Kegels. Von der Achse beim Anlegen aus gemessen lag sie dieser gegenüber: bei einem Arm, der
        ! in Ruhe hängt, genau über dem Kopf, wo die Arme einer liegenden Gliederpuppe oft liegen.
        real(c_float), allocatable :: joint_mark_c(:, :)
        ! Reibung jedes Gelenks: das Drehmoment, das die gegenseitige Drehung höchstens bremst (0: keine).
        real(c_float), allocatable :: joint_friction(:)
        ! Gedächtnis des Lösers je Gelenk: der Stoß am Punkt (joint_kept), der Drehstoß, der die Achsen eines
        ! Scharniers beisammen hält (joint_kept_turn), und die Drehstöße der Grenzen (joint_kept_limit: Kegel,
        ! oberer und unterer Anschlag), alle aus dem vorigen Teilschritt der Länge joint_kept_h; joint_rub ist die
        ! Reibung, die im laufenden Teilschritt schon aufgebracht ist.
        real(c_float), allocatable :: joint_kept(:, :), joint_kept_turn(:, :), joint_kept_limit(:, :), joint_rub(:, :)
        ! Arbeitsspeicher des Lösers je Gelenk, gültig für eine Folge von Durchgängen (solve_joints): acht Matrizen
        ! mit drei Zeilen, nämlich die Trägheiten beider Körper in der Welt (1, 2), ihre Lagen (3, 4), die Antwort
        ! des Punkts (5) und der gegenseitigen Drehung (6), dann spaltenweise die Hebel und Achsen in der Welt (7:
        ! Hebel des ersten, Achse des ersten, Hebel des zweiten; 8: Achse des zweiten, Kegelachse).
        real(c_float), allocatable :: joint_frame(:, :, :, :)
        real(c_float) :: joint_kept_h = 0.0_c_float
        integer :: joint_count = 0
        logical, allocatable :: jointed(:)
        ! Fahrzeuge und, je Platz, ob er der Aufbau eines Fahrzeugs ist (der schläft nie ein).
        type(vehicle), allocatable :: vehicles(:)
        integer :: vehicle_count = 0
        logical, allocatable :: rides(:)
        ! Berührungen frei drehender Körper aus dem ersten Durchgang eines Teilschritts, je Kandidatenpaar: Die
        ! weiteren Durchgänge rechnen damit weiter, statt die Geometrie neu zu bestimmen (die Lage ändert sich
        ! zwischen den Durchgängen nicht, nur der Ort). kept_a und kept_b sind die Orte der Körper dabei.
        integer, allocatable :: kept_count(:)
        real(c_float), allocatable :: kept_points(:, :, :), kept_normal(:, :), kept_depths(:, :), kept_a(:, :), kept_b(:, :)
        ! Dazu je Paar, was seine Auflagepunkte in diesem Teilschritt schon gestoßen (pushed) und gebremst (rubbed)
        ! haben und wohin die Bewegung aufeinander zu soll (goal). Der Druck des vorigen Teilschritts steht in einer
        ! Tabelle nach Paaren (remembered_*) und ist der Anfang für diesen: So trägt ein hoher Stapel von Beginn an
        ! sein Gewicht, statt es in jedem Schritt neu von unten nach oben weiterreichen zu müssen.
        real(c_float), allocatable :: kept_pushed(:, :), kept_rubbed(:, :, :), kept_goal(:, :)
        integer(int64), allocatable :: remembered_key(:)
        ! Bewohner der beiden Plätze des Schlüssels (occupant_revision), je Eintrag die des kleineren und des größeren
        ! Platzes. Ein neu besetzter Platz bringt keinen Druck seines Vorgängers mit.
        integer(int64), allocatable :: remembered_occupant(:, :)
        integer, allocatable :: remembered_count(:)
        real(c_float), allocatable :: remembered_pushed(:, :), remembered_normal(:, :)
        logical :: any_turning = .false.
        ! Reihenfolge im Teilschritt, je Körper (mark_late): Was über Gelenke zusammenhängt und irgendwo aufliegt
        ! (late), bewegt sich mit der Geschwindigkeit, die der Löser am Ende des vorigen Teilschritts gefunden hat;
        ! seine Schwerkraft kommt erst nach dem Bewegen dazu und wird mit Berührungen und Gelenken aufgelöst, bevor
        ! es sich wieder bewegt. In Ruhe bewegt sich so nichts. Alles andere fällt erst und wird dann aufgelöst.
        ! root und held_up sind Arbeitsspeicher dafür.
        logical, allocatable :: late(:), held_up(:)
        integer, allocatable :: root(:)
        logical :: sleep_enabled = .true. ! Schlaf der Körper erlaubt
        ! Länge des laufenden Teilschritts, für Berührungen mit Abstand.
        real(c_float) :: step_h = 1.0_c_float / 120.0_c_float
        real(c_float), allocatable :: spin(:, :), angular(:, :)
        ! Die Lage vor dem laufenden Schritt der Spiellogik (remember_spin): Das Bild mischt sie mit der jetzigen.
        real(c_float), allocatable :: previous_spin(:, :)
        real(c_float) :: gravity(3) = [0.0_c_float, -9.81_c_float, 0.0_c_float]
        ! Langsamere Aufpralle (m/s, Annäherung entlang der Normalen) federn nicht zurück, sonst hüpfen ruhende
        ! Körper unter der Schwerkraft. Eine Einstellung der Welt wie gravity (set_bounce_threshold); gelesen in
        ! apply_rigid, apply_contact und im CCD-Weg. Weltleeren behält sie (api_world_clear).
        real(c_float) :: bounce_threshold = 0.6_c_float
        ! Berührungen des letzten Schritts: Entity-Nummern (ab 0), die kleinere zuerst, jedes Paar einmal.
        integer(c_int32_t), allocatable :: pair_first(:), pair_second(:)
        integer :: pair_count = 0
        ! dynamic_list nennt alle beweglichen Körper. Gerechnet wird nur mit den wachen (active_list); schlafende
        ! stehen für die Dauer eines Schritts bei den unbeweglichen in static_list.
        integer, allocatable :: dynamic_list(:), static_list(:), active_list(:)
        integer :: dynamic_count = 0, static_count = 0, active_count = 0
        ! Schlaf: Ein Körper, der eine Weile ruhig auf etwas liegt, wird nicht mehr gerechnet, bis ihn etwas anstößt,
        ! das Skript ihm eine Geschwindigkeit gibt oder er turnusmäßig nachsieht, ob er noch aufliegt.
        ! Jedes Suchstück schreibt nur seine Bitspalte; step übernimmt nach der Suche geordnet.
        integer(int64), allocatable :: chunk_wake(:, :)
        integer :: chunk_static_full(MAX_CHUNKS) = 0, chunk_static_overflow(MAX_CHUNKS) = 0
        logical, allocatable :: triangle_overflow(:), cache_overflow(:)
        type(physics_diagnostic) :: diagnostics
        logical, allocatable :: asleep(:), wake(:)
        real(c_float), allocatable :: rest_time(:)
        ! Geladener Prüftakt relativ zum Schritt der Welt. -1 verwendet Platz oder Verbund wie beim Anlegen.
        integer(int8), allocatable :: rest_phase_shift(:)
        logical, allocatable :: rest_changed(:), restore_contacts(:)
        logical :: rest_contacts_dirty = .false.
        ! Aktiver Bereich (Grundriss, x und z): Bewegliche Körper außerhalb sind festgehalten (held). Sie zählen wie
        ! Schlafende als unbewegliche Hindernisse, wachen aber durch nichts auf und behalten ihre Geschwindigkeit, bis
        ! sie wieder im Bereich liegen. Für große Welten: Kacheln, die stehen, aber ruhen. Ohne Bereich gilt alles.
        logical, allocatable :: held(:)
        logical :: area_on = .false.
        real(c_float) :: area_low(2) = 0.0_c_float, area_high(2) = 0.0_c_float
        ! Gruppen (set_group): clique nennt je Platz seine Gruppe (0: keine). Glieder einer Gruppe stoßen nicht
        ! aneinander, schlafen nur gemeinsam ein, wachen gemeinsam auf und sind nur gemeinsam festgehalten: nach dem
        ! Ort des ersten Glieds (clique_first je Gruppe; das zuerst aufgenommene, geht es, das mit dem kleinsten
        ! Platz). clique_stirred ist der Schritt, in dem eine Gruppe zuletzt geweckt wurde oder wach war,
        ! clique_rest die Ruhezeit der Gruppe im laufenden Schritt (das Minimum ihrer Glieder).
        integer, allocatable :: clique(:), clique_first(:), clique_stirred(:)
        real(c_float), allocatable :: clique_rest(:)
        ! Ruhe nach Gruppe (GROUP_STILL): wie lange schon alle Glieder der Gruppe langsam sind (still_time, für
        ! alle Glieder gleich); clique_moved merkt je Gruppe, ob in diesem Schritt eines zu schnell war.
        real(c_float), allocatable :: still_time(:)
        logical, allocatable :: clique_moved(:)
        integer :: clique_members = 0
        ! Wo ein Schlafender liegt (versetzt ihn das Skript, wacht er auf), und seine Berührungen beim Einschlafen:
        ! Sie werden weiter gemeldet, solange er schläft.
        real(c_float), allocatable :: rest_place(:, :)
        integer(int64), allocatable :: rest_keys(:)
        ! Bewohner der beiden Plätze des Schlüssels (occupant_revision): Eine neue Entity auf einem Platz erbt die
        ! ruhende Berührung seines Vorgängers nicht (refresh filtert sie aus).
        integer(int64), allocatable :: rest_occupant(:, :)
        integer :: rest_key_count = 0
        integer :: step_number = 0
        logical :: dirty = .true.
        ! Nur bei ausdrücklicher Einschaltung angelegt; ohne sie bleibt der Löser unverändert.
        type(impact_store), allocatable :: impacts
        ! Arbeitsspeicher
        integer(c_int32_t), allocatable :: candidate_a(:), candidate_b(:)
        integer(c_int32_t), allocatable :: chunk_a(:), chunk_b(:)
        integer :: chunk_found(MAX_CHUNKS) = 0
        integer, allocatable :: color_of(:), color_order(:)
        integer :: color_start(0:MAX_COLORS) = 0
        integer(int64), allocatable :: body_colors(:)
        logical, allocatable :: touched(:)
        integer(int64), allocatable :: pair_keys(:)
        integer :: key_count = 0
        real(c_float), allocatable :: work_x(:), work_y(:), work_z(:), work_r(:), reach(:, :)
        integer, allocatable :: work_id(:)
        ! Strahlen: eigenes dauerhaftes Exemplar des Grobphasengitters (das Paar-Gitter ist nur vorübergehend).
        type(ray_grid) :: rays
        integer :: ray_threshold = RAY_GRID_THRESHOLD, ray_cached_size = -1
        real(c_float), allocatable :: ray_x(:), ray_y(:), ray_z(:), ray_scale(:), ray_half(:, :)
        integer, allocatable :: ray_shapes(:), ray_order(:), ray_slots(:)
        logical, allocatable :: ray_alive(:)
    contains
        procedure :: init
        procedure :: set_body
        procedure :: set_ccd
        procedure :: set_offset
        procedure :: offset_in_world
        procedure :: center_of
        procedure :: enter_centers
        procedure :: leave_centers
        procedure :: set_impacts
        procedure :: set_mesh
        procedure :: guide_mesh
        procedure :: take_tilts
        procedure :: set_character
        procedure :: set_narrow_steps
        procedure :: set_walkable_slope
        procedure :: footing
        procedure :: restore_footing
        procedure :: sleep_state
        procedure :: restore_sleep_state
        procedure :: add_ladder
        procedure :: remove_ladder
        procedure :: set_turning
        procedure :: set_posed
        procedure :: pose_to
        procedure :: move_figure
        procedure :: remember_spin
        procedure :: set_active_area
        procedure :: set_group
        procedure :: apply_impulse
        procedure :: add_vehicle
        procedure :: remove_vehicle
        procedure :: wheel_pose
        procedure :: forward_speed
        procedure :: vehicle_state
        procedure :: restore_vehicle
        procedure :: add_joint
        procedure :: remove_joint
        procedure :: limit_joint
        procedure :: spring_joint
        procedure :: drive_joint
        procedure :: cone_joint
        procedure :: rub_joint
        procedure :: refer_joint
        procedure :: new_occupant
        procedure :: clear
        procedure :: step
        procedure :: raycast
        procedure :: raycast_body
        procedure :: raycast_all
        procedure :: raycast_linear
        procedure :: raycast_all_linear
        procedure :: frame_of
        procedure :: velocity_address
        procedure, private :: refresh
    end type body_world

    ! Fahrzeuge: in bodies_vehicles.f90.
    interface
        module function add_vehicle(self, body) result(id)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: body
            integer :: id
        end function add_vehicle

        module subroutine advance_ccd(self, px, py, pz, scale, alive, h)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: h
        end subroutine advance_ccd

        module subroutine remove_vehicle(self, id)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: id
        end subroutine remove_vehicle

        module subroutine drive_vehicles(self, px, py, pz, scale, alive, h, substep)
            type(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: h
            integer, intent(in) :: substep
        end subroutine drive_vehicles

        module subroutine vehicle_state(self, id, values, count)
            class(body_world), intent(in) :: self
            integer, intent(in) :: id
            real(c_float), intent(out) :: values(VEHICLE_STATE_FLOATS)
            integer, intent(out) :: count
        end subroutine vehicle_state

        module function restore_vehicle(self, id, values) result(ok)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: id
            real(c_float), intent(in) :: values(:)
            logical :: ok
        end function restore_vehicle

        module function forward_speed(self, id) result(speed)
            class(body_world), intent(in) :: self
            integer, intent(in) :: id
            real(c_float) :: speed
        end function forward_speed

        module subroutine wheel_pose(self, id, wheel, center, pose, forward_speed)
            class(body_world), intent(in) :: self
            integer, intent(in) :: id, wheel
            real(c_float), intent(in) :: center(3)
            real(c_float), intent(out) :: pose(3, 4), forward_speed
        end subroutine wheel_pose
    end interface

    ! Gelenke: in bodies_joints.f90.
    interface
        module function add_joint(self, kind, a, b, center_a, center_b, anchor, axis) result(joint)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: kind, a, b
            real(c_float), intent(in) :: center_a(3), center_b(3), anchor(3), axis(3)
            integer :: joint
        end function add_joint

        module subroutine remove_joint(self, joint)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
        end subroutine remove_joint

        module subroutine limit_joint(self, joint, low, high)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: low, high
        end subroutine limit_joint

        module subroutine spring_joint(self, joint, rest, stiffness, damping)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: rest, stiffness, damping
        end subroutine spring_joint

        module subroutine drive_joint(self, joint, speed, torque)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: speed, torque
        end subroutine drive_joint

        module subroutine cone_joint(self, joint, swing, twist, tilt_x, tilt_z)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: swing, twist, tilt_x, tilt_z
        end subroutine cone_joint

        module subroutine rub_joint(self, joint, torque)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: torque
        end subroutine rub_joint

        module subroutine refer_joint(self, joint, relative)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: joint
            real(c_float), intent(in) :: relative(3, 3)
        end subroutine refer_joint

        module subroutine settle_joints(self, px, py, pz, scale)
            type(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: scale(:)
        end subroutine settle_joints

        module subroutine solve_joints(self, scale, pass, ahead, which)
            type(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: scale(:)
            integer, intent(in) :: pass, which
            logical, intent(in) :: ahead
        end subroutine solve_joints

        pure module function connected(self, a, b) result(linked)
            type(body_world), intent(in) :: self
            integer, intent(in) :: a, b
            logical :: linked
        end function connected
    end interface

    ! Berührungen auflösen und Strahlen: in bodies_contacts.f90.
    interface
        module subroutine resolve(self, px, py, pz, scale, candidate, record, prepare)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: scale(:)
            integer, intent(in) :: candidate
            logical, intent(in) :: record, prepare
        end subroutine resolve

        module subroutine observe_impacts(self, px, py, pz, scale, candidates)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: scale(:)
            integer, intent(in) :: candidates
        end subroutine observe_impacts

        module subroutine probe_down(self, px, py, pz, scale, origin, max_distance, found, distance, slope, body, part, source)
            type(body_world), intent(in) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            real(c_float), intent(in) :: origin(3), max_distance
            logical, intent(out) :: found
            real(c_float), intent(out) :: distance, slope
            integer, intent(out), optional :: body, part
        integer, intent(in), optional :: source
        end subroutine probe_down

        module subroutine perch_on_ledge(self, px, py, pz, scale, slot, perched)
            type(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: py(:)
            real(c_float), contiguous, intent(in) :: px(:), pz(:), scale(:)
            integer, intent(in) :: slot
            logical, intent(out) :: perched
        end subroutine perch_on_ledge

        module subroutine find_carriers(self, px, py, pz, scale, dt)
            type(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            real(c_float), intent(in) :: dt
        end subroutine find_carriers

        module function raycast(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, static_only, &
                                solid, among, yaw_values, exclude, visible_only) result(hit)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            integer, intent(in) :: ignore
            logical, intent(in), optional :: static_only, solid
            integer, intent(in), optional :: among(:)
            real(c_float), contiguous, intent(in), optional :: yaw_values(:)
            ! Plätze (ab 1), die diese Anfrage nicht zählt; ohne Angabe bleibt der Weg unverändert.
            integer, intent(in), optional :: exclude(:)
            ! Körper mit query_visible aus (set-body-filter visible=false) übergehen; nur die Skriptstrahlen.
            logical, intent(in), optional :: visible_only
            type(ray_hit) :: hit
        end function raycast

        module subroutine raycast_all(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                      count, static_only, yaw_values, exclude, visible_only)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            integer, intent(in) :: ignore
            type(ray_pass), intent(inout) :: passes(:)
            integer, intent(out) :: count
            logical, intent(in), optional :: static_only
            real(c_float), contiguous, intent(in), optional :: yaw_values(:)
            integer, intent(in), optional :: exclude(:)
            logical, intent(in), optional :: visible_only
        end subroutine raycast_all

        ! Linearer Weg ohne Grobphase (kleine Welten und Fälle, in denen das Gitter nicht gilt).
        module function raycast_linear(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, static_only, &
                                solid, among, exclude, visible_only) result(hit)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            integer, intent(in) :: ignore
            logical, intent(in), optional :: static_only, solid
            integer, intent(in), optional :: among(:)
            integer, intent(in), optional :: exclude(:)
            logical, intent(in), optional :: visible_only
            type(ray_hit) :: hit
        end function raycast_linear

        module subroutine raycast_all_linear(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                      count, static_only, exclude, visible_only)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            integer, intent(in) :: ignore
            type(ray_pass), intent(inout) :: passes(:)
            integer, intent(out) :: count
            logical, intent(in), optional :: static_only
            integer, intent(in), optional :: exclude(:)
            logical, intent(in), optional :: visible_only
        end subroutine raycast_all_linear

        module subroutine raycast_all_filtered(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                      count, static_only, among, exclude, visible_only)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            integer, intent(in) :: ignore
            type(ray_pass), intent(inout) :: passes(:)
            integer, intent(out) :: count
            logical, intent(in), optional :: static_only
            integer, intent(in) :: among(:)
            integer, intent(in), optional :: exclude(:)
            logical, intent(in), optional :: visible_only
        end subroutine raycast_all_filtered

        ! Strahl gegen genau den Körper auf Platz slot (ab 1), mit denselben Formroutinen wie raycast (form_ray,
        ! bei Netzen der Dreiecksbaum). Kein Gitter, keine Trefferliste, keine Weltänderung; die Innenregel und
        ! die Endgrenze sind die von raycast. yaw ist die Drehung der Entity um die Hochachse, wie sie das Skript
        ! gerade über FFI geschrieben hat.
        module function raycast_body(self, px, py, pz, scale, alive, slot, origin, direction, max_distance, yaw) &
            result(hit)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
            logical, contiguous, intent(in) :: alive(:)
            integer, intent(in) :: slot
            real(c_float), intent(in) :: origin(3), direction(3), max_distance
            real(c_float), intent(in), optional :: yaw
            type(ray_hit) :: hit
        end function raycast_body
    end interface

    ! Figur synchron um einen Weg bewegen: in bodies_sweep.f90.
    interface
        module function move_figure(self, px, py, pz, scale, alive, slot, delta, span) result(flags)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: scale(:)
            logical, contiguous, intent(in) :: alive(:)
            integer, intent(in) :: slot
            real(c_float), intent(in) :: delta(3), span
            integer :: flags
        end function move_figure
    end interface

    ! Formversatz: in bodies_offsets.f90.
    interface
        module subroutine set_offset(self, slot, offset)
            class(body_world), intent(inout) :: self
            integer, intent(in) :: slot
            real(c_float), intent(in) :: offset(3)
        end subroutine set_offset

        pure module function offset_in_world(self, slot, yaw, scale) result(shift)
            class(body_world), intent(in) :: self
            integer, intent(in) :: slot
            real(c_float), intent(in) :: yaw, scale
            real(c_float) :: shift(3)
        end function offset_in_world

        pure module function center_of(self, slot, place, yaw, scale) result(center)
            class(body_world), intent(in) :: self
            integer, intent(in) :: slot
            real(c_float), intent(in) :: place(3), yaw, scale
            real(c_float) :: center(3)
        end function center_of

        module subroutine enter_centers(self, px, py, pz, yaw, scale)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: yaw(:), scale(:)
        end subroutine enter_centers

        module subroutine leave_centers(self, px, py, pz, yaw, scale)
            class(body_world), intent(inout) :: self
            real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
            real(c_float), contiguous, intent(in) :: yaw(:), scale(:)
        end subroutine leave_centers
    end interface

contains

    subroutine init(self, capacity, pair_capacity)
        class(body_world), intent(out) :: self
        integer, intent(in) :: capacity, pair_capacity

        allocate(self%chunk_wake((capacity + 63) / 64 + 8, MAX_CHUNKS))
        self%chunk_wake = 0_int64
        allocate(self%triangle_overflow(CANDIDATE_CAPACITY), self%cache_overflow(CANDIDATE_CAPACITY))
        self%triangle_overflow = .false.
        ! Buchführung aus; übernimmt die Überlaufmeldungen des Laufs.
        call self%diagnostics%enable(.false., CANDIDATE_CAPACITY)
        allocate (self%ray_x(capacity), self%ray_y(capacity), self%ray_z(capacity), self%ray_scale(capacity))
        allocate (self%ray_half(3, capacity), self%ray_shapes(capacity), self%ray_alive(capacity))
        allocate (self%ray_order(2 * capacity), self%ray_slots(2 * capacity))
        allocate (self%filters(capacity))
        allocate (self%ccd(capacity), self%ccd_origin(3, capacity), self%ccd_pace(3, capacity), self%ccd_handles(capacity))
        self%ccd = .false.
        self%ccd_handles = 0_c_int32_t
        allocate (self%offset(3, capacity), self%offset_center(3, capacity), self%offset_origin(5, capacity))
        allocate (self%offset_spin(4, capacity), self%offset_kept(capacity), self%offset_slots(capacity))
        allocate (self%offset_spun(capacity), self%shifted(capacity))
        self%offset_spun = .false.
        self%shifted = .false.
        self%offset = 0.0_c_float
        self%offset_kept = .false.
        self%offset_count = 0
        allocate (self%kind(capacity), self%shape(capacity), self%half(3, capacity))
        allocate (self%velocity_x(capacity), self%velocity_y(capacity), self%velocity_z(capacity))
        allocate (self%inverse_mass(capacity), self%bounce(capacity), self%friction(capacity), self%gravity_scale(capacity))
        allocate (self%grounded(capacity), self%dynamic_list(capacity), self%static_list(capacity))
        allocate (self%active_list(capacity), self%asleep(capacity), self%wake(capacity), self%rest_time(capacity))
        self%asleep = .false.
        self%wake = .false.
        self%rest_time = 0.0_c_float
        allocate (self%rest_phase_shift(capacity), self%rest_changed(capacity), self%restore_contacts(capacity))
        self%restore_contacts = .false.
        self%rest_phase_shift = -1_int8
        self%rest_changed = .false.
        self%rest_contacts_dirty = .false.
        allocate (self%held(capacity))
        self%held = .false.
        self%area_on = .false.
        allocate (self%clique(capacity), self%clique_first(capacity), self%clique_stirred(capacity))
        allocate (self%clique_rest(capacity))
        self%clique = 0
        self%clique_first = 0
        self%clique_stirred = -1
        self%clique_rest = 0.0_c_float
        self%clique_members = 0
        allocate (self%still_time(capacity), self%clique_moved(capacity))
        self%still_time = 0.0_c_float
        self%clique_moved = .false.
        allocate (self%rest_place(3, capacity), self%rest_keys(pair_capacity), self%rest_occupant(2, pair_capacity))
        self%rest_place = 0.0_c_float
        self%rest_occupant = 0_int64
        self%rest_key_count = 0
        allocate (self%pair_first(pair_capacity), self%pair_second(pair_capacity))
        allocate (self%candidate_a(CANDIDATE_CAPACITY), self%candidate_b(CANDIDATE_CAPACITY))
        allocate (self%color_of(CANDIDATE_CAPACITY), self%color_order(CANDIDATE_CAPACITY), self%touched(CANDIDATE_CAPACITY))
        allocate (self%body_colors(capacity))
        allocate (self%chunk_a(STATIC_PER_BODY * capacity), self%chunk_b(STATIC_PER_BODY * capacity))
        allocate (self%pair_keys(MAX_SUBSTEPS * pair_capacity))
        allocate (self%work_x(capacity), self%work_y(capacity), self%work_z(capacity), self%work_r(capacity))
        allocate (self%work_id(capacity), self%reach(3, capacity))
        self%reach = 0.0_c_float
        self%kind = BODY_NONE
        self%shape = SHAPE_SPHERE
        self%half = 0.0_c_float
        self%velocity_x = 0.0_c_float
        self%velocity_y = 0.0_c_float
        self%velocity_z = 0.0_c_float
        self%inverse_mass = 1.0_c_float
        self%bounce = 0.0_c_float
        self%friction = 0.5_c_float
        self%gravity_scale = 1.0_c_float
        allocate (self%friction_combine(capacity))
        self%friction_combine = FRICTION_GEOMETRIC
        allocate (self%speed_cap(capacity), self%spin_cap(capacity), self%inertia_scale(capacity))
        allocate (self%inertia_floor(capacity))
        self%inertia_floor = 0.0_c_float
        allocate (self%drag(capacity), self%spin_drag(capacity))
        self%drag = 0.0_c_float
        self%spin_drag = DEFAULT_SPIN_DRAG
        self%speed_cap = 0.0_c_float
        self%spin_cap = 0.0_c_float
        self%inertia_scale = 1.0_c_float
        allocate (self%surface(capacity), self%ground_surface(capacity), self%ground_part(capacity), self%ground_body(capacity))
        self%surface = 0
        allocate (self%body_revision(capacity), self%ground_revision(capacity))
        self%body_revision = 0_int64
        self%ground_revision = -1_int64
        allocate (self%occupant_revision(capacity))
        self%occupant_revision = 0_int64
        self%ground_part = 0
        self%ground_body = 0
        self%ground_surface = 0
        allocate (self%rolls(capacity), self%spin(4, capacity), self%angular(3, capacity))
        allocate (self%previous_spin(4, capacity))
        allocate (self%mesh_index(capacity), self%meshes(8), self%character(capacity), self%was_grounded(capacity))
        allocate (self%step_height(capacity), self%walk_cosine(capacity), self%narrow_steps(capacity))
        self%narrow_steps = .false.
        allocate (self%slope_override(capacity))
        self%slope_override = NO_SLOPE
        self%mesh_index = 0
        self%mesh_count = 0
        allocate (self%led_meshes(8))
        self%led_mesh_count = 0
        self%character = .false.
        self%was_grounded = .false.
        allocate (self%carrier(capacity), self%carrier_occupant(capacity), self%carrier_level(capacity))
        allocate (self%carrier_anchor(3, capacity), self%carrier_origin(3, capacity))
        allocate (self%carrier_origin_valid(capacity), self%carrier_saved(capacity))
        allocate (self%guided_yaw(capacity), self%guided_spin(capacity), self%guided_yaw_step(capacity))
        allocate (self%carrier_pace(3, capacity), self%carrier_base(capacity), self%carrier_flight(capacity))
        self%carrier = 0
        self%carrier_occupant = 0_int64
        self%carrier_level = 0.0_c_float
        self%carrier_anchor = 0.0_c_float
        self%carrier_origin = 0.0_c_float
        self%carrier_origin_valid = .false.
        self%carrier_saved = .false.
        self%guided_yaw = 0.0_c_float
        self%guided_spin = 0.0_c_float
        self%guided_yaw_step = -1
        self%carrier_pace = 0.0_c_float
        self%carrier_base = 0
        self%carrier_flight = .false.
        allocate (self%ladder_low(3, 8), self%ladder_high(3, 8), self%climbing(capacity))
        self%ladder_count = 0
        self%climbing = .false.
        allocate (self%yaw(capacity), self%pitch(capacity), self%roll(capacity))
        self%yaw = 0.0_c_float
        self%pitch = 0.0_c_float
        self%roll = 0.0_c_float
        self%step_height = 0.0_c_float
        self%walk_cosine = GROUND_NORMAL
        self%grounded = .false.
        allocate (self%supported(capacity), self%restless(capacity), self%wind_share(capacity))
        self%wind_share = 0.0_c_float
        self%supported = .false.
        self%restless = .false.
        self%rolls = .false.
        allocate (self%turns(capacity))
        self%turns = .false.
        allocate (self%posed(capacity), self%posed_pending(capacity), self%posed_target(7, capacity))
        allocate (self%posed_from(7, capacity), self%posed_to(7, capacity), self%posed_turn(3, capacity))
        self%posed = .false.
        self%posed_pending = .false.
        self%posed_target = 0.0_c_float
        self%posed_count = 0
        self%sweep_slot = 0
        self%sweep_flags = 0
        allocate (self%late(capacity), self%held_up(capacity), self%root(capacity))
        self%late = .false.
        allocate (self%joint_kind(JOINT_CAPACITY), self%joint_a(JOINT_CAPACITY), self%joint_b(JOINT_CAPACITY))
        allocate (self%joint_at_a(3, JOINT_CAPACITY), self%joint_at_b(3, JOINT_CAPACITY))
        allocate (self%joint_axis_a(3, JOINT_CAPACITY), self%joint_axis_b(3, JOINT_CAPACITY), self%jointed(capacity))
        self%joint_kind = JOINT_NONE
        allocate (self%vehicles(MAX_VEHICLES), self%rides(capacity))
        self%vehicle_count = 0
        self%rides = .false.
        allocate (self%joint_low(JOINT_CAPACITY), self%joint_high(JOINT_CAPACITY))
        allocate (self%joint_rest(JOINT_CAPACITY), self%joint_stiffness(JOINT_CAPACITY), self%joint_damping(JOINT_CAPACITY))
        allocate (self%joint_speed(JOINT_CAPACITY), self%joint_torque(JOINT_CAPACITY))
        self%joint_stiffness = 0.0_c_float
        self%joint_damping = 0.0_c_float
        self%joint_torque = 0.0_c_float
        allocate (self%joint_mark_a(3, JOINT_CAPACITY), self%joint_mark_b(3, JOINT_CAPACITY))
        allocate (self%joint_cone_b(3, JOINT_CAPACITY), self%joint_swing(JOINT_CAPACITY), self%joint_friction(JOINT_CAPACITY))
        allocate (self%joint_mark_c(3, JOINT_CAPACITY))
        allocate (self%joint_kept(3, JOINT_CAPACITY), self%joint_kept_turn(3, JOINT_CAPACITY))
        allocate (self%joint_kept_limit(3, JOINT_CAPACITY), self%joint_rub(3, JOINT_CAPACITY))
        allocate (self%joint_frame(3, 3, 8, JOINT_CAPACITY))
        self%joint_frame = 0.0_c_float
        self%joint_friction = 0.0_c_float
        self%joint_kept = 0.0_c_float
        self%joint_kept_turn = 0.0_c_float
        self%joint_kept_limit = 0.0_c_float
        self%joint_rub = 0.0_c_float
        self%joint_kept_h = 0.0_c_float
        allocate (self%kept_count(KEPT_CONTACTS), self%kept_points(3, MAX_POINTS, KEPT_CONTACTS))
        allocate (self%kept_normal(3, KEPT_CONTACTS), self%kept_depths(MAX_POINTS, KEPT_CONTACTS))
        allocate (self%kept_a(3, KEPT_CONTACTS), self%kept_b(3, KEPT_CONTACTS))
        self%kept_count = 0
        allocate (self%kept_pushed(MAX_POINTS, KEPT_CONTACTS), self%kept_rubbed(3, MAX_POINTS, KEPT_CONTACTS))
        allocate (self%kept_goal(MAX_POINTS, KEPT_CONTACTS))
        allocate (self%remembered_key(0:REMEMBERED - 1), self%remembered_count(0:REMEMBERED - 1))
        allocate (self%remembered_pushed(MAX_POINTS, 0:REMEMBERED - 1), self%remembered_normal(3, 0:REMEMBERED - 1))
        allocate (self%remembered_occupant(2, 0:REMEMBERED - 1))
        self%remembered_key = -1_int64
        self%remembered_occupant = 0_int64
        self%any_turning = .false.
        self%joint_count = 0
        self%jointed = .false.
        self%spin = 0.0_c_float
        self%spin(4, :) = 1.0_c_float
        self%previous_spin = self%spin
        self%angular = 0.0_c_float
    end subroutine init

    ! Macht den Platz slot zu einem Körper mit Masse 1 und ohne Bewegung. half sind die halben Kantenlängen (bei
    ! einer Kugel dreimal der Radius).
    subroutine set_body(self, slot, shape, half, dynamic)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot, shape
        real(c_float), intent(in) :: half(3)
        logical, intent(in) :: dynamic

        call self%clear(slot)
        self%kind(slot) = merge(BODY_DYNAMIC, BODY_STATIC, dynamic)
        self%shape(slot) = shape
        self%half(:, slot) = max(half, 1.0e-4_c_float)
    end subroutine set_body

    ! Macht den Platz slot zu einem unbeweglichen Körper aus den Dreiecken positions (3, Anzahl) und indices (je drei,
    ! ab 0), mit transform in die Welt gebracht. Das Netz bleibt, wo es beim Anlegen stand.
    subroutine set_mesh(self, slot, positions, indices, transform, parts, prepared)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: positions(:, :), transform(4, 4)
        integer(c_int32_t), intent(in) :: indices(:)
        integer(c_int32_t), intent(in), optional :: parts(:)

        type(prepared_mesh_tree), intent(in), optional :: prepared
        type(triangle_mesh), allocatable :: larger(:)
        integer :: i, index

        call self%clear(slot)
        ! Einen geleerten Eintrag wiederverwenden, sonst hinten anfügen.
        index = 0
        do i = 1, self%mesh_count
            if (self%meshes(i)%triangle_count() == 0) then
                index = i
                exit
            end if
        end do
        if (index == 0) then
            if (self%mesh_count == size(self%meshes)) then
                allocate (larger(2 * size(self%meshes)))
                do i=1,self%mesh_count
                    call self%meshes(i)%move_to(larger(i))
                end do
                call move_alloc(larger, self%meshes)
            end if
            self%mesh_count = self%mesh_count + 1
            index = self%mesh_count
        end if
        call self%meshes(index)%build(positions, indices, transform, parts=parts, prepared=prepared)
        if (self%meshes(index)%triangle_count() == 0) return
        self%kind(slot) = BODY_STATIC
        self%shape(slot) = SHAPE_MESH
        self%mesh_index(slot) = index
    end subroutine set_mesh

    ! Macht den unbeweglichen Netz-Körper auf dem Platz slot zu einem geführten: Sein Netz geht von da
    ! an mit der Entity mit, die am Ort place steht, um yaw um die Hochachse, um pitch um x und um roll um z gedreht
    ! (fehlen beide, 0), mit der Größe factor (so wie das Netz eben angelegt wurde). Er ist dann beweglich und ohne
    ! Masse wie ein geführter Quader: Das Skript bewegt ihn über Geschwindigkeit und Drehung, er schiebt, was im Weg
    ! ist, und hält für nichts an. Er folgt jeder Drehung der Entity (yaw, pitch und roll setzt der
    ! Aufrufer vor jedem Schritt und Strahl, pitch und roll mit take_tilts). half wird der größte Abstand der
    ! Dreiecke vom Ort je Achse im Raum des Körpers. Liefert, ob es ein solcher Körper ist.
    function guide_mesh(self, slot, place, yaw, factor, pitch, roll) result(ok)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), yaw, factor
        real(c_float), intent(in), optional :: pitch, roll
        logical :: ok

        integer, allocatable :: more(:)
        real(c_float) :: extent(3)
        integer :: net

        ok = .false.
        if (slot < 1 .or. slot > size(self%kind)) return
        if (self%kind(slot) /= BODY_STATIC .or. self%shape(slot) /= SHAPE_MESH) return
        net = self%mesh_index(slot)
        if (net <= 0) return
        call self%meshes(net)%guide(place, yaw, factor, extent, pitch, roll)
        if (.not. self%meshes(net)%guided()) return
        self%kind(slot) = BODY_DYNAMIC
        self%inverse_mass(slot) = 0.0_c_float
        self%half(:, slot) = max(extent, 1.0e-4_c_float)
        self%yaw(slot) = yaw
        self%pitch(slot) = 0.0_c_float
        self%roll(slot) = 0.0_c_float
        if (present(pitch)) self%pitch(slot) = pitch
        if (present(roll)) self%roll(slot) = roll
        if (self%led_mesh_count == size(self%led_meshes)) then
            allocate (more(2 * size(self%led_meshes)))
            more(:self%led_mesh_count) = self%led_meshes(:self%led_mesh_count)
            call move_alloc(more, self%led_meshes)
        end if
        self%led_mesh_count = self%led_mesh_count + 1
        self%led_meshes(self%led_mesh_count) = slot
        self%dirty = .true.
        self%ray_cached_size = -1
        ok = .true.
    end function guide_mesh

    ! Stellt die Dreiecke der geführten Netze in die Welt, wo ihre Entities jetzt stehen (siehe led_meshes). Seriell;
    ! nur geänderte Lagen kosten etwas. Danach gilt der Stand des Strahlgitters nicht mehr: Sein Mittelpunkt eines
    ! Netzes kommt aus dessen Rahmen, der sich auch mit der Drehung allein ändert.
    subroutine follow_meshes(self, px, py, pz, scale)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)

        integer :: k, slot

        do k = 1, self%led_mesh_count
            slot = self%led_meshes(k)
            if (slot > size(px)) cycle
            ! Ohne Masse, auch wenn ein Skript oder ein Abzug etwas anderes setzt: Ein Netz hat keine Trägheit.
            self%inverse_mass(slot) = 0.0_c_float
            associate (net => self%meshes(self%mesh_index(slot)))
                call net%place([px(slot), py(slot), pz(slot)], self%yaw(slot), scale(slot), self%pitch(slot), &
                               self%roll(slot))
                if (net%moving) self%ray_cached_size = -1
            end associate
        end do
    end subroutine follow_meshes

    ! Übernimmt für die geführten Netze die Drehung ihrer Entities um x (rx) und um z (rz), Felder je Platz ab 1. Nur
    ! ihre Plätze werden gelesen; die Drehung um die Hochachse kommt wie für alle über yaw.
    subroutine take_tilts(self, rx, rz)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: rx(:), rz(:)

        integer :: k, slot

        do k = 1, self%led_mesh_count
            slot = self%led_meshes(k)
            if (slot > size(rx) .or. slot > size(rz)) cycle
            self%pitch(slot) = rx(slot)
            self%roll(slot) = rz(slot)
        end do
    end subroutine take_tilts

    ! Macht aus einem beweglichen Körper (am besten einer Kapsel) eine Spielfigur: Sie steigt Stufen bis step_height
    ! und steht auf Boden bis zur Neigung max_slope (im Bogenmaß) fest, ohne zu rutschen; Steileres ist Wand.
    subroutine set_character(self, slot, step_height, max_slope)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: step_height, max_slope

        if (self%kind(slot) /= BODY_DYNAMIC .or. self%shape(slot) == SHAPE_MESH) return
        if (.not. self%character(slot)) self%character_count = self%character_count + 1
        self%character(slot) = .true.
        ! Eine Spielfigur dreht nicht frei.
        if (self%turns(slot)) call self%set_turning(slot, .false., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        self%step_height(slot) = max(step_height, 0.0_c_float)
        self%walk_cosine(slot) = cos(min(max(max_slope, 0.0_c_float), 1.5_c_float))
        self%bounce(slot) = 0.0_c_float
        self%friction(slot) = 0.0_c_float
    end subroutine set_character

    ! Schaltet für eine Spielfigur die Stufen ein, deren Trittfläche schmaler als ihre Kapsel sein darf. Bleibt
    ! über set_character hinweg bestehen; clear nimmt sie weg. Ohne diesen Aufruf läuft der gewöhnliche Weg.
    subroutine set_narrow_steps(self, slot, narrow)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: narrow

        if (.not. self%character(slot)) return
        self%narrow_steps(slot) = narrow
    end subroutine set_narrow_steps

    ! Auf dem Körper slot stehen Spielfiguren bis zur Neigung angle (Bogenmaß, höchstens 1,5), auch wenn ihre
    ! eigene Grenze flacher ist (eine steile Treppe); angle 0 oder weniger nimmt das zurück. Steilere eigene Grenzen
    ! der Figur gelten weiter (nur erhöhen, wie Unreals Modus „Increase“). Für jede Art von Körper.
    subroutine set_walkable_slope(self, slot, angle)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: angle

        if (angle > 0.0_c_float) then
            self%slope_override(slot) = cos(min(angle, 1.5_c_float))
        else
            self%slope_override(slot) = NO_SLOPE
        end if
    end subroutine set_walkable_slope

    ! Was die Welt je beweglichem Körper von Schritt zu Schritt mitführt und was nicht aus Ort und Tempo folgt, als
    ! Bits (FOOTING_*): ob er auf etwas steht (grounded, das lesen Skripte; der nächste Teilschritt macht daraus
    ! was_grounded, wovon das Einrasten nach unten und das Steigen auf Stufen abhängen), ob er klettert (wer die
    ! Leiter verlässt, verliert sein Tempo nach oben), ob ihn ein geführter Körper trägt (der versetzt ihn im
    ! nächsten Teilschritt um seinen Weg) und ob er aufliegt (Rollwiderstand frei drehender Körper). Dazu gehört
    ! ground_surface. Für den Abzug einer Entity (api_snapshot): Ohne diesen Stand zählte eine Spielfigur nach dem
    ! Laden einen Schritt lang als in der Luft, und eine Figur auf einem Aufzug blieb einen Teilschritt zurück.
    ! Wer step, move_range oder apply_contact etwas Neues je Körper mitführen lässt, nimmt es hier auf.
    pure function footing(self, slot) result(flags)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        integer :: flags

        flags = 0
        if (self%kind(slot) /= BODY_DYNAMIC) return
        if (self%grounded(slot)) flags = flags + FOOTING_GROUNDED
        if (self%was_grounded(slot)) flags = flags + FOOTING_WAS_GROUNDED
        if (self%climbing(slot)) flags = flags + FOOTING_CLIMBING
        ! -1 heißt: ein Träger ist gemeint, aber noch nicht gesucht (restore_footing); ein Platz mit anderem Bewohner
        ! trägt nicht mehr (new_occupant).
        if (self%carrier(slot) < 0) then
            flags = flags + FOOTING_CARRIED
        else if (self%carrier(slot) > 0) then
            if (self%carrier_occupant(slot) == self%occupant_revision(self%carrier(slot))) &
                flags = flags + FOOTING_CARRIED
        end if
        if (self%supported(slot)) flags = flags + FOOTING_SUPPORTED
        ! Trägertempo: die Figur hat einen Träger verlassen und ist seither in der Luft (release_carrier).
        if (self%carrier_flight(slot)) flags = flags + FOOTING_FLIGHT
    end function footing

    ! Setzt den Bodenstand eines beweglichen Körpers aus den Bits von footing und dem Untergrund, auf dem er stand.
    ! Unbewegliche Körper und Bits außerhalb des Bekannten bleiben ohne Wirkung. Klettern und Träger gelten nur für
    ! Spielfiguren. Den Träger nennt der Stand nicht (ein Abzug kennt keine fremde Entity): Der nächste Schritt sucht
    ! ihn unter den geführten Körpern, die die Figur dann berührt (find_carriers), also erst, wenn alles
    ! zurückgesetzt ist, was zum selben Spielstand gehört.
    subroutine restore_footing(self, slot, flags, surface)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot, flags, surface

        if (self%kind(slot) /= BODY_DYNAMIC) return
        if (flags < 0 .or. flags >= 2 * FOOTING_FLIGHT) return
        self%grounded(slot) = iand(flags, FOOTING_GROUNDED) /= 0
        self%was_grounded(slot) = iand(flags, FOOTING_WAS_GROUNDED) /= 0
        self%supported(slot) = iand(flags, FOOTING_SUPPORTED) /= 0
        self%ground_part(slot) = 0
        self%ground_body(slot) = 0
        self%ground_surface(slot) = surface
        self%climbing(slot) = self%character(slot) .and. iand(flags, FOOTING_CLIMBING) /= 0
        self%carrier(slot) = 0
        self%carrier_occupant(slot) = 0_int64
        self%carrier_origin_valid(slot) = .false.
        self%carrier_saved(slot) = .false.
        self%carrier_pace(:, slot) = 0.0_c_float
        self%carrier_base(slot) = 0
        self%carrier_flight(slot) = self%character(slot) .and. iand(flags, FOOTING_FLIGHT) /= 0
        if (self%character(slot) .and. iand(flags, FOOTING_CARRIED) /= 0) then
            self%carrier(slot) = -1
            self%seek_carriers = .true.
        end if
    end subroutine restore_footing

    ! Fassung, Bits (schläft, soll geweckt werden), Ruhezeiten, Ruheort und Phase der nächsten Auflageprüfung.
    pure function sleep_state(self, slot) result(saved)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: saved(SLEEP_STATE_SIZE)
        integer :: flags, turn_of

        saved = 0.0_c_float
        if (.not. can_sleep(self, slot)) return
        flags = merge(1, 0, self%asleep(slot)) + merge(2, 0, self%wake(slot))
        turn_of = merge(self%clique(slot), slot, self%clique(slot) > 0)
        saved = [1.0_c_float, real(flags, c_float), self%rest_time(slot), self%still_time(slot), &
                 self%rest_place(:, slot), real(rest_phase(self, slot, turn_of), c_float)]
    end function sleep_state

    logical function restore_sleep_state(self, slot, saved) result(ok)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: saved(SLEEP_STATE_SIZE)
        integer :: flags, phase

        ok = .false.
        if (.not. can_sleep(self, slot)) return
        if (.not. all(ieee_is_finite(saved))) return
        if (saved(1) /= 1.0_c_float .or. saved(2) < 0.0_c_float .or. saved(2) > 3.0_c_float) return
        if (any(saved(3:4) < 0.0_c_float) .or. any(saved(3:4) > 1.0e6_c_float)) return
        if (saved(8) < 0.0_c_float .or. saved(8) >= RECHECK_STEPS) return
        flags = int(saved(2))
        phase = int(saved(8))
        if (real(flags, c_float) /= saved(2) .or. real(phase, c_float) /= saved(8)) return
        self%rest_phase_shift(slot) = int(modulo(phase - modulo(self%step_number, RECHECK_STEPS), RECHECK_STEPS), int8)
        self%asleep(slot) = btest(flags, 0)
        self%restore_contacts(slot) = self%asleep(slot)
        self%wake(slot) = btest(flags, 1)
        self%rest_time(slot) = saved(3)
        self%still_time(slot) = saved(4)
        self%rest_place(:, slot) = saved(5:7)
        ! Kontakte des bisherigen Stands gehören nicht zur geladenen Lage.
        if (self%rest_key_count > 0) then
            self%rest_changed(slot) = .true.
            self%rest_contacts_dirty = .true.
        end if
        self%dirty = .true.
        ok = .true.
    end function restore_sleep_state

    pure logical function can_sleep(self, slot)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot

        can_sleep = self%kind(slot) == BODY_DYNAMIC .and. self%inverse_mass(slot) > 0.0_c_float .and. &
                    .not. self%character(slot) .and. .not. self%rides(slot) .and. self%sleep_enabled
    end function can_sleep

    pure integer function rest_phase(self, slot, turn_of) result(phase)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot, turn_of
        integer :: shift

        shift = int(self%rest_phase_shift(slot))
        if (shift < 0) shift = turn_of
        phase = modulo(modulo(self%step_number, RECHECK_STEPS) + shift, RECHECK_STEPS)
    end function rest_phase

    ! Legt eine Leiter an: den Quader von low bis high (Weltkoordinaten). Liefert ihre Nummer ab 1.
    function add_ladder(self, low, high) result(ladder)
        class(body_world), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer :: ladder

        real(c_float), allocatable :: more_low(:, :), more_high(:, :)

        ! Den Platz einer entfernten Leiter wiederverwenden.
        do ladder = 1, self%ladder_count
            if (any(self%ladder_high(:, ladder) < self%ladder_low(:, ladder))) exit
        end do
        if (ladder > self%ladder_count) then
            if (self%ladder_count == size(self%ladder_low, 2)) then
                allocate (more_low(3, 2 * self%ladder_count), more_high(3, 2 * self%ladder_count))
                more_low(:, :self%ladder_count) = self%ladder_low
                more_high(:, :self%ladder_count) = self%ladder_high
                call move_alloc(more_low, self%ladder_low)
                call move_alloc(more_high, self%ladder_high)
            end if
            self%ladder_count = self%ladder_count + 1
            ladder = self%ladder_count
        end if
        self%ladder_low(:, ladder) = min(low, high)
        self%ladder_high(:, ladder) = max(low, high)
    end function add_ladder

    ! Entfernt die Leiter mit dieser Nummer; eine, die es nicht gibt, bleibt unbeachtet.
    subroutine remove_ladder(self, ladder)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: ladder

        if (ladder < 1 .or. ladder > self%ladder_count) return
        self%ladder_low(:, ladder) = 1.0_c_float
        self%ladder_high(:, ladder) = -1.0_c_float
    end subroutine remove_ladder

    ! Zu Beginn jedes Schritts der Spiellogik, vor step: merkt sich die Lage aller beweglichen Körper als früheren
    ! Stand, zwischen dem und dem neuen das Bild liegt (wie remember der Entities für Ort und Drehwinkel).
    subroutine remember_spin(self)
        class(body_world), intent(inout) :: self

        integer :: listed, slot

        do listed = 1, self%dynamic_count
            slot = self%dynamic_list(listed)
            self%previous_spin(:, slot) = self%spin(:, slot)
        end do
    end subroutine remember_spin

    ! Lässt einen beweglichen Quader, eine Kugel oder eine Kapsel frei drehen (oder nicht mehr). orientation ist die
    ! Lage zu Beginn als Quaternion (x, y, z, w); die Strecke einer Kapsel liegt entlang ihrer y-Achse. Spielfiguren
    ! bleiben aufrecht: Für sie gilt der Wunsch nicht.
    subroutine set_turning(self, slot, turning, orientation)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: turning
        real(c_float), intent(in) :: orientation(4)

        if (self%kind(slot) /= BODY_DYNAMIC) return
        self%turns(slot) = turning .and. .not. self%character(slot)
        if (self%turns(slot)) self%any_turning = .true.
        self%spin(:, slot) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (self%turns(slot) .and. norm2(orientation) > 1.0e-6_c_float) then
            self%spin(:, slot) = orientation / norm2(orientation)
        end if
        self%previous_spin(:, slot) = self%spin(:, slot)
        self%angular(:, slot) = 0.0_c_float
        self%wake(slot) = .true.
        ! Wer nicht mehr frei dreht, folgt auch keinen Posezielen mehr.
        if (self%posed(slot) .and. .not. self%turns(slot)) call self%set_posed(slot, .false.)
    end subroutine set_turning

    ! Schaltet den Betrieb mit Posezielen für den Platz ein oder aus. Ein: nur für einen beweglichen Quader, eine
    ! Kugel oder Kapsel ohne Masse, die frei dreht (set_turning davor) und keine Spielfigur ist; Ort, Lage und Tempo
    ! bleiben. Aus: Ein ausstehendes Ziel entfällt, Ort, Lage und das Tempo des letzten Schritts bleiben (set_mass mit
    ! Masse macht ihn so wieder frei beweglich an der erreichten Pose).
    subroutine set_posed(self, slot, on)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: on

        if (slot < 1 .or. slot > size(self%kind)) return
        if (on) then
            if (self%posed(slot)) return
            if (self%kind(slot) /= BODY_DYNAMIC .or. self%inverse_mass(slot) > 0.0_c_float) return
            if (self%character(slot) .or. .not. self%turns(slot) .or. self%shape(slot) == SHAPE_MESH) return
            self%posed(slot) = .true.
            self%posed_count = self%posed_count + 1
        else
            if (.not. self%posed(slot)) return
            self%posed(slot) = .false.
            self%posed_count = self%posed_count - 1
            ! apply_rigid setzt diese Marken auch für ihn; frei beweglich gelten sie erst ab dem nächsten Schritt.
            self%grounded(slot) = .false.
            self%supported(slot) = .false.
            self%restless(slot) = .false.
        end if
        self%posed_pending(slot) = .false.
        self%wake(slot) = .true.
        self%ray_cached_size = -1
    end subroutine set_posed

    ! Setzt das Ziel eines Körpers mit Posezielen: place ist der Ort der Entity, orientation die Lage (x, y, z, w,
    ! wird normiert). Das letzte Ziel vor einem Schritt gilt. Liefert, ob es angenommen wurde.
    function pose_to(self, slot, place, orientation) result(ok)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), orientation(4)
        logical :: ok

        real(c_float) :: length

        ok = .false.
        if (slot < 1 .or. slot > size(self%kind)) return
        if (.not. self%posed(slot)) return
        length = norm2(orientation)
        if (.not. (length > 1.0e-6_c_float .and. length < huge(length))) return
        if (.not. all(abs(place) < huge(length))) return
        self%posed_target(1:3, slot) = place
        self%posed_target(4:7, slot) = orientation / length
        self%posed_pending(slot) = .true.
        ok = .true.
    end function pose_to

    ! Zu Beginn eines Schritts der Länge dt: Jeder wache Körper mit Posezielen bekommt seinen Weg (posed_from,
    ! posed_to) und das Tempo, das ihn in dt dorthin bringt: geradlinig zur Mitte, die das Ziel ergibt, und gleichmäßig
    ! drehend auf kürzestem Weg zur Ziellage. Ohne neues Ziel steht er (Tempo und Drehung 0). px, py, pz sind die Orte
    ! des Schritts (bei Formversatz die Mitten), yaw die Hochachse der Entity.
    subroutine aim_posed(self, px, py, pz, scale, dt)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        real(c_float), intent(in) :: dt

        real(c_float) :: q(4), d(4), v(3), half_angle, length, c, s
        integer :: k, slot

        do k = 1, self%active_count
            slot = self%active_list(k)
            if (.not. self%posed(slot)) cycle
            self%posed_from(1:3, slot) = [px(slot), py(slot), pz(slot)]
            self%posed_from(4:7, slot) = self%spin(:, slot)
            self%posed_to(:, slot) = self%posed_from(:, slot)
            self%posed_turn(:, slot) = 0.0_c_float
            if (self%posed_pending(slot)) then
                q = self%posed_target(4:7, slot)
                self%posed_to(4:7, slot) = q
                self%posed_to(1:3, slot) = self%posed_target(1:3, slot)
                if (self%shifted(slot)) then
                    ! Die Mitte zur Ziellage, wie offset_in_world sie mit dieser Lage rechnet.
                    v = scale(slot) * self%offset(:, slot)
                    c = cos(self%yaw(slot))
                    s = sin(self%yaw(slot))
                    self%posed_to(1:3, slot) = self%posed_to(1:3, slot) &
                                               + matmul(rotation_matrix(q), [c * v(1) + s * v(3), v(2), -s * v(1) + c * v(3)])
                end if
                ! Drehung von der jetzigen zur Ziellage: d = q mal konjugiert spin (d wirkt nach spin, wie turn),
                ! auf kürzestem Weg (w nicht negativ).
                associate (p => self%spin(:, slot))
                    d = [p(4) * q(1:3) - q(4) * p(1:3) - cross_product(q(1:3), p(1:3)), q(4) * p(4) + dot_product(q(1:3), p(1:3))]
                end associate
                if (d(4) < 0.0_c_float) d = -d
                length = norm2(d(1:3))
                if (length > 1.0e-12_c_float) then
                    half_angle = atan2(length, d(4))
                    self%posed_turn(:, slot) = d(1:3) * (2.0_c_float * half_angle / length)
                end if
                self%posed_pending(slot) = .false.
            end if
            self%velocity_x(slot) = (self%posed_to(1, slot) - self%posed_from(1, slot)) / dt
            self%velocity_y(slot) = (self%posed_to(2, slot) - self%posed_from(2, slot)) / dt
            self%velocity_z(slot) = (self%posed_to(3, slot) - self%posed_from(3, slot)) / dt
            self%angular(:, slot) = self%posed_turn(:, slot) / dt
        end do
    end subroutine aim_posed

    ! Vor dem Bewegen des Teilschritts part von parts: stellt die Körper mit Posezielen auf ihren Anteil des Wegs.
    ! Im letzten Teilschritt stehen sie bitgenau auf Mitte und Lage des Ziels. Seriell; nur ihre eigenen Felder.
    subroutine place_posed(self, px, py, pz, part, parts)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        integer, intent(in) :: part, parts

        real(c_float) :: share, q(4)
        integer :: k, slot

        share = real(part, c_float) / real(parts, c_float)
        do k = 1, self%active_count
            slot = self%active_list(k)
            if (.not. self%posed(slot)) cycle
            if (part >= parts) then
                px(slot) = self%posed_to(1, slot)
                py(slot) = self%posed_to(2, slot)
                pz(slot) = self%posed_to(3, slot)
                self%spin(:, slot) = self%posed_to(4:7, slot)
            else
                px(slot) = self%posed_from(1, slot) + (self%posed_to(1, slot) - self%posed_from(1, slot)) * share
                py(slot) = self%posed_from(2, slot) + (self%posed_to(2, slot) - self%posed_from(2, slot)) * share
                pz(slot) = self%posed_from(3, slot) + (self%posed_to(3, slot) - self%posed_from(3, slot)) * share
                q = self%posed_from(4:7, slot)
                call turn(q, self%posed_turn(:, slot) * share)
                self%spin(:, slot) = q
            end if
        end do
    end subroutine place_posed

    ! Was die Berührung mit der Normalen normal (vom Körper a weg) und der Tiefe depth für einen Weg von
    ! move_figure meldet: nur, was wirklich blockiert (eingedrungen, oder auf Tuchfühlung und der Weg führt hinein, wie
    ! NxController und CollisionFlags); Boden (begehbar) nichts, das sagt grounded; eine Decke, so flach wie begehbarer
    ! Boden, SWEEP_UP; alles andere SWEEP_SIDE.
    pure function sweep_touch(self, a, b, normal, depth) result(flags)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        real(c_float), intent(in) :: normal(3), depth
        integer :: flags

        flags = 0
        if (depth <= 0.0_c_float) then
            if (depth <= -SLOP) return
            if (self%velocity_x(a) * normal(1) + self%velocity_y(a) * normal(2) + self%velocity_z(a) * normal(3) &
                <= 0.0_c_float) return
        end if
        if (-normal(2) >= merge(walk_limit(self, a, b), GROUND_NORMAL, self%character(a))) return
        flags = SWEEP_SIDE
        if (normal(2) >= merge(self%walk_cosine(a), GROUND_NORMAL, self%character(a))) flags = SWEEP_UP
    end function sweep_touch

    ! Kosinus der steilsten Neigung, auf der die Spielfigur a auf dem Körper b steht: ihre eigene Grenze, steiler,
    ! wenn b eine eigene hat (slope_override). Ohne eigene Grenze (NO_SLOPE) oder ohne Körper (b 0) Bit für Bit
    ! walk_cosine(a).
    pure function walk_limit(self, a, b) result(limit)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        real(c_float) :: limit

        limit = self%walk_cosine(a)
        if (b < 1 .or. b > size(self%slope_override)) return
        limit = min(limit, self%slope_override(b))
    end function walk_limit

    ! Setzt den aktiven Bereich (Grundriss von low bis high, x und z); liegt high nicht über low, gibt es keinen, und
    ! alle beweglichen Körper gelten wieder. Wirkt ab dem nächsten Schritt.
    subroutine set_active_area(self, low, high)
        class(body_world), intent(inout) :: self
        real(c_float), intent(in) :: low(2), high(2)

        self%area_on = all(high > low)
        self%area_low = low
        self%area_high = high
        if (.not. self%area_on) self%held = .false.
    end subroutine set_active_area

    ! Nimmt den Körper auf dem Platz slot in die Gruppe group auf (1 bis zur Zahl der Plätze) oder mit 0 aus seiner
    ! Gruppe heraus; eine Nummer außerhalb gilt als 0. Das erste Glied einer Gruppe ist das zuerst aufgenommene.
    ! Die Gruppe wacht dabei auf.
    subroutine set_group(self, slot, group)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot, group

        integer :: wanted, former, other

        if (self%kind(slot) == BODY_NONE) return
        wanted = group
        if (wanted < 1 .or. wanted > size(self%clique_first)) wanted = 0
        former = self%clique(slot)
        if (former == wanted) return
        if (former > 0) then
            self%clique(slot) = 0
            self%clique_members = self%clique_members - 1
            ! Ging das erste Glied, rückt das mit dem kleinsten Platz nach; die Verbliebenen wachen auf.
            if (self%clique_first(former) == slot) self%clique_first(former) = 0
            do other = 1, size(self%clique)
                if (self%clique(other) /= former) cycle
                if (self%clique_first(former) == 0) self%clique_first(former) = other
                self%wake(other) = .true.
            end do
        end if
        self%still_time(slot) = 0.0_c_float
        if (wanted > 0) then
            self%clique(slot) = wanted
            self%clique_members = self%clique_members + 1
            ! Eine Gruppe, deren erstes Glied es nicht mehr gibt, beginnt neu.
            other = self%clique_first(wanted)
            if (other > 0) then
                if (self%clique(other) /= wanted) other = 0
            end if
            if (other == 0) self%clique_first(wanted) = slot
        end if
        self%wake(slot) = .true.
    end subroutine set_group

    ! Ein Stoß (Masse mal Geschwindigkeit) am Punkt point der Welt; center ist der Ort des Körpers, size seine
    ! Skalierung. Greift er neben der Mitte an, dreht sich ein frei drehender Körper.
    subroutine apply_impulse(self, slot, center, size, impulse, point)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: center(3), size, impulse(3), point(3)

        if (self%kind(slot) /= BODY_DYNAMIC .or. self%inverse_mass(slot) <= 0.0_c_float) return
        self%velocity_x(slot) = self%velocity_x(slot) + impulse(1) * self%inverse_mass(slot)
        self%velocity_y(slot) = self%velocity_y(slot) + impulse(2) * self%inverse_mass(slot)
        self%velocity_z(slot) = self%velocity_z(slot) + impulse(3) * self%inverse_mass(slot)
        if (rigid(self, slot)) then
            self%angular(:, slot) = self%angular(:, slot) + spin_change(inverse_inertia(self, slot, size), &
                                    orientation(self, slot), cross_product(point - center, impulse))
        end if
        self%wake(slot) = .true.
    end subroutine apply_impulse

    ! Ob der Körper frei dreht: ein Quader, eine Kugel oder eine Kapsel mit Masse, die keine Spielfigur ist.
    pure function rigid(self, slot) result(free)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        logical :: free

        ! Ein Körper mit Posezielen dreht frei ohne Masse (posed); seine Trägheit ist dann unendlich.
        free = self%turns(slot) .and. self%kind(slot) == BODY_DYNAMIC &
               .and. (self%inverse_mass(slot) > 0.0_c_float .or. self%posed(slot)) &
               .and. .not. self%character(slot) .and. self%shape(slot) /= SHAPE_MESH
    end function rigid

    ! Regel für die Reibung des Paars a, b: die höhere der beiden (Produkt vor Mittel vor geometrischem Mittel),
    ! unabhängig von der Reihenfolge. Mit einer Spielfigur gilt immer das geometrische Mittel: Ihre Reibung ist 0
    ! (set_character), das Mittel gäbe ihr sonst an jedem Körper mit dieser Regel Halt.
    pure function friction_rule(self, a, b) result(rule)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        integer :: rule

        rule = max(self%friction_combine(a), self%friction_combine(b))
        if (self%character(a) .or. self%character(b)) rule = FRICTION_GEOMETRIC
    end function friction_rule

    ! Reibwert eines Kontakts zwischen a und b nach friction_rule. Das geometrische Mittel ist derselbe Ausdruck
    ! wie an den Aufrufstellen: ohne Regel bitgleich.
    pure function combined_friction(self, a, b) result(grip)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        real(c_float) :: grip

        select case (friction_rule(self, a, b))
        case (FRICTION_MULTIPLY)
            grip = self%friction(a) * self%friction(b)
        case (FRICTION_AVERAGE)
            grip = 0.5_c_float * (self%friction(a) + self%friction(b))
        case default
            grip = sqrt(self%friction(a) * self%friction(b))
        end select
    end function combined_friction

    ! Dasselbe in doppelter Genauigkeit für den CCD-Weg, der dort erst umwandelt, dann rechnet.
    pure function combined_friction_wide(self, a, b) result(grip)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        real(real64) :: grip

        select case (friction_rule(self, a, b))
        case (FRICTION_MULTIPLY)
            grip = real(self%friction(a), real64) * real(self%friction(b), real64)
        case (FRICTION_AVERAGE)
            grip = 0.5_real64 * (real(self%friction(a), real64) + real(self%friction(b), real64))
        case default
            grip = sqrt(real(self%friction(a), real64) * real(self%friction(b), real64))
        end select
    end function combined_friction_wide

    ! Richtung der Strecke einer Kapsel in der Welt: die y-Achse ihrer Lage, ohne freie Drehung senkrecht.
    pure function capsule_axis(self, slot) result(axis)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: axis(3)

        real(c_float) :: axes(3, 3)

        axis = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        if (.not. rigid(self, slot)) return
        axes = rotation_matrix(self%spin(:, slot))
        axis = axes(:, 2)
    end function capsule_axis

    ! Lage des Körpers als Matrix, deren Spalten seine Achsen in der Welt sind: bei frei drehenden aus spin, bei
    ! Quadern, die stillstehen oder geführt werden, die Drehung um die Hochachse, sonst keine.
    pure function orientation(self, slot) result(axes)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: axes(3, 3)

        real(c_float) :: angle

        if (rigid(self, slot)) then
            axes = rotation_matrix(self%spin(:, slot))
            return
        end if
        angle = turned(self, slot)
        axes = reshape([cos(angle), 0.0_c_float, -sin(angle), 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                        sin(angle), 0.0_c_float, cos(angle)], [3, 3])
    end function orientation

    ! Kehrwerte der Trägheit um die drei Achsen des Körpers (Quader, Kugel oder Kapsel) mit der Skalierung size.
    pure function inverse_inertia(self, slot, size) result(inverse)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: size
        real(c_float) :: inverse(3)

        real(c_float) :: h(3), r, l, tube, caps, around, tumbling

        h = self%half(:, slot) * size
        if (self%shape(slot) == SHAPE_SPHERE) then
            inverse = 2.5_c_float * self%inverse_mass(slot) / h(1)**2
        else if (self%shape(slot) == SHAPE_CAPSULE) then
            ! Ein Zylinder der Länge l mit zwei Halbkugeln, die Masse nach dem Rauminhalt verteilt (tube und caps
            ! sind die Anteile): um die eigene Achse (y) und quer dazu durch die Mitte.
            r = h(1)
            l = 2.0_c_float * h(2)
            tube = l / (l + 4.0_c_float * r / 3.0_c_float)
            caps = 1.0_c_float - tube
            around = tube * 0.5_c_float * r**2 + caps * 0.4_c_float * r**2
            tumbling = tube * (l**2 / 12.0_c_float + 0.25_c_float * r**2) &
                       + caps * (0.4_c_float * r**2 + 0.25_c_float * l**2 + 0.375_c_float * l * r)
            inverse = self%inverse_mass(slot) / [tumbling, around, tumbling]
        else
            inverse = 3.0_c_float * self%inverse_mass(slot) / [h(2)**2 + h(3)**2, h(1)**2 + h(3)**2, h(1)**2 + h(2)**2]
        end if
        if (self%inertia_floor(slot) > 0.0_c_float) inverse = min(inverse, minval(inverse) / self%inertia_floor(slot))
        inverse = inverse / self%inertia_scale(slot)
    end function inverse_inertia

    ! Kehrwert der Trägheit des Körpers in der Welt, als Matrix: mal Drehstoß ergibt die Änderung der
    ! Drehgeschwindigkeit.
    pure function world_inertia(self, slot, size) result(inertia)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: size
        real(c_float) :: inertia(3, 3)

        real(c_float) :: inverse(3), axes(3, 3)
        integer :: i, j

        inverse = inverse_inertia(self, slot, size)
        if (self%shape(slot) == SHAPE_SPHERE) then
            inertia = 0.0_c_float
            do i = 1, 3
                inertia(i, i) = inverse(1)
            end do
            return
        end if
        axes = rotation_matrix(self%spin(:, slot))
        do j = 1, 3
            do i = 1, 3
                inertia(i, j) = axes(i, 1) * inverse(1) * axes(j, 1) + axes(i, 2) * inverse(2) * axes(j, 2) &
                                + axes(i, 3) * inverse(3) * axes(j, 3)
            end do
        end do
    end function world_inertia

    ! Änderung der Drehgeschwindigkeit durch einen Drehstoß torque (in der Welt), für einen Körper mit der Lage axes
    ! und den Kehrwerten inverse seiner Trägheit.
    pure function spin_change(inverse, axes, torque) result(change)
        real(c_float), intent(in) :: inverse(3), axes(3, 3), torque(3)
        real(c_float) :: change(3)

        change = matmul(axes, inverse * matmul(transpose(axes), torque))
    end function spin_change

    ! Der achsenparallele Rahmen des Körpers auf dem Platz slot in der Welt; place ist der Ort seiner Entity, size
    ! ihre Skalierung. Ein leeres Netz hat einen leeren Rahmen (low über high).
    pure subroutine frame_of(self, slot, place, size, low, high)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), size
        real(c_float), intent(out) :: low(3), high(3)

        real(c_float) :: extent(3)

        if (self%shape(slot) == SHAPE_MESH) then
            call self%meshes(self%mesh_index(slot))%frame(low, high)
        else
            extent = bounds_of(self, slot, size)
            low = place - extent
            high = place + extent
        end if
    end subroutine frame_of

    ! Halbe Ausdehnung des Körpers je Achse der Welt, auch wenn er gedreht ist.
    pure function bounds_of(self, slot, size) result(extent)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: size
        real(c_float) :: extent(3)

        if (rigid(self, slot) .and. self%shape(slot) == SHAPE_BOX) then
            ! Knapp bemessen: Ein zu großer Rahmen belegte die Plätze für Paare mit Nachbarn, die er gar nicht berührt.
            extent = matmul(abs(rotation_matrix(self%spin(:, slot))), self%half(:, slot) * size)
        else if (rigid(self, slot) .and. self%shape(slot) == SHAPE_CAPSULE) then
            ! Ebenso knapp: die Strecke entlang ihrer Richtung und ringsum der Radius.
            extent = abs(capsule_axis(self, slot)) * self%half(2, slot) * size + self%half(1, slot) * size
        else
            extent = hull(extent_of(self, slot, size), turned(self, slot))
        end if
    end function bounds_of

    ! Halbe Ausdehnung des Körpers auf dem Platz slot je Achse, mit der Skalierung size seiner Entity.
    pure function extent_of(self, slot, size) result(extent)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: size
        real(c_float) :: extent(3)

        extent = self%half(:, slot) * size
        if (self%shape(slot) == SHAPE_CAPSULE) extent(2) = extent(2) + extent(1)
    end function extent_of

    ! Ob der Körper auf dem Platz an der Stelle (x, y, z) auf einer Leiter steht (siehe ladder_low).
    pure function on_ladder(self, slot, x, y, z, size) result(on)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y, z, size
        logical :: on

        real(c_float) :: foot
        integer :: ladder

        on = .false.
        foot = y - self%half(2, slot) * size
        if (self%shape(slot) == SHAPE_CAPSULE) foot = foot - self%half(1, slot) * size
        do ladder = 1, self%ladder_count
            associate (low => self%ladder_low(:, ladder), high => self%ladder_high(:, ladder))
                if (x < low(1) .or. x > high(1) .or. z < low(3) .or. z > high(3)) cycle
                if (foot < low(2) - LADDER_FOOT .or. foot >= high(2)) cycle
            end associate
            on = .true.
            return
        end do
    end function on_ladder

    ! Freiwillige translatorische CCD; alle Arbeitsfelder gehören bereits der Welt.
    subroutine set_ccd(self, slot, on)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: on
        if (slot < 1 .or. slot > size(self%kind)) return
        if (self%kind(slot) == BODY_NONE) return
        if (self%ccd(slot) .eqv. on) return
        if (self%ccd(slot)) self%ccd_count = self%ccd_count - 1
        self%ccd(slot) = on
        if (on) self%ccd_count = self%ccd_count + 1
        self%wake(slot) = .true.
    end subroutine set_ccd

    ! Freiwillige Beobachtung: Der Vorrat entsteht beim Einschalten und bleibt bis init erhalten.
    subroutine set_impacts(self, slot, minimum)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: minimum

        if (slot < 1 .or. slot > size(self%kind)) return
        if (.not. allocated(self%impacts)) then
            if (minimum < 0.0_c_float) return
            allocate (self%impacts)
            call self%impacts%init(size(self%kind))
        end if
        call self%impacts%configure(slot, minimum)
    end subroutine set_impacts

    ! Der Platz bekommt eine andere Entity (angelegt oder entfernt; api_spawn und retire_entity rufen das). Was noch
    ! seinen Vorgänger nennt (ruhende Berührungen, gemerkter Druck, Träger einer Figur), gilt danach nicht mehr.
    ! O(1) je Anlegen oder Entfernen; die Prüfung kostet je Schritt einen Vergleich pro bewegtem Körper (refresh),
    ! nicht je Entfernen einen Lauf über die Tabellen. Ein Neuanlegen des Körpers für dieselbe Entity (set_body) zählt
    ! nicht: Dort bleiben Träger und gemerkter Druck, wie sie waren.
    subroutine new_occupant(self, slot)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot

        if (slot < 1) return
        if (slot > size(self%occupant_revision)) return
        self%occupant_revision(slot) = self%occupant_revision(slot) + 1_int64
    end subroutine new_occupant

    ! Der Platz ist danach kein Körper mehr; auch beim Anlegen und Entfernen einer Entity aufzurufen.
    subroutine clear(self, slot)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: joint

        self%body_revision(slot) = self%body_revision(slot) + 1_int64
        if (allocated(self%impacts)) call self%impacts%forget(slot)
        ! Ein Fahrzeug mit diesem Aufbau geht mit ihm.
        if (self%rides(slot)) then
            do joint = 1, self%vehicle_count
                if (self%vehicles(joint)%used .and. self%vehicles(joint)%body == slot) call self%remove_vehicle(joint)
            end do
        end if
        ! Der Platz verlässt seine Gruppe.
        if (self%clique(slot) /= 0) call self%set_group(slot, 0)
        ! Gelenke des Platzes gehen mit ihm.
        if (self%jointed(slot)) then
            do joint = 1, self%joint_count
                if (self%joint_kind(joint) == JOINT_NONE) cycle
                if (self%joint_a(joint) == slot .or. self%joint_b(joint) == slot) call self%remove_joint(joint)
            end do
        end if
        if (self%ccd(slot)) self%ccd_count = self%ccd_count - 1
        self%ccd(slot) = .false.
        ! Der Versatz gehört zur Form: Wer sie neu anlegt, setzt ihn neu (wie Masse und Reibung).
        if (any(self%offset(:, slot) /= 0.0_c_float)) call self%set_offset(slot, [0.0_c_float, 0.0_c_float, 0.0_c_float])
        self%filters(slot) = body_filter()
        self%kind(slot) = BODY_NONE
        self%velocity_x(slot) = 0.0_c_float
        self%velocity_y(slot) = 0.0_c_float
        self%velocity_z(slot) = 0.0_c_float
        self%inverse_mass(slot) = 1.0_c_float
        self%bounce(slot) = 0.0_c_float
        self%friction(slot) = 0.5_c_float
        self%friction_combine(slot) = FRICTION_GEOMETRIC
        self%gravity_scale(slot) = 1.0_c_float
        self%speed_cap(slot) = 0.0_c_float
        self%spin_cap(slot) = 0.0_c_float
        self%inertia_scale(slot) = 1.0_c_float
        self%inertia_floor(slot) = 0.0_c_float
        self%drag(slot) = 0.0_c_float
        self%spin_drag(slot) = DEFAULT_SPIN_DRAG
        self%grounded(slot) = .false.
        self%supported(slot) = .false.
        self%wind_share(slot) = 0.0_c_float
        self%rolls(slot) = .false.
        if (self%posed(slot)) call self%set_posed(slot, .false.)
        self%posed_pending(slot) = .false.
        self%turns(slot) = .false.
        self%late(slot) = .false.
        if (self%character(slot)) self%character_count = self%character_count - 1
        self%character(slot) = .false.
        self%narrow_steps(slot) = .false.
        self%slope_override(slot) = NO_SLOPE
        self%was_grounded(slot) = .false.
        self%carrier(slot) = 0
        self%carrier_occupant(slot) = 0_int64
        self%carrier_origin_valid(slot) = .false.
        self%carrier_saved(slot) = .false.
        self%carrier_pace(:, slot) = 0.0_c_float
        self%carrier_base(slot) = 0
        self%carrier_flight(slot) = .false.
        self%guided_spin(slot) = 0.0_c_float
        self%guided_yaw_step(slot) = -1
        self%climbing(slot) = .false.
        self%surface(slot) = 0
        self%ground_part(slot) = 0
        self%ground_body(slot) = 0
        self%ground_surface(slot) = 0
        self%asleep(slot) = .false.
        self%wake(slot) = .false.
        self%held(slot) = .false.
        self%rest_time(slot) = 0.0_c_float
        self%rest_place(:, slot) = 0.0_c_float
        self%rest_phase_shift(slot) = -1_int8
        self%restore_contacts(slot) = .false.
        self%rest_changed(slot) = .false.
        ! Ein geführtes Netz verlässt die Liste (in der Folge der übrigen).
        if (self%led_mesh_count > 0) then
            do joint = 1, self%led_mesh_count
                if (self%led_meshes(joint) /= slot) cycle
                self%led_meshes(joint:self%led_mesh_count - 1) = self%led_meshes(joint + 1:self%led_mesh_count)
                self%led_mesh_count = self%led_mesh_count - 1
                exit
            end do
        end if
        ! Das Netz des Platzes wird geleert; sein Eintrag bleibt bis zum nächsten Netz ungenutzt.
        if (self%mesh_index(slot) > 0) self%meshes(self%mesh_index(slot)) = triangle_mesh()
        self%mesh_index(slot) = 0
        self%spin(:, slot) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        self%previous_spin(:, slot) = self%spin(:, slot)
        self%angular(:, slot) = 0.0_c_float
        self%dirty = .true.
        self%ray_cached_size = -1
    end subroutine clear

    ! Adresse eines Geschwindigkeits-Arrays für Skripte: 0, 1, 2 für x, y, z.
    function velocity_address(self, component) result(address)
        class(body_world), intent(in), target :: self
        integer, intent(in) :: component
        type(c_ptr) :: address

        select case (component)
        case (0); address = c_loc(self%velocity_x)
        case (1); address = c_loc(self%velocity_y)
        case (2); address = c_loc(self%velocity_z)
        case default; address = c_null_ptr
        end select
    end function velocity_address

    ! Stellt die Listen der beweglichen und unbeweglichen Körper unter den lebenden Entities neu zusammen. Schlafende
    ! werden geweckt, wenn sie angestoßen wurden, eine Geschwindigkeit bekommen haben oder mit dem Nachsehen an der
    ! Reihe sind; die übrigen zählen in diesem Schritt als unbewegliche Hindernisse.
    subroutine refresh(self, alive, px, py, pz, for_step)
        class(body_world), intent(inout) :: self
        logical, intent(in) :: alive(:)
        real(c_float), intent(in) :: px(:), py(:), pz(:)

        logical, optional, intent(in) :: for_step
        integer :: i, kept, first, second, group, lead, turn_of
        logical :: stirred, rebuilding

        rebuilding = .false.
        if (present(for_step)) rebuilding = for_step

        ! Gruppen wachen gemeinsam auf: Ist ein Glied wach oder hat es einen Grund aufzuwachen, gilt das für alle.
        ! Festgehaltene Gruppen weckt nichts.
        if (self%clique_members > 0) then
            do i = 1, size(alive)
                group = self%clique(i)
                if (group == 0) cycle
                if (.not. alive(i) .or. self%kind(i) /= BODY_DYNAMIC) cycle
                lead = leader(self, i, alive)
                if (outside(self, px(lead), pz(lead))) cycle
                stirred = .not. self%asleep(i)
                if (.not. stirred) stirred = roused(self, i, group, px(i), py(i), pz(i))
                if (stirred) self%clique_stirred(group) = self%step_number
            end do
        end if

        self%dynamic_count = 0
        self%static_count = 0
        self%active_count = 0
        do i = 1, size(alive)
            if (.not. alive(i)) cycle
            ! Ein Träger gilt nur, solange sein Platz noch denselben Bewohner hat (new_occupant) und einen Körper;
            ! sonst führe die Figur einen Teilschritt mit dem Tempo eines fremden Körpers mit.
            if (self%carrier(i) > 0) then
                if (self%kind(self%carrier(i)) == BODY_NONE .or. &
                    self%carrier_occupant(i) /= self%occupant_revision(self%carrier(i))) then
                    self%carrier(i) = 0
                    self%carrier_occupant(i) = 0_int64
                end if
            end if
            select case (self%kind(i))
            case (BODY_DYNAMIC)
                self%dynamic_count = self%dynamic_count + 1
                self%dynamic_list(self%dynamic_count) = i
                ! Eine Gruppe ist ganz oder gar nicht festgehalten: nach dem Ort ihres ersten Glieds.
                group = self%clique(i)
                lead = i
                turn_of = i
                if (group > 0) then
                    lead = leader(self, i, alive)
                    turn_of = group
                end if
                self%held(i) = outside(self, px(lead), pz(lead))
                if (self%held(i)) then
                    ! Festgehalten: ein Hindernis wie ein Schlafender, das nichts weckt.
                    self%wake(i) = .false.
                    self%static_count = self%static_count + 1
                    self%static_list(self%static_count) = i
                    cycle
                end if
                if (self%asleep(i)) then
                    stirred = roused(self, i, turn_of, px(i), py(i), pz(i))
                    if (group > 0) then
                        if (self%clique_stirred(group) == self%step_number) stirred = .true.
                    end if
                    if (stirred) then
                        self%asleep(i) = .false.
                        ! Liegt er noch ruhig, schläft er nach wenigen Schritten wieder ein.
                        self%rest_time(i) = SLEEP_AFTER - RECHECK_TIME
                        if (group > 0) self%still_time(i) = min(self%still_time(i), GROUP_STILL - RECHECK_TIME)
                        self%restore_contacts(i) = .false.
                    else if (rebuilding .and. self%restore_contacts(i)) then
                        ! Im ersten Schritt nach dem Laden die Auflage prüfen. Bei unveränderter Auflage
                        ! reicht die gespeicherte Ruhezeit am Schrittende zum sofortigen Einschlafen.
                        self%asleep(i) = .false.
                    end if
                else
                    ! Der Weckschritt (ohne Schwerkraft, restore_contacts) gilt nur für den einen Schritt, in dem ein
                    ! geladener Schläfer hier wach wird; endete er nicht über die Ruhe am Ende von step (Schlaf aus,
                    ! hängend fortgedriftet), endet er hier.
                    self%restore_contacts(i) = .false.
                end if
                self%wake(i) = .false.
                if (self%asleep(i)) then
                    self%static_count = self%static_count + 1
                    self%static_list(self%static_count) = i
                else
                    self%active_count = self%active_count + 1
                    self%active_list(self%active_count) = i
                end if
            case (BODY_STATIC)
                self%static_count = self%static_count + 1
                self%static_list(self%static_count) = i
            end select
        end do
        ! Von den gemerkten Berührungen Schlafender bleiben die, an denen noch ein Schlafender beteiligt ist, deren
        ! beide Körper es noch gibt und deren Plätze noch dieselben Bewohner haben (new_occupant): Ein im selben
        ! Schritt neu besetzter Platz erbte sonst die Berührung seines Vorgängers.
        kept = 0
        do i = 1, self%rest_key_count
            first = int(self%rest_keys(i) / 2_int64**32) + 1
            second = int(modulo(self%rest_keys(i), 2_int64**32)) + 1
            if (self%kind(first) == BODY_NONE .or. self%kind(second) == BODY_NONE) cycle
            if (.not. (alive(first) .and. alive(second))) cycle
            if (.not. (self%asleep(first) .or. self%asleep(second) .or. self%held(first) .or. self%held(second))) cycle
            if (self%rest_occupant(1, i) /= self%occupant_revision(first)) cycle
            if (self%rest_occupant(2, i) /= self%occupant_revision(second)) cycle
            if (self%rest_contacts_dirty) then
                if (self%rest_changed(first) .or. self%rest_changed(second)) cycle
            end if
            kept = kept + 1
            self%rest_keys(kept) = self%rest_keys(i)
            self%rest_occupant(:, kept) = self%rest_occupant(:, i)
        end do
        self%rest_key_count = kept
        if (self%rest_contacts_dirty) then
            self%rest_changed = .false.
            self%rest_contacts_dirty = .false.
        end if
        self%dirty = .false.
        self%ray_cached_size = -1
    end subroutine refresh

    ! Ob ein Schlafender aufwachen soll: angestoßen, vom Skript bewegt oder versetzt, oder mit dem Nachsehen an der
    ! Reihe (turn_of verschiebt den Zeitpunkt: der Platz, bei Gliedern einer Gruppe deren Nummer, damit alle
    ! zugleich nachsehen).
    pure function roused(self, slot, turn_of, x, y, z) result(awake)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot, turn_of
        real(c_float), intent(in) :: x, y, z
        logical :: awake

        awake = self%wake(slot) .or. rest_phase(self, slot, turn_of) == 0 &
                .or. any([x, y, z] /= self%rest_place(:, slot)) &
                .or. self%velocity_x(slot)**2 + self%velocity_y(slot)**2 + self%velocity_z(slot)**2 > SLEEP_SPEED**2 &
                .or. (self%turns(slot) .and. any(self%angular(:, slot) /= 0.0_c_float))
    end function roused

    ! Der Platz, dessen Ort über das Festhalten der Gruppe von slot entscheidet: ihr erstes Glied, wenn es das noch
    ! gibt, sonst slot selbst.
    pure function leader(self, slot, alive) result(lead)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        logical, intent(in) :: alive(:)
        integer :: lead

        lead = self%clique_first(self%clique(slot))
        if (lead < 1) then
            lead = slot
        else if (.not. alive(lead) .or. self%clique(lead) /= self%clique(slot)) then
            lead = slot
        end if
    end function leader

    ! Rückt alle beweglichen Körper um dt Sekunden vor und löst Durchdringungen auf. px, py, pz sind die Orte aller
    ! Entities, scale ihre Skalierung, alive, ob es sie gibt.
    subroutine step(self, px, py, pz, scale, alive, dt, handles)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: dt
        integer(c_int32_t), contiguous, optional, intent(in) :: handles(:)

        real(c_float) :: h
        logical :: output_overflow
        real(real64) :: phase_started
        integer :: substeps, s, k, candidates, iteration, c, nd, chunks, chunk, low, high, colors, first_pair, pairs, round
        integer :: dropped_static

        if (allocated(self%impacts)) call self%impacts%begin_step()
        if (self%diagnostics%enabled) then
            call self%diagnostics%reset()
            phase_started = diagnostic_clock()
        end if
        if (self%ccd_count > 0) then
            do k = 1, size(alive)
                self%ccd_handles(k) = int(k, c_int32_t)
            end do
            if (present(handles)) self%ccd_handles(:size(alive)) = handles
        end if
        self%step_number = self%step_number + 1
        call self%refresh(alive, px, py, pz, for_step=dt > 0.0_c_float)
        ! Geführte Netze stehen, wo ihre Entities zwischen den Schritten hingestellt oder gedreht wurden.
        if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)
        self%pair_count = 0
        self%key_count = 0
        nd = self%active_count
        if (self%diagnostics%enabled) then
            call self%diagnostics%elapsed(1, phase_started)
            self%diagnostics%active = nd
            do k = 1, size(alive)
                if (.not. alive(k)) cycle
                if (self%kind(k) == BODY_STATIC) self%diagnostics%fixed = self%diagnostics%fixed + 1
                if (self%kind(k) /= BODY_DYNAMIC) cycle
                if (self%held(k)) then
                    self%diagnostics%held = self%diagnostics%held + 1
                else if (self%asleep(k)) then
                    self%diagnostics%sleeping = self%diagnostics%sleeping + 1
                end if
            end do
        end if
        if (dt <= 0.0_c_float) return
        call prepare_carriers(self, px, py, pz, scale, dt, nd)
        ! Nach dem Laden eines Abzugs: die Träger der Spielfiguren wiederfinden, bevor sich etwas bewegt.
        if (self%seek_carriers) call find_carriers(self, px, py, pz, scale, dt)
        ! Körper mit Posezielen bekommen den Weg dieses Schritts.
        if (self%posed_count > 0) call aim_posed(self, px, py, pz, scale, dt)
        ! Der Rahmen alles Unbeweglichen und Schlafenden, einmal je Schritt: Die Paarsuche fragt ihn für jeden
        ! wachen Körper ab.
        do k = 1, self%static_count
            c = self%static_list(k)
            if (self%shape(c) /= SHAPE_MESH) self%reach(:, c) = bounds_of(self, c, scale(c))
        end do

        substeps = min(MAX_SUBSTEPS, max(1, ceiling(dt / SUBSTEP - 1.0e-3_c_float)))
        h = dt / real(substeps, c_float)
        self%step_h = h
        ! Ohne wache Körper bleibt nur, die Berührungen der Schlafenden zu melden.
        if (nd == 0) substeps = 0
        if (self%diagnostics%enabled) self%diagnostics%counters(DIAG_SUBSTEPS) = substeps
        do s = 1, substeps
            if (self%diagnostics%enabled) phase_started = diagnostic_clock()
            ! Fahrzeuge zuerst: Federn, Antrieb und Reifen ändern die Geschwindigkeit ihres Aufbaus.
            if (self%vehicle_count > 0) call drive_vehicles(self, px, py, pz, scale, alive, h, s)
            if (self%diagnostics%enabled) then
                call self%diagnostics%elapsed(2, phase_started)
                phase_started = diagnostic_clock()
            end if
            ! Gelenke vor dem Bewegen: Erst bringt der Durchgang 0 für alle auf, was sie im vorigen Teilschritt
            ! getragen haben, dann lösen sie mit der Schwerkraft, die gleich dazukommt, an der Lage, von der aus
            ! bewegt wird (siehe den Kopf von bodies_joints). Das gilt nicht für Verbünde, die aufliegen
            ! (mark_late): Sie bewegen sich mit der Geschwindigkeit vom Ende des vorigen Teilschritts, und ihre
            ! Gelenke lösen erst nach dem Bewegen.
            if (self%joint_count > 0) then
                call mark_late(self)
                do iteration = 0, JOINT_ROUNDS
                    call solve_joints(self, scale, iteration, .true., JOINTS_EARLY)
                end do
            end if
            if (self%diagnostics%enabled) then
                call self%diagnostics%elapsed(3, phase_started)
                phase_started = diagnostic_clock()
            end if
            ! Wer getragen wird, fährt um den Weg seines Trägers mit. Dessen Tempo wird hier vorab bestimmt, nicht
            ! beim Bewegen gelesen: Dort hinge es an der Folge der Plätze und an der Zahl der Threads, ob der Träger
            ! seine Dämpfung und Tempogrenze schon hinter sich hat.
            if (self%any_carried) then
                self%any_carried = .false.
                do k = 1, nd
                    c = self%active_list(k)
                    if (self%carrier(c) > 0) &
                        self%carrier_pace(:, c) = carrier_pace_of(self, c, self%carrier(c), h, scale(self%carrier(c)))
                end do
            end if
            ! Körper mit Posezielen stehen auf ihrem Anteil des Wegs, bevor sich die übrigen bewegen.
            if (self%posed_count > 0) call place_posed(self, px, py, pz, s, substeps)
            ! Bewegen: jeder Körper für sich, in Stücken auf mehreren Kernen.
            chunks = chunk_count(nd, BODIES_PER_THREAD)
            !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
            do chunk = 1, chunks
                call chunk_range(nd, chunks, chunk, low, high)
                call move_range(self, px, py, pz, scale, low, high, h)
            end do
            if (self%ccd_count > 0) call advance_ccd(self, px, py, pz, scale, alive, h)
            ! Geführte Netze gehen den Weg ihres Teilschritts mit, bevor Paare gesucht und aufgelöst werden.
            if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)

            if (self%diagnostics%enabled) then
                call self%diagnostics%elapsed(4, phase_started)
                phase_started = diagnostic_clock()
            end if
            ! Mögliche Paare unter den beweglichen Körpern über ihre Hüllkugeln (die Suche verteilt sich selbst), dann
            ! jeder bewegliche gegen jeden unbeweglichen, dessen Ausdehnung er überlappt. Auch hier sammelt jedes
            ! Stück für sich, und die Listen werden in fester Reihenfolge aneinandergehängt: Das Ergebnis hängt
            ! nicht von der Zahl der Threads ab.
            call sphere_contacts(self%work_x(:nd), self%work_y(:nd), self%work_z(:nd), self%work_r(:nd), &
                                 self%work_id(:nd), self%candidate_a, self%candidate_b, candidates, output_overflow, &
                                 "Körperpaare")
            if (output_overflow) call self%diagnostics%overflow(LIMIT_CANDIDATES)
            if (self%diagnostics%enabled) then
                if (candidates == size(self%candidate_a)) self%diagnostics%full(LIMIT_CANDIDATES) = &
                    self%diagnostics%full(LIMIT_CANDIDATES) + 1_int64
                self%diagnostics%counters(DIAG_DYNAMIC) = self%diagnostics%counters(DIAG_DYNAMIC) + candidates
                call self%diagnostics%elapsed(5, phase_started)
                phase_started = diagnostic_clock()
            end if
            if (self%static_count > 0) then
                chunks = chunk_count(nd * self%static_count, STATIC_TESTS_PER_THREAD)
                dropped_static = 0
                chunks = min(chunks, nd, MAX_CHUNKS)
                self%chunk_found(:chunks) = 0
                !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
                do chunk = 1, chunks
                    call chunk_range(nd, chunks, chunk, low, high)
                    call static_range(self, px, py, pz, scale, low, high, self%chunk_found(chunk), chunk)
                end do
                do chunk = 1, chunks
                    call chunk_range(nd, chunks, chunk, low, high)
                    ! Wecken nach Bereichs- und Platzfolge, niemals aus dem parallelen Kern.
                    do c = 1, self%static_count
                        k = self%static_list(c)
                        if (btest(self%chunk_wake((k - 1) / 64 + 1, chunk), modulo(k - 1, 64))) self%wake(k) = .true.
                    end do
                    if (self%diagnostics%enabled) self%diagnostics%full(LIMIT_STATIC) = &
                        self%diagnostics%full(LIMIT_STATIC) + int(self%chunk_static_full(chunk), int64)
                    call self%diagnostics%overflow(LIMIT_STATIC, self%chunk_static_overflow(chunk))
                    call limit_miss("Unbewegliche Kontaktkandidaten", self%chunk_static_overflow(chunk), STATIC_PER_BODY)
                    k = min(self%chunk_found(chunk), size(self%candidate_a) - candidates)
                    dropped_static = dropped_static + self%chunk_found(chunk) - k
                    if (self%diagnostics%enabled) self%diagnostics%counters(DIAG_STATIC) = &
                        self%diagnostics%counters(DIAG_STATIC) + k
                    c = (low - 1) * STATIC_PER_BODY
                    self%candidate_a(candidates + 1:candidates + k) = self%chunk_a(c + 1:c + k)
                    self%candidate_b(candidates + 1:candidates + k) = self%chunk_b(c + 1:c + k)
                    candidates = candidates + k
                end do
                if (dropped_static > 0) call self%diagnostics%overflow(LIMIT_CANDIDATES)
                call limit_miss("Körperpaare", dropped_static, size(self%candidate_a))
            end if

            if (self%diagnostics%enabled) then
                call self%diagnostics%elapsed(6, phase_started)
                if (candidates >= KEPT_CONTACTS) self%diagnostics%full(LIMIT_CACHE) = &
                    self%diagnostics%full(LIMIT_CACHE) + 1_int64
                self%diagnostics%pairs(:candidates) = contact_sample()
            end if
            self%triangle_overflow(:candidates) = .false.
            self%cache_overflow(:candidates) = .false.
            if (self%collect_carriers) then
                if (allocated(self%carrier_contacts)) then
                    if (size(self%carrier_contacts) < candidates) deallocate (self%carrier_contacts)
                end if
                if (.not. allocated(self%carrier_contacts)) allocate (self%carrier_contacts(candidates))
                self%carrier_contacts(:candidates)%figure = 0
            end if
            ! Auflösen: Die Paare werden in Gruppen geteilt, in denen kein beweglicher Körper zweimal vorkommt. Die
            ! Paare einer Gruppe stören einander nicht und laufen auf mehreren Kernen; die Gruppen folgen
            ! nacheinander. Die Einteilung hängt nur von den Paaren ab, nicht von der Zahl der Threads.
            ! Eigener lesender Durchgang vor jedem mitgebrachten Druck und jedem Impuls.
            ! Seriell in der festen Kandidatenfolge, ohne den Zustand des Lösers zu ändern.
            if (allocated(self%impacts)) then
                if (self%impacts%enabled > 0) call observe_impacts(self, px, py, pz, scale, candidates)
            end if
            call color_pairs(self, candidates, colors)
            if (self%any_turning) call recall_pushes(self, candidates)
            self%touched(:candidates) = .false.
            ! Gibt es frei drehende Körper, läuft ein Durchgang 0 voraus (siehe resolve, prepare).
            do iteration = merge(0, 1, self%any_turning), ITERATIONS
                if (self%diagnostics%enabled) phase_started = diagnostic_clock()
                do c = 0, colors - 1
                    first_pair = self%color_start(c) + 1
                    pairs = self%color_start(c + 1) - self%color_start(c)
                    ! Die letzte Gruppe nimmt auf, was in keine andere passte; dort können sich Paare Körper teilen.
                    chunks = merge(1, chunk_count(pairs, PAIRS_PER_THREAD), c == MAX_COLORS - 1)
                    !$omp parallel do schedule(static) private(low, high, k) num_threads(chunks) if (chunks > 1)
                    do chunk = 1, chunks
                        call chunk_range(pairs, chunks, chunk, low, high)
                        do k = first_pair + low - 1, first_pair + high - 1
                            call resolve(self, px, py, pz, scale, self%color_order(k), iteration == 1, iteration == 0)
                        end do
                    end do
                end do
                if (self%diagnostics%enabled) then
                    call self%diagnostics%elapsed(7, phase_started)
                    phase_started = diagnostic_clock()
                end if
                ! Gelenke dessen, was aufliegt (late): Ihr Durchgang 0 folgt auf den der Berührungen, damit alles,
                ! was im vorigen Teilschritt getragen hat, aufgebracht ist, bevor etwas auflöst; dann ihre Runden.
                if (self%joint_count > 0 .and. iteration == 0) then
                    do round = 0, JOINT_ROUNDS
                        call solve_joints(self, scale, round, .true., JOINTS_LATE)
                    end do
                end if
                if (self%joint_count > 0 .and. iteration > 0) call solve_joints(self, scale, iteration, .false., JOINTS_ALL)
                if (self%diagnostics%enabled) call self%diagnostics%elapsed(8, phase_started)
            end do
            if (self%diagnostics%enabled) phase_started = diagnostic_clock()
            if (self%joint_count > 0) call settle_joints(self, px, py, pz, scale)
            if (self%diagnostics%enabled) call self%diagnostics%elapsed(8, phase_started)
            self%joint_kept_h = h
            if (self%any_turning) call remember_pushes(self, candidates)
            if (any(self%cache_overflow(:candidates))) call self%diagnostics%overflow(LIMIT_CACHE)
            call self%diagnostics%collect(candidates)
            if (any(self%triangle_overflow(:candidates))) call self%diagnostics%overflow(LIMIT_TRIANGLES)
            if (self%diagnostics%enabled) phase_started = diagnostic_clock()
            if (self%collect_carriers) call choose_carriers(self, candidates)
            ! Spielfiguren bleiben beim Hinabgehen am Boden: Stand eine eben noch und findet sich knapp unter ihr
            ! wieder begehbarer Boden, wird sie hinabgesetzt, statt jede Stufe und jeden Knick im Hang zu überspringen.
            do k = 1, nd
                c = self%active_list(k)
                ! Bereits vorhandener serieller Durchgang: kein gemeinsames Flag aus resolve.
                if (self%carrier(c) > 0) self%any_carried = .true.
                call stay_on_ground(self, px, py, pz, scale, c)
                ! Verlässt die Figur ihren Träger in diesem Teilschritt, nimmt sie sein waagerechtes Tempo mit; landet
                ! sie auf einem neuen, gilt sein Tempo (release_carrier).
                call release_carrier(self, c, h, px, py, pz, scale)
            end do
            do c = 1, candidates
                if (.not. self%touched(c)) cycle
                if (self%key_count == size(self%pair_keys)) then
                    call self%diagnostics%overflow(LIMIT_KEYS)
                    call limit_miss("Berührungsschlüssel je Schritt", 1, size(self%pair_keys))
                    cycle
                end if
                self%key_count = self%key_count + 1
                self%pair_keys(self%key_count) = int(min(self%candidate_a(c), self%candidate_b(c)) - 1, int64) * 2_int64**32 &
                                                 + int(max(self%candidate_a(c), self%candidate_b(c)) - 1, int64)
            end do
            if (self%diagnostics%enabled) call self%diagnostics%elapsed(9, phase_started)
        end do

        ! Die Lage der geführten Netze am Ende dieses Schritts: Daran misst der nächste, ob sie sich bewegen.
        do k = 1, self%led_mesh_count
            associate (net => self%meshes(self%mesh_index(self%led_meshes(k))))
                net%stepped = net%placed
            end associate
        end do
        if (self%diagnostics%enabled) phase_started = diagnostic_clock()
        ! Dazu die Berührungen, die Schlafende beim Einschlafen hatten.
        k = min(self%rest_key_count, size(self%pair_keys) - self%key_count)
        if (k < self%rest_key_count) call self%diagnostics%overflow(LIMIT_KEYS)
        call limit_miss("Berührungsschlüssel je Schritt", self%rest_key_count - k, size(self%pair_keys))
        self%pair_keys(self%key_count + 1:self%key_count + k) = self%rest_keys(:k)
        self%key_count = self%key_count + k
        call unique_pairs(self%pair_keys(:self%key_count), self%pair_first, self%pair_second, self%pair_count, output_overflow)

        if (self%diagnostics%enabled) then
            if (self%key_count == size(self%pair_keys)) self%diagnostics%full(LIMIT_KEYS) = &
                self%diagnostics%full(LIMIT_KEYS) + 1_int64
            if (self%pair_count == size(self%pair_first)) self%diagnostics%full(LIMIT_OUTPUT) = &
                self%diagnostics%full(LIMIT_OUTPUT) + 1_int64
        end if
        if (output_overflow) call self%diagnostics%overflow(LIMIT_OUTPUT)
        if (self%diagnostics%enabled) call self%diagnostics%elapsed(9, phase_started)
        ! Ein frei drehender Körper bleibt wach, solange ihn etwas Unruhiges berührt (siehe restless).
        if (self%any_turning) then
            do k = 1, self%pair_count
                c = self%pair_first(k) + 1
                s = self%pair_second(k) + 1
                if (.not. (self%turns(c) .or. self%turns(s))) cycle
                if (.not. (movable(self, c) .and. movable(self, s))) cycle
                if (self%velocity_x(c)**2 + self%velocity_y(c)**2 + self%velocity_z(c)**2 > SLEEP_SPEED**2) self%restless(s) = .true.
                if (self%velocity_x(s)**2 + self%velocity_y(s)**2 + self%velocity_z(s)**2 > SLEEP_SPEED**2) self%restless(c) = .true.
            end do
        end if
        if (.not. self%sleep_enabled) return
        ! Wer ruhig auf etwas liegt, sammelt Ruhezeit und schläft nach SLEEP_AFTER ein. Spielfiguren und Körper ohne
        ! Masse (die das Skript führt) schlafen nie.
        if (self%clique_members > 0) then
            do k = 1, nd
                c = self%active_list(k)
                if (self%clique(c) == 0) cycle
                self%clique_rest(self%clique(c)) = huge(1.0_c_float)
                self%clique_moved(self%clique(c)) = .false.
            end do
            ! Ruhe nach Gruppe: Ist ein Glied schneller, als ein Schlafender sein darf? Spielfiguren, Fahrzeuge,
            ! geführte Körper und was der Wind bewegt, schlafen nie; eine Gruppe mit einem solchen Glied auch nicht.
            do k = 1, nd
                c = self%active_list(k)
                if (self%clique(c) == 0) cycle
                if (self%character(c) .or. self%rides(c) .or. self%inverse_mass(c) <= 0.0_c_float &
                    .or. (self%wind_share(c) > 0.0_c_float .and. norm2(self%air%flow) >= 0.05_c_float) &
                    .or. .not. (self%supported(c) .or. self%jointed(c))) then
                    self%clique_moved(self%clique(c)) = .true.
                else if (self%velocity_x(c)**2 + self%velocity_y(c)**2 + self%velocity_z(c)**2 >= SLEEP_SPEED**2) then
                    self%clique_moved(self%clique(c)) = .true.
                else if (rigid(self, c)) then
                    if (sum(self%angular(:, c)**2) * (merge(self%half(1, c), norm2(self%half(:, c)), &
                        self%shape(c) == SHAPE_SPHERE) * scale(c))**2 >= SLEEP_SPEED**2) self%clique_moved(self%clique(c)) = .true.
                end if
            end do
        end if
        do k = 1, nd
            c = self%active_list(k)
            if ((self%supported(c) .or. self%jointed(c)) .and. .not. self%restless(c) .and. .not. self%character(c) &
                .and. (self%wind_share(c) <= 0.0_c_float .or. norm2(self%air%flow) < 0.05_c_float) &
                .and. .not. self%rides(c) .and. self%inverse_mass(c) > 0.0_c_float &
                .and. self%velocity_x(c)**2 + self%velocity_y(c)**2 + self%velocity_z(c)**2 < SLEEP_SPEED**2 &
                .and. (.not. rigid(self, c) .or. sum(self%angular(:, c)**2) * (merge(self%half(1, c), norm2(self%half(:, c)), &
                       self%shape(c) == SHAPE_SPHERE) * scale(c))**2 < SLEEP_SPEED**2)) then
                ! Was nur an Gelenken hängt, muss dazu am Ort bleiben: Ein Pendel mit kleinem Ausschlag ist überall
                ! langsam genug und schliefe sonst schräg hängend an einem Umkehrpunkt ein.
                if (self%jointed(c) .and. .not. self%supported(c)) then
                    if (self%rest_time(c) <= 0.0_c_float) self%rest_place(:, c) = [px(c), py(c), pz(c)]
                    if (norm2([px(c), py(c), pz(c)] - self%rest_place(:, c)) > HANG_DRIFT) then
                        self%rest_time(c) = 0.0_c_float
                        if (self%clique(c) > 0) self%clique_rest(self%clique(c)) = 0.0_c_float
                        ! Auch hier endet der Weckschritt: Ein Glied einer Gruppe kann unten über still_time sofort
                        ! wieder einschlafen und würde sonst im nächsten refresh allein noch einmal geweckt.
                        self%restore_contacts(c) = .false.
                        cycle
                    end if
                end if
                if (.not. self%restore_contacts(c)) self%rest_time(c) = self%rest_time(c) + dt
                ! Glieder einer Gruppe schlafen nur gemeinsam ein (unten).
                if (self%clique(c) > 0) then
                    self%clique_rest(self%clique(c)) = min(self%clique_rest(self%clique(c)), self%rest_time(c))
                else if (self%rest_time(c) >= SLEEP_AFTER) then
                    call fall_asleep(self, c, px(c), py(c), pz(c))
                end if
            else
                self%rest_time(c) = 0.0_c_float
                if (self%clique(c) > 0) self%clique_rest(self%clique(c)) = 0.0_c_float
            end if
            self%restore_contacts(c) = .false.
        end do
        ! Die Ruhezeit einer Gruppe ist die ihres unruhigsten Glieds; erst wenn sie reicht, schlafen alle ein.
        if (self%clique_members > 0) then
            do k = 1, nd
                c = self%active_list(k)
                if (self%clique(c) == 0) cycle
                self%rest_time(c) = self%clique_rest(self%clique(c))
                if (self%clique_moved(self%clique(c))) then
                    self%still_time(c) = 0.0_c_float
                else
                    self%still_time(c) = self%still_time(c) + dt
                end if
                if (self%rest_time(c) >= SLEEP_AFTER .or. self%still_time(c) >= GROUP_STILL) &
                    call fall_asleep(self, c, px(c), py(c), pz(c))
            end do
        end if
    end subroutine step

    ! Bestimmt je wachem Körper, in welcher Reihenfolge sein Teilschritt läuft (late): Körper, die Gelenke
    ! verbinden, bilden einen Verbund; lag im vorigen Teilschritt eines seiner Glieder auf, gilt late für alle
    ! frei drehenden darin. Gründe im Kopf von bodies_joints.
    subroutine mark_late(self)
        type(body_world), intent(inout) :: self

        integer :: k, c, joint, a, b

        do k = 1, self%active_count
            c = self%active_list(k)
            self%late(c) = .false.
            self%root(c) = c
            self%held_up(c) = .false.
        end do
        do joint = 1, self%joint_count
            if (self%joint_kind(joint) == JOINT_NONE) cycle
            a = self%joint_a(joint)
            b = self%joint_b(joint)
            if (b <= 0) cycle
            if (.not. (movable(self, a) .and. movable(self, b))) cycle
            a = top(a)
            b = top(b)
            if (a /= b) self%root(max(a, b)) = min(a, b)
        end do
        do k = 1, self%active_count
            c = self%active_list(k)
            if (self%supported(c) .and. self%jointed(c)) self%held_up(top(c)) = .true.
        end do
        do k = 1, self%active_count
            c = self%active_list(k)
            if (self%jointed(c) .and. rigid(self, c)) self%late(c) = self%held_up(top(c))
        end do

    contains

        ! Der Platz, der für den Verbund von slot steht; kürzt den Weg dorthin ab.
        function top(slot) result(found)
            integer, intent(in) :: slot
            integer :: found

            integer :: step, next

            found = slot
            do while (self%root(found) /= found)
                found = self%root(found)
            end do
            step = slot
            do while (self%root(step) /= found)
                next = self%root(step)
                self%root(step) = found
                step = next
            end do
        end function top

    end subroutine mark_late

    ! Der Körper auf dem Platz c schläft ein, wo er liegt.
    subroutine fall_asleep(self, c, x, y, z)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: c
        real(c_float), intent(in) :: x, y, z

        integer :: s

        self%asleep(c) = .true.
        self%rest_place(:, c) = [x, y, z]
        ! Seine Berührungen aus diesem Schritt bleiben gemeldet, solange er schläft.
        do s = 1, self%pair_count
            if (self%pair_first(s) /= c - 1 .and. self%pair_second(s) /= c - 1) cycle
            if (self%rest_key_count == size(self%rest_keys)) then
                call self%diagnostics%overflow(LIMIT_REST)
                call limit_miss("Ruhende Berührungen", 1, size(self%rest_keys))
                exit
            end if
            self%rest_key_count = self%rest_key_count + 1
            self%rest_keys(self%rest_key_count) = int(self%pair_first(s), int64) * 2_int64**32 &
                                                  + int(self%pair_second(s), int64)
            ! Die Berührung gehört diesen beiden Bewohnern, nicht einem späteren Körper auf einem der Plätze.
            self%rest_occupant(1, self%rest_key_count) = self%occupant_revision(self%pair_first(s) + 1)
            self%rest_occupant(2, self%rest_key_count) = self%occupant_revision(self%pair_second(s) + 1)
        end do
        self%velocity_x(c) = 0.0_c_float
        self%velocity_y(c) = 0.0_c_float
        self%velocity_z(c) = 0.0_c_float
        self%angular(:, c) = 0.0_c_float
    end subroutine fall_asleep

    ! Bewegt die beweglichen Körper low..high der Liste um den Zeitschritt h und trägt ihre Hüllkugeln für die
    ! Paarsuche ein. Jeder Körper für sich; verschiedene Bereiche dürfen gleichzeitig laufen.
    ! Gewöhnlich kommen erst Schwerkraft, Wind und Dämpfung, dann der Weg; für Körper mit late umgekehrt (der Weg
    ! mit der Geschwindigkeit, die der Löser gefunden hat, danach die Schwerkraft für den nächsten).
    subroutine move_range(self, px, py, pz, scale, low, high, h)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: low, high
        real(c_float), intent(in) :: h

        integer :: k, a
        real(c_float) :: turning, blown(3), pace
        logical :: rested, was_climbing, late

        do k = low, high
            a = self%active_list(k)
            ! Körper mit Posezielen stellt place_posed; hier nur ihre Hüllkugel für die Paarsuche.
            if (self%posed_count > 0) then
                if (self%posed(a)) then
                    self%work_x(k) = px(a)
                    self%work_y(k) = py(a)
                    self%work_z(k) = pz(a)
                    if (self%shape(a) == SHAPE_BOX) then
                        self%work_r(k) = norm2(self%half(:, a)) * scale(a) + MARGIN
                    else if (self%shape(a) == SHAPE_CAPSULE) then
                        self%work_r(k) = (self%half(1, a) + self%half(2, a)) * scale(a) + MARGIN
                    else
                        self%work_r(k) = self%half(1, a) * scale(a) + MARGIN
                    end if
                    self%work_id(k) = a
                    cycle
                end if
            end if
            ! Wer die Leiter verlässt, behält nichts vom Tempo nach oben: Oben ginge es sonst über den Boden hinaus wie
            ! ein Sprung.
            was_climbing = self%climbing(a)
            self%climbing(a) = .false.
            if (self%character(a) .and. self%ladder_count > 0) self%climbing(a) = on_ladder(self, a, px(a), py(a), pz(a), scale(a))
            if (was_climbing .and. .not. self%climbing(a)) self%velocity_y(a) = min(self%velocity_y(a), 0.0_c_float)
            late = self%late(a)
            if (.not. late) call accelerate()
            ! Die Grenzen des Körpers für Tempo und Drehung.
            if (self%speed_cap(a) > 0.0_c_float) then
                pace = sqrt(self%velocity_x(a)**2 + self%velocity_y(a)**2 + self%velocity_z(a)**2)
                if (pace > self%speed_cap(a)) then
                    self%velocity_x(a) = self%velocity_x(a) * (self%speed_cap(a) / pace)
                    self%velocity_y(a) = self%velocity_y(a) * (self%speed_cap(a) / pace)
                    self%velocity_z(a) = self%velocity_z(a) * (self%speed_cap(a) / pace)
                end if
            end if
            if (self%spin_cap(a) > 0.0_c_float) then
                pace = norm2(self%angular(:, a))
                if (pace > self%spin_cap(a)) self%angular(:, a) = self%angular(:, a) * (self%spin_cap(a) / pace)
            end if
            ! Eine Figur auf einer Plattform fährt mit: Sie wird um deren Weg versetzt, ihre eigene Geschwindigkeit
            ! bleibt die gegenüber der Plattform. So hüpft sie nicht, wenn ein Aufzug oben anhält, und fällt ihm
            ! nicht hinterher, wenn er sinkt.
            if (self%carrier(a) > 0) then
                px(a) = px(a) + self%carrier_pace(1, a) * h
                py(a) = py(a) + self%carrier_pace(2, a) * h
                pz(a) = pz(a) + self%carrier_pace(3, a) * h
                self%carrier(a) = 0
            end if
            if (self%collect_carriers .and. self%character(a)) self%carrier_level(a) = -huge(0.0_c_float)
            if (self%ccd(a)) then
                self%ccd_origin(:, a) = [px(a), py(a), pz(a)]
                self%ccd_pace(:, a) = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
            end if
            px(a) = px(a) + self%velocity_x(a) * h
            py(a) = py(a) + self%velocity_y(a) * h
            pz(a) = pz(a) + self%velocity_z(a) * h
            self%was_grounded(a) = self%grounded(a)
            self%grounded(a) = .false.
            rested = self%supported(a)
            self%supported(a) = .false.
            self%restless(a) = .false.
            if (late) then
                if (rigid(self, a) .or. self%rolls(a)) then
                    call turn(self%spin(:, a), self%angular(:, a) * h)
                end if
                call accelerate()
                call slow_spin()
            else if (rigid(self, a)) then
                call slow_spin()
                call turn(self%spin(:, a), self%angular(:, a) * h)
            else if (self%rolls(a)) then
                call turn(self%spin(:, a), self%angular(:, a) * h)
            end if
            self%work_x(k) = px(a)
            self%work_y(k) = py(a)
            self%work_z(k) = pz(a)
            select case (self%shape(a))
            case (SHAPE_BOX)
                self%work_r(k) = norm2(self%half(:, a)) * scale(a) + MARGIN
            case (SHAPE_CAPSULE)
                self%work_r(k) = (self%half(1, a) + self%half(2, a)) * scale(a) + MARGIN
            case (SHAPE_MESH)
                ! Nur geführte Netze sind beweglich; half umschließt ihre Dreiecke um den Ort in jeder Drehung.
                self%work_r(k) = norm2(self%half(:, a)) * scale(a) + MARGIN
            case default
                self%work_r(k) = self%half(1, a) * scale(a) + MARGIN
            end select
            self%work_id(k) = a
        end do

    contains

        ! Schwerkraft, Wind und die Dämpfung des Körpers a.
        subroutine accelerate()
            ! Der Weckschritt ermittelt den fehlenden Auflagedruck eines geladenen Stapels.
            ! Ohne erneute Fallbeschleunigung bleibt ein ruhender Stapel dabei in seiner Lage.
            if (self%inverse_mass(a) > 0.0_c_float .and. .not. self%climbing(a) .and. .not. self%restore_contacts(a)) then
                self%velocity_x(a) = self%velocity_x(a) + self%gravity(1) * self%gravity_scale(a) * h
                self%velocity_y(a) = self%velocity_y(a) + self%gravity(2) * self%gravity_scale(a) * h
                self%velocity_z(a) = self%velocity_z(a) + self%gravity(3) * self%gravity_scale(a) * h
            end if
            if (self%wind_share(a) > 0.0_c_float .and. self%inverse_mass(a) > 0.0_c_float) then
                blown = wind_at(self%air, [px(a), py(a), pz(a)])
                self%velocity_x(a) = self%velocity_x(a) + (blown(1) - self%velocity_x(a)) * min(self%wind_share(a) * h, 1.0_c_float)
                self%velocity_z(a) = self%velocity_z(a) + (blown(3) - self%velocity_z(a)) * min(self%wind_share(a) * h, 1.0_c_float)
            end if
            ! Die Dämpfung des Körpers.
            if (self%drag(a) > 0.0_c_float) then
                pace = max(0.0_c_float, 1.0_c_float - self%drag(a) * h)
                self%velocity_x(a) = self%velocity_x(a) * pace
                self%velocity_y(a) = self%velocity_y(a) * pace
                self%velocity_z(a) = self%velocity_z(a) * pace
            end if
            ! Die Drehung frei drehender Körper dämpft slow_spin; hier nur rollende Kugeln. Geführte Körper mit
            ! set-body-spin (turns, ohne Masse) behalten ihr Drehtempo.
            if (self%rolls(a)) then
                if (.not. rigid(self, a)) then
                    if (self%spin_drag(a) > 0.0_c_float) &
                        self%angular(:, a) = self%angular(:, a) * max(0.0_c_float, 1.0_c_float - self%spin_drag(a) * h)
                end if
            end if
        end subroutine accelerate

        ! Frei drehende Körper verlieren Drehung nach ihrer Winkeldämpfung (spin_drag), aufliegende dazu gleichmäßig
        ! (Rollwiderstand): Langsames Drehen auf der Stelle hört so ganz auf, schnelles Rollen merkt es kaum.
        subroutine slow_spin()
            if (.not. rigid(self, a)) return
            self%angular(:, a) = self%angular(:, a) * max(0.0_c_float, 1.0_c_float - self%spin_drag(a) * h)
            turning = norm2(self%angular(:, a))
            if (rested .and. turning > 0.0_c_float) then
                self%angular(:, a) = self%angular(:, a) * max(0.0_c_float, 1.0_c_float - SPIN_REST * h / turning)
            end if
        end subroutine slow_spin

    end subroutine move_range

    ! Spielfiguren bleiben beim Hinabgehen am Boden: Stand die Figur c eben noch (was_grounded) und findet sich knapp
    ! unter ihr wieder begehbarer Boden, wird sie hinabgesetzt, statt jede Stufe und jeden Knick im Hang zu
    ! überspringen. Nach der Kontaktauflösung jedes Teilschritts (step) und jedes Stücks von move_figure.
    subroutine stay_on_ground(self, px, py, pz, scale, c)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: c

        real(c_float) :: bottom(3), drop, slope
        integer :: floor_body, floor_part
        logical :: found

        if (.not. self%character(c) .or. self%grounded(c) .or. .not. self%was_grounded(c)) return
        if (self%climbing(c)) return
        if (self%velocity_y(c) > 0.0_c_float .or. self%step_height(c) <= 0.0_c_float) return
        if (self%narrow_steps(c)) then
            call perch_on_ledge(self, px, py, pz, scale, c, found)
            if (found) return
        end if
        bottom = py(c) - extent_of(self, c, scale(c)) * [0.0_c_float, 1.0_c_float, 0.0_c_float]
        call probe_down(self, px, py, pz, scale, [px(c), bottom(2) + STEP_REACH, pz(c)], &
                        self%step_height(c) + STEP_REACH, found, drop, slope, floor_body, floor_part, source=c)
        if (found .and. slope >= walk_limit(self, c, floor_body)) then
            ! Auf geneigtem Boden ruht die Rundung der Figur etwas höher als der Punkt senkrecht unter ihr.
            drop = drop - STEP_REACH - self%half(1, c) * scale(c) * (1.0_c_float / slope - 1.0_c_float)
            py(c) = py(c) - max(drop, 0.0_c_float)
            self%velocity_y(c) = 0.0_c_float
            self%grounded(c) = .true.
            self%ground_revision(c) = self%body_revision(floor_body)
            self%ground_body(c) = floor_body
            self%ground_part(c) = floor_part
            ! Ohne Zuordnung bleibt der Untergrund beim Einrasten unverändert.
            if (floor_part > 0) then
                associate (net => self%meshes(self%mesh_index(floor_body)))
                    if (allocated(net%materials)) then
                        if (net%materials(floor_part)%surface >= 0) &
                            self%ground_surface(c) = net%materials(floor_part)%surface
                    end if
                end associate
            end if
        end if
    end subroutine stay_on_ground

    ! Der Entity-Ort eines Trägers, während die Ortsfelder auf den Formmitten stehen.
    pure function carrier_place(self, base, center, scale) result(place)
        type(body_world), intent(in) :: self
        integer, intent(in) :: base
        real(c_float), intent(in) :: center(3), scale
        real(c_float) :: place(3)

        place = center
        if (self%shifted(base)) place = center - self%offset_in_world(base, self%yaw(base), scale)
    end function carrier_place

    pure function carrier_teleported(self, figure, place) result(moved)
        type(body_world), intent(in) :: self
        integer, intent(in) :: figure
        real(c_float), intent(in) :: place(3)
        logical :: moved

        ! Dieselbe Strecke gilt beim Überspringen der Bildinterpolation nach dem Versetzen einer Entity.
        moved = .false.
        if (self%carrier_origin_valid(figure)) moved = norm2(place - self%carrier_origin(:, figure)) > 3.0_c_float
    end function carrier_teleported

    subroutine prepare_carriers(self, px, py, pz, scale, dt, active)
        type(body_world), intent(inout) :: self
        real(c_float), intent(in) :: px(:), py(:), pz(:), scale(:), dt
        integer, intent(in) :: active

        integer :: k, place, base
        real(c_float) :: here(3)
        real(real64) :: difference
        logical :: has_figures, has_bases

        self%collect_carriers = .false.
        if (self%character_count == 0) return
        has_figures = .false.
        has_bases = .false.
        do k = 1, active
            place = self%active_list(k)
            if (self%character(place)) then
                has_figures = .true.
                base = self%carrier(place)
                if (base > 0) then
                    here = carrier_place(self, base, [px(base), py(base), pz(base)], scale(base))
                    if (.not. movable(self, base) .or. carrier_teleported(self, place, here)) then
                        self%carrier(place) = 0
                        self%carrier_occupant(place) = 0_int64
                    end if
                end if
                ! Nach Entfernen, Wiederbesetzen oder Versetzen läuft die Figur vor dem Bewegen mit ihrer alten Fahrt.
                if (self%carrier_base(place) > 0 .and. self%carrier(place) <= 0) then
                    call inherit_carrier_pace(self, place)
                    self%carrier_base(place) = 0
                    self%carrier_flight(place) = .true.
                end if
            end if
            if (self%inverse_mass(place) > 0.0_c_float) cycle
            has_bases = .true.
            if (self%posed(place)) cycle
            self%guided_spin(place) = 0.0_c_float
            if (.not. ieee_is_finite(self%yaw(place))) cycle
            if (self%guided_yaw_step(place) == self%step_number - 1 .and. self%yaw(place) /= self%guided_yaw(place)) then
                difference = real(self%yaw(place), real64) - real(self%guided_yaw(place), real64)
                difference = atan2(sin(difference), cos(difference))
                ! Mehr als ein halbes Radiant in einem Schritt gilt als sprunghaft gesetzte Ausrichtung.
                if (abs(difference) <= 0.5_real64) self%guided_spin(place) = real(difference / real(dt, real64), c_float)
            end if
            self%guided_yaw(place) = self%yaw(place)
            self%guided_yaw_step(place) = self%step_number
        end do
        self%collect_carriers = has_figures .and. has_bases
    end subroutine prepare_carriers

    ! Nach allen Löserrunden: Der kleinste Platz innerhalb der Toleranz um die höchste Auflage trägt.
    subroutine choose_carriers(self, candidates)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: candidates
        integer :: k, figure, base

        do k = 1, candidates
            associate (contact => self%carrier_contacts(k))
                figure = contact%figure
                if (figure == 0) cycle
                if (contact%level < self%carrier_level(figure) - CARRIER_TIE) cycle
                base = self%candidate_b(k)
                if (base == figure) base = self%candidate_a(k)
                if (self%carrier(figure) > 0 .and. self%carrier(figure) <= base) cycle
                self%carrier(figure) = base
                self%carrier_occupant(figure) = self%occupant_revision(base)
                self%carrier_anchor(:, figure) = contact%anchor
            end associate
        end do
    end subroutine choose_carriers

    ! Das Tempo, mit dem der geführte Körper slot (ohne Masse) im Teilschritt der Länge h fährt: sein gesetztes Tempo
    ! nach seiner Dämpfung und seiner Tempogrenze, wie move_range sie für ihn rechnet (Schwerkraft und Wind gelten
    ! für ihn nicht). Ohne Dämpfung und Grenze ist es das gesetzte Tempo, Bit für Bit.
    pure function led_pace(self, slot, h) result(pace)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: h
        real(c_float) :: pace(3)

        real(c_float) :: fast

        pace = [self%velocity_x(slot), self%velocity_y(slot), self%velocity_z(slot)]
        if (self%drag(slot) > 0.0_c_float .and. .not. self%late(slot)) then
            pace = pace * max(0.0_c_float, 1.0_c_float - self%drag(slot) * h)
        end if
        if (self%speed_cap(slot) > 0.0_c_float) then
            fast = sqrt(pace(1)**2 + pace(2)**2 + pace(3)**2)
            if (fast > self%speed_cap(slot)) pace = pace * (self%speed_cap(slot) / fast)
        end if
    end function led_pace

    ! Tempo am gemerkten Auflagepunkt (v + ω × r). Bei gewöhnlichen Movern beschreibt v die Fahrt der Entity,
    ! bei Posezielen die Fahrt der Formmitte.
    pure function carrier_pace_of(self, figure, base, h, scale) result(pace)
        type(body_world), intent(in) :: self
        integer, intent(in) :: figure, base
        real(c_float), intent(in) :: h, scale
        real(c_float) :: pace(3), arm(3)

        if (self%posed(base)) then
            arm = matmul(orientation(self, base), self%carrier_anchor(:, figure))
            pace = [self%velocity_x(base), self%velocity_y(base), self%velocity_z(base)] &
                + cross_product(self%angular(:, base), arm)
        else
            pace = led_pace(self, base, h)
            if (self%guided_spin(base) == 0.0_c_float) return
            arm = to_world(self%carrier_anchor(:, figure), self%yaw(base))
            if (self%shifted(base)) arm = arm + self%offset_in_world(base, self%yaw(base), scale)
            pace = pace + cross_product([0.0_c_float, self%guided_spin(base), 0.0_c_float], arm)
        end if
    end function carrier_pace_of

    subroutine inherit_carrier_pace(self, figure)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: figure

        if (self%carrier_pace(1, figure) /= 0.0_c_float .or. self%carrier_pace(3, figure) /= 0.0_c_float) then
            self%velocity_x(figure) = self%velocity_x(figure) + self%carrier_pace(1, figure)
            self%velocity_z(figure) = self%velocity_z(figure) + self%carrier_pace(3, figure)
        end if
        self%carrier_pace(:, figure) = 0.0_c_float
    end subroutine inherit_carrier_pace

    ! Wechselt eine Figur in diesem Teilschritt ihren Träger: Wer ihn verlässt (Sprung, Fall über die Kante, Abgehen),
    ! übernimmt sein waagerechtes Tempo am Punkt unter ihr und behält es in der Luft (wie Unreals „based movement“: das
    ! Tempo der Basis). Landet sie danach auf einem Träger, wird das eigene Tempo wieder gegen dessen Tempo gerechnet,
    ! damit die mitgenommene Fahrt nicht doppelt zählt; wer von festem Boden auf einen Träger kommt (oder darauf
    ! gestellt wird), trägt dessen Tempo ohne Umrechnung. Senkrecht wird nichts übernommen (ein Aufzug nach oben
    ! schleudert nicht). Läuft seriell nach der Kontaktauflösung, je Figur ohne Schreibzugriff auf fremde; ohne Träger
    ! ändert sich nichts (bitgleich).
    subroutine release_carrier(self, c, h, px, py, pz, scale)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: c
        real(c_float), intent(in) :: h
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)

        real(c_float) :: after(3)
        integer :: was, now

        was = self%carrier_base(c)
        now = self%carrier(c)
        if (now > 0) then
            self%carrier_pace(:, c) = carrier_pace_of(self, c, now, 0.0_c_float, scale(now))
            self%carrier_origin(:, c) = carrier_place(self, now, [px(now), py(now), pz(now)], scale(now))
            if (self%carrier_flight(c)) then
                ! Landen nach einem Absprung: Das eigene Tempo gilt danach gegen den neuen Träger.
                after = carrier_pace_of(self, c, now, h, scale(now))
                if (after(1) /= 0.0_c_float .or. after(3) /= 0.0_c_float) then
                    self%velocity_x(c) = self%velocity_x(c) - after(1)
                    self%velocity_z(c) = self%velocity_z(c) - after(3)
                end if
                self%carrier_flight(c) = .false.
            end if
        else if (was > 0) then
            call inherit_carrier_pace(self, c)
            ! In der Luft ist das eigene Tempo das der Welt; erst der nächste Boden rechnet es wieder um.
            if (.not. self%grounded(c)) self%carrier_flight(c) = .true.
        end if
        self%carrier_origin_valid(c) = now > 0
        ! Wer wieder Boden hat (auch festen), ist nicht mehr in der Luft.
        if (self%grounded(c)) self%carrier_flight(c) = .false.
        self%carrier_base(c) = now
    end subroutine release_carrier

    ! Sucht für die beweglichen Körper low..high der Liste die unbeweglichen, deren Ausdehnung sie überlappen, und
    ! schreibt die Paare in den Abschnitt von chunk_a und chunk_b, der diesem Bereich gehört (STATIC_PER_BODY Plätze
    ! je Körper des Bereichs); was nicht hineinpasst, entfällt. Verschiedene Bereiche dürfen gleichzeitig laufen.
    subroutine static_range(self, px, py, pz, scale, low, high, found, chunk)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        integer, intent(in) :: low, high
        integer, intent(out) :: found
        integer, intent(in) :: chunk

        real(c_float) :: reach_a(3), reach_b(3), speed_a, ahead
        integer :: k, j, a, b, offset, near_triangle(1), near_count, taken
        logical :: led, overflowed

        found = 0
        self%chunk_wake(: (size(self%kind) + 63) / 64, chunk) = 0_int64
        self%chunk_static_full(chunk) = 0
        self%chunk_static_overflow(chunk) = 0
        offset = (low - 1) * STATIC_PER_BODY
        do k = low, high
            a = self%active_list(k)
            taken = 0
            overflowed = .false.
            reach_a = extent_of(self, a, scale(a))
            if (rigid(self, a)) reach_a = bounds_of(self, a, scale(a))
            speed_a = self%velocity_x(a)**2 + self%velocity_y(a)**2 + self%velocity_z(a)**2
            ! Ein Körper mit Posezielen, der sich nur dreht, weckt mit dem Tempo seiner äußersten Punkte.
            if (self%posed_count > 0) then
                if (self%posed(a)) speed_a = speed_a + (norm2(self%angular(:, a)) * norm2(reach_a))**2
            end if
            ! Ein geführtes Netz hat mit Unbeweglichem nichts aufzulösen (beide ohne Masse); es weckt nur Schlafende,
            ! denen es in diesem Teilschritt nahe kommt, wenn es sich bewegt hat.
            led = self%shape(a) == SHAPE_MESH
            if (led) then
                ! Anders gekippt als beim Anlegen zählt die Hüllkugel des Netzes um seinen Ort, sonst der um die
                ! Hochachse gedrehte Rahmen.
                if (all([self%pitch(a), self%roll(a)] == self%meshes(self%mesh_index(a))%laid)) then
                    reach_a = hull(reach_a, self%yaw(a))
                else
                    reach_a = norm2(reach_a)
                end if
                if (all(self%meshes(self%mesh_index(a))%placed == self%meshes(self%mesh_index(a))%stepped)) cycle
            end if
            do j = 1, self%static_count
                b = self%static_list(j)
                if (led) then
                    if (.not. self%asleep(b) .or. self%shape(b) == SHAPE_MESH) cycle
                    reach_b = self%reach(:, b) + MARGIN
                    ahead = sqrt(max(speed_a, WAKE_SPEED**2)) * WAKE_AHEAD
                    if (abs(px(a) - px(b)) <= reach_a(1) + reach_b(1) + ahead &
                        .and. abs(py(a) - py(b)) <= reach_a(2) + reach_b(2) + ahead &
                        .and. abs(pz(a) - pz(b)) <= reach_a(3) + reach_b(3) + ahead) then
                        self%chunk_wake((b - 1) / 64 + 1, chunk) = &
                            ibset(self%chunk_wake((b - 1) / 64 + 1, chunk), modulo(b - 1, 64))
                    end if
                    cycle
                end if
                if (self%filters_active) then
                    if (.not. self%filters(a)%solver_enabled .or. .not. self%filters(b)%solver_enabled) cycle
                    if (.not. filters_match(self%filters(a), self%filters(b))) cycle
                end if
                if (self%shape(b) == SHAPE_MESH) then
                    ! Ein Netz liegt fest in der Welt; sein Quader hat nichts mit dem Ort seiner Entity zu tun.
                    associate (net => self%meshes(self%mesh_index(b)))
                        if (px(a) - reach_a(1) > net%high(1) + MARGIN .or. px(a) + reach_a(1) < net%low(1) - MARGIN) cycle
                        if (py(a) - reach_a(2) > net%high(2) + MARGIN .or. py(a) + reach_a(2) < net%low(2) - MARGIN) cycle
                        if (pz(a) - reach_a(3) > net%high(3) + MARGIN .or. pz(a) + reach_a(3) < net%low(3) - MARGIN) cycle
                        ! Der Quader eines Netzes ist oft fast leer (ein Kabel quer über die Straße, ein ganzes
                        ! Stockwerk Fassade). Nur wo wirklich ein Dreieck nahe ist, zählt das Paar; sonst wären die
                        ! Plätze des Körpers mit solchen Netzen belegt, und der Boden fiele weg.
                        call net%triangles_in_box([px(a), py(a), pz(a)] - reach_a - MARGIN, &
                                                  [px(a), py(a), pz(a)] + reach_a + MARGIN, near_triangle, near_count)
                        if (near_count == 0) cycle
                    end associate
                else
                    reach_b = self%reach(:, b) + MARGIN
                    ! Ein Schlafender, dem etwas Bewegtes nahe kommt, ist im nächsten Schritt wach und lässt sich
                    ! schieben; in diesem steht er noch fest. Geweckt wird er deshalb schon, wenn der andere ihn
                    ! in WAKE_AHEAD Sekunden erreichte: Sonst prallte ein schneller Ball von ihm ab wie von einer
                    ! Wand. Die Weckbits gehören ausschließlich diesem Suchstück.
                    if (self%asleep(b) .and. speed_a > WAKE_SPEED**2) then
                        ahead = sqrt(speed_a) * WAKE_AHEAD
                        if (abs(px(a) - px(b)) <= reach_a(1) + reach_b(1) + ahead &
                            .and. abs(py(a) - py(b)) <= reach_a(2) + reach_b(2) + ahead &
                            .and. abs(pz(a) - pz(b)) <= reach_a(3) + reach_b(3) + ahead) then
                            self%chunk_wake((b - 1) / 64 + 1, chunk) = &
                                ibset(self%chunk_wake((b - 1) / 64 + 1, chunk), modulo(b - 1, 64))
                        end if
                    end if
                    if (abs(px(a) - px(b)) > reach_a(1) + reach_b(1)) cycle
                    if (abs(py(a) - py(b)) > reach_a(2) + reach_b(2)) cycle
                    if (abs(pz(a) - pz(b)) > reach_a(3) + reach_b(3)) cycle
                end if
                ! Die Plätze gelten je Körper, nicht für den Bereich als Ganzes: Sonst verbrauchte ein Körper mit
                ! vielen Nachbarn die Plätze der folgenden, und wie viele das waren, hing an der Threadzahl.
                ! Kein vorzeitiges Ende bei vollem Bereich: found erreicht seine Grenze erst, wenn jeder Körper des
                ! Bereichs seine acht Plätze hat; ein Abbruch dort überspränge die Weckbits dahinter liegender
                ! Schlafender, und welche das traf, hinge wieder an der Threadzahl.
                if (taken == STATIC_PER_BODY) then
                    overflowed = .true.
                    cycle
                end if
                taken = taken + 1
                found = found + 1
                self%chunk_a(offset + found) = int(a, c_int32_t)
                self%chunk_b(offset + found) = int(b, c_int32_t)
            end do
            if (taken == STATIC_PER_BODY) self%chunk_static_full(chunk) = self%chunk_static_full(chunk) + 1
            if (overflowed) self%chunk_static_overflow(chunk) = self%chunk_static_overflow(chunk) + 1
        end do
    end subroutine static_range

    ! Winkel, um den der Körper auf dem Platz slot um die Hochachse gedreht steht: der seiner Entity, wenn er ein
    ! Quader ist, der stillsteht oder geführt wird, sonst 0.
    pure function turned(self, slot) result(angle)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: angle

        angle = 0.0_c_float
        if (self%shape(slot) /= SHAPE_BOX) return
        if (self%kind(slot) == BODY_STATIC .or. self%inverse_mass(slot) <= 0.0_c_float) angle = self%yaw(slot)
    end function turned

    ! Der Vektor v aus der Welt im Raum eines Körpers, der um angle um die Hochachse gedreht steht.
    pure function to_local(v, angle) result(w)
        real(c_float), intent(in) :: v(3), angle
        real(c_float) :: w(3)

        w = [cos(angle) * v(1) - sin(angle) * v(3), v(2), sin(angle) * v(1) + cos(angle) * v(3)]
    end function to_local

    ! Umgekehrt: aus dem Raum des gedrehten Körpers in die Welt.
    pure function to_world(v, angle) result(w)
        real(c_float), intent(in) :: v(3), angle
        real(c_float) :: w(3)

        w = [cos(angle) * v(1) + sin(angle) * v(3), v(2), -sin(angle) * v(1) + cos(angle) * v(3)]
    end function to_world

    ! Halbe Maße des achsenparallelen Quaders um einen Quader mit den halben Maßen half, der um angle gedreht ist.
    pure function hull(half, angle) result(wide)
        real(c_float), intent(in) :: half(3), angle
        real(c_float) :: wide(3)

        wide = [abs(cos(angle)) * half(1) + abs(sin(angle)) * half(3), half(2), &
                abs(sin(angle)) * half(1) + abs(cos(angle)) * half(3)]
    end function hull

    ! Ob der Körper in diesem Schritt bewegt wird: beweglich, wach und nicht festgehalten.
    pure function movable(self, slot) result(moves)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        logical :: moves

        ! Während move_figure bewegt sich nur die Figur; alles andere ist Hindernis.
        if (self%sweep_slot > 0) then
            moves = slot == self%sweep_slot .and. self%kind(slot) == BODY_DYNAMIC
            return
        end if
        moves = self%kind(slot) == BODY_DYNAMIC .and. .not. self%asleep(slot) .and. .not. self%held(slot)
    end function movable

    ! Ob ein Ort außerhalb des aktiven Bereichs liegt (ohne Bereich nie).
    pure function outside(self, x, z) result(away)
        type(body_world), intent(in) :: self
        real(c_float), intent(in) :: x, z
        logical :: away

        away = .false.
        if (.not. self%area_on) return
        away = x < self%area_low(1) .or. x > self%area_high(1) .or. z < self%area_low(2) .or. z > self%area_high(2)
    end function outside

    ! Platz eines Paars in der Tabelle des gemerkten Drucks (der erste von mehreren, die nacheinander versucht werden).
    pure function remembered_slot(key) result(place)
        integer(int64), intent(in) :: key
        integer :: place

        place = int(iand(ieor(key, ishft(key, -29)) * 40503_int64, int(REMEMBERED - 1, int64)))
    end function remembered_slot

    ! Vor dem Auflösen: holt für jedes Paar mit einem frei drehenden Körper den Druck seiner Auflagepunkte aus dem
    ! vorigen Teilschritt.
    subroutine recall_pushes(self, candidates)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: candidates

        integer(int64) :: key
        integer :: c, a, b, place, tries

        do c = KEPT_CONTACTS + 1, candidates
            a = self%candidate_a(c)
            b = self%candidate_b(c)
            if (self%turns(a) .or. self%turns(b)) call limit_miss("Gemerkte Druckkontakte", 1, KEPT_CONTACTS)
        end do
        do c = 1, min(candidates, KEPT_CONTACTS)
            self%kept_count(c) = 0
            self%kept_pushed(:, c) = 0.0_c_float
            a = self%candidate_a(c)
            b = self%candidate_b(c)
            if (.not. (self%turns(a) .or. self%turns(b))) cycle
            key = int(min(a, b), int64) * 2_int64**32 + int(max(a, b), int64)
            place = remembered_slot(key)
            if (self%diagnostics%enabled) self%diagnostics%pairs(c)%counters(DIAG_MISSES) = &
                self%diagnostics%pairs(c)%counters(DIAG_MISSES) + 1_int64
            do tries = 1, 8
                if (self%remembered_key(place) == key) then
                    ! Gemerkter Druck gilt nur für dieselben Bewohner (new_occupant): Ein im selben Schritt neu
                    ! besetzter Platz erbte sonst einen Teilschritt lang den Druck seines Vorgängers.
                    if (self%remembered_occupant(1, place) /= self%occupant_revision(min(a, b))) exit
                    if (self%remembered_occupant(2, place) /= self%occupant_revision(max(a, b))) exit
                    if (self%diagnostics%enabled) then
                        self%diagnostics%pairs(c)%counters(DIAG_MISSES) = &
                            self%diagnostics%pairs(c)%counters(DIAG_MISSES) - 1_int64
                        self%diagnostics%pairs(c)%counters(DIAG_HITS) = &
                            self%diagnostics%pairs(c)%counters(DIAG_HITS) + 1_int64
                    end if
                    ! Die Zahl der Punkte von damals steht vorläufig in kept_count; resolve ersetzt sie.
                    self%kept_count(c) = -self%remembered_count(place)
                    self%kept_pushed(:, c) = self%remembered_pushed(:, place)
                    ! Die Richtung von damals, vom Körper mit dem kleineren Platz zum anderen; resolve vergleicht.
                    self%kept_normal(:, c) = self%remembered_normal(:, place)
                    exit
                end if
                if (self%remembered_key(place) < 0) exit
                place = iand(place + 1, REMEMBERED - 1)
            end do
        end do
    end subroutine recall_pushes

    ! Nach dem Auflösen: legt den Druck jeder Berührung für den nächsten Teilschritt ab.
    subroutine remember_pushes(self, candidates)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: candidates

        integer(int64) :: key
        integer :: c, a, b, place, tries

        self%remembered_key = -1_int64
        do c = 1, min(candidates, KEPT_CONTACTS)
            if (self%kept_count(c) <= 0) cycle
            a = self%candidate_a(c)
            b = self%candidate_b(c)
            key = int(min(a, b), int64) * 2_int64**32 + int(max(a, b), int64)
            place = remembered_slot(key)
            do tries = 1, 8
                if (self%remembered_key(place) < 0) then
                    self%remembered_key(place) = key
                    self%remembered_occupant(1, place) = self%occupant_revision(min(a, b))
                    self%remembered_occupant(2, place) = self%occupant_revision(max(a, b))
                    self%remembered_count(place) = self%kept_count(c)
                    self%remembered_pushed(:, place) = self%kept_pushed(:, c)
                    self%remembered_normal(:, place) = merge(self%kept_normal(:, c), -self%kept_normal(:, c), a < b)
                    exit
                end if
                place = iand(place + 1, REMEMBERED - 1)
            end do
            if (tries > 8) then
                if (self%diagnostics%enabled) self%diagnostics%full(LIMIT_PRESSURE) = &
                    self%diagnostics%full(LIMIT_PRESSURE) + 1_int64
                call self%diagnostics%overflow(LIMIT_PRESSURE)
                call limit_miss("Druckgedächtnis: Streuversuche", 1, REMEMBERED)
            end if
        end do
    end subroutine remember_pushes

    ! Teilt die ersten count Kandidatenpaare in Gruppen, in denen kein beweglicher Körper zweimal vorkommt: Jedes
    ! Paar kommt der Reihe nach in die erste Gruppe, in der seine beiden Körper noch frei sind. color_order nennt
    ! die Paare nach Gruppen geordnet, color_start die Grenzen; colors ist die Zahl der Gruppen. Unbewegliche
    ! Körper zählen nicht, sie werden beim Auflösen nur gelesen.
    subroutine color_pairs(self, count, colors)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: count
        integer, intent(out) :: colors

        integer(int64) :: used
        integer :: c, a, b, color, k, next(0:MAX_COLORS)

        do k = 1, self%dynamic_count
            self%body_colors(self%dynamic_list(k)) = 0_int64
        end do
        self%color_start = 0
        colors = 0
        do c = 1, count
            a = self%candidate_a(c)
            b = self%candidate_b(c)
            used = 0_int64
            if (movable(self, a)) used = self%body_colors(a)
            if (movable(self, b)) used = ior(used, self%body_colors(b))
            color = trailz(not(used))
            if (color >= MAX_COLORS - 1) then
                color = MAX_COLORS - 1
            else
                if (movable(self, a)) self%body_colors(a) = ibset(self%body_colors(a), color)
                if (movable(self, b)) self%body_colors(b) = ibset(self%body_colors(b), color)
            end if
            self%color_of(c) = color
            self%color_start(color + 1) = self%color_start(color + 1) + 1
            colors = max(colors, color + 1)
        end do
        do color = 1, MAX_COLORS
            self%color_start(color) = self%color_start(color) + self%color_start(color - 1)
        end do
        next = self%color_start
        do c = 1, count
            next(self%color_of(c)) = next(self%color_of(c)) + 1
            self%color_order(next(self%color_of(c))) = c
        end do
    end subroutine color_pairs

end module bodies
