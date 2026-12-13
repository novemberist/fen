! Ein Modell, wie es ein Importer aus einer Datei liest: Dreiecksnetz und Teile mit je einem Material.
! Gemeinsame Form für alle Formate (OBJ, glTF); der Modell-Cache macht daraus GPU-Objekte.
module model_source
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t
    use :: height_import, only: height_parallax_settings
    use :: height_maps, only: height_assignment, HEIGHT_R8
    use :: animation, only: rig
    use :: collision_mesh, only: prepared_mesh_tree
    use :: meshes, only: mesh_data
    implicit none
    private

    public :: source_model, source_part, source_lod, source_name

    ! Wie die Deckkraft eines Teils zu behandeln ist.
    integer, parameter, public :: ALPHA_AUTO = 0     ! durchsichtig, wenn Deckkraft unter 1 oder das Bild Alpha hat
    integer, parameter, public :: ALPHA_OPAQUE = 1   ! immer deckend, auch wenn das Bild einen Alphakanal hat
    integer, parameter, public :: ALPHA_BLEND = 2    ! immer mit Blending
    integer, parameter, public :: ALPHA_MASK = 3     ! deckend, aber ausgestanzt: Bildpunkte unter alpha_cutoff entfallen

    ! Mischarten einer Umgebungskarte (source_part%environment_mode).
    integer, parameter, public :: ENVIRONMENT_ADD = 0, ENVIRONMENT_DOUBLE = 1

    ! Eingaben der UV-Programme, die ein Teil mitbringt (source_part%uv_present); dieselben Bits wie UV_USES_* in
    ! uv_programs.f90: UV-Lage 0, 1, 2, wirksame Farbe (_UV_COLOR), wirksame Normale (_UV_NORMAL).
    integer, parameter, public :: UV_INPUT_UV0 = 1, UV_INPUT_UV1 = 2, UV_INPUT_UV2 = 4, UV_INPUT_COLOR = 8, &
        UV_INPUT_NORMAL = 16

    ! Ein Bildname, den die Datei nannte, bevor eine Kartenregel ihn ersetzte.
    type :: source_name
        character(len=:), allocatable :: text
    end type source_name

    ! Ein zusammenhängender Bereich der Indizes, der mit einem Material gezeichnet wird.
    type :: source_part
        ! Nur ausdrücklich versionierte extras; Dekodierung im Hauptthread beim Bau.
        character(len=:), allocatable :: height_path
        integer(c_int8_t), allocatable :: height_bytes(:)
        integer :: height_encoding = HEIGHT_R8
        logical :: height_wrap = .true.
        type(height_assignment) :: height_parameters
        type(height_parallax_settings) :: parallax_settings
        character(len=:), allocatable :: material       ! Name des Materials; leer, wenn es keinen hat
        integer :: first_index = 0                      ! ab 0 gezählt
        integer :: index_count = 0
        ! Farbtextur: entweder ein Dateipfad oder die Bytes einer eingebetteten Bilddatei. Im zweiten Fall ist
        ! texture_path ein eindeutiger Name für den Textur-Cache. Beides leer: keine Textur.
        character(len=:), allocatable :: texture_path
        integer(c_int8_t), allocatable :: texture_bytes(:)
        ! Normalenkarte und die Karte für Rauheit (grüner Kanal) und Metall (blauer Kanal), jeweils wie die
        ! Farbtextur als Pfad oder als eingebettete Bytes. Nicht allozierter oder leerer Pfad: keine Karte.
        character(len=:), allocatable :: normal_path
        integer(c_int8_t), allocatable :: normal_bytes(:)
        character(len=:), allocatable :: surface_path
        integer(c_int8_t), allocatable :: surface_bytes(:)
        ! Verdeckungskarte (glTF occlusionTexture): Bild wie die Oberflächenkarte als Pfad oder eingebettete Bytes,
        ! dazu ihre Stärke (dasselbe Feld wie surface occlusion=; Vorgabe 1). occlusion_orm: Es ist dieselbe Karte
        ! wie Rauheit/Metall, R trägt die Verdeckung schon. occlusion_mix: eigenes Bild mit derselben wirksamen
        ! UV-Lage, R der Oberflächenkarte wird beim Laden ersetzt. Beides falsch: Die Karte bleibt ungenutzt (der
        ! Lader hat den Grund gemeldet).
        character(len=:), allocatable :: occlusion_path
        integer(c_int8_t), allocatable :: occlusion_bytes(:)
        real(c_float) :: occlusion_strength = 1.0_c_float
        logical :: occlusion_orm = .false.
        logical :: occlusion_mix = .false.
        ! Lichtkarte (vorberechnetes Licht, über die zweite Texturkoordinate gelesen), wie die Farbtextur als Pfad
        ! oder eingebettete Bytes, und der Faktor, mit dem ihre Werte gelten (alte Spiele legen oft die halbe
        ! Helligkeit ab: dann 2).
        character(len=:), allocatable :: lightmap_path
        integer(c_int8_t), allocatable :: lightmap_bytes(:)
        real(c_float) :: lightmap_scale = 1.0_c_float
        integer :: lightmap_size = 0 ! Erzeugte Karte ohne Quelldatei; 0: bestehender Dateiweg.
        ! Umgebungskarte (Material-Eigenschaft environment): ein Bild als Kugelkarte, gelesen an der Richtung, in die
        ! der Blick an der Fläche abprallt; wie die Farbtextur als Pfad oder eingebettete Bytes. Dazu die Stärke
        ! (environment_strength, Vorgabe 1) und die Mischart (environment_mode): ENVIRONMENT_ADD zählt das Bild als
        ! Glanz dazu, ENVIRONMENT_DOUBLE nimmt die beleuchtete Farbe mit dem Bild mal 2 (wie D3DTOP_MODULATE2X alter
        ! Spiele).
        character(len=:), allocatable :: environment_path
        integer(c_int8_t), allocatable :: environment_bytes(:)
        real(c_float) :: environment_strength = 1.0_c_float
        integer :: environment_mode = ENVIRONMENT_ADD
        real(c_float) :: base_color(3) = 1.0_c_float
        real(c_float) :: opacity = 1.0_c_float          ! 1 deckend, 0 unsichtbar
        real(c_float) :: metallic = 0.0_c_float         ! 0 Nichtmetall, 1 Metall
        real(c_float) :: roughness = 0.5_c_float        ! 0 spiegelglatt, 1 stumpf
        real(c_float) :: emissive(3) = 0.0_c_float      ! Eigenleuchten, linear
        ! Streuung unter der Oberfläche: Stärke von 0 (keine) bis 1 und die Farbe, die das Licht dabei annimmt
        ! (Laub: gelbgrün, Haut: rötlich, Wachs: warmweiß).
        real(c_float) :: scatter = 0.0_c_float
        real(c_float) :: scatter_color(3) = 1.0_c_float
        ! Klarlack: eine zweite, glatte Schicht über dem Material (Autolack, lackiertes Holz); Stärke und Rauheit.
        real(c_float) :: coat = 0.0_c_float
        real(c_float) :: coat_roughness = 0.05_c_float
        ! Samtglanz: Farbe eines weichen Schimmers bei streifendem Blick (Stoff, Samt, Pfirsichhaut).
        real(c_float) :: sheen(3) = 0.0_c_float
        ! Glanzanteil des Nichtmetalls (KHR_materials_specular oder die Material-Eigenschaften specular und
        ! specular_color): specular von 0 (kein Glanz, nur die stumpfe Farbe) bis 1 (die üblichen 4 %),
        ! specular_color färbt ihn. Metalle spiegeln unabhängig davon in ihrer Farbe.
        logical :: packed_surface = .false. ! CPU-PBR-Karte: R=AO, G=Rauheit, B=Metall, A=Emission.
        logical :: unlit = .false.  ! KHR_materials_unlit: ausschließlich Grundfarbe und Alpha
        character(len=:), allocatable :: specular_path, specular_color_path
        integer(c_int8_t), allocatable :: specular_bytes(:), specular_color_bytes(:)
        character(len=:), allocatable :: emissive_path
        integer(c_int8_t), allocatable :: emissive_bytes(:)
        real(c_float) :: emissive_strength = 1.0_c_float
        real(c_float) :: normal_scale = 1.0_c_float
        real(c_float) :: specular = 1.0_c_float
        real(c_float) :: specular_color(3) = 1.0_c_float
        ! Wandernde Textur: Verschiebung der Texturkoordinaten je Sekunde (Material-Eigenschaft uv_scroll).
        real(c_float) :: uv_scroll(2) = 0.0_c_float
        ! Gerichteter Glanz (gebürstetes Metall, Haar, Seide): Stärke von 0 bis 1 und Drehung der Rillen gegen die
        ! erste Texturkoordinate im Bogenmaß.
        real(c_float) :: grain = 0.0_c_float
        real(c_float) :: grain_turn = 0.0_c_float
        integer :: alpha_mode = ALPHA_AUTO
        ! Mischart „addieren“ (Material-Eigenschaft blend = "add"): Der Teil kommt zum Bild dazu, statt es zu
        ! verdecken (Leuchtrahmen, Glanz, Lichtschein). Er leuchtet dann selbst und gilt als durchsichtig.
        logical :: additive = .false.
        real(c_float) :: alpha_cutoff = 0.5_c_float     ! nur bei ALPHA_MASK
        ! Bei bewegten Modellen: Knoten des Gerüsts, zu dem die Eckpunkte dieses Teils gehören (sie liegen dann im
        ! Raum dieses Knotens). 0 bei starren Modellen.
        integer :: node = 0
        ! Haut des Gerüsts (ab 1), über deren Gelenke sich der Teil verformt; 0: der Teil hängt starr an node.
        integer :: skin = 0
        ! 2 bei doppelseitigen Teilen: Die Indizes sind dann zwei gleich große Hälften, die vordere mit denselben
        ! Dreiecken wie die hintere in umgekehrtem Umlauf über eigene Eckpunkte mit umgekehrter Normale (so legt sie
        ! der glTF-Lader an). Wer die Dreiecke eines Teils neu wählt (model_detail.f90), muss das erhalten.
        integer :: sides = 1
        ! Was die Datei selbst zu „zweiseitig“ sagt (doubleSided samt Blender-Ausnahme und extras.two_sided),
        ! unabhängig von einer Regel set-model-two-sided; sides ist die wirksame Wahl.
        logical :: file_two_sided = .false.
        ! Die Namen der Datei für Farbe, Normale, Oberfläche, Emission, wenn eine Kartenregel sie ersetzt hat
        ! (nicht angelegt: keine Regel, der wirksame Name ist der der Datei; leer: die Datei nannte keine Karte).
        type(source_name) :: file_maps(4)
        ! Eingaben der UV-Programme, die das Primitiv mitbringt (UV_INPUT_*; nur der glTF-Lader mit uv_programs
        ! setzt es genau, sonst gilt UV0 als vorhanden), und die Karten (Bit k-1 für MAP_* = k im glTF-Lader), die
        ! mit material_uvs eine eigene Lage oder Transformation wählen.
        integer :: uv_present = UV_INPUT_UV0
        integer :: map_custom = 0
        ! Rohe Attribute _MP_0.._MP_3 der Materialprogramme, die das Primitiv mitbringt (Bit k für _MP_k).
        integer :: attribute_present = 0
    end type source_part

    ! Eine gröbere Stufe des Netzes (model_detail.f90): andere Indizes über denselben Eckpunkten.
    type :: source_lod
        integer(c_int32_t), allocatable :: indices(:)   ! alle Teile hintereinander, ab 0 gezählt
        integer, allocatable :: first_index(:)          ! je Teil: erster Index in indices (ab 0) und Zahl
        integer, allocatable :: index_count(:)
        integer :: triangles = 0
        real(c_float) :: error = 0.0_c_float            ! in Einheiten des Modells
    end type source_lod

    type :: source_model
        type(prepared_mesh_tree), allocatable :: collision_tree
        type(mesh_data) :: mesh
        type(source_part), allocatable :: parts(:)
        ! Nur bei Modellen mit Bewegungsabläufen: Knoten und Abläufe.
        type(rig), allocatable :: skeleton
        ! Gröbere Stufen, von fein nach grob; nicht angelegt, solange niemand sie gerechnet hat.
        type(source_lod), allocatable :: lods(:)
        ! Stand der Kartenregeln dieses Pfads beim Lesen (model_map_rules, rule_generation). Ändert sich eine
        ! Regel nach dem Lesen im Hintergrund, liest der Bau neu.
        integer :: rule_generation = 0
    end type source_model

end module model_source
