! Area: assets
! Modultest für gltf_loader: ein Dreieck aus handgebautem JSON und Binärpuffer, mit verschiedenen Knoten.
program gltf_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t
    use :: animation, only: PATH_ROTATION, PATH_SCALE, PATH_TRANSLATION, PATH_WEIGHTS, matrix_count, morph_find, pose_matrices, &
        pose_weights, skin_offset
    use :: gltf_file, only: split_glb
    use :: gltf_loader, only: gltf_specular_notes, parse_gltf
    use :: model_source, only: ALPHA_BLEND, ENVIRONMENT_ADD, ENVIRONMENT_DOUBLE, source_model, source_part
    use :: model_reader, only: load_model_file
    implicit none

    character(len=*), parameter :: SCENE = '"scene":0,"scenes":[{"nodes":[0]}],'
    ! Accessoren und bufferViews des Dreiecks in binary: Orte, dann 16-Bit-Indizes.
    character(len=*), parameter :: ACCESSORS_16 = '{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3"},' // &
                                                  '{"bufferView":1,"componentType":5123,"count":3,"type":"SCALAR"}'
    character(len=*), parameter :: VIEWS_16 = '{"buffer":0,"byteOffset":0,"byteLength":36},' // &
                                              '{"buffer":0,"byteOffset":36,"byteLength":6}'
    real(c_float), parameter :: POSITIONS(9) = [0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0]
    integer(c_int16_t), parameter :: TRIANGLE(3) = [0_c_int16_t, 1_c_int16_t, 2_c_int16_t]

    type(source_model) :: model, looks, painted, morphing, room, mirrors
    real(c_float) :: morph_weights(16)
    integer :: part, seen, notes
    integer(c_int8_t), allocatable :: binary(:)
    character(len=:), allocatable :: error
    integer :: failures
    real(c_float) :: pose(4, 4, 2), moved(4)
    integer(c_int8_t), allocatable :: moving(:), skinned(:)
    real(c_float) :: bind(4, 4, 2)

    failures = 0
    seen = 0
    ! Puffer: neun Gleitkommazahlen (36 Bytes), drei 16-Bit-Indizes (6 Bytes), zwei Füllbytes.
    binary = [transfer(POSITIONS, [0_c_int8_t]), transfer(TRIANGLE, [0_c_int8_t]), 0_c_int8_t, 0_c_int8_t]

    call parse_gltf(document(SCENE, '{"scale":[2,2,2],"children":[1]},{"mesh":0,"translation":[1,0,0]}', "POSITION", 3), &
                    binary, "verz/", "test.glb", model, error)
    call check("verschachtelte Knoten: kein Fehler", len(error) == 0)
    call check("drei Eckpunkte, drei Indizes, ein Teil", &
               size(model%mesh%vertices, 2) == 3 .and. size(model%mesh%indices) == 3 .and. size(model%parts) == 1)
    call check("erst verschieben, dann vom Elternknoten skalieren", close_to(model%mesh%vertices(1:3, 2), [4.0, 0.0, 0.0]))
    call check("fehlende Normalen werden berechnet (+z)", close_to(model%mesh%vertices(4:6, 1), [0.0, 0.0, 1.0]))
    call check("fehlende Texturkoordinaten sind 0", all(model%mesh%vertices(7:8, :) == 0.0_c_float))
    call check("Indizes mit 16 Bit", all(model%mesh%indices == int([0, 1, 2], c_int32_t)))
    call check("Material: Name", model%parts(1)%material == "Lack")
    call check("Material: Grundfarbe und Deckkraft", close_to(model%parts(1)%base_color, [0.2, 0.4, 0.6]) .and. &
               close_to([model%parts(1)%opacity], [0.5]))
    call check("Material: Alpha-Modus BLEND", model%parts(1)%alpha_mode == ALPHA_BLEND)
    call check("Material: Metall und Rauheit", close_to([model%parts(1)%metallic, model%parts(1)%roughness], [0.25, 0.6]))
    call check("Material: Eigenleuchten", close_to(model%parts(1)%emissive, [0.5, 0.25, 0.0]))
    call check("Material: Normalenkarte", model%parts(1)%normal_path == "verz/normal.png")
    call check("Material: Karte für Rauheit und Metall", model%parts(1)%surface_path == "verz/rau.png")
    call check("Bild als Datei relativ zum Verzeichnis", model%parts(1)%texture_path == "verz/bild.png" .and. &
               .not. allocated(model%parts(1)%texture_bytes))

    call parse_gltf(document(SCENE, '{"mesh":0,"rotation":[0,0,0.70710678,0.70710678]}', "POSITION", 3), &
                    binary, "", "test.glb", model, error)
    call check("Quaternion: Vierteldrehung um z macht aus x y", &
               len(error) == 0 .and. close_to(model%mesh%vertices(1:3, 2), [0.0, 1.0, 0.0]))

    call parse_gltf(document(SCENE, '{"mesh":0,"matrix":[1,0,0,0, 0,1,0,0, 0,0,1,0, 5,6,7,1]}', "POSITION", 3), &
                    binary, "", "test.glb", model, error)
    call check("Matrix spaltenweise: letzte Spalte verschiebt", &
               len(error) == 0 .and. close_to(model%mesh%vertices(1:3, 1), [5.0, 6.0, 7.0]))

    call parse_gltf(document(SCENE, '{"mesh":0,"scale":[-1,1,1]}', "POSITION", 3), binary, "", "test.glb", model, error)
    call check("Spiegelung: Umlaufsinn wird gedreht", len(error) == 0 .and. all(model%mesh%indices == int([0, 2, 1], c_int32_t)))
    call check("Spiegelung: Normale zeigt weiter nach +z", close_to(model%mesh%vertices(4:6, 1), [0.0, 0.0, 1.0]))

    call parse_gltf(document("", '{"children":[1],"translation":[0,3,0]},{"mesh":0}', "POSITION", 3), &
                    binary, "", "test.glb", model, error)
    call check("ohne Szene gelten die Wurzelknoten", len(error) == 0 .and. size(model%mesh%indices) == 3 .and. &
               close_to(model%mesh%vertices(1:3, 1), [0.0, 3.0, 0.0]))

    ! Ein Knoten, der zweimal als Kind steht, würde ohne Gerüst sein Netz je Ebene verdoppeln (Kinder [i+1, i+1]).
    call parse_gltf(document("", duplicated_nodes(12), "POSITION", 3), binary, "", "test.glb", model, error)
    call check("Knoten mehrfach in der Szene wird auch ohne Gerüst abgelehnt", index(error, "mehrfach") > 0)

    call parse_gltf(document(SCENE, '{"mesh":0}', "POSITION", 3), binary(:0), "", "test.glb", model, error)
    call check("fehlender Binärabschnitt: Fehler", index(error, "Ende des Puffers") > 0)
    call parse_gltf(document(SCENE, '{"mesh":0}', "POSITION", 5), binary, "", "test.glb", model, error)
    call check("Accessor über das Pufferende: Fehler", index(error, "Ende des Puffers") > 0)
    call parse_gltf(document(SCENE, '{"mesh":0}', "COLOR_0", 3), binary, "", "test.glb", model, error)
    call check("Primitiv ohne POSITION: Fehler", index(error, "POSITION") > 0)
    call parse_gltf(document(SCENE, '{"children":[0]}', "POSITION", 3), binary, "", "test.glb", model, error)
    call check("Knoten im Kreis: Fehler statt Endlosschleife", len(error) > 0)
    call parse_gltf(document(SCENE, '{"name":"leer"}', "POSITION", 3), binary, "", "test.glb", model, error)
    ! Ohne Dreiecke ein gültiges Modell ohne Teile (wie eine leere Szene in Godot), ohne Gerüst ohne Abläufe.
    call check("Szene ohne Mesh: leeres Modell ohne Fehler", len(error) == 0 .and. size(model%parts) == 0 .and. &
               size(model%mesh%indices) == 0 .and. size(model%mesh%vertices, 2) == 0 .and. &
               .not. allocated(model%skeleton))
    call parse_gltf('{"asset":{"version":"2.0"}}', binary(:0), "", "test.glb", model, error)
    call check("ganz leere Datei: leeres Modell ohne Fehler", len(error) == 0 .and. size(model%parts) == 0 .and. &
               .not. allocated(model%skeleton))
    call parse_gltf('{"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[]}],"nodes":[{"name":"abseits"}],' // &
                    '"animations":[{"channels":[],"samplers":[]}]}', binary(:0), "", "test.glb", model, error)
    call check("Abläufe, aber kein Knoten in der Szene: kein Gerüst", len(error) == 0 .and. size(model%parts) == 0 .and. &
               .not. allocated(model%skeleton))
    call parse_gltf('{"asset":', binary, "", "test.glb", model, error)
    call check("ungültiges JSON: Fehler", index(error, "JSON") == 1)

    if (load_model_file("assets/models/unlit.gltf", looks, error)) then
        call check("Unlit-Erweiterung erkannt", all(looks%parts%unlit))
    else
        call check("Unlit-Datei lesbar", .false.)
    end if
    if (load_model_file("assets/models/unlit_plain.gltf", looks, error)) then
        call check("ohne Erweiterung beleuchtet", .not. any(looks%parts%unlit))
    else
        call check("Datei ohne Unlit lesbar", .false.)
    end if

    call check_converter_files()

    ! Bewegtes Modell: Hinter dem Dreieck stehen zwei Zeitpunkte (0 und 1), zwei Verschiebungen, zwei Drehungen
    ! und für die kubische Kurve sechs Skalierungen (je Zeitpunkt Tangente, Wert, Tangente).
    moving = [binary, transfer([0.0_c_float, 1.0_c_float], [0_c_int8_t]), &
              transfer([1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float, 4.0_c_float, 0.0_c_float], [0_c_int8_t]), &
              transfer([0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float, &
                        1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float], [0_c_int8_t]), &
              transfer([9.0_c_float, 9.0_c_float, 9.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, &
                        9.0_c_float, 9.0_c_float, 9.0_c_float, 9.0_c_float, 9.0_c_float, 9.0_c_float, &
                        3.0_c_float, 3.0_c_float, 3.0_c_float, 9.0_c_float, 9.0_c_float, 9.0_c_float], [0_c_int8_t])]
    ! Animationsbibliothek: Knoten und Abläufe, aber kein Netz. Gerüst und Abläufe wie mit Netz, keine Teile.
    call parse_gltf(library_document(), moving, "", "test.glb", model, error)
    call check("Bibliothek ohne Netz: kein Fehler, keine Teile", len(error) == 0 .and. size(model%parts) == 0 .and. &
               size(model%mesh%indices) == 0)
    call check("Bibliothek ohne Netz: Gerüst", allocated(model%skeleton))
    if (allocated(model%skeleton)) then
        call check("Bibliothek ohne Netz: zwei Knoten, zwei Abläufe", &
                   size(model%skeleton%parent) == 2 .and. size(model%skeleton%clips) == 2)
        if (size(model%skeleton%clips) == 2) then
            call check("Bibliothek ohne Netz: Ablauf Gehen", model%skeleton%clips(1)%name == "Gehen")
            call check("Bibliothek ohne Netz: Ereignisse", allocated(model%skeleton%clips(1)%event_times))
            if (allocated(model%skeleton%clips(1)%event_times)) &
                call check("Bibliothek ohne Netz: zwei Ereignisse", size(model%skeleton%clips(1)%event_times) == 2)
        end if
    end if
    call parse_gltf(moving_document(), moving, "", "test.glb", model, error)
    call check("bewegtes Modell: kein Fehler", len(error) == 0)
    call check("bewegtes Modell: Gerüst mit zwei Knoten, Eltern vor Kindern", allocated(model%skeleton))
    if (allocated(model%skeleton)) then
        associate (skeleton => model%skeleton)
            call check("Eltern der Knoten", size(skeleton%parent) == 2 .and. all(skeleton%parent == [0, 1]))
            call check("Eckpunkte bleiben im Raum ihres Knotens", close_to(model%mesh%vertices(1:3, 2), [1.0, 0.0, 0.0]))
            call check("Teil hängt am zweiten Knoten", model%parts(1)%node == 2)
            call check("Ereignisse aus den Eigenschaften des Ablaufs, Unlesbares entfällt", &
                       allocated(skeleton%clips(1)%event_times) .and. size(skeleton%clips(1)%event_times) == 2)
            if (allocated(skeleton%clips(1)%event_times)) then
                if (size(skeleton%clips(1)%event_times) == 2) &
                    call check("ihre Namen und Zeitpunkte", skeleton%clips(1)%event_names(1) == "Schritt" &
                               .and. skeleton%clips(1)%event_names(2) == "Schuss" &
                               .and. close_to(skeleton%clips(1)%event_times, [0.25, 0.75]))
            end if
            call check("Matrix zerlegt: Verschiebung", close_to(skeleton%translation(:, 1), [1.0, 2.0, 3.0]))
            call check("Matrix zerlegt: Skalierung", close_to(skeleton%scale(:, 1), [2.0, 2.0, 2.0]))
            call check("Matrix zerlegt: Vierteldrehung um z", &
                       close_to(skeleton%rotation(:, 1), [0.0, 0.0, 0.70710678, 0.70710678]))
            call pose_matrices(skeleton, 0, 0.0_c_float, pose)
            moved = matmul(pose(:, :, 2), [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
            call check("Ruhelage: Punkt durch beide Knoten", close_to(moved(1:3), [1.0, 6.0, 3.0]))
            call check("zwei Abläufe", size(skeleton%clips) == 2)
            if (size(skeleton%clips) == 2) then
                call check("Name aus der Datei", skeleton%clips(1)%name == "Gehen")
                call check("Ablauf ohne Namen bekommt eine Nummer", skeleton%clips(2)%name == "Ablauf 2")
                call check("Dauer ist der letzte Zeitpunkt", close_to([skeleton%clips(1)%duration], [1.0]))
                call check("Kanäle für Morph-Gewichte und fremde Knoten entfallen", &
                           size(skeleton%clips(1)%channels) == 2 .and. size(skeleton%clips(2)%channels) == 1)
                if (size(skeleton%clips(1)%channels) == 2 .and. size(skeleton%clips(2)%channels) == 1) then
                    associate (walk => skeleton%clips(1)%channels, grow => skeleton%clips(2)%channels(1))
                        call check("Kanal: Verschiebung des zweiten Knotens", walk(1)%node == 2 .and. &
                                   walk(1)%path == PATH_TRANSLATION .and. close_to(walk(1)%values(:, 2), [1.0, 4.0, 0.0]))
                        call check("Kanal: Drehung des ersten Knotens, springend", walk(2)%node == 1 .and. &
                                   walk(2)%path == PATH_ROTATION .and. walk(2)%stepped .and. .not. walk(1)%stepped)
                        call check("kubische Kurve: nur die Werte, ohne Tangenten", grow%path == PATH_SCALE .and. &
                                   size(grow%values, 2) == 2 .and. close_to(grow%values(:, 2), [3.0, 3.0, 3.0]))
                    end associate
                    ! Zur halben Zeit: Der zweite Knoten steht bei (1, 2, 0); die Wurzel hat noch die erste Drehung des
                    ! Ablaufs (keine), denn ihr Kanal springt erst am Ende. Also doppelte Größe, dann verschoben.
                    call pose_matrices(skeleton, 1, 0.5_c_float, pose)
                    moved = matmul(pose(:, :, 2), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
                    call check("Pose zur halben Zeit", close_to(moved(1:3), [3.0, 6.0, 3.0]))
                end if
            end if
        end associate
    end if
    call parse_gltf(moving_document(twice=.true.), moving, "", "test.glb", model, error)
    call check("bewegtes Modell, Knoten zweimal eingehängt: Fehler", index(error, "mehrfach") > 0)

    ! Haut über Knochen: Hinter dem Dreieck stehen je Eckpunkt vier Gelenknummern und vier Gewichte als Bytes
    ! (der zweite Eckpunkt nennt ein Gelenk, das es nicht gibt; der dritte verteilt sich 1 zu 4 auf beide Gelenke)
    ! und zwei Bindematrizen, die um 1 und um 2 nach unten schieben.
    bind = 0.0_c_float
    bind(1, 1, :) = 1.0_c_float
    bind(2, 2, :) = 1.0_c_float
    bind(3, 3, :) = 1.0_c_float
    bind(4, 4, :) = 1.0_c_float
    bind(2, 4, 1) = -1.0_c_float
    bind(2, 4, 2) = -2.0_c_float
    skinned = [binary, int([0, 0, 0, 0, 7, 0, 0, 0, 0, 1, 0, 0], c_int8_t), &
               int([-1, 0, 0, 0, -1, 0, 0, 0, 51, -52, 0, 0], c_int8_t), transfer(bind, [0_c_int8_t])]
    call parse_gltf(skinned_document("[1,3]"), skinned, "", "test.glb", model, error)
    call check("Haut: kein Fehler", len(error) == 0)
    call check("Haut: Gerüst und Gelenkdaten vorhanden", allocated(model%skeleton) .and. allocated(model%mesh%skin))
    if (allocated(model%skeleton) .and. allocated(model%mesh%skin)) then
        associate (skeleton => model%skeleton)
            call check("Haut: Gelenke als Knoten des Gerüsts", size(skeleton%skins) == 1 .and. size(skeleton%parent) == 4)
            if (size(skeleton%skins) == 1) then
                call check("Haut: Reihenfolge der Gelenke", all(skeleton%skins(1)%joints == [2, 3]))
                call check("Haut: Bindematrizen", close_to(skeleton%skins(1)%inverse_bind(1:3, 4, 2), [0.0, -2.0, 0.0]))
            end if
            call check("Haut: Matrizen je Exemplar", matrix_count(skeleton) == 6 .and. skin_offset(skeleton, 1) == 4)
            call check("Haut: Teil nennt seine Haut", model%parts(1)%skin == 1)
            call check("Haut: Gelenknummer außerhalb wird begrenzt", close_to(model%mesh%skin(1:4, 2), [1.0, 0.0, 0.0, 0.0]))
            call check("Haut: Gewichte aus Bytes, zusammen 1", close_to(model%mesh%skin(5:8, 3), [0.2, 0.8, 0.0, 0.0]))
        end associate
    end if
    call parse_gltf(skinned_document("[1,4]"), skinned, "", "test.glb", model, error)
    call check("Haut: Gelenk außerhalb der Szene ist ein Fehler", index(error, "außerhalb der Szene") > 0)
    ! Eine Haut ohne Gelenke: Ein Mesh mit skin:0 und JOINTS_0 fände im Hüllweg keine Matrix (Feld der Länge 0).
    call parse_gltf(skinned_document("[]"), skinned, "", "test.glb", model, error)
    call check("Haut ohne Gelenke ist ein Fehler", index(error, "ohne Gelenke") > 0)

    ! Eckpunktfarben und Verformungen aus den erzeugten Testmodellen.
    call check("Testmodell mit Eckpunktfarben ist ladbar", load_model_file("assets/models/painted.gltf", painted, error))
    if (allocated(painted%mesh%colors)) then
        call check("eine Farbe je Eckpunkt, aus normierten Bytes", size(painted%mesh%colors, 2) == size(painted%mesh%vertices, 2) &
                   .and. minval(painted%mesh%colors) >= 0.0_c_float .and. maxval(painted%mesh%colors) <= 1.0_c_float)
        ! Der erste Eckpunkt ist der obere Pol (0, 1, 0): halb rot, ganz grün, halb blau, deckend.
        call check("die Farbe folgt dem Ort des Eckpunkts", abs(painted%mesh%colors(2, 1) - 1.0_c_float) < 0.01_c_float &
                   .and. abs(painted%mesh%colors(1, 1) - 0.5_c_float) < 0.01_c_float .and. painted%mesh%colors(4, 1) == 1.0_c_float)
        call check("die untere Hälfte ist durchscheinend", abs(minval(painted%mesh%colors(4, :)) - 110.0 / 255.0) < 0.01)
    else
        call check("das Modell hat Eckpunktfarben", .false.)
    end if
    call check("ohne Verformungen bleibt es ein starres Modell", .not. allocated(painted%skeleton) &
               .and. .not. allocated(painted%mesh%morphs))

    call check("Testmodell mit Verformungen ist ladbar", load_model_file("assets/models/morphs.gltf", morphing, error))
    if (allocated(morphing%mesh%morphs) .and. allocated(morphing%skeleton)) then
        call check("drei Verformungen über alle Eckpunkte", size(morphing%mesh%morphs, 3) == 3 &
                   .and. size(morphing%mesh%morphs, 2) == size(morphing%mesh%vertices, 2))
        call check("Farben aus drei Gleitkommazahlen sind deckend", allocated(morphing%mesh%colors) &
                   .and. all(morphing%mesh%colors(4, :) == 1.0_c_float))
        ! Die Spitze hebt den oberen Pol (erster Eckpunkt) um 1,5 und lässt den unteren (letzter) stehen.
        call check("die Spitze hebt den oberen Pol und lässt den unteren", &
                   abs(morphing%mesh%morphs(2, 1, 2) - 1.5_c_float) < 1.0e-5_c_float &
                   .and. all(morphing%mesh%morphs(1:3, size(morphing%mesh%morphs, 2), 2) == 0.0_c_float))
        call check("nur die dritte Verformung ändert Normalen", all(morphing%mesh%morphs(4:6, :, 1:2) == 0.0_c_float) &
                   .and. any(morphing%mesh%morphs(4:6, :, 3) /= 0.0_c_float))
        call check("Namen der Verformungen", morph_find(morphing%skeleton, "Bauch") == 1 &
                   .and. morph_find(morphing%skeleton, "Platt") == 3 .and. morph_find(morphing%skeleton, "Nase") == 0)
        call check("die Gewichte stehen als letzte Matrix der Pose", matrix_count(morphing%skeleton) == 2)
        call check("zwei Abläufe, die Gewichte führen", size(morphing%skeleton%clips) == 2 &
                   .and. morphing%skeleton%clips(1)%channels(1)%path == PATH_WEIGHTS &
                   .and. size(morphing%skeleton%clips(1)%channels(1)%values, 1) == 3)
        call pose_weights(morphing%skeleton, 0, 0.0_c_float, morph_weights)
        call check("ohne Ablauf die Ruhewerte", all(morph_weights == 0.0_c_float))
        call pose_weights(morphing%skeleton, 1, 0.5_c_float, morph_weights)
        call check("Atmen zur halben Sekunde: der Bauch zur Hälfte", abs(morph_weights(1) - 0.5_c_float) < 1.0e-5_c_float &
                   .and. all(morph_weights(2:) == 0.0_c_float))
        call pose_weights(morphing%skeleton, 2, 2.0_c_float, morph_weights)
        call check("Wachsen nach zwei Sekunden: ganz platt", all(abs(morph_weights(1:3) - [0.0, 0.0, 1.0]) < 1.0e-5))
        call pose_weights(morphing%skeleton, 2, 1.0_c_float, morph_weights, 1, 1.0_c_float, 0.25_c_float)
        call check("Überblenden mischt die Gewichte beider Abläufe", abs(morph_weights(1) - 0.75_c_float) < 1.0e-5_c_float &
                   .and. abs(morph_weights(2) - 0.25_c_float) < 1.0e-5_c_float)
    else
        call check("das Modell hat Verformungen und ein Gerüst", .false.)
    end if

    ! Lichtkarte aus dem erzeugten Testraum.
    call check("Testraum mit Lichtkarte ist ladbar", load_model_file("assets/models/lit_room.gltf", room, error))
    if (allocated(room%mesh%second_uv) .and. allocated(room%parts)) then
        call check("eine zweite Texturkoordinate je Eckpunkt, innerhalb der Karte", &
                   size(room%mesh%second_uv, 2) == size(room%mesh%vertices, 2) &
                   .and. minval(room%mesh%second_uv) >= 0.0_c_float .and. maxval(room%mesh%second_uv) <= 1.0_c_float)
        call check("sie ist eine andere als die erste (die kachelt)", maxval(room%mesh%vertices(7:8, :)) > 1.5_c_float &
                   .and. any(room%mesh%second_uv /= room%mesh%vertices(7:8, :)))
        call check("das Material nennt seine Lichtkarte und ihren Faktor", allocated(room%parts(1)%lightmap_path) &
                   .and. abs(room%parts(1)%lightmap_scale - 2.0_c_float) < 1.0e-6_c_float)
        if (allocated(room%parts(1)%lightmap_path)) then
            call check("als Bild neben der Datei", index(room%parts(1)%lightmap_path, "lit_room_light.png") > 0 &
                       .and. index(room%parts(1)%texture_path, "uv_grid.png") > 0)
        end if
    else
        call check("der Raum hat zweite Texturkoordinaten", .false.)
    end if
    call check("Modelle ohne Lichtkarte lesen keine zweite Texturkoordinate", .not. allocated(painted%mesh%second_uv) &
               .and. .not. allocated(painted%parts(1)%lightmap_path))

    ! Umgebungskarten aus den erzeugten Testkugeln: vier Teile, der erste ohne, der zweite als Glanz mit Stärke 0,6,
    ! der dritte „mal 2“ mit Stärke 1, der vierte mit Stärke 0.
    call check("Testkugeln mit Umgebungskarten sind ladbar", load_model_file("assets/models/mirrors.gltf", mirrors, error))
    if (allocated(mirrors%parts)) then
        if (size(mirrors%parts) == 4) then
            call check("ein Material ohne die Eigenschaft hat keine Umgebungskarte", &
                       .not. allocated(mirrors%parts(1)%environment_path))
            call check("Umgebungskarte als Bild neben der Datei, Stärke und Mischart add", environment_is(mirrors%parts(2), &
                       0.6_c_float, ENVIRONMENT_ADD))
            call check("Mischart double", environment_is(mirrors%parts(3), 1.0_c_float, ENVIRONMENT_DOUBLE))
            call check("Stärke 0 bleibt 0, ohne Mischart gilt add", environment_is(mirrors%parts(4), 0.0_c_float, &
                       ENVIRONMENT_ADD))
        else
            call check("die Testkugeln haben vier Teile", .false.)
        end if
    else
        call check("die Testkugeln haben Teile", .false.)
    end if
    call check("Modelle ohne die Eigenschaft nennen keine Umgebungskarte, Vorgaben Stärke 1 und add", &
               .not. allocated(painted%parts(1)%environment_path) &
               .and. painted%parts(1)%environment_strength == 1.0_c_float &
               .and. painted%parts(1)%environment_mode == ENVIRONMENT_ADD)

    ! Materialien über das Grundmodell hinaus, aus dem erzeugten Testmodell: Streuung unter der Oberfläche über
    ! eigene Eigenschaften und über die Erweiterung von glTF, Klarlack, Samtglanz, gerichteter Glanz.
    call check("Testmodell mit erweiterten Materialien ist ladbar", load_model_file("assets/models/looks.gltf", looks, error))
    if (allocated(looks%parts)) then
        do part = 1, size(looks%parts)
            associate (p => looks%parts(part))
                select case (p%material)
                case ("Stumpf")
                    seen = seen + 1
                    call check("Stumpf: nichts davon", p%scatter == 0.0_c_float .and. p%coat == 0.0_c_float &
                               .and. all(p%sheen == 0.0_c_float) .and. p%grain == 0.0_c_float)
                case ("Haut")
                    seen = seen + 1
                    call check("Haut: Streuung aus den Eigenschaften des Materials", abs(p%scatter - 0.6_c_float) < 1.0e-5 &
                               .and. close_to(p%scatter_color, [1.0, 0.35, 0.25]))
                case ("Wachs")
                    call check("Wachs: wandernde Textur aus den Eigenschaften des Materials", &
                               close_to(p%uv_scroll, [0.25, -0.5]))
                case ("Autolack")
                    seen = seen + 1
                    call check("Autolack: Klarlack mit seiner Rauheit", p%coat == 1.0_c_float &
                               .and. abs(p%coat_roughness - 0.05_c_float) < 1.0e-5 .and. p%scatter == 0.0_c_float)
                case ("Samt")
                    seen = seen + 1
                    call check("Samt: Farbe des Samtglanzes", close_to(p%sheen, [0.55, 0.45, 0.9]))
                case ("Gebürstet")
                    seen = seen + 1
                    call check("Gebürstet: gerichteter Glanz entlang der Texturkoordinate", &
                               abs(p%grain - 0.9_c_float) < 1.0e-5 .and. p%grain_turn == 0.0_c_float)
                case ("Haar")
                    seen = seen + 1
                    call check("Haar: gerichteter Glanz, um ein Viertel gedreht", abs(p%grain - 0.85_c_float) < 1.0e-5 &
                               .and. abs(p%grain_turn - 2.0_c_float * atan(1.0_c_float)) < 1.0e-5)
                case ("Blatt")
                    seen = seen + 1
                    call check("Blatt: Streuung aus der Erweiterung für Durchscheinendes", abs(p%scatter - 0.9_c_float) < 1.0e-5 &
                               .and. close_to(p%scatter_color, [0.75, 0.95, 0.25]))
                end select
            end associate
        end do
    end if
    call check("alle sieben geprüften Materialien kamen vor", seen == 7)

    ! Doppelseitige Materialien bekommen ihre Dreiecke ein zweites Mal, umgekehrt: zwei Tafeln aus je zwei Dreiecken,
    ! die erste doppelseitig.
    call check("Testmodell mit doppelseitigem Material ist ladbar", load_model_file("assets/models/banner.gltf", looks, error))
    if (allocated(looks%parts)) then
        call check("die doppelseitige Tafel hat vier Dreiecke, die einseitige zwei", size(looks%parts) == 2 &
                   .and. looks%parts(1)%index_count == 12 .and. looks%parts(size(looks%parts))%index_count == 6)
        call check("der Teil merkt sich seine beiden Seiten", looks%parts(1)%sides == 2 .and. looks%parts(size(looks%parts))%sides == 1)
        call check("vier Eckpunkte kamen dazu, mit umgekehrter Normale", size(looks%mesh%vertices, 2) == 12 &
                   .and. all(looks%mesh%vertices(6, 1:4) == 1.0_c_float) .and. all(looks%mesh%vertices(6, 5:8) == -1.0_c_float))
    end if

    ! Mischart „addieren“ als Eigenschaft blend am Material.
    call check("Testmodell mit addierendem Material ist ladbar", load_model_file("assets/models/glow.gltf", looks, error))
    if (allocated(looks%parts)) then
        call check("blend = add macht den Teil addierend", size(looks%parts) == 1 .and. looks%parts(1)%additive &
                   .and. looks%parts(1)%material == "Glut")
    end if
    call check("dasselbe ohne die Eigenschaft ist ladbar", load_model_file("assets/models/glow_plain.gltf", looks, error))
    if (allocated(looks%parts)) call check("ohne die Eigenschaft ist nichts addierend", .not. any(looks%parts%additive))

    ! Glanzanteil des Nichtmetalls über KHR_materials_specular, aus den erzeugten Testkugeln: Faktor 1, 0,5, 0 und
    ! gefärbter Glanz ohne Faktor.
    call check("Testkugeln mit Glanzanteil sind ladbar", load_model_file("assets/models/speculars.gltf", looks, error))
    if (allocated(looks%parts)) then
        if (size(looks%parts) == 4) then
            call check("specularFactor 1, 0,5 und 0", specular_is(looks%parts(1), 1.0_c_float, [1.0_c_float, 1.0_c_float, &
                       1.0_c_float]) .and. specular_is(looks%parts(2), 0.5_c_float, [1.0_c_float, 1.0_c_float, 1.0_c_float]) &
                       .and. specular_is(looks%parts(3), 0.0_c_float, [1.0_c_float, 1.0_c_float, 1.0_c_float]))
            call check("specularColorFactor allein: der Faktor bleibt 1", specular_is(looks%parts(4), 1.0_c_float, &
                       [3.0_c_float, 1.0_c_float, 0.25_c_float]))
        else
            call check("die Testkugeln mit Glanzanteil haben vier Teile", .false.)
        end if
    end if
    call check("dieselben Kugeln ohne die Erweiterung sind ladbar", &
               load_model_file("assets/models/speculars_plain.gltf", looks, error))
    if (allocated(looks%parts)) then
        call check("ohne die Erweiterung gelten Faktor 1 und Farbe 1, 1, 1", all(looks%parts%specular == 1.0_c_float) &
                   .and. all([(all(looks%parts(part)%specular_color == 1.0_c_float), part = 1, size(looks%parts))]))
    end if
    ! Die einfachen Eigenschaften specular und specular_color; wo sie neben der Erweiterung stehen, gelten sie.
    call parse_gltf(with_material('"extras":{"specular":0.25,"specular_color":[0.5,1,2]},'), binary, "", "test.glb", &
                    model, error)
    call check("Eigenschaften specular und specular_color", len(error) == 0 .and. specular_is(model%parts(1), 0.25_c_float, &
               [0.5_c_float, 1.0_c_float, 2.0_c_float]))
    call parse_gltf(with_material('"extensions":{"KHR_materials_specular":{"specularFactor":0.75,' // &
                                  '"specularColorFactor":[0.1,0.2,0.3]}},"extras":{"specular":0},'), binary, "", "test.glb", &
                    model, error)
    call check("die Eigenschaft hat Vorrang vor der Erweiterung, je Wert für sich", len(error) == 0 &
               .and. specular_is(model%parts(1), 0.0_c_float, [0.1_c_float, 0.2_c_float, 0.3_c_float]))
    ! Fehlende Bildverweise der Erweiterung bleiben leer; die Faktoren gelten ohne Warnung.
    notes = gltf_specular_notes()
    call parse_gltf(with_material('"extensions":{"KHR_materials_specular":{"specularFactor":0.5,' // &
                                  '"specularTexture":{"index":0},"specularColorTexture":{"index":1}}},'), binary, "", &
                    "test.glb", model, error)
    call check("Fehlende Glanzbilder: der Faktor gilt", len(error) == 0 .and. gltf_specular_notes() == notes &
               .and. specular_is(model%parts(1), 0.5_c_float, [1.0_c_float, 1.0_c_float, 1.0_c_float]))
    call parse_gltf(with_material('"extensions":{"KHR_materials_specular":{"specularFactor":0.5,' // &
                                  '"specularTexture":{"index":0},"specularColorTexture":{"index":1}}},'), binary, "", &
                    "test.glb", model, error)
    call check("dieselbe Datei noch einmal: keine zweite Meldung", gltf_specular_notes() == notes)
    call parse_gltf(with_material('"extensions":{"KHR_materials_specular":{"specularColorTexture":{"index":1}}},'), binary, &
                    "", "test.glb", model, error)
    call check("eine andere Datei mit fehlendem Bild: keine Warnung", len(error) == 0 .and. gltf_specular_notes() == notes)
    call parse_gltf(with_material('"extensions":{"KHR_materials_specular":{"specularFactor":0.5}},'), binary, "", &
                    "test.glb", model, error)
    call check("ohne Texturen keine Meldung", len(error) == 0 .and. gltf_specular_notes() == notes)

    ! Verdeckung aus dem Material: occlusionTexture. ORM ist dasselbe Bild wie Rauheit/Metall (Textur 2 -> rau.png);
    ! ein eigenes Bild mit gleicher wirksamer UV-Wahl wird gemischt.
    call parse_gltf(with_material('"occlusionTexture":{"index":2},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture ORM: dieselbe Karte, nicht mischen", len(error) == 0 .and. &
               model%parts(1)%occlusion_orm .and. .not. model%parts(1)%occlusion_mix .and. &
               model%parts(1)%occlusion_path == "verz/rau.png" .and. &
               abs(model%parts(1)%occlusion_strength - 1.0_c_float) < 1.0e-6_c_float)
    call parse_gltf(with_material('"occlusionTexture":{"index":0},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture eigenes Bild: mischen", len(error) == 0 .and. &
               .not. model%parts(1)%occlusion_orm .and. model%parts(1)%occlusion_mix .and. &
               model%parts(1)%occlusion_path == "verz/bild.png")
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"strength":0.5},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture: strength 0,5", len(error) == 0 .and. &
               abs(model%parts(1)%occlusion_strength - 0.5_c_float) < 1.0e-6_c_float)
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"strength":2},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture: strength über 1 wird 1", len(error) == 0 .and. &
               abs(model%parts(1)%occlusion_strength - 1.0_c_float) < 1.0e-6_c_float)
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"strength":-1},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture: strength unter 0 wird 0", len(error) == 0 .and. &
               abs(model%parts(1)%occlusion_strength) < 1.0e-6_c_float)
    ! Eine ungültige UV-Lage der Verdeckungskarte weist das Modell nicht ab (read_choice würde sonst error setzen).
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"texCoord":5},'), binary, "verz/", "test.glb", model, error)
    call check("occlusionTexture mit ungültiger UV-Lage: Modell lädt, Karte ungenutzt", len(error) == 0 .and. &
               .not. model%parts(1)%occlusion_orm .and. .not. model%parts(1)%occlusion_mix)
    ! Eigene UV-Lage der Verdeckungskarte (texCoord 1 gegen 0 der Oberfläche): nur mit material-uvs wirksam.
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"texCoord":1},'), binary, "verz/", "test.glb", model, error)
    call check("ohne material-uvs gilt UV0: gleiche Wahl, mischen", len(error) == 0 .and. model%parts(1)%occlusion_mix)
    call parse_gltf(with_material('"occlusionTexture":{"index":0,"texCoord":1},'), binary, "verz/", "test.glb", model, error, &
                    material_uvs=.true.)
    call check("andere wirksame UV-Lage: Karte ungenutzt, Modell lädt", len(error) == 0 .and. &
               .not. model%parts(1)%occlusion_orm .and. .not. model%parts(1)%occlusion_mix)

    if (failures > 0) then
        print '(a, i0, a)', "gltf_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "gltf_check: alle Prüfungen bestanden"

contains

    ! Ob der Teil diesen Glanzanteil nennt.
    function specular_is(part, factor, color) result(matches)
        type(source_part), intent(in) :: part
        real(c_float), intent(in) :: factor, color(3)
        logical :: matches

        matches = abs(part%specular - factor) < 1.0e-6_c_float .and. all(abs(part%specular_color - color) < 1.0e-6_c_float)
    end function specular_is

    ! Das Dokument mit dem Dreieck, dessen Material addition (JSON, mit Komma am Ende) zusätzlich trägt.
    function with_material(addition) result(text)
        character(len=*), intent(in) :: addition
        character(len=:), allocatable :: text

        character(len=:), allocatable :: plain
        integer :: place

        plain = document(SCENE, '{"mesh":0}', "POSITION", 3)
        place = index(plain, '"alphaMode"')
        text = plain(:place - 1) // addition // plain(place:)
    end function with_material

    ! Ob der Teil die Umgebungskarte der Testdateien nennt, mit dieser Stärke und Mischart.
    function environment_is(part, strength, mode) result(matches)
        type(source_part), intent(in) :: part
        real(c_float), intent(in) :: strength
        integer, intent(in) :: mode
        logical :: matches

        matches = .false.
        if (.not. allocated(part%environment_path)) return
        matches = index(part%environment_path, "textures/environment.png") > 0 &
                  .and. abs(part%environment_strength - strength) < 1.0e-6_c_float .and. part%environment_mode == mode
    end function environment_is

    ! Dateien, wie sie selbst geschriebene Umwandler erzeugen: andere Indexbreiten, keine Indizes, verschachtelte
    ! Puffer, eingebettete Daten, Materialien ohne Angaben, Verweise ins Leere, abgeschnittene .glb.
    subroutine check_converter_files()
        character(len=*), parameter :: POSITION_VIEW = '{"buffer":0,"byteOffset":0,"byteLength":36}'
        character(len=*), parameter :: POSITION_ACCESSOR = '{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3"}'
        character(len=*), parameter :: TRIANGLE_PRIMITIVE = '{"attributes":{"POSITION":0},"indices":1}'
        ! Base64 der 44 Bytes von binary (neun Gleitkommazahlen, drei 16-Bit-Indizes, zwei Füllbytes).
        character(len=*), parameter :: BINARY_BASE64 = &
            "AAAAAAAAAAAAAAAAAACAPwAAAAAAAAAAAAAAAAAAgD8AAAAAAAABAAIAAAA="
        real(c_float), parameter :: INTERLEAVED(18) = [0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, &
                                                       0.0, 1.0, 0.0, 1.0, 0.0, 0.0]
        integer(c_int8_t), allocatable :: data(:), glb(:), split(:)
        character(len=:), allocatable :: json_text

        ! Indizes mit 8 und mit 32 Bit.
        data = [binary(:36), int([0, 1, 2, 0], c_int8_t)]
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, POSITION_ACCESSOR // ',{"bufferView":1,"componentType":5121,' // &
                               '"count":3,"type":"SCALAR"}', POSITION_VIEW // ',{"buffer":0,"byteOffset":36,"byteLength":3}', &
                               40), data, "", "test.glb", model, error)
        call check("Indizes mit 8 Bit", len(error) == 0 .and. all(model%mesh%indices == int([0, 1, 2], c_int32_t)))
        data = [binary(:36), transfer([0_c_int32_t, 1_c_int32_t, 2_c_int32_t], [0_c_int8_t])]
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, POSITION_ACCESSOR // ',{"bufferView":1,"componentType":5125,' // &
                               '"count":3,"type":"SCALAR"}', POSITION_VIEW // ',{"buffer":0,"byteOffset":36,"byteLength":12}', &
                               48), data, "", "test.glb", model, error)
        call check("Indizes mit 32 Bit", len(error) == 0 .and. all(model%mesh%indices == int([0, 1, 2], c_int32_t)))
        data = [binary(:36), transfer([0_c_int32_t, 1_c_int32_t, 7_c_int32_t], [0_c_int8_t])]
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, POSITION_ACCESSOR // ',{"bufferView":1,"componentType":5125,' // &
                               '"count":3,"type":"SCALAR"}', POSITION_VIEW // ',{"buffer":0,"byteOffset":36,"byteLength":12}', &
                               48), data, "", "test.glb", model, error)
        call check("Index auf einen Eckpunkt, den es nicht gibt: Fehler", index(error, "Eckpunkt") > 0)

        ! Ohne Indizes: je drei Eckpunkte ein Dreieck.
        call parse_gltf(custom('{"attributes":{"POSITION":0}}', POSITION_ACCESSOR, POSITION_VIEW, 44), binary, "", &
                        "test.glb", model, error)
        call check("Dreiecke ohne Indizes", len(error) == 0 .and. all(model%mesh%indices == int([0, 1, 2], c_int32_t)))

        ! Verschachtelt: Ort und Normale je Eckpunkt hintereinander, byteStride 24.
        data = transfer(INTERLEAVED, [0_c_int8_t])
        call parse_gltf(custom('{"attributes":{"POSITION":0,"NORMAL":1}}', &
                               POSITION_ACCESSOR // ',{"bufferView":0,"byteOffset":12,"componentType":5126,"count":3,' // &
                               '"type":"VEC3"}', '{"buffer":0,"byteOffset":0,"byteLength":72,"byteStride":24}', 72), &
                        data, "", "test.glb", model, error)
        call check("verschachtelter Puffer mit byteStride", len(error) == 0 .and. size(model%mesh%vertices, 2) == 3)
        if (len(error) == 0) call check("Orte und Normalen aus dem verschachtelten Puffer", &
                                        close_to(model%mesh%vertices(1:3, 2), [1.0, 0.0, 0.0]) &
                                        .and. close_to(model%mesh%vertices(4:6, 2), [0.0, 1.0, 0.0]) &
                                        .and. close_to(model%mesh%vertices(4:6, 3), [1.0, 0.0, 0.0]))
        ! Ungleichmäßig gestreckt: Die Normale (1, 1, 0) bei doppelter Breite wird (1, 2, 0), nicht (2, 1, 0).
        data = transfer([INTERLEAVED(1:3), 1.0, 1.0, 0.0, INTERLEAVED(7:18)], [0_c_int8_t])
        call parse_gltf(custom('{"attributes":{"POSITION":0,"NORMAL":1}}', &
                               POSITION_ACCESSOR // ',{"bufferView":0,"byteOffset":12,"componentType":5126,"count":3,' // &
                               '"type":"VEC3"}', '{"buffer":0,"byteOffset":0,"byteLength":72,"byteStride":24}', 72, &
                               node='{"mesh":0,"scale":[2,1,1]}'), data, "", "test.glb", model, error)
        call check("Normalen bei ungleichmäßiger Streckung stehen senkrecht auf der Fläche", len(error) == 0 &
                   .and. close_to(model%mesh%vertices(4:6, 1), [1.0 / sqrt(5.0), 2.0 / sqrt(5.0), 0.0]))
        ! Drehung als Quaternion, die keine Einheit ist: wie die Einheitsquaternion.
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node='{"mesh":0,"rotation":[0,0,2,2]}'), &
                        binary, "", "test.glb", model, error)
        call check("Quaternion ohne Einheitslänge wird normiert", &
                   len(error) == 0 .and. close_to(model%mesh%vertices(1:3, 2), [0.0, 1.0, 0.0]))
        ! Texturkoordinaten als normierte Zwei-Byte-Zahlen.
        data = [binary(:44), transfer(int([0, 0, -1, 0, 0, -1], c_int16_t), [0_c_int8_t])]
        call parse_gltf(custom('{"attributes":{"POSITION":0,"TEXCOORD_0":2},"indices":1}', ACCESSORS_16 // &
                               ',{"bufferView":2,"componentType":5123,"normalized":true,"count":3,"type":"VEC2"}', &
                               VIEWS_16 // ',{"buffer":0,"byteOffset":44,"byteLength":12}', 56), data, "", "test.glb", model, error)
        call check("Texturkoordinaten als normierte Ganzzahlen", len(error) == 0 &
                   .and. close_to(model%mesh%vertices(7:8, 2), [1.0, 0.0]) .and. close_to(model%mesh%vertices(7:8, 3), [0.0, 1.0]))

        ! Was der Lader nicht kann oder was nicht stimmt, ist ein Fehler mit Ursache.
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, '{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3",' // &
                               '"sparse":{"count":1,"indices":{"bufferView":1,"componentType":5123},' // &
                               '"values":{"bufferView":0}}},' // ACCESSORS_16(len(POSITION_ACCESSOR) + 2:), VIEWS_16, 44), &
                        binary, "", "test.glb", model, error)
        call check("dünn besetzter Accessor: Fehler, der es sagt", index(error, "dünn besetzt") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, '{"bufferView":0,"componentType":5126,"count":4,"type":"VEC2"},' // &
                               ACCESSORS_16(len(POSITION_ACCESSOR) + 2:), VIEWS_16, 44), binary, "", "test.glb", model, error)
        call check("Ort als VEC2: Fehler mit dem Typ", index(error, "VEC2") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, '{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3"},' // &
                               ACCESSORS_16(len(POSITION_ACCESSOR) + 2:), &
                               '{"buffer":0,"byteOffset":0,"byteLength":24},' // VIEWS_16(len(POSITION_VIEW) + 2:), 44), &
                        binary, "", "test.glb", model, error)
        call check("Accessor über das Ende seines bufferView: Fehler", index(error, "bufferView") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, '{"bufferView":0,"componentType":5126,"count":1e30,"type":"VEC3"},' // &
                               ACCESSORS_16(len(POSITION_ACCESSOR) + 2:), VIEWS_16, 44), binary, "", "test.glb", model, error)
        call check("riesige Anzahl: Fehler statt Überlauf", len(error) > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, &
                               '{"buffer":0,"byteOffset":2147483000,"byteLength":36},' // VIEWS_16(len(POSITION_VIEW) + 2:), &
                               44), binary, "", "test.glb", model, error)
        call check("bufferView weit hinter dem Puffer: Fehler", index(error, "Puffers") > 0)

        ! Verweise ins Leere.
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node='{"mesh":5}'), binary, "", "test.glb", &
                        model, error)
        call check("Verweis auf ein Mesh, das es nicht gibt: Fehler", index(error, "Mesh") > 0)
        call parse_gltf(custom('{"attributes":{"POSITION":9},"indices":1}', ACCESSORS_16, VIEWS_16, 44), binary, "", &
                        "test.glb", model, error)
        call check("Verweis auf einen Accessor, den es nicht gibt: Fehler", index(error, "Accessor") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, '{"bufferView":7,"componentType":5126,"count":3,"type":"VEC3"},' // &
                               ACCESSORS_16(len(POSITION_ACCESSOR) + 2:), VIEWS_16, 44), binary, "", "test.glb", model, error)
        call check("Verweis auf einen bufferView, den es nicht gibt: Fehler", index(error, "bufferView") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, &
                               '{"buffer":3,"byteOffset":0,"byteLength":36},' // VIEWS_16(len(POSITION_VIEW) + 2:), 44), &
                        binary, "", "test.glb", model, error)
        call check("Verweis auf einen Puffer, den es nicht gibt: Fehler", index(error, "Puffer") > 0)
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, buffer_uri="fehlt.bin"), binary, "verz/", &
                        "test.gltf", model, error)
        call check("Puffer in einer Datei, die es nicht gibt: Fehler mit ihrem Namen", index(error, "verz/fehlt.bin") > 0)
        call parse_gltf(custom('{"attributes":{"POSITION":0},"indices":1,"material":7}', ACCESSORS_16, VIEWS_16, 44, &
                               images=.true.), binary, "", "test.glb", model, error)
        call check("Material, das es nicht gibt: das Grundmaterial", len(error) == 0 .and. model%parts(1)%material == "" &
                   .and. all(model%parts(1)%base_color == 1.0_c_float) .and. len(model%parts(1)%texture_path) == 0)
        call parse_gltf(custom('{"attributes":{"POSITION":0},"indices":1,"material":0}', ACCESSORS_16, VIEWS_16, 44, &
                               materials='{}'), binary, "", "test.glb", model, error)
        call check("Material ohne Angaben: weiß, deckend, Faktoren wie in glTF vorgegeben", len(error) == 0 &
                   .and. all(model%parts(1)%base_color == 1.0_c_float) .and. model%parts(1)%opacity == 1.0_c_float &
                   .and. model%parts(1)%metallic == 1.0_c_float .and. model%parts(1)%roughness == 1.0_c_float &
                   .and. model%parts(1)%alpha_mode /= ALPHA_BLEND)
        call parse_gltf(custom('{"attributes":{"POSITION":0},"indices":1,"material":0}', ACCESSORS_16, VIEWS_16, 44, &
                               materials='{"pbrMetallicRoughness":{"baseColorTexture":{"index":4}}}', images=.true.), &
                        binary, "", "test.glb", model, error)
        call check("Textur, die es nicht gibt: keine", len(error) == 0 .and. len(model%parts(1)%texture_path) == 0)

        ! Eingebettet als data:-URI: der Puffer und ein Bild.
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, &
                               buffer_uri="data:application/octet-stream;base64," // BINARY_BASE64), &
                        binary(:0), "", "test.gltf", model, error)
        call check("Puffer als data:-URI", len(error) == 0 .and. close_to(model%mesh%vertices(1:3, 3), [0.0, 1.0, 0.0]) &
                   .and. all(model%mesh%indices == int([0, 1, 2], c_int32_t)))
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, buffer_uri="data:;base64,AA$A"), &
                        binary(:0), "", "test.gltf", model, error)
        call check("kaputtes Base64: Fehler", index(error, "Base64") > 0)
        call parse_gltf(custom('{"attributes":{"POSITION":0},"indices":1,"material":0}', ACCESSORS_16, VIEWS_16, 44, &
                               materials='{"pbrMetallicRoughness":{"baseColorTexture":{"index":0}}}', &
                               image_uri="data:image/png;base64,iVBORw0KGgo="), binary, "", "bild.gltf", model, error)
        call check("Bild als data:-URI: die Bytes, unter eigenem Namen", len(error) == 0 &
                   .and. model%parts(1)%texture_path == "bild.gltf#image0" .and. allocated(model%parts(1)%texture_bytes))
        if (allocated(model%parts(1)%texture_bytes)) call check("und die Bytes stimmen (Anfang einer PNG-Datei)", &
            size(model%parts(1)%texture_bytes) == 8 .and. model%parts(1)%texture_bytes(2) == int(iachar("P"), c_int8_t))

        ! Eigenschaften der Knoten (extras): als Zeilen Name=Wert im Gerüst, auch ohne Bewegungsabläufe, sobald ein
        ! Knoten limb nennt. Texte, Zahlen, Wahrheitswerte und Reihen von Zahlen kommen an, Objekte nicht.
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node= &
            '{"name":"Becken","mesh":0,"children":[1,2],"extras":{"limb":true,"shape":"box"}},' // &
            '{"name":"Bein","extras":{"limb":true,"joint":"cone","swing":60,"twist":25.5,"tilt":[20,0],' // &
            '"low":-10,"high":140,"sonst":{"x":1},"gemischt":[1,"a"]}},{"name":"Fuß"}'), binary, "", "test.glb", model, error)
        call check("Eigenschaften der Knoten: kein Fehler, Gerüst mit drei Knoten", len(error) == 0 .and. allocated(model%skeleton))
        if (allocated(model%skeleton)) then
            call check("Eigenschaften der Knoten: angelegt", allocated(model%skeleton%properties))
            if (allocated(model%skeleton%properties)) then
                associate (notes => model%skeleton%properties)
                    call check("Wahrheitswert und Text", size(notes) == 3 .and. has_line(notes(1), "limb=true") &
                               .and. has_line(notes(1), "shape=box"))
                    call check("Gelenk, Zahlen und eine Reihe von Zahlen", has_line(notes(2), "joint=cone") &
                               .and. has_line(notes(2), "swing=60.00000") .and. has_line(notes(2), "twist=25.50000") &
                               .and. has_line(notes(2), "tilt=20.00000 0.000000") .and. has_line(notes(2), "low=-10.00000") &
                               .and. has_line(notes(2), "high=140.0000"))
                    call check("Objekte und gemischte Reihen entfallen", index(notes(2), "sonst") == 0 &
                               .and. index(notes(2), "gemischt") == 0)
                    call check("ein Knoten ohne Eigenschaften hat keine", len_trim(notes(3)) == 0)
                end associate
            end if
        end if
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node='{"name":"Kiste","mesh":0,' // &
                               '"extras":{"farbe":"rot"}}'), binary, "", "test.glb", model, error)
        call check("Eigenschaften ohne limb machen kein Gerüst", len(error) == 0 .and. .not. allocated(model%skeleton))
        ! Die Eigenschaft hidden: Das Modell behält seine Knoten, und wahr heißt, der Knoten beginnt ausgeblendet
        ! (als Wahrheitswert, als Zahl wie aus Blender oder als Text).
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node= &
            '{"name":"Waffe","mesh":0,"children":[1,2,3]},{"name":"Feuer","extras":{"hidden":true}},' // &
            '{"name":"Visier","extras":{"hidden":0}},{"name":"Riemen","extras":{"hidden":1}}'), &
            binary, "", "test.glb", model, error)
        call check("hidden: kein Fehler, Gerüst mit vier Knoten", len(error) == 0 .and. allocated(model%skeleton))
        if (allocated(model%skeleton)) then
            call check("hidden: wahr und eine Zahl ungleich 0 blenden aus, 0 und ohne Angabe nicht", &
                       allocated(model%skeleton%hidden))
            if (allocated(model%skeleton%hidden)) then
                call check("hidden: je Knoten", size(model%skeleton%hidden) == 4 &
                           .and. all(model%skeleton%hidden .eqv. [.false., .true., .false., .true.]))
            end if
        end if
        call parse_gltf(custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44, node='{"name":"Kiste","mesh":0,' // &
                               '"extras":{"hidden":false}}'), binary, "", "test.glb", model, error)
        call check("hidden false: Gerüst bleibt, nichts beginnt ausgeblendet", len(error) == 0 &
                   .and. allocated(model%skeleton))
        if (allocated(model%skeleton)) call check("hidden false: keine Vorgabe", .not. allocated(model%skeleton%hidden))

        ! Als .glb: ganz lesbar, abgeschnitten ein Fehler.
        json_text = custom(TRIANGLE_PRIMITIVE, ACCESSORS_16, VIEWS_16, 44)
        glb = make_glb(json_text, binary)
        call split_glb(glb(:4), json_text, split, error)
        call check("Vier Bytes ohne GLB-Kopf bleiben Text", len(error) == 0 .and. json_text == "glTF" .and. size(split) == 0)
        call split_glb(glb, json_text, split, error)
        call check("GLB: Abschnitte getrennt", len(error) == 0 .and. size(split) == 44)
        if (len(error) == 0) call parse_gltf(json_text, split, "", "test.glb", model, error)
        call check("GLB: lesbar", len(error) == 0 .and. size(model%mesh%indices) == 3)
        call split_glb(glb(:size(glb) - 10), json_text, split, error)
        call check("abgeschnittene GLB: Fehler", index(error, "Dateiende") > 0)
        glb(13:16) = transfer(2147483000_c_int32_t, [0_c_int8_t])
        call split_glb(glb, json_text, split, error)
        call check("GLB mit riesiger Länge eines Abschnitts: Fehler", index(error, "Dateiende") > 0)
    end subroutine check_converter_files

    ! Ob text (Zeilen, durch Zeilenumbruch getrennt) die Zeile line enthält.
    function has_line(text, line) result(found)
        character(len=*), intent(in) :: text, line
        logical :: found

        found = index(achar(10) // trim(text) // achar(10), achar(10) // line // achar(10)) > 0
    end function has_line

    ! Ein Dokument mit einem Knoten, einem Mesh aus einem Primitiv und den gegebenen Accessoren und bufferViews über
    ! einen Puffer von buffer_length Bytes (ohne buffer_uri der Binärabschnitt).
    function custom(primitive, accessors, views, buffer_length, node, materials, buffer_uri, images, image_uri) result(text)
        character(len=*), intent(in) :: primitive, accessors, views
        integer, intent(in) :: buffer_length
        character(len=*), intent(in), optional :: node, materials, buffer_uri, image_uri
        logical, intent(in), optional :: images
        character(len=:), allocatable :: text

        character(len=12) :: length

        write (length, '(i0)') buffer_length
        text = '{"asset":{"version":"2.0"},' // SCENE // '"nodes":['
        if (present(node)) then
            text = text // node
        else
            text = text // '{"mesh":0}'
        end if
        text = text // '],"meshes":[{"primitives":[' // primitive // ']}],'
        if (present(materials)) text = text // '"materials":[' // materials // '],'
        if (present(images)) text = text // '"textures":[{"source":0}],"images":[{"uri":"bild.png"}],'
        if (present(image_uri)) text = text // '"textures":[{"source":0}],"images":[{"uri":"' // image_uri // '"}],'
        text = text // '"buffers":[{"byteLength":' // trim(length)
        if (present(buffer_uri)) text = text // ',"uri":"' // buffer_uri // '"'
        text = text // '}],"bufferViews":[' // views // '],"accessors":[' // accessors // ']}'
    end function custom

    ! Eine GLB-Datei aus JSON und Binärabschnitt (beide auf vier Bytes aufgefüllt).
    function make_glb(json_text, data) result(file)
        character(len=*), intent(in) :: json_text
        integer(c_int8_t), intent(in) :: data(:)
        integer(c_int8_t), allocatable :: file(:)

        integer(c_int8_t), allocatable :: text_bytes(:), padded(:)
        integer :: i

        text_bytes = [transfer(json_text, [0_c_int8_t], len(json_text)), &
                      [(int(iachar(" "), c_int8_t), i = 1, modulo(-len(json_text), 4))]]
        padded = [data, [(0_c_int8_t, i = 1, modulo(-size(data), 4))]]
        file = [transfer([1179937895_c_int32_t, 2_c_int32_t, int(28 + size(text_bytes) + size(padded), c_int32_t), &
                          int(size(text_bytes), c_int32_t), 1313821514_c_int32_t], [0_c_int8_t]), text_bytes, &
                transfer([int(size(padded), c_int32_t), 5130562_c_int32_t], [0_c_int8_t]), padded]
    end function make_glb

    ! Knoten 0 bis levels-1: jeder hängt seinen Nachfolger zweimal ein, der letzte trägt das Dreieck. Ohne
    ! Mehrfachprüfung hinge das Netz 2^(levels-1) mal in der Szene.
    function duplicated_nodes(levels) result(nodes)
        integer, intent(in) :: levels
        character(len=:), allocatable :: nodes

        character(len=8) :: child
        integer :: i

        nodes = ""
        do i = 0, levels - 1
            if (i > 0) nodes = nodes // ","
            if (i < levels - 1) then
                write (child, '(i0)') i + 1
                nodes = nodes // '{"children":[' // trim(child) // ',' // trim(child) // ']}'
            else
                nodes = nodes // '{"mesh":0}'
            end if
        end do
    end function duplicated_nodes

    ! Ein glTF-Dokument mit einem Dreieck; variabel sind Szene, Knoten, Name des Attributs und Zahl der Positionen.
    function document(scene_json, nodes, attribute, position_count) result(text)
        character(len=*), intent(in) :: scene_json, nodes, attribute
        integer, intent(in) :: position_count
        character(len=:), allocatable :: text

        character(len=8) :: count

        write (count, '(i0)') position_count
        text = '{"asset":{"version":"2.0"},' // scene_json // '"nodes":[' // nodes // '],' // &
               '"meshes":[{"primitives":[{"attributes":{"' // attribute // '":0},"indices":1,"material":0}]}],' // &
               '"materials":[{"name":"Lack","alphaMode":"BLEND","pbrMetallicRoughness":' // &
               '{"baseColorFactor":[0.2,0.4,0.6,0.5],"metallicFactor":0.25,"roughnessFactor":0.6,' // &
               '"baseColorTexture":{"index":0},"metallicRoughnessTexture":{"index":2}},' // &
               '"normalTexture":{"index":1},"emissiveFactor":[0.5,0.25,0]}],' // &
               '"textures":[{"source":0},{"source":1},{"source":2}],' // &
               '"images":[{"uri":"bild.png"},{"uri":"normal.png"},{"uri":"rau.png"}],' // &
               '"buffers":[{"byteLength":44}],' // &
               '"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36},{"buffer":0,"byteOffset":36,"byteLength":6}],' // &
               '"accessors":[{"bufferView":0,"componentType":5126,"count":' // trim(count) // ',"type":"VEC3"},' // &
               '{"bufferView":1,"componentType":5123,"count":3,"type":"SCALAR"}]}'
    end function document

    ! Wie document, aber mit Wurzelknoten als Matrix (Vierteldrehung um z, doppelte Größe, verschoben), einem Kind
    ! mit dem Dreieck und zwei Bewegungsabläufen. twice hängt das Kind ein zweites Mal in die Szene.
    function moving_document(twice) result(text)
        logical, intent(in), optional :: twice
        character(len=:), allocatable :: text

        character(len=:), allocatable :: roots

        roots = "[0]"
        if (present(twice)) then
            if (twice) roots = "[0,1]"
        end if
        text = '{"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":' // roots // '}],' // &
               '"nodes":[{"matrix":[0,2,0,0, -2,0,0,0, 0,0,2,0, 1,2,3,1],"children":[1]},' // &
               '{"mesh":0,"translation":[1,0,0]},{"name":"nicht in der Szene"}],' // &
               '"meshes":[{"primitives":[{"attributes":{"POSITION":0},"indices":1}]}],' // &
               '"animations":[{"name":"Gehen","channels":[' // &
               '{"sampler":0,"target":{"node":1,"path":"translation"}},' // &
               '{"sampler":1,"target":{"node":0,"path":"rotation"}},' // &
               '{"sampler":0,"target":{"node":1,"path":"weights"}},' // &
               '{"sampler":0,"target":{"node":2,"path":"translation"}}],' // &
               '"samplers":[{"input":2,"output":3},{"input":2,"output":4,"interpolation":"STEP"}],' // &
               '"extras":{"events":"Schritt@0.25, Schuss @ 0.75,kaputt,leer@,Zahl@x1"}},' // &
               '{"channels":[{"sampler":0,"target":{"node":1,"path":"scale"}}],' // &
               '"samplers":[{"input":2,"output":5,"interpolation":"CUBICSPLINE"}]}],' // &
               '"buffers":[{"byteLength":180}],' // &
               '"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36},{"buffer":0,"byteOffset":36,"byteLength":6},' // &
               '{"buffer":0,"byteOffset":44,"byteLength":8},{"buffer":0,"byteOffset":52,"byteLength":24},' // &
               '{"buffer":0,"byteOffset":76,"byteLength":32},{"buffer":0,"byteOffset":108,"byteLength":72}],' // &
               '"accessors":[{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3"},' // &
               '{"bufferView":1,"componentType":5123,"count":3,"type":"SCALAR"},' // &
               '{"bufferView":2,"componentType":5126,"count":2,"type":"SCALAR"},' // &
               '{"bufferView":3,"componentType":5126,"count":2,"type":"VEC3"},' // &
               '{"bufferView":4,"componentType":5126,"count":2,"type":"VEC4"},' // &
               '{"bufferView":5,"componentType":5126,"count":6,"type":"VEC3"}]}'
    end function moving_document

    ! Wie moving_document, aber ohne Verweis auf das Netz: eine Animationsbibliothek nur mit Knoten und Abläufen.
    function library_document() result(text)
        character(len=:), allocatable :: text

        integer :: at

        text = moving_document()
        at = index(text, '"mesh":0,')
        if (at == 0) error stop "library_document: moving_document nennt kein Netz mehr"
        text = text(:at - 1) // text(at + len('"mesh":0,'):)
    end function library_document

    ! Ein Dreieck mit Haut über zwei Gelenke (die Knoten 1 und 3, übereinander); joints nennt die Gelenke der Haut.
    function skinned_document(joints) result(text)
        character(len=*), intent(in) :: joints
        character(len=:), allocatable :: text

        text = '{"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[0]}],' // &
               '"nodes":[{"children":[1,2]},{"translation":[0,1,0],"children":[3]},{"mesh":0,"skin":0},' // &
               '{"translation":[0,1,0]},{"name":"nicht in der Szene"}],' // &
               '"skins":[{"joints":' // joints // ',"inverseBindMatrices":4}],' // &
               '"meshes":[{"primitives":[{"attributes":{"POSITION":0,"JOINTS_0":2,"WEIGHTS_0":3},"indices":1}]}],' // &
               '"buffers":[{"byteLength":196}],' // &
               '"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36},{"buffer":0,"byteOffset":36,"byteLength":6},' // &
               '{"buffer":0,"byteOffset":44,"byteLength":12},{"buffer":0,"byteOffset":56,"byteLength":12},' // &
               '{"buffer":0,"byteOffset":68,"byteLength":128}],' // &
               '"accessors":[{"bufferView":0,"componentType":5126,"count":3,"type":"VEC3"},' // &
               '{"bufferView":1,"componentType":5123,"count":3,"type":"SCALAR"},' // &
               '{"bufferView":2,"componentType":5121,"count":3,"type":"VEC4"},' // &
               '{"bufferView":3,"componentType":5121,"count":3,"type":"VEC4","normalized":true},' // &
               '{"bufferView":4,"componentType":5126,"count":2,"type":"MAT4"}]}'
    end function skinned_document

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
            if (allocated(error)) then
                if (len(error) > 0) print '(2a)', "  Meldung des Laders: ", error
            end if
        end if
    end subroutine check

end program gltf_check
