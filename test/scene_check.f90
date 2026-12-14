! Area: assets
! Modultest für scene_source und die Zerlegung von Matrizen: Knotenbaum, Lage in der Welt, Eigenschaften, Modelle,
! Lichter, Kamera.
program scene_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: compose, decompose, inverse_affine, identity
    use :: scene_source
    implicit none

    real(c_float), parameter :: QUARTER = 2.0_c_float * atan(1.0_c_float)
    type(scene_description) :: scene
    character(len=:), allocatable :: error
    real(c_float) :: m(4, 4), position(3), rotation(3), scale(3)
    integer :: failures

    failures = 0

    ! Zerlegen ist die Umkehrung von compose, auch mit Streckung je Achse.
    m = compose([1.0_c_float, 2.0_c_float, 3.0_c_float], [0.3_c_float, -1.2_c_float, 0.7_c_float], &
                [2.0_c_float, 0.5_c_float, 1.5_c_float])
    call decompose(m, position, rotation, scale)
    call check("zerlegen: Ort", close_to(position, [1.0, 2.0, 3.0]))
    call check("zerlegen: Drehwinkel", close_to(rotation, [0.3, -1.2, 0.7]))
    call check("zerlegen: Größe je Achse", close_to(scale, [2.0, 0.5, 1.5]))
    call check("Kehrwert mal Matrix ist die Einheitsmatrix", maxval(abs(matmul(inverse_affine(m), m) - identity())) < 1.0e-5)
    m = compose([0.0_c_float, 0.0_c_float, 0.0_c_float], [-QUARTER, 0.4_c_float, 0.0_c_float], &
                [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call decompose(m, position, rotation, scale)
    call check("senkrecht geneigt: dieselbe Matrix kommt wieder heraus", &
               maxval(abs(compose(position, rotation, scale) - m)) < 1.0e-4)
    m = compose([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.2_c_float, 0.4_c_float, 0.1_c_float], &
                [-1.0_c_float, 1.0_c_float, 2.0_c_float])
    call decompose(m, position, rotation, scale)
    call check("Spiegelung landet als negative Größe in x", close_to(scale, [-1.0, 1.0, 2.0]) .and. &
               maxval(abs(compose(position, rotation, scale) - m)) < 1.0e-4)

    call parse_gltf_scene(document(), "folder/scene.glb", scene, error)
    call check("Szene: kein Fehler", len(error) == 0)
    call check("fünf Knoten in der Szene, der sechste hängt nicht darin", size(scene%nodes) == 5)
    if (size(scene%nodes) == 5) then
        associate (nodes => scene%nodes)
            call check("Eltern stehen vor ihren Kindern", all(nodes%parent == [0, 1, 2, 0, 0]))
            call check("Namen", nodes(1)%name == "Wurzel" .and. nodes(3)%name == "Kiste")
            ! Wurzel: um (10, 0, 0) verschoben und doppelt so groß. Arm: Vierteldrehung um y, um (1, 0, 0) versetzt.
            call check("Lage der Wurzel", close_to(nodes(1)%position, [10.0, 0.0, 0.0]) .and. close_to(nodes(1)%scale, [2.0, 2.0, 2.0]))
            call check("Kind: Ort durch die Eltern", close_to(nodes(2)%position, [12.0, 0.0, 0.0]))
            call check("Kind: Drehung um y, Größe geerbt", close_to(nodes(2)%rotation, [0.0, QUARTER, 0.0]) .and. &
                       close_to(nodes(2)%scale, [2.0, 2.0, 2.0]))
            ! Kiste: unter dem gedrehten Arm um (0, 0, 1) versetzt, das zeigt nach der Drehung entlang +x; mit eigener
            ! Streckung (1, 3, 1).
            call check("Enkel: Ort durch zwei Ebenen", close_to(nodes(3)%position, [14.0, 0.0, 0.0]))
            call check("Enkel: Streckung je Achse", close_to(nodes(3)%scale, [2.0, 6.0, 2.0]))
            call check("Arten der Knoten", all(nodes%kind == [NODE_EMPTY, NODE_EMPTY, NODE_MESH, NODE_LIGHT, NODE_CAMERA]))
            call check("Modellname aus Datei und Mesh", nodes(3)%model == "folder/scene.glb#mesh1")
            call check("Quader um das Mesh", close_to(nodes(3)%bounds_center, [0.0, 0.5, 0.0]) .and. &
                       close_to(nodes(3)%bounds_half, [1.0, 0.5, 2.0]))
            call check("Eigenschaften: drei, Verschachteltes entfällt", size(nodes(3)%properties) == 3)
            if (size(nodes(3)%properties) == 3) then
                call check("Eigenschaft als Text", nodes(3)%properties(1)%key == "type" .and. nodes(3)%properties(1)%value == "Crate")
                call check("Zahl als Text", nodes(3)%properties(2)%key == "weight" .and. nodes(3)%properties(2)%value == "2.500000")
                call check("Wahrheitswert als Text", nodes(3)%properties(3)%key == "solid" .and. nodes(3)%properties(3)%value == "true")
            end if
            call check("Knoten ohne extras hat keine Eigenschaften", size(nodes(1)%properties) == 0)
            call check("Licht: Art, Farbe, Stärke, Reichweite", nodes(4)%light_kind == LIGHT_SUN .and. &
                       close_to(nodes(4)%light_color, [1.0, 0.5, 0.25]) .and. close_to([nodes(4)%light_intensity], [3.0]) &
                       .and. close_to([nodes(4)%light_range], [0.0]))
            ! Das Licht ist um eine Vierteldrehung um x nach unten gekippt: Seine Achse -z zeigt nach -y.
            call check("Licht: Richtung", close_to(nodes(4)%forward, [0.0, -1.0, 0.0]))
            call check("Kamera: Öffnung und Sichtweite", close_to([nodes(5)%camera_fov, nodes(5)%camera_near, nodes(5)%camera_far], &
                                                                [0.7, 0.2, 50.0]))
            call check("Kamera: blickt entlang -z", close_to(nodes(5)%forward, [0.0, 0.0, -1.0]) .and. &
                       close_to(nodes(5)%position, [0.0, 2.0, 8.0]))
        end associate
    end if

    call parse_gltf_scene('{"nodes":[{"children":[1]},{"children":[0]}],"scenes":[{"nodes":[0]}]}', "x.glb", scene, error)
    call check("Knoten im Kreis: Fehler statt Endlosschleife", len(error) > 0)
    call parse_gltf_scene('{"nodes":[', "x.glb", scene, error)
    call check("ungültiges JSON: Fehler", index(error, "JSON") == 1)
    call parse_gltf_scene('{"nodes":[{"name":"a"},{"name":"b","children":[0]}]}', "x.glb", scene, error)
    call check("ohne Szene gelten die Wurzelknoten", len(error) == 0 .and. size(scene%nodes) == 2)

    if (failures > 0) then
        print '(a, i0, a)', "scene_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "scene_check: alle Prüfungen bestanden"

contains

    function document() result(text)
        character(len=:), allocatable :: text

        text = '{"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":[0,3,4]}],' // &
               '"nodes":[{"name":"Wurzel","translation":[10,0,0],"scale":[2,2,2],"children":[1]},' // &
               '{"name":"Arm","translation":[1,0,0],"rotation":[0,0.70710678,0,0.70710678],"children":[2]},' // &
               '{"name":"Kiste","mesh":1,"translation":[0,0,1],"scale":[1,3,1],' // &
               '"extras":{"type":"Crate","weight":2.5,"solid":true,"deep":{"a":1}}},' // &
               '{"name":"Sonne","rotation":[-0.70710678,0,0,0.70710678],' // &
               '"extensions":{"KHR_lights_punctual":{"light":0}}},' // &
               '{"name":"Kamera","camera":0,"translation":[0,2,8]},' // &
               '{"name":"nicht in der Szene"}],' // &
               '"meshes":[{"primitives":[]},{"primitives":[{"attributes":{"POSITION":0}},{"attributes":{"POSITION":1}}]}],' // &
               '"accessors":[{"min":[-1,0,-2],"max":[1,1,0]},{"min":[0,0.5,0],"max":[0.5,0.75,2]}],' // &
               '"cameras":[{"type":"perspective","perspective":{"yfov":0.7,"znear":0.2,"zfar":50}}],' // &
               '"extensions":{"KHR_lights_punctual":{"lights":[{"type":"directional","color":[1,0.5,0.25],"intensity":3}]}}}'
    end function document

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-4_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
            if (allocated(error)) then
                if (len(error) > 0) print '(2a)', "  Meldung: ", error
            end if
        end if
    end subroutine check

end program scene_check
