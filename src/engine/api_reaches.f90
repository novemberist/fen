! Skript-API: geführte Ketten (die Hand einer Figur an einen Punkt führen; inverse Kinematik für zwei Knochen).
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
! Eine Führung gehört zu einer Entity mit Gerüst und heißt nach ihrem Endknoten (der Hand); Zustand in engine_world
! (reach_*), Einbindung in die Pose in engine_poses (lead_pose), Rechenkern in src/scene/reach.f90.
module api_reaches
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: animation, only: node_find
    use :: math3d, only: compose
    use :: models, only: model
    use :: reach, only: chain_fits
    use :: engine_poses, only: drop_reach, find_reach, forget_reaches, reach_gap, set_reach, REACH_CIRCLE, REACH_NONE
    use :: engine_world, only: model_files, reach_facing, reach_head, reach_next, reach_offset, reach_pole, reach_shown, &
        reach_softness, reach_watch, reach_weight, scene_entities
    implicit none
    private

    public :: api_reach, api_reach_set_weight, api_reach_set_pole, api_reach_set_facing, api_reach_set_softness, &
        api_reach_set_point, api_reach_weight, api_reach_distance, api_reach_shown_distance, api_reach_state, &
        api_reach_count, api_release_reach, api_release_reaches

contains

    ! Das bewegte Modell der Entity auf dem Platz entity (ab 0), oder nichts.
    function rigged(entity) result(found)
        integer, intent(in) :: entity
        type(model), pointer :: found

        found => null()
        if (.not. scene_entities%is_alive(entity)) return
        found => model_files%loaded_model(scene_entities%model_of(entity + 1))
        if (.not. allocated(found%skeleton)) found => null()
    end function rigged

    ! Der Eintrag der Führung der Entity mit dieser Kennung am Knoten mit dem Namen tip (0: es gibt sie nicht) und
    ! der Platz der Entity.
    subroutine locate(figure_handle, tip, figure, entry)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        integer, intent(out) :: figure, entry

        type(model), pointer :: shown
        integer :: number

        entry = 0
        figure = scene_entities%resolve(int(figure_handle))
        shown => rigged(figure)
        if (.not. associated(shown)) return
        if (reach_head(figure) == 0) return
        number = node_find(shown%skeleton, tip)
        if (number > 0) entry = find_reach(figure, number)
    end subroutine locate

    ! Führt den Knoten tip im Gerüst von figure an ein Ziel: Die Kette aus root, middle und tip (leere Namen: der
    ! Elternknoten von tip und dessen Elternknoten) stellt sich nach jeder Pose so, dass der Ursprung von tip im
    ! Ziel liegt. Das Ziel ist mit target -1 der Ort x, y, z in der Welt, sonst ein Ort im Raum der Entity target
    ! oder, mit target_node, im Raum dieses Knotens ihres Gerüsts; die Drehwinkel (um x, y, z im Bogenmaß, wie bei
    ! Entities) geben dem Ziel dort eine Drehung, auf die reach_set_facing das Ende führt. Wahr, wenn es alles gibt,
    ! die drei Knoten eine Kette sind, Platz ist und das Ziel nicht an der Kette selbst hängt.
    function api_reach(figure_handle, tip, middle, root, target_handle, target_node, x, y, z, turn_x, turn_y, turn_z) &
        result(made)
        integer(c_int), intent(in) :: figure_handle, target_handle
        character(len=*), intent(in) :: tip, middle, root, target_node
        real(c_float), intent(in) :: x, y, z, turn_x, turn_y, turn_z
        logical(c_bool) :: made

        type(model), pointer :: shown, aimed
        integer :: figure, target, last, second, first, node, entry, state, goal
        real(c_float) :: gap

        made = .false.
        figure = scene_entities%resolve(int(figure_handle))
        shown => rigged(figure)
        if (.not. associated(shown)) then
            print '(a)', "reach: Die Entity hat kein Modell mit Knoten (Bewegungsabläufen)."
            return
        end if
        if (.not. all(ieee_is_finite([x, y, z, turn_x, turn_y, turn_z]))) then
            print '(a)', "reach: Ort oder Drehung des Ziels ist keine Zahl."
            return
        end if
        associate (parent => shown%skeleton%parent)
            last = node_find(shown%skeleton, tip)
            if (last == 0) then
                call missing(tip)
                return
            end if
            if (len(middle) > 0) then
                second = node_find(shown%skeleton, middle)
                if (second == 0) then
                    call missing(middle)
                    return
                end if
            else
                second = parent(last)
            end if
            first = 0
            if (len(root) > 0) then
                first = node_find(shown%skeleton, root)
                if (first == 0) then
                    call missing(root)
                    return
                end if
            else if (second > 0) then
                first = parent(second)
            end if
            if (.not. chain_fits(parent, first, second, last)) then
                print '(3a)', "reach: Der Knoten „", tip, "“ ist nicht das Ende einer Kette aus zwei Knochen (Mitte unter der " &
                    // "Wurzel, Ende unter der Mitte)."
                return
            end if
        end associate
        goal = -1
        node = 0
        if (target_handle >= 0) then
            target = scene_entities%resolve(int(target_handle))
            if (.not. scene_entities%is_alive(target)) then
                print '(a)', "reach: Die Entity des Ziels gibt es nicht."
                return
            end if
            goal = int(target_handle)
            if (len(target_node) > 0) then
                aimed => rigged(target)
                if (associated(aimed)) node = node_find(aimed%skeleton, target_node)
                if (node == 0) then
                    print '(3a)', "reach: Das Modell des Ziels hat keinen Knoten „", target_node, "“."
                    return
                end if
            end if
        end if
        call set_reach(figure, first, second, last, goal, node, &
                       compose([x, y, z], [turn_x, turn_y, turn_z], [1.0_c_float, 1.0_c_float, 1.0_c_float]), entry)
        if (entry == 0) return
        call reach_gap(figure, shown%skeleton, entry, gap, state)
        if (state == REACH_CIRCLE) then
            print '(3a)', "reach: Das Ziel hängt an der Kette selbst oder unter ihr (Knoten „", tip, &
                "“): Sie bewegte ihr eigenes Ziel. Die Führung ist gelöst."
            call drop_reach(figure, last)
            return
        end if
        made = .true.

    contains

        subroutine missing(name)
            character(len=*), intent(in) :: name

            print '(3a)', "reach: Das Modell hat keinen Knoten „", name, "“."
        end subroutine missing

    end function api_reach

    ! Das Gewicht der Führung, 0 bis 1: 0 lässt die Pose des Ablaufs, 1 legt das Ende ins Ziel.
    subroutine api_reach_set_weight(figure_handle, tip, weight)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float), intent(in) :: weight

        integer :: figure, entry

        call locate(figure_handle, tip, figure, entry)
        if (entry == 0 .or. .not. ieee_is_finite(weight)) return
        reach_weight(entry) = min(max(weight, 0.0_c_float), 1.0_c_float)
    end subroutine api_reach_set_weight

    ! Die Richtung im Raum des Modells der Figur, zu der das mittlere Gelenk (der Ellbogen) zeigt; 0, 0, 0: Es
    ! bleibt auf der Seite, auf der die Pose es hat.
    subroutine api_reach_set_pole(figure_handle, tip, x, y, z)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float), intent(in) :: x, y, z

        integer :: figure, entry

        call locate(figure_handle, tip, figure, entry)
        if (entry == 0 .or. .not. all(ieee_is_finite([x, y, z]))) return
        reach_pole(:, entry) = [x, y, z]
    end subroutine api_reach_set_pole

    ! Der Anteil (0 bis 1), zu dem das Ende die Drehung des Ziels annimmt; 0: Es dreht sich nur mit der Kette mit.
    subroutine api_reach_set_facing(figure_handle, tip, weight)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float), intent(in) :: weight

        integer :: figure, entry

        call locate(figure_handle, tip, figure, entry)
        if (entry == 0 .or. .not. ieee_is_finite(weight)) return
        reach_facing(entry) = min(max(weight, 0.0_c_float), 1.0_c_float)
    end subroutine api_reach_set_facing

    ! Das weiche Stück vor der vollen Streckung als Anteil der Länge der Kette (Vorgabe 0,05; 0: hart begrenzt).
    subroutine api_reach_set_softness(figure_handle, tip, softness)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float), intent(in) :: softness

        integer :: figure, entry

        call locate(figure_handle, tip, figure, entry)
        if (entry == 0 .or. .not. ieee_is_finite(softness)) return
        reach_softness(entry) = min(max(softness, 0.0_c_float), 0.5_c_float)
    end subroutine api_reach_set_softness

    ! Versetzt das Ziel: der Ort in der Welt oder im Raum der Entity oder des Knotens, wie beim Anlegen. Die
    ! Drehung des Ziels bleibt.
    subroutine api_reach_set_point(figure_handle, tip, x, y, z)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float), intent(in) :: x, y, z

        integer :: figure, entry

        call locate(figure_handle, tip, figure, entry)
        if (entry == 0 .or. .not. all(ieee_is_finite([x, y, z]))) return
        reach_offset(1:3, 4, entry) = [x, y, z]
    end subroutine api_reach_set_point

    ! Das Gewicht der Führung, oder -1, wenn es sie nicht gibt.
    function api_reach_weight(figure_handle, tip) result(weight)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float) :: weight

        integer :: figure, entry

        weight = -1.0_c_float
        call locate(figure_handle, tip, figure, entry)
        if (entry /= 0) weight = reach_weight(entry)
    end function api_reach_weight

    ! Wie weit das Ende in diesem Schritt vom Ziel liegt (in der Welt), oder -1, wenn es die Führung nicht gibt oder
    ! sie ruht.
    function api_reach_distance(figure_handle, tip) result(gap)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float) :: gap

        type(model), pointer :: shown
        integer :: figure, entry, state

        gap = -1.0_c_float
        call locate(figure_handle, tip, figure, entry)
        if (entry == 0) return
        shown => rigged(figure)
        call reach_gap(figure, shown%skeleton, entry, gap, state)
    end function api_reach_distance

    ! Was die Führung tut: 0 es gibt sie nicht, 1 sie führt, 2 sie ruht, weil die Pose gehalten ist (Gliederpuppe),
    ! 3 sie ruht, weil ihr Ziel an der Kette selbst hängt, 4 ihr Ziel ist nicht zu finden.
    function api_reach_state(figure_handle, tip) result(state)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        integer(c_int) :: state

        type(model), pointer :: shown
        integer :: figure, entry, found
        real(c_float) :: gap

        state = int(REACH_NONE, c_int)
        call locate(figure_handle, tip, figure, entry)
        if (entry == 0) return
        shown => rigged(figure)
        call reach_gap(figure, shown%skeleton, entry, gap, found)
        state = int(found, c_int)
    end function api_reach_state

    ! Ein Werkzeug für Prüfungen: der größte Abstand zwischen Ende und Ziel in den Bildern seit dem letzten Aufruf,
    ! gemessen an den Matrizen, die gezeichnet werden (engine_collect_scene). -1, wenn seither kein Bild beide
    ! zeigte oder es die Führung nicht gibt. Der erste Aufruf schaltet das Messen ein.
    function api_reach_shown_distance(figure_handle, tip) result(gap)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip
        real(c_float) :: gap

        integer :: figure, entry

        gap = -1.0_c_float
        reach_watch = .true.
        call locate(figure_handle, tip, figure, entry)
        if (entry == 0) return
        gap = reach_shown(entry)
        reach_shown(entry) = -1.0_c_float
    end function api_reach_shown_distance

    ! Zahl der Führungen der Entity.
    function api_reach_count(figure_handle) result(count)
        integer(c_int), intent(in) :: figure_handle
        integer(c_int) :: count

        integer :: figure, entry

        count = 0
        figure = scene_entities%resolve(int(figure_handle))
        if (.not. scene_entities%is_alive(figure)) return
        entry = reach_head(figure)
        do while (entry /= 0)
            count = count + 1
            entry = reach_next(entry)
        end do
    end function api_reach_count

    ! Löst die Führung am Knoten tip: Die Kette steht wieder, wie der Ablauf sie stellt.
    subroutine api_release_reach(figure_handle, tip)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: tip

        type(model), pointer :: shown
        integer :: figure, number

        figure = scene_entities%resolve(int(figure_handle))
        shown => rigged(figure)
        if (.not. associated(shown)) return
        number = node_find(shown%skeleton, tip)
        if (number > 0) call drop_reach(figure, number)
    end subroutine api_release_reach

    ! Löst alle Führungen der Entity.
    subroutine api_release_reaches(figure_handle)
        integer(c_int), intent(in) :: figure_handle

        integer :: figure

        figure = scene_entities%resolve(int(figure_handle))
        if (scene_entities%is_alive(figure)) call forget_reaches(figure)
    end subroutine api_release_reaches

end module api_reaches
