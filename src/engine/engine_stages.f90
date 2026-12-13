! Bühnen je Entity in der Engine-Schicht. Stellt eine Entity samt der angehängten Kinder auf eine Bühne ( Kinder folgen
! der Bühne ihrer Eltern, ein Kind auf einer anderen Bühne behält diese) und meldet, was die Bühne nicht von der Welt
! trennt: Körper und Berührungskugel bleiben in der Physik der Welt, ein POV-Modell bleibt in der Welt. Die Felder je
! Platz stehen in entities.f90 (stage, world_shown, Mitgliederlisten).
module engine_stages
    use :: bodies, only: BODY_NONE
    use :: engine_world, only: physics, scene_entities
    use :: entities, only: STAGE_POV, STAGE_SET, STAGE_SKY
    implicit none
    private

    public :: stage_entity, stage_follow_parent

    ! Jede Meldung einmal je Lauf (Ausgabe eines Laufs unter 40 Zeilen, auch bei vielen Entities).
    logical, save :: told_body = .false., told_touch = .false., told_pov = .false., told_sky = .false.

contains

    ! Stellt die Entity id (ab 0) auf die Bühne stage (0 die Welt), dazu jedes angehängte Kind (auch an Knoten), das
    ! bisher auf derselben Bühne stand wie sie, und dessen Kinder ebenso. Liefert, ob die Entity selbst nun dort steht.
    ! Ein Kreis aus Bindungen endet, weil nur folgt, wer noch auf der alten Bühne steht.
    recursive function stage_entity(id, stage) result(done)
        integer, intent(in) :: id, stage
        logical :: done

        integer :: old, status, cursor, child
        logical :: followed

        old = scene_entities%stage_of(id + 1)
        status = scene_entities%set_stage(id, stage)
        done = status == STAGE_SET
        if (status == STAGE_POV .and. .not. told_pov) then
            told_pov = .true.
            print '(a)', "set-entity-stage: Ein POV-Modell (set-view-model) bleibt in der Welt; erst set-view-model " // &
                "false, dann auf die Bühne (weitere Fälle ohne Meldung)."
        end if
        if (status == STAGE_SKY .and. .not. told_sky) then
            told_sky = .true.
            print '(a)', "set-entity-stage: Ein Himmelsmodell (set-sky-model) bleibt in der Welt; erst set-sky-model " // &
                "false, dann auf die Bühne (weitere Fälle ohne Meldung)."
        end if
        if (.not. done .or. old == stage) return
        if (stage /= 0) then
            call tell_world_ties(id + 1)
        end if
        cursor = 0
        do
            call scene_entities%next_child(id + 1, cursor, child)
            if (child == 0) exit
            if (scene_entities%stage_of(child) /= old) cycle
            followed = stage_entity(child - 1, stage)
        end do
    end function stage_entity

    ! Nach dem Anhängen (attach, attach-node): Ein Kind in der Welt folgt einem Elternteil auf einer Bühne.
    subroutine stage_follow_parent(child)
        integer, intent(in) :: child

        integer :: parent
        logical :: done

        if (.not. scene_entities%is_alive(child)) return
        if (scene_entities%staged_count() == 0) return
        parent = scene_entities%parent_of(child + 1)
        if (parent < 1) return
        if (scene_entities%stage_of(child + 1) /= 0) return
        if (scene_entities%stage_of(parent) == 0) return
        done = stage_entity(child, scene_entities%stage_of(parent))
    end subroutine stage_follow_parent

    ! Körper und Berührungskugel gehören weiter der Welt; einmal je Lauf sagen.
    subroutine tell_world_ties(slot)
        integer, intent(in) :: slot

        logical :: has_body

        has_body = .false.
        if (allocated(physics%kind)) then
            if (slot <= size(physics%kind)) has_body = physics%kind(slot) /= BODY_NONE
        end if
        if (has_body .and. .not. told_body) then
            told_body = .true.
            print '(a)', "set-entity-stage: Eine Entity mit Körper steht auf einer Bühne; ihr Körper bleibt in der " // &
                "Welt (Strahlen, Stöße, Abfragen; weitere Fälle ohne Meldung)."
        end if
        if (scene_entities%radius_of(slot) > 0.0 .and. .not. told_touch) then
            told_touch = .true.
            print '(a)', "set-entity-stage: Eine Entity mit Berührungskugel (set-radius) steht auf einer Bühne; sie " // &
                "berührt weiter die Welt (weitere Fälle ohne Meldung)."
        end if
    end subroutine tell_world_ties

end module engine_stages
