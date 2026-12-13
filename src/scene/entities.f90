! Entities der Szene als Structure-of-Arrays: Position, Drehung, Skalierung, Kollisionsradius und Modell.
! Die Arrays haben eine feste Größe und ziehen nie um, damit Skripte ihre Adressen behalten können.
! Entfernte Entities geben ihren Platz frei; die nächste neue Entity bekommt ihn samt der alten Nummer wieder.
! Hat die Generation eines Platzes alle Werte durchlaufen, die neben dem Platz in die Kennung passen, wird der Platz
! ausgemustert: Er kommt nicht mehr in die Freiliste, damit keine alte Kennung je wieder eine neue Entity trifft.
module entities
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int8, real64
    use :: bodies_queries, only: query_result, volume_query
    use :: body_filters, only: body_filter
    use :: bodies, only: body_world, ray_hit, ray_pass
    use :: math3d, only: compose, decompose, inverse_affine
    use :: parallel, only: chunk_count, chunk_range
    use :: broadphase, only: sphere_contacts
    use :: culling, only: sort_far_to_near
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: entity_store, find_visible_view, find_visible_members

    ! Nummern der Arrays für array_address und die Skript-API.
    integer, parameter, public :: COMPONENT_COUNT = 8
    ! Rückt eine Entity in einem Schritt weiter als so (im Quadrat), ist sie versetzt worden, nicht gefahren;
    ! dazwischen gibt es dann kein Bild.
    real(c_float), parameter :: JUMP_SQUARED = 9.0_c_float
    ! Bühnen: 0 ist die Welt, 1 bis MAX_STAGES je eine kleine eigene Szene, die nur eine Ansicht dieser Bühne zeigt; je
    ! Bühne höchstens STAGE_MEMBER_LIMIT Entities.
    integer, parameter, public :: MAX_STAGES = 15, STAGE_MEMBER_LIMIT = 4096
    ! Acht Lichtebenen (dieselbe Zahl wie LIGHT_LAYER_COUNT in light_cells.f90 und 255u in lamps.glsl).
    integer, parameter :: LAYER_BITS = 255
    ! Ergebnis von set_stage: gestellt, keine solche Entity oder Bühne, POV-Modell (bleibt in der Welt), Bühne voll,
    ! Himmelsmodell (bleibt in der Welt).
    integer, parameter, public :: STAGE_SET = 0, STAGE_UNKNOWN = 1, STAGE_POV = 2, STAGE_FULL = 3, STAGE_SKY = 4

    type :: entity_store
        private
        real(c_float), allocatable :: position_x(:), position_y(:), position_z(:)
        ! Drehwinkel im Bogenmaß um die Achsen x, y, z. Angewendet wird erst z (Rollen), dann x (Neigen), dann y
        ! (Gieren).
        real(c_float), allocatable :: rotation_x(:), rotation_y(:), rotation_z(:)
        real(c_float), allocatable :: scale(:)
        ! Streckung je Achse zusätzlich zur Skalierung (Vorgabe 1); für Wände und Platten aus einem Würfel.
        real(c_float), allocatable :: stretch_x(:), stretch_y(:), stretch_z(:)
        ! Radius der Kugel, mit der die Entity an der Kollisionsprüfung teilnimmt; 0 heißt: nimmt nicht teil.
        real(c_float), allocatable :: radius(:)
        ! Stand zu Beginn des laufenden Schritts der Spiellogik. Das Bild liegt zeitlich zwischen zwei Schritten und
        ! zeigt eine Lage dazwischen; fresh markiert Entities, die erst in diesem Schritt entstanden sind und keinen
        ! früheren Stand haben.
        real(c_float), allocatable :: previous_x(:), previous_y(:), previous_z(:)
        real(c_float), allocatable :: previous_rx(:), previous_ry(:), previous_rz(:)
        ! Schatten je Entity: casts, ob sie einen wirft (cast_shown: sichtbar und wirft, für die Listen der
        ! Schattenkarte), receives, ob auf sie Schatten fallen; shadeless zählt, wie viele keine empfangen.
        logical, allocatable :: casts(:), cast_shown(:), receives(:)
        integer :: shadeless = 0
        ! Lichtebenen je Entity. layer_code ist die Maske mit umgekehrtem Bit der Ebene 1 (Vorgabe: nur Ebene 1, wie
        ! Godots layers), also 0 ohne Angabe; layered zählt die Plätze mit einem Wert über 0.
        integer(int8), allocatable :: layer_code(:)
        integer :: layered = 0
        ! Das Modell wird nach der Szene mit eigener Tiefe gezeichnet (POV-Modell, Erste-Person-Hände). Es wirft dann
        ! keinen Schatten in die Welt (cast_shown); vor der Welt steht es nur im Spielbild (nicht in Nebenansichten).
        logical, allocatable :: view_model(:)
        ! Wie viele lebende Plätze das Kennzeichen tragen (despawn nimmt es zurück); 0: view_model_run prüft nichts.
        integer :: view_models = 0
        ! Himmelsmodell. Es steht in jedem Bild der Kamera (kein Sichtkegel, keine Sichtweite, die feinste Detailstufe),
        ! wirft keinen Schatten (cast_shown) und fehlt in in_world (Auswahl, Hervorheben, Beschriftungen, Verdecker), in
        ! Verdeckung und Nebenansicht. Gezeichnet wird es im Renderer vor der Szene, als stünde die Kamera in seinem
        ! Ursprung (engine_sky_models.f90). sky_models zählt wie view_models.
        logical, allocatable :: sky_model(:)
        integer :: sky_models = 0
        ! Bühne je Platz (0 die Welt). Eine Entity auf einer Bühne fehlt in jedem Weg der Welt: Bild, Schatten,
        ! Nebenansicht, Verdeckung, Auswahl, Hervorheben, Beschriftungen. Die Physik sieht sie wie zuvor.
        integer(int8), allocatable :: stage(:)
        ! Wie viele lebende Entities auf einer Bühne stehen; 0: find_visible liest visible wie ohne Bühnen.
        integer :: staged = 0
        ! visible .and. stage == 0, gepflegt wie cast_shown (das zusätzlich .and. stage == 0 trägt).
        logical, allocatable :: world_shown(:)
        ! Je Bühne die Plätze (ab 1) ihrer Mitglieder, aufsteigend; angelegt beim ersten Mitglied einer Bühne.
        integer, allocatable :: stage_members(:, :)
        integer :: stage_member_count(MAX_STAGES) = 0
        logical, allocatable :: fresh(:)
        integer, allocatable :: model(:)
        ! Zählt, wie oft der Platz schon frei wurde; unterscheidet eine Entity von ihrer Vorgängerin mit derselben
        ! Nummer.
        integer, allocatable :: generation(:)
        ! Je Platz die Kennung der Entity, die dort lebt, oder -1. Skripte vergleichen damit, ob ihre Kennung noch gilt.
        integer(c_int32_t), allocatable :: current_handle(:)
        ! Schritt der Spiellogik, in dem die Entity zuletzt im Bild war (nach dem Abschneiden); -1: noch nie.
        integer, allocatable :: drawn_stamp(:)
        logical, allocatable :: alive(:), visible(:)
        integer, allocatable :: free_slots(:)
        integer :: free_count = 0
        integer :: used = 0          ! höchster je vergebener Platz
        integer :: living = 0
        ! Kennungen: Die unteren slot_bits Bits nennen den Platz, die darüber die Generation.
        integer :: slot_bits = 0
        ! Höchste Generation, die eine Kennung noch unterscheidet (2**(30 - slot_bits) - 1); wer darüber hinaus
        ! entfernt wird, mustert seinen Platz aus. retired zählt die ausgemusterten Plätze.
        integer :: last_generation = 0
        integer :: retired = 0
        ! Angehängte Entities: child folgt parent mit der Lage local relativ zu ihm (Plätze ab 1).
        integer, allocatable :: attached_child(:), attached_parent(:)
        real(c_float), allocatable :: attached_local(:, :, :)
        logical, allocatable :: attached_authored(:)
        integer :: attached_count = 0
        ! Godot-Abgleich 5g: zählt jedes Anlegen, Entfernen, Anhängen, Lösen und jeden Modellwechsel (der Baum der
        ! laufenden Welt im Editor baut seine Liste nur, wenn sich das oder ein Körper geändert hat).
        integer :: revision = 0
    contains
        procedure :: init
        procedure :: spawn
        procedure :: despawn
        procedure :: is_alive
        procedure :: set_visible
        procedure :: set_shadow
        procedure :: set_view_model
        procedure :: view_model_of
        procedure :: view_model_run
        procedure :: set_sky_model
        procedure :: sky_model_of
        procedure :: sky_model_total
        procedure :: view_model_total
        procedure :: mark_shadeless
        procedure :: mark_light_layers
        procedure :: set_light_layers
        procedure :: light_layers_of
        procedure :: light_layer_code
        procedure :: light_layers_used
        procedure :: is_drawn
        procedure :: in_world
        procedure :: set_stage
        procedure :: stage_of
        procedure :: staged_count
        procedure :: stage_member_total
        procedure :: stage_member
        procedure :: compute_member_matrices
        procedure :: radius_of
        procedure :: note_drawn
        procedure :: drawn_stamp_of
        procedure :: slot_count
        procedure :: find_contacts
        procedure :: find_visible
        procedure :: sort_back_to_front
        procedure :: count => entity_count
        procedure :: capacity
        procedure :: model_of
        procedure :: set_model
        procedure :: position_of
        procedure :: generation_of
        procedure :: retired_count
        procedure :: handle_of
        procedure :: attachment_count
        procedure :: attachment_handles
        procedure :: mark_attachment_authored
        procedure :: revision_count
        procedure :: resolve
        procedure :: step_bodies
        procedure :: sweep_figure
        procedure :: matrix_of
        procedure :: reach_of
        procedure :: raycast_bodies
        procedure :: raycast_body
        procedure :: query_bodies
        procedure :: raycast_bodies_all
        procedure :: body_frame
        procedure :: body_center
        procedure :: push_body
        procedure :: link_bodies
        procedure :: clear_rotation
        procedure :: array_address
        procedure :: handles_address
        procedure :: remember
        procedure :: attach
        procedure :: detach
        procedure :: update_attached
        procedure :: set_attached_local
        procedure :: take_place
        procedure :: stand_at
        procedure :: restored_pose
        procedure :: next_child
        procedure :: attachment
        procedure :: parent_of
        procedure :: closes_cycle
        procedure :: step_shift
        procedure :: mark_models
        procedure :: set_transform
        procedure :: world_matrix
        procedure :: step_yaw_delta
        procedure :: compute_matrices
        procedure :: blend_weight
        procedure :: facts_of
        procedure :: tally
        procedure :: look_sum
    end type entity_store

contains

    ! generation_bits (nur für Modultests) verengt die Generationen, damit das Ausmustern in wenigen Runden eintritt;
    ! ohne die Angabe nimmt die Generation alle Bits über dem Platz bis Bit 29.
    subroutine init(self, capacity, generation_bits)
        class(entity_store), intent(out) :: self
        integer, intent(in) :: capacity
        integer, intent(in), optional :: generation_bits

        allocate (self%position_x(capacity), self%position_y(capacity), self%position_z(capacity))
        allocate (self%rotation_x(capacity), self%rotation_y(capacity), self%rotation_z(capacity))
        allocate (self%scale(capacity), self%radius(capacity), self%model(capacity))
        allocate (self%alive(capacity), self%visible(capacity), self%free_slots(capacity))
        self%position_x = 0.0_c_float
        self%position_y = 0.0_c_float
        self%position_z = 0.0_c_float
        self%rotation_x = 0.0_c_float
        self%rotation_y = 0.0_c_float
        self%rotation_z = 0.0_c_float
        self%scale = 1.0_c_float
        self%radius = 0.0_c_float
        self%model = 0
        allocate (self%previous_x(capacity), self%previous_y(capacity), self%previous_z(capacity))
        allocate (self%previous_rx(capacity), self%previous_ry(capacity), self%previous_rz(capacity), self%fresh(capacity))
        self%previous_x = 0.0_c_float
        self%previous_y = 0.0_c_float
        self%previous_z = 0.0_c_float
        self%previous_rx = 0.0_c_float
        self%previous_ry = 0.0_c_float
        self%previous_rz = 0.0_c_float
        self%fresh = .true.
        allocate (self%generation(capacity), self%current_handle(capacity), self%drawn_stamp(capacity))
        self%generation = 0
        self%current_handle = -1_c_int32_t
        self%drawn_stamp = -1
        allocate (self%casts(capacity), self%cast_shown(capacity), self%receives(capacity), self%view_model(capacity))
        self%casts = .true.
        self%cast_shown = .true.
        self%receives = .true.
        allocate (self%layer_code(capacity))
        self%layer_code = 0_int8
        self%layered = 0
        self%view_model = .false.
        self%view_models = 0
        allocate (self%sky_model(capacity))
        self%sky_model = .false.
        self%sky_models = 0
        allocate (self%stage(capacity), self%world_shown(capacity))
        self%stage = 0_int8
        self%world_shown = .false.
        self%staged = 0
        self%stage_member_count = 0
        self%shadeless = 0
        self%slot_bits = 0
        do while (2**self%slot_bits < capacity)
            self%slot_bits = self%slot_bits + 1
        end do
        self%last_generation = 2**(30 - self%slot_bits) - 1
        if (present(generation_bits)) self%last_generation = min(self%last_generation, 2**max(0, generation_bits) - 1)
        self%retired = 0
        allocate (self%stretch_x(capacity), self%stretch_y(capacity), self%stretch_z(capacity))
        self%stretch_x = 1.0_c_float
        self%stretch_y = 1.0_c_float
        self%stretch_z = 1.0_c_float
        allocate (self%attached_child(64), self%attached_parent(64), self%attached_local(4, 4, 64))
        allocate (self%attached_authored(64))
        self%alive = .false.
        self%visible = .false.
    end subroutine init

    ! Legt eine Entity im Ursprung an und liefert ihre Nummer ab 0 (so zählen die Skripte); -1, wenn kein Platz ist.
    ! Freigegebene Plätze werden zuerst wiederverwendet, der zuletzt freigegebene zuerst. Fehlt Platz nur, weil
    ! Plätze ausgemustert sind, zählt das als Grenze (eine Zeile am Laufende).
    function spawn(self, model) result(id)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: model
        integer :: id

        integer :: slot

        id = -1
        self%revision = self%revision + 1
        if (self%free_count > 0) then
            slot = self%free_slots(self%free_count)
            self%free_count = self%free_count - 1
        else if (self%used < size(self%model)) then
            self%used = self%used + 1
            slot = self%used
        else
            if (self%retired > 0) call limit_miss("Entities (Plätze ausgemustert)", 1, size(self%model) - self%retired)
            return
        end if

        self%position_x(slot) = 0.0_c_float
        self%position_y(slot) = 0.0_c_float
        self%position_z(slot) = 0.0_c_float
        self%rotation_x(slot) = 0.0_c_float
        self%rotation_y(slot) = 0.0_c_float
        self%rotation_z(slot) = 0.0_c_float
        self%scale(slot) = 1.0_c_float
        self%stretch_x(slot) = 1.0_c_float
        self%stretch_y(slot) = 1.0_c_float
        self%stretch_z(slot) = 1.0_c_float
        self%radius(slot) = 0.0_c_float
        self%model(slot) = model
        self%fresh(slot) = .true.
        self%drawn_stamp(slot) = -1
        self%alive(slot) = .true.
        self%visible(slot) = .true.
        ! despawn stellt jede Entity zurück in die Welt; ein neuer Platz beginnt dort ohnehin.
        self%stage(slot) = 0_int8
        self%world_shown(slot) = .true.
        if (.not. self%receives(slot)) self%shadeless = self%shadeless - 1
        self%casts(slot) = .true.
        self%cast_shown(slot) = .true.
        self%receives(slot) = .true.
        if (self%layer_code(slot) /= 0_int8) self%layered = self%layered - 1
        self%layer_code(slot) = 0_int8
        if (self%view_model(slot)) self%view_models = self%view_models - 1
        self%view_model(slot) = .false.
        if (self%sky_model(slot)) self%sky_models = self%sky_models - 1
        self%sky_model(slot) = .false.
        self%living = self%living + 1
        id = slot - 1
        self%current_handle(slot) = int(self%handle_of(id), c_int32_t)
    end function spawn

    ! Entfernt die Entity mit der Nummer id (ab 0). Unbekannte oder schon entfernte Nummern bleiben ohne Wirkung.
    ! Entfernt die Entity id (ab 0) und alles, was an ihr hängt. Bindungen lösen sich sofort: Die frei gewordene
    ! Nummer kann noch im selben Frame an eine neue Entity gehen, und die darf keine alte Bindung erben.
    recursive subroutine despawn(self, id)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id

        integer :: i, child

        if (.not. self%is_alive(id)) return
        self%revision = self%revision + 1
        call self%detach(id)
        i = 1
        do while (i <= self%attached_count)
            if (self%attached_parent(i) == id + 1) then
                child = self%attached_child(i) - 1
                ! Entfernt den Eintrag i (über detach im Aufruf) und vielleicht weitere; danach von vorn suchen.
                call self%despawn(child)
                i = 1
            else
                i = i + 1
            end if
        end do
        self%alive(id + 1) = .false.
        ! Lichtebenen gehen mit der Entity (layered zählt nur Lebende mit Angabe).
        if (self%layer_code(id + 1) /= 0_int8) self%layered = self%layered - 1
        self%layer_code(id + 1) = 0_int8
        self%generation(id + 1) = self%generation(id + 1) + 1
        self%current_handle(id + 1) = -1_c_int32_t
        self%visible(id + 1) = .false.
        self%world_shown(id + 1) = .false.
        if (self%stage(id + 1) /= 0) then
            call leave_stage(self, id + 1)
            self%stage(id + 1) = 0_int8
            self%staged = self%staged - 1
        end if
        self%radius(id + 1) = 0.0_c_float
        ! Zähler gleich zurücknehmen, sonst prüfen view_model_run und mark_sky_batches weiter je Bild (ausgemusterte
        ! Plätze kommen nie wieder an die Reihe).
        if (self%view_model(id + 1)) self%view_models = self%view_models - 1
        self%view_model(id + 1) = .false.
        if (self%sky_model(id + 1)) self%sky_models = self%sky_models - 1
        self%sky_model(id + 1) = .false.
        if (self%generation(id + 1) > self%last_generation) then
            self%retired = self%retired + 1
        else
            self%free_count = self%free_count + 1
            self%free_slots(self%free_count) = id + 1
        end if
        self%living = self%living - 1
    end subroutine despawn

    ! Ob es die Entity mit der Nummer id (ab 0) gibt.
    pure function is_alive(self, id) result(alive)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        logical :: alive

        alive = .false.
        if (id >= 0 .and. id < self%used) alive = self%alive(id + 1)
    end function is_alive

    ! Blendet die Entity mit der Nummer id (ab 0) aus oder ein; ausgeblendet nimmt sie weiter an Kollisionen teil.
    subroutine set_visible(self, id, visible)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        logical, intent(in) :: visible

        if (.not. self%is_alive(id)) return
        self%visible(id + 1) = visible
        self%world_shown(id + 1) = visible .and. self%stage(id + 1) == 0
        self%cast_shown(id + 1) = visible .and. self%casts(id + 1) .and. .not. self%view_model(id + 1) .and. &
                                  .not. self%sky_model(id + 1) .and. &
                                  self%stage(id + 1) == 0
    end subroutine set_visible

    ! Ob die Entity einen Schatten wirft (cast) und ob auf sie Schatten fallen (receive); Vorgabe beides.
    subroutine set_shadow(self, id, cast, receive)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        logical, intent(in), optional :: cast, receive

        if (.not. self%is_alive(id)) return
        if (present(cast)) then
            self%casts(id + 1) = cast
            self%cast_shown(id + 1) = cast .and. self%visible(id + 1) .and. .not. self%view_model(id + 1) .and. &
                                      .not. self%sky_model(id + 1) .and. self%stage(id + 1) == 0
        end if
        if (present(receive)) then
            if (receive .neqv. self%receives(id + 1)) self%shadeless = self%shadeless + merge(-1, 1, receive)
            self%receives(id + 1) = receive
        end if
    end subroutine set_shadow

    ! Zeichnet die Entity als POV-Modell vor der Welttiefe (nach der Szene mit eigener Tiefe), oder wieder gewöhnlich.
    ! Ein POV-Modell wirft keinen Schatten in die Welt, auch nicht über set_shadow; es empfängt Schatten wie jede andere
    ! Entity. Die Kennzeichnung gehört dem Platz, nicht der Generation: Ein neuer Gegenstand an demselben Platz beginnt
    ! ohne sie (spawn setzt sie zurück).
    subroutine set_view_model(self, id, on)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        logical, intent(in) :: on

        if (.not. self%is_alive(id)) return
        ! POV-Modell und Bühne schließen sich aus; eine Entity auf einer Bühne bleibt gewöhnlich.
        if (on .and. self%stage(id + 1) /= 0) return
        ! POV-Modell und Himmelsmodell schließen sich ebenso aus.
        if (on .and. self%sky_model(id + 1)) return
        if (on .neqv. self%view_model(id + 1)) self%view_models = self%view_models + merge(1, -1, on)
        self%view_model(id + 1) = on
        self%cast_shown(id + 1) = self%casts(id + 1) .and. self%visible(id + 1) .and. .not. on .and. &
                                  .not. self%sky_model(id + 1) .and. self%stage(id + 1) == 0
    end subroutine set_view_model

    ! Ob der Platz index (ab 1) ein POV-Modell hält.
    pure logical function view_model_of(self, index) result(on)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        on = .false.
        if (index >= 1 .and. index <= self%used) on = self%view_model(index)
    end function view_model_of

    ! Teilt einen Lauf der Liste wie material_clock_run: Ein Exemplar mit anderem Kennzeichen beendet ihn. So stehen
    ! POV-Modelle nie im selben Auftrag wie die Welt (der Renderer zeichnet sie in einem eigenen Durchgang).
    subroutine view_model_run(self, order, first, count)
        class(entity_store), intent(in) :: self
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first
        integer, intent(inout) :: count

        integer :: i
        logical :: flag, sky

        if (count <= 1 .or. (self%view_models == 0 .and. self%sky_models == 0)) return
        ! order nennt Entities ab 0, die Felder des Speichers ab 1.
        flag = self%view_model_of(int(order(first + 1)) + 1)
        sky = self%sky_model_of(int(order(first + 1)) + 1)
        do i = 2, count
            ! Himmelsmodelle ebenso nie mit der Welt (eigener Durchgang vor der Szene, engine_sky_models.f90).
            if ((self%view_model_of(int(order(first + i)) + 1) .neqv. flag) .or. &
                (self%sky_model_of(int(order(first + i)) + 1) .neqv. sky)) then
                count = i - 1
                return
            end if
        end do
    end subroutine view_model_run

    ! Zeichnet die Entity als Himmelsmodell oder wieder gewöhnlich (siehe sky_model im Typ). Lehnt eine Entity auf einer
    ! Bühne und ein POV-Modell ab (on bleibt dann ohne Wirkung) und liefert, ob das Kennzeichen nun so steht wie
    ! verlangt. Die Kennzeichnung gehört dem Platz; spawn setzt sie zurück.
    logical function set_sky_model(self, id, on) result(done)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        logical, intent(in) :: on

        integer :: slot

        done = .false.
        if (.not. self%is_alive(id)) return
        slot = id + 1
        if (on .and. (self%stage(slot) /= 0 .or. self%view_model(slot))) return
        if (on .neqv. self%sky_model(slot)) self%sky_models = self%sky_models + merge(1, -1, on)
        self%sky_model(slot) = on
        self%cast_shown(slot) = self%casts(slot) .and. self%visible(slot) .and. .not. self%view_model(slot) .and. &
                                .not. on .and. self%stage(slot) == 0
        done = .true.
    end function set_sky_model

    ! Ob der Platz index (ab 1) ein Himmelsmodell hält.
    pure logical function sky_model_of(self, index) result(on)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        on = .false.
        if (self%sky_models == 0) return
        if (index >= 1 .and. index <= self%used) on = self%sky_model(index)
    end function sky_model_of

    ! Wie viele Plätze das Kennzeichen des Himmelsmodells tragen (0: kein Weg fragt die Plätze ab).
    pure integer function sky_model_total(self) result(total)
        class(entity_store), intent(in) :: self
        total = self%sky_models
    end function sky_model_total

    ! Wie viele lebende Plätze das Kennzeichen des POV-Modells tragen (0: view_model_run prüft nichts).
    pure integer function view_model_total(self) result(total)
        class(entity_store), intent(in) :: self
        total = self%view_models
    end function view_model_total

    ! Kennzeichnet in den Modellmatrizen die Entities, auf die keine Schatten fallen: eine 1 im zweiten Wert der letzten
    ! Zeile, die sonst nichts trägt (shaders/mesh.vert reicht sie an mesh.frag weiter). Die Lichtebenen kommen erst nach
    ! dem Sammeln dazu (mark_light_layers).
    subroutine mark_shadeless(self, matrices)
        class(entity_store), intent(in) :: self
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)

        integer :: slot

        if (self%shadeless <= 0) return
        do slot = 1, self%used
            if (.not. self%receives(slot)) matrices(4, 2, slot) = 1.0_c_float
        end do
    end subroutine mark_shadeless

    ! Schreibt für jede lebende Entity mit Lichtebenen-Angabe Kennzeichen „keine Schatten“ + 2 · Wert in den zweiten
    ! Wert der letzten Zeile ihrer Matrix. Läuft nach dem Sammeln, damit auch Matrizen zählen, die das Sammeln nach
    ! mark_shadeless neu setzt (Kinder an Knoten, Ego-Modelle, Mitglieder einer Bühne). Ohne Angabe kehrt es sofort
    ! zurück, und jeder Wert bleibt, wie er war.
    subroutine mark_light_layers(self, matrices)
        class(entity_store), intent(in) :: self
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)

        integer :: slot

        if (self%layered <= 0) return
        do slot = 1, min(self%used, size(matrices, 3))
            if (self%layer_code(slot) == 0_int8) cycle
            if (.not. self%alive(slot)) cycle
            matrices(4, 2, slot) = merge(1.0_c_float, 0.0_c_float, .not. self%receives(slot)) &
                                   + 2.0_c_float * real(self%light_layer_code(slot - 1), c_float)
        end do
    end subroutine mark_light_layers

    ! Lichtebenen der Entity id (ab 0) als Maske (Bit k-1: Ebene k; Bits über acht zählen nicht). Ein Licht wirkt auf
    ! sie, wenn sich seine Maske mit dieser überschneidet; 0 heißt: kein Licht der Lichtreihe wirkt auf sie.
    subroutine set_light_layers(self, id, mask)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id, mask

        integer :: code

        if (.not. self%is_alive(id)) return
        code = ieor(iand(mask, LAYER_BITS), 1)
        if (self%layer_code(id + 1) /= 0_int8) self%layered = self%layered - 1
        ! int8 trägt -128..127: die acht Bits als Zweierkomplement, gelesen über light_layer_code.
        self%layer_code(id + 1) = int(code - merge(256, 0, code > 127), int8)
        if (self%layer_code(id + 1) /= 0_int8) self%layered = self%layered + 1
    end subroutine set_light_layers

    ! Der Lichtebenen-Wert der Entity id (ab 0), 0..255: ihre Maske mit umgekehrtem Bit der Ebene 1 (0: nur Ebene 1, die
    ! Vorgabe); 0 auch für Nummern außerhalb.
    pure function light_layer_code(self, id) result(code)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        integer :: code

        code = 0
        if (id < 0 .or. id >= size(self%layer_code)) return
        code = iand(int(self%layer_code(id + 1)), LAYER_BITS)
    end function light_layer_code

    ! Ob irgendein Platz Lichtebenen abweichend von der Vorgabe trägt (sonst prüft niemand je Platz).
    pure function light_layers_used(self) result(used)
        class(entity_store), intent(in) :: self
        logical :: used

        used = self%layered > 0
    end function light_layers_used

    ! Lichtebenen der Entity id (ab 0) als Maske; ohne lebende Entity -1.
    pure function light_layers_of(self, id) result(mask)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        integer :: mask

        mask = -1
        if (id < 0 .or. id >= self%used) return
        if (.not. self%alive(id + 1)) return
        mask = ieor(self%light_layer_code(id), 1)
    end function light_layers_of

    ! Ob der Platz index (ab 1) eine lebende, sichtbare Entity hält.
    pure function is_drawn(self, index) result(drawn)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        logical :: drawn

        drawn = self%alive(index) .and. self%visible(index)
    end function is_drawn

    ! Ob der Platz index (ab 1) eine lebende, sichtbare Entity der Welt hält (nicht auf einer Bühne). Für alles, was die
    ! Welt zeigt oder trifft: Auswahl, Hervorheben, Beschriftungen, Verdecker, Welttext an Entities.
    pure function in_world(self, index) result(shown)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        logical :: shown

        shown = .false.
        if (index < 1 .or. index > self%used) return
        shown = self%alive(index) .and. self%visible(index) .and. self%stage(index) == 0
        ! Ein Himmelsmodell steht nicht an seinem Ort in der Welt (es folgt der Kamera).
        if (self%sky_models > 0) shown = shown .and. .not. self%sky_model(index)
    end function in_world

    ! Bühne des Platzes index (ab 1); 0 die Welt, auch für freie und unbekannte Plätze.
    pure function stage_of(self, index) result(stage)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        integer :: stage

        stage = 0
        if (index >= 1 .and. index <= self%used) stage = int(self%stage(index))
    end function stage_of

    ! Wie viele lebende Entities auf einer Bühne stehen (0: kein Weg der Welt muss nach der Bühne fragen).
    pure function staged_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%staged
    end function staged_count

    ! Zahl der Mitglieder der Bühne stage (1..MAX_STAGES), sonst 0.
    pure function stage_member_total(self, stage) result(count)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: stage
        integer :: count

        count = 0
        if (stage >= 1 .and. stage <= MAX_STAGES) count = self%stage_member_count(stage)
    end function stage_member_total

    ! Platz (ab 1) des k-ten Mitglieds der Bühne stage, aufsteigend nach Platz; 0, wenn es keines gibt.
    pure function stage_member(self, stage, k) result(slot)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: stage, k
        integer :: slot

        slot = 0
        if (stage < 1 .or. stage > MAX_STAGES) return
        if (k < 1 .or. k > self%stage_member_count(stage)) return
        slot = self%stage_members(k, stage)
    end function stage_member

    ! Radius der Berührungskugel des Platzes index (ab 1); 0: nimmt nicht an Berührungen teil.
    pure function radius_of(self, index) result(radius)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        real(c_float) :: radius

        radius = 0.0_c_float
        if (index >= 1 .and. index <= self%used) radius = self%radius(index)
    end function radius_of

    ! Stellt die Entity id (ab 0) auf die Bühne stage (0 die Welt). Ein POV-Modell bleibt in der Welt, eine volle Bühne
    ! nimmt nichts mehr auf (Meldung über runtime_limits). Angehängte Kinder folgen nicht hier, sondern über
    ! engine_stages, das dazu die Kinder dieses Speichers durchgeht.
    function set_stage(self, id, stage) result(status)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id, stage
        integer :: status

        integer :: slot, old

        status = STAGE_UNKNOWN
        if (.not. self%is_alive(id)) return
        if (stage < 0 .or. stage > MAX_STAGES) return
        slot = id + 1
        old = int(self%stage(slot))
        status = STAGE_SET
        if (stage == old) return
        if (stage /= 0 .and. self%view_model(slot)) then
            status = STAGE_POV
            return
        end if
        if (stage /= 0 .and. self%sky_model(slot)) then
            status = STAGE_SKY
            return
        end if
        if (stage /= 0) then
            if (self%stage_member_count(stage) >= STAGE_MEMBER_LIMIT) then
                call limit_miss("Bühne (Mitglieder je Bühne)", 1, STAGE_MEMBER_LIMIT)
                status = STAGE_FULL
                return
            end if
        end if
        if (old /= 0) call leave_stage(self, slot)
        if (stage /= 0) call join_stage(self, slot, stage)
        if (old == 0) self%staged = self%staged + 1
        if (stage == 0) self%staged = self%staged - 1
        self%stage(slot) = int(stage, int8)
        self%world_shown(slot) = self%visible(slot) .and. stage == 0
        self%cast_shown(slot) = self%casts(slot) .and. self%visible(slot) .and. .not. self%view_model(slot) .and. &
                                .not. self%sky_model(slot) .and. &
                                stage == 0
    end function set_stage

    ! Merkt den Schritt, in dem die Entity nach dem Abschneiden in der Sichtliste des Bildes stand.
    pure subroutine note_drawn(self, index, stamp)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: index, stamp

        if (index < 1 .or. index > self%used) return
        if (.not. self%alive(index)) return
        self%drawn_stamp(index) = stamp
    end subroutine note_drawn

    ! Schritt des letzten Bildes mit dieser Entity; -1, solange sie in keinem Bild war.
    pure function drawn_stamp_of(self, index) result(stamp)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        integer :: stamp

        stamp = -1
        if (index >= 1 .and. index <= self%used) stamp = self%drawn_stamp(index)
    end function drawn_stamp_of

    ! Für Abzüge als Text (api_report): was sich über die Entity auf dem Platz slot (ab 1) sonst nicht lesen lässt.
    ! parent ist der Platz der Entity, an der sie hängt (0: an keiner), children die Zahl derer, die an ihr hängen.
    pure subroutine facts_of(self, slot, shown, casts, receives, parent, children)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: slot
        logical, intent(out) :: shown, casts, receives
        integer, intent(out) :: parent, children

        integer :: i

        shown = self%visible(slot)
        casts = self%casts(slot)
        receives = self%receives(slot)
        parent = 0
        children = 0
        do i = 1, self%attached_count
            if (self%attached_child(i) == slot) parent = self%attached_parent(i)
            if (self%attached_parent(i) == slot) children = children + 1
        end do
    end subroutine facts_of

    ! Godot-Abgleich 5g: Zähler der Änderungen am Bestand (Anlegen, Entfernen, Anhängen, Lösen, Modellwechsel).
    pure function revision_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%revision
    end function revision_count

    ! Godot-Abgleich 5g: Zahl der Anhängungen (für den Baum der laufenden Welt im Editor).
    pure function attachment_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%attached_count
    end function attachment_count

    ! Godot-Abgleich 5g: Kind und Eltern der Anhängung index (1 bis attachment_count) als Kennungen.
    pure subroutine attachment_handles(self, index, child, parent, local, authored)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        integer, intent(out) :: child, parent
        real(c_float), optional, intent(out) :: local(4, 4)
        logical, optional, intent(out) :: authored

        ! current_handle ist -1 für einen toten Platz (handle_of nennte die nächste Generation).
        child = int(self%current_handle(self%attached_child(index)))
        parent = int(self%current_handle(self%attached_parent(index)))
        if (present(local)) local = self%attached_local(:, :, index)
        if (present(authored)) authored = self%attached_authored(index)
    end subroutine attachment_handles

    ! Die Szenendatei hat die Bindung gerade angelegt. Sie braucht keinen Spielstand.
    subroutine mark_attachment_authored(self, child, parent)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: child, parent

        integer :: index

        if (child < 0 .or. parent < 0) return
        do index = 1, self%attached_count
            if (self%attached_child(index) /= child + 1 .or. self%attached_parent(index) /= parent + 1) cycle
            self%attached_authored(index) = .true.
            return
        end do
    end subroutine mark_attachment_authored

    ! Für Abzüge als Text: wie viele lebende Entities ausgeblendet sind und wie viele an einer anderen hängen.
    pure subroutine tally(self, hidden, attached)
        class(entity_store), intent(in) :: self
        integer, intent(out) :: hidden, attached

        hidden = count(self%alive(:self%used) .and. .not. self%visible(:self%used))
        attached = self%attached_count
    end subroutine tally

    ! Zahl der je vergebenen Plätze: Schleifen über alle Entities laufen von 1 bis hierher und fragen is_drawn.
    pure function slot_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%used
    end function slot_count

    ! Zahl der lebenden Entities.
    pure function entity_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%living
    end function entity_count

    ! Sucht alle Paare lebender Entities, deren Kugeln (Position und Radius mal Skalierung) sich überlappen.
    ! first und second bekommen die Nummern (ab 0) der Paare, die kleinere zuerst; count ihre Zahl. Passen nicht
    ! alle Paare in die Arrays, fehlen die letzten.
    subroutine find_contacts(self, first, second, count, overflow)
        class(entity_store), intent(in) :: self
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow

        integer :: n

        n = self%used
        call contacts_kernel(self%position_x(:n), self%position_y(:n), self%position_z(:n), &
                             self%radius(:n) * self%scale(:n), self%alive(:n), first, second, count, overflow)
    end subroutine find_contacts

    ! Bestimmt die Entities, die leben, eingeblendet sind und deren Hüllkugel den Sichtkegel berührt, und ordnet
    ! sie nach Modell. planes sind die Ebenen des Sichtkegels, model_bounds die Radien der Modelle (Index: Nummer
    ! des Modells). order, first, count und total wie bei culling:group_by_model.
    ! Mit der Entfernung von eye wechseln Modelle auf ihre Fassung für die Ferne oder verschwinden: far_model nennt
    ! je Modell das nächstgröbere (0: keines), far_distance die Entfernung, ab der es gilt, draw_distance die, ab der
    ! das Modell gar nicht mehr erscheint (0: unbegrenzt); alle Entfernungen für eine Entity der Größe 1. Die Liste
    ! ordnet nach dem Modell, das tatsächlich gezeichnet wird.
    subroutine find_visible(self, planes, model_bounds, model_centers, matrices, order, first, count, total, eye, far_model, far_distance, &
                            draw_distance, for_shadow, band, missing)
        class(entity_store), intent(in) :: self
        real(c_float), intent(in) :: planes(4, 6), model_bounds(:), model_centers(:, :), eye(3), far_distance(:), draw_distance(:)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer, intent(in) :: far_model(:)
        integer(c_int32_t), intent(inout) :: order(:)
        integer, intent(out) :: first(:), count(:), total
        ! Passt die Liste nicht in order, bleibt sie leer (total 0) und missing nennt, wie viele Einträge gefehlt
        ! hätten; ohne diesen Schutz schrieb der Lauf hinter order (die Würfelflächen der Punktlichter holen sich ihren
        ! Platz aus demselben Bereich wie die Ansichten der Sonne und der Strahler).
        integer, intent(out), optional :: missing
        ! Für eine Ansicht der Schattenkarte: Es zählt nur, was einen Schatten wirft.
        logical, intent(in), optional :: for_shadow
        ! Weiches Überblenden der Detailstufen: Anteil der Wechselentfernung, über den zwei Stufen ineinander
        ! übergehen (0 oder ohne: harter Wechsel). In diesem Band steht eine Entity zweimal in der Liste, einmal je
        ! Stufe, und ihre Matrix trägt in der letzten Zeile, wie viel von der feineren bleibt (siehe visible_kernel).
        real(c_float), intent(in), optional :: band

        integer :: seen(self%used), also(self%used)
        integer, allocatable :: counted_also(:, :)
        real(c_float) :: blend_band
        logical :: shadow_list
        integer, allocatable :: counted(:, :), start(:, :)
        integer :: n, chunks, chunk, low, high, m

        n = self%used
        total = 0
        first = 0
        count = 0
        if (present(missing)) missing = 0
        if (n == 0) return
        shadow_list = .false.
        if (present(for_shadow)) shadow_list = for_shadow
        blend_band = 0.0_c_float
        if (present(band)) blend_band = min(max(band, 0.0_c_float), 0.9_c_float)
        ! Die Prüfung jeder Entity ist unabhängig von den anderen und läuft in Stücken auf mehreren Kernen. Jedes
        ! Stück zählt dabei, wie viele sichtbare Entities es je Modell hat.
        chunks = chunk_count(n)
        allocate (counted(size(first), chunks), start(size(first), chunks), counted_also(size(first), chunks))
        !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(n, chunks, chunk, low, high)
            if (shadow_list) then
                call visible_kernel(matrices(:, :, low:high), self%scale(low:high), self%stretch_x(low:high), &
                                    self%stretch_y(low:high), self%stretch_z(low:high), self%model(low:high), &
                                    self%alive(low:high), self%cast_shown(low:high), model_bounds, model_centers, planes, &
                                    eye, far_model, far_distance, draw_distance, 0.0_c_float, seen(low:high), also(low:high))
            else if (self%staged > 0) then
                ! Entities auf einer Bühne fehlen im Bild der Welt (world_shown statt visible).
                call visible_kernel(matrices(:, :, low:high), self%scale(low:high), self%stretch_x(low:high), &
                                    self%stretch_y(low:high), self%stretch_z(low:high), self%model(low:high), &
                                    self%alive(low:high), self%world_shown(low:high), model_bounds, model_centers, planes, &
                                    eye, far_model, far_distance, draw_distance, blend_band, seen(low:high), also(low:high))
            else
                call visible_kernel(matrices(:, :, low:high), self%scale(low:high), self%stretch_x(low:high), &
                                    self%stretch_y(low:high), self%stretch_z(low:high), self%model(low:high), &
                                    self%alive(low:high), self%visible(low:high), model_bounds, model_centers, planes, &
                                    eye, far_model, far_distance, draw_distance, blend_band, seen(low:high), also(low:high))
            end if
            ! Himmelsmodelle stehen in jedem Bild der Kamera (die Schattenlisten lassen sie über cast_shown aus).
            if (self%sky_models > 0 .and. .not. shadow_list) &
                call sky_visible(self%sky_model(low:high), self%alive(low:high), self%visible(low:high), &
                                 self%model(low:high), matrices(:, :, low:high), seen(low:high), also(low:high))
            call count_models(seen(low:high), counted(:, chunk))
            call count_models(also(low:high), counted_also(:, chunk))
        end do

        ! Aus den Zählungen folgt, wo jedes Modell in der Liste beginnt und wo darin jedes Stück weiterschreibt;
        ! damit tragen die Stücke ihre Entities gleichzeitig ein, in derselben Reihenfolge wie ein einzelner Durchgang.
        do m = 1, size(first)
            first(m) = total
            do chunk = 1, chunks
                start(m, chunk) = total
                total = total + counted(m, chunk) + counted_also(m, chunk)
            end do
            count(m) = total - first(m)
        end do
        if (total > size(order)) then
            if (present(missing)) missing = total - size(order)
            total = 0
            first = 0
            count = 0
            return
        end if
        !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(n, chunks, chunk, low, high)
            call place_models(seen(low:high), low, start(:, chunk), order)
            ! Die zweite Stufe der Entities im Band, hinter den ersten desselben Stücks.
            call place_models(also(low:high), low, start(:, chunk) + counted(:, chunk), order)
        end do
    end subroutine find_visible

    ! Nebenansichten: dauerhafte Arbeitsfelder des Rufers und eine kanonische Folge auch im LOD-Band. Je Modell zuerst
    ! alle ersten, dann alle zweiten Stufen, jeweils nach Entity-Platz; nie nach Threadstück. sky (Weltansichten):
    ! Himmelsmodelle stehen wie in find_visible in jedem Bild der Kamera (sky_visible); ohne die Angabe fehlen sie.
    subroutine find_visible_view(self, planes, bounds, centers, matrices, order, first, count, total, eye, &
                                 far_model, far_distance, draw_distance, band, seen, also, next, missed, sky)
        class(entity_store), intent(in) :: self
        real(c_float), intent(in) :: planes(4, 6), eye(3), band
        real(c_float), contiguous, intent(in) :: bounds(:), centers(:, :), far_distance(:), draw_distance(:)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer(c_int32_t), contiguous, intent(out) :: order(:)
        integer, contiguous, intent(in) :: far_model(:)
        integer, contiguous, intent(out) :: first(:), count(:), seen(:), also(:), next(:)
        integer, intent(out) :: total, missed
        logical, intent(in), optional :: sky
        integer :: n, chunks, chunk, low, high, i, m, wanted, available
        logical :: with_sky

        n = self%used
        chunks = chunk_count(n)
        !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(n, chunks, chunk, low, high)
            if (self%staged > 0) then
                ! Die Nebenansicht zeigt die Welt ohne die Entities auf Bühnen.
                call visible_kernel(matrices(:, :, low:high), self%scale(low:high), self%stretch_x(low:high), &
                                    self%stretch_y(low:high), self%stretch_z(low:high), self%model(low:high), &
                                    self%alive(low:high), self%world_shown(low:high), bounds, centers, planes, eye, &
                                    far_model, far_distance, draw_distance, band, seen(low:high), also(low:high))
            else
                call visible_kernel(matrices(:, :, low:high), self%scale(low:high), self%stretch_x(low:high), &
                                    self%stretch_y(low:high), self%stretch_z(low:high), self%model(low:high), &
                                    self%alive(low:high), self%visible(low:high), bounds, centers, planes, eye, &
                                    far_model, far_distance, draw_distance, band, seen(low:high), also(low:high))
            end if
        end do
        ! POV-Modelle gehören nur ins Spielbild: Die Nebenansicht lässt sie aus.
        if (self%view_models > 0) then
            do concurrent (i = 1:n, self%view_model(i))
                seen(i) = 0
                also(i) = 0
            end do
        end if
        ! Himmelsmodelle stehen in jeder Weltansicht (wie die Skybox jeder Kamera in Unity).
        if (self%sky_models > 0) then
            with_sky = .false.
            if (present(sky)) with_sky = sky
            if (with_sky) then
                call sky_visible(self%sky_model(:n), self%alive(:n), self%visible(:n), self%model(:n), &
                                 matrices(:, :, :n), seen(:n), also(:n))
            else
                do concurrent (i = 1:n, self%sky_model(i))
                    seen(i) = 0
                    also(i) = 0
                end do
            end if
        end if
        count = 0
        do i = 1, n
            if (seen(i) > 0) count(seen(i)) = count(seen(i)) + 1
            if (also(i) > 0) count(also(i)) = count(also(i)) + 1
        end do
        total = 0
        missed = 0
        do m = 1, size(first)
            first(m) = total
            wanted = count(m)
            available = min(wanted, size(order) - total)
            count(m) = available
            missed = missed + wanted - available
            total = total + available
            next(m) = first(m)
        end do
        do i = 1, n
            m = seen(i)
            if (m == 0) cycle
            if (next(m) == first(m) + count(m)) cycle
            next(m) = next(m) + 1
            order(next(m)) = int(i - 1, c_int32_t)
        end do
        do i = 1, n
            m = also(i)
            if (m == 0) cycle
            if (next(m) == first(m) + count(m)) cycle
            next(m) = next(m) + 1
            order(next(m)) = int(i - 1, c_int32_t)
        end do
    end subroutine find_visible_view

    ! Sichttest einer Bühnenansicht über die Mitglieder ihrer Bühne (members: Plätze ab 1, aufsteigend) statt über alle
    ! Entities; derselbe visible_kernel und dieselbe Folge wie find_visible_view (je Modell erst alle ersten, dann alle
    ! zweiten Stufen, nach Platz). seen und also werden nur an den Plätzen der Mitglieder geschrieben; order nennt wie
    ! dort Plätze ab 0 (engine_views macht daraus danach die dichte Reihe).
    subroutine find_visible_members(self, members, planes, bounds, centers, matrices, order, first, count, total, eye, &
                                    far_model, far_distance, draw_distance, band, seen, also, next, missed)
        class(entity_store), intent(in) :: self
        integer, contiguous, intent(in) :: members(:)
        real(c_float), intent(in) :: planes(4, 6), eye(3), band
        real(c_float), contiguous, intent(in) :: bounds(:), centers(:, :), far_distance(:), draw_distance(:)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer(c_int32_t), contiguous, intent(out) :: order(:)
        integer, contiguous, intent(in) :: far_model(:)
        integer, contiguous, intent(out) :: first(:), count(:), next(:)
        integer, contiguous, intent(inout) :: seen(:), also(:)
        integer, intent(out) :: total, missed
        integer :: k, i, m, wanted, available

        ! Wenige Mitglieder: ein Thread, je Mitglied ein Stück der Länge eins.
        do k = 1, size(members)
            i = members(k)
            call visible_kernel(matrices(:, :, i:i), self%scale(i:i), self%stretch_x(i:i), self%stretch_y(i:i), &
                                self%stretch_z(i:i), self%model(i:i), self%alive(i:i), self%visible(i:i), bounds, &
                                centers, planes, eye, far_model, far_distance, draw_distance, band, seen(i:i), also(i:i))
            ! Ein POV-Modell steht nie auf einer Bühne (set_stage lehnt es ab); sicher ist sicher.
            if (self%view_model(i)) then
                seen(i) = 0
                also(i) = 0
            end if
        end do
        count = 0
        do k = 1, size(members)
            i = members(k)
            if (seen(i) > 0) count(seen(i)) = count(seen(i)) + 1
            if (also(i) > 0) count(also(i)) = count(also(i)) + 1
        end do
        total = 0
        missed = 0
        do m = 1, size(first)
            first(m) = total
            wanted = count(m)
            available = min(wanted, size(order) - total)
            count(m) = available
            missed = missed + wanted - available
            total = total + available
            next(m) = first(m)
        end do
        do k = 1, size(members)
            i = members(k)
            m = seen(i)
            if (m == 0) cycle
            if (next(m) == first(m) + count(m)) cycle
            next(m) = next(m) + 1
            order(next(m)) = int(i - 1, c_int32_t)
        end do
        do k = 1, size(members)
            i = members(k)
            m = also(i)
            if (m == 0) cycle
            if (next(m) == first(m) + count(m)) cycle
            next(m) = next(m) + 1
            order(next(m)) = int(i - 1, c_int32_t)
        end do
    end subroutine find_visible_members

    ! Sortiert Entity-Nummern (ab 0) so, dass die von eye am weitesten entfernte zuerst kommt.
    subroutine sort_back_to_front(self, order, eye)
        class(entity_store), intent(in) :: self
        integer(c_int32_t), intent(inout) :: order(:)
        real(c_float), intent(in) :: eye(3)

        integer :: n

        n = self%used
        call sort_far_to_near(order, self%position_x(:n), self%position_y(:n), self%position_z(:n), eye)
    end subroutine sort_back_to_front

    subroutine contacts_kernel(px, py, pz, reach, alive, first, second, count, overflow)
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:)
        real(c_float), intent(in) :: reach(:)
        logical, contiguous, intent(in) :: alive(:)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow

        ! Nur wenige Entities nehmen an Kollisionen teil. Ihre Daten werden erst dicht zusammengeschoben; die
        ! Paarsuche läuft dann über diese kurzen Arrays statt über alle Plätze.
        real(c_float) :: x(size(px)), y(size(px)), z(size(px)), r(size(px))
        integer :: id(size(px))
        integer :: i, m

        m = 0
        do i = 1, size(px)
            if (.not. alive(i) .or. reach(i) <= 0.0_c_float) cycle
            m = m + 1
            x(m) = px(i)
            y(m) = py(i)
            z(m) = pz(i)
            r(m) = reach(i)
            id(m) = i - 1
        end do
        call sphere_contacts(x(:m), y(:m), z(:m), r(:m), id(:m), first, second, count, overflow, "Entity-Berührungen")
    end subroutine contacts_kernel

    pure function capacity(self) result(maximum)
        class(entity_store), intent(in) :: self
        integer :: maximum

        maximum = size(self%model)
    end function capacity

    ! Rückt die festen Körper um dt Sekunden vor; sie verschieben dabei die Orte ihrer Entities.
    subroutine step_bodies(self, world, dt)
        class(entity_store), intent(inout) :: self
        type(body_world), intent(inout) :: world
        real(c_float), intent(in) :: dt

        integer :: n, i

        n = self%used
        ! Quader, die stillstehen oder geführt werden, stehen gedreht wie ihre Entity (um die Hochachse); geführte Netze
        ! folgen dazu der Drehung um x und z.
        world%yaw(:n) = self%rotation_y(:n)
        call world%take_tilts(self%rotation_x(:n), self%rotation_z(:n))
        if (world%offset_count == 0) then
            call world%step(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), self%alive(:n), dt, self%current_handle(:n))
        else
            ! Formversatz: Für die Dauer des Schritts stehen nur die versetzten Plätze auf der Mitte ihrer Form; der
            ! Aufwand hängt an ihrer Zahl, nicht an der aller Plätze (bodies_offsets.f90).
            call world%enter_centers(self%position_x(:n), self%position_y(:n), self%position_z(:n), &
                                     self%rotation_y(:n), self%scale(:n))
            call world%step(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), self%alive(:n), dt, self%current_handle(:n))
            call world%leave_centers(self%position_x(:n), self%position_y(:n), self%position_z(:n), &
                                     self%rotation_y(:n), self%scale(:n))
        end if
        ! Kennungen vor dem Skript einfrieren: Entfernen und Wiedervergeben eines Platzes im Rückruf
        ! darf aus einer alten Meldung keinen Treffer der neuen Entity machen.
        if (allocated(world%impacts)) then
            do i = 1, world%impacts%count
                world%impacts%events(i)%body_handle = self%handle_of(world%impacts%events(i)%body - 1)
                world%impacts%events(i)%other_handle = self%handle_of(world%impacts%events(i)%other - 1)
            end do
        end if
    end subroutine step_bodies

    ! Bewegt die Spielfigur der Entity id (ab 0) synchron um delta (body_world%move_figure), gegen die Welt im jetzigen
    ! Stand; span ist die Zeit eines Schritts. Liefert die Bits der Berührungen oder -1.
    function sweep_figure(self, world, id, delta, span) result(flags)
        class(entity_store), intent(inout) :: self
        type(body_world), intent(inout) :: world
        integer, intent(in) :: id
        real(c_float), intent(in) :: delta(3), span
        integer :: flags

        integer :: n

        flags = -1
        if (.not. self%is_alive(id)) return
        n = self%used
        world%yaw(:n) = self%rotation_y(:n)
        call world%take_tilts(self%rotation_x(:n), self%rotation_z(:n))
        if (world%offset_count == 0) then
            flags = world%move_figure(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), &
                                      self%alive(:n), id + 1, delta, span)
        else
            call world%enter_centers(self%position_x(:n), self%position_y(:n), self%position_z(:n), &
                                     self%rotation_y(:n), self%scale(:n))
            flags = world%move_figure(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), &
                                      self%alive(:n), id + 1, delta, span)
            call world%leave_centers(self%position_x(:n), self%position_y(:n), self%position_z(:n), &
                                     self%rotation_y(:n), self%scale(:n))
        end if
    end function sweep_figure

    ! Ein Stoß auf den Körper der Entity id (ab 0) am Punkt point der Welt.
    subroutine push_body(self, world, id, impulse, point)
        class(entity_store), intent(in) :: self
        type(body_world), intent(inout) :: world
        integer, intent(in) :: id
        real(c_float), intent(in) :: impulse(3), point(3)

        integer :: slot

        if (.not. self%is_alive(id)) return
        slot = id + 1
        call world%apply_impulse(slot, self%body_center(world, id), self%scale(slot), impulse, point)
    end subroutine push_body

    ! Verbindet den Körper der Entity id (ab 0) am Punkt anchor der Welt mit dem der Entity other (-1: mit der Welt)
    ! durch ein Gelenk der Art kind; liefert dessen Nummer in der Körperwelt oder 0.
    function link_bodies(self, world, kind, id, other, anchor, axis) result(joint)
        class(entity_store), intent(in) :: self
        type(body_world), intent(inout) :: world
        integer, intent(in) :: kind, id, other
        real(c_float), intent(in) :: anchor(3), axis(3)
        integer :: joint

        real(c_float) :: center_b(3)
        integer :: slot, partner

        joint = 0
        if (.not. self%is_alive(id)) return
        slot = id + 1
        partner = 0
        center_b = 0.0_c_float
        if (other /= -1) then
            if (.not. self%is_alive(other)) return
            partner = other + 1
            center_b = self%body_center(world, other)
        end if
        world%yaw(:self%used) = self%rotation_y(:self%used)
        joint = world%add_joint(kind, slot, partner, self%body_center(world, id), center_b, anchor, axis)
    end function link_bodies

    ! Nimmt der Entity id (ab 0) ihre Drehung, ohne dass das Bild dazwischen blendet: für Körper, deren Lage von da
    ! an die Physik führt.
    subroutine clear_rotation(self, id)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id

        integer :: slot

        if (.not. self%is_alive(id)) return
        slot = id + 1
        self%rotation_x(slot) = 0.0_c_float
        self%rotation_y(slot) = 0.0_c_float
        self%rotation_z(slot) = 0.0_c_float
        self%previous_rx(slot) = 0.0_c_float
        self%previous_ry(slot) = 0.0_c_float
        self%previous_rz(slot) = 0.0_c_float
    end subroutine clear_rotation

    ! Nächster fester Körper entlang eines Strahls; ignore ist eine Entity-Nummer, die übersprungen wird, oder -1.
    ! Lesende Abfrage mit aktuellen Schrittorten und stabilen Kennungen; kein Strahlcache wird verändert.
    pure subroutine query_bodies(self, world, mode, a, b, radius, delta, reach, filter, ignore, static_only, &
                                  results, count, total, error, work, exclude, box_half, blocking)
        class(entity_store), intent(in) :: self
        type(body_world), intent(in) :: world
        integer, intent(in) :: mode, ignore
        real(real64), intent(in) :: a(3), b(3), radius, delta(3), reach
        type(body_filter), intent(in) :: filter
        logical, intent(in) :: static_only
        type(query_result), intent(out) :: results(:)
        integer, intent(out) :: count, total, error, work(3)
        ! Plätze (ab 1), die diese Anfrage nicht zählt.
        integer, intent(in), optional :: exclude(:)
        ! Halbe Ausdehnungen eines achsenparallelen Kastens um a (b gleich a) statt der Strecke mit Radius.
        real(real64), intent(in), optional :: box_half(3)
        ! Erster sperrender Treffer eines Casts (bodies_queries%volume_query).
        logical, intent(in), optional :: blocking
        integer :: n
        n = self%used
        call volume_query(world, self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), &
                          self%alive(:n), self%current_handle(:n), self%rotation_y(:n), mode, a, b, radius, delta, &
                          reach, filter, ignore, static_only, results, count, total, error, work, exclude=exclude, &
                          box_half=box_half, blocking=blocking)
    end subroutine query_bodies

    function raycast_bodies(self, world, origin, direction, max_distance, ignore, static_only, solid, among, exclude, &
                            visible_only) result(hit)
        class(entity_store), intent(in) :: self
        type(body_world), intent(inout) :: world
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        logical, intent(in), optional :: static_only, solid
        ! Plätze der Körper (ab 1), die allein angesehen werden; die Drehungen gelten dann vom letzten Strahl ohne
        ! diese Liste.
        integer, intent(in), optional :: among(:)
        ! Plätze (ab 1), die diese Anfrage nicht zählt.
        integer, intent(in), optional :: exclude(:)
        ! Körper mit set-body-filter visible=false übergehen (Skriptstrahlen); ohne Angabe ungefiltert.
        logical, intent(in), optional :: visible_only
        type(ray_hit) :: hit

        integer :: n

        n = self%used
        if (.not. present(among)) call world%take_tilts(self%rotation_x(:n), self%rotation_z(:n))
        hit = world%raycast(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), self%alive(:n), &
                            origin, direction, max_distance, ignore + 1, static_only, solid, among, self%rotation_y(:n), &
                            exclude=exclude, visible_only=visible_only)
    end function raycast_bodies

    ! Strahl gegen genau den Körper auf Platz slot (ab 1) mit den aktuellen Schrittorten; die Drehung der Entity um die
    ! Hochachse (auch eine gerade über FFI geschriebene) kommt mit, bei geführten Netzen auch die um x und z.
    function raycast_body(self, world, slot, origin, direction, max_distance) result(hit)
        class(entity_store), intent(in) :: self
        type(body_world), intent(inout) :: world
        integer, intent(in) :: slot
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        type(ray_hit) :: hit

        integer :: n

        n = self%used
        if (slot < 1 .or. slot > n) return
        call world%take_tilts(self%rotation_x(:n), self%rotation_z(:n))
        hit = world%raycast_body(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), &
                                 self%alive(:n), slot, origin, direction, max_distance, self%rotation_y(slot))
    end function raycast_body

    ! Alle Durchgänge eines Strahls durch feste Körper, nach Entfernung geordnet (body_world%raycast_all); ignore wie
    ! bei raycast_bodies.
    subroutine raycast_bodies_all(self, world, origin, direction, max_distance, ignore, passes, count, exclude, &
                                  visible_only)
        class(entity_store), intent(in) :: self
        type(body_world), intent(inout) :: world
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        type(ray_pass), intent(inout) :: passes(:)
        integer, intent(out) :: count
        ! Plätze (ab 1), die diese Anfrage nicht zählt.
        integer, intent(in), optional :: exclude(:)
        logical, intent(in), optional :: visible_only

        integer :: n

        n = self%used
        call world%take_tilts(self%rotation_x(:n), self%rotation_z(:n))
        call world%raycast_all(self%position_x(:n), self%position_y(:n), self%position_z(:n), self%scale(:n), &
                               self%alive(:n), origin, direction, max_distance, ignore + 1, passes, count, &
                               yaw_values=self%rotation_y(:n), exclude=exclude, visible_only=visible_only)
    end subroutine raycast_bodies_all

    ! Der Rahmen des Körpers auf dem Platz slot (ab 1) in der Welt; exists sagt, ob es dort eine Entity mit einem
    ! Körper von Ausdehnung gibt.
    subroutine body_frame(self, world, slot, low, high, exists)
        class(entity_store), intent(in) :: self
        type(body_world), intent(in) :: world
        integer, intent(in) :: slot
        real(c_float), intent(out) :: low(3), high(3)
        logical, intent(out) :: exists

        low = 0.0_c_float
        high = 0.0_c_float
        exists = slot >= 1 .and. slot <= self%used
        if (.not. exists) return
        call world%frame_of(slot, self%body_center(world, slot - 1), self%scale(slot), low, high)
        exists = low(1) <= high(1)
    end subroutine body_frame

    ! Die Mitte der Form des Körpers der Entity id (ab 0) in der Welt: ihr Ort, mit Formversatz um ihn verschoben
    ! (body_world%center_of). Für alles, was eine Körperform an einem einzelnen Platz rechnet.
    pure function body_center(self, world, id) result(center)
        class(entity_store), intent(in) :: self
        type(body_world), intent(in) :: world
        integer, intent(in) :: id
        real(c_float) :: center(3)

        integer :: slot

        center = 0.0_c_float
        if (id < 0 .or. id >= self%used) return
        slot = id + 1
        center = world%center_of(slot, [self%position_x(slot), self%position_y(slot), self%position_z(slot)], &
                                 self%rotation_y(slot), self%scale(slot))
    end function body_center

    ! Generation des Platzes der Entity id (ab 0): ändert sich, wenn die Entity entfernt wird. -1 für Nummern
    ! außerhalb des bisher benutzten Bereichs.
    pure function generation_of(self, id) result(generation)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        integer :: generation

        generation = -1
        if (id >= 0 .and. id < self%used) generation = self%generation(id + 1)
    end function generation_of

    ! Zahl der ausgemusterten Plätze (siehe despawn).
    pure function retired_count(self) result(count)
        class(entity_store), intent(in) :: self
        integer :: count

        count = self%retired
    end function retired_count

    ! Kennung der Entity auf dem Platz id (ab 0), wie Skripte sie bekommen: Platz und Generation in einer Zahl.
    ! Wird die Entity entfernt, passt die Kennung nicht mehr, auch wenn der Platz neu vergeben ist. Die Generation
    ! zählt nur so weit, wie neben dem Platz Bits frei sind; danach ist der Platz ausgemustert und lebt nie wieder,
    ! die abgeschnittene Generation eines toten Platzes trifft also keine lebende Entity.
    pure function handle_of(self, id) result(handle)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        integer :: handle

        handle = -1
        if (id < 0 .or. id >= self%used) return
        handle = id + ishft(iand(self%generation(id + 1), 2**(30 - self%slot_bits) - 1), self%slot_bits)
    end function handle_of

    ! Platz (ab 0) der lebenden Entity mit dieser Kennung; -1, wenn es sie nicht oder nicht mehr gibt.
    pure function resolve(self, handle) result(id)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: handle
        integer :: id

        id = -1
        if (handle < 0) return
        id = iand(handle, 2**self%slot_bits - 1)
        if (id >= self%used) then
            id = -1
        else if (.not. self%alive(id + 1) .or. self%handle_of(id) /= handle) then
            id = -1
        end if
    end function resolve

    ! Matrix der Entity auf dem Platz slot aus ihrem Ort, ihrer Drehung und ihrer Größe.
    pure function world_matrix(self, slot) result(m)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: m(4, 4)

        m = compose([self%position_x(slot), self%position_y(slot), self%position_z(slot)], &
                    [self%rotation_x(slot), self%rotation_y(slot), self%rotation_z(slot)], &
                    self%scale(slot) * [self%stretch_x(slot), self%stretch_y(slot), self%stretch_z(slot)])
    end function world_matrix

    pure function step_yaw_delta(self, slot) result(delta)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: delta, difference

        delta = 0.0_c_float
        if (self%fresh(slot)) return
        difference = self%rotation_y(slot) - self%previous_ry(slot)
        delta = atan2(sin(difference), cos(difference))
    end function step_yaw_delta

    ! Setzt Ort, Drehung und Größe der Entity id (ab 0) auf einmal. Die Größe steht danach ganz in der Streckung
    ! je Achse, die Skalierung ist 1.
    subroutine set_transform(self, id, position, rotation, scale)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: position(3), rotation(3), scale(3)

        integer :: slot

        if (.not. self%is_alive(id)) return
        slot = id + 1
        self%position_x(slot) = position(1)
        self%position_y(slot) = position(2)
        self%position_z(slot) = position(3)
        self%rotation_x(slot) = rotation(1)
        self%rotation_y(slot) = rotation(2)
        self%rotation_z(slot) = rotation(3)
        self%scale(slot) = 1.0_c_float
        self%stretch_x(slot) = scale(1)
        self%stretch_y(slot) = scale(2)
        self%stretch_z(slot) = scale(3)
    end subroutine set_transform

    ! Hängt child an parent (Nummern ab 0): child behält seine jetzige Lage relativ zu parent und folgt ihm von
    ! nun an. War child schon angehängt, gilt die neue Bindung.
    subroutine attach(self, child, parent)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: child, parent

        integer, allocatable :: larger_child(:), larger_parent(:)
        real(c_float), allocatable :: larger_local(:, :, :)
        logical, allocatable :: larger_authored(:)
        integer :: i, n
        logical :: out_of_order

        if (child == parent .or. .not. self%is_alive(child) .or. .not. self%is_alive(parent)) return
        call self%detach(child)
        self%revision = self%revision + 1
        n = self%attached_count
        if (n == size(self%attached_child)) then
            allocate (larger_child(2 * n), larger_parent(2 * n), larger_local(4, 4, 2 * n))
            allocate (larger_authored(2 * n))
            larger_child(:n) = self%attached_child
            larger_parent(:n) = self%attached_parent
            larger_local(:, :, :n) = self%attached_local
            larger_authored(:n) = self%attached_authored
            call move_alloc(larger_child, self%attached_child)
            call move_alloc(larger_parent, self%attached_parent)
            call move_alloc(larger_local, self%attached_local)
            call move_alloc(larger_authored, self%attached_authored)
        end if
        self%attached_child(n + 1) = child + 1
        self%attached_parent(n + 1) = parent + 1
        self%attached_local(:, :, n + 1) = matmul(inverse_affine(self%world_matrix(parent + 1)), self%world_matrix(child + 1))
        self%attached_authored(n + 1) = .false.
        self%attached_count = n + 1
        ! Die Liste muss Eltern vor ihren Kindern führen, sonst liefe ein Enkel beim Umhängen einen Schritt nach. Hinten
        ! angehängt ist sie nur dann falsch, wenn schon eine Bindung an child hängt; sonst bleibt sie genau, wie sie
        ! war. Ein Kreis bleibt stehen (sort_attached).
        out_of_order = .false.
        do i = 1, n
            if (self%attached_parent(i) == child + 1) then
                out_of_order = .true.
                exit
            end if
        end do
        if (out_of_order) call sort_attached(self)
    end subroutine attach

    ! Bringt die Nachführliste in eine Folge, in der jede Bindung vor denen steht, die an ihrem Kind hängen; die
    ! bisherige Folge bleibt dabei so weit wie möglich erhalten. Was zu einem Kreis gehört, kommt in seiner bisherigen
    ! Folge hinten dran: Das Anhängen darf nie hängen.
    subroutine sort_attached(self)
        class(entity_store), intent(inout) :: self

        integer, allocatable :: order(:), old_child(:), old_parent(:)
        real(c_float), allocatable :: old_local(:, :, :)
        logical, allocatable :: emitted(:), waits(:), old_authored(:)
        integer :: n, i, j, kept, next

        n = self%attached_count
        allocate (order(n), old_child(n), old_parent(n), old_local(4, 4, n), emitted(n), waits(n))
        old_child = self%attached_child(:n)
        old_parent = self%attached_parent(:n)
        old_local = self%attached_local(:, :, :n)
        old_authored = self%attached_authored(:n)
        emitted = .false.
        ! waits: Die Bindung muss warten, solange die Bindung ihres Elternobjekts noch nicht steht.
        do i = 1, n
            waits(i) = .false.
            do j = 1, n
                if (old_child(j) == old_parent(i)) then
                    waits(i) = .true.
                    exit
                end if
            end do
        end do
        kept = 0
        do
            next = 0
            do i = 1, n
                if (.not. emitted(i) .and. .not. waits(i)) then
                    next = i
                    exit
                end if
            end do
            if (next == 0) exit
            kept = kept + 1
            order(kept) = next
            emitted(next) = .true.
            do i = 1, n
                if (.not. emitted(i) .and. old_parent(i) == old_child(next)) waits(i) = .false.
            end do
        end do
        ! Ein Kreis (oder was daran hängt) bleibt in seiner bisherigen Folge am Ende stehen.
        do i = 1, n
            if (.not. emitted(i)) then
                kept = kept + 1
                order(kept) = i
            end if
        end do
        do i = 1, n
            self%attached_child(i) = old_child(order(i))
            self%attached_parent(i) = old_parent(order(i))
            self%attached_local(:, :, i) = old_local(:, :, order(i))
            self%attached_authored(i) = old_authored(order(i))
        end do
    end subroutine sort_attached

    ! Löst child von dem, woran es hängt; es bleibt, wo es ist.
    subroutine detach(self, child)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: child

        integer :: i, n

        n = self%attached_count
        do i = 1, n
            if (self%attached_child(i) /= child + 1) cycle
            self%revision = self%revision + 1
            ! Die Reihenfolge bleibt erhalten: Eltern werden vor ihren Kindern nachgeführt.
            self%attached_child(i:n - 1) = self%attached_child(i + 1:n)
            self%attached_parent(i:n - 1) = self%attached_parent(i + 1:n)
            self%attached_local(:, :, i:n - 1) = self%attached_local(:, :, i + 1:n)
            self%attached_authored(i:n - 1) = self%attached_authored(i + 1:n)
            self%attached_count = n - 1
            return
        end do
    end subroutine detach

    ! Geht die an parent (Platz ab 1) hängenden Entities durch: cursor beginnt bei 0 und rückt mit jedem Aufruf vor;
    ! child ist der Platz (ab 1) der nächsten, 0, wenn keine mehr kommt.
    pure subroutine next_child(self, parent, cursor, child)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: parent
        integer, intent(inout) :: cursor
        integer, intent(out) :: child

        child = 0
        do while (cursor < self%attached_count)
            cursor = cursor + 1
            if (self%attached_parent(cursor) == parent) then
                child = self%attached_child(cursor)
                return
            end if
        end do
    end subroutine next_child

    ! Die Bindung mit der Nummer index (ab 1, in der Folge des Anhängens): child ist der Platz (ab 1) der hängenden
    ! Entity, parent der Platz der Entity, an der sie hängt; beide 0 jenseits der letzten Bindung. Für Schleifen über
    ! alles Angehängte, ohne je Entity die Liste abzusuchen.
    pure subroutine attachment(self, index, child, parent)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        integer, intent(out) :: child, parent

        child = 0
        parent = 0
        if (index < 1 .or. index > self%attached_count) return
        child = self%attached_child(index)
        parent = self%attached_parent(index)
    end subroutine attachment

    ! Ob child (ab 0) an parent (ab 0) gehängt einen Kreis schlösse: parent selbst oder einer seiner Vorfahren ist
    ! child. attach lässt Kreise zu (sort_attached stellt sie hinten an); die Skript-API weist sie damit ab.
    pure logical function closes_cycle(self, child, parent) result(cycle_found)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: child, parent

        integer :: above, steps

        cycle_found = .false.
        if (child < 0 .or. parent < 0 .or. child == parent) return
        above = parent + 1
        steps = 0
        ! Die Grenze fängt einen Kreis ab, der schon oberhalb von parent steht.
        do while (above /= 0 .and. steps <= self%attached_count)
            if (above == child + 1) then
                cycle_found = .true.
                return
            end if
            above = self%parent_of(above)
            steps = steps + 1
        end do
    end function closes_cycle

    ! Der Platz (ab 1) der Entity, an der die Entity auf dem Platz child hängt; 0, wenn sie an keiner hängt.
    pure function parent_of(self, child) result(parent)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: child
        integer :: parent

        integer :: i

        parent = 0
        do i = 1, self%attached_count
            if (self%attached_child(i) /= child) cycle
            parent = self%attached_parent(i)
            return
        end do
    end function parent_of

    ! Der Weg der Entity auf dem Platz slot seit dem Beginn des laufenden Schritts der Spiellogik; 0, wenn sie erst
    ! in diesem Schritt entstanden ist oder versetzt wurde (dieselbe Regel wie beim Mischen fürs Bild).
    pure function step_shift(self, slot) result(shift)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float) :: shift(3)

        shift = 0.0_c_float
        if (slot < 1 .or. slot > self%used) return
        if (self%fresh(slot)) return
        shift = [self%position_x(slot) - self%previous_x(slot), self%position_y(slot) - self%previous_y(slot), &
                 self%position_z(slot) - self%previous_z(slot)]
        if (sum(shift**2) > JUMP_SQUARED) shift = 0.0_c_float
    end function step_shift

    ! Die Entity id (ab 0) steht danach am Ort der Entity other; Drehung und Größe bleiben.
    subroutine take_place(self, id, other)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id, other

        if (.not. self%is_alive(id) .or. .not. self%is_alive(other)) return
        self%position_x(id + 1) = self%position_x(other + 1)
        self%position_y(id + 1) = self%position_y(other + 1)
        self%position_z(id + 1) = self%position_z(other + 1)
    end subroutine take_place

    ! Stellt die Entity id (ab 0) an diesen Ort, um die Hochachse auf yaw gedreht (Bogenmaß) und sonst aufrecht;
    ! ihre Größe bleibt. Das Bild zeigt sie dort ohne Zwischenlage (sie wurde versetzt, nicht bewegt).
    subroutine stand_at(self, id, position, yaw)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: position(3), yaw

        integer :: slot

        if (.not. self%is_alive(id)) return
        slot = id + 1
        self%position_x(slot) = position(1)
        self%position_y(slot) = position(2)
        self%position_z(slot) = position(3)
        self%rotation_x(slot) = 0.0_c_float
        self%rotation_y(slot) = yaw
        self%rotation_z(slot) = 0.0_c_float
        self%fresh(slot) = .true.
    end subroutine stand_at

    ! Nimmt die jetzige Lage als früheren Stand (nachdem ein Abzug sie gesetzt hat): Sie ist versetzt, nicht bewegt,
    ! und erscheint ohne Zwischenlage; ihr Weg seit dem Beginn des Schritts bleibt 0.
    subroutine restored_pose(self, id)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: id

        integer :: slot

        if (.not. self%is_alive(id)) return
        slot = id + 1
        self%previous_x(slot) = self%position_x(slot)
        self%previous_y(slot) = self%position_y(slot)
        self%previous_z(slot) = self%position_z(slot)
        self%previous_rx(slot) = self%rotation_x(slot)
        self%previous_ry(slot) = self%rotation_y(slot)
        self%previous_rz(slot) = self%rotation_z(slot)
        self%fresh(slot) = .true.
    end subroutine restored_pose

    ! Setzt die Lage der angehängten Entity child (ab 0) im Raum ihrer Eltern neu; ohne Bindung geschieht nichts.
    subroutine set_attached_local(self, child, local)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: child
        real(c_float), intent(in) :: local(4, 4)

        integer :: i

        do i = 1, self%attached_count
            if (self%attached_child(i) /= child + 1) cycle
            self%attached_local(:, :, i) = local
            return
        end do
    end subroutine set_attached_local

    ! Einmal pro Frame: führt alle angehängten Entities ihren Eltern nach. Sollte es die Eltern nicht mehr geben
    ! (despawn räumt das eigentlich selbst ab), kommt das Kind in orphans (Nummern ab 0); der Aufrufer entfernt es.
    subroutine update_attached(self, orphans, orphan_count)
        class(entity_store), intent(inout) :: self
        integer, intent(inout) :: orphans(:)
        integer, intent(out) :: orphan_count

        real(c_float) :: position(3), rotation(3), scale(3)
        integer :: i, kept, child, parent

        orphan_count = 0
        kept = 0
        do i = 1, self%attached_count
            child = self%attached_child(i)
            parent = self%attached_parent(i)
            if (.not. self%alive(child)) cycle
            if (.not. self%alive(parent)) then
                if (orphan_count < size(orphans)) then
                    orphan_count = orphan_count + 1
                    orphans(orphan_count) = child - 1
                end if
                cycle
            end if
            call decompose(matmul(self%world_matrix(parent), self%attached_local(:, :, i)), position, rotation, scale)
            call self%set_transform(child - 1, position, rotation, scale)
            kept = kept + 1
            self%attached_child(kept) = child
            self%attached_parent(kept) = parent
            self%attached_local(:, :, kept) = self%attached_local(:, :, i)
            self%attached_authored(kept) = self%attached_authored(i)
        end do
        self%attached_count = kept
    end subroutine update_attached

    ! Ort der Entity mit der Nummer id (ab 0); der Aufrufer prüft vorher mit is_alive, dass es sie gibt.
    pure function position_of(self, id) result(position)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        real(c_float) :: position(3)

        position = [self%position_x(id + 1), self%position_y(id + 1), self%position_z(id + 1)]
    end function position_of

    ! Modellmatrix der Entity mit der Nummer id (ab 0) im jetzigen Stand; der Aufrufer prüft vorher mit is_alive.
    ! Der Faktor, um den die Entity (Nummer ab 0) den Radius ihres Modells streckt: Größe mal größte Streckung.
    pure function reach_of(self, id) result(factor)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        real(c_float) :: factor

        factor = 1.0_c_float
        if (id < 0 .or. id >= self%used) return
        factor = self%scale(id + 1) * max(abs(self%stretch_x(id + 1)), abs(self%stretch_y(id + 1)), abs(self%stretch_z(id + 1)))
    end function reach_of

    pure function matrix_of(self, id) result(matrix)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: id
        real(c_float) :: matrix(4, 4)

        real(c_float) :: single(4, 4, 1)
        integer :: i

        i = id + 1
        call matrices_kernel(self%position_x(i:i), self%position_y(i:i), self%position_z(i:i), self%rotation_x(i:i), &
                             self%rotation_y(i:i), self%rotation_z(i:i), self%scale(i:i), self%stretch_x(i:i), &
                             self%stretch_y(i:i), self%stretch_z(i:i), self%previous_x(i:i), self%previous_y(i:i), &
                             self%previous_z(i:i), self%previous_rx(i:i), self%previous_ry(i:i), self%previous_rz(i:i), &
                             self%fresh(i:i), 1.0_c_float, single)
        matrix = single(:, :, 1)
    end function matrix_of

    ! Modell der Entity mit der Nummer index (ab 1).
    pure function model_of(self, index) result(model)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: index
        integer :: model

        model = self%model(index)
    end function model_of

    ! Gibt der Entity auf dem Platz index (ab 1) ein anderes Modell.
    subroutine set_model(self, index, model)
        class(entity_store), intent(inout) :: self
        integer, intent(in) :: index, model

        if (self%model(index) /= model) self%revision = self%revision + 1
        self%model(index) = model
    end subroutine set_model

    ! Setzt used(m) für jedes Modell m, das eine lebende Entity zeigt.
    pure subroutine mark_models(self, used)
        class(entity_store), intent(in) :: self
        logical, intent(inout) :: used(:)

        integer :: slot

        do slot = 1, self%used
            if (.not. self%alive(slot)) cycle
            if (self%model(slot) >= 1 .and. self%model(slot) <= size(used)) used(self%model(slot)) = .true.
        end do
    end subroutine mark_models

    ! Adresse eines der Arrays: 0..2 Position x, y, z; 3..5 Drehung x, y, z; 6 Skalierung; 7 Kollisionsradius.
    ! Sonst NULL.
    function array_address(self, component) result(address)
        class(entity_store), intent(in), target :: self
        integer, intent(in) :: component
        type(c_ptr) :: address

        select case (component)
        case (0); address = c_loc(self%position_x)
        case (1); address = c_loc(self%position_y)
        case (2); address = c_loc(self%position_z)
        case (3); address = c_loc(self%rotation_x)
        case (4); address = c_loc(self%rotation_y)
        case (5); address = c_loc(self%rotation_z)
        case (6); address = c_loc(self%scale)
        case (7); address = c_loc(self%radius)
        case (8); address = c_loc(self%stretch_x)
        case (9); address = c_loc(self%stretch_y)
        case (10); address = c_loc(self%stretch_z)
        case default; address = c_null_ptr
        end select
    end function array_address

    ! Schreibt die Modellmatrizen aller Entities nach matrices(:, :, 1:count).
    ! Adresse des Arrays mit der gültigen Kennung je Platz, für Skripte.
    function handles_address(self) result(address)
        class(entity_store), intent(in), target :: self
        type(c_ptr) :: address

        address = c_loc(self%current_handle)
    end function handles_address

    ! Zu Beginn jedes Schritts der Spiellogik: merkt sich die Lage aller Entities als früheren Stand.
    subroutine remember(self)
        class(entity_store), intent(inout) :: self

        integer :: n

        n = self%used
        self%previous_x(:n) = self%position_x(:n)
        self%previous_y(:n) = self%position_y(:n)
        self%previous_z(:n) = self%position_z(:n)
        self%previous_rx(:n) = self%rotation_x(:n)
        self%previous_ry(:n) = self%rotation_y(:n)
        self%previous_rz(:n) = self%rotation_z(:n)
        self%fresh(:n) = .false.
    end subroutine remember

    ! Wie weit das Bild die Entity auf dem Platz slot vom früheren Stand zum jetzigen rückt: blend, oder 1, wenn sie
    ! in diesem Schritt entstanden ist oder versetzt wurde. Dieselbe Regel wie in matrices_kernel, für alles, was
    ! außerhalb der Entities mitgemischt wird (die Lage frei drehender Körper).
    pure function blend_weight(self, slot, blend) result(weight)
        class(entity_store), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: blend
        real(c_float) :: weight

        weight = blend
        if (self%fresh(slot)) then
            weight = 1.0_c_float
        else if ((self%position_x(slot) - self%previous_x(slot))**2 + (self%position_y(slot) - self%previous_y(slot))**2 &
                 + (self%position_z(slot) - self%previous_z(slot))**2 > JUMP_SQUARED) then
            weight = 1.0_c_float
        end if
    end function blend_weight

    ! Modellmatrizen aller Entities. blend zwischen 0 und 1 mischt den früheren Stand (0) mit dem jetzigen (1);
    ! mit 1 gilt genau der jetzige.
    subroutine compute_matrices(self, matrices, blend)
        class(entity_store), intent(in) :: self
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        real(c_float), intent(in) :: blend

        integer :: n, chunks, chunk, low, high

        n = self%used
        chunks = chunk_count(n)
        !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(n, chunks, chunk, low, high)
            call matrices_kernel(self%position_x(low:high), self%position_y(low:high), self%position_z(low:high), &
                                 self%rotation_x(low:high), self%rotation_y(low:high), self%rotation_z(low:high), &
                                 self%scale(low:high), self%stretch_x(low:high), self%stretch_y(low:high), &
                                 self%stretch_z(low:high), self%previous_x(low:high), self%previous_y(low:high), &
                                 self%previous_z(low:high), self%previous_rx(low:high), self%previous_ry(low:high), &
                                 self%previous_rz(low:high), self%fresh(low:high), blend, matrices(:, :, low:high))
        end do
    end subroutine compute_matrices

    ! Modellmatrizen nur der Plätze members (ab 1) an ihrer Stelle in matrices; die übrigen bleiben, wie sie sind.
    subroutine compute_member_matrices(self, matrices, blend, members)
        class(entity_store), intent(in) :: self
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        real(c_float), intent(in) :: blend
        integer, contiguous, intent(in) :: members(:)

        integer :: k, i

        do k = 1, size(members)
            i = members(k)
            if (i < 1 .or. i > self%used) cycle
            call matrices_kernel(self%position_x(i:i), self%position_y(i:i), self%position_z(i:i), &
                                 self%rotation_x(i:i), self%rotation_y(i:i), self%rotation_z(i:i), &
                                 self%scale(i:i), self%stretch_x(i:i), self%stretch_y(i:i), &
                                 self%stretch_z(i:i), self%previous_x(i:i), self%previous_y(i:i), &
                                 self%previous_z(i:i), self%previous_rx(i:i), self%previous_ry(i:i), &
                                 self%previous_rz(i:i), self%fresh(i:i), blend, matrices(:, :, i:i))
        end do
    end subroutine compute_member_matrices

    ! Zählt je Modell die sichtbaren Entities eines Stücks. seen nennt je Entity das Modell, als das sie gezeichnet
    ! wird, oder 0. Nimmt den Platz slot (ab 1) in die Liste seiner neuen Bühne auf, nach Platz geordnet.
    subroutine join_stage(self, slot, stage)
        type(entity_store), intent(inout) :: self
        integer, intent(in) :: slot, stage

        integer :: n, k

        if (.not. allocated(self%stage_members)) then
            allocate (self%stage_members(STAGE_MEMBER_LIMIT, MAX_STAGES))
            self%stage_members = 0
        end if
        n = self%stage_member_count(stage)
        k = n
        do while (k >= 1)
            if (self%stage_members(k, stage) < slot) exit
            self%stage_members(k + 1, stage) = self%stage_members(k, stage)
            k = k - 1
        end do
        self%stage_members(k + 1, stage) = slot
        self%stage_member_count(stage) = n + 1
    end subroutine join_stage

    ! Nimmt den Platz slot (ab 1) aus der Liste seiner Bühne; die Folge der übrigen bleibt.
    subroutine leave_stage(self, slot)
        type(entity_store), intent(inout) :: self
        integer, intent(in) :: slot

        integer :: stage, n, k

        stage = int(self%stage(slot))
        if (stage < 1 .or. stage > MAX_STAGES) return
        if (.not. allocated(self%stage_members)) return
        n = self%stage_member_count(stage)
        do k = 1, n
            if (self%stage_members(k, stage) /= slot) cycle
            self%stage_members(k:n - 1, stage) = self%stage_members(k + 1:n, stage)
            self%stage_members(n, stage) = 0
            self%stage_member_count(stage) = n - 1
            return
        end do
    end subroutine leave_stage

    pure subroutine count_models(seen, counted)
        integer, contiguous, intent(in) :: seen(:)
        integer, intent(out) :: counted(:)

        ! Gezählt wird in einem eigenen Array: Die Ergebnisse aller Stücke liegen im Speicher nebeneinander, und
        ! Threads, die dort abwechselnd hochzählen, bremsen einander aus.
        integer :: own(size(counted)), i

        own = 0
        do i = 1, size(seen)
            if (seen(i) > 0) own(seen(i)) = own(seen(i)) + 1
        end do
        counted = own
    end subroutine count_models

    ! Trägt die sichtbaren Entities eines Stücks, das beim Platz offset beginnt, hinter den Stellen next (je Modell)
    ! in order ein. Verschiedene Stücke schreiben an verschiedene Stellen.
    pure subroutine place_models(seen, offset, next, order)
        integer, contiguous, intent(in) :: seen(:)
        integer, intent(in) :: offset
        integer, intent(in) :: next(:)
        integer(c_int32_t), intent(inout) :: order(:)

        ! Eigene Zähler, aus demselben Grund wie in count_models.
        integer :: own(size(next)), i, m

        own = next
        do i = 1, size(seen)
            m = seen(i)
            if (m == 0) cycle
            own(m) = own(m) + 1
            order(own(m)) = int(offset + i - 2, c_int32_t)
        end do
    end subroutine place_models

    ! Welche Entities im Sichtkegel liegen: lebend, nicht ausgeblendet, und die Kugel um ihr Modell (Mittelpunkt aus
    ! model_centers, mit der Matrix der Entity in die Welt gebracht; Radius aus model_bounds mal ihrer größten
    ! Ausdehnung) schneidet alle sechs Ebenen. Entfernungen zählen ab diesem Mittelpunkt. seen nennt das Modell, als das
    ! die Entity gezeichnet wird: ihr eigenes, mit der Entfernung von eye ein gröberes, oder 0 (nicht zu sehen).
    pure subroutine visible_kernel(matrices, scale, tx, ty, tz, model, alive, shown, model_bounds, model_centers, planes, eye, &
                                   far_model, far_distance, draw_distance, band, seen, also)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        real(c_float), contiguous, intent(in) :: scale(:), tx(:), ty(:), tz(:)
        integer, contiguous, intent(in) :: model(:)
        logical, contiguous, intent(in) :: alive(:), shown(:)
        real(c_float), intent(in) :: model_bounds(:), model_centers(:, :), planes(4, 6), eye(3), far_distance(:), draw_distance(:)
        integer, intent(in) :: far_model(:)
        ! band: Anteil der Wechselentfernung, über den zwei Stufen ineinander übergehen (0: harter Wechsel). In diesem
        ! Band nennt also die gröbere Stufe dazu, und die Matrix der Entity bekommt in den dritten Wert ihrer letzten
        ! Zeile die Nummer des feineren Modells plus den Anteil, der von ihm bleibt (zwischen 0 und 1): Daran erkennt
        ! shaders/mesh.vert, welche der beiden Stufen ein Auftrag zeichnet, und mesh.frag verwirft nach einem Raster
        ! die eine Hälfte hier, die andere dort. Ebenso blendet aus, wer seine Sichtweite erreicht (dann ohne zweite
        ! Stufe).
        real(c_float), intent(in) :: band
        integer, contiguous, intent(out) :: seen(:), also(:)

        ! So viele Stufen für die Ferne folgt die Prüfung höchstens.
        integer, parameter :: MAX_LEVELS = 3
        real(c_float) :: reach, extent, away, px, py, pz, share, edge
        integer :: i, m, level, coarser
        logical :: inside

        do concurrent (i = 1:size(scale)) local(reach, extent, away, px, py, pz, m, level, inside, share, edge, coarser)
            ! Freie Plätze haben kein Modell; der Index 1 hält die Abfrage gültig, gezeichnet werden sie ohnehin nicht.
            m = max(1, model(i))
            extent = scale(i) * max(abs(tx(i)), abs(ty(i)), abs(tz(i)))
            reach = model_bounds(m) * extent
            px = matrices(1, 1, i) * model_centers(1, m) + matrices(1, 2, i) * model_centers(2, m) &
                 + matrices(1, 3, i) * model_centers(3, m) + matrices(1, 4, i)
            py = matrices(2, 1, i) * model_centers(1, m) + matrices(2, 2, i) * model_centers(2, m) &
                 + matrices(2, 3, i) * model_centers(3, m) + matrices(2, 4, i)
            pz = matrices(3, 1, i) * model_centers(1, m) + matrices(3, 2, i) * model_centers(2, m) &
                 + matrices(3, 3, i) * model_centers(3, m) + matrices(3, 4, i)
            inside = alive(i) .and. shown(i) &
                .and. planes(1, 1) * px + planes(2, 1) * py + planes(3, 1) * pz + planes(4, 1) >= -reach &
                .and. planes(1, 2) * px + planes(2, 2) * py + planes(3, 2) * pz + planes(4, 2) >= -reach &
                .and. planes(1, 3) * px + planes(2, 3) * py + planes(3, 3) * pz + planes(4, 3) >= -reach &
                .and. planes(1, 4) * px + planes(2, 4) * py + planes(3, 4) * pz + planes(4, 4) >= -reach &
                .and. planes(1, 5) * px + planes(2, 5) * py + planes(3, 5) * pz + planes(4, 5) >= -reach &
                .and. planes(1, 6) * px + planes(2, 6) * py + planes(3, 6) * pz + planes(4, 6) >= -reach
            ! Entfernung, als wäre die Entity so groß wie ihr Modell: Größeres bleibt entsprechend länger fein.
            away = sqrt((px - eye(1))**2 + (py - eye(2))**2 + (pz - eye(3))**2) / max(extent, 1.0e-6_c_float)
            share = 0.0_c_float
            coarser = 0
            if (draw_distance(m) > 0.0_c_float) then
                if (away > draw_distance(m)) then
                    inside = .false.
                else if (band > 0.0_c_float) then
                    ! Kurz vor der Sichtweite blendet die Entity aus.
                    edge = draw_distance(m) * (1.0_c_float - band)
                    if (away > edge) share = (draw_distance(m) - away) / (draw_distance(m) - edge)
                end if
            end if
            do level = 1, MAX_LEVELS
                if (far_model(m) <= 0) exit
                if (away > far_distance(m)) then
                    m = far_model(m)
                else
                    ! Im Band vor dem Wechsel: beide Stufen. Wer schon an der Sichtweite ausblendet, wechselt hart.
                    edge = far_distance(m) * (1.0_c_float - band)
                    if (band > 0.0_c_float .and. away > edge .and. share == 0.0_c_float) then
                        share = (far_distance(m) - away) / (far_distance(m) - edge)
                        coarser = far_model(m)
                    end if
                    exit
                end if
            end do
            seen(i) = merge(m, 0, inside)
            also(i) = merge(coarser, 0, inside)
            if (band > 0.0_c_float) then
                ! Nummer des feineren Modells und dahinter der Anteil; 0: nichts zu blenden.
                matrices(4, 3, i) = 0.0_c_float
                if (inside .and. share > 0.0_c_float) then
                    matrices(4, 3, i) = real(m, c_float) + min(max(share, 0.002_c_float), 0.998_c_float)
                end if
            end if
        end do
    end subroutine visible_kernel

    ! Ein lebendes, sichtbares Himmelsmodell steht im Bild, gleich wo es liegt und wie weit: mit seinem eigenen
    ! (feinsten) Modell, ohne zweite Stufe und ohne Überblenden (dritter Wert der letzten Zeile 0).
    pure subroutine sky_visible(sky, alive, visible, model, matrices, seen, also)
        logical, contiguous, intent(in) :: sky(:), alive(:), visible(:)
        integer, contiguous, intent(in) :: model(:)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer, contiguous, intent(inout) :: seen(:), also(:)

        integer :: i

        do concurrent (i = 1:size(sky), sky(i))
            seen(i) = 0
            if (alive(i) .and. visible(i) .and. model(i) > 0) seen(i) = model(i)
            also(i) = 0
            matrices(4, 3, i) = 0.0_c_float
        end do
    end subroutine sky_visible

    ! Verschiebung * Gieren(y) * Neigen(x) * Rollen(z) * Skalierung, ausmultipliziert; wie compose in math3d.
    pure subroutine matrices_kernel(px, py, pz, rx, ry, rz, scale, tx, ty, tz, qx, qy, qz, qrx, qry, qrz, fresh, &
                                    blend, matrices)
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), rx(:), ry(:), rz(:), scale(:), tx(:), ty(:), tz(:)
        real(c_float), contiguous, intent(in) :: qx(:), qy(:), qz(:), qrx(:), qry(:), qrz(:)
        logical, contiguous, intent(in) :: fresh(:)
        real(c_float), intent(in) :: blend
        real(c_float), contiguous, intent(out) :: matrices(:, :, :)

        real(c_float), parameter :: TURN = 8.0_c_float * atan(1.0_c_float)
        real(c_float) :: cx, sx, cy, sy, cz, sz, x, y, z, ax, ay, az, weight
        integer :: i

        do concurrent (i = 1:size(px)) local(cx, sx, cy, sy, cz, sz, x, y, z, ax, ay, az, weight)
            weight = blend
            if (fresh(i) .or. (px(i) - qx(i))**2 + (py(i) - qy(i))**2 + (pz(i) - qz(i))**2 > JUMP_SQUARED) weight = 1.0_c_float
            ! In dieser Form ergibt weight 1 genau den jetzigen Stand, ohne Rundung.
            x = px(i) * weight + qx(i) * (1.0_c_float - weight)
            y = py(i) * weight + qy(i) * (1.0_c_float - weight)
            z = pz(i) * weight + qz(i) * (1.0_c_float - weight)
            ! Winkel auf dem kürzeren Weg: Der frühere wird um ganze Umdrehungen an den jetzigen herangerückt.
            ax = rx(i) * weight + (qrx(i) + TURN * anint((rx(i) - qrx(i)) / TURN)) * (1.0_c_float - weight)
            ay = ry(i) * weight + (qry(i) + TURN * anint((ry(i) - qry(i)) / TURN)) * (1.0_c_float - weight)
            az = rz(i) * weight + (qrz(i) + TURN * anint((rz(i) - qrz(i)) / TURN)) * (1.0_c_float - weight)
            cx = cos(ax); sx = sin(ax)
            cy = cos(ay); sy = sin(ay)
            cz = cos(az); sz = sin(az)
            matrices(:, 1, i) = scale(i) * tx(i) * [cy * cz + sy * sx * sz, cx * sz, -sy * cz + cy * sx * sz, 0.0_c_float]
            matrices(:, 2, i) = scale(i) * ty(i) * [-cy * sz + sy * sx * cz, cx * cz, sy * sz + cy * sx * cz, 0.0_c_float]
            matrices(:, 3, i) = scale(i) * tz(i) * [sy * cx, -sx, cy * cx, 0.0_c_float]
            matrices(:, 4, i) = [x, y, z, 1.0_c_float]
        end do
    end subroutine matrices_kernel

    ! Eine Zahl, die sich ändert, sobald eine Entity ihr Aussehen ändert: Lage, Drehung, Größe, Streckung, Sichtbarkeit,
    ! Modell. Gewichtet nach dem Platz, damit Vertauschen auffällt. Zeichnen nur bei Änderung vergleicht sie von
    ! Durchgang zu Durchgang; zwei verschiedene Stände können theoretisch dieselbe Zahl ergeben, dann zeigt das nächste
    ! Ereignis oder Beruhigungsbild den richtigen.
    function look_sum(self) result(total)
        class(entity_store), intent(in) :: self
        real(real64) :: total

        integer :: i, n
        real(real64) :: item

        total = 0.0_real64
        if (.not. allocated(self%alive)) return
        n = min(self%used + 2, size(self%alive))
        do i = 1, n
            if (.not. self%alive(i)) cycle
            item = real(self%position_x(i), real64) + 3.0_real64 * real(self%position_y(i), real64) &
                   + 5.0_real64 * real(self%position_z(i), real64) + 7.0_real64 * real(self%rotation_x(i), real64) &
                   + 11.0_real64 * real(self%rotation_y(i), real64) + 13.0_real64 * real(self%rotation_z(i), real64) &
                   + 17.0_real64 * real(self%scale(i), real64) + 19.0_real64 * real(self%stretch_x(i), real64) &
                   + 23.0_real64 * real(self%stretch_y(i), real64) + 29.0_real64 * real(self%stretch_z(i), real64) &
                   + 31.0_real64 * real(self%model(i), real64)
            if (self%visible(i)) item = item + 37.0_real64
            total = total + item * real(i, real64)
        end do
    end function look_sum

end module entities
