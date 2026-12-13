! Grenzen des Bildes, die nicht still bleiben sollen: Bringt engine_collect_scene etwas nicht mehr unter (kein Platz für
! einen weiteren Zeichenauftrag, für die Matrizen einer Pose, für Exemplare des Bewuchses), fehlt es im Bild. Jede
! solche Stelle zählt hier mit (miss), und das Terminal nennt es: beim ersten Mal, wieder, wenn anderthalbmal so viel
! fehlt wie zuletzt gemeldet, und sonst erst nach REMIND_FRAMES Bildern; nie eine Zeile je Bild. Skripte lesen die
! Zahlen des letzten Bildes über frame-count (:batches-missed und Verwandte, api_debug), und am Ende eines Laufs mit
! --frames steht eine Zeile je Art, die es getroffen hat (limits_report).
!
! Gezählt wird nur, was im Bild fehlt. Eine gewollte Auswahl ist keine Grenze in diesem Sinn und bleibt still: die
! nächsten Strahler mit Schatten, das Ausdünnen des Bewuchses in
! die Ferne, das Zusammenfassen ferner durchsichtiger Exemplare (BLEND_RUNS).
!
! Die Vorräte an Zeichenaufträgen wachsen bei Bedarf (grow_batches): Sie beginnen so groß, wie sie immer waren
! (BATCH_START, für die Schattenkarte SHADOW_VIEWS mal so viele), und verdoppeln sich bis zur Obergrenze batch_limit
! (BATCH_CEILING). Fest und groß genug für jede Welt wären es hunderte Megabyte, die auch ein kleines Spiel beim Start
! anlegte; so zahlt nur, wer viele Aufträge hat, und nur beim Wachsen (höchstens ein paar Mal im ganzen Lauf, nie je
! Bild). Kein Skript hält Zeiger auf diese Felder, und der Renderer bekommt sie je Bild neu genannt.
module engine_limits
    use :: engine_world, only: cut_frames, LIMIT_BATCHES, LIMIT_DECALS, LIMIT_INSTANCES, LIMIT_KINDS, LIMIT_POSES, &
        LIMIT_SCATTER, LIMIT_SHADOW_BATCHES, limit_frame, limit_frames, limit_missed, limit_room, limit_told, &
        limit_told_at, limit_tellings, limit_worst
    use :: engine_world, only: ENTITY_CAPACITY, POSE_CAPACITY, POSE_INSTANCE_CAPACITY, SCATTER_VISIBLE
    use :: renderer, only: draw_batch
    use :: runtime_limits, only: runtime_limits_close, runtime_limits_report
    implicit none
    private

    public :: limits_begin, miss, limits_close, limits_report, grow_batches

    ! Nach so vielen Bildern seit der letzten Meldung erinnert eine weitere Zeile daran, dass noch etwas fehlt
    ! (eine Minute bei 60 Bildern je Sekunde).
    integer, parameter :: REMIND_FRAMES = 3600
    integer, parameter, public :: VIEW_SCATTER = SCATTER_VISIBLE
    integer, parameter, public :: VIEW_TRANSFORMS = ENTITY_CAPACITY + POSE_CAPACITY + SCATTER_VISIBLE
    ! Zwei LOD-Einträge je Entity, Knotenlisten, Bewuchs und eine zweite Liste für Transparenz.
    integer, parameter, public :: VIEW_INSTANCES = 2 * (2 * ENTITY_CAPACITY + POSE_INSTANCE_CAPACITY + SCATTER_VISIBLE)
    type, public :: view_limits
        integer :: missed(LIMIT_KINDS) = 0, room(LIMIT_KINDS) = 0, worst(LIMIT_KINDS) = 0
        integer :: frames(LIMIT_KINDS) = 0, told(LIMIT_KINDS) = 0, told_at(LIMIT_KINDS) = 0
        integer :: frame = 0, cut = 0
    contains
        procedure :: begin => view_limits_begin
        procedure :: miss => view_limits_miss
        procedure :: close => view_limits_close
    end type view_limits

contains

    subroutine view_limits_begin(self)
        class(view_limits), intent(inout) :: self
        self%missed = 0
    end subroutine view_limits_begin

    subroutine view_limits_miss(self, kind, count, room)
        class(view_limits), intent(inout) :: self
        integer, intent(in) :: kind, count, room
        self%missed(kind) = self%missed(kind) + count
        self%room(kind) = room
    end subroutine view_limits_miss

    subroutine view_limits_close(self)
        class(view_limits), intent(inout) :: self
        integer :: kind
        logical :: due

        self%frame = self%frame + 1
        if (all(self%missed == 0)) return
        self%cut = self%cut + 1
        do kind = 1, LIMIT_KINDS
            if (self%missed(kind) == 0) cycle
            self%frames(kind) = self%frames(kind) + 1
            self%worst(kind) = max(self%worst(kind), self%missed(kind))
            due = self%frames(kind) == 1
            if (.not. due) due = self%missed(kind) > self%told(kind) + self%told(kind) / 2 + 1
            if (.not. due) due = self%frame - self%told_at(kind) >= REMIND_FRAMES
            if (.not. due) cycle
            self%told(kind) = self%missed(kind)
            self%told_at(kind) = self%frame
            print '(a, i0, a, i0, a)', "Grenze erreicht: Nebenansicht: " // subject(kind) // ": Vorrat ", &
                self%room(kind), " voll, ", self%missed(kind), " " // consequence(kind)
        end do
    end subroutine view_limits_close

    ! Zu Beginn eines Bildes: Noch fehlt nichts.
    subroutine limits_begin()
        limit_missed = 0
    end subroutine limits_begin

    ! Im laufenden Bild fehlen count weitere Dinge der Art kind, weil ihr Vorrat von room Plätzen voll ist.
    subroutine miss(kind, count, room)
        integer, intent(in) :: kind, count, room

        limit_missed(kind) = limit_missed(kind) + count
        limit_room(kind) = room
    end subroutine miss

    ! Am Ende eines Bildes: zählt mit und meldet gedrosselt, was gefehlt hat.
    subroutine limits_close()
        integer :: kind
        logical :: due

        call runtime_limits_close()
        limit_frame = limit_frame + 1
        if (all(limit_missed == 0)) return
        cut_frames = cut_frames + 1
        do kind = 1, LIMIT_KINDS
            if (limit_missed(kind) == 0) cycle
            limit_frames(kind) = limit_frames(kind) + 1
            limit_worst(kind) = max(limit_worst(kind), limit_missed(kind))
            due = limit_frames(kind) == 1
            if (.not. due) due = limit_missed(kind) > limit_told(kind) + limit_told(kind) / 2 + 1
            if (.not. due) due = limit_frame - limit_told_at(kind) >= REMIND_FRAMES
            if (.not. due) cycle
            limit_told(kind) = limit_missed(kind)
            limit_told_at(kind) = limit_frame
            limit_tellings(kind) = limit_tellings(kind) + 1
            print '(a, i0, a, i0, a)', "Grenze erreicht: " // subject(kind) // ": Vorrat ", limit_room(kind), " voll, ", &
                limit_missed(kind), " " // consequence(kind)
        end do
    end subroutine limits_close

    ! Am Ende eines Laufs: je Art, die es getroffen hat, eine Zeile. Ohne Fehlendes steht nichts da.
    subroutine limits_report()
        integer :: kind

        call runtime_limits_report()

        do kind = 1, LIMIT_KINDS
            if (limit_frames(kind) == 0) cycle
            print '(a, i0, a, i0, a, i0, a, i0, a)', "Grenzen: " // subject(kind) // " fehlten in ", limit_frames(kind), &
                " Bildern, höchstens ", limit_worst(kind), " je Bild (Vorrat ", limit_room(kind), "); gemeldet ", &
                limit_tellings(kind), " mal"
        end do
    end subroutine limits_report

    ! Wovon der Vorrat voll ist.
    pure function subject(kind) result(text)
        integer, intent(in) :: kind
        character(len=:), allocatable :: text

        select case (kind)
        case (LIMIT_BATCHES)
            text = "Zeichenaufträge"
        case (LIMIT_SHADOW_BATCHES)
            text = "Schattenaufträge"
        case (LIMIT_INSTANCES)
            text = "Einträge der Liste der Exemplare"
        case (LIMIT_POSES)
            text = "Matrizen für bewegte Modelle"
        case (LIMIT_SCATTER)
            text = "Matrizen für Bewuchs"
        case (LIMIT_DECALS)
            text = "Decals je Bild"
        case default
            text = "?"
        end select
    end function subject

    ! Was deshalb fehlt, als Fortsetzung des Satzes hinter der Zahl.
    pure function consequence(kind) result(text)
        integer, intent(in) :: kind
        character(len=:), allocatable :: text

        select case (kind)
        case (LIMIT_BATCHES)
            text = "weitere gebraucht: So viele Materialteile fehlen im Bild."
        case (LIMIT_SHADOW_BATCHES)
            text = "weitere gebraucht: So viele Teile werfen keinen Schatten."
        case (LIMIT_INSTANCES)
            text = "Exemplare bewegter Modelle oder des Bewuchses fehlen im Bild."
        case (LIMIT_POSES)
            text = "bewegte Modelle fehlen im Bild."
        case (LIMIT_SCATTER)
            text = "Exemplare des Bewuchses fehlen im Bild."
        case (LIMIT_DECALS)
            text = "weitere im Blick fehlen im Bild."
        case default
            text = "fehlen."
        end select
    end function consequence

    ! Verdoppelt den Vorrat pool an Zeichenaufträgen, höchstens bis ceiling; die ersten used bleiben. Ist er schon
    ! so groß, bleibt er, wie er ist. Wer den Vorrat benutzt, fragt danach size(pool).
    subroutine grow_batches(pool, used, ceiling)
        type(draw_batch), allocatable, target, intent(inout) :: pool(:)
        integer, intent(in) :: used, ceiling

        type(draw_batch), allocatable, target :: larger(:)

        if (size(pool) >= ceiling) return
        allocate (larger(min(2 * size(pool), ceiling)))
        larger(:used) = pool(:used)
        call move_alloc(larger, pool)
    end subroutine grow_batches

end module engine_limits
