! Skript-API für die Wegfindung: das Gitter aus der unbeweglichen Kollision ableiten und Wege darauf suchen
! (src/scene/nav_grid.f90).
module api_nav
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_ptr, c_f_pointer
    use :: bodies, only: ray_hit, SHAPE_CAPSULE, BODY_NONE, NO_SLOPE
    use :: engine_world, only: nav_doors, nav_job, nav_points, nav_scan, nav_version, navigation, physics, &
                               scene_entities
    use :: parallel, only: chunk_count, chunk_range
    use :: static_columns, only: column_bins
    use :: nav_grid, only: MAX_LAYERS, TO_EAST, TO_SOUTH, nav_field
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_NAV
    use :: runtime_limits, only: limit_miss
    use :: api_nav_decks, only: deck_path, path_held
    implicit none
    private

    public :: api_nav_update_begin, api_nav_update_end
    public :: api_nav_character_kind, nav_characters_clear
    public :: api_nav_build, api_nav_height, api_nav_keep, api_nav_path, api_nav_points
    public :: api_nav_path_doors, api_nav_path_door, api_nav_visible, api_nav_cover, api_nav_door, api_nav_door_set_open
    public :: api_nav_door_set_locked, api_nav_door_locked
    public :: api_nav_door_open, api_nav_ladder, api_nav_ladder_remove, api_nav_follow, api_nav_version
    public :: api_nav_start, api_nav_advance, api_nav_progress, api_nav_cells, api_nav_closest_point

    ! Größer wird das Gitter nicht, gleich was verlangt wird.
    integer, parameter :: MAX_CELLS = 512
    ! Vorläufig: mindestens 1024 Zellen je Stück, bei kleinen follow-Aufträgen ein Thread.
    integer, parameter :: NAV_CHUNK_CELLS = 1024
    ! Höchstens so viele Zellen je Aufruf im Trennen (10 Zeilen bei 512): Seine Strahlen sind die teuerste Stufe. Ziel
    ! ist eine Portion von rund 3 ms (Release, vier Threads); 8 Zeilen hätten ein 512²-Netz erst nach 140 Schritten
    ! fertig.
    integer, parameter :: NAV_CUT_CELLS = 5120
    ! Aufbau und Abschluss je Aufruf höchstens so viele Zellen wie die Vorgabe: Ein größeres Budget eines Spiels macht
    ! keine Portion länger (nav-fix); die Vorgabe selbst bleibt unverändert.
    integer, parameter :: NAV_BUILD_CELLS = 24576, NAV_FINISH_CELLS = 24576
    ! Ein advance-nav baut ein Gitter nur dann am Stück, wenn es höchstens so viele Zellen je Seite hat und das Budget
    ! eine sichere Obergrenze aller Arbeit deckt (scene_navigation stellt kleine Netze so im Aufstellen fertig); ein
    ! größeres nie, gleich wie groß das Budget eines Spiels ist.
    integer, parameter :: NAV_WHOLE_MAX_CELLS = 128
    ! Vorgabe für api_nav_advance: so viele Zellen je Aufruf (auf ganze Zeilen abgerundet, mindestens eine). An einer
    ! Portion hängt das Einrichten und Zusammenführen, nicht die Zeilenzahl; Aufbau- und Abschlusszeilen kosten je
    ! Zeile einen Bruchteil einer Abtastzeile. Mit 4096 stünde ein 512²-Netz im Editor erst nach über 300 Schritten.
    integer, parameter :: NAV_STEP_CELLS = 24576
    ! Höchstens so viele Zellen Abtasten je Aufruf (16 Zeilen bei 512, wie das Spiel sie gibt): Diese Stufe ist die
    ! teure und endet den Aufruf danach; ein größeres Budget kommt dem billigen Aufbau und Abschluss zugute, deren
    ! Zeilen je Zeile nur einen Bruchteil kosten. Gemessen bei einem Kern rund 0,35 ms je Zeile.
    integer, parameter :: NAV_SCAN_CELLS = 8192

    ! Kennungen statt Plätze: Ein später am selben Platz angelegtes Ding erbt keine Art.
    integer, allocatable :: character_handle(:), character_kind(:)
    logical, save :: radius_warned(2) = .false.
    real(c_float) :: built_radius = 0.0_c_float
    ! Das Unbewegliche nach den Zellen des laufenden Auftrags sortiert; neu, wenn ein Auftrag beginnt oder sich im
    ! Bereich etwas geändert hat (sonst bliebe es von Schritt zu Schritt gleich).
    type(column_bins) :: held_bins
    logical :: bins_ready = .false.
    ! Das Gitter in Stücken: begin_build_field richtet es ein (einmal je Auftrag), step_build_field rückt höchstens
    ! rows Zeilen vor (erst count/height und begehbar, dann die Verbindungen). field_built: Es steht (danach folgen
    ! die Trennungen); build_rises: scan_rises ist gesetzt (steile Treppen).
    logical :: field_built = .false., build_rises = .false.
    ! Die Übernahme wartet einen Aufruf (eigene Portion): Der Aufruf, der den Abschluss beendet, soll nicht noch die
    ! Felder des alten Gitters freigeben. adopt_state ist der Rückgabewert des Auftrags (2 settle, 3 carry).
    logical :: adopt_pending = .false.
    integer :: adopt_state = 0
    ! Die Felder des zuletzt übernommenen Gitters: Der nächste Aufbau nimmt sie, wenn die Form passt (Speicheranlage
    ! in einer Portion kostete gemessen 3 ms).
    type(nav_field) :: spared
    ! Je abgetastetem Boden (wie nav_job%heights, davor die Achse x oder z) der Höhenunterschied zum Nachbarn
    ! entlang dieser Achse, den er zulässt, wenn er auf einem Körper mit eigener begehbarer Neigung liegt
    ! (body_set_walkable_slope); 0 sonst (dann gilt climb). Lebt mit nav_job%heights (angelegt in start_scan, Zeilen
    ! genullt in take_changes, frei mit ihnen); build bekommt es nur, wenn ein Wert gesetzt ist, sonst rechnet es wie
    ! zuvor.
    real(c_float), allocatable :: scan_rises(:, :, :, :)
    ! Ergebnis von api_nav_closest_point: gefunden (1 oder 0), x, Höhe des Bodens, z.
    real(c_float), target :: closest(4) = 0.0_c_float

    ! Läuft ein Auftrag (auch wenn nur noch sein Abschluss offen ist)? closing: der Abschluss (settle oder carry) wird
    ! gerade in Stücken gerechnet. Beides gehört zum Auftrag, obwohl nav_job%stage dann schon 0 ist.
    logical :: job_open = .false., closing = .false.
    ! Im Abschluss eines Mitwanderns: Die Türen des alten Gitters werden noch in Stücken angelegt (carry_doors), erst
    ! danach beginnt finish_begin. keep_left: so viele Zeilen zählt der Fortschritt dem Erreichbaren von keep noch zu
    ! (geplant ist eine Gitterbreite; gearbeitet wird nach besuchten Böden).
    logical :: doors_left = .false.
    integer :: keep_left = 0
    ! Fortschritt über Neuplanungen: Plant eine Änderung Arbeit nach, läuft nav-progress vom erreichten Anteil
    ! (progress_floor) bis 1 über die Zeilen ab progress_from (done beim Neuplanen). So fällt er nie und wächst je Zeile
    ! gleichmäßig; ein hochgerechnetes done liefe nach wenigen Änderungen kurz vor der Übernahme über.
    real(c_float) :: progress_floor = 0.0_c_float
    integer :: progress_from = 0
    ! Einstellungen des geltenden Gitters (beim Übernehmen gesichert): Ein abgebrochener Auftrag stellt sie wieder her,
    ! damit follow-nav und watch nicht der Mitte und den Einstellungen des verworfenen folgen.
    real(c_float) :: held_settings(6) = 0.0_c_float, held_centre(2) = 0.0_c_float, held_corner(2) = 0.0_c_float
    real(c_float) :: held_size = 1.0_c_float
    integer :: held_cells = 0
    ! Höchstens so viele Abstandsrunden (gegen Überlauf bei absurden Radien; 1e6 Zellen sind über 50 km).
    integer, parameter :: MAX_MARGIN = 1000000
    ! Hat das Abtasten dieses Auftrags eine eigene Neigung gefunden (scan_rises > 0)? Dann rechnet der Aufbau mit
    ! rises; gesetzt beim Abtasten, statt das ganze Feld vor dem Aufbau zu durchsuchen.
    logical :: rises_found = .false.

contains

    ! Nur Registrierung zwischen diesen Aufrufen; Wege und Böden erst nach dem Abschluss abfragen.
    subroutine api_nav_update_begin()
        call navigation%begin_update()
    end subroutine api_nav_update_begin

    function api_nav_update_end() result(walkable)
        integer(c_int) :: walkable

        call navigation%end_update()
        walkable = 0
        if (navigation%nx > 0) walkable = int(count(navigation%walkable), c_int)
    end function api_nav_update_end

    ! Die Steuerungen melden ihre Kapsel an: 1 NPC, 2 Figure. Kein Einfluss auf Wege oder Körper.
    subroutine api_nav_character_kind(entity_handle, kind)
        integer(c_int), intent(in) :: entity_handle, kind
        integer, allocatable :: more_handle(:), more_kind(:)
        integer :: entity, capacity, previous

        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0 .or. kind < 1 .or. kind > 2) return
        capacity = scene_entities%slot_count()
        previous = 0
        if (allocated(character_handle)) previous = size(character_handle)
        if (capacity > previous) then
            allocate (more_handle(capacity), more_kind(capacity))
            more_handle = -1
            more_kind = 0
            if (previous > 0) then
                more_handle(:previous) = character_handle
                more_kind(:previous) = character_kind
            end if
            call move_alloc(more_handle, character_handle)
            call move_alloc(more_kind, character_kind)
        end if
        character_handle(entity + 1) = int(entity_handle)
        character_kind(entity + 1) = int(kind)
        call check_radius(entity + 1)
    end subroutine api_nav_character_kind

    ! Weltzustand zurücksetzen, die einmaligen Meldungen gelten dagegen für den ganzen Lauf (auch über F5).
    subroutine nav_characters_clear()
        if (allocated(character_handle)) character_handle = -1
        spared = nav_field()
        built_radius = 0.0_c_float
        bins_ready = .false.
        field_built = .false.
        job_open = .false.
        closing = .false.
        adopt_pending = .false.
        adopt_state = 0
        doors_left = .false.
        keep_left = 0
        progress_floor = 0.0_c_float
        progress_from = 0
        rises_found = .false.
        held_bins = column_bins()
        held_settings = 0.0_c_float
        held_cells = 0
        if (allocated(scan_rises)) deallocate (scan_rises)
    end subroutine nav_characters_clear

    subroutine check_radius(slot)
        integer, intent(in) :: slot
        character(len=6), parameter :: NAMES(2) = [character(len=6) :: 'NPC', 'Figure']
        integer :: kind
        real(c_float) :: radius
        real(c_float), pointer :: sizes(:)

        if (navigation%nx == 0) return
        if (scene_entities%resolve(character_handle(slot)) /= slot - 1) return
        if (physics%kind(slot) == BODY_NONE) return
        if (physics%shape(slot) /= SHAPE_CAPSULE) return
        kind = character_kind(slot)
        if (radius_warned(kind)) return
        call c_f_pointer(scene_entities%array_address(6), sizes, [scene_entities%slot_count()])
        radius = physics%half(1, slot) * sizes(slot)
        if (radius <= built_radius) return
        radius_warned(kind) = .true.
        print '(3a,f0.3,a,f0.3,a)', 'Wegfindung: ', trim(NAMES(kind)), &
            ' hat eine breitere Kapsel (Radius ', radius, ' > Gitterradius ', built_radius, &
            '). Radius verkleinern oder das Gitter mit größerem Radius bauen.'
    end subroutine check_radius

    ! Tastet die unbewegliche Kollision um (x, z) ab: ein Quadrat mit der halben Kantenlänge half in Zellen der
    ! Größe cell. Von der Höhe top fällt je Zelle ein Strahl und läuft durch alles hindurch weiter nach unten; jede
    ! halbwegs ebene Fläche, über der headroom frei ist, ist ein Boden (so entstehen Stockwerke und der Platz unter
    ! Dächern). Zwischen benachbarten Böden prüfen zwei waagerechte Strahlen in Knie- und Kopfhöhe, ob etwas
    ! dazwischensteht (dünne Wände, Geländer, Türrahmen). climb ist der Höhenunterschied, den eine Figur zwischen
    ! Nachbarzellen noch geht, radius ihr Abstand von Kanten und Wänden. Liefert, wie viele Böden begehbar sind.
    ! Derselbe Auftrag wie api_nav_start mit api_nav_advance, nur in einem Aufruf. Ohne Bereich (half oder cell nicht
    ! über 0) liefert es 0, bricht einen laufenden Auftrag ab (samt watch) und lässt das geltende Gitter, wie es ist.
    function api_nav_build(x, z, half, cell, top, climb, radius, headroom) result(walkable)
        real(c_float), intent(in) :: x, z, half, cell, top, climb, radius, headroom
        integer(c_int) :: walkable

        integer :: state
        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_NAV)
        walkable = 0
        if (.not. (half > 0.0_c_float .and. cell > 0.0_c_float)) then
            ! Ohne laufenden Auftrag gehören die Höhen dem geltenden Gitter (watch); dann bleibt alles, wie es ist.
            if (job_open) call abort_job()
            return
        end if
        call begin_job(x, z, half, cell, top, climb, radius, headroom, .false.)
        ! Am Stück bis zur Übernahme, auch wenn ein Aufruf mit größtem Budget nicht reicht (sehr großer Abstand).
        state = 1
        do while (job_open)
            call advance_job(huge(1), state, .true.)
        end do
        walkable = 0
        if (navigation%nx > 0) walkable = int(count(navigation%walkable), c_int)
    end function api_nav_build

    ! Beginnt einen Auftrag wie api_nav_build, ohne schon abzutasten (api_nav_advance rückt ihn vor); das bisherige
    ! Gitter gilt weiter. watch: Änderungen der unbeweglichen Kollision im Bereich bauen das Gitter ab der ersten
    ! betroffenen Zeile neu, auch nach dem Austausch. Ohne Bereich (half oder cell nicht über 0) wird die Wegfindung
    ! leer. Liefert die Zellen je Seite (0 beim Leeren).
    function api_nav_start(x, z, half, cell, top, climb, radius, headroom, watch) result(cells)
        real(c_float), intent(in) :: x, z, half, cell, top, climb, radius, headroom
        logical(c_bool), intent(in) :: watch
        integer(c_int) :: cells

        cells = 0
        if (.not. (half > 0.0_c_float .and. cell > 0.0_c_float)) then
            call abort_job()
            navigation = nav_field()
            nav_job = nav_scan()
            spared = nav_field()
            built_radius = 0.0_c_float
            nav_version = nav_version + 1
            return
        end if
        call begin_job(x, z, half, cell, top, climb, radius, headroom, logical(watch))
        cells = int(nav_job%cells, c_int)
    end function api_nav_start

    ! Rückt den Auftrag um höchstens cells Zellen vor (0 oder weniger: NAV_STEP_CELLS). Liefert 0 (nichts zu tun),
    ! 1 (baut), 2 (eben übernommen nach settle) oder 3 (eben übernommen nach carry).
    function api_nav_advance(cells) result(state)
        integer(c_int), intent(in) :: cells
        integer(c_int) :: state

        integer :: done
        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_NAV)
        if (cells > 0) then
            call advance_job(int(cells), done, .false.)
        else
            call advance_job(NAV_STEP_CELLS, done, .false.)
        end if
        state = int(done, c_int)
    end function api_nav_advance

    ! Wie weit der Auftrag ist (0 bis 1, Zeilen aller Stufen); ohne Auftrag 1 mit Gitter, sonst 0. Innerhalb eines
    ! Auftrags fällt der Wert nie (auch nicht, wenn eine Änderung Arbeit nachschiebt) und erreicht 1 erst mit der
    ! Übernahme.
    function api_nav_progress() result(share)
        real(c_float) :: share

        if (job_open) then
            share = job_share()
        else
            share = merge(1.0_c_float, 0.0_c_float, navigation%nx > 0)
        end if
    end function api_nav_progress

    ! Anteil des laufenden Auftrags (siehe progress_floor), immer unter 1.
    function job_share() result(share)
        real(c_float) :: share

        share = progress_floor + (1.0_c_float - progress_floor) * real(nav_job%done - progress_from, c_float) / &
            real(max(1, nav_job%planned - progress_from), c_float)
        share = min(max(share, progress_floor), nearest(1.0_c_float, -1.0_c_float))
    end function job_share

    ! Zellen je Seite des geltenden Gitters (0: keins).
    function api_nav_cells() result(cells)
        integer(c_int) :: cells

        cells = int(navigation%nx, c_int)
    end function api_nav_cells

    ! Lässt das Gitter mit dem Punkt (x, z) wandern. Ist er weiter als ein Viertel der Kantenlänge von der Mitte
    ! des Gitters abgerückt und läuft kein Auftrag, beginnt um ihn ein neues (Einstellungen des letzten Baus, die Mitte
    ! auf dem Raster der Zellen), das api_nav_advance abtastet und am Ende mit carry übernimmt (Türen, Leitern und keep
    ! des alten). Liefert 1, solange ein Auftrag läuft, sonst 0.
    function api_nav_follow(x, z) result(state)
        real(c_float), intent(in) :: x, z
        integer(c_int) :: state

        real(c_float) :: shift(2)

        state = 0
        if (nav_job%settings(1) <= 0.0_c_float .or. navigation%nx == 0) return
        state = 1
        if (job_open) return
        if (maxval(abs([x, z] - nav_job%centre)) < 0.5_c_float * nav_job%settings(1)) then
            state = 0
            return
        end if
        ! Auf dem Raster der Zellen bleiben: Dieselbe Stelle liegt im neuen Gitter in einer Zelle gleicher Lage.
        shift = nav_job%size * real(nint(([x, z] - nav_job%centre) / nav_job%size), c_float)
        nav_job%carry_old = .true.
        call start_scan(nav_job%centre + shift)
    end function api_nav_follow

    ! Einstellungen setzen und das Abtasten um (x, z) beginnen; Änderungen von vorher zählen nicht.
    subroutine begin_job(x, z, half, cell, top, climb, radius, headroom, watch)
        real(c_float), intent(in) :: x, z, half, cell, top, climb, radius, headroom
        logical, intent(in) :: watch

        nav_job%settings = [half, cell, top, climb, radius, headroom]
        nav_job%carry_old = .false.
        call start_scan([x, z])
        nav_job%watch = watch
        nav_job%changed = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
    end subroutine begin_job

    ! Bricht den laufenden Auftrag ganz ab, in jeder Stufe: Das geltende Gitter bleibt, wie es ist, und kein halber
    ! Aufbau oder Abschluss bleibt offen. Die Höhen des Auftrags gehen mit (sie gehören nicht zum geltenden Gitter);
    ! deshalb endet auch watch.
    subroutine abort_job()
        nav_job%stage = 0
        nav_job%row = 1
        nav_job%last = 0
        nav_job%done = 0
        nav_job%planned = 0
        nav_job%watch = .false.
        nav_job%carry_old = .false.
        nav_job%changed = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
        nav_job%field = nav_field()
        nav_job%settings = held_settings
        nav_job%centre = held_centre
        nav_job%corner = held_corner
        nav_job%size = held_size
        nav_job%cells = held_cells
        held_bins = column_bins()
        progress_floor = 0.0_c_float
        progress_from = 0
        rises_found = .false.
        if (allocated(nav_job%heights)) deallocate (nav_job%heights)
        if (allocated(nav_job%counts)) deallocate (nav_job%counts)
        if (allocated(scan_rises)) deallocate (scan_rises)
        job_open = .false.
        closing = .false.
        adopt_pending = .false.
        adopt_state = 0
        field_built = .false.
        bins_ready = .false.
        doors_left = .false.
        keep_left = 0
    end subroutine abort_job

    ! Zeilen des Abschlusses: begehbar zurücksetzen, je Abstandsrunde eine Gitterbreite, mit keep eine Breite für das
    ! Erreichbare und eine für das Übertragen. Vor dem Abschluss geschätzt (Abstand und keep des Auftrags oder, beim
    ! Mitwandern, des geltenden Gitters), danach aus dem Gitter des Auftrags.
    function finish_rows() result(rows)
        integer :: rows

        integer :: margin
        logical :: keeps

        if (closing) then
            margin = nav_job%field%margin
            keeps = nav_job%field%keeps
        else if (nav_job%carry_old) then
            margin = navigation%margin
            keeps = navigation%keeps
        else
            margin = settle_margin()
            keeps = .false.
        end if
        rows = (1 + margin) * nav_job%cells
        if (keeps) rows = rows + 2 * nav_job%cells
    end function finish_rows

    ! Abstand von settle in Zellen aus dem Radius des Auftrags, begrenzt (siehe MAX_MARGIN).
    function settle_margin() result(margin)
        integer :: margin

        margin = 0
        if (nav_job%settings(5) > 0.0_c_float) &
            margin = nint(min(nav_job%settings(5) / nav_job%size, real(MAX_MARGIN, c_float)))
    end function settle_margin

    ! Zeilen, die dem Auftrag bis zur Übernahme noch fehlen (Abtasten, beide Aufbaudurchgänge, Trennen, Abschluss).
    function rows_left() result(rows)
        integer :: rows

        integer :: c

        c = nav_job%cells
        rows = 0
        if (nav_job%stage == 1) then
            rows = (nav_job%last - nav_job%row + 1) + 3 * c
        else if (nav_job%stage == 2) then
            if (field_built) then
                rows = c - nav_job%row + 1
            else if (nav_job%field%build_phase == 1) then
                rows = (c - nav_job%field%build_row + 1) + 2 * c
            else if (nav_job%field%build_phase == 2) then
                rows = (c - nav_job%field%build_row + 1) + c
            else
                rows = 3 * c
            end if
        end if
        rows = rows + finish_rows()
    end function rows_left

    ! Sichere Obergrenze aller Zeilen bis zur Übernahme: wie rows_left, dazu für keep jedes Stockwerk (MAX_LAYERS
    ! Breiten statt einer) und beim Mitwandern die Türen des geltenden Gitters (jede höchstens das ganze Gitter, eine
    ! Breite je Zeile ihres Grundrisses).
    function whole_bound() result(rows)
        integer :: rows

        rows = rows_left() + MAX_LAYERS * nav_job%cells
        if (nav_job%carry_old) rows = rows + navigation%door_count * nav_job%cells
    end function whole_bound

    ! Plant die übrigen Zeilen neu (left), eine Zeile mehr als Arbeit (1 meldet erst die Übernahme). Wächst die Arbeit,
    ! bleibt der gemeldete Fortschritt beim bisherigen Anteil stehen (progress_floor), bis die Zeilen ihn einholen.
    subroutine replan(left)
        integer, intent(in) :: left

        if (nav_job%planned > 0) progress_floor = job_share()
        progress_from = nav_job%done
        nav_job%planned = nav_job%done + max(0, left) + 1
    end subroutine replan

    ! Erledigte Zeilen zählen, nie bis zur letzten geplanten (die zählt die Übernahme).
    subroutine count_rows(rows)
        integer, intent(in) :: rows

        nav_job%done = max(nav_job%done, min(nav_job%planned - 1, nav_job%done + max(0, rows)))
    end subroutine count_rows

    ! Erst die gemeldeten Änderungen (auch im Abschluss und vor der Übernahme), dann höchstens budget Zellen in ganzen
    ! Zeilen: Böden (je Aufruf höchstens NAV_SCAN_CELLS), nach der letzten Zeile das Gitter, dann Trennungen (höchstens
    ! NAV_CUT_CELLS), zuletzt settle oder carry in Stücken und die Übernahme. Gezählt wird Arbeit, nie Zeit: Jeder Lauf
    ! baut dasselbe in denselben Schritten. state wie api_nav_advance.
    subroutine advance_job(budget, state, sync)
        integer, intent(in) :: budget
        integer, intent(out) :: state
        logical, intent(in) :: sync

        integer :: rows, step, cut_cap, scan_cap, build_cap, finish_cap
        integer :: used_finish
        logical :: built, whole_job, finished, changed

        state = 0
        used_finish = 0
        ! Änderungen der Kollision gelten in jeder Stufe: Im Abschluss und vor der Übernahme nimmt der laufende Auftrag
        ! sie selbst auf (ab der ersten betroffenen Zeile), gleich ob watch, statt ein veraltetes Gitter freizugeben.
        call take_changes()
        if (.not. job_open) then
            ! take_changes kann ohne laufenden Auftrag einen beginnen (watch).
            if (nav_job%stage == 0) return
            job_open = .true.
        end if
        state = 1
        rows = max(1, budget / nav_job%cells)
        if (adopt_pending) then
            ! Was am geltenden Gitter seit dem Übernehmen geschah (Tür verschlossen, Leiter entfernt), gilt auch im
            ! neuen; ändert es begehbar, rechnet der Abschluss neu, statt den alten Stand freizugeben.
            changed = .false.
            if (nav_job%carry_old) call nav_job%field%carry_sync(navigation, changed)
            if (.not. changed) then
                adopt_pending = .false.
                state = adopt_state
                call adopt_scan()
                return
            end if
            adopt_pending = .false.
            call reopen_finish()
        end if
        ! Am Stück (ohne Grenzen je Stufe, Übernahme im selben Aufruf) baut build-nav; advance-nav nur ein kleines Gitter
        ! (NAV_WHOLE_MAX_CELLS) in seinem ersten Aufruf, wenn das Budget die sichere Obergrenze deckt. Sonst gelten die
        ! Grenzen je Stufe in jedem Aufruf, auch bei sehr großem Budget eines Spiels (kein ungewollter Einmalbau).
        whole_job = sync
        if (.not. sync .and. nav_job%done == 0 .and. .not. closing .and. nav_job%cells <= NAV_WHOLE_MAX_CELLS) &
            whole_job = rows >= whole_bound()
        cut_cap = max(1, NAV_CUT_CELLS / max(1, nav_job%cells))
        build_cap = max(1, NAV_BUILD_CELLS / max(1, nav_job%cells))
        finish_cap = max(1, NAV_FINISH_CELLS / max(1, nav_job%cells))
        scan_cap = max(1, NAV_SCAN_CELLS / max(1, nav_job%cells))
        if (.not. closing) then
            if (.not. bins_ready) then
                ! Einmal je Auftrag: Die Körperwelt nach Zellen sortieren (rund 1 ms beim Testhaus; große Böden
                ! decken dabei viele Zellen, deshalb bleibt die eigene Stufe im Auge).
                call held_bins%sort(nav_job%corner, nav_job%size, nav_job%cells)
                bins_ready = .true.
            else
                ! Seit dem letzten Schritt kann die Körperwelt neu zu ordnen sein (ein Spawn irgendwo): Das tut der
                ! gewöhnliche Strahl hier seriell, nicht ein Strahl in den Stücken der Threads.
                call held_bins%prepare()
            end if
            do while (rows > 0 .and. nav_job%stage /= 0)
                if (nav_job%stage == 1) then
                    step = min(rows, nav_job%last - nav_job%row + 1)
                    ! Eine Portion Abtasten je Aufruf, wie beim Trennen: Diese Stufe ist die teure und bekommt die
                    ! kleine Grenze; ein größeres Budget kommt dem billigen Aufbau in den folgenden Aufrufen zugute.
                    if (.not. whole_job) step = min(step, scan_cap)
                    call scan_rows(held_bins, step)
                    rows = rows - step
                    if (.not. whole_job .and. step >= scan_cap) rows = 0
                else if (.not. field_built) then
                    ! Das Gitter aufbauen, bevor getrennt wird; es ist eine eigene Stufe in Portionen.
                    if (nav_job%field%build_phase == 0) then
                        call begin_build_field()
                    end if
                    if (whole_job) then
                        call step_build_field(rows, step, built)
                    else
                        call step_build_field(min(rows, build_cap), step, built)
                    end if
                    if (built) field_built = .true.
                    rows = rows - step
                    if (.not. whole_job .and. step >= build_cap) rows = 0
                else
                    step = min(rows, nav_job%cells - nav_job%row + 1)
                    if (.not. whole_job) step = min(step, cut_cap)
                    call cut_rows(held_bins, step)
                    rows = rows - step
                    ! Eine Portion Trennen je Aufruf: Danach ist Schluss (der Abschluss beginnt im nächsten Aufruf).
                    if (.not. whole_job) rows = 0
                end if
                call count_rows(step)
            end do
            if (nav_job%stage /= 0 .or. rows <= 0) then
                return
            end if
            ! Die letzte Stufe (settle oder carry) jetzt beginnen; sie läuft in Stücken über die nächsten Aufrufe.
            call begin_finish()
        end if
        ! Der Abschluss rechnet im Zellenbudget der übrigen Stufen, gekappt bei NAV_FINISH_CELLS (24576): Bei der
        ! Vorgabe wirkt die Kappe nicht, sie begrenzt nur große Spielbudgets. Eine kleinere Kappe (4096) löste ein
        ! großes Netz in zu viele Schritte auf (400²: 155 statt 115 bis zur Übernahme).
        if (.not. whole_job) rows = min(rows, finish_cap)
        call finish_rows_step(rows, used_finish, finished)
        if (.not. finished) then
            return
        end if
        if (nav_job%carry_old) then
            state = 3
        else
            state = 2
        end if
        if (.not. whole_job) then
            ! Die Übernahme bekommt einen eigenen Aufruf; sie gibt die Felder des alten Gitters frei.
            adopt_pending = .true.
            adopt_state = state
            state = 1
            return
        end if
        call adopt_scan()
    end subroutine advance_job

    ! Rückt den Abschluss um höchstens rows Zeilen vor: beim Mitwandern erst die Türen des alten Gitters (ihre
    ! Grundrisse in Zellen), dann finish_step. Leitern und Türen zurück (Stufen 3 und 5) kosten nichts. used nennt die
    ! Zeilen des Abschlusses, finished sein Ende.
    subroutine finish_rows_step(rows, used, finished)
        integer, intent(inout) :: rows
        integer, intent(out) :: used
        logical, intent(out) :: finished

        integer :: phase, spent, cells_used, credit
        logical :: done

        used = 0
        finished = .false.
        if (doors_left) then
            call nav_job%field%carry_doors(navigation, rows * nav_job%cells, done, cells_used)
            rows = rows - (cells_used + nav_job%cells - 1) / nav_job%cells
            if (.not. done) return
            doors_left = .false.
            call nav_job%field%finish_begin()
            if (rows <= 0) return
        end if
        do
            phase = nav_job%field%finish_phase
            call nav_job%field%finish_step(rows, done, spent)
            rows = rows - spent
            used = used + spent
            if (phase == 4) then
                ! Das Erreichbare zählt im Fortschritt höchstens die geplante Breite, den Rest an seinem Ende.
                credit = min(spent, keep_left)
                if (nav_job%field%finish_phase /= 4) credit = keep_left
                keep_left = keep_left - credit
                call count_rows(credit)
            else
                call count_rows(spent)
            end if
            if (done) exit
            if (rows <= 0) then
                if (nav_job%field%finish_phase == 3 .or. nav_job%field%finish_phase == 5) cycle
                return
            end if
        end do
        finished = .true.
        nav_job%done = max(nav_job%done, nav_job%planned - 1)
    end subroutine finish_rows_step

    ! Die letzte Stufe einrichten: settle mit dem Abstand des Auftrags oder carry (Leitern, Abstand und keep des alten
    ! Gitters; seine Türen danach in Stücken) ohne dessen Abschluss; den rechnet danach finish_step in Stücken.
    subroutine begin_finish()
        if (nav_job%carry_old) then
            call nav_job%field%carry_begin(navigation)
            doors_left = .true.
        else
            nav_job%field%margin = settle_margin()
            doors_left = .false.
            call nav_job%field%finish_begin()
        end if
        closing = .true.
        keep_left = merge(nav_job%cells, 0, nav_job%field%keeps)
        call replan(finish_rows())
    end subroutine begin_finish

    ! Der Abschluss beginnt neu (carry_sync fand vor der Übernahme Neues am geltenden Gitter): erst neue Türen, dann
    ! finish_begin; der Fortschritt fällt dabei nicht.
    subroutine reopen_finish()
        closing = .true.
        doors_left = nav_job%field%carry_next > 0 .and. nav_job%field%carry_next <= navigation%door_count
        if (.not. doors_left) call nav_job%field%finish_begin()
        keep_left = merge(nav_job%cells, 0, nav_job%field%keeps)
        call replan(finish_rows())
    end subroutine reopen_finish

    ! Kamen oder gingen unbewegliche Körper im Bereich, beginnen die Böden ab ihrer ersten Zeile neu (bis zu ihrer
    ! letzten; build und Trennungen danach ganz). Eine Spalte sieht nur die Körper, die in sie ragen (bins%ray):
    ! Andere Zeilen behalten ihre Höhen, und das Ergebnis gleicht dem Bau am Stück auf dem neuen Stand. Läuft ein
    ! Auftrag, nimmt er die Änderung in jeder Stufe auf, auch im Abschluss und vor der Übernahme (gleich ob watch);
    ! ohne laufenden Auftrag nur mit watch und behaltenen Höhen, dann am Ende mit carry.
    subroutine take_changes()
        real(c_float) :: area(4), low(2), high(2)
        integer :: first(2), last(2), top, bottom, j

        area = nav_job%changed
        nav_job%changed = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
        if (area(1) > area(3) .or. area(2) > area(4) .or. nav_job%cells == 0) return
        if (.not. allocated(nav_job%heights)) return
        if (.not. job_open .and. nav_job%stage == 0) then
            if (.not. nav_job%watch) return
        end if
        ! Wie bins%sort (floor), vorher begrenzt, damit sehr große Körper keine Ganzzahl überlaufen lassen.
        low = max(-1.0_c_float, min(real(nav_job%cells + 1, c_float), (area(1:2) - nav_job%corner) / nav_job%size))
        high = max(-1.0_c_float, min(real(nav_job%cells + 1, c_float), (area(3:4) - nav_job%corner) / nav_job%size))
        first = floor(low) + 1
        last = floor(high) + 1
        if (any(last < 1) .or. any(first > nav_job%cells)) return
        bins_ready = .false.
        field_built = .false.
        top = max(1, first(2))
        bottom = min(nav_job%cells, last(2))
        if (.not. job_open) then
            ! Neubau des geltenden Gitters mit carry.
            nav_job%carry_old = .true.
            nav_job%done = 0
            nav_job%planned = 0
            progress_floor = 0.0_c_float
            progress_from = 0
        else if (nav_job%stage == 1) then
            ! Was noch abzutasten war, bleibt dabei; dazwischen liegende Zeilen tasten ebenfalls neu ab.
            top = min(top, nav_job%row)
            bottom = max(bottom, nav_job%last)
        else
            ! Im Aufbau, im Trennen, im Abschluss oder vor der Übernahme: Das Gitter entsteht neu.
            nav_job%field = nav_field()
            closing = .false.
            adopt_pending = .false.
            adopt_state = 0
            doors_left = .false.
            keep_left = 0
        end if
        do concurrent (j = top:bottom)
            nav_job%counts(:, j) = 0
            nav_job%heights(:, :, j) = 0.0_c_float
            scan_rises(:, :, :, j) = 0.0_c_float
        end do
        nav_job%stage = 1
        nav_job%row = top
        nav_job%last = bottom
        call replan(rows_left())
    end subroutine take_changes

    ! Wie oft ein neues Gitter entstand (nav_build oder ein fertiges Wandern); Skripte planen neu, wenn es wächst.
    function api_nav_version() result(version)
        integer(c_int) :: version

        version = int(nav_version, c_int)
    end function api_nav_version

    ! Beginnt ein Abtasten um centre mit den Einstellungen in nav_job.
    subroutine start_scan(centre)
        real(c_float), intent(in) :: centre(2)

        real(c_float) :: half

        half = nav_job%settings(1)
        call limit_miss("Navigationszellen je Seite", &
            max(2, nint(2.0_c_float * half / nav_job%settings(2))) - MAX_CELLS, MAX_CELLS)
        nav_job%cells = min(MAX_CELLS, max(2, nint(2.0_c_float * half / nav_job%settings(2))))
        nav_job%size = 2.0_c_float * half / real(nav_job%cells, c_float)
        nav_job%centre = centre
        nav_job%corner = centre - half
        if (allocated(nav_job%heights)) deallocate (nav_job%heights, nav_job%counts)
        allocate (nav_job%heights(MAX_LAYERS, nav_job%cells, nav_job%cells), nav_job%counts(nav_job%cells, nav_job%cells))
        nav_job%heights = 0.0_c_float
        nav_job%counts = 0
        if (allocated(scan_rises)) deallocate (scan_rises)
        allocate (scan_rises(2, MAX_LAYERS, nav_job%cells, nav_job%cells))
        scan_rises = 0.0_c_float
        nav_job%stage = 1
        nav_job%row = 1
        nav_job%last = nav_job%cells
        bins_ready = .false.
        field_built = .false.
        job_open = .true.
        closing = .false.
        adopt_pending = .false.
        adopt_state = 0
        doors_left = .false.
        keep_left = 0
        ! Ein Gitter, das noch aus einem abgebrochenen Auftrag mitten im Aufbau oder Abschluss steht, beginnt neu
        ! (build_begin richtet es ein); sonst setzte der neue Auftrag den alten Durchgang fort, mit alten Zeilen und
        ! womöglich einer anderen Größe.
        nav_job%field%build_phase = 0
        nav_job%field%build_row = 0
        nav_job%field%finish_phase = 0
        nav_job%field%carry_next = 0
        nav_job%field%carry_row = 0
        progress_floor = 0.0_c_float
        progress_from = 0
        rises_found = .false.
        ! Alle Stufen von Anfang an geplant (der Fortschritt fällt nicht, wenn eine Stufe beginnt).
        nav_job%done = 0
        nav_job%planned = 0
        call replan(rows_left())
    end subroutine start_scan

    ! Übernimmt ein fertiges Gitter ohne die großen Kopien einer Zuweisung: Jedes Feld wandert (move_alloc), das alte
    ! Gitter ist danach leer. Das Ergebnis ist dasselbe wie to = from; nur die Kopierzeit fällt weg (der Abschluss
    ! jeder Portion soll kurz bleiben).
    subroutine move_field(to, from)
        type(nav_field), intent(inout) :: to, from

        to%corner = from%corner
        to%cell = from%cell
        to%nx = from%nx
        to%nz = from%nz
        to%layers = from%layers
        to%climb = from%climb
        to%door_count = from%door_count
        to%door_link_count = from%door_link_count
        to%locked_count = from%locked_count
        to%ladder_count = from%ladder_count
        to%margin = from%margin
        to%kept = from%kept
        to%keeps = from%keeps
        to%update_depth = from%update_depth
        to%update_pending = from%update_pending
        to%finish_phase = from%finish_phase
        to%finish_row = from%finish_row
        to%finish_round = from%finish_round
        to%finish_used = from%finish_used
        to%build_phase = from%build_phase
        to%build_row = from%build_row
        to%carry_next = from%carry_next
        to%carry_row = from%carry_row
        to%carry_first = from%carry_first
        if (allocated(from%count)) then
            call move_alloc(from%count, to%count)
        else if (allocated(to%count)) then
            deallocate (to%count)
        end if
        if (allocated(from%height)) then
            call move_alloc(from%height, to%height)
        else if (allocated(to%height)) then
            deallocate (to%height)
        end if
        if (allocated(from%walkable)) then
            call move_alloc(from%walkable, to%walkable)
        else if (allocated(to%walkable)) then
            deallocate (to%walkable)
        end if
        if (allocated(from%link)) then
            call move_alloc(from%link, to%link)
        else if (allocated(to%link)) then
            deallocate (to%link)
        end if
        if (allocated(from%cost)) then
            call move_alloc(from%cost, to%cost)
        else if (allocated(to%cost)) then
            deallocate (to%cost)
        end if
        if (allocated(from%rank)) then
            call move_alloc(from%rank, to%rank)
        else if (allocated(to%rank)) then
            deallocate (to%rank)
        end if
        if (allocated(from%parent)) then
            call move_alloc(from%parent, to%parent)
        else if (allocated(to%parent)) then
            deallocate (to%parent)
        end if
        if (allocated(from%heap)) then
            call move_alloc(from%heap, to%heap)
        else if (allocated(to%heap)) then
            deallocate (to%heap)
        end if
        if (allocated(from%place)) then
            call move_alloc(from%place, to%place)
        else if (allocated(to%place)) then
            deallocate (to%place)
        end if
        if (allocated(from%closed)) then
            call move_alloc(from%closed, to%closed)
        else if (allocated(to%closed)) then
            deallocate (to%closed)
        end if
        if (allocated(from%door_target)) then
            call move_alloc(from%door_target, to%door_target)
        else if (allocated(to%door_target)) then
            deallocate (to%door_target)
        end if
        if (allocated(from%door_links)) then
            call move_alloc(from%door_links, to%door_links)
        else if (allocated(to%door_links)) then
            deallocate (to%door_links)
        end if
        if (allocated(from%opened)) then
            call move_alloc(from%opened, to%opened)
        else if (allocated(to%opened)) then
            deallocate (to%opened)
        end if
        if (allocated(from%door_boxes)) then
            call move_alloc(from%door_boxes, to%door_boxes)
        else if (allocated(to%door_boxes)) then
            deallocate (to%door_boxes)
        end if
        if (allocated(from%locked)) then
            call move_alloc(from%locked, to%locked)
        else if (allocated(to%locked)) then
            deallocate (to%locked)
        end if
        if (allocated(from%ladder_ends)) then
            call move_alloc(from%ladder_ends, to%ladder_ends)
        else if (allocated(to%ladder_ends)) then
            deallocate (to%ladder_ends)
        end if
        if (allocated(from%ladder_points)) then
            call move_alloc(from%ladder_points, to%ladder_points)
        else if (allocated(to%ladder_points)) then
            deallocate (to%ladder_points)
        end if
        if (allocated(from%ladder_wanted)) then
            call move_alloc(from%ladder_wanted, to%ladder_wanted)
        else if (allocated(to%ladder_wanted)) then
            deallocate (to%ladder_wanted)
        end if
        if (allocated(from%finish_edge)) then
            call move_alloc(from%finish_edge, to%finish_edge)
        else if (allocated(to%finish_edge)) then
            deallocate (to%finish_edge)
        end if
        if (allocated(from%finish_reached)) then
            call move_alloc(from%finish_reached, to%finish_reached)
        else if (allocated(to%finish_reached)) then
            deallocate (to%finish_reached)
        end if
    end subroutine move_field

    ! Das fertige Gitter wird die Wegfindung.
    subroutine adopt_scan()
        integer :: slot

        call move_field(spared, navigation)
        call move_field(navigation, nav_job%field)
        nav_job%stage = 0
        job_open = .false.
        closing = .false.
        doors_left = .false.
        keep_left = 0
        progress_floor = 0.0_c_float
        progress_from = 0
        held_settings = nav_job%settings
        held_centre = nav_job%centre
        held_corner = nav_job%corner
        held_size = nav_job%size
        held_cells = nav_job%cells
        ! Mit watch bleiben die Höhen für einen Neubau ab der ersten geänderten Zeile liegen.
        if (allocated(nav_job%heights) .and. .not. nav_job%watch) then
            deallocate (nav_job%heights, nav_job%counts)
            if (allocated(scan_rises)) deallocate (scan_rises)
        end if
        nav_version = nav_version + 1
        built_radius = max(0.0_c_float, nav_job%settings(5))
        if (allocated(character_handle)) then
            do slot = 1, size(character_handle)
                call check_radius(slot)
            end do
        end if
    end subroutine adopt_scan

    ! Stücke schreiben ausschließlich ihre Höhen und Zähler; build folgt nach der OpenMP-Barriere.
    subroutine scan_rows(bins, rows)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: rows
        integer :: last, chunks, chunk, first_row, last_row, nrows

        last = min(nav_job%last, nav_job%row + rows - 1)
        nrows = last - nav_job%row + 1
        chunks = chunk_count(nrows, max(1, ceiling(real(NAV_CHUNK_CELLS) / real(nav_job%cells))))
        !$omp parallel do schedule(static) private(first_row, last_row) num_threads(chunks) if(chunks > 1)
        do chunk = 1, chunks
            call chunk_range(nrows, chunks, chunk, first_row, last_row)
            call scan_chunk(bins, nav_job%row + first_row - 1, nav_job%row + last_row - 1)
        end do
        !$omp end parallel do
        call note_rises(nav_job%row, last)
        nav_job%row = last + 1
        if (nav_job%row > nav_job%last) then
            nav_job%stage = 2
            nav_job%row = 1
        end if
    end subroutine scan_rows

    ! Diagnose mit denselben Filtern und dem verbleibenden alten Suchbudget, ohne Gitteränderung.
    function extra_floor(bins, i, j, from, room, last_height, tries) result(extra)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: i, j, tries
        real(c_float), intent(in) :: from(3), room, last_height
        logical :: extra
        type(ray_hit) :: hit, above
        real(c_float) :: spot(3)
        integer :: trial
        real(c_float), parameter :: DOWN(3) = [0.0_c_float, -1.0_c_float, 0.0_c_float]
        spot = from
        extra = .false.
        do trial = 1, tries
            hit = bins%ray(i, j, spot, DOWN, 1000.0_c_float, .false.)
            if (hit%entity < 0) return
            spot(2) = hit%point(2) - 0.02_c_float
            if (hit%back .or. hit%normal(2) <= 0.7_c_float) cycle
            if (last_height - hit%point(2) < 0.1_c_float) cycle
            above = bins%ray(i, j, hit%point + [0.0_c_float, 0.05_c_float, 0.0_c_float], &
                -DOWN, room - 0.05_c_float, .true.)
            if (above%entity >= 0) cycle
            extra = .true.
            return
        end do
    end function extra_floor

    ! Ob der Treffer eines Strahls nach unten ein Boden sein kann: von oben getroffen und halbwegs eben (an steilen
    ! Flächen rutscht eine Figur ab; die Unterseite einer Decke ist kein Boden), auf einem Körper mit eigener
    ! begehbarer Neigung (body_set_walkable_slope) bis zu dieser. rise ist dann je Achse (x, z) der
    ! Höhenunterschied zum Nachbarn, den die Neigung der Fläche über eine Zelle ergibt (mit Spiel, damit auch die Zellen
    ! am Fuß und am Ende einer Rampe anschließen; quer zur Rampe fast 0, dort gilt climb), sonst 0. Liest die
    ! Körperwelt nur (in den Stücken der Threads).
    subroutine floor_kind(hit, floor, rise)
        type(ray_hit), intent(in) :: hit
        logical, intent(out) :: floor
        real(c_float), intent(out) :: rise(2)

        ! Halbwegs eben: Kosinus der Neigung über diesem Wert. Spiel des Höhenunterschieds an einer Rampe.
        real(c_float), parameter :: FLAT = 0.7_c_float, SPARE = 1.1_c_float, EXTRA = 0.02_c_float
        real(c_float) :: own, up

        floor = .false.
        rise = 0.0_c_float
        if (hit%back) return
        own = NO_SLOPE
        if (allocated(physics%slope_override)) then
            if (hit%entity >= 0 .and. hit%entity < size(physics%slope_override)) own = physics%slope_override(hit%entity + 1)
        end if
        up = hit%normal(2)
        if (up <= min(FLAT, own)) return
        floor = .true.
        if (own >= NO_SLOPE) return
        rise = SPARE * nav_job%size * abs(hit%normal([1, 3])) / up + EXTRA
    end subroutine floor_kind

    ! Richtet den Aufbau ein (die Zeilen beider Durchgänge plant schon start_scan).
    subroutine begin_build_field()
        build_rises = rises_found
        ! Felder des zuletzt übernommenen Gitters wandern in den neuen Aufbau (und werden dort wiederverwendet).
        call move_field(nav_job%field, spared)
        call nav_job%field%build_begin(nav_job%corner, nav_job%size, nav_job%heights, nav_job%counts, step_of())
    end subroutine begin_build_field

    ! Rückt den Aufbau vor; used nennt die verbrauchten Zeilen, done das Ende beider Durchgänge.
    subroutine step_build_field(rows, used, done)
        integer, intent(in) :: rows
        integer, intent(out) :: used
        logical, intent(out) :: done

        integer :: step_here
        logical :: finished

        used = 0
        done = .false.
        do while (used < rows)
            if (nav_job%field%build_phase == 0) then
                done = .true.
                exit
            end if
            step_here = min(rows - used, nav_job%cells - nav_job%field%build_row + 1)
            if (build_rises) then
                call nav_job%field%build_rows(nav_job%heights, nav_job%counts, step_of(), step_here, finished, scan_rises)
            else
                call nav_job%field%build_rows(nav_job%heights, nav_job%counts, step_of(), step_here, finished)
            end if
            used = used + step_here
            if (finished) then
                done = .true.
                exit
            end if
        end do
    end subroutine step_build_field

    subroutine scan_chunk(bins, first, last)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: first, last

        ! So weit unter einem Treffer beginnt der nächste Strahl; so hoch über dem Boden der nach oben.
        real(c_float), parameter :: SKIP = 0.02_c_float, LIFT = 0.05_c_float
        ! Böden, die enger übereinanderliegen, sind einer (doppelte Flächen).
        real(c_float), parameter :: SAME = 0.1_c_float
        integer, parameter :: TRIES = 4 * MAX_LAYERS
        real(c_float), parameter :: DOWN(3) = [0.0_c_float, -1.0_c_float, 0.0_c_float]

        type(ray_hit) :: hit, above
        real(c_float) :: spot(3), room, rise(2)
        integer :: i, j, try
        logical :: floor

        room = headroom_of()
        do j = first, last
            do i = 1, nav_job%cells
                spot = [nav_job%corner(1) + (real(i, c_float) - 0.5_c_float) * nav_job%size, nav_job%settings(3), &
                        nav_job%corner(2) + (real(j, c_float) - 0.5_c_float) * nav_job%size]
                do try = 1, TRIES
                    ! Nach unten laufen die Strahlen auch durch Quader hindurch: Unter einer Decke aus einem Quader
                    ! liegt das nächste Stockwerk.
                    hit = bins%ray(i, j, spot, DOWN, 1000.0_c_float, .false.)
                    if (hit%entity < 0) exit
                    spot(2) = hit%point(2) - SKIP
                    ! Begehbar ist nur, was halbwegs eben ist (an steilen Flächen rutscht eine Figur ab) und von
                    ! oben getroffen wurde: Die Unterseite einer Decke ist kein Boden.
                    call floor_kind(hit, floor, rise)
                    if (.not. floor) cycle
                    if (nav_job%counts(i, j) > 0) then
                        if (nav_job%heights(nav_job%counts(i, j), i, j) - hit%point(2) < SAME) cycle
                    end if
                    ! Platz für die Figur: Auf ihrer Höhe ist nichts, und der Ort liegt nicht in einem Quader.
                    above = bins%ray(i, j, hit%point + [0.0_c_float, LIFT, 0.0_c_float], -DOWN, room - LIFT, .true.)
                    if (above%entity >= 0) cycle
                    nav_job%counts(i, j) = nav_job%counts(i, j) + 1
                    nav_job%heights(nav_job%counts(i, j), i, j) = hit%point(2)
                    scan_rises(:, nav_job%counts(i, j), i, j) = rise
                    if (nav_job%counts(i, j) == MAX_LAYERS) then
                        if (extra_floor(bins, i, j, spot, room, hit%point(2), TRIES - try)) &
                            call limit_miss("Navigationsböden je Zelle", 1, MAX_LAYERS)
                        exit
                    end if
                end do
            end do
        end do
    end subroutine scan_chunk

    ! Strahlen lesen nur das Gitter. cut schreibt auch die Nachbarzelle und folgt in der alten Reihenfolge.
    subroutine cut_rows(bins, rows)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: rows
        logical, allocatable :: cuts(:, :, :, :)
        integer :: last, nrows, chunks, chunk, first_row, last_row, i, j, layer

        last = min(nav_job%cells, nav_job%row + rows - 1)
        nrows = last - nav_job%row + 1
        allocate (cuts(2, nav_job%field%layers, nav_job%cells, nav_job%row:last))
        cuts = .false.
        chunks = chunk_count(nrows, max(1, ceiling(real(NAV_CHUNK_CELLS) / real(nav_job%cells))))
        !$omp parallel do schedule(static) private(first_row, last_row) num_threads(chunks) if(chunks > 1)
        do chunk = 1, chunks
            call chunk_range(nrows, chunks, chunk, first_row, last_row)
            call cut_chunk(bins, nav_job%row + first_row - 1, nav_job%row + last_row - 1, cuts, nav_job%row)
        end do
        !$omp end parallel do
        do j = nav_job%row, last
            do i = 1, nav_job%cells
                do layer = 1, nav_job%field%count(i, j)
                    if (cuts(1, layer, i, j)) call nav_job%field%cut(layer, i, j, TO_EAST)
                    if (cuts(2, layer, i, j)) call nav_job%field%cut(layer, i, j, TO_SOUTH)
                end do
            end do
        end do
        nav_job%row = last + 1
        if (nav_job%row > nav_job%cells) nav_job%stage = 0
    end subroutine cut_rows

    subroutine cut_chunk(bins, first, last, cuts, origin_row)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: first, last, origin_row
        logical, intent(inout) :: cuts(:, :, :, origin_row:)
        integer :: i, j, layer

        do j = first, last
            do i = 1, nav_job%cells
                do layer = 1, nav_job%field%count(i, j)
                    cuts(1, layer, i, j) = blocked(bins, layer, i, j, TO_EAST, 1, 0)
                    cuts(2, layer, i, j) = blocked(bins, layer, i, j, TO_SOUTH, 0, 1)
                end do
            end do
        end do
    end subroutine cut_chunk

    ! Ob zwischen dem Boden (layer, i, j) und dem, zu dem es in dieser Richtung weitergeht, etwas steht.
    function blocked(bins, layer, i, j, direction, di, dj) result(shut)
        type(column_bins), intent(in) :: bins
        integer, intent(in) :: layer, i, j, direction, di, dj
        logical :: shut

        real(c_float), parameter :: LIFT = 0.05_c_float
        real(c_float) :: from(3), to(3), levels(2), size
        type(ray_hit) :: wall
        integer :: other, k

        shut = .false.
        other = nav_job%field%link(direction, layer, i, j)
        if (other == 0) return
        size = nav_job%size
        from = [nav_job%corner(1) + (real(i, c_float) - 0.5_c_float) * size, nav_job%field%height(layer, i, j), &
                nav_job%corner(2) + (real(j, c_float) - 0.5_c_float) * size]
        to = [from(1) + real(di, c_float) * size, nav_job%field%height(other, i + di, j + dj), &
              from(3) + real(dj, c_float) * size]
        ! Knapp über dem, was eine Figur noch übersteigt, und knapp unter ihrem Scheitel.
        levels = [step_of() + LIFT, headroom_of() - 0.1_c_float]
        ! Der Strahl bleibt in den beiden Zellen: Was ihn aufhält, ragt in eine von ihnen.
        do k = 1, 2
            wall = bins%ray(i, j, from + [0.0_c_float, levels(k), 0.0_c_float], to - from, norm2(to - from), .true.)
            if (wall%entity >= 0) shut = .true.
            wall = bins%ray(i + di, j + dj, from + [0.0_c_float, levels(k), 0.0_c_float], to - from, norm2(to - from), &
                       .true.)
            if (wall%entity >= 0) shut = .true.
        end do
    end function blocked


    ! Merkt, ob die eben abgetasteten Zeilen first bis last eine eigene Neigung tragen (nur diese Zeilen, nach dem
    ! Abtasten, statt das ganze Feld vor dem Aufbau abzusuchen). Bleibt bis zum nächsten Auftrag gesetzt: Ein Aufbau
    ! mit lauter Nullen in rises verbindet genau wie einer ohne.
    subroutine note_rises(first, last)
        integer, intent(in) :: first, last

        integer :: j

        if (rises_found) return
        do j = first, last
            if (any(scan_rises(:, :, :, j) > 0.0_c_float)) then
                rises_found = .true.
                return
            end if
        end do
    end subroutine note_rises

    ! Stufe, die eine Figur noch geht, und Platz, den sie nach oben braucht (aus den Einstellungen).
    pure function step_of() result(step)
        real(c_float) :: step

        step = max(nav_job%settings(4), 0.01_c_float)
    end function step_of

    pure function headroom_of() result(room)
        real(c_float) :: room

        room = max(nav_job%settings(6), step_of() + 0.3_c_float)
    end function headroom_of

    ! Behält von der Wegfindung nur, was vom Boden unter dem Punkt aus zu Fuß erreichbar ist (Dächer, Tischplatten
    ! und das Innere massiver Blöcke fallen weg); liefert, wie viele Böden begehbar bleiben.
    function api_nav_keep(x, y, z) result(walkable)
        real(c_float), intent(in) :: x, y, z
        integer(c_int) :: walkable

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_NAV)
        walkable = 0
        if (navigation%nx == 0) return
        call navigation%keep([x, y, z])
        walkable = int(count(navigation%walkable), c_int)
    end function api_nav_keep

    ! Sucht einen Weg zwischen zwei Punkten (je x, Höhe, z; die Höhe wählt das Stockwerk) und liefert die Zahl
    ! seiner Wegpunkte (0: keiner).
    function api_nav_path(from_x, from_y, from_z, to_x, to_y, to_z) result(points)
        real(c_float), intent(in) :: from_x, from_y, from_z, to_x, to_y, to_z
        integer(c_int) :: points

        integer :: count
        logical :: handled

        ! Liegen Anfang oder Ziel auf einem Deck (api_nav_decks), sucht es dort; ohne Deck wie immer.
        call deck_path([from_x, from_y, from_z], [to_x, to_y, to_z], count, handled)
        if (handled) then
            points = int(count, c_int)
            return
        end if
        call navigation%find_path([from_x, from_y, from_z], [to_x, to_y, to_z], nav_points, count, &
                                  doors=nav_doors, truncated=path_held)
        points = int(count, c_int)
    end function api_nav_path

    ! Wie api_nav_path, aber auch durch geschlossene Türen; jede kostet door_cost Weg zusätzlich.
    function api_nav_path_doors(from_x, from_y, from_z, to_x, to_y, to_z, door_cost) result(points)
        real(c_float), intent(in) :: from_x, from_y, from_z, to_x, to_y, to_z, door_cost
        integer(c_int) :: points

        integer :: count
        logical :: handled

        call deck_path([from_x, from_y, from_z], [to_x, to_y, to_z], count, handled, door_cost)
        if (handled) then
            points = int(count, c_int)
            return
        end if
        call navigation%find_path([from_x, from_y, from_z], [to_x, to_y, to_z], nav_points, count, &
                                  door_cost=max(door_cost, 0.0_c_float), doors=nav_doors, truncated=path_held)
        points = int(count, c_int)
    end function api_nav_path_doors

    ! Die Tür auf dem Weg zum Wegpunkt point der letzten Suche (ab 0), 0 für keine.
    function api_nav_path_door(point) result(door)
        integer(c_int), intent(in) :: point
        integer(c_int) :: door

        door = 0
        if (point >= 0 .and. point < size(nav_doors)) door = int(nav_doors(point + 1), c_int)
    end function api_nav_path_door

    ! Ob man von einem Punkt den anderen sieht, nach dem, was das Gitter weiß (Augenhöhe über dem Boden).
    function api_nav_visible(from_x, from_y, from_z, to_x, to_y, to_z) result(visible)
        real(c_float), intent(in) :: from_x, from_y, from_z, to_x, to_y, to_z
        logical(c_bool) :: visible

        visible = logical(navigation%sees([from_x, from_y, from_z], [to_x, to_y, to_z]), c_bool)
    end function api_nav_visible

    ! Nächste Deckung vor threat in höchstens reach Wegstrecke; der Weg dorthin liegt danach in nav_points.
    function api_nav_cover(from_x, from_y, from_z, threat_x, threat_y, threat_z, reach) result(points)
        real(c_float), intent(in) :: from_x, from_y, from_z, threat_x, threat_y, threat_z, reach
        integer(c_int) :: points

        integer :: count

        nav_doors = 0
        call navigation%find_cover([from_x, from_y, from_z], [threat_x, threat_y, threat_z], reach, nav_points, count)
        points = int(count, c_int)
    end function api_nav_cover

    ! Legt eine Tür über die Verbindungen im Quader an (geschlossen); liefert ihre Nummer ab 1 oder -1.
    function api_nav_door(min_x, min_y, min_z, max_x, max_y, max_z) result(door)
        real(c_float), intent(in) :: min_x, min_y, min_z, max_x, max_y, max_z
        integer(c_int) :: door

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_NAV)
        door = int(navigation%add_door([min_x, min_y, min_z], [max_x, max_y, max_z]), c_int)
        if (door == 0) door = -1
    end function api_nav_door

    subroutine api_nav_door_set_open(door, open)
        integer(c_int), intent(in) :: door
        logical(c_bool), intent(in) :: open

        call navigation%set_door(int(door), logical(open))
    end subroutine api_nav_door_set_open

    function api_nav_door_open(door) result(open)
        integer(c_int), intent(in) :: door
        logical(c_bool) :: open

        open = logical(navigation%door_open(int(door)), c_bool)
    end function api_nav_door_open

    ! Verschließt die Tür der Wegfindung oder schließt sie auf. Ändert sich ihr Stand, steigt nav_version: Wer zu
    ! einem Ziel unterwegs ist, plant dann neu (um die verschlossene Tür herum, oder endlich durch die aufgeschlossene).
    subroutine api_nav_door_set_locked(door, locked)
        integer(c_int), intent(in) :: door
        logical(c_bool), intent(in) :: locked

        if (navigation%door_locked(int(door)) .eqv. logical(locked)) return
        call navigation%lock_door(int(door), logical(locked))
        if (navigation%door_locked(int(door)) .eqv. logical(locked)) nav_version = nav_version + 1
    end subroutine api_nav_door_set_locked

    function api_nav_door_locked(door) result(locked)
        integer(c_int), intent(in) :: door
        logical(c_bool) :: locked

        locked = logical(navigation%door_locked(int(door)), c_bool)
    end function api_nav_door_locked

    function api_nav_ladder(bottom_x, bottom_y, bottom_z, top_x, top_y, top_z) result(ladder)
        real(c_float), intent(in) :: bottom_x, bottom_y, bottom_z, top_x, top_y, top_z
        integer(c_int) :: ladder

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_NAV)
        ladder = int(navigation%add_ladder([bottom_x, bottom_y, bottom_z], [top_x, top_y, top_z]), c_int)
        if (ladder == 0) ladder = -1
    end function api_nav_ladder

    subroutine api_nav_ladder_remove(ladder)
        integer(c_int), intent(in) :: ladder

        call navigation%remove_ladder(int(ladder))
    end subroutine api_nav_ladder_remove

    ! Die Wegpunkte der letzten Suche: je drei Zahlen (x, Höhe des Bodens, z).
    function api_nav_points() result(address)
        type(c_ptr) :: address

        address = c_loc(nav_points)
    end function api_nav_points

    ! Höhe des begehbaren Bodens unter dem Punkt (x, y, z): der höchste Boden, der nicht über ihm liegt. Ein sehr
    ! kleiner Wert (unter -1e8), wo keine Figur stehen kann.
    function api_nav_height(x, y, z) result(height)
        real(c_float), intent(in) :: x, y, z
        real(c_float) :: height

        logical :: walkable

        call navigation%height_at(x, y, z, height, walkable)
        if (.not. walkable) height = -1.0e9_c_float
    end function api_nav_height

    ! Der nächste Punkt auf begehbarem Boden zu (x, y, z), höchstens reach Meter entfernt (nav_field%closest_point).
    ! Liefert die Adresse von vier Zahlen: gefunden (1 oder 0), x, Höhe des Bodens, z; gilt bis zum nächsten Aufruf.
    function api_nav_closest_point(x, y, z, reach) result(address)
        real(c_float), intent(in) :: x, y, z, reach
        type(c_ptr) :: address

        real(c_float) :: spot(3)
        logical :: found

        call navigation%closest_point([x, y, z], reach, spot, found)
        closest = 0.0_c_float
        if (found) closest = [1.0_c_float, spot]
        address = c_loc(closest)
    end function api_nav_closest_point

end module api_nav
