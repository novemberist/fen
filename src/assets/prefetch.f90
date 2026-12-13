! Laden im Hintergrund: Ein Thread neben dem Hauptprogramm liest angeforderte Modelldateien und entpackt ihre Bilder.
! Das ist die Rechenarbeit des Ladens; hochgeladen wird im Hauptprogramm, das sich die fertigen Stücke hier abholt
! (models.f90 und textures.f90 fragen, bevor sie selbst lesen). Wer nichts anfordert, merkt von alledem nichts.
! Alles, was beide Threads anfassen, steht hinter der Sperre guard; gelesen und entpackt wird außerhalb von ihr.
module prefetch
    use, intrinsic :: iso_c_binding, only: c_float, c_associated, c_funloc, c_int, c_int8_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: image_sources, only: observing_images
    use :: images, only: worker_image
    use :: images, only: decoded_image, decode_bytes, decode_file, embedded_name_into, image_key, image_key_into
    use :: model_detail, only: build_model_lods
    use :: files, only: file_time
    use :: model_reader, only: forget_model_files, KEEP_SECONDS, load_model_file, MESH_MARKER, plain_model_path, &
        share_model_reader
    use :: model_source, only: source_model
    use :: sdl3_stdinc, only: uint32, uint64
    use :: sdl3_timer, only: sdl_delay, sdl_delay_ns
    use :: string_map_module, only: string_map
    use :: threads, only: mutex, start_thread, wait_thread
    implicit none
    private

    public :: prefetch_is_ready, prefetch_forget, prefetch_forget_image, prefetch_waiting_image
    public :: prefetch_request, prefetch_pending, prefetch_busy, prefetch_ready, prefetch_take_model, prefetch_discard, &
              prefetch_take_image, prefetch_stop, prefetch_oldest, prefetch_await, prefetch_cancel, prefetch_cancelled

    public :: prefetch_storage_counts,prefetch_collision_at,prefetch_collision_matches
    public :: prefetch_hold_decoding,prefetch_decoding_key,prefetch_release_held,prefetch_restart

    ! Zustände eines Auftrags: wartet, wird gelesen, liegt bereit, ist abgeholt oder hinfällig.
    integer, parameter :: FREE = 0, QUEUED = 1, WORKING = 2, READY = 3, TAKEN = 4
    ! So viel an entpackten Bildern und so viele gelesene Modelle dürfen auf das Hauptprogramm warten; ist das
    ! erreicht, wartet der Thread. Ein Bild von 2048 mal 2048 Punkten belegt 16 MB.
    integer(int64), parameter :: IMAGE_BUDGET = 384_int64 * 1024 * 1024
    integer, parameter :: MODEL_BUDGET = 256
    ! Pause des Threads, wenn es nichts zu tun gibt, in Millisekunden.
    integer, parameter :: IDLE_PAUSE = 2
    ! Nach so vielen Pausen ohne Arbeit sieht der Thread nach, ob die gehaltene Datei frei werden kann.
    integer, parameter :: IDLE_LOOK = 256

    type :: collision_rule
        character(len=:), allocatable :: path
        real(c_float) :: transform(4,4)=0
        logical :: fast=.false.
    end type
    type(collision_rule), allocatable, save :: collision_rules(:)

    ! Schlüssel eines Bilds, wie prepare_picture ihn bildet (eingebettete nach Inhalt).
    type :: picture_name
        character(len=:), allocatable :: key
    end type picture_name

    type :: job
        logical :: observe=.false.
        character(len=:), allocatable :: path
        integer :: state = FREE
        integer(int64) :: sequence=0
        logical :: reading=.false.
        ! Ob der Thread auch die Detailstufen rechnet (model_detail.f90); sie liegen dann in parsed%lods.
        logical :: simplify = .false.
        logical :: image_job = .false.
        logical :: collision=.false.,fast_collision=.false.
        real(c_float) :: collision_transform(4,4)=0
        type(source_model), allocatable :: parsed
        ! Je Teil die Schlüssel von Farbe, Normale und Oberfläche (3 * Teil - 2 ...): prefetch_waiting_image rechnet
        ! die Kennzahl eingebetteter Bytes so nicht bei jeder Frage neu.
        type(picture_name), allocatable :: keys(:)
        ! Zeitstempel der Datei vor dem Lesen: Ist er beim Abholen ein anderer, gilt das Gelesene nicht mehr.
        integer(int64) :: time = -1
        logical :: ok = .false.
        character(len=:), allocatable :: error
    end type job

    ! Ein entpacktes Bild, das auf das Hauptprogramm wartet. Der Eintrag bleibt nach dem Abholen stehen: So wird
    ! kein Bild zweimal entpackt.
    type :: waiting_image
        logical :: decoded=.false.
        type(decoded_image) :: image
        character(len=:), allocatable :: key
        integer :: owner = 0
        integer(int64) :: owner_sequence=0
        logical :: reading=.false.,valid=.false.
        ! Aus der Modelldatei selbst; sein Inhalt kann mit ihr wechseln (prefetch_restart).
        logical :: embedded = .false.
        logical :: waiting = .false.
    end type waiting_image

    type(mutex), save :: guard
    type(c_ptr), save :: worker = c_null_ptr
    logical, save :: stopping = .false.
    type(job), allocatable, save :: jobs(:)
    type(string_map), save :: job_by_path
    integer, save :: job_count = 0
    integer(int64), save :: next_sequence=0
    logical, save :: reused_jobs=.false.
    integer, save :: queued_jobs=0
    ! Der erste Auftrag, der noch warten könnte, und der erste, der noch bereitliegen könnte.
    integer, save :: next_queued = 1, next_ready = 1
    integer, save :: open_jobs = 0, ready_jobs = 0
    integer, save :: cancelled_jobs = 0
    ! Auftrag (Platz und Folgenummer), dessen Bilder prefetch_take_model beim letzten offenen Auftrag behalten hat, bis
    ! der Bau des Modells sie abgeholt hat (prefetch_release_held); 0: keiner.
    integer, save :: held_owner = 0
    integer(int64), save :: held_sequence = 0
    type(waiting_image), allocatable, save :: pictures(:)
    type(string_map), save :: picture_by_key
    integer, save :: picture_count = 0
    integer(int64), save :: waiting_bytes = 0
    logical, save :: decoding_held = .false.

contains

    ! NUL ist kein gültiger Dateipfad: Bild- und Modellauftrag desselben Pfads bleiben getrennt.
    ! Nur unter guard; der interne Schlüssel gelangt niemals an den Dateileser.
    function find_job(path,index,image_job) result(found)
        character(len=*), intent(in) :: path
        integer, intent(out) :: index
        logical, intent(in), optional :: image_job
        logical :: found
        if(present(image_job)) then
            if(image_job) then
                found=job_by_path%find(achar(0)//path,index)
                return
            end if
        end if
        found=job_by_path%find(path,index)
    end function

    ! Nur unter guard. Nach Platzwiederverwendung bestimmt die Folgenummer die gemeinsame FIFO.
    function oldest_job(state) result(index)
        integer, intent(in) :: state
        integer :: index,i
        integer(int64) :: best
        index=0;best=huge(best)
        do i=1,job_count
            if(jobs(i)%state==FREE.or.jobs(i)%state==TAKEN) cycle
            if(state>0) then
                if(jobs(i)%state/=state) cycle
            end if
            if(jobs(i)%sequence<best) then
                best=jobs(i)%sequence;index=i
            end if
        end do
    end function

    ! Ein lesender Thread hält seinen Platz bis zur Rückkehr, auch nach Verwerfen.
    subroutine retire_job(index)
        integer, intent(in) :: index
        integer :: mapped
        if(jobs(index)%state/=TAKEN.or.jobs(index)%reading) return
        if(find_job(jobs(index)%path,mapped,jobs(index)%image_job)) then
            if(mapped==index) return
        end if
        jobs(index)=job()
    end subroutine

    function reusable_picture(index) result(reusable)
        integer, intent(in) :: index
        integer :: mapped
        logical :: reusable
        reusable=.false.
        if(pictures(index)%waiting.or.pictures(index)%reading) return
        if(allocated(pictures(index)%key)) then
            if(picture_by_key%find(pictures(index)%key,mapped)) then
                if(mapped==index) return
            end if
        end if
        reusable=.true.
    end function

    ! Höchststand gleichzeitig benötigter Metadatenplätze, ohne einen Dateizugriff; waiting nennt die Bytes der
    ! entpackten Bilder, die auf das Hauptprogramm warten.
    subroutine prefetch_storage_counts(job_slots,picture_slots,waiting)
        integer, intent(out) :: job_slots,picture_slots
        integer(int64), intent(out), optional :: waiting
        job_slots=0;picture_slots=0
        if(present(waiting)) waiting=0
        if(.not.c_associated(worker)) return
        call guard%lock()
        job_slots=job_count;picture_slots=picture_count
        if(present(waiting)) waiting=waiting_bytes
        call guard%unlock()
    end subroutine

    ! Prüfhaken zwischen Entpacken und Veröffentlichen. prefetch_decoding_key nennt das festgehaltene Bild.
    subroutine prefetch_hold_decoding(hold)
        logical, intent(in) :: hold
        if(c_associated(worker)) call guard%lock()
        decoding_held=hold
        if(c_associated(worker)) call guard%unlock()
    end subroutine

    function prefetch_decoding_key() result(key)
        character(len=:), allocatable :: key
        integer :: i
        key=""
        if(.not.c_associated(worker)) return
        call guard%lock()
        do i=1,picture_count
            if(.not.pictures(i)%reading.or..not.allocated(pictures(i)%key)) cycle
            if(.not.pictures(i)%decoded) cycle
            key=pictures(i)%key;exit
        end do
        call guard%unlock()
    end function

    ! Hauptthread: feste Geländeinstanz vor der ersten Anforderung registrieren. Der Worker
    ! liest ausschließlich die unter guard in seinen Auftrag kopierte Regel.
    logical function prefetch_collision_at(path,position,fast) result(ok)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: position(3)
        logical, intent(in) :: fast
        type(collision_rule) :: rule
        integer :: i,found
        logical :: locked
        ok=.false.
        if(len(path)==0.or..not.all(ieee_is_finite(position))) return
        rule%path=path;rule%fast=fast
        do i=1,4
            rule%transform(i,i)=1
        end do
        rule%transform(:3,4)=position
        locked=c_associated(worker)
        if(locked) call guard%lock()
        if(.not.allocated(collision_rules)) allocate(collision_rules(0))
        do i=1,size(collision_rules)
            if(collision_rules(i)%path/=path) cycle
            ok=all(collision_rules(i)%transform==rule%transform).and.(collision_rules(i)%fast.eqv.fast)
            if(locked) call guard%unlock()
            return
        end do
        if(locked) then
            if(find_job(path,found)) then
                call guard%unlock()
                return
            end if
        end if
        collision_rules=[collision_rules,rule]
        ok=.true.
        if(locked) call guard%unlock()
    end function

    ! Nur der Hauptthread verwendet die Regeln; der Worker besitzt seine Auftragskopie.
    logical function prefetch_collision_matches(path,transform,fast) result(matches)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: transform(4,4)
        logical, intent(in) :: fast
        integer :: i
        matches=.false.
        if(.not.allocated(collision_rules)) return
        do i=1,size(collision_rules)
            if(collision_rules(i)%path/=path) cycle
            matches=all(collision_rules(i)%transform==transform).and.(collision_rules(i)%fast.eqv.fast)
            return
        end do
    end function

    ! Fordert die Modelldatei path an (auch "datei.glb#mesh3"); der Thread entsteht mit dem ersten Auftrag.
    ! Dieselbe Datei zweimal anzufordern schadet nicht. Mit simplify rechnet der Thread auch die Detailstufen des
    ! Modells; ob sie gelten, entscheidet beim Abholen der Modell-Cache (er rechnet nach, was fehlt, und verwirft,
    ! was er nicht will: Das Ergebnis hängt so nie davon ab, wer gelesen hat).
    subroutine prefetch_request(path, simplify, image_job)
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: simplify,image_job

        type(job), allocatable :: larger(:)
        type(source_model), allocatable :: kept
        integer :: found,i,index

        if (.not. c_associated(worker)) then
            call guard%create()
            call share_model_reader()
            allocate (jobs(256), pictures(256))
            stopping = .false.
            worker = start_thread(c_funloc(read_ahead), "Laden")
            if (.not. c_associated(worker)) then
                print '(a)', "Laden im Hintergrund: Der Thread ließ sich nicht starten; geladen wird beim Aufstellen."
                deallocate (jobs, pictures)
                return
            end if
        end if
        call guard%lock()
        if (.not. find_job(path, found,image_job)) then
            index=0
            do i=1,job_count
                if(jobs(i)%state==FREE) then
                    index=i;reused_jobs=.true.;exit
                end if
            end do
            if(index==0) then
                if (job_count == size(jobs)) then
                    allocate (larger(2 * size(jobs)))
                    ! Große gelesene Modelle bleiben beim Wachstum dieselben Besitzer.
                    do i=1,job_count
                        call move_alloc(jobs(i)%parsed,kept)
                        larger(i)=jobs(i)
                        call move_alloc(kept,larger(i)%parsed)
                    end do
                    call move_alloc(larger, jobs)
                end if
                job_count=job_count+1;index=job_count
            end if
            if(next_sequence==huge(next_sequence)) error stop 'Vorladefolgenummer erschöpft'
            next_sequence=next_sequence+1
            jobs(index)=job()
            jobs(index)%path = path
            jobs(index)%sequence=next_sequence
            jobs(index)%observe=observing_images()
            jobs(index)%state = QUEUED
            if (present(simplify)) jobs(index)%simplify = simplify
            if(present(image_job)) jobs(index)%image_job=image_job
            if(.not.jobs(index)%image_job.and.allocated(collision_rules)) then
                do i=1,size(collision_rules)
                    if(collision_rules(i)%path/=path) cycle
                    jobs(index)%collision=.true.
                    jobs(index)%collision_transform=collision_rules(i)%transform
                    jobs(index)%fast_collision=collision_rules(i)%fast
                    exit
                end do
            end if
            if(jobs(index)%image_job) then
                call job_by_path%set(achar(0)//path,index)
            else
                call job_by_path%set(path,index)
            end if
            queued_jobs=queued_jobs+1
            open_jobs = open_jobs + 1
        end if
        call guard%unlock()
    end subroutine prefetch_request

    ! Ob das Modell zu diesem Pfad fertig gelesen bereitliegt (oder schon abgeholt ist).
    function prefetch_is_ready(path,image_job) result(finished)
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: image_job
        logical :: finished

        integer :: found

        finished = .false.
        if (.not. c_associated(worker)) return
        call guard%lock()
        if (find_job(path, found,image_job)) finished = jobs(found)%state == READY .or. jobs(found)%state == TAKEN
        call guard%unlock()
    end function prefetch_is_ready

    ! Das Modell zu path wurde wieder freigegeben: Sein abgeschlossener Auftrag wird vergessen, damit ein neues
    ! Anfordern es wieder liest. Ein Auftrag, der noch läuft oder bereitliegt, bleibt.
    subroutine prefetch_forget(path)
        character(len=*), intent(in) :: path

        integer :: found
        logical :: ignored

        if (.not. c_associated(worker)) return
        call guard%lock()
        if (job_by_path%find(path, found)) then
            if (jobs(found)%state == TAKEN) then
                ignored=job_by_path%remove(path)
                call retire_job(found)
            end if
        end if
        call guard%unlock()
    end subroutine prefetch_forget

    ! Dasselbe für ein Bild (Schlüssel wie image_key): Nach dem Freigeben seiner Textur darf es wieder entpackt
    ! werden; eines, das noch wartet, verfällt.
    subroutine prefetch_forget_image(key)
        character(len=*), intent(in) :: key

        integer :: found,index
        logical :: ignored

        if (.not. c_associated(worker)) return
        call guard%lock()
        if (picture_by_key%find(key, found)) then
            call forget_picture(found)
        end if
        if(find_job(key,index,.true.)) then
            call close_job(index)
            ignored=job_by_path%remove(achar(0)//key)
            call retire_job(index)
        end if
        call guard%unlock()
    end subroutine prefetch_forget_image

    ! Nennt ein entpacktes Bild, das zum fertig gelesenen Modell path gehört und noch auf das Hauptprogramm wartet:
    ! seinen Schlüssel und ob es als Zahlen gilt (Normalen, Rauheit). Falsch, wenn keines wartet. So lässt sich ein
    ! Modell in Stücken hochladen: erst seine Bilder einzeln, dann das Netz.
    function prefetch_waiting_image(path, key, linear,image_job) result(found)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: key
        logical, intent(out) :: linear
        logical, intent(in), optional :: image_job
        logical :: found

        integer :: index, part,picture

        found = .false.
        linear = .false.
        key = ""
        if (job_count == 0) return
        call guard%lock()
        if (find_job(path, index,image_job)) then
            if(jobs(index)%state==READY.and.jobs(index)%image_job) then
                key=image_key(jobs(index)%path,.false.)
                if(picture_by_key%find(key,picture)) found=pictures(picture)%waiting
                if(.not.found) key=""
            end if
            if (jobs(index)%state == READY .and. allocated(jobs(index)%parsed)) then
                if (jobs(index)%ok .and. allocated(jobs(index)%parsed%parts)) then
                    do part = 1, size(jobs(index)%parsed%parts)
                        associate (this => jobs(index)%parsed%parts(part))
                            if (waits(this%texture_path, this%texture_bytes, .false., 3 * part - 2)) then
                                continue
                            else if (waits(this%normal_path, this%normal_bytes, .true., 3 * part - 1)) then
                                linear = .true.
                            else if (this%occlusion_mix) then
                                ! Mischquellen (Oberflächenkarte und eigene Verdeckungskarte) bleiben CPU-Bilder bis
                                ! zum Mischen beim Bau des Modells (read_picture in models.f90); hochgeladen und
                                ! freigegeben müsste der Hauptthread sie dort ein zweites Mal entpacken.
                                continue
                            else if (waits(this%surface_path, this%surface_bytes, .true., 3 * part)) then
                                linear = .true.
                            end if
                        end associate
                        if (len(key) > 0) then
                            found = .true.
                            exit
                        end if
                    end do
                end if
            end if
        end if
        call guard%unlock()

    contains

        ! Ob zu diesem Bild ein entpacktes wartet; dann steht sein Schlüssel in key. slot: Platz in jobs%keys.
        function waits(name, content, as_numbers, slot) result(waiting)
            character(len=:), allocatable, intent(in) :: name
            integer(c_int8_t), allocatable, intent(in) :: content(:)
            logical, intent(in) :: as_numbers
            integer, intent(in) :: slot
            logical :: waiting

            integer :: picture

            waiting = .false.
            if (.not. allocated(name)) return
            if (len(name) == 0) return
            key = ""
            if (allocated(jobs(index)%keys)) then
                if (slot <= size(jobs(index)%keys)) then
                    if (allocated(jobs(index)%keys(slot)%key)) key = jobs(index)%keys(slot)%key
                end if
            end if
            if (len(key) == 0) call picture_key(name, content, as_numbers, key)
            if (picture_by_key%find(key, picture)) waiting = pictures(picture)%waiting
            if (.not. waiting) key = ""
        end function waits

    end function prefetch_waiting_image

    ! Wie viele angeforderte Aufträge noch nicht abgeholt sind.
    function prefetch_pending() result(count)
        integer :: count

        call guard%lock()
        count = open_jobs
        call guard%unlock()
    end function prefetch_pending

    ! Ob der Thread noch Aufträge vor sich hat.
    function prefetch_busy() result(busy)
        logical :: busy

        call guard%lock()
        busy = open_jobs > ready_jobs
        call guard%unlock()
    end function prefetch_busy

    ! Nennt den ältesten bereitliegenden Auftrag; image_job unterscheidet Bild und Modell.
    function prefetch_ready(path,image_job) result(found)
        character(len=:), allocatable, intent(out) :: path
        logical, intent(out), optional :: image_job
        logical :: found
        integer :: index

        if(present(image_job)) image_job=.false.
        found = .false.
        path = ""
        call guard%lock()
        if(reused_jobs) then
            index=oldest_job(0)
            if(index>0) then
                if(jobs(index)%state==READY) then
                    path=jobs(index)%path;found=.true.
                    if(present(image_job)) image_job=jobs(index)%image_job
                end if
            end if
            call guard%unlock()
            return
        end if
        do while (next_ready <= job_count)
            if (jobs(next_ready)%state == READY) then
                if(present(image_job)) image_job=jobs(next_ready)%image_job
                path = jobs(next_ready)%path
                found = .true.
                exit
            end if
            ! Was noch wartet oder gelesen wird, kommt später; nur Abgeholtes wird übersprungen.
            if (jobs(next_ready)%state /= TAKEN.and.jobs(next_ready)%state/=FREE) exit
            next_ready = next_ready + 1
        end do
        call guard%unlock()
    end function prefetch_ready

    ! Nennt den ältesten Auftrag, der noch nicht abgeholt ist, gleich in welchem Zustand; falsch, wenn keiner offen
    ! ist. Anders als prefetch_ready hängt die Antwort nicht davon ab, wie weit der Thread gerade ist: für das
    ! Fertigstellen in festen Schritten (finish_preloads), das in der Folge der Anforderung vorgeht.
    function prefetch_oldest(path,image_job) result(found)
        character(len=:), allocatable, intent(out) :: path
        logical, intent(out), optional :: image_job
        logical :: found
        integer :: index

        if(present(image_job)) image_job=.false.
        found = .false.
        path = ""
        if (job_count == 0) return
        call guard%lock()
        if(reused_jobs) then
            index=oldest_job(0)
            if(index>0) then
                path=jobs(index)%path;found=.true.
                if(present(image_job)) image_job=jobs(index)%image_job
            end if
            call guard%unlock()
            return
        end if
        do while (next_ready <= job_count)
            if (jobs(next_ready)%state /= TAKEN.and.jobs(next_ready)%state/=FREE) then
                if(present(image_job)) image_job=jobs(next_ready)%image_job
                path = jobs(next_ready)%path
                found = .true.
                exit
            end if
            next_ready = next_ready + 1
        end do
        call guard%unlock()
    end function prefetch_oldest

    ! Wartet, bis der Thread das Modell path fertig gelesen hat. Kehrt auch zurück, wenn es dazu nicht kommen kann:
    ! ohne Auftrag, beim Beenden und wenn der Thread am vollen Lager wartet (dann liest der Aufrufer selbst; das
    ! Ergebnis ist dasselbe). Nur für feste Schritte: Dort darf die Uhr bestimmen, wie lange ein Schritt dauert,
    ! aber nicht, was er tut.
    subroutine prefetch_await(path,image_job)
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: image_job

        ! Pause zwischen zwei Blicken auf den Auftrag, in Nanosekunden: kurz, weil kleine Modelle schneller gelesen
        ! sind als eine Millisekunde.
        integer(int64), parameter :: LOOK_PAUSE = 100000_int64
        integer :: index
        logical :: coming

        if (job_count == 0) return
        do
            coming = .false.
            call guard%lock()
            if (find_job(path, index,image_job)) then
                select case (jobs(index)%state)
                case (WORKING)
                    coming = .true.
                case (QUEUED)
                    coming = .not. stopping .and. waiting_bytes < IMAGE_BUDGET .and. ready_jobs < MODEL_BUDGET
                end select
            end if
            call guard%unlock()
            if (.not. coming) exit
            call sdl_delay_ns(int(LOOK_PAUSE, uint64))
        end do
    end subroutine prefetch_await

    ! Holt die gelesene Beschreibung des Modells path ab. Falsch, wenn sie nicht bereitliegt; ein Auftrag dafür ist
    ! dann hinfällig, weil der Aufrufer nun selbst liest. Ebenso, wenn die Datei seit dem Lesen überschrieben wurde: Der
    ! Aufrufer stempelt das Modell mit ihrer jetzigen Kennzahl.
    function prefetch_take_model(path, parsed, ok, error, stale) result(found)
        character(len=*), intent(in) :: path
        type(source_model), allocatable, intent(out) :: parsed
        logical, intent(out), optional :: stale
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        logical :: found

        integer :: index, i

        if (present(stale)) stale = .false.
        found = .false.
        ok = .false.
        error = ""
        if (job_count == 0) return
        call guard%lock()
        if (job_by_path%find(path, index)) then
            if (jobs(index)%state == READY) found = jobs(index)%time == file_time(model_file(path))
            ! Verfallen: Auch Bilder, die ein anderer Auftrag derselben Datei entpackt hat, gelten nicht mehr.
            if (jobs(index)%state == READY .and. .not. found) then
                if (present(stale)) stale = .true.
                do i = 1, job_count
                    if (jobs(i)%state == FREE .or. jobs(i)%image_job .or. .not. allocated(jobs(i)%path)) cycle
                    if (model_file(jobs(i)%path) == model_file(path)) call forget_pictures(i)
                end do
            end if
            if (found) then
                ok = jobs(index)%ok
                error = jobs(index)%error
                call move_alloc(jobs(index)%parsed,parsed)
            end if
            ! Die Bilder dieses Auftrags holt erst der Bau des Modells ab (Mischquellen der Verdeckung warten als
            ! CPU-Bilder); fällt mit ihm der letzte Auftrag, bleiben sie bis prefetch_release_held.
            ! Ein früher behaltener Auftrag, dessen Bau nicht freigab, gibt jetzt frei (nie zwei behaltene).
            call release_held_locked()
            if (found) then
                held_owner = index
                held_sequence = jobs(index)%sequence
            end if
            call close_job(index, keep_owned=found)
        end if
        call guard%unlock()
    end function prefetch_take_model

    ! Nach dem Bau des Modells aus prefetch_take_model: gibt frei, was von dessen Bildern noch wartet, wenn kein
    ! Auftrag mehr offen ist (sonst gilt: bis der letzte endet). Nur Bilder dieses Auftrags.
    subroutine prefetch_release_held()
        if (held_owner == 0) return
        call guard%lock()
        call release_held_locked()
        call guard%unlock()
    end subroutine prefetch_release_held

    ! Wie prefetch_release_held, nur mit guard.
    subroutine release_held_locked()
        integer :: i

        if (held_owner == 0) return
        if (open_jobs == 0) then
            do i = 1, picture_count
                if (pictures(i)%owner /= held_owner .or. pictures(i)%owner_sequence /= held_sequence) cycle
                if (pictures(i)%waiting) call forget_picture(i)
            end do
        end if
        held_owner = 0
    end subroutine release_held_locked

    ! Der Auftrag für path wird nicht mehr gebraucht (das Modell ist geladen).
    subroutine prefetch_discard(path,image_job)
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: image_job

        integer :: index

        call guard%lock()
        if (find_job(path, index,image_job)) call close_job(index)
        call guard%unlock()
    end subroutine prefetch_discard

    ! Verwirft einen offenen Auftrag ohne Hochladen. Die Pfadzuordnung geht sofort verloren: Ein erneutes
    ! Anfordern erhält einen neuen Auftrag. Der Thread darf seinen alten Auftrag danach nicht mehr veröffentlichen.
    subroutine prefetch_cancel(path,image_job)
        character(len=*), intent(in) :: path
        logical, intent(in), optional :: image_job

        integer :: index, picture
        logical :: ignored

        if (.not. c_associated(worker)) return
        call guard%lock()
        if (find_job(path, index,image_job)) then
            if (jobs(index)%state /= TAKEN) then
                cancelled_jobs = cancelled_jobs + 1
                do picture = 1, picture_count
                    if (pictures(picture)%owner == index.and. &
                        pictures(picture)%owner_sequence==jobs(index)%sequence) call forget_picture(picture)
                end do
                call close_job(index)
                if(jobs(index)%image_job) then
                    ignored=job_by_path%remove(achar(0)//path)
                else
                    ignored = job_by_path%remove(path)
                end if
                call retire_job(index)
            end if
        end if
        call guard%unlock()
    end subroutine prefetch_cancel

    ! Vor dem Neuladen geänderter Dateien: Was schon gelesen ist oder gerade gelesen wird, kann aus
    ! der alten Datei stammen. Jeder offene Modellauftrag beginnt deshalb neu, samt seinen Bildern, in der Folge der
    ! Anforderung; eingebettete Bilder abgeholter Aufträge fallen. Der Leser muss seine Datei schon vergessen haben. Alle
    ! offenen, nicht nur die angefangenen: Die Folge darf nicht davon abhängen, wie weit der Thread ist.
    ! restarted nennt ihre Zahl.
    subroutine prefetch_restart(restarted)
        integer, intent(out), optional :: restarted

        type :: restart
            character(len=:), allocatable :: path
            logical :: simplify = .false.
        end type restart

        type(restart), allocatable :: again(:)
        integer(int64) :: last, best
        integer :: i, index_of_job, count
        logical :: ignored

        if (present(restarted)) restarted = 0
        if (.not. c_associated(worker)) return
        call guard%lock()
        allocate (again(job_count))
        count = 0
        last = -1
        do
            index_of_job = 0
            best = huge(best)
            do i = 1, job_count
                if (jobs(i)%state == FREE .or. jobs(i)%state == TAKEN .or. jobs(i)%image_job) cycle
                if (jobs(i)%sequence <= last .or. jobs(i)%sequence >= best) cycle
                best = jobs(i)%sequence
                index_of_job = i
            end do
            if (index_of_job == 0) exit
            last = best
            count = count + 1
            again(count)%path = jobs(index_of_job)%path
            again(count)%simplify = jobs(index_of_job)%simplify
            call forget_pictures(index_of_job)
            call close_job(index_of_job)
            ignored = job_by_path%remove(again(count)%path)
            call retire_job(index_of_job)
        end do
        do i = 1, picture_count
            if (.not. allocated(pictures(i)%key)) cycle
            if (pictures(i)%embedded) call forget_picture(i)
        end do
        call guard%unlock()
        do i = 1, count
            call prefetch_request(again(i)%path, again(i)%simplify)
        end do
        if (present(restarted)) restarted = count
    end subroutine prefetch_restart

    ! Die Bilder eines Auftrags vergessen. Nur mit guard.
    subroutine forget_pictures(owner)
        integer, intent(in) :: owner
        integer :: i

        do i = 1, picture_count
            if (pictures(i)%owner == owner .and. pictures(i)%owner_sequence == jobs(owner)%sequence) call forget_picture(i)
        end do
    end subroutine forget_pictures

    ! Die Datei eines Modellpfads, ohne Detailstufe und #mesh.
    pure function model_file(path) result(file)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: file
        integer :: marker

        file = plain_model_path(path)
        marker = index(file, MESH_MARKER, back=.true.)
        if (marker > 0) file = file(:marker - 1)
    end function model_file

    ! Nur das Hauptprogramm zählt und liest diese Zahl; der Thread entscheidet nie über das Verwerfen.
    function prefetch_cancelled() result(count)
        integer :: count

        count = cancelled_jobs
    end function prefetch_cancelled

    ! Ein Bild seines ursprünglichen Auftrags entfernen, auch wenn es noch entpackt wird. Eine später angelegte
    ! Zuordnung desselben Schlüssels gehört einem anderen Auftrag und darf dabei nicht verschwinden. Nur mit guard.
    subroutine forget_picture(index)
        integer, intent(in) :: index

        integer :: mapped
        logical :: ignored

        if (pictures(index)%waiting) then
            waiting_bytes = waiting_bytes - pictures(index)%image%bytes()
            call pictures(index)%image%release()
            pictures(index)%waiting = .false.
        end if
        if(allocated(pictures(index)%key)) then
            if (picture_by_key%find(pictures(index)%key, mapped)) then
                if (mapped == index) ignored = picture_by_key%remove(pictures(index)%key)
            end if
        end if
        if(.not.pictures(index)%reading) pictures(index)=waiting_image()
    end subroutine forget_picture

    ! Holt das entpackte Bild mit dem Schlüssel key ab (image_key); falsch, wenn keines wartet.
    function prefetch_take_image(key, image) result(found)
        character(len=*), intent(in) :: key
        type(decoded_image), intent(out) :: image
        logical :: found

        integer :: index

        found = .false.
        ! Ohne Blick auf picture_count vor der Sperre: Der Thread erhöht ihn unter ihr.
        if (.not. c_associated(worker)) return
        call guard%lock()
        if (picture_by_key%find(key, index)) then
            if (pictures(index)%waiting) then
                image = pictures(index)%image
                pictures(index)%image = decoded_image()
                pictures(index)%waiting = .false.
                waiting_bytes = waiting_bytes - image%bytes()
                found = .true.
            end if
        end if
        call guard%unlock()
    end function prefetch_take_image

    ! Beendet den Thread und gibt frei, was noch wartet.
    subroutine prefetch_stop()
        integer :: i

        if (.not. c_associated(worker)) return
        call guard%lock()
        stopping = .true.
        call guard%unlock()
        call wait_thread(worker)
        do i = 1, picture_count
            call pictures(i)%image%release()
        end do
        deallocate (jobs, pictures)
        job_by_path = string_map()
        picture_by_key = string_map()
        job_count = 0
        queued_jobs=0;next_sequence=0;reused_jobs=.false.
        picture_count = 0
        next_queued = 1
        next_ready = 1
        open_jobs = 0
        ready_jobs = 0
        waiting_bytes = 0
        call guard%destroy()
        if (cancelled_jobs > 0) print '(a, i0)', "Vorladen: verworfene Aufträge ", cancelled_jobs
        cancelled_jobs = 0
    end subroutine prefetch_stop

    ! Schließt den Auftrag ab, in welchem Zustand er auch ist. Nur mit gehaltener Sperre aufzurufen.
    subroutine close_job(index, keep_owned)
        integer, intent(in) :: index
        logical, intent(in), optional :: keep_owned

        integer :: i
        integer(int64) :: sequence
        logical :: keep

        if (jobs(index)%state == TAKEN.or.jobs(index)%state==FREE) return
        if(jobs(index)%state==QUEUED) queued_jobs=queued_jobs-1
        if (jobs(index)%state == READY) ready_jobs = ready_jobs - 1
        if (allocated(jobs(index)%parsed)) deallocate (jobs(index)%parsed)
        ! Die Schlüssel braucht nur prefetch_waiting_image, solange parsed bereitliegt.
        if (allocated(jobs(index)%keys)) deallocate (jobs(index)%keys)
        jobs(index)%state = TAKEN
        open_jobs = open_jobs - 1
        keep = .false.
        if (present(keep_owned)) keep = keep_owned
        sequence = jobs(index)%sequence
        ! Mit dem letzten Auftrag verfällt, was an Bildern liegen blieb (das Hauptprogramm hatte sie schon selbst
        ! entpackt, während der Thread noch daran saß); mit keep_owned nicht die dieses Auftrags (prefetch_take_model).
        if (open_jobs == 0) then
            do i = 1, picture_count
                if (keep .and. pictures(i)%owner == index .and. pictures(i)%owner_sequence == sequence) cycle
                if (pictures(i)%waiting) then
                    waiting_bytes = waiting_bytes - pictures(i)%image%bytes()
                    call pictures(i)%image%release()
                end if
                pictures(i)%waiting = .false.
            end do
            if (.not. keep) waiting_bytes = 0
        end if
    end subroutine close_job

    ! Der Thread: nimmt den nächsten wartenden Auftrag, liest die Datei, entpackt die Bilder ihrer Materialien und
    ! legt alles bereit. Ohne Arbeit oder bei vollem Lager wartet er kurz.
    function read_ahead(data) bind(c) result(status)
        type(c_ptr), value :: data
        integer(c_int) :: status

        type(source_model), allocatable :: parsed
        type(picture_name), allocatable :: names(:)
        integer(c_int8_t), allocatable :: no_content(:)
        character(len=:), allocatable :: path, error, file
        integer :: index, part
        integer(int64) :: sequence, time
        logical :: ok, quit, idle, simplify, wanted,image_only,collision,fast_collision
        real(c_float) :: collision_transform(4,4)
        integer :: idle_passes

        status = 0
        idle_passes = 0
        do
            index = 0
            call guard%lock()
            quit = stopping
            if (.not. quit .and. waiting_bytes < IMAGE_BUDGET .and. ready_jobs < MODEL_BUDGET) then
                if(reused_jobs) then
                    index=oldest_job(QUEUED)
                else
                    do while(next_queued<=job_count)
                        if(jobs(next_queued)%state==QUEUED) then
                            index=next_queued;next_queued=next_queued+1;exit
                        end if
                        next_queued=next_queued+1
                    end do
                end if
                if(index>0) then
                    jobs(index)%state=WORKING;jobs(index)%reading=.true.
                    queued_jobs=queued_jobs-1
                    path=jobs(index)%path;sequence=jobs(index)%sequence
                    ! Unter guard wie im Hauptprogramm (prefetch_take_model): model_file ruft plain_model_path.
                    file=model_file(path)
                    simplify=jobs(index)%simplify;image_only=jobs(index)%image_job
                    collision=jobs(index)%collision;fast_collision=jobs(index)%fast_collision
                    collision_transform=jobs(index)%collision_transform
                end if
            end if
            idle=queued_jobs==0
            call guard%unlock()
            if (quit) exit
            if (index == 0) then
                ! Nichts mehr zu tun: Die Lader halten die zuletzt gelesene Datei im Speicher; das kann weg, wenn
                ! eine Weile nichts mehr daraus gelesen wurde (nachgesehen etwa zweimal je Sekunde).
                idle_passes = merge(idle_passes + 1, 0, idle)
                if (idle .and. mod(idle_passes, IDLE_LOOK) == 0) call forget_model_files(KEEP_SECONDS)
                call sdl_delay(int(IDLE_PAUSE, uint32))
                cycle
            end if

            time = -1
            if(image_only) then
                error=""
                call prepare_picture(path,no_content,.false.,index,sequence,ok)
                if(.not.ok) error="Bild ließ sich nicht lesen: "//path
            else
                allocate (parsed)
                time = file_time(file)
                ok = load_model_file(path, parsed, error)
                call guard%lock()
                wanted = jobs(index)%state == WORKING.and.jobs(index)%sequence==sequence
                call guard%unlock()
                if (ok .and. wanted) then
                    allocate (names(3 * size(parsed%parts)))
                    do part = 1, size(parsed%parts)
                        associate (this => parsed%parts(part))
                            call prepare_picture(this%texture_path, this%texture_bytes, .false., index,sequence, &
                                                 picked=names(3 * part - 2)%key)
                            call prepare_picture(this%normal_path, this%normal_bytes, .true., index,sequence, &
                                                 picked=names(3 * part - 1)%key)
                            call prepare_picture(this%surface_path, this%surface_bytes, .true., index,sequence, &
                                                 picked=names(3 * part)%key)
                            ! Verdeckungskarte der Datei (occlusionTexture): Sie wird beim Laden in die
                            ! Oberflächenkarte gemischt; entpackt wird sie im Hintergrund wie die anderen Karten und
                            ! wartet als CPU-Bild auf das Mischen (prefetch_waiting_image nennt sie nicht).
                            call prepare_picture(this%occlusion_path, this%occlusion_bytes, .true., index,sequence)
                        end associate
                    end do
                    ! Die Detailstufen: reine Rechnung über das gelesene Netz, ohne Zustand außerhalb von parsed.
                    call guard%lock()
                    wanted = jobs(index)%state == WORKING.and.jobs(index)%sequence==sequence
                    call guard%unlock()
                    ! Ein Modell ohne Dreiecke (etwa eine Animationsbibliothek) hat nichts zu ordnen oder zu vereinfachen.
                    if(collision.and.wanted.and..not.allocated(parsed%skeleton).and.size(parsed%mesh%indices)>0) then
                        allocate(parsed%collision_tree)
                        call parsed%collision_tree%prepare(parsed%mesh%vertices(1:3,:),parsed%mesh%indices, &
                            collision_transform,fast_collision)
                    end if
                    if (simplify .and. wanted .and. size(parsed%mesh%indices) > 0) call build_model_lods(parsed)
                end if

            end if
            call guard%lock()
            ! Hat das Hauptprogramm das Modell inzwischen selbst gelesen, ist der Auftrag schon abgeschlossen.
            if (jobs(index)%state == WORKING.and.jobs(index)%sequence==sequence) then
                jobs(index)%state = READY
                jobs(index)%time = time
                jobs(index)%ok = ok
                jobs(index)%error = error
                if(allocated(parsed)) call move_alloc(parsed, jobs(index)%parsed)
                if(allocated(names)) call move_alloc(names, jobs(index)%keys)
                ready_jobs = ready_jobs + 1
            end if
            jobs(index)%reading=.false.
            call retire_job(index)
            call guard%unlock()
            if (allocated(parsed)) deallocate (parsed)
            if (allocated(names)) deallocate (names)
        end do
        if (c_associated(data)) status = 0
    end function read_ahead

    ! Entpackt das Bild eines Materials, wenn das noch niemand getan hat, und legt es bereit. name ist der Pfad der
    ! Datei oder, mit content, der Name eines eingebetteten Bilds; ohne beides gibt es kein Bild. Eingebettete führt der
    ! Schlüssel nach Inhalt (picture_key), wie textures%get_embedded sie sucht; picked nennt ihn.
    subroutine prepare_picture(name, content, linear, owner,sequence, valid_image, picked)
        character(len=:), allocatable, intent(in) :: name
        integer(c_int8_t), allocatable, intent(in) :: content(:)
        logical, intent(in) :: linear
        integer, intent(in) :: owner
        integer(int64), intent(in) :: sequence
        logical, intent(out), optional :: valid_image
        character(len=:), allocatable, intent(out), optional :: picked

        type(waiting_image), allocatable :: larger(:)
        type(decoded_image) :: image
        character(len=:), allocatable :: key
        integer :: index,i,found,mapped
        logical :: held, observe

        if(present(valid_image)) valid_image=.false.
        if (.not. allocated(name)) return
        if (len(name) == 0) return
        call picture_key(name, content, linear, key)
        if (present(picked)) picked = key
        call guard%lock()
        if (jobs(owner)%state /= WORKING.or.jobs(owner)%sequence/=sequence) then
            call guard%unlock()
            return
        end if
        if (picture_by_key%find(key, index)) then
            if(present(valid_image)) then
                valid_image=pictures(index)%valid
            end if
            call guard%unlock()
            return
        end if
        ! Keine Historie leerer Bildplätze: nur tatsächlich gehaltene Marker und laufende Decoder.
        index=0
        do i=1,picture_count
            if(reusable_picture(i)) then
                index=i;exit
            end if
        end do
        if(index==0) then
            if (picture_count == size(pictures)) then
                allocate (larger(2 * size(pictures)))
                larger(:picture_count) = pictures(:picture_count)
                call move_alloc(larger, pictures)
            end if
            picture_count=picture_count+1;index=picture_count
        end if
        pictures(index)=waiting_image()
        pictures(index)%embedded = allocated(content)
        pictures(index)%key=key;pictures(index)%owner=owner
        pictures(index)%owner_sequence=sequence;pictures(index)%reading=.true.
        call picture_by_key%set(key, index)
        observe=jobs(owner)%observe
        call guard%unlock()
        if (allocated(content)) then
            image = decode_bytes(name, content)
        else if(observe) then
            image = decode_file(name,worker_image)
        else
            image = decode_file(name)
        end if
        call guard%lock()
        pictures(index)%decoded=.true.
        call guard%unlock()
        do
            call guard%lock()
            held=decoding_held.and..not.stopping
            call guard%unlock()
            if(.not.held) exit
            call sdl_delay(1_uint32)
        end do

        if(present(valid_image)) valid_image=image%valid()
        call guard%lock()
        pictures(index)%reading=.false.
        ! Veröffentlicht wird nur, solange der Platz noch diesem Schlüssel zugeordnet ist: Hat das Hauptprogramm das
        ! Bild während des Entpackens vergessen (prefetch_forget_image, forget_picture), fände es niemand mehr, und
        ! seine Bytes hielten das Lager voll, bis der letzte Auftrag endet. Dann frei geben und den Platz räumen.
        mapped=0
        if(picture_by_key%find(key,found)) mapped=found
        if (jobs(owner)%state == WORKING.and.jobs(owner)%sequence==sequence.and.mapped==index) then
            pictures(index)%valid=image%valid()
            pictures(index)%image = image
            pictures(index)%waiting = .true.
            waiting_bytes = waiting_bytes + image%bytes()
        else
            call image%release()
            call forget_picture(index)
        end if
        call guard%unlock()
    end subroutine prepare_picture

    ! Schlüssel eines Bilds: eingebettete (mit content) nach Name und Inhalt (embedded_name), sonst nach Pfad.
    ! Unterprogramm mit den Unterprogrammen aus images.f90: Hauptprogramm (waits, unter guard) und Thread
    ! (prepare_picture, ohne Sperre, hasht eingebettete Bytes) rufen es zugleich; Funktionen mit deferred-length
    ! character als Ergebnis hätten hier statische Längen je Aufrufstelle (threads.f90, text_lock).
    subroutine picture_key(name, content, linear, key)
        character(len=*), intent(in) :: name
        integer(c_int8_t), allocatable, intent(in), target :: content(:)
        logical, intent(in) :: linear
        character(len=:), allocatable, intent(out) :: key

        character(len=:), allocatable :: plain

        if (allocated(content)) then
            call embedded_name_into(name, content, plain)
            call image_key_into(plain, linear, key)
        else
            call image_key_into(name, linear, key)
        end if
    end subroutine picture_key

end module prefetch
