! Area: gui
! Ausrechenbare Fälle und feste Zufallsfolge: Teilbaum-Neuberechnung gegen vollständig neues Layout.
program ui_layout_check
    use, intrinsic :: iso_c_binding, only: c_float, c_null_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: elements
    use :: ui_layout_data
    use :: ui_layout
    use :: ui_style_data, only: STYLE_FONT, STYLE_SIZE, STYLE_PADDING
    use :: ui_text_layout
    use :: type_faces, only: type_face, pair_key
    use :: ui_draw, only: ui_draw_list, STAT_REBUILT, STAT_PATCHED
    use :: ui_shapes, only: UI_FLOATS
    implicit none
    type(element_store) :: tree, full
    type(type_face) :: none(0), faces(1)
    type(layout_text) :: text
    type(ui_draw_list) :: draw
    real(c_float) :: height, offset(2), clip(4), before(UI_FLOATS), after(UI_FLOATS)
    integer :: r,a,b,c,h,i,j,branch(8),leaf(8,5),slot,handle,first,room,count,runs,failures
    integer(int64) :: seed
    logical :: ok
    failures=0
    call tree%init(256)

    r=add(0,LAYOUT_LINE)
    tree%rect(:,r)=[0.,0.,400.,100.]
    a=add(r,LAYOUT_FREE)
    b=add(r,LAYOUT_FREE)
    tree%layout%grow(a)=1
    tree%layout%grow(b)=1
    tree%layout%maximum(1,a)=50
    call update()
    call rect(a,[0.,0.,50.,100.],'Wachsen bis Maximum')
    call rect(b,[50.,0.,350.,100.],'Rest nach Erreichen des Maximums')
    call tree%remove(tree%handle_of(r))

    r=add(0,LAYOUT_STACK)
    tree%rect(:,r)=[0.,0.,200.,100.]
    tree%layout%padding(:,r)=10
    a=add(r,LAYOUT_FREE)
    tree%layout%fixed(:,a)=[40.,40.]
    tree%layout%align(:,a)=[ALIGN_END,ALIGN_CENTER]
    call update()
    call rect(a,[150.,30.,40.,40.],'Stapel mit Innenrand und Ausrichtung')
    tree%layout%mode(r)=LAYOUT_ANCHOR
    tree%layout%anchor(:,a)=[0.5,1.]
    tree%layout%offset(:,a)=[-5.,0.]
    call update()
    call rect(a,[75.,50.,40.,40.],'Anker und Versatz')
    call tree%remove(tree%handle_of(r))

    r=add(0,LAYOUT_LINE)
    tree%layout%direction(r)=2
    tree%rect(:,r)=[0.,0.,200.,300.]
    a=add(r,LAYOUT_LINE)
    tree%layout%wrap(a)=.true.
    tree%layout%gap(:,a)=10
    do i=1,5
        b=add(a,LAYOUT_FREE)
        tree%layout%fixed(:,b)=[60.,20.]
    end do
    c=add(r,LAYOUT_FREE)
    tree%layout%grow(c)=1
    call update()
    call rect(a,[0.,0.,200.,50.],'Höhe zur Breite durch eine Spalte')
    call rect(b,[70.,30.,60.,20.],'Umbruch der letzten Zelle')
    call rect(c,[0.,50.,200.,250.],'Rest unter dem Umbruch')
    call tree%remove(tree%handle_of(r))

    r=add(0,LAYOUT_LINE)
    tree%rect(:,r)=[0.,0.,100.,80.]
    a=add(r,LAYOUT_LINE)
    tree%layout%wrap(a)=.true.
    do i=1,3
        b=add(a,LAYOUT_FREE)
        tree%layout%fixed(:,b)=[40.,10.]
    end do
    c=add(r,LAYOUT_FREE)
    tree%layout%fixed(:,c)=[40.,10.]
    call update()
    call rect(a,[0.,0.,60.,80.],'Schrumpfen nur im vorhandenen Spielraum')
    call rect(b,[0.,20.,40.,10.],'Umbruch nach Schrumpfung')
    call tree%remove(tree%handle_of(r))

    r=add(0,LAYOUT_GRID)
    tree%rect(:,r)=[0.,0.,320.,100.]
    tree%layout%padding(:,r)=10
    tree%layout%gap(:,r)=20
    call layout_column(tree,r,0,0,2.0_c_float)
    call layout_column(tree,r,2,2,3.0_c_float)
    a=add(r,LAYOUT_FREE)
    b=add(r,LAYOUT_FREE)
    tree%layout%fixed(2,a)=10
    tree%layout%fixed(2,b)=10
    call update()
    call rect(a,[10.,10.,70.,10.],'Gitter erster Anteil')
    call rect(b,[100.,10.,210.,10.],'Gitter dreifacher Anteil')
    call layout_column(tree,r,1,0,60.0_c_float)
    call layout_column(tree,r,2,1,0.0_c_float)
    tree%layout%fixed(1,b)=80
    call update()
    call rect(a,[10.,10.,60.,10.],'Feste Gitterspalte')
    call rect(b,[90.,10.,80.,10.],'Passende Gitterspalte')
    call tree%remove(tree%handle_of(r))

    ! Auch die Spaltenrichtung darf in weitere Spalten umbrechen.
    r=add(0,LAYOUT_LINE)
    tree%layout%direction(r)=2
    tree%layout%wrap(r)=.true.
    tree%layout%gap(:,r)=[5.,10.]
    tree%rect(:,r)=[0.,0.,100.,60.]
    do i=1,3
        a=add(r,LAYOUT_FREE)
        tree%layout%fixed(:,a)=[20.,25.]
    end do
    call update()
    call rect(a,[25.,0.,20.,25.],'Spaltenumbruch')
    call tree%remove(tree%handle_of(r))

    r=add(0,LAYOUT_LINE)
    tree%layout%direction(r)=2
    tree%layout%wrap(r)=.true.
    tree%rect(:,r)=[0.,0.,200.,100.]
    a=add(r,LAYOUT_STACK)
    b=add(a,LAYOUT_FREE)
    tree%layout%minimum(:,b)=[20.,10.]
    c=add(r,LAYOUT_FREE)
    tree%layout%fixed(:,c)=[80.,10.]
    call update()
    call rect(a,[0.,0.,80.,10.],'Spaltenumbruch füllt die Spaltenbreite')
    call rect(b,[0.,0.,80.,10.],'Inneres Layout nach Querfüllen neu berechnet')
    call tree%remove(tree%handle_of(r))

    ! UTF-8, Leerzeilen, lange Wörter und reale Unterschneidung in einer selbst definierten Bitmapschrift.
    text%source='AA BB'//new_line('a')//new_line('a')//'Überlang'
    call text_measure(text,0,10.0_c_float,none)
    call check(abs(text%intrinsic(1)-40.)<1e-4,'UTF-8 wird nach Zeichen gemessen')
    call text_fit(text,0,10.0_c_float,none,15.0_c_float,.true.,height)
    call check(abs(height-40.)<1e-4,'Wortumbruch und explizite Leerzeile')
    call check(text%shown=='AA'//new_line('a')//'BB'//new_line('a')//new_line('a')//'Überlang', &
               'Umbruch erhält lange Wörter')
    allocate(faces(1)%codes(3),faces(1)%glyphs(3),faces(1)%kern_pairs(1),faces(1)%kern_shifts(1))
    faces(1)%codes=[32,65,86]
    faces(1)%glyphs%advance=1
    faces(1)%kern_pairs=[pair_key(65,86)]
    faces(1)%kern_shifts=-0.25
    faces(1)%line=1.25
    call check(abs(text_width('AV',1,20.0_c_float,faces)-35.)<1e-4,'Bitmap-Unterschneidung')
    text=layout_text()
    text%source='AV AV'
    call text_fit(text,1,20.0_c_float,faces,35.0_c_float,.true.,height)
    call check(abs(height-45.)<1e-4,'Zeilenabstand der Schrift')
    call check(text%shown=='AV'//new_line('a')//'AV','Umbruch benutzt Bitmap-Unterschneidung')

    r=add(0,LAYOUT_LINE)
    tree%rect(:,r)=[0.,0.,100.,200.]
    tree%layout%direction(r)=2
    a=add(r,LAYOUT_STACK)
    h=tree%create(tree%handle_of(a),ELEMENT_TEXT,OWNER_WORLD)
    b=tree%resolve(h)
    tree%layout%text(b)%source='AAAA BBBB CCCC'
    tree%layout%size(b)=10
    tree%layout%wrap(b)=.true.
    tree%layout%fixed(1,a)=25
    tree%layout%align(1,a)=ALIGN_START
    call update()
    call rect(a,[0.,0.,25.,30.],'Text-Höhe durch Stapel und Spalte')
    call rect(b,[0.,0.,25.,30.],'Text bekommt die umbrochene Höhe')
    call tree%remove(tree%handle_of(r))

    ! Schrift und Größe getrennt setzen: eine fehlende Angabe bleibt stehen, und der Vermerk layout_set hindert die
    ! Vorgabe der Rolle daran, einen ausdrücklichen Wert später zu überschreiben.
    r=add(0,LAYOUT_STACK)
    tree%rect(:,r)=[0.,0.,100.,100.]
    h=tree%create(tree%handle_of(r),ELEMENT_TEXT,OWNER_WORLD)
    a=tree%resolve(h)
    call layout_property(tree,a,16,3.0_c_float,11.0_c_float,0.0_c_float,0.0_c_float)
    call check(tree%layout%font(a)==3 .and. abs(tree%layout%size(a)-11.)<1e-4,'Schrift und Größe gesetzt')
    call layout_property(tree,a,16,-1.0_c_float,20.0_c_float,0.0_c_float,0.0_c_float)
    call check(tree%layout%font(a)==3 .and. abs(tree%layout%size(a)-20.)<1e-4,'Größe ohne Schrift behält die Schrift')
    call layout_property(tree,a,16,5.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float)
    call check(tree%layout%font(a)==5 .and. abs(tree%layout%size(a)-20.)<1e-4,'Schrift ohne Größe behält die Größe')
    call check(iand(tree%style%layout_set(a),ibset(0,STYLE_FONT))/=0 .and. &
               iand(tree%style%layout_set(a),ibset(0,STYLE_SIZE))/=0,'Ausdrückliche Schrift und Größe vermerkt')
    call layout_property(tree,a,6,2.0_c_float,3.0_c_float,4.0_c_float,5.0_c_float)
    call check(iand(tree%style%layout_set(a),ibset(0,STYLE_PADDING))/=0,'Ausdrücklicher Innenabstand vermerkt')
    call tree%remove(tree%handle_of(r))

    ! Zwei verschachtelte Scroll-Bereiche: Inhalt bleibt geometrisch stehen, nur Abschnittsdaten wechseln.
    r=add(0,LAYOUT_SCROLL)
    tree%rect(:,r)=[10.,20.,100.,80.]
    a=add(r,LAYOUT_SCROLL)
    tree%layout%fixed(:,a)=[200.,160.]
    b=add(a,LAYOUT_FREE)
    tree%layout%fixed(:,b)=[300.,240.]
    call set_layout_scroll(tree,r,30.0_c_float,40.0_c_float)
    call update()
    call check(all(abs(tree%layout%scroll(:,r)-[30.,40.])<1e-4),'Scrollwunsch vor erstem Layout bleibt erhalten')
    call set_layout_scroll(tree,r,30.0_c_float,40.0_c_float)
    call set_layout_scroll(tree,a,10.0_c_float,20.0_c_float)
    call layout_transform(tree,a,offset,clip)
    call check(all(abs(offset-[-40.,-60.])<1e-4),'Verschachtelter Bildlauf addiert sich')
    call check(all(abs(clip-[10.,20.,110.,100.])<1e-4),'Schnitt verschachtelter Rollbereiche')
    call rect(b,[10.,20.,300.,240.],'Rollen verändert gespeicherte Rechtecke nicht')
    call tree%remove(tree%handle_of(r))

    ! Feste Inseln unter einer freien Wurzel. Der Vollweg muss unabhängig von den alten Maßen dasselbe liefern.
    r=add(0,LAYOUT_FREE)
    tree%rect(:,r)=[0.,0.,800.,600.]
    do i=1,8
        a=add(r,LAYOUT_LINE)
        branch(i)=a
        tree%layout%fixed(:,a)=[200.,100.]
        tree%rect(:,a)=[real(i*20),real(i*30),200.,100.]
        do j=1,5
            b=add(a,LAYOUT_FREE)
            leaf(i,j)=b
            tree%layout%minimum(:,b)=[5.,5.]
            tree%layout%grow(b)=real(j)
        end do
    end do
    call update()
    seed=173
    do i=1,1000
        j=1+random(8)
        a=leaf(j,1+random(5))
        select case(mod(i,4))
        case(0)
            tree%layout%minimum(1,a)=real(random(30))
        case(1)
            tree%layout%grow(a)=real(random(5))
        case(2)
            tree%layout%maximum(1,a)=real(30+random(100))
        case(3)
            tree%layout%hidden(a)=random(2)==1
        end select
        call tree%invalidate(a)
        call layout_update(tree,none)
        call check(tree%layout%visited==6,'Teilbaumgrenze besucht genau sechs Knoten')
        full=tree
        call full%invalidate(r)
        call layout_update(full,none)
        do slot=1,tree%used
            if (.not. tree%alive(slot)) cycle
            call check(all(abs(tree%rect(:,slot)-full%rect(:,slot))<1e-4),'Teilbaum neu gleich ganz neu')
        end do
    end do
    call layout_update(tree,none)
    call check(tree%layout%visited==0,'Ruhe ohne Layoutdurchgang')
    ! Strukturänderungen müssen auch alte Eltern neu messen und Abschnittszugehörigkeit nachführen.
    ok=tree%reparent(tree%handle_of(leaf(1,1)),tree%handle_of(branch(2)),-1)
    call check(ok,'Umhängen zwischen Layoutinseln')
    call layout_update(tree,none)
    full=tree
    call full%invalidate(r)
    call layout_update(full,none)
    call check(all(abs(tree%rect-full%rect)<1e-4),'Umhängen gegen Vollweg')

    ! Zeichenliste: tatsächliche Exemplare bleiben beim Bildlauf bytegleich.
    handle=draw%elements%create(-1,ELEMENT_FREE,OWNER_WORLD)
    r=draw%elements%resolve(handle)
    draw%elements%layout%mode(r)=LAYOUT_SCROLL
    draw%elements%layout%enabled(r)=.true.
    draw%elements%rect(:,r)=[10.,20.,100.,80.]
    h=draw%elements%create(handle,ELEMENT_BOX,OWNER_WORLD)
    a=draw%elements%resolve(h)
    draw%elements%layout%fixed(:,a)=[200.,160.]
    h=draw%create_box(0.0_c_float,0.0_c_float,200.0_c_float,160.0_c_float)
    draw%elements%visual(a)=h
    call draw%settle(none,c_null_ptr)
    slot=draw%box_slot(h)
    call draw%section_range(slot,0,first,room,count,runs)
    before=draw%instance_values(first)
    call set_layout_scroll(draw%elements,r,30.0_c_float,40.0_c_float)
    call draw%settle(none,c_null_ptr)
    after=draw%instance_values(first)
    call check(all(before==after),'Bildlauf lässt Exemplar unverändert')
    call check(draw%stat(STAT_REBUILT)==0 .and. draw%stat(STAT_PATCHED)==0,'Bildlauf ohne Neuaufnahme oder Patch')

    if(failures/=0) then
        print '(a,i0)', 'ui_layout_check: Fehler ',failures
        stop 1
    end if
    print '(a)', 'ui_layout_check: alle Prüfungen bestanden'
contains
    integer function add(parent,mode) result(s)
        integer, intent(in) :: parent,mode
        integer :: parent_handle,new_handle
        parent_handle=-1
        if(parent/=0) parent_handle=tree%handle_of(parent)
        new_handle=tree%create(parent_handle,ELEMENT_FREE,OWNER_WORLD)
        s=tree%resolve(new_handle)
        if(s==0) error stop 'Kein Platz im Modultest'
        tree%layout%mode(s)=mode
        tree%layout%enabled(s)=.true.
    end function
    subroutine update()
        call tree%invalidate(r)
        call layout_update(tree,none)
    end subroutine
    subroutine check(condition,message)
        logical, intent(in) :: condition
        character(*), intent(in) :: message
        if(condition) return
        failures=failures+1
        if(failures<=16) print '(2a)', 'FEHLER: ',message
    end subroutine
    subroutine rect(s,wanted,message)
        integer, intent(in) :: s
        real(c_float), intent(in) :: wanted(4)
        character(*), intent(in) :: message
        call check(all(abs(tree%rect(:,s)-wanted)<1e-4),message)
    end subroutine
    integer function random(limit) result(value)
        integer, intent(in) :: limit
        seed=mod(seed*48271_int64,2147483647_int64)
        value=int(mod(seed,int(limit,int64)))
    end function
end program
