! Area: materials
! Holzkern ohne GPU: Rezeptvertrag, Schlüssel ohne Holz unverändert, Ringradien analytisch, Kachelränder,
! Scheibe im Rahmen, Ast-Minimum stetig, geteilte Kanäle, Startwert, 1/4 Threads und eine Prüfsumme zum Vergleich
! zwischen debug, release und sanitize: Argumente `write datei` (debug) und `compare datei` (andere Profile); ohne
! Argument nur die Prüfungen.
program procedural_wood_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: procedural_recipe
    use :: procedural_maps
    use :: procedural_wood
    use :: parallel, only: set_thread_count
    implicit none
    type(texture_recipe) :: flat, quarter, disc, plain, bad, pair, single
    type(texture_maps) :: maps
    real(c_float), allocatable :: one(:,:), four(:,:), again(:,:)
    real(c_float) :: a(7), b(7), u, v, previous, step, radius
    character(len=:), allocatable :: key
    integer :: failures, i, j, k, channel
    integer(int64) :: digest
    logical :: ok
    character(len=512) :: mode, path
    character(len=8) :: expected
    integer :: unit, status
    failures=0

    ! Vertrag: Holzknoten brauchen einen Kanal, keine Verweise und gültige Holzwerte; andere Knoten keinen Kanal.
    flat=wood_recipe(WOOD_GRAIN,32,4,0,WOOD_TONE)
    call check('Holzrezept mit Vorgaben gültig',valid_recipe(flat))
    bad=flat; bad%nodes(1)%channel=0
    call check('Holzknoten ohne Kanal abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%nodes(1)%channel=WOOD_CHANNELS+1
    call check('unbekannter Holzkanal abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%nodes(1)%mode=2
    call check('unbekannter Schnitt abgewiesen',.not.valid_recipe(bad))
    bad=wood_recipe(WOOD_END,16,4,1,WOOD_TONE)
    call check('Stirnholz ohne Schnitt',.not.valid_recipe(bad))
    bad=flat; bad%count=2; bad%nodes(2)=bad%nodes(1); bad%nodes(2)%a=1
    call check('Holzknoten ohne Verweise',.not.valid_recipe(bad))
    bad=flat; bad%wood(W_LATE)=0.95_c_float
    call check('Holzwert außerhalb abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%wood(W_DECAY)=1.01_c_float
    call check('Fäule über 1 abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%wood(W_EDGE)=0.3_c_float
    call check('Kantenbruch über 0,25 abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%wood(W_CHECKS)=-0.1_c_float
    call check('Schwindrisse unter 0 abgewiesen',.not.valid_recipe(bad))
    bad=flat; bad%wood(W_KNOT_SIZE)=ieee_value(1.0_c_float,ieee_quiet_nan)
    call check('NaN im Holzblock abgewiesen',.not.valid_recipe(bad))
    plain=base_recipe()
    plain%nodes(1)%kind=2
    bad=plain; bad%nodes(1)%channel=1
    call check('Kanal an anderem Knoten abgewiesen',.not.valid_recipe(bad))
    bad=plain; bad%wood(W_LATE)=0.95_c_float
    call check('Holzblock ohne Holzknoten wirkungslos',valid_recipe(bad))

    ! Additiv: Ohne Holzknoten bleiben Schlüssel und Werte gleich, gleich was im Holzblock steht.
    key=recipe_key(plain,64,64)
    bad=plain; bad%wood(W_PITH)=99; bad%wood(W_CRACKS)=1
    call check('Schlüssel ohne Holz unverändert',key==recipe_key(bad,64,64))
    call check('alter Schlüssel ohne Holzteil',index(key,'wood2:')==0)
    call evaluate_recipe(plain,[0.3_c_float,0.7_c_float,0.0_c_float],2,a)
    call evaluate_recipe(bad,[0.3_c_float,0.7_c_float,0.0_c_float],2,b)
    call check('Werte ohne Holz unverändert',all(a==b))
    key=recipe_key(flat,64,64)
    bad=flat; bad%wood(W_PITH)=nearest(flat%wood(W_PITH),1.0_c_float)
    call check('benachbarte Holzbits im Schlüssel',key/=recipe_key(bad,64,64))
    bad=flat; bad%nodes(1)%channel=WOOD_HEIGHT
    call check('Kanal im Schlüssel',key/=recipe_key(bad,64,64))
    call check('Holzschlüssel der Fassung 2',index(key,'wood2:')>0)
    bad=flat; bad%wood(W_CHECKS)=0.5_c_float
    call check('Schwindrisse im Schlüssel',key/=recipe_key(bad,64,64))

    ! Ringradien im stehenden Schnitt: ohne Streuung, Welle und Unruhe liegt Ring k bei u=(k-Markabstand)/Ringe.
    quarter=wood_recipe(WOOD_GRAIN,16,4,1,WOOD_DENSITY)
    quarter%wood(W_SWEEP)=0; quarter%wood(W_PITH)=5; quarter%wood(W_RAYS)=0
    quarter%nodes(1)%warp=0; quarter%nodes(1)%jitter=0
    do k=6,20
        do j=0,3
            v=0.1_c_float+0.25_c_float*real(j,c_float)
            call check('Frühholz nach der Ringgrenze',density(quarter,(real(k-5,c_float)+0.1_c_float)/16,v)<0.15_c_float)
            call check('Spätholz vor der Ringgrenze',density(quarter,(real(k-5,c_float)+0.85_c_float)/16,v)>0.95_c_float)
        end do
    end do
    ! Stirnholz: ohne Wachstumskurve Ring k bei r=0,05·k (10 Ringe, Scheibe 0,5), mit growth bei G(k)/G(10).
    disc=wood_recipe(WOOD_END,10,4,0,WOOD_DENSITY)
    disc%wood([W_GROWTH,W_BARK,W_ECCENTRIC,W_RAYS])=0
    disc%nodes(1)%warp=0; disc%nodes(1)%jitter=0
    do k=1,9
        call check('Stirnholz: Frühholz außen am Ring',density(disc,0.5_c_float+0.05_c_float*(k+0.1_c_float),0.5_c_float) &
            <0.15_c_float)
        call check('Stirnholz: Spätholz innen am Ring',density(disc,0.5_c_float,0.5_c_float-0.05_c_float*(k-0.15_c_float)) &
            >0.95_c_float)
    end do
    disc%wood(W_GROWTH)=2
    do k=1,9
        radius=0.5_c_float*growth_curve(real(k,c_float)+0.1_c_float)/growth_curve(10.0_c_float)
        call check('Wachstumskurve: Frühholz',density(disc,0.5_c_float+radius,0.5_c_float)<0.15_c_float)
        radius=0.5_c_float*growth_curve(real(k,c_float)-0.15_c_float)/growth_curve(10.0_c_float)
        call check('Wachstumskurve: Spätholz',density(disc,0.5_c_float-radius,0.5_c_float)>0.95_c_float)
    end do

    ! Scheibe im Rahmen: außerhalb des Kreises alles null (Zone wie Rinde), innen Holz, am Rand Rinde.
    disc=wood_recipe(WOOD_END,24,4,0,WOOD_TONE)
    disc%wood(W_CRACKS)=0.6_c_float; disc%wood(W_HEART)=12; disc%wood(W_RAYS)=0.6_c_float
    disc%wood(W_DECAY)=0.8_c_float; disc%wood(W_CHECKS)=0.7_c_float
    ok=.true.
    do channel=1,WOOD_CHANNELS
        disc%nodes(1)%channel=channel
        do j=0,63
            do i=0,63
                u=(real(i,c_float)+0.5_c_float)/64; v=(real(j,c_float)+0.5_c_float)/64
                if(norm2([u,v]-0.5_c_float)<0.5_c_float) cycle
                call evaluate_recipe(disc,[u,v,0.0_c_float],2,a)
                if(channel==WOOD_ZONE) then
                    ok=ok.and.a(4)==1
                else
                    ok=ok.and.a(4)==0
                end if
            end do
        end do
    end do
    call check('außerhalb der Scheibe nichts',ok)
    disc%nodes(1)%channel=WOOD_ZONE
    call check('Rinde am Rand',density(disc,0.5_c_float,0.997_c_float)==1)
    disc%nodes(1)%channel=WOOD_TONE
    call check('Holz in der Scheibe',density(disc,0.55_c_float,0.6_c_float)>0)

    ! Kachelränder im Längsholz: alle Kanäle an u=0/1 und v=0/1 gleich (Äste, Strahlen, Risse, Welle, Streuung;
    ! k=2: Fäule mit Würfelbruch, Schwindrisse und gebrochene Kanten).
    do k=0,2
        flat=full_grain(k)
        ok=.true.
        do channel=1,WOOD_CHANNELS
            flat%nodes(1)%channel=channel
            do j=0,96
                v=real(j,c_float)/97
                call evaluate_recipe(flat,[0.0_c_float,v,0.0_c_float],2,a)
                call evaluate_recipe(flat,[1.0_c_float,v,0.0_c_float],2,b)
                ok=ok.and.abs(a(4)-b(4))<1.0e-3_c_float
                call evaluate_recipe(flat,[v,0.0_c_float,0.0_c_float],2,a)
                call evaluate_recipe(flat,[v,1.0_c_float,0.0_c_float],2,b)
                ok=ok.and.abs(a(4)-b(4))<1.0e-3_c_float
            end do
        end do
        call check('Längsholz nahtlos über die Kachelränder',ok)
        flat%nodes(1)%channel=WOOD_TONE
        call make_maps(flat,33,25,maps)
        call check('Holzkarten: Ränder gleich',all(maps%height(1,:)==maps%height(33,:)).and. &
            all(maps%height(:,1)==maps%height(:,25)).and.all(maps%albedo(:,1,:)==maps%albedo(:,33,:)).and. &
            all(maps%normal(:,:,1)==maps%normal(:,:,25)).and.all(maps%surface(:,1,:)==maps%surface(:,33,:)))
    end do

    ! Glattes Minimum: nie über dem Minimum, stetig (Lipschitz 1), außerhalb der Breite genau das Minimum.
    ok=.true.
    do i=-200,200
        u=real(i,c_float)/100
        ok=ok.and.smooth_min(u,0.0_c_float,0.3_c_float)<=min(u,0.0_c_float)
        ok=ok.and.abs(smooth_min(u+0.001_c_float,0.0_c_float,0.3_c_float)-smooth_min(u,0.0_c_float,0.3_c_float)) &
            <=0.001_c_float*1.0001_c_float
        if(abs(u)>=0.3_c_float) ok=ok.and.smooth_min(u,0.0_c_float,0.3_c_float)==min(u,0.0_c_float)
    end do
    call check('glattes Minimum stetig und unter dem Minimum',ok)
    ! Astmaske längs einer Zeile durch viele Äste: in kleinen Schritten ohne Sprung, und es gibt Äste.
    flat=full_grain(0); flat%nodes(1)%channel=WOOD_KNOT; flat%wood(W_KNOTS)=1
    step=1.0_c_float/4096; previous=-1; ok=.true.
    radius=0
    do j=0,15
        v=(real(j,c_float)+0.5_c_float)/16
        previous=density(flat,0.0_c_float,v)
        do i=1,4096
            u=real(i,c_float)*step
            a(4)=density(flat,u,v)
            ok=ok.and.abs(a(4)-previous)<0.08_c_float
            previous=a(4)
            radius=max(radius,a(4))
        end do
    end do
    call check('Astmaske stetig',ok)
    call check('Äste vorhanden',radius>0.99_c_float)

    ! Mehrere Kanäle desselben Holzes: gleiche Werte wie einzeln gerechnet, gleich wo die Knoten stehen.
    pair=full_grain(0); pair%count=3
    pair%nodes(2)%kind=19; pair%nodes(2)%channel=0
    pair%nodes(3)=pair%nodes(1); pair%nodes(3)%channel=WOOD_HEIGHT
    pair%outputs(:3)=[1,3,3]
    single=full_grain(0); single%nodes(1)%channel=WOOD_HEIGHT
    ok=.true.
    do i=0,40
        u=real(i,c_float)/41; v=real(modulo(i*17,41),c_float)/41
        call evaluate_recipe(pair,[u,v,0.0_c_float],2,a)
        call evaluate_recipe(single,[u,v,0.0_c_float],2,b)
        ok=ok.and.a(4)==b(4)
    end do
    call check('geteilte Kanäle gleich einzeln gerechneten',ok)

    ! Startwert und Threads.
    flat=full_grain(0)
    call set_thread_count(1)
    call generate_fields(flat,513,513,one)
    call set_thread_count(4)
    call generate_fields(flat,513,513,four)
    call check('Längsholz 1/4 Threads exakt gleich',all(one==four))
    flat=full_grain(2)
    call set_thread_count(1)
    call generate_fields(flat,513,513,one)
    call set_thread_count(4)
    call generate_fields(flat,513,513,four)
    call check('morsches Längsholz 1/4 Threads exakt gleich',all(one==four))
    flat=full_grain(0)
    call generate_fields(flat,513,513,one)
    call generate_fields(flat,513,513,again)
    call check('gleicher Startwert gleiches Holz',all(one==again))
    flat%seed=2
    call generate_fields(flat,513,513,again)
    call check('anderer Startwert anderes Holz',any(one/=again))
    disc=wood_recipe(WOOD_END,40,4,0,WOOD_TONE)
    disc%wood(W_CRACKS)=0.7_c_float; disc%wood(W_HEART)=22; disc%wood(W_RAYS)=0.7_c_float
    call set_thread_count(1)
    call generate_fields(disc,513,513,one)
    call set_thread_count(4)
    call generate_fields(disc,513,513,four)
    call check('Stirnholz 1/4 Threads exakt gleich',all(one==four))

    ! Fäule, Schwindrisse und Kantenbruch: Würfelbruch und Fäule nur mit decay, Risse offen, Kante tiefer.
    flat=full_grain(2); flat%nodes(1)%channel=WOOD_CRACK
    call generate_fields(flat,128,128,one)
    flat%nodes(1)%channel=WOOD_ROT
    call generate_fields(flat,128,128,again)
    call check('Würfelbruch und Schwindrisse offen',count(one(4,:)>0.9_c_float)>size(one,2)/50)
    call check('Fäule im Bereich und vorhanden',all(again(4,:)>=0).and.all(again(4,:)<=1).and.maxval(again(4,:))>0.5_c_float)
    flat=full_grain(0); flat%nodes(1)%channel=WOOD_ROT
    call generate_fields(flat,128,128,again)
    call check('ohne Fäule kein Fäulekanal',all(again(4,:)==0))
    flat=full_grain(2); flat%nodes(1)%channel=WOOD_HEIGHT
    call check('gebrochene Kante tiefer als die Fläche',density(flat,0.0_c_float,0.37_c_float) &
        <density(flat,0.5_c_float*flat%wood(W_EDGE)+0.25_c_float,0.37_c_float)-0.2_c_float)
    disc%wood(W_DECAY)=0.9_c_float; disc%nodes(1)%channel=WOOD_CRACK
    call generate_fields(disc,128,128,one)
    disc%wood(W_DECAY)=0
    call generate_fields(disc,128,128,again)
    call check('Würfelbruch im Stirnholz',count(one(4,:)>0.9_c_float)>count(again(4,:)>0.9_c_float)+size(one,2)/50)
    disc%wood(W_DECAY)=0.9_c_float

    ! Prüfsumme über alle Kanäle von vier Hölzern, zum Vergleich zwischen den Profilen.
    digest=2166136261_int64
    do k=0,3
        if(k<3) then
            flat=full_grain(k)
        else
            flat=disc
        end if
        do channel=1,WOOD_CHANNELS
            flat%nodes(1)%channel=channel
            call generate_fields(flat,128,128,one)
            call fold(digest,one)
        end do
    end do
    print '(a,z8.8)', 'procedural_wood_check: Prüfsumme ',digest
    if(command_argument_count()==2) then
        call get_command_argument(1,mode)
        call get_command_argument(2,path)
        if(mode=='write') then
            open(newunit=unit,file=trim(path),status='replace',action='write')
            write(unit,'(z8.8)') digest
            close(unit)
        else
            open(newunit=unit,file=trim(path),status='old',action='read',iostat=status)
            expected=''
            if(status==0) read(unit,'(a)',iostat=status) expected
            if(status==0) close(unit)
            write(mode,'(z8.8)') digest
            call check('Prüfsumme gleich der aus debug ('//expected//')',status==0.and.expected==mode(:8))
        end if
    end if
    if(failures>0) error stop 1
    print '(a)', 'procedural_wood_check: alle Prüfungen bestanden'
contains
    function base_recipe() result(r)
        type(texture_recipe) :: r
        r%ramp(:,1)=[0.0_c_float,0.1_c_float,0.05_c_float,0.02_c_float]
        r%ramp(:,2)=[1.0_c_float,0.8_c_float,0.6_c_float,0.4_c_float]
    end function base_recipe

    function wood_recipe(kind,rings,cells,cut,channel) result(r)
        integer, intent(in) :: kind,rings,cells,cut,channel
        type(texture_recipe) :: r
        r=base_recipe()
        r%nodes(1)%kind=kind
        r%nodes(1)%period=[rings,cells,4]
        r%nodes(1)%mode=cut
        r%nodes(1)%channel=channel
        r%nodes(1)%warp=0.5_c_float
        r%nodes(1)%jitter=0.4_c_float
    end function wood_recipe

    ! Längsholz mit allem: Äste (tot und ausgefallen), Strahlen, Risse, Kern, Welle, Verwitterung; variant 0 flach,
    ! 1 stehend, 2 flach mit Fäule, Schwindrissen und gebrochenen Kanten.
    function full_grain(variant) result(r)
        integer, intent(in) :: variant
        type(texture_recipe) :: r
        r=wood_recipe(WOOD_GRAIN,24,3,min(variant,1),WOOD_TONE)
        if(variant==2) then
            r%nodes(1)%mode=0
            r%wood(W_DECAY)=0.85_c_float; r%wood(W_CHECKS)=0.8_c_float; r%wood(W_EDGE)=0.08_c_float
        end if
        r%nodes(1)%octaves=3
        r%wood(W_KNOTS)=0.6_c_float; r%wood(W_KNOT_SIZE)=1.5_c_float; r%wood(W_DEAD)=0.5_c_float
        r%wood(W_HOLES)=0.5_c_float; r%wood(W_RAYS)=0.8_c_float; r%wood(W_RAY_SIZE)=0.6_c_float
        r%wood(W_CRACKS)=0.6_c_float; r%wood(W_HEART)=18; r%wood(W_WEATHER)=0.5_c_float
    end function full_grain

    function density(r,x,y) result(value)
        type(texture_recipe), intent(in) :: r
        real(c_float), intent(in) :: x,y
        real(c_float) :: value,fields(7)
        call evaluate_recipe(r,[x,y,0.0_c_float],2,fields)
        value=fields(4)
    end function density

    ! G(s)=s+growth·τ·s/(τ+s) mit growth 2 und τ=max(1;0,15·10) wie im Kern.
    pure function growth_curve(s) result(g)
        real(c_float), intent(in) :: s
        real(c_float) :: g
        g=s+2*1.5_c_float*s/(1.5_c_float+s)
    end function growth_curve

    subroutine fold(h,values)
        integer(int64), intent(inout) :: h
        real(c_float), intent(in) :: values(:,:)
        integer(c_int32_t), allocatable :: bits(:)
        integer :: n,byte
        bits=transfer(reshape(values,[size(values)]),[0_c_int32_t])
        do n=1,size(bits)
            do byte=0,3
                h=ieor(h,int(ibits(bits(n),8*byte,8),int64))
                h=iand(h*16777619_int64,4294967295_int64)
            end do
        end do
    end subroutine fold

    subroutine check(label,ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok
        if(ok) return
        failures=failures+1
        print '(2a)', 'FEHLER: ',label
    end subroutine check
end program procedural_wood_check
