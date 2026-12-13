! Area: physics
! CCD: analytische TOI, 10.000 feste Startfälle, Netznähte, Restzeit, Filter, Grenzen und Aufpralle.
program ccd_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: bodies
    use :: parallel, only: set_thread_count
    use :: bodies_queries, only: set_body_filter
    use :: query_geometry
    use :: physics_diagnostics, only: LIMIT_CCD
    implicit none
    type(body_world) :: world
    type(query_target) :: target
    real(c_float) :: x(4), y(4), z(4), scales(4), vertices(3,6), matrix(4,4), speed, angle, radius, thickness, start
    integer(c_int32_t) :: indices(6)
    logical :: alive(4), hit
    real(real64) :: a(3), b(3), delta(3), fraction, gap, depth, point(3), normal(3)
    real(c_float), parameter :: DT=1.0_c_float/60.0_c_float
    real(c_float), parameter :: SPEEDS(4)=[1.0_c_float,10.0_c_float,50.0_c_float,100.0_c_float]
    integer :: failures, status, i, shape, tunnels, j, threads, code
    character(len=16) :: argument
    integer(int64) :: checksum, before
    threads=1
    call get_command_argument(1,argument)
    if (len_trim(argument)>0) then
        read(argument,*,iostat=code) threads
        if (code/=0) stop 2
    end if
    call set_thread_count(threads)
    failures=0; tunnels=0; checksum=0
    target%axes=0; target%axes(1,1)=1; target%axes(2,2)=1; target%axes(3,3)=1
    a=[-1.0_real64,0.0_real64,0.0_real64]; b=a; delta=[2.0_real64,0.0_real64,0.0_real64]
    target%shape=SHAPE_BOX; target%half=[0.005_real64,3.0_real64,3.0_real64]
    call cast(); call check(hit .and. abs(fraction-0.4725_real64)<1.0e-7_real64,'TOI Quader 0,4725')
    target%shape=SHAPE_CAPSULE; target%half=[0.1_real64,0.5_real64,0.1_real64]
    call cast(); call check(hit .and. abs(fraction-0.425_real64)<1.0e-7_real64,'TOI Kapsel 0,425')
    target%shape=SHAPE_SPHERE
    call cast(); call check(hit .and. abs(fraction-0.425_real64)<1.0e-7_real64,'TOI Kugel 0,425')
    target%shape=SHAPE_MESH
    target%corner(:,1)=[0.0_real64,-3.0_real64,-3.0_real64]
    target%corner(:,2)=[0.0_real64,3.0_real64,-3.0_real64]
    target%corner(:,3)=[0.0_real64,0.0_real64,3.0_real64]; target%face=[1.0_real64,0.0_real64,0.0_real64]
    call cast(); call check(hit .and. abs(fraction-0.475_real64)<1.0e-7_real64,'TOI Dreieck/Ebene 0,475')
    b=a+[0.0_real64,0.6_real64,0.0_real64]
    call cast(); call check(hit .and. abs(fraction-0.475_real64)<1.0e-7_real64,'TOI bewegte Kapsel gegen Ebene')

    ! Frischer Zustand: Nach dem ersten 1/120-s-Teilschritt bleiben 5,5556 mm Abstand.
    call scene()
    x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float
    world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Frischer langsamer Anlauf erreicht TOI')
    ! Wiederanlauf nach tatsächlichem TOI-Stopp, wie die direkten Skript-Orts-/Tempofelder.
    x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float
    world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Langsamer Wiederanlauf nach TOI-Stopp')
    ! Derselbe langsame Fall über den Starrkörperpfad, einschließlich Kontaktgedächtnis.
    call world%set_turning(2,.true.,[0.0_c_float,0.0_c_float,0.0_c_float,1.0_c_float])
    do j=1,2
        x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float
        world%velocity_x(2)=1
        call world%step(x,y,z,scales,alive,DT)
        call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Langsamer Starrkörper-Anlauf ohne Nahkontaktbremse')
    end do

    ! Halber Tick macht den Übergang sichtbar: davor weder Impuls noch verfrühte Aufprallmeldung.
    call world%set_impacts(2,0.0_c_float)
    x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float; world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT*0.5_c_float)
    call check(abs(world%velocity_x(2)-1)<1.0e-6_c_float,'Vor TOI bleibt das Anlauftempo erhalten')
    call check(world%impacts%count==0,'Vor TOI keine spekulative Aufprallmeldung')
    call world%step(x,y,z,scales,alive,DT*0.5_c_float)
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Zweiter Teilschritt erreicht TOI')
    call check(world%impacts%count==1,'Aufprallmeldung erst im tatsächlichen TOI-Teilschritt')

    ! Beim Cast stehen die Ortsfelder bereits auf der Formmitte, hier der um 2 m versetzten Wand bei x=0.
    call scene()
    call world%set_offset(1, [2.0_c_float, 0.0_c_float, 0.0_c_float])
    x(2) = -0.3_c_float
    world%velocity_x(2) = 100.0_c_float
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'CCD trifft die versetzte Wand an ihrer Formmitte')

    call scene()
    do i=1,10000
        shape=SHAPE_SPHERE
        radius=0.05_c_float
        if (mod(i,2)==0) then
            shape=SHAPE_CAPSULE; radius=0.1_c_float
        end if
        thickness=0.01_c_float
        if (mod(i/2,2)==1) thickness=0.05_c_float
        speed=SPEEDS(mod(i/4,4)+1)
        angle=real(mod(i/16,5),c_float)*0.22_c_float
        start=radius+thickness*0.5_c_float+speed*cos(angle)*DT*real(mod(i/80,25)+1,c_float)/30.0_c_float
        world%shape(1)=SHAPE_BOX; world%half(:,1)=[thickness*0.5_c_float,5.0_c_float,5.0_c_float]
        world%shape(2)=shape; world%half(:,2)=[radius,0.0_c_float,radius]
        if (shape==SHAPE_CAPSULE) world%half(2,2)=0.3_c_float
        x(2)=-start; y(2)=0; z(2)=0
        world%velocity_x(2)=speed*cos(angle); world%velocity_y(2)=0; world%velocity_z(2)=speed*sin(angle)
        call world%step(x,y,z,scales,alive,DT)
        call check(abs(x(2)+radius+thickness*0.5_c_float)<=0.0021_c_float,'10.000 Startfälle: Kontakt vor der Wand')
        checksum=ieor(ishftc(checksum,1),int(transfer(x(2),0_c_int32_t),int64))
    end do
    ! Diskrete Gegenprobe: bei hoher Geschwindigkeit und ungünstigem Anfang tritt Tunneln tatsächlich auf.
    call world%set_ccd(2,.false.)
    world%shape(2)=SHAPE_SPHERE; world%half(:,2)=0.05_c_float
    world%half(:,1)=[0.005_c_float,5.0_c_float,5.0_c_float]
    x(2)=-0.3_c_float; z(2)=0; world%velocity_x(2)=100; world%velocity_z(2)=0
    call world%step(x,y,z,scales,alive,DT)
    if (x(2)>0.05_c_float) tunnels=tunnels+1
    call check(tunnels>0,'Gegenprobe ohne Flag tunnelt')

    ! Zweifach belegte Fläche mit gemeinsamer Kante und Ecke; beide Dreieckseiten.
    vertices(:,1)=[0.0_c_float,-2.0_c_float,-2.0_c_float]
    vertices(:,2)=[0.0_c_float,2.0_c_float,-2.0_c_float]
    vertices(:,3)=[0.0_c_float,2.0_c_float,2.0_c_float]
    vertices(:,4)=vertices(:,1); vertices(:,5)=vertices(:,3)
    vertices(:,6)=[0.0_c_float,-2.0_c_float,2.0_c_float]
    indices=[0,1,2,3,4,5]; matrix=0
    do j=1,4
        matrix(j,j)=1
    end do
    call world%clear(1)
    call world%set_mesh(1,vertices,indices,matrix)
    call world%set_ccd(2,.true.)
    do shape=SHAPE_SPHERE,SHAPE_CAPSULE,2
      radius=0.05_c_float
      if (shape==SHAPE_CAPSULE) radius=0.1_c_float
      world%shape(2)=shape; world%half(:,2)=[radius,0.0_c_float,radius]
      if (shape==SHAPE_CAPSULE) world%half(2,2)=0.3_c_float
      do i=1,6
        x(2)=-0.3_c_float; y(2)=0; z(2)=0
        if (i==2 .or. i==5) then
            y(2)=1.99_c_float; z(2)=1.99_c_float
            if (shape==SHAPE_CAPSULE) y(2)=1.6_c_float
        end if
        world%velocity_x(2)=100; world%velocity_z(2)=0
        if (i>3) then
            x(2)=-x(2); world%velocity_x(2)=-100
        end if
        call world%step(x,y,z,scales,alive,DT)
        if (i<=3) then
            call check(x(2)<=-radius+0.0021_c_float .and. x(2)>-radius-0.01_c_float,'Netznaht/Ecke Vorderseite')
        else
            call check(x(2)>=radius-0.0021_c_float .and. x(2)<radius+0.01_c_float,'Netznaht/Ecke Rückseite')
        end if
      end do
    end do
    ! Doppelte Fläche: Wiederholung der ersten Dreiecke im selben Netz.
    call world%clear(1)
    vertices(:,4:6)=vertices(:,1:3)
    call world%set_mesh(1,vertices,indices,matrix)
    x(2)=-0.3_c_float; y(2)=0; z(2)=0; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)<-0.0979_c_float,'Doppelte Netzfläche')
    ! Auch ein langsamer Anlauf auf ein Netz darf nicht an dessen Kontaktmarge hängen bleiben.
    do shape=SHAPE_SPHERE,SHAPE_CAPSULE,2
        radius=0.05_c_float
        if (shape==SHAPE_CAPSULE) radius=0.1_c_float
        world%shape(2)=shape; world%half(:,2)=[radius,0.0_c_float,radius]
        if (shape==SHAPE_CAPSULE) world%half(2,2)=0.3_c_float
        x(2)=-radius-DT*25.0_c_float/30.0_c_float
        world%velocity_x(2)=1
        call world%step(x,y,z,scales,alive,DT)
        call check(abs(x(2)+radius)<0.0001_c_float,'Langsamer Netzanlauf erreicht TOI')
    end do

    call scene()
    world%bounce=1; world%friction=0
    x(2)=-0.3_c_float; world%velocity_x(2)=100
    call world%set_impacts(2,0.0_c_float)
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(world%velocity_x(2)+100)<1,'Analytischer Rückprall innerhalb 1 Prozent')
    call check(x(2)<-1.3_c_float,'Restzeit bewegt den Rückprall weiter')
    call check(world%impacts%count==1,'Ein Aufprall je Paar und Teilschritt')
    if (world%impacts%count==1) call check(abs(world%impacts%events(1)%speed-100)<0.01_c_float,'Aufpralltempo vor dem Stoß')
    call set_body_filter(world,1,1_c_int32_t,-1_c_int32_t,.false.,.true.)
    x(2)=-0.3_c_float; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)<0,'Query-unsichtbare Wand kollidiert weiter')
    call set_body_filter(world,1,1_c_int32_t,-1_c_int32_t,.true.,.false.)
    x(2)=-0.3_c_float; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)>0,'Löserfilter schließt CCD aus')
    call set_body_filter(world,1,2_c_int32_t,2_c_int32_t,.true.,.true.)
    x(2)=-0.3_c_float; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)>0,'Symmetrische Paarmaske gilt für CCD')

    ! Anfangsberührung weg von der Wand darf nicht zum Stillstand werden.
    call scene()
    x(2)=-0.055_c_float; world%velocity_x(2)=-10
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)<-0.2_c_float,'Von Anfangsberührung entfernen')
    call scene()
    world%shape(1)=SHAPE_SPHERE; world%half(:,1)=0.1_c_float
    x(2)=-0.3_c_float; y(2)=0.15_c_float; world%velocity_x(2)=100
    before=world%diagnostics%overflows(LIMIT_CCD)
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)>1.0_c_float,'Tangente setzt die freie Bewegung fort')
    call check(world%diagnostics%overflows(LIMIT_CCD)==before,'Tangente erschöpft kein Trefferbudget')
    ! Zwei verschiedene Wände innerhalb derselben Restzeit.
    call scene()
    call world%set_body(3,SHAPE_BOX,[5.0_c_float,5.0_c_float,0.005_c_float],.false.)
    alive(3)=.true.; z(3)=0.3_c_float; x(2)=-0.3_c_float
    world%velocity_x(2)=100; world%velocity_z(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)<-0.0529_c_float .and. z(2)<0.2471_c_float,'Restzeit trifft zweite Wand')
    ! Dynamisches Gegenziel bleibt ausdrücklich eine ungeschützte diskrete Kontrolllage.
    call scene()
    world%kind(1)=BODY_DYNAMIC; world%inverse_mass(1)=1
    x(2)=-0.3_c_float; world%velocity_x(2)=100; world%velocity_x(1)=-100
    call world%step(x,y,z,scales,alive,DT)
    call check(x(2)>x(1),'Dynamische Gegenbewegung liegt außerhalb des Vertrags')
    ! Rotierender dünner Stab wird als eigene Form nicht von einem Kugelcast aufgewertet.
    call scene()
    call world%set_body(1,SHAPE_BOX,[0.005_c_float,1.0_c_float,0.005_c_float],.true.)
    call world%set_turning(1,.true.,[0.0_c_float,0.0_c_float,0.0_c_float,1.0_c_float])
    world%angular(3,1)=100; x(2)=-0.3_c_float; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(.not. world%ccd(1),'Rotierender Stab bleibt getrennte Kontrolllage')
    call scene()
    x(2)=0; world%velocity_x(2)=100
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2))<0.1_c_float,'Startüberlappung verwirft den Weg')
    x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float; world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Neuer Ort und Tempo nach Startüberlappung')

    ! Schlaf wird wirklich erreicht, nicht im Test erzwungen. Danach nur Ort und Tempo setzen.
    call scene()
    world%sleep_enabled=.true.; world%gravity=[0.0_c_float,-9.81_c_float,0.0_c_float]
    call world%set_body(3,SHAPE_BOX,[5.0_c_float,0.005_c_float,5.0_c_float],.false.)
    alive(3)=.true.; y(3)=-0.055_c_float; x(2)=-0.3_c_float
    do j=1,120
        call world%step(x,y,z,scales,alive,DT)
    end do
    call check(world%asleep(2),'CCD-Körper schläft auf seinem Boden ein')
    world%gravity=0
    x(2)=-0.055_c_float-DT*25.0_c_float/30.0_c_float; y(2)=1
    world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT)
    call check(.not. world%asleep(2),'Ort und Tempo wecken schlafenden CCD-Körper')
    call check(abs(x(2)+0.055_c_float)<0.0001_c_float,'Geweckter CCD-Körper erreicht TOI')
    call scene()
    call world%set_body(3,SHAPE_BOX,[0.005_c_float,5.0_c_float,5.0_c_float],.false.)
    alive(3)=.true.; x(1)=-0.12_c_float; x(3)=0.12_c_float; x(2)=0
    world%bounce=1; world%velocity_x(2)=1000
    before=world%diagnostics%overflows(LIMIT_CCD)
    call world%step(x,y,z,scales,alive,DT)
    call check(world%diagnostics%overflows(LIMIT_CCD)>before,'Trefferbudget meldet Überlauf')
    call check(abs(x(2))<0.12_c_float .and. world%velocity_x(2)==0,'Trefferbudget hält sicher an')
    before=world%diagnostics%overflows(LIMIT_CCD)
    x(2)=0; world%velocity_x(2)=1
    call world%step(x,y,z,scales,alive,DT)
    call check(abs(x(2)-DT)<1.0e-6_c_float .and. abs(world%velocity_x(2)-1)<1.0e-6_c_float, &
        'Neuer Ort und Tempo nach erschöpftem CCD-Budget')
    call check(world%diagnostics%overflows(LIMIT_CCD)==before,'Kein mitgebrachtes Abbruchbudget im nächsten Tick')
    call world%clear(2)
    call check(.not. world%ccd(2) .and. world%ccd_count==0,'Entfernen setzt CCD zurück')
    print '(a,i0,a,i0)', 'Abdruck: ',checksum,' diskrete Tunnel: ',tunnels
    if (failures>0) stop 1
    print '(a)', 'ccd_check: alle Prüfungen bestanden'
contains
    subroutine cast()
        call query_cast(a,b,0.05_real64,delta,target,hit,fraction,gap,depth,point,normal,status)
    end subroutine cast
    subroutine scene()
        call world%init(4,32)
        world%gravity=0; world%sleep_enabled=.false.
        x=0; y=0; z=0; scales=1; alive=.false.; alive(:2)=.true.
        call world%set_body(1,SHAPE_BOX,[0.005_c_float,5.0_c_float,5.0_c_float],.false.)
        call world%set_body(2,SHAPE_SPHERE,[0.05_c_float,0.05_c_float,0.05_c_float],.true.)
        world%friction=0
        call world%set_ccd(2,.true.)
    end subroutine scene
    subroutine check(ok,label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if (ok) return
        failures=failures+1
        if (failures<=20) print '(a)', 'FEHLER: '//label
    end subroutine check
end program ccd_check
