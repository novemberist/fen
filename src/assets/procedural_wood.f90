! Holzkern der prozeduralen Texturen: Jahresringe aus dem Abstand zum Mark, Früh-/Spätholz, Kern und Splint,
! Markstrahlen, Äste mit eigenem Ringfeld und umgelenkter Faser, Risse. Zwei Flächenarten: Längsholz (`wood-grain`,
! periodische Kachel, Faser entlang v) und Stirnholz (`wood-end`, Scheibe um die Kachelmitte, nicht periodisch).
! Nur Grundrechenarten, sqrt und floor: keine sin/cos/exp/atan2, deren Vektorfassungen (libmvec, release) in den
! letzten Bits anders runden; so rechnen debug, release und sanitize dieselben Bits.
! Zufall allein aus scatter.noise/cell_seed_of, kein veränderlicher Zustand: reproduzierbar je Startwert.
module procedural_wood
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: scatter, only: noise, cell_seed_of
    use :: procedural_noise, only: smooth_curve
    implicit none
    private
    public :: wood_sample, valid_wood, smooth_min
    integer, parameter, public :: WOOD_GRAIN=22, WOOD_END=23
    integer, parameter, public :: WOOD_CHANNELS=9, WOOD_VALUES=19
    ! Kanäle eines Holzknotens (Feld `channel`): fertiger Farbschlüssel, Rohgrößen, fertige Höhe, Fäule.
    integer, parameter, public :: WOOD_TONE=1, WOOD_DENSITY=2, WOOD_ZONE=3, WOOD_RAY=4, WOOD_KNOT=5, &
        WOOD_CRACK=6, WOOD_FIBER=7, WOOD_HEIGHT=8, WOOD_ROT=9
    ! Holzblock des Rezepts (eine Holzart je Rezept, von allen Holzknoten geteilt).
    integer, parameter, public :: W_LATE=1, W_SOFT=2, W_PITH=3, W_SWEEP=4, W_HEART=5, W_RAYS=6, W_RAY_SIZE=7, &
        W_KNOTS=8, W_KNOT_SIZE=9, W_DEAD=10, W_HOLES=11, W_CRACKS=12, W_WEATHER=13, W_ECCENTRIC=14, W_BARK=15, &
        W_GROWTH=16, W_DECAY=17, W_EDGE=18, W_CHECKS=19
    real(c_float), parameter, public :: WOOD_DEFAULTS(WOOD_VALUES)=[0.3_c_float,0.5_c_float,16.0_c_float, &
        2.0_c_float,0.0_c_float,0.3_c_float,0.3_c_float,0.0_c_float,2.0_c_float,0.3_c_float,0.2_c_float, &
        0.0_c_float,0.0_c_float,0.1_c_float,0.06_c_float,1.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float]
    real(c_float), parameter, public :: WOOD_LOW(WOOD_VALUES)=[0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float, &
        0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.25_c_float,0.0_c_float,0.0_c_float,0.0_c_float, &
        0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float]
    real(c_float), parameter, public :: WOOD_HIGH(WOOD_VALUES)=[0.9_c_float,1.0_c_float,256.0_c_float, &
        64.0_c_float,256.0_c_float,1.0_c_float,1.0_c_float,1.0_c_float,16.0_c_float,1.0_c_float,1.0_c_float, &
        1.0_c_float,1.0_c_float,0.5_c_float,0.3_c_float,4.0_c_float,1.0_c_float,0.25_c_float,1.0_c_float]
    ! Getrennte Zufallsfolgen je Merkmal; Abstand der Zahlen ohne Bedeutung.
    integer, parameter :: LANE_RING=11, LANE_TONE=12, LANE_SWEEP=13, LANE_WOBBLE=14, LANE_KNOT=15, LANE_FIBER=16, &
        LANE_RAY=17, LANE_CRACK=18, LANE_PITH=19, LANE_BARK=20, LANE_HEART=21, LANE_OUTLINE=22, &
        LANE_ROT=23, LANE_CUBE=24, LANE_CHECK=25
    real(c_float), parameter :: KNOT_RING=0.45_c_float ! Ringbreite im Ast, in Ringen des Stamms
contains
    pure function valid_wood(w) result(ok)
        real(c_float), intent(in) :: w(WOOD_VALUES)
        logical :: ok
        ok=all(ieee_is_finite(w))
        if(.not.ok) return
        ok=all(w>=WOOD_LOW).and.all(w<=WOOD_HIGH)
    end function valid_wood

    ! Alle Kanäle eines Holzknotens an einer Stelle der Kachel (uv in [0,1)). rings: Ringe quer über die Kachel
    ! (Längsholz) bzw. vom Mark bis zur Rinde (Stirnholz); cells: Zellen entlang v für Wellen, Äste und Risse;
    ! length: Länge der Längsholzkachel entlang v in Kachelbreiten (ein Brett ist lang: Vorgabe 4).
    ! cut: 0 flach (Fladern), 1 stehend (Riftschnitt), nur Längsholz. wobble in Ringen, spread Ringbreitenstreuung.
    pure subroutine wood_sample(kind, uv, rings, cells, length, octaves, cut, gain, wobble, spread, w, seed, out)
        integer, intent(in) :: kind, rings, cells, length, octaves, cut, seed
        real(c_float), intent(in) :: uv(2), gain, wobble, spread, w(WOOD_VALUES)
        real(c_float), intent(out) :: out(WOOD_CHANNELS)
        ! Streuung 0..1 auf höchstens 0,9: Jede Ringgrenze bleibt näher als ½ an ihrer ganzen Zahl.
        if(kind==WOOD_END) then
            call end_sample(uv,rings,octaves,gain,wobble,0.9_c_float*spread,w,seed,out)
        else
            call grain_sample(uv,rings,cells,length,octaves,cut,gain,wobble,0.9_c_float*spread,w,seed,out)
        end if
        out=min(1.0_c_float,max(0.0_c_float,out))
    end subroutine wood_sample

    pure function hash(seed, i, j) result(value)
        integer, intent(in) :: seed, i, j
        real(c_float) :: value
        value=noise(cell_seed_of(seed,i,j),1)
    end function hash

    ! Periodisches Wertrauschen; x, y in Zellen, nx/ny Zellen je Periode.
    pure function lattice(x, y, nx, ny, seed) result(value)
        real(c_float), intent(in) :: x, y
        integer, intent(in) :: nx, ny, seed
        real(c_float) :: value, fx, fy, sx, sy
        integer :: ix, iy, ax, bx, ay, by
        ix=floor(x); iy=floor(y)
        fx=x-real(ix,c_float); fy=y-real(iy,c_float)
        ax=modulo(ix,nx); bx=modulo(ix+1,nx); ay=modulo(iy,ny); by=modulo(iy+1,ny)
        sx=smooth_curve(fx); sy=smooth_curve(fy)
        value=(hash(seed,ax,ay)*(1-sx)+hash(seed,bx,ay)*sx)*(1-sy)+(hash(seed,ax,by)*(1-sx)+hash(seed,bx,by)*sx)*sy
    end function lattice

    ! Summe von Oktaven mit ganzzahlig verdoppelter Periode, auf 0..1 normiert.
    pure function fbm(x, y, nx, ny, seed, octaves, gain) result(value)
        real(c_float), intent(in) :: x, y, gain
        integer, intent(in) :: nx, ny, seed, octaves
        real(c_float) :: value, amplitude, norm, scale
        integer :: o, factor
        value=0; norm=0; amplitude=1; factor=1
        do o=1,octaves
            scale=real(factor,c_float)
            value=value+amplitude*lattice(x*scale,y*scale,nx*factor,ny*factor,cell_seed_of(seed,o,0))
            norm=norm+amplitude
            amplitude=amplitude*gain
            factor=factor*2
        end do
        value=value/norm
    end function fbm

    ! Ringgrenzen bei k + spread·(Zufall−½): Breiten zwischen (1−spread) und (1+spread) einer mittleren Breite,
    ! ohne Tabelle und ohne Summe über alle früheren Ringe.
    pure function boundary(k, rings, spread, seed) result(b)
        integer, intent(in) :: k, rings, seed
        real(c_float), intent(in) :: spread
        real(c_float) :: b
        b=real(k,c_float)+spread*(hash(cell_seed_of(seed,LANE_RING,0),modulo(k,rings),0)-0.5_c_float)
    end function boundary

    ! Ringzeit t aus dem Ringabstand s: ganze Zahl = Ring, Bruch = Lage im Ring (0 Frühholzbeginn, 1 Ringende).
    pure function ring_time(s, rings, spread, seed) result(t)
        real(c_float), intent(in) :: s, spread
        integer, intent(in) :: rings, seed
        real(c_float) :: t, low, high
        integer :: k
        k=floor(s)
        low=boundary(k,rings,spread,seed)
        if(s<low) then
            k=k-1
        else if(s>=boundary(k+1,rings,spread,seed)) then
            k=k+1
        end if
        low=boundary(k,rings,spread,seed)
        high=boundary(k+1,rings,spread,seed)
        t=real(k,c_float)+(s-low)/(high-low)
    end function ring_time

    ! Dichte im Ring: Frühholz hell und locker, zum Ringende Spätholz; soft 0 harter Übergang (Nadelholz),
    ! 1 allmählich (zerstreutporig). Die letzten 3,5 % fallen weich ab statt als Sprung (kein Flimmern).
    pure function ring_density(f, late, soft) result(d)
        real(c_float), intent(in) :: f, late, soft
        real(c_float) :: d, early_end, width, drift
        early_end=1-late
        width=max(0.04_c_float,soft*early_end)
        drift=0.35_c_float*soft*f
        d=drift+(1-drift)*smooth_curve((f-(early_end-width))/width)
        d=d*(1-smooth_curve((f-0.965_c_float)/0.035_c_float))
    end function ring_density

    pure function smooth_min(a, b, k) result(m)
        real(c_float), intent(in) :: a, b, k
        real(c_float) :: m, h
        h=max(k-abs(a-b),0.0_c_float)/k
        m=min(a,b)-h*h*k*0.25_c_float
    end function smooth_min

    ! Rautenwinkel 0..4 statt atan2: monoton im Winkel, nur Grundrechenarten.
    pure function diamond(d) result(a)
        real(c_float), intent(in) :: d(2)
        real(c_float) :: a, total
        total=abs(d(1))+abs(d(2))
        if(total<=0) then
            a=0
        else if(d(2)>=0) then
            if(d(1)>=0) then
                a=d(2)/total
            else
                a=1-d(1)/total
            end if
        else
            if(d(1)<0) then
                a=2-d(2)/total
            else
                a=3+d(1)/total
            end if
        end if
    end function diamond

    pure function diamond_direction(a) result(d)
        real(c_float), intent(in) :: a
        real(c_float) :: d(2), f
        integer :: quadrant
        quadrant=modulo(floor(a),4)
        f=a-real(floor(a),c_float)
        select case(quadrant)
        case(0)
            d=[1-f,f]
        case(1)
            d=[-f,1-f]
        case(2)
            d=[f-1,-f]
        case default
            d=[f,f-1]
        end select
        d=d/sqrt(d(1)*d(1)+d(2)*d(2))
    end function diamond_direction

    ! Dreieckswelle a in [−1, 1] mit gerundeten Spitzen: linear bis |a| = 1 − Breite, darauf eine Parabel, die
    ! bei |a| = 1 waagrecht ankommt (stetige Steigung über den Umkehrpunkt). low rundet die Spitze bei −1, high
    ! die bei +1; die Steigung 1 dazwischen bleibt auf beiden Seiten gleich.
    pure function turn(a, low, high) result(f)
        real(c_float), intent(in) :: a, low, high
        real(c_float) :: f, width, e
        width=merge(high,low,a>0)
        e=abs(a)-(1-width)
        if(e>0) then
            f=sign(1-width+e-e*e/(2*width),a)
        else
            f=a
        end if
    end function turn

    ! Ringabstand vom Mark im Längsholz für Querlage x (Ringe, schon um Äste gelenkt) und Länge z (Ringe).
    pure function grain_radius(x, z, rings, cells, length, octaves, cut, gain, wobble, w, seed) result(s)
        real(c_float), intent(in) :: x, z, gain, wobble, w(WOOD_VALUES)
        integer, intent(in) :: rings, cells, length, octaves, cut, seed
        real(c_float) :: s, n, v, across, folded, sweep, wave, phase, rounding
        integer :: wave_cells
        n=real(rings,c_float)
        v=z/(n*real(length,c_float))
        across=(x+n/2)/n
        ! Die Brettebene liegt leicht schräg zur Stammachse: Ihr Abstand zum Mark steigt und fällt linear (Dreieck
        ! je Zelle entlang v, periodisch), dazu etwas Rauschen. Lineare Strecken ergeben lange Flammen (Fladern);
        ! ein Ring Hub auf halber Kachellänge entspricht wenigen Grad Neigung. Beide Umkehrpunkte sind gleich
        ! gerundet (turn): Ein spitzer Umkehrpunkt knickt die Randlinien zu einem „X“. Der nächste Punkt zum Mark
        ! (Mitte des Auges) ist breit gerundet. Flach gesägt wächst die Rundung am fernsten Punkt (Sattel zwischen
        ! zwei Flammen) von der Mitte zum Rand: Mitten bleibt der Sattel klein (eine breite Rundung macht ihn zu
        ! einem breiten Fleck), außen laufen die Linien weich um.
        phase=v*real(cells,c_float)+noise(cell_seed_of(seed,LANE_SWEEP,1),1)
        phase=phase-real(floor(phase),c_float)
        wave=fbm(0.0_c_float,v*real(2*cells,c_float),1,2*cells,cell_seed_of(seed,LANE_SWEEP,0),2,0.5_c_float)
        if(cut==0) then
            ! Flach gesägt: Abstand zum Mark über der Brettebene, gerade in x (Mitte der Kachel ist der Scheitel).
            folded=modulo(x+n/2,n)-n/2
            rounding=0.04_c_float+0.56_c_float*(2*folded/n)**2
        else
            rounding=0.35_c_float
        end if
        sweep=w(W_SWEEP)*(0.079_c_float+0.862_c_float*turn(abs(4*phase-2)-1,0.5_c_float,rounding)+0.6_c_float*(wave-0.5_c_float))
        if(cut==0) then
            s=sqrt(folded*folded+(w(W_PITH)+sweep)**2)
        else
            ! Stehend: Ringe laufen geradlinig quer; s wächst über die Kachel um genau rings (periodische Ringfolge).
            s=w(W_PITH)+x+n/2+0.5_c_float*sweep
        end if
        wave_cells=max(2,rings/8)
        wave=fbm(across*real(wave_cells,c_float),v*real(cells,c_float),wave_cells,cells, &
            cell_seed_of(seed,LANE_WOBBLE,0),octaves,gain)
        s=s+wobble*(2*wave-1)
    end function grain_radius

    pure subroutine grain_sample(uv, rings, cells, length, octaves, cut, gain, wobble, spread, w, seed, out)
        real(c_float), intent(in) :: uv(2), gain, wobble, spread, w(WOOD_VALUES)
        integer, intent(in) :: rings, cells, length, octaves, cut, seed
        real(c_float), intent(out) :: out(WOOD_CHANNELS)
        real(c_float) :: n, span, x, z, shift, s, t, density, heartness, ray, knot, rim, hole, crack, fiber, across
        real(c_float) :: zone_s, rot, edge, cube, lump
        real(c_float) :: best, knot_x, knot_z, knot_r, knot_radius, tk, f
        integer :: streak
        logical :: found
        n=real(rings,c_float)
        x=(uv(1)-0.5_c_float)*n
        span=n*real(length,c_float) ! Kachellänge entlang der Faser in Ringbreiten
        z=uv(2)*span
        shift=0; found=.false.; knot=0; rim=0; hole=0
        best=huge(best); knot_x=0; knot_z=0; knot_r=0; knot_radius=1
        if(w(W_KNOTS)>0) call knot_flow(x,z,n,span,cut,w,seed,shift,found,best,knot_x,knot_z,knot_r,knot_radius, &
            knot,rim,hole)
        s=grain_radius(x+shift,z,rings,cells,length,octaves,cut,gain,wobble,w,seed)
        t=ring_time(s,rings,spread,seed)
        if(found) then
            ! Eigenes Zeitfeld des nächsten Astes, mit glattem Minimum vereinigt (Larsson 2022): innen eigene Ringe.
            tk=ring_time(grain_radius(knot_x,knot_z,rings,cells,length,octaves,cut,gain,wobble,w,seed),rings,spread, &
                seed)
            tk=tk+(knot_r-knot_radius)/KNOT_RING
            t=smooth_min(t,tk,0.3_c_float)
        end if
        f=t-real(floor(t),c_float)
        density=ring_density(f,w(W_LATE),w(W_SOFT))
        across=(x+shift+n/2)/n
        if(cut==0) then
            zone_s=s
        else
            zone_s=w(W_PITH)+abs(modulo(x+shift+n/2,n)-n/2)
        end if
        heartness=0
        if(w(W_HEART)>0) heartness=1-smooth_curve((zone_s-w(W_HEART))/1.5_c_float+0.5_c_float)
        ! Faser: feine Striche, quer ein Sechstel Ring, längs etwa drei Ringe lang.
        streak=max(1,rings*length/3)
        fiber=0.65_c_float*lattice(across*real(6*rings,c_float),uv(2)*real(streak,c_float),6*rings,streak, &
            cell_seed_of(seed,LANE_FIBER,0))+0.35_c_float*lattice(across*real(12*rings,c_float), &
            uv(2)*real(2*streak,c_float),12*rings,2*streak,cell_seed_of(seed,LANE_FIBER,1))
        ray=0
        if(w(W_RAYS)>0) ray=grain_rays(x+shift+n/2,z,n,span,cut,w,seed)
        crack=0
        if(w(W_CRACKS)>0) crack=grain_cracks(x+shift+n/2,z,rings,span,cells,w,seed)
        if(w(W_CHECKS)>0) crack=max(crack,grain_checks(x+shift+n/2,z,n,span,w,seed))
        crack=max(crack,hole)
        rot=0; lump=0
        if(w(W_DECAY)>0) then
            rot=rot_patches(across,uv(2),4,4*length,w(W_DECAY),seed)
            call grain_cubes(x+shift+n/2,z,rings,length,rot,seed,cube,lump)
            crack=max(crack,cube)
        end if
        out(WOOD_DENSITY)=density
        out(WOOD_ZONE)=0.5_c_float-0.25_c_float*heartness
        if(s<0.6_c_float) out(WOOD_ZONE)=0
        out(WOOD_RAY)=ray
        out(WOOD_KNOT)=knot
        out(WOOD_CRACK)=crack
        out(WOOD_FIBER)=fiber
        out(WOOD_ROT)=rot
        ! Fladerschnitt zeigt die Strahlen quer geschnitten als dunkle Linsen, der Riftschnitt als helle Spiegel.
        call compose(t,rings,density,heartness,merge(-ray,ray,cut==0),knot,rim,crack,fiber,rot,w,seed,out)
        if(lump/=0) then
            out(WOOD_HEIGHT)=out(WOOD_HEIGHT)+0.1_c_float*lump
            out(WOOD_TONE)=out(WOOD_TONE)*(1+0.25_c_float*lump)
        end if
        if(w(W_EDGE)>0) then
            ! Gebrochene Kanten eines Balkens an u = 0 und 1: Die Höhe fällt zur Kante gerundet ab (die Normale zeigt
            ! die Fase), die Kante ist etwas heller abgegriffen. Beide Ränder fallen gleich: die Kachel bleibt nahtlos.
            edge=1-smooth_curve(min(uv(1),1-uv(1))/w(W_EDGE))
            out(WOOD_HEIGHT)=out(WOOD_HEIGHT)-0.45_c_float*edge*edge
            out(WOOD_TONE)=out(WOOD_TONE)+0.12_c_float*edge*(1-out(WOOD_TONE))
        end if
    end subroutine grain_sample

    ! Schwindrisse eines Balkens: ein bis drei lange, breite Risse längs, nahe der Flächenmitte (dort liegt beim
    ! Kantholz das Mark, zu dem die Risse laufen), über 50–95 % der Kachellänge mit spitzen Enden, langsam
    ! gewellt. Ein Riss, der über den Kachelrand in v läuft, setzt sich in der nächsten Kachel fort (periodisch).
    pure function grain_checks(px, z, n, span, w, seed) result(crack)
        real(c_float), intent(in) :: px, z, n, span, w(WOOD_VALUES)
        integer, intent(in) :: seed
        real(c_float) :: crack, cx, start, extent, along, tz, half, wiggle, distance
        integer :: count, k, h, check_seed
        crack=0
        check_seed=cell_seed_of(seed,LANE_CHECK,0)
        count=1+int(3*w(W_CHECKS)*noise(check_seed,1))
        do k=1,count
            h=cell_seed_of(check_seed,k,0)
            start=noise(h,1)*span
            extent=(0.5_c_float+0.45_c_float*noise(h,2))*span
            along=modulo(z-start,span)
            if(along>=extent) cycle
            tz=along/extent
            cx=(0.5_c_float+0.4_c_float*(noise(h,3)-0.5_c_float))*n
            wiggle=0.6_c_float*(2*lattice(modulo(z,span)/span*8,real(k,c_float),8,16,cell_seed_of(check_seed,1,0))-1)
            half=(0.1_c_float+0.5_c_float*w(W_CHECKS))*(0.6_c_float+0.4_c_float*noise(h,4))*sqrt(4*tz*(1-tz))
            distance=abs(modulo(px-cx-wiggle+n/2,n)-n/2)
            crack=max(crack,1-smooth_curve((distance-half)/0.1_c_float+0.5_c_float))
        end do
    end function grain_checks

    ! Fäule in Flecken: großes periodisches Rauschen über der Kachel (nx × ny Zellen), mit decay wachsend; auch die
    ! gesunden Stellen bleiben bei starker Fäule angegriffen. across, along in Kachelbruchteilen 0..1.
    pure function rot_patches(across, along, nx, ny, decay, seed) result(rot)
        real(c_float), intent(in) :: across, along, decay
        integer, intent(in) :: nx, ny, seed
        real(c_float) :: rot, patch
        patch=fbm(across*real(nx,c_float),along*real(ny,c_float),nx,ny,cell_seed_of(seed,LANE_ROT,0),3,0.5_c_float)
        rot=decay*(0.3_c_float+0.7_c_float*smooth_curve((patch-0.62_c_float+0.4_c_float*decay)/0.2_c_float))
    end function rot_patches

    ! Würfelbruch der Braunfäule im Längsholz: Längsrisse zwischen Spalten von etwa drei Ringen Breite, in jeder
    ! Spalte Querrisse in eigenem Versatz (wie Mauerwerk), schräg und gewellt, manche nur über einen Teil der
    ! Spalte; Breite je Riss gestreut, offen erst, wo die Fäule genug ist, breiter mit der Fäule. lump ist die
    ! Höhenlage (−½..½): Die Spalten sacken verschieden ein. px Querlage ab Kachelrand, z Länge, beide
    ! in Ringen; periodisch.
    pure subroutine grain_cubes(px, z, rings, length, rot, seed, crack, lump)
        real(c_float), intent(in) :: px, z, rot
        integer, intent(in) :: rings, length, seed
        real(c_float), intent(out) :: crack, lump
        real(c_float) :: n, span, width, height, open, half, lane, lon, centre, tilt, phase, row, gap, reach, edge
        real(c_float) :: bound(-1:2), spread(-1:2), base
        integer :: nx, nz, ci, k, col, j, cube_seed, h
        crack=0; lump=0
        open=smooth_curve((rot-0.2_c_float)/0.3_c_float)
        if(open<=0) return
        n=real(rings,c_float)
        span=n*real(length,c_float)
        nx=max(1,nint(n/3))
        nz=max(1,nint(span/4))
        width=n/real(nx,c_float); height=span/real(nz,c_float)
        cube_seed=cell_seed_of(seed,LANE_CUBE,0)
        base=(0.04_c_float+0.12_c_float*rot)*open
        ci=floor(px/width)
        ! Spaltengrenzen mit Versatz je Grenze und zwei Wellen längs; die Wellen sind je Grenze periodisch in z.
        do k=-1,2
            h=cell_seed_of(cube_seed,modulo(ci+k,nx),0)
            lane=0.3_c_float*(2*lattice(z/height*2,real(modulo(ci+k,nx),c_float),2*nz,max(1,nx), &
                cell_seed_of(cube_seed,1,0))-1)+0.12_c_float*(2*lattice(z/height*7,real(modulo(ci+k,nx),c_float), &
                7*nz,max(1,nx),cell_seed_of(cube_seed,1,1))-1)
            bound(k)=(real(ci+k,c_float)+0.6_c_float*(noise(h,1)-0.5_c_float))*width+lane
            spread(k)=0.5_c_float+noise(h,2)
        end do
        lon=huge(lon)
        do k=-1,2
            lon=min(lon,abs(px-bound(k))-base*spread(k))
        end do
        col=ci
        if(px<bound(0)) then
            col=ci-1
        else if(px>=bound(1)) then
            col=ci+1
        end if
        ! Querrisse der Spalte col: eigener Versatz, je Riss schräg; ein Teil reicht nur von einer Seite herein.
        h=cell_seed_of(cube_seed,modulo(col,nx),1)
        phase=noise(h,1)
        centre=(real(col,c_float)+0.5_c_float)*width
        row=z/height-phase
        j=floor(row)
        crack=open*(1-smooth_curve(lon/0.12_c_float+0.5_c_float))
        do k=j-1,j+1
            h=cell_seed_of(cube_seed,modulo(col,nx),2+modulo(k,nz))
            tilt=0.5_c_float*(noise(h,1)-0.5_c_float)
            gap=z-(real(k,c_float)+phase+0.4_c_float*(noise(h,2)-0.5_c_float))*height-tilt*(px-centre)
            ! Teilrisse: von links oder rechts bis reach der Spaltenbreite, mit spitzem Ende.
            reach=merge(1.5_c_float,0.35_c_float+0.5_c_float*noise(h,3),noise(h,4)<0.6_c_float)
            edge=(px-centre)/width+0.5_c_float
            if(noise(h,5)<0.5_c_float) edge=1-edge
            edge=smooth_curve((reach-edge)/0.15_c_float)
            half=0.8_c_float*base*(0.5_c_float+noise(h,6))*edge
            crack=max(crack,open*edge*(1-smooth_curve((abs(gap)-half)/0.12_c_float+0.5_c_float)))
        end do
        ! Höhenlage stetig je Spalte (Längsrisse trennen die Spalten immer, Querrisse nicht immer ganz).
        lump=open*(lattice(z/height*2,real(modulo(col,nx),c_float),2*nz,max(1,nx),cell_seed_of(cube_seed,3,0)) &
            -0.5_c_float)
    end subroutine grain_cubes

    ! Äste in einem Zellgitter über der Kachel. Die Faser umströmt jeden Ast wie eine Strömung einen Zylinder
    ! (Stromfunktion x·(1−R²/r²)), abgeklungen bis 2,5 R; innen steht sie still. Liefert die Querverschiebung
    ! und den nächsten Ast (Abstand in Astradien), dessen Ringfeld grain_sample darüberlegt. Maske, dunkler Rand
    ! toter Äste und Astloch sind Maxima über alle Äste und damit stetig.
    pure subroutine knot_flow(x, z, n, span, cut, w, seed, shift, found, best, knot_x, knot_z, knot_r, &
        knot_radius, knot, rim, hole)
        real(c_float), intent(in) :: x, z, n, span, w(WOOD_VALUES)
        integer, intent(in) :: cut, seed
        real(c_float), intent(inout) :: shift, best, knot_x, knot_z, knot_r, knot_radius, knot, rim, hole
        logical, intent(inout) :: found
        real(c_float) :: width, height, cx, cz, radius, elong, dx, dz, r2, r, reach, window
        integer :: across, along, ci, cj, di, dj, i, j, h, knot_seed
        ! Zellen von etwa fünf (quer) und sechs (längs) Astradien: knots ist der Anteil besetzter Zellen.
        across=max(1,min(64,int(n/(5*w(W_KNOT_SIZE)))))
        along=max(1,min(4096,int(span/(6*w(W_KNOT_SIZE)))))
        width=n/real(across,c_float)
        height=span/real(along,c_float)
        ci=floor((x+n/2)/width); cj=floor(z/height)
        knot_seed=cell_seed_of(seed,LANE_KNOT,0)
        do dj=-1,1
            do di=-1,1
                i=ci+di; j=cj+dj
                h=cell_seed_of(knot_seed,modulo(i,across),modulo(j,along))
                if(noise(h,1)>=w(W_KNOTS)) cycle
                cx=(real(i,c_float)+0.2_c_float+0.6_c_float*noise(h,2))*width-n/2
                cz=(real(j,c_float)+0.2_c_float+0.6_c_float*noise(h,3))*height
                radius=w(W_KNOT_SIZE)*(0.6_c_float+0.8_c_float*noise(h,4))
                ! Flach gesägt: rund bis längs oval; stehend: quer gestreckter Flügelast.
                if(cut==0) then
                    elong=1.2_c_float+0.6_c_float*noise(h,5)
                else
                    elong=0.35_c_float+0.2_c_float*noise(h,5)
                end if
                dx=x-cx; dz=(z-cz)/elong
                r2=dx*dx+dz*dz
                r=sqrt(r2)
                reach=2.5_c_float*radius
                if(r>=reach) cycle
                window=(1-(r/reach)**2)**2
                if(r>radius) then
                    shift=shift-dx*radius*radius/r2*window
                else
                    shift=shift-dx*window
                end if
                knot=max(knot,1-smooth_curve((r-radius)/0.4_c_float+0.5_c_float))
                if(noise(h,6)<w(W_DEAD)) then
                    rim=max(rim,1-smooth_curve(abs(r-radius)/0.25_c_float))
                    if(noise(h,7)<w(W_HOLES)) hole=max(hole,1-smooth_curve((r-0.8_c_float*radius)/0.25_c_float &
                        +0.5_c_float))
                end if
                if(r/radius>=best) cycle
                best=r/radius
                found=.true.
                knot_x=cx; knot_z=cz; knot_r=r; knot_radius=radius
            end do
        end do
    end subroutine knot_flow

    ! Markstrahlen im Längsholz: flach gesägt kleine längliche Linsen, stehend breite quer liegende Spiegel.
    ! px = Querlage ab Kachelrand (Ringe, gelenkt), z = Länge (Ringe). Eine Linse je Zelle, ganz in ihr.
    pure function grain_rays(px, z, n, span, cut, w, seed) result(ray)
        real(c_float), intent(in) :: px, z, n, span, w(WOOD_VALUES)
        integer, intent(in) :: cut, seed
        real(c_float) :: ray, across, along, width, height, cx, cz, q
        integer :: nx, nz, i, j, h
        ray=0
        if(cut==0) then
            across=0.08_c_float+0.25_c_float*w(W_RAY_SIZE)
            along=0.4_c_float+4*w(W_RAY_SIZE)
        else
            across=0.4_c_float+5*w(W_RAY_SIZE)
            along=0.15_c_float+0.4_c_float*w(W_RAY_SIZE)
        end if
        nx=max(1,min(2048,int(n/(2.4_c_float*across))))
        nz=max(1,min(8192,int(span/(2.4_c_float*along))))
        width=n/real(nx,c_float); height=span/real(nz,c_float)
        i=floor(px/width); j=floor(z/height)
        h=cell_seed_of(cell_seed_of(seed,LANE_RAY,0),modulo(i,nx),modulo(j,nz))
        if(noise(h,1)>=w(W_RAYS)) return
        cx=(real(i,c_float)+0.5_c_float+(noise(h,2)-0.5_c_float)*max(0.0_c_float,1-2.2_c_float*across/width))*width
        cz=(real(j,c_float)+0.5_c_float+(noise(h,3)-0.5_c_float)*max(0.0_c_float,1-2.2_c_float*along/height))*height
        q=sqrt(((px-cx)/across)**2+((z-cz)/along)**2)
        ray=1-smooth_curve((q-0.55_c_float)/0.45_c_float)
    end function grain_rays

    ! Trockenrisse längs der Faser: je Zelle höchstens einer, an beiden Enden spitz, leicht gewellt.
    pure function grain_cracks(px, z, rings, span, cells, w, seed) result(crack)
        real(c_float), intent(in) :: px, z, span, w(WOOD_VALUES)
        integer, intent(in) :: rings, cells, seed
        real(c_float) :: crack, n, width, height, cx, start, finish, fz, tz, half, wiggle, distance
        integer :: nx, ci, cj, di, i, h, crack_seed
        crack=0
        n=real(rings,c_float)
        nx=max(1,rings/3)
        width=n/real(nx,c_float); height=span/real(cells,c_float)
        ci=floor(px/width); cj=floor(z/height)
        fz=z/height-real(cj,c_float)
        crack_seed=cell_seed_of(seed,LANE_CRACK,0)
        do di=-1,1
            i=ci+di
            h=cell_seed_of(crack_seed,modulo(i,nx),modulo(cj,cells))
            if(noise(h,1)>=0.15_c_float+0.6_c_float*w(W_CRACKS)) cycle
            start=0.3_c_float*noise(h,3)
            finish=0.7_c_float+0.3_c_float*noise(h,4)
            if(fz<=start.or.fz>=finish) cycle
            tz=(fz-start)/(finish-start)
            cx=(real(i,c_float)+0.15_c_float+0.7_c_float*noise(h,2))*width
            wiggle=0.25_c_float*(2*lattice(fz*6,real(i,c_float),6,max(1,nx),cell_seed_of(crack_seed,1,0))-1)
            half=(0.05_c_float+0.15_c_float*w(W_CRACKS))*(1+w(W_WEATHER))*4*tz*(1-tz)
            distance=abs(px-cx-wiggle)
            crack=max(crack,1-smooth_curve((distance-half)/0.08_c_float+0.5_c_float))
        end do
    end function grain_cracks

    ! Stirnholz: Scheibe mit Radius 0,5 um die Kachelmitte, Rinde außen, Mark nach eccentric versetzt. Die Ringe
    ! sind Bruchteile des Weges vom Mark zum Umriss (exzentrische Ringe), junge Ringe nach growth breiter.
    pure subroutine end_sample(uv, rings, octaves, gain, wobble, spread, w, seed, out)
        real(c_float), intent(in) :: uv(2), gain, wobble, spread, w(WOOD_VALUES)
        integer, intent(in) :: rings, octaves, seed
        real(c_float), intent(out) :: out(WOOD_CHANNELS)
        real(c_float), parameter :: DISC=0.5_c_float
        real(c_float) :: n, cambium, centre(2), offset(2), d(2), dir(2), dist, along, inner, tc, to, outline, rho, outer
        real(c_float) :: tau, growth, total, g, b, root, s, t, f, density, heartness, ray, crack, fiber, bark_noise
        real(c_float) :: bast_end, heart, rot
        integer :: h
        n=real(rings,c_float)
        cambium=DISC*(1-w(W_BARK))
        h=cell_seed_of(seed,LANE_PITH,0)
        offset=[2*noise(h,1)-1,2*noise(h,2)-1]
        if(sqrt(offset(1)**2+offset(2)**2)<1.0e-3_c_float) offset=[1.0_c_float,0.0_c_float]
        offset=offset/sqrt(offset(1)**2+offset(2)**2)
        centre=0.5_c_float+w(W_ECCENTRIC)*cambium*offset
        d=uv-centre
        dist=sqrt(d(1)*d(1)+d(2)*d(2))
        if(dist>1.0e-6_c_float) then
            dir=d/dist
        else
            dir=[1.0_c_float,0.0_c_float]
        end if
        ! Weg vom Mark entlang dir bis zum Kambium bzw. zum Außenrand (Kreis um die Kachelmitte).
        along=dot_product(centre-0.5_c_float,dir)
        inner=sum((centre-0.5_c_float)**2)
        tc=-along+sqrt(max(0.0_c_float,along*along-inner+cambium*cambium))
        to=-along+sqrt(max(0.0_c_float,along*along-inner+DISC*DISC))
        outline=1+0.05_c_float*min(1.0_c_float,wobble) &
            *(2*lattice(4+4*dir(1),4+4*dir(2),8,8,cell_seed_of(seed,LANE_OUTLINE,0))-1)
        tc=min(tc*outline,to)
        rho=dist/max(tc,1.0e-6_c_float)
        outer=dist/max(to,1.0e-6_c_float)
        out=0
        if(outer>=1) then
            out(WOOD_ZONE)=1 ! Außerhalb der Scheibe: alles null, Zone wie Rinde; Alpha über den Knoten radial.
            return
        end if
        ! Wachstumskurve G(s) = s + growth·τ·s/(τ+s), aufgelöst nach s (stabile Form der quadratischen Lösung).
        growth=w(W_GROWTH)
        tau=max(1.0_c_float,0.15_c_float*n)
        total=n+growth*tau*n/(tau+n)
        g=min(rho,1.0_c_float)*total
        b=tau*(1+growth)-g
        root=sqrt(b*b+4*g*tau)
        if(b>0) then
            s=2*g*tau/(b+root)
        else
            s=(root-b)/2
        end if
        s=s+wobble*min(1.0_c_float,s/3)*(2*fbm(uv(1)*5,uv(2)*5,5,5,cell_seed_of(seed,LANE_WOBBLE,0),octaves,gain)-1)
        if(rho>1) s=n+(rho-1)*n ! Außerhalb des Kambiums nur noch Rinde; Ringzeit ohne Bedeutung.
        t=ring_time(s,rings,spread,seed)
        f=t-real(floor(t),c_float)
        density=ring_density(f,w(W_LATE),w(W_SOFT))
        heart=w(W_HEART)+1.5_c_float*(2*lattice(4+3*dir(1),4+3*dir(2),8,8,cell_seed_of(seed,LANE_HEART,0))-1)
        heartness=0
        if(w(W_HEART)>0) heartness=1-smooth_curve((s-heart)/1.5_c_float+0.5_c_float)
        fiber=lattice(uv(1)*160,uv(2)*160,160,160,cell_seed_of(seed,LANE_FIBER,0))*(1-0.6_c_float*density)
        ray=0
        if(w(W_RAYS)>0) ray=end_rays(d,rho,w,seed)
        crack=0
        if(w(W_CRACKS)>0) crack=end_cracks(d,rho,w,seed)
        if(w(W_CHECKS)>0) crack=max(crack,end_checks(d,rho,w,seed))
        rot=0
        if(w(W_DECAY)>0.and.rho<=1) then
            rot=rot_patches(uv(1),uv(2),4,4,w(W_DECAY),seed)
            crack=max(crack,end_cubes(d,t,n*dist/max(tc,1.0e-6_c_float),rot,seed))
        end if
        out(WOOD_DENSITY)=density
        out(WOOD_ZONE)=0.5_c_float-0.25_c_float*heartness
        out(WOOD_RAY)=ray
        out(WOOD_CRACK)=crack
        out(WOOD_FIBER)=fiber
        out(WOOD_ROT)=rot
        call compose(t,rings,density,heartness,ray,0.0_c_float,0.0_c_float,crack,fiber,rot,w,seed,out)
        ! Mark: kleiner dunkler, weicher Kern.
        if(s<0.6_c_float) then
            out(WOOD_ZONE)=0
            out(WOOD_TONE)=0.38_c_float*(1-0.9_c_float*crack)
            out(WOOD_HEIGHT)=out(WOOD_HEIGHT)-0.06_c_float
        end if
        if(rho>1) then
            ! Bast als heller Saum, dann rissige Borke.
            bast_end=1+0.18_c_float*(to/tc-1)
            bark_noise=fbm(uv(1)*24,uv(2)*24,24,24,cell_seed_of(seed,LANE_BARK,0),3,0.5_c_float)
            out(WOOD_DENSITY)=0; out(WOOD_RAY)=0; out(WOOD_FIBER)=bark_noise; out(WOOD_ROT)=0
            if(rho<bast_end) then
                out(WOOD_ZONE)=0.75_c_float
                out(WOOD_TONE)=0.7_c_float*(1-0.9_c_float*crack)
                out(WOOD_HEIGHT)=0.6_c_float-0.55_c_float*crack
            else
                out(WOOD_ZONE)=1
                out(WOOD_TONE)=(0.04_c_float+0.14_c_float*bark_noise)*(1-0.6_c_float*crack)
                out(WOOD_HEIGHT)=0.42_c_float+0.36_c_float*bark_noise-0.3_c_float*crack
            end if
        end if
    end subroutine end_sample

    ! Markstrahlen im Stirnholz: drei Lagen von Sektoren, äußere Lagen setzen später ein (neue Strahlen beim
    ! Dickenwachstum). Abstand senkrecht zur Strahlrichtung in Kachelmaß, Breite nach ray-size.
    pure function end_rays(d, rho, w, seed) result(ray)
        real(c_float), intent(in) :: d(2), rho, w(WOOD_VALUES)
        integer, intent(in) :: seed
        real(c_float) :: ray, a, centre, start, half, perp, fade, dir(2)
        integer :: level, sectors, i, di, k, h
        ray=0
        if(rho>1) return
        a=diamond(d)
        half=0.0012_c_float+0.006_c_float*w(W_RAY_SIZE)
        do level=0,2
            sectors=(8+nint(40*w(W_RAYS)))*2**level
            i=floor(a/4*real(sectors,c_float))
            do di=-1,1
                k=modulo(i+di,sectors)
                h=cell_seed_of(cell_seed_of(seed,LANE_RAY,level),k,0)
                if(noise(h,1)>0.85_c_float) cycle
                start=real(level,c_float)/3+0.03_c_float+0.25_c_float*noise(h,3)
                if(rho<start) cycle
                centre=(real(k,c_float)+0.5_c_float+0.6_c_float*(noise(h,2)-0.5_c_float))*4/real(sectors,c_float)
                dir=diamond_direction(centre)
                if(dot_product(d,dir)<=0) cycle
                perp=abs(d(1)*dir(2)-d(2)*dir(1))
                fade=smooth_curve((rho-start)/0.06_c_float)
                ray=max(ray,fade*(1-smooth_curve((perp-half)/0.0025_c_float+0.5_c_float)))
            end do
        end do
    end function end_rays

    ! Trockenrisse im Stirnholz: Keile vom Rand nach innen (außen breit, innen spitz, gezackt), dazu bei stärkerer
    ! Rissneigung kurze Kernrisse vom Mark aus.
    pure function end_cracks(d, rho, w, seed) result(crack)
        real(c_float), intent(in) :: d(2), rho, w(WOOD_VALUES)
        integer, intent(in) :: seed
        real(c_float) :: crack, widest, dir(2), inner, half, perp, jag, finish
        integer :: count, k, h, crack_seed
        crack=0
        crack_seed=cell_seed_of(seed,LANE_CRACK,0)
        widest=0.003_c_float+0.012_c_float*w(W_CRACKS)
        count=int(w(W_CRACKS)*6+noise(crack_seed,1))
        do k=1,count
            h=cell_seed_of(crack_seed,k,0)
            dir=diamond_direction(4*noise(h,1))
            if(dot_product(d,dir)<=0) cycle
            inner=1-(0.2_c_float+0.55_c_float*noise(h,2))*(0.4_c_float+0.6_c_float*w(W_CRACKS))
            if(rho<=inner) cycle
            half=widest*min(1.0_c_float,(rho-inner)/(1-inner))
            jag=0.0025_c_float*(2*lattice(rho*30,real(k,c_float),30,64,cell_seed_of(crack_seed,2,0))-1)
            perp=abs(d(1)*dir(2)-d(2)*dir(1)+jag)
            crack=max(crack,1-smooth_curve((perp-half)/0.002_c_float+0.5_c_float))
        end do
        if(w(W_CRACKS)<=0.2_c_float) return
        count=1+int(2*noise(crack_seed,2))
        do k=1,count
            h=cell_seed_of(crack_seed,k,1)
            dir=diamond_direction(4*noise(h,1))
            if(dot_product(d,dir)<=0) cycle
            finish=0.08_c_float+0.25_c_float*noise(h,2)*w(W_CRACKS)
            if(rho>=finish) cycle
            half=0.7_c_float*widest*(1-rho/finish)
            perp=abs(d(1)*dir(2)-d(2)*dir(1))
            crack=max(crack,1-smooth_curve((perp-half)/0.002_c_float+0.5_c_float))
        end do
    end function end_cracks

    ! Schwindrisse im Stirnholz eines Balkens: ein bis zwei breite Risse vom Rand fast bis zum Mark, außen am
    ! breitesten, leicht gezackt (Gegenstück zu grain_checks).
    pure function end_checks(d, rho, w, seed) result(crack)
        real(c_float), intent(in) :: d(2), rho, w(WOOD_VALUES)
        integer, intent(in) :: seed
        real(c_float) :: crack, dir(2), inner, half, perp, jag
        integer :: count, k, h, check_seed
        crack=0
        if(rho>1) return
        check_seed=cell_seed_of(seed,LANE_CHECK,0)
        count=1+int(2*w(W_CHECKS)*noise(check_seed,2))
        do k=1,count
            h=cell_seed_of(check_seed,k,1)
            dir=diamond_direction(4*noise(h,1))
            if(dot_product(d,dir)<=0) cycle
            inner=0.05_c_float+0.15_c_float*noise(h,2)
            if(rho<=inner) cycle
            half=(0.004_c_float+0.012_c_float*w(W_CHECKS))*sqrt((rho-inner)/(1-inner))
            jag=0.003_c_float*(2*lattice(rho*24,real(k,c_float),24,8,cell_seed_of(check_seed,2,0))-1)
            perp=abs(d(1)*dir(2)-d(2)*dir(1)+jag)
            crack=max(crack,1-smooth_curve((perp-half)/0.002_c_float+0.5_c_float))
        end do
    end function end_checks

    ! Würfelbruch im Stirnholz: Risse entlang jeder vierten Ringgrenze (Lage je Scheibe gewürfelt) und radiale Risse
    ! dazwischen, je Band etwa vier Ringe Bogen auseinander und je Band versetzt. t Ringzeit, radius Abstand vom
    ! Mark in Ringen (für die Bogenlänge), d Weg vom Mark in Kachelmaß.
    pure function end_cubes(d, t, radius, rot, seed) result(crack)
        real(c_float), intent(in) :: d(2), t, radius, rot
        integer, intent(in) :: seed
        real(c_float), parameter :: CUBE=4.0_c_float
        real(c_float) :: crack, open, half, shifted, ring_gap, a, centre, perp, dist, dir(2), offset
        integer :: band, sectors, m, k, h, cube_seed
        crack=0
        open=smooth_curve((rot-0.2_c_float)/0.3_c_float)
        if(open<=0) return
        cube_seed=cell_seed_of(seed,LANE_CUBE,0)
        offset=real(int(CUBE*noise(cube_seed,1)),c_float)
        shifted=(t+offset)/CUBE
        band=floor(shifted)
        half=(0.04_c_float+0.12_c_float*rot)*open
        ! Abstand zur nächsten Grenze in Ringen (Ringzeit ≈ Ringe).
        ring_gap=CUBE*min(shifted-real(band,c_float),real(band+1,c_float)-shifted)
        ! Radiale Risse: Umfang in der Mitte des Bandes, 2π·(band + ½)·CUBE, geteilt durch CUBE.
        sectors=max(3,nint(6.2831853_c_float*(real(band,c_float)+0.5_c_float)))
        dist=sqrt(d(1)*d(1)+d(2)*d(2))
        if(dist<=0) return
        a=diamond(d)
        m=floor(a/4*real(sectors,c_float))
        ! Ringrisse nicht überall: je Sektor fehlt etwa jeder vierte (unregelmäßigere Stücke).
        h=cell_seed_of(cube_seed,band,4096+modulo(m,sectors))
        if(noise(h,1)<0.75_c_float) crack=open*(1-smooth_curve((ring_gap-half)/0.12_c_float+0.5_c_float))
        do k=m-1,m+1
            h=cell_seed_of(cube_seed,band,2+modulo(k,sectors))
            centre=(real(k,c_float)+0.3_c_float*(noise(h,1)-0.5_c_float))*4/real(sectors,c_float)
            dir=diamond_direction(centre)
            if(dot_product(d,dir)<=0) cycle
            ! Senkrechter Abstand zum Strahl, von Kachelmaß in Ringe umgerechnet.
            perp=abs(d(1)*dir(2)-d(2)*dir(1))*radius/dist
            crack=max(crack,open*(1-smooth_curve((perp-half)/0.12_c_float+0.5_c_float)))
        end do
    end function end_cubes

    ! Fertiger Farbschlüssel (0 dunkel … 1 hell) und fertige Höhe aus den Rohgrößen. Verwitterung wäscht das
    ! Frühholz aus: Spätholz und Faser stehen als Rippen vor, Risse öffnen sich, die Farbe gleicht sich an.
    ! ray < 0 dunkelt (quer geschnittene Strahlen), ray > 0 hellt auf. Fäule (rot) dunkelt, nimmt den Ringen den
    ! Kontrast, wäscht die Faser aus (Rillen in Farbe und Höhe) und lässt die Fläche einsinken.
    pure subroutine compose(t, rings, density, heartness, ray, knot, rim, crack, fiber, rot, w, seed, out)
        real(c_float), intent(in) :: t, density, heartness, ray, knot, rim, crack, fiber, rot, w(WOOD_VALUES)
        integer, intent(in) :: rings, seed
        real(c_float), intent(inout) :: out(WOOD_CHANNELS)
        real(c_float) :: tone, height, ring_tone, weather
        weather=w(W_WEATHER)
        ring_tone=hash(cell_seed_of(seed,LANE_TONE,0),modulo(floor(t),rings),0)
        tone=0.85_c_float-0.5_c_float*(1-0.7_c_float*weather)*(1-0.6_c_float*rot)*density &
            +0.1_c_float*(ring_tone-0.5_c_float)
        tone=tone*(1-0.35_c_float*heartness)
        tone=tone+(0.12_c_float+0.14_c_float*weather+0.2_c_float*rot)*(fiber-0.5_c_float)
        tone=tone*(1-0.5_c_float*rot)
        if(ray>0) then
            tone=tone+0.25_c_float*ray*(1-tone)
        else
            tone=tone*(1+0.4_c_float*ray)
        end if
        tone=tone*(1-0.45_c_float*knot)
        tone=tone*(1-0.85_c_float*rim)
        tone=tone*(1-0.9_c_float*crack)
        height=0.62_c_float+(0.02_c_float+0.12_c_float*weather)*(2*density-1)
        height=height+(0.01_c_float+0.12_c_float*weather+0.15_c_float*rot)*(fiber-0.5_c_float)-0.06_c_float*rot
        height=height+0.03_c_float*knot+0.02_c_float*weather*abs(ray)-0.1_c_float*rim-0.55_c_float*crack
        out(WOOD_TONE)=tone
        out(WOOD_HEIGHT)=height
    end subroutine compose
end module procedural_wood
