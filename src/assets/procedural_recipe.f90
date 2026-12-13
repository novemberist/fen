! Ein begrenzter gerichteter Rezeptgraph: nur frühere Knoten, feste Arbeitsfelder, keine Anlage je Pixel.
module procedural_recipe
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: parallel, only: chunk_count, chunk_range
    use :: scatter, only: cell_seed_of
    use :: procedural_noise, only: fractal_noise, smooth_curve
    use :: procedural_patterns, only: pattern_value, PATTERN_BRICK, PATTERN_HEX
    use :: procedural_wood, only: wood_sample, valid_wood, WOOD_GRAIN, WOOD_END, WOOD_CHANNELS, WOOD_VALUES, &
        WOOD_DEFAULTS
    implicit none
    private
    public :: texture_recipe, texture_node, valid_recipe, recipe_key, evaluate_recipe, generate_fields, generate_volume
    ! Die Rampe live (Operation 59 der Materialprogramme) nimmt die HSV-Punkte aus derselben Rechnung.
    public :: field_kernel, hsv_of
    ! Rezept aus dem Float-Arbeitsbereich (Skript-API und Bildnamen recipe:…, images.decode_recipe_name).
    public :: recipe_from_floats
    ! Floats des Arbeitsbereichs (texture_recipe_buffer, Fennel texture_transfer.write-recipe): 688 Grundwerte, der
    ! Holzblock (689..707), Übergang und Farbraum der Rampe (708, 709), Startwert je Knoten (710..741).
    integer, parameter, public :: RECIPE_FLOATS=741, RECIPE_NODE_SEEDS=709
    integer, parameter, public :: MAX_TEXTURE_NODES=32, MAX_TEXTURE_STOPS=8
    integer, parameter, public :: MAX_TEXTURE_SIDE=2048, MAX_VOLUME_SIDE=128
    ! Startwert je Knoten: 24 Bit, damit er im Float-Arbeitsbereich der API genau bleibt.
    integer, parameter, public :: MAX_NODE_SEED=16777215
    ! Arten, die einen Startwert lesen: Rauschen 1..7 und Muster 8..15 (Holz 22/23 hat seinen eigenen, festen).
    integer, parameter :: SEEDED_LAST=15
    ! Rechnen über zwei frühere Knoten (Materialgraph): add, subtract, minimum, maximum; Ergebnis wie alle Knoten in 0..1.
    ! Letzte Knotenart (Rechenknoten 24..27); der Leser der Skript-API prüft dagegen (api_textures.read_recipe).
    integer, parameter, public :: TEXTURE_KIND_LAST=27
    integer, parameter :: MATH_FIRST=24, MATH_LAST=TEXTURE_KIND_LAST
    integer, parameter :: TEXTURE_CHUNK=65536 ! Vorläufig; mit 1 und 4 Threads zu vergleichen.
    type :: texture_node
        integer :: kind=2, period(3)=[4,4,4], octaves=1, mode=0, a=0, b=0, mask=0
        real(c_float) :: gain=0.5_c_float, warp=0, gap=0.04_c_float, bevel=0.08_c_float, offset=0.5_c_float
        real(c_float) :: jitter=0, vary=0.15_c_float, low=0, high=1, constant=0.5_c_float
        integer :: channel=0 ! Nur Holzknoten: 1..9 (procedural_wood); sonst 0.
        ! Startwert des Knotens (Materialgraph nach Name): 0..MAX_NODE_SEED streut mit cell_seed_of(Rezept, seed, 0),
        ! unabhängig vom Platz; −1 (Vorgabe) nach dem Platz im Rezept. Nur Rauschen und Muster.
        integer :: seed=-1
    end type texture_node
    type :: texture_recipe
        integer :: seed=1, count=1, stops=2, outputs(6)=[1,1,1,0,0,0]
        type(texture_node) :: nodes(MAX_TEXTURE_NODES)
        real(c_float) :: ramp(4,MAX_TEXTURE_STOPS)=0
        ! Materialgraph: Übergang der Rampe 0 linear, 1 konstant (Stufen), 2 weich (Smoothstep);
        ! Farbraum 0 RGB, 1 HSV (Farbton auf dem kürzeren Weg). Vorgaben 0 lassen Schlüssel und Bild bitgleich.
        integer :: ramp_mode=0, ramp_space=0
        real(c_float) :: rough(2)=[0.6_c_float,0.9_c_float], metal(2)=0, emission(3)=0
        real(c_float) :: normal_strength=4, ao_strength=1
        integer :: ao_radius=3
        ! Holzblock, von allen Holzknoten geteilt; wirkt und zählt im Schlüssel nur mit Holzknoten.
        real(c_float) :: wood(WOOD_VALUES)=WOOD_DEFAULTS
    end type texture_recipe
contains
    ! Kein stilles Kürzen: ungültige Rezepte werden als Ganzes abgewiesen.
    pure function valid_recipe(r) result(ok)
        type(texture_recipe), intent(in) :: r
        logical :: ok
        integer :: i
        ok=.false.
        if(r%count<1.or.r%count>MAX_TEXTURE_NODES.or.r%stops<2.or.r%stops>MAX_TEXTURE_STOPS) return
        if(any(r%outputs<0).or.any(r%outputs>r%count)) return
        if(any(r%outputs(:3)<1)) return
        if(.not.all(ieee_is_finite(r%ramp)).or..not.all(ieee_is_finite(r%rough))) return
        if(.not.all(ieee_is_finite(r%metal)).or..not.all(ieee_is_finite(r%emission))) return
        if(.not.ieee_is_finite(r%normal_strength).or..not.ieee_is_finite(r%ao_strength)) return
        if(any(r%rough<0.05_c_float).or.any(r%rough>1).or.any(r%metal<0).or.any(r%metal>1)) return
        if(any(r%emission<0).or.any(r%emission>1).or.r%normal_strength<0.or.r%normal_strength>128) return
        if(r%ao_strength<0.or.r%ao_strength>16.or.r%ao_radius<0.or.r%ao_radius>16) return
        if(any(r%ramp(:,1:r%stops)<0).or.any(r%ramp(:,1:r%stops)>1)) return
        if(r%ramp(1,1)/=0.or.r%ramp(1,r%stops)/=1) return
        if(r%ramp_mode<0.or.r%ramp_mode>2.or.r%ramp_space<0.or.r%ramp_space>1) return
        do i=2,r%stops
            if(r%ramp(1,i)<=r%ramp(1,i-1)) return
        end do
        do i=1,r%count
            associate(n=>r%nodes(i))
                if(n%kind<1.or.n%kind>MATH_LAST.or.n%kind==20.or.any(n%period<1).or.any(n%period>128)) return
                if(n%kind==WOOD_GRAIN.or.n%kind==WOOD_END) then
                    if(n%channel<1.or.n%channel>WOOD_CHANNELS.or.any([n%a,n%b,n%mask]/=0)) return
                    if(n%mode>merge(1,0,n%kind==WOOD_GRAIN)) return
                    if(.not.valid_wood(r%wood)) return
                else if(n%channel/=0) then
                    return
                end if
                if(n%octaves<1.or.n%octaves>8.or.n%mode<0.or.n%mode>2) return
                if(n%seed<-1.or.n%seed>MAX_NODE_SEED) return
                if(n%seed>=0.and.n%kind>SEEDED_LAST) return
                if(any([n%a,n%b,n%mask]<0).or.any([n%a,n%b,n%mask]>=i)) return
                if(n%kind>=16.and.n%kind<=18) then
                    if(n%a==0) return
                    if(n%kind<=17.and.n%b==0) return
                end if
                if(n%kind>=MATH_FIRST.and.(n%a==0.or.n%b==0)) return
                if(.not.all(ieee_is_finite([n%gain,n%warp,n%gap,n%bevel,n%offset,n%jitter,n%vary, &
                    n%low,n%high,n%constant]))) return
                if(n%gain<0.or.n%gain>1.or.abs(n%warp)>4) return
                if(n%gap<0.or.n%gap>0.49_c_float.or.n%bevel<0.or.n%bevel>0.5_c_float) return
                if(n%offset<0.or.n%offset>1.or.n%jitter<0.or.n%jitter>1.or.n%vary<0.or.n%vary>1) return
                if(n%low<0.or.n%high>1.or.n%low>=n%high.or.n%constant<0.or.n%constant>1) return
                if(n%kind==PATTERN_BRICK.or.n%kind==PATTERN_HEX.or.n%kind==11) then
                    if(modulo(n%period(2),2)/=0) return
                    if(n%kind==11.and.modulo(n%period(1),2)/=0) return
                end if
            end associate
        end do
        ok=.true.
    end function valid_recipe

    ! Liest ein Rezept aus den Floats des Arbeitsbereichs (1-basiert, Belegung siehe RECIPE_FLOATS) mit dem Startwert
    ! seed, count Knoten und stops Rampenpunkten; ok falsch, wenn ein Wert nicht endlich ist, ein ganzzahliges Feld
    ! keine ganze Zahl im Bereich ist oder valid_recipe das Rezept abweist (dann ist r unbestimmt). Hier statt
    ! in api_textures.read_recipe, damit der Bildleser denselben Weg nimmt.
    pure subroutine recipe_from_floats(seed, count, stops, floats, r, ok)
        integer, intent(in) :: seed, count, stops
        real(c_float), intent(in) :: floats(RECIPE_FLOATS)
        type(texture_recipe), intent(out) :: r
        logical, intent(out) :: ok
        integer :: i, b
        ok=.false.
        if(count<1.or.count>MAX_TEXTURE_NODES.or.stops<2.or.stops>MAX_TEXTURE_STOPS) return
        if(.not.all(ieee_is_finite(floats))) return
        r%seed=seed
        r%count=count
        r%stops=stops
        do i=1,r%count
            b=(i-1)*20
            ! Arten und Holzkanäle aus den Modulen statt fester Zahlen (die Rechenknoten 24..27 und der
            ! Kanal rot (9) fielen sonst hier durch); das Übrige prüft valid_recipe.
            if(.not.integer_field(floats(b+1),1,TEXTURE_KIND_LAST)) return
            if(.not.integer_field(floats(b+20),0,WOOD_CHANNELS)) return
            if(.not.all_integer(floats(b+2:b+4),1,128)) return
            if(.not.integer_field(floats(b+5),1,8)) return
            if(.not.integer_field(floats(b+6),0,2)) return
            if(.not.all_integer(floats(b+7:b+9),0,i-1)) return
            associate(n=>r%nodes(i))
                n%kind=int(floats(b+1))
                n%period=int(floats(b+2:b+4))
                n%octaves=int(floats(b+5))
                n%mode=int(floats(b+6))
                n%a=int(floats(b+7)); n%b=int(floats(b+8)); n%mask=int(floats(b+9))
                n%gain=floats(b+10); n%warp=floats(b+11)
                n%gap=floats(b+12); n%bevel=floats(b+13); n%offset=floats(b+14)
                n%jitter=floats(b+15); n%vary=floats(b+16)
                n%low=floats(b+17); n%high=floats(b+18); n%constant=floats(b+19)
                n%channel=int(floats(b+20))
                if(.not.integer_field(floats(RECIPE_NODE_SEEDS+i),0,MAX_NODE_SEED+1)) return
                n%seed=int(floats(RECIPE_NODE_SEEDS+i))-1
            end associate
        end do
        r%ramp=reshape(floats(641:672),[4,MAX_TEXTURE_STOPS])
        r%rough=floats(673:674)
        r%metal=floats(675:676)
        r%emission=floats(677:679)
        r%normal_strength=floats(680)
        r%ao_strength=floats(681)
        if(.not.integer_field(floats(682),0,16)) return
        r%ao_radius=int(floats(682))
        if(.not.all_integer(floats(683:688),0,r%count)) return
        r%outputs=int(floats(683:688))
        r%wood=floats(689:707)
        if(.not.integer_field(floats(708),0,2).or..not.integer_field(floats(709),0,1)) return
        r%ramp_mode=int(floats(708))
        r%ramp_space=int(floats(709))
        ok=valid_recipe(r)
    end subroutine recipe_from_floats

    pure function integer_field(value,low,high) result(ok)
        real(c_float), intent(in) :: value
        integer, intent(in) :: low,high
        logical :: ok
        ok=.false.
        if(.not.ieee_is_finite(value)) return
        if(value<real(low,c_float).or.value>real(high,c_float)) return
        ok=value==real(int(value),c_float)
    end function integer_field

    pure function all_integer(values,low,high) result(ok)
        real(c_float), intent(in) :: values(:)
        integer, intent(in) :: low,high
        logical :: ok
        integer :: i
        ok=.false.
        do i=1,size(values)
            if(.not.integer_field(values(i),low,high)) return
        end do
        ok=.true.
    end function all_integer

    ! Vollständiger kanonischer Schlüssel, kein verkürzter Hash und keine Dezimalrundung.
    function recipe_key(r, width, rows) result(key)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width, rows
        character(len=:), allocatable :: key
        character(len=1024) :: line
        integer :: i
        write(line,'(*(i0,":"))') width,rows,r%seed,r%count,r%stops,r%outputs(:5),r%ao_radius
        key='procedural-v1:'//trim(line)
        if(r%outputs(6)>0) then
            write(line,'(a,i0,a)') 'alpha:',r%outputs(6),':'
            key=key//trim(line)
        end if
        if(r%ramp_mode/=0.or.r%ramp_space/=0) then
            write(line,'(a,i0,a,i0,a)') 'ramp:',r%ramp_mode,':',r%ramp_space,':'
            key=key//trim(line)
        end if
        write(line,'(*(z8.8,":"))') transfer(r%rough,[0_c_int32_t],2),transfer(r%metal,[0_c_int32_t],2), &
            transfer(r%emission,[0_c_int32_t],3),transfer(r%normal_strength,0_c_int32_t), &
            transfer(r%ao_strength,0_c_int32_t),transfer(r%ramp(:,1:r%stops),[0_c_int32_t],4*r%stops)
        key=key//trim(line)
        do i=1,r%count
            associate(n=>r%nodes(i))
                write(line,'(*(i0,":"))') n%kind,n%period,n%octaves,n%mode,n%a,n%b,n%mask
                key=key//trim(line)
                write(line,'(*(z8.8,":"))') transfer([n%gain,n%warp,n%gap,n%bevel,n%offset,n%jitter,n%vary, &
                    n%low,n%high,n%constant],[0_c_int32_t],10)
                key=key//trim(line)
            end associate
        end do
        ! Holz hängt seinen Block und die Kanäle an; Rezepte ohne Holzknoten behalten ihren Schlüssel bitgleich.
        ! wood2: Umkehrpunkte gerundet; Fäule, Kantenbruch und Schwindrisse im Block (19 Werte).
        if(any(r%nodes(:r%count)%kind==WOOD_GRAIN.or.r%nodes(:r%count)%kind==WOOD_END)) then
            write(line,'(a,*(z8.8,":"))') 'wood2:',transfer(r%wood,[0_c_int32_t],WOOD_VALUES)
            key=key//trim(line)
            write(line,'(*(i0,":"))') r%nodes(:r%count)%channel
            key=key//trim(line)
        end if
        ! Startwerte je Knoten ebenso nur, wenn einer gesetzt ist (−1 für die übrigen).
        if(any(r%nodes(:r%count)%seed>=0)) then
            write(line,'(a,*(i0,":"))') 'seeds:',r%nodes(:r%count)%seed
            key=key//trim(line)
        end if
    end function recipe_key

    pure subroutine evaluate_recipe(r, uv, dimensions, fields, alpha)
        type(texture_recipe), intent(in) :: r
        real(c_float), intent(in) :: uv(3)
        integer, intent(in) :: dimensions
        ! RGB, Höhe, Rauheit, Metall, Emissionsmaske.
        real(c_float), intent(out) :: fields(7)
        real(c_float), intent(out), optional :: alpha
        real(c_float) :: nodes(MAX_TEXTURE_NODES), value, mask, blend, wood(WOOD_CHANNELS)
        integer :: i, seed, stop, wood_node
        logical :: fresh
        nodes=0
        wood_node=0
        do i=1,r%count
            associate(n=>r%nodes(i))
                if(n%seed>=0) then
                    seed=cell_seed_of(r%seed,n%seed,0)
                else
                    seed=cell_seed_of(r%seed,i,0)
                end if
                select case(n%kind)
                case(1:7)
                    value=fractal_noise(uv,n%period,seed,dimensions,n%kind,n%octaves,n%mode,n%gain,n%warp)
                case(8:15)
                    value=pattern_value(uv,n%period,seed,n%kind,n%gap,n%bevel,n%offset,n%jitter,n%vary,n%warp)
                case(16)
                    mask=n%constant
                    if(n%mask>0) mask=nodes(n%mask)
                    value=nodes(n%a)*(1-mask)+nodes(n%b)*mask
                case(17)
                    value=nodes(n%a)*nodes(n%b)
                case(18)
                    value=smooth_curve((nodes(n%a)-n%low)/(n%high-n%low))
                case(21)
                    value=1-smooth_curve((norm2(uv(:2)-0.5_c_float)-(0.5_c_float-n%bevel)) &
                        /max(n%bevel,1.0e-5_c_float))
                case(MATH_FIRST)
                    value=nodes(n%a)+nodes(n%b)
                case(MATH_FIRST+1)
                    value=nodes(n%a)-nodes(n%b)
                case(MATH_FIRST+2)
                    value=min(nodes(n%a),nodes(n%b))
                case(MATH_LAST)
                    value=max(nodes(n%a),nodes(n%b))
                case(WOOD_GRAIN,WOOD_END)
                    ! Knoten mit gleichen Holzwerten teilen eine Rechnung (mehrere Kanäle derselben Stelle).
                    fresh=wood_node==0
                    if(.not.fresh) fresh=.not.same_wood(r%nodes(wood_node),n)
                    if(fresh) call wood_sample(n%kind,uv(:2),n%period(1),n%period(2),n%period(3),n%octaves,n%mode, &
                        n%gain,n%warp,n%jitter,r%wood,cell_seed_of(r%seed,0,WOOD_GRAIN),wood)
                    wood_node=i
                    value=wood(n%channel)
                case default
                    value=n%constant
                end select
                nodes(i)=min(1.0_c_float,max(0.0_c_float,value))
            end associate
        end do
        value=nodes(r%outputs(1))
        stop=2
        do while(stop<r%stops)
            if(value<=r%ramp(1,stop)) exit
            stop=stop+1
        end do
        blend=(value-r%ramp(1,stop-1))/(r%ramp(1,stop)-r%ramp(1,stop-1))
        if(r%ramp_mode==0.and.r%ramp_space==0) then
            fields(1:3)=r%ramp(2:4,stop-1)*(1-blend)+r%ramp(2:4,stop)*blend
        else
            fields(1:3)=ramp_color(r%ramp(2:4,stop-1),r%ramp(2:4,stop),ramp_blend(blend,r%ramp_mode),r%ramp_space)
        end if
        fields(4)=nodes(r%outputs(2))
        value=nodes(r%outputs(3))
        fields(5)=r%rough(1)*(1-value)+r%rough(2)*value
        value=0
        if(r%outputs(4)>0) value=nodes(r%outputs(4))
        fields(6)=r%metal(1)*(1-value)+r%metal(2)*value
        fields(7)=0
        if(r%outputs(5)>0) fields(7)=nodes(r%outputs(5))
        if(present(alpha)) then
            alpha=1
            if(r%outputs(6)>0) alpha=nodes(r%outputs(6))
        end if
    end subroutine evaluate_recipe

    ! Übergang zwischen zwei Rampenpunkten: linear, konstant (der linke Punkt gilt bis zum nächsten) oder weich.
    pure function ramp_blend(blend, mode) result(t)
        real(c_float), intent(in) :: blend
        integer, intent(in) :: mode
        real(c_float) :: t
        select case(mode)
        case(1)
            t=0
            if(blend>=1) t=1
        case(2)
            t=blend*blend*(3-2*blend)
        case default
            t=blend
        end select
    end function ramp_blend

    ! Mischung zweier Rampenfarben in RGB oder in HSV (Farbton auf dem kürzeren Weg um den Kreis).
    pure function ramp_color(a, b, t, space) result(color)
        real(c_float), intent(in) :: a(3), b(3), t
        integer, intent(in) :: space
        real(c_float) :: color(3), ha(3), hb(3), hue
        if(space/=1) then
            color=a*(1-t)+b*t
            return
        end if
        ha=hsv_of(a)
        hb=hsv_of(b)
        if(hb(1)-ha(1)>0.5_c_float) ha(1)=ha(1)+1
        if(ha(1)-hb(1)>0.5_c_float) hb(1)=hb(1)+1
        hue=ha(1)*(1-t)+hb(1)*t
        color=rgb_of([hue-real(floor(hue),c_float),ha(2)*(1-t)+hb(2)*t,ha(3)*(1-t)+hb(3)*t])
    end function ramp_color

    pure function hsv_of(c) result(hsv)
        real(c_float), intent(in) :: c(3)
        real(c_float) :: hsv(3), high, low, d
        high=maxval(c)
        low=minval(c)
        d=high-low
        hsv=[0.0_c_float,0.0_c_float,high]
        if(high>0) hsv(2)=d/high
        if(d<=0) return
        if(high==c(1)) then
            hsv(1)=(c(2)-c(3))/d
        else if(high==c(2)) then
            hsv(1)=2+(c(3)-c(1))/d
        else
            hsv(1)=4+(c(1)-c(2))/d
        end if
        hsv(1)=hsv(1)/6
        if(hsv(1)<0) hsv(1)=hsv(1)+1
    end function hsv_of

    pure function rgb_of(hsv) result(c)
        real(c_float), intent(in) :: hsv(3)
        real(c_float) :: c(3), k(3)
        k=abs(modulo(hsv(1)*6+[0.0_c_float,4.0_c_float,2.0_c_float],6.0_c_float)-3)-1
        c=hsv(3)*(1-hsv(2)*(1-min(1.0_c_float,max(0.0_c_float,k))))
        c=min(1.0_c_float,max(0.0_c_float,c))
    end function rgb_of

    ! Holzknoten mit denselben Werten bis auf den Kanal zeigen dasselbe Holz: Ihr Startwert hängt nur am Rezept,
    ! nicht am Knotenplatz. Das Teilen der Rechnung spart deshalb nur Zeit und ändert keinen Wert.
    pure function same_wood(a, b) result(same)
        type(texture_node), intent(in) :: a, b
        logical :: same
        same=a%kind==b%kind.and.all(a%period==b%period).and.a%octaves==b%octaves.and.a%mode==b%mode &
            .and.a%gain==b%gain.and.a%warp==b%warp.and.a%jitter==b%jitter
    end function same_wood

    subroutine generate_fields(r, width, rows, fields)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width, rows
        real(c_float), allocatable, intent(out) :: fields(:,:)
        integer :: chunks, chunk, first, last
        if(.not.valid_recipe(r).or.width<1.or.rows<1.or.width>MAX_TEXTURE_SIDE.or.rows>MAX_TEXTURE_SIDE) then
            allocate(fields(7,0))
            return
        end if
        allocate(fields(7,width*rows))
        chunks=chunk_count(width*rows,TEXTURE_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
            call chunk_range(width*rows,chunks,chunk,first,last)
            call field_kernel(r,fields(:,first:last),first,width,rows)
        end do
        !$omp end parallel do
    end subroutine generate_fields

    pure subroutine field_kernel(r, fields, first, width, rows)
        type(texture_recipe), intent(in) :: r
        real(c_float), contiguous, intent(out) :: fields(:,:)
        integer, intent(in) :: first, width, rows
        integer :: i
        do concurrent(i=1:size(fields,2))
            call evaluate_recipe(r,[real(modulo(first+i-2,width),c_float)/real(width,c_float), &
                real((first+i-2)/width,c_float)/real(rows,c_float),0.0_c_float],2,fields(:,i))
        end do
    end subroutine field_kernel

    subroutine generate_volume(r, side, volume)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: side
        real(c_float), allocatable, intent(out) :: volume(:)
        integer :: chunks, chunk, first, last
        if(.not.valid_recipe(r).or.side<2.or.side>MAX_VOLUME_SIDE) then
            allocate(volume(0))
            return
        end if
        allocate(volume(side**3))
        chunks=chunk_count(size(volume),TEXTURE_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
            call chunk_range(size(volume),chunks,chunk,first,last)
            call volume_kernel(r,volume(first:last),first,side)
        end do
        !$omp end parallel do
    end subroutine generate_volume

    pure subroutine volume_kernel(r, volume, first, side)
        type(texture_recipe), intent(in) :: r
        real(c_float), contiguous, intent(out) :: volume(:)
        integer, intent(in) :: first, side
        integer :: i
        do concurrent(i=1:size(volume))
            volume(i)=volume_value(r,first+i-2,side)
        end do
    end subroutine volume_kernel

    pure function volume_value(r, index, side) result(value)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: index, side
        real(c_float) :: value, fields(7), uv(3)
        uv=real(modulo([modulo(index,side),modulo(index/side,side),index/(side*side)],side-1),c_float) &
            /real(side-1,c_float)
        call evaluate_recipe(r,uv,3,fields)
        value=fields(4)
    end function volume_value
end module procedural_recipe
