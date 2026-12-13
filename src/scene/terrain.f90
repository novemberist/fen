! Gelände aus einer Höhenkarte: ein Raster von Höhen über einem Rechteck der Welt. Hier steht die Rechenarbeit: die
! Höhe an einem Ort, die Neigung, und das Netz eines Stücks (Eckpunkte, Dreiecke) in einer gewählten Feinheit. Aus
! den Stücken macht die Engine gewöhnliche Modelle mit Detailstufen und Kollision (src/engine/api_terrain.f90).
! Wo zwei Stücke verschiedener Feinheit aneinanderstoßen, passen ihre Kanten nicht genau; jedes Stück hat deshalb
! rundum eine Schürze, die nach unten hängt und die Ritzen verdeckt.
module terrain
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    public :: terrain_field

    ! Zahlen je Eckpunkt: Ort, Normale, Texturkoordinate (wie meshes%FLOATS_PER_VERTEX).
    integer, parameter :: VERTEX_FLOATS = 8

    type :: terrain_field
        ! heights(i, j): Höhe über origin(2) an der Stelle origin + ((i - 1) * spacing(1), 0, (j - 1) * spacing(2)).
        real(c_float), allocatable :: heights(:, :)
        real(c_float) :: origin(3) = 0.0_c_float
        real(c_float) :: spacing(2) = 1.0_c_float
    contains
        procedure :: height_at
        procedure :: normal_at
        procedure :: stitched
        procedure :: chunk
    end type terrain_field

contains

    ! Höhe des Geländes in der Welt über dem Ort (x, z), zwischen den vier nächsten Höhen gemittelt; inside sagt, ob
    ! der Ort über dem Gelände liegt (sonst gilt die Höhe am nächsten Rand).
    pure subroutine height_at(self, x, z, height, inside)
        class(terrain_field), intent(in) :: self
        real(c_float), intent(in) :: x, z
        real(c_float), intent(out) :: height
        logical, intent(out) :: inside

        real(c_float) :: u, v
        integer :: i, j, nx, nz

        nx = size(self%heights, 1)
        nz = size(self%heights, 2)
        u = (x - self%origin(1)) / self%spacing(1)
        v = (z - self%origin(3)) / self%spacing(2)
        inside = u >= 0.0_c_float .and. v >= 0.0_c_float .and. u <= real(nx - 1, c_float) .and. v <= real(nz - 1, c_float)
        u = min(max(u, 0.0_c_float), real(nx - 1, c_float))
        v = min(max(v, 0.0_c_float), real(nz - 1, c_float))
        i = min(int(u) + 1, nx - 1)
        j = min(int(v) + 1, nz - 1)
        u = u - real(i - 1, c_float)
        v = v - real(j - 1, c_float)
        height = self%origin(2) + (1.0_c_float - v) * ((1.0_c_float - u) * self%heights(i, j) + u * self%heights(i + 1, j)) &
                 + v * ((1.0_c_float - u) * self%heights(i, j + 1) + u * self%heights(i + 1, j + 1))
    end subroutine height_at

    ! Die Normale des Geländes an der Rasterstelle (i, j), aus den Höhen der Nachbarn.
    pure function normal_at(self, i, j) result(n)
        class(terrain_field), intent(in) :: self
        integer, intent(in) :: i, j
        real(c_float) :: n(3)

        integer :: west, east, north, south

        west = max(i - 1, 1)
        east = min(i + 1, size(self%heights, 1))
        north = max(j - 1, 1)
        south = min(j + 1, size(self%heights, 2))
        n = [-(self%heights(east, j) - self%heights(west, j)) / (real(east - west, c_float) * self%spacing(1)), 1.0_c_float, &
             -(self%heights(i, south) - self%heights(i, north)) / (real(south - north, c_float) * self%spacing(2))]
        n = n / norm2(n)
    end function normal_at

    ! Offline-Blatt: feiner Rand in jeder Stufe, Fächer zum groben Zellinneren.
    ! self enthält einen Halo; das Blatt beginnt bei (2,2). Kein Einfluss auf chunk.
    subroutine stitched(self,cells,step,vertices,indices,error,status)
        class(terrain_field), intent(in) :: self
        integer, intent(in) :: cells,step
        real(c_float), allocatable, intent(out) :: vertices(:,:)
        integer(c_int32_t), allocatable, intent(out) :: indices(:)
        real(c_float), intent(out) :: error
        integer, intent(out) :: status
        real(c_float), allocatable :: work(:,:)
        integer(c_int32_t), allocatable :: triangles(:)
        integer, allocatable :: mapping(:,:)
        integer :: x,z,a,b,center,first,last,next,x0,z0,x1,z1,nv,ni,k,i,j
        real(c_float) :: v0(3),v1(3),v2(3),u,v,den,h,px,pz
        logical :: valid
        status=1; error=0
        if(cells<2.or.cells>256.or.step<1.or.step>8) return
        if(mod(cells,step)/=0) return
        if(step/=1.and.mod(step,2)/=0) return
        if(.not.allocated(self%heights)) return
        if(.not.all(ieee_is_finite(self%heights)).or..not.all(ieee_is_finite(self%spacing))) return
        if(any(abs(self%heights)>1e9_c_float).or.any(self%spacing>1e9_c_float)) return
        if(any(shape(self%heights)/=[cells+3,cells+3]).or.any(self%spacing<=0)) return
        allocate(work(8,2*(cells+1)**2),triangles(12*cells*cells),mapping(0:cells,0:cells))
        mapping=0; nv=0; ni=0
        do z=0,cells-step,step
            do x=0,cells-step,step
                valid=.true.
                do j=z,z+step
                    do i=x,x+step
                        if(abs(self%heights(i+2,j+2)+9999.0_c_float)<=0) valid=.false.
                    end do
                end do
                if(.not.valid) cycle
                if(step==1) then
                    a=vertex(x,z); b=vertex(x+1,z+1)
                    call triangle(a,vertex(x,z+1),b)
                    call triangle(a,b,vertex(x+1,z))
                else
                    center=vertex(x+step/2,z+step/2)
                    first=vertex(x,z); last=first
                    k=step
                    if(x==0) k=1
                    do j=z+k,z+step,k
                        next=vertex(x,j); call triangle(center,last,next); last=next
                    end do
                    k=step
                    if(z+step==cells) k=1
                    do i=x+k,x+step,k
                        next=vertex(i,z+step); call triangle(center,last,next); last=next
                    end do
                    k=step
                    if(x+step==cells) k=1
                    do j=z+step-k,z,-k
                        next=vertex(x+step,j); call triangle(center,last,next); last=next
                    end do
                    k=step
                    if(z==0) k=1
                    do i=x+step-k,x,-k
                        next=vertex(i,z); call triangle(center,last,next); last=next
                    end do
                end if
            end do
        end do
        ! Vertikaler Fehler gegen ALLE überdeckten feinen Proben, auch im Randfächer.
        do k=1,ni,3
            v0=work(1:3,triangles(k)+1); v1=work(1:3,triangles(k+1)+1); v2=work(1:3,triangles(k+2)+1)
            x0=max(0,nint(min(v0(1),v1(1),v2(1))/self%spacing(1)))
            x1=min(cells,nint(max(v0(1),v1(1),v2(1))/self%spacing(1)))
            z0=max(0,nint(min(v0(3),v1(3),v2(3))/self%spacing(2)))
            z1=min(cells,nint(max(v0(3),v1(3),v2(3))/self%spacing(2)))
            den=(v1(3)-v2(3))*(v0(1)-v2(1))+(v2(1)-v1(1))*(v0(3)-v2(3))
            do j=z0,z1
                do i=x0,x1
                    px=real(i,c_float)*self%spacing(1); pz=real(j,c_float)*self%spacing(2)
                    u=((v1(3)-v2(3))*(px-v2(1))+(v2(1)-v1(1))*(pz-v2(3)))/den
                    v=((v2(3)-v0(3))*(px-v2(1))+(v0(1)-v2(1))*(pz-v2(3)))/den
                    if(min(u,v,1-u-v)<-1e-5_c_float) cycle
                    h=u*v0(2)+v*v1(2)+(1-u-v)*v2(2)
                    error=max(error,abs(h-self%heights(i+2,j+2)))
                end do
            end do
        end do
        vertices=work(:,:nv); indices=triangles(:ni); status=0
    contains
        function vertex(i,j) result(number)
            integer, intent(in) :: i,j
            integer :: number
            real(c_float) :: normal(3)
            number=mapping(i,j)
            if(number/=0) return
            nv=nv+1; number=nv; mapping(i,j)=number
            normal=self%normal_at(i+2,j+2)
            ! Bei NoData im Normalenhalo keine künstliche Steilwand als Normale.
            if(any(abs([self%heights(i+1,j+2),self%heights(i+3,j+2), &
                        self%heights(i+2,j+1),self%heights(i+2,j+3)]+9999.0_c_float)<=0)) normal=[0.,1.,0.]
            work(:,nv)=[real(i,c_float)*self%spacing(1),self%heights(i+2,j+2),real(j,c_float)*self%spacing(2), &
                         normal,real(i,c_float)/cells,real(j,c_float)/cells]
        end function
        subroutine triangle(a,b,c)
            integer, intent(in) :: a,b,c
            triangles(ni+1:ni+3)=int([a-1,b-1,c-1],c_int32_t); ni=ni+3
        end subroutine
    end subroutine stitched

    ! Das Netz eines Stücks: die Rasterstellen i0 .. i0 + cells_x und j0 .. j0 + cells_z, jede step-te (step teilt
    ! beide Zahlen). Die Eckpunkte liegen um centre herum (ein Ort der Welt: dort steht später die Entity);
    ! Texturkoordinaten laufen über das ganze Gelände von 0 bis tiles. skirt: so tief hängt die Schürze am Rand.
    ! surface_count: so viele der Indizes gehören zur Oberfläche, die übrigen zur Schürze.
    pure subroutine chunk(self, i0, j0, cells_x, cells_z, step, centre, tiles, skirt, vertices, indices, surface_count)
        class(terrain_field), intent(in) :: self
        integer, intent(in) :: i0, j0, cells_x, cells_z, step
        real(c_float), intent(in) :: centre(3), tiles, skirt
        real(c_float), allocatable, intent(out) :: vertices(:, :)
        integer(c_int32_t), allocatable, intent(out) :: indices(:)
        integer, intent(out) :: surface_count

        integer :: nx, nz, a, b, i, j, v, k, rim, border, lower
        integer, allocatable :: edge(:)

        nx = cells_x / step + 1
        nz = cells_z / step + 1
        rim = 2 * (nx + nz) - 4
        allocate (vertices(VERTEX_FLOATS, nx * nz + rim), indices(6 * (nx - 1) * (nz - 1) + 12 * rim), edge(rim + 1))
        do b = 1, nz
            do a = 1, nx
                i = i0 + (a - 1) * step
                j = j0 + (b - 1) * step
                v = (b - 1) * nx + a
                vertices(1:3, v) = self%origin + [real(i - 1, c_float) * self%spacing(1), self%heights(i, j), &
                                                  real(j - 1, c_float) * self%spacing(2)] - centre
                vertices(4:6, v) = self%normal_at(i, j)
                vertices(7:8, v) = tiles * [real(i - 1, c_float) / real(size(self%heights, 1) - 1, c_float), &
                                            real(j - 1, c_float) / real(size(self%heights, 2) - 1, c_float)]
            end do
        end do
        ! Je Feld zwei Dreiecke, von oben gesehen gegen den Uhrzeigersinn.
        k = 0
        do b = 1, nz - 1
            do a = 1, nx - 1
                v = (b - 1) * nx + a - 1
                indices(k + 1:k + 6) = int([v, v + nx, v + nx + 1, v, v + nx + 1, v + 1], c_int32_t)
                k = k + 6
            end do
        end do
        surface_count = k

        ! Die Schürze: der Rand einmal rundum, jeder seiner Eckpunkte noch einmal tiefer, dazwischen Flächen, von
        ! beiden Seiten sichtbar (so muss niemand wissen, wo außen ist).
        border = 0
        do a = 1, nx
            border = border + 1
            edge(border) = a
        end do
        do b = 2, nz
            border = border + 1
            edge(border) = (b - 1) * nx + nx
        end do
        do a = nx - 1, 1, -1
            border = border + 1
            edge(border) = (nz - 1) * nx + a
        end do
        do b = nz - 1, 2, -1
            border = border + 1
            edge(border) = (b - 1) * nx + 1
        end do
        edge(rim + 1) = edge(1)
        do border = 1, rim
            lower = nx * nz + border
            vertices(:, lower) = vertices(:, edge(border))
            vertices(2, lower) = vertices(2, lower) - skirt
        end do
        do border = 1, rim
            a = edge(border) - 1
            b = edge(border + 1) - 1
            v = nx * nz + border - 1
            lower = nx * nz + merge(1, border + 1, border == rim) - 1
            indices(k + 1:k + 12) = int([a, v, b, b, v, lower, a, b, v, b, lower, v], c_int32_t)
            k = k + 12
        end do
    end subroutine chunk

end module terrain
