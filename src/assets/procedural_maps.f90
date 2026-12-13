! Aus Rezeptfeldern entstehen Karten; Sobel und Oberflächenpackung gehören weiterhin derived_maps.
module procedural_maps
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: parallel, only: chunk_count, chunk_range
    use :: procedural_recipe, only: texture_recipe, generate_fields, MAX_TEXTURE_SIDE, evaluate_recipe
    use :: derived_maps, only: derive_height_maps, map_byte
    implicit none
    private
    public :: texture_maps, make_maps, map_byte
    integer, parameter :: MAP_CHUNK=65536 ! Vorläufig, gleiche Stückgröße wie Rezept- und PBR-Kern.
    type :: texture_maps
        real(c_float), allocatable :: height(:,:)
        ! Optionale ausdrücklich gefilterte Ketten, über denselben Baker und Modell-Bildweg.
        integer(c_int8_t), allocatable :: albedo_mips(:),normal_mips(:),surface_mips(:)
        integer(c_int8_t), allocatable :: albedo(:,:,:), normal(:,:,:), surface(:,:,:), emission(:,:,:)
    end type texture_maps
contains
    subroutine make_maps(r,width,rows,maps)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: width,rows
        type(texture_maps), intent(out) :: maps
        type(texture_maps) :: unique
        real(c_float), allocatable :: fields(:,:),ao(:)
        integer :: chunk,chunks,first,last,nx,ny
        if(width<2.or.rows<2.or.width>MAX_TEXTURE_SIDE.or.rows>MAX_TEXTURE_SIDE) return
        nx=width-1
        ny=rows-1
        call generate_fields(r,nx,ny,fields)
        if(size(fields,2)==0) return
        allocate(ao(nx*ny),unique%height(nx,ny),unique%albedo(4,nx,ny))
        if(r%outputs(5)>0) allocate(unique%emission(4,nx,ny))
        unique%height=reshape(fields(4,:),[nx,ny])
        chunks=chunk_count(nx*ny,MAP_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
            call chunk_range(nx*ny,chunks,chunk,first,last)
            call ao_kernel(unique%height,ao(first:last),first,nx,ny,r%ao_radius,r%ao_strength)
            call color_kernel(fields,unique%albedo,first,last,nx)
            if(allocated(unique%emission)) call emission_kernel(fields,unique%emission,r%emission,first,last,nx)
        end do
        !$omp end parallel do
        call derive_height_maps(fields,ao,nx,ny,r%normal_strength,unique%normal,unique%surface)
        ! Die vollständigen Rezept-/AO-Felder werden beim Randabschluss nicht mehr gebraucht.
        deallocate(fields,ao)
        ! Der letzte Texel jeder Achse ist der erste: ausdrücklich gleiche gegenüberliegende Kartenränder.
        ! Nachbarschaftsrechnungen passieren vorher auf dem Torus ohne doppelte Proben.
        allocate(maps%height(width,rows),maps%albedo(4,width,rows),maps%normal(4,width,rows),maps%surface(4,width,rows))
        if(allocated(unique%emission)) allocate(maps%emission(4,width,rows))
        chunks=chunk_count(width*rows,MAP_CHUNK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
            call chunk_range(width*rows,chunks,chunk,first,last)
            call expand_kernel(unique,maps,first,last,width,nx,ny)
            if(r%outputs(6)>0) call alpha_kernel(r,maps%albedo,first,last,width,rows)
        end do
        !$omp end parallel do
    end subroutine make_maps

    ! Für Decals die echten Bildränder abtasten, ohne den periodischen Randabschluss der PBR-Karten zu ändern.
    pure subroutine alpha_kernel(r,pixels,first,last,width,rows)
        type(texture_recipe), intent(in) :: r
        integer(c_int8_t), intent(inout) :: pixels(:,:,:)
        integer, intent(in) :: first,last,width,rows
        integer :: i
        do concurrent(i=first:last)
            pixels(4,modulo(i-1,width)+1,(i-1)/width+1)=alpha_pixel(r,i,width,rows)
        end do
    end subroutine alpha_kernel

    pure function alpha_pixel(r,i,width,rows) result(alpha)
        type(texture_recipe), intent(in) :: r
        integer, intent(in) :: i,width,rows
        integer(c_int8_t) :: alpha
        real(c_float) :: fields(7),uv(3),value
        uv=[real(modulo(i-1,width),c_float)/real(width-1,c_float), &
            real((i-1)/width,c_float)/real(rows-1,c_float),0.0_c_float]
        call evaluate_recipe(r,uv,2,fields,value)
        alpha=map_byte(value)
    end function alpha_pixel

    pure subroutine expand_kernel(unique,maps,first,last,width,nx,ny)
        type(texture_maps), intent(in) :: unique
        type(texture_maps), intent(inout) :: maps
        integer, intent(in) :: first,last,width,nx,ny
        integer :: i
        do concurrent(i=first:last)
            call expand_pixel(unique,maps,i,width,nx,ny)
        end do
    end subroutine expand_kernel

    pure subroutine expand_pixel(unique,maps,i,width,nx,ny)
        type(texture_maps), intent(in) :: unique
        type(texture_maps), intent(inout) :: maps
        integer, intent(in) :: i,width,nx,ny
        integer :: x,y,sx,sy
        x=modulo(i-1,width)+1
        y=(i-1)/width+1
        sx=modulo(x-1,nx)+1
        sy=modulo(y-1,ny)+1
        maps%height(x,y)=unique%height(sx,sy)
        maps%albedo(:,x,y)=unique%albedo(:,sx,sy)
        maps%normal(:,x,y)=unique%normal(:,sx,sy)
        maps%surface(:,x,y)=unique%surface(:,sx,sy)
        if(allocated(maps%emission)) maps%emission(:,x,y)=unique%emission(:,sx,sy)
    end subroutine expand_pixel

    ! Kleine feste Horizontnäherung aus acht Richtungen, umlaufend; keine echte Geometrieverdeckung.
    pure function height_ao(height,x,y,width,rows,radius,strength) result(value)
        real(c_float), intent(in) :: height(:,:),strength
        integer, intent(in) :: x,y,width,rows,radius
        real(c_float) :: value,horizon,total,sample
        integer :: direction,distance,dx,dy
        integer, parameter :: directions(2,8)=reshape([1,0,1,1,0,1,-1,1,-1,0,-1,-1,0,-1,1,-1],[2,8])
        total=0
        do direction=1,8
            dx=directions(1,direction)
            dy=directions(2,direction)
            horizon=0
            do distance=1,radius
                sample=height(modulo(x-1+dx*distance,width)+1,modulo(y-1+dy*distance,rows)+1)
                horizon=max(horizon,(sample-height(x,y))/real(distance,c_float))
            end do
            total=total+horizon
        end do
        value=exp(-strength*total/8)
    end function height_ao

    pure subroutine ao_kernel(height,ao,first,width,rows,radius,strength)
        real(c_float), contiguous, intent(in) :: height(:,:)
        real(c_float), contiguous, intent(out) :: ao(:)
        real(c_float), intent(in) :: strength
        integer, intent(in) :: first,width,rows,radius
        integer :: i
        do concurrent(i=1:size(ao))
            ao(i)=height_ao(height,modulo(first+i-2,width)+1,(first+i-2)/width+1,width,rows,radius,strength)
        end do
    end subroutine ao_kernel

    pure subroutine color_kernel(fields,pixels,first,last,width)
        real(c_float), intent(in) :: fields(:,:)
        integer(c_int8_t), intent(inout) :: pixels(:,:,:)
        integer, intent(in) :: first,last,width
        integer :: i
        do concurrent(i=first:last)
            pixels(:,modulo(i-1,width)+1,(i-1)/width+1)=[map_byte(fields(1,i)),map_byte(fields(2,i)), &
                map_byte(fields(3,i)),-1_c_int8_t]
        end do
    end subroutine color_kernel

    pure subroutine emission_kernel(fields,pixels,color,first,last,width)
        real(c_float), intent(in) :: fields(:,:),color(3)
        integer(c_int8_t), intent(inout) :: pixels(:,:,:)
        integer, intent(in) :: first,last,width
        integer :: i
        do concurrent(i=first:last)
            pixels(:,modulo(i-1,width)+1,(i-1)/width+1)=[map_byte(color(1)*fields(7,i)), &
                map_byte(color(2)*fields(7,i)),map_byte(color(3)*fields(7,i)),-1_c_int8_t]
        end do
    end subroutine emission_kernel
end module procedural_maps
