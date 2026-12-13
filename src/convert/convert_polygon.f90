! Float64-Lochpolygone: geprüfte sichtbare Brücken und deterministisches Ear-Clipping.
module convert_polygon
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: triangulate_polygon
    integer, parameter :: MAX_POLYGON_POINTS=4096,MAX_POLYGON_RINGS=65
contains
    pure real(real64) function turn(a,b,c) result(value)
        real(real64), intent(in) :: a(2),b(2),c(2)
        value=(b(1)-a(1))*(c(2)-a(2))-(b(2)-a(2))*(c(1)-a(1))
    end function
    pure integer function orientation(a,b,c) result(sign)
        real(real64), intent(in) :: a(2),b(2),c(2)
        real(real64) :: left,right,error
        left=(b(1)-a(1))*(c(2)-a(2));right=(b(2)-a(2))*(c(1)-a(1))
        error=16*epsilon(left)*(abs(left)+abs(right))
        sign=0
        if(left-right>error) sign=1
        if(left-right< -error) sign=-1
    end function
    pure logical function on_segment(a,b,p) result(on)
        real(real64), intent(in) :: a(2),b(2),p(2)
        on=orientation(a,b,p)==0.and.all(p>=min(a,b)).and.all(p<=max(a,b))
    end function
    pure logical function intersects(a,b,c,d) result(hit)
        real(real64), intent(in) :: a(2),b(2),c(2),d(2)
        integer :: ab_c,ab_d,cd_a,cd_b
        hit=.false.
        if(any(max(a,b)<min(c,d)).or.any(max(c,d)<min(a,b))) return
        ab_c=orientation(a,b,c);ab_d=orientation(a,b,d)
        cd_a=orientation(c,d,a);cd_b=orientation(c,d,b)
        hit=ab_c*ab_d<0.and.cd_a*cd_b<0
        hit=hit.or.on_segment(a,b,c).or.on_segment(a,b,d).or.on_segment(c,d,a).or.on_segment(c,d,b)
    end function
    pure logical function conflict(xy,a,b,c,d) result(hit)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: a,b,c,d
        integer :: axis
        hit=intersects(xy(:,a),xy(:,b),xy(:,c),xy(:,d))
        if(.not.hit) return
        if(a/=c.and.a/=d.and.b/=c.and.b/=d) return
        hit=.false.
        if(orientation(xy(:,a),xy(:,b),xy(:,c))/=0.or.orientation(xy(:,a),xy(:,b),xy(:,d))/=0) return
        ! Gemeinsamer Endpunkt ist erlaubt, eine positive kollineare Überlappung nicht.
        axis=maxloc(abs(xy(:,b)-xy(:,a)),dim=1)
        hit=min(max(xy(axis,a),xy(axis,b)),max(xy(axis,c),xy(axis,d))) &
            >max(min(xy(axis,a),xy(axis,b)),min(xy(axis,c),xy(axis,d)))
    end function
    pure real(real64) function area2(xy,indices) result(area)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: indices(:)
        integer :: i,j
        area=0
        do i=1,size(indices)
            j=mod(i,size(indices))+1
            area=area+xy(1,indices(i))*xy(2,indices(j))-xy(2,indices(i))*xy(1,indices(j))
        end do
    end function
    pure logical function inside(xy,indices,p) result(in)
        real(real64), intent(in) :: xy(:,:),p(2)
        integer, intent(in) :: indices(:)
        integer :: i,j,side
        real(real64) :: a(2),b(2)
        in=.false.
        do i=1,size(indices)
            j=mod(i,size(indices))+1;a=xy(:,indices(i));b=xy(:,indices(j))
            if(on_segment(a,b,p)) then
                in=.false.;return
            end if
            if((a(2)>p(2)).eqv.(b(2)>p(2))) cycle
            side=orientation(a,b,p)
            if((side>0).eqv.(b(2)>a(2))) in=.not.in
        end do
    end function
    pure logical function in_cone(xy,walk,at,point) result(in)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: walk(:),at,point
        integer :: before,here,after
        before=walk(mod(at+size(walk)-2,size(walk))+1);here=walk(at);after=walk(mod(at,size(walk))+1)
        if(orientation(xy(:,before),xy(:,here),xy(:,after))>=0) then
            in=orientation(xy(:,here),xy(:,point),xy(:,before))>0 &
                .and.orientation(xy(:,point),xy(:,here),xy(:,after))>0
        else
            in=.not.(orientation(xy(:,here),xy(:,point),xy(:,after))>=0 &
                .and.orientation(xy(:,point),xy(:,here),xy(:,before))>=0)
        end if
    end function
    logical function visible(xy,order,starts,walk,at,point) result(clear)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: order(:),starts(:),walk(:),at,point
        integer :: i,j,r,a,b
        real(real64) :: middle(2)
        clear=.false.;a=walk(at);b=point
        if(.not.in_cone(xy,walk,at,b)) return
        do i=1,size(walk)
            j=mod(i,size(walk))+1
            if(conflict(xy,a,b,walk(i),walk(j))) return
        end do
        do r=1,size(starts)-1
            do i=starts(r),starts(r+1)-1
                j=starts(r)+mod(i-starts(r)+1,starts(r+1)-starts(r))
                if(conflict(xy,a,b,order(i),order(j))) return
            end do
        end do
        middle=0.5_real64*(xy(:,a)+xy(:,b))
        if(.not.inside(xy,order(starts(1):starts(2)-1),middle)) return
        do r=2,size(starts)-1
            if(inside(xy,order(starts(r):starts(r+1)-1),middle)) return
        end do
        clear=.true.
    end function
    logical function is_ear(xy,walk,before,after,alive,at) result(ear)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: walk(:),before(:),after(:),at
        logical, intent(in) :: alive(:)
        integer :: a,b,c,i,p
        a=walk(before(at));b=walk(at);c=walk(after(at));ear=.false.
        if(orientation(xy(:,a),xy(:,b),xy(:,c))<=0) return
        do i=1,size(walk)
            if(.not.alive(i)) cycle
            p=walk(i)
            ! Brücken duplizieren Ringpositionen, niemals die ursprünglichen geometrischen Kennungen.
            if(p==a.or.p==b.or.p==c) cycle
            if(orientation(xy(:,a),xy(:,b),xy(:,p))>=0.and.orientation(xy(:,b),xy(:,c),xy(:,p))>=0 &
                .and.orientation(xy(:,c),xy(:,a),xy(:,p))>=0) return
        end do
        ear=.true.
    end function
    subroutine clip(xy,walk,triangles,ok)
        real(real64), intent(in) :: xy(:,:)
        integer, intent(in) :: walk(:)
        integer, allocatable, intent(out) :: triangles(:,:)
        logical, intent(out) :: ok
        integer, allocatable :: before(:),after(:)
        logical, allocatable :: alive(:),ears(:)
        integer :: i,n,left,cursor,tries,a,c,count
        ok=.false.;n=size(walk)
        allocate(before(n),after(n),alive(n),ears(n),triangles(3,n-2))
        do i=1,n
            before(i)=mod(i+n-2,n)+1;after(i)=mod(i,n)+1
        end do
        alive=.true.
        do i=1,n
            ears(i)=is_ear(xy,walk,before,after,alive,i)
        end do
        left=n;cursor=1;count=0
        do while(left>3)
            do tries=1,left
                if(ears(cursor)) exit
                cursor=after(cursor)
            end do
            if(tries>left) return
            a=before(cursor);c=after(cursor);count=count+1
            triangles(:,count)=[walk(a),walk(cursor),walk(c)]
            alive(cursor)=.false.;after(a)=c;before(c)=a;left=left-1
            ears(a)=is_ear(xy,walk,before,after,alive,a)
            ears(c)=is_ear(xy,walk,before,after,alive,c);cursor=c
        end do
        if(orientation(xy(:,walk(cursor)),xy(:,walk(after(cursor))),xy(:,walk(after(after(cursor)))))<=0) return
        triangles(:,n-2)=[walk(cursor),walk(after(cursor)),walk(after(after(cursor)))]
        ok=.true.
    end subroutine
    subroutine triangulate_polygon(points,starts,triangles,ok,error)
        real(real64), intent(in) :: points(:,:)
        integer, intent(in) :: starts(:)
        integer, allocatable, intent(out) :: triangles(:,:)
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        real(real64), allocatable :: xy(:,:)
        integer, allocatable :: order(:),walk(:),grown(:),raw(:,:),rightmost(:)
        logical, allocatable :: merged(:)
        real(real64) :: outer,expected,actual,total,distance,best,maximum
        integer :: n,rings,r,s,i,j,ni,nj,first,last,k,hole,point,at,chosen,m,count,ids(3)
        logical :: valid,reverse
        ok=.false.;error='Polygon: ungültige Ring-/Punktdaten oder überschrittenes Budget'
        n=size(points,2);rings=size(starts)-1
        if(size(points,1)/=2.or.n<3.or.n>MAX_POLYGON_POINTS.or.rings<1.or.rings>MAX_POLYGON_RINGS) return
        if(any(starts<1).or.any(starts>n+1)) return
        if(starts(1)/=1.or.starts(rings+1)/=n+1.or.any(starts(2:)-starts(:rings)<3)) return
        if(.not.all(ieee_is_finite(points))) return
        if(maxval(abs(points))>sqrt(huge(1.0_real64)/real(n,real64))/16) return
        allocate(xy(2,n));xy=points-spread(points(:,1),2,n)
        if(.not.all(ieee_is_finite(xy))) return
        if(maxval(abs(xy))>sqrt(huge(1.0_real64)/real(n,real64))/4) return
        order=[(i,i=1,n)];outer=area2(xy,order(starts(1):starts(2)-1));reverse=outer<0
        if(outer==0) return
        expected=abs(outer);total=expected
        error='Polygon: Ring kreuzt oder berührt sich selbst'
        do r=1,rings
            first=starts(r);last=starts(r+1)-1
            do i=first,last
                ni=first+mod(i-first+1,last-first+1)
                if(all(xy(:,i)==xy(:,ni))) return
                j=first+mod(i-first+last-first,last-first+1)
                if(orientation(xy(:,j),xy(:,i),xy(:,ni))==0) then
                    if(dot_product(xy(:,j)-xy(:,i),xy(:,ni)-xy(:,i))>0) return
                end if
                do j=i+1,last
                    nj=first+mod(j-first+1,last-first+1)
                    if(j==ni.or.nj==i) cycle
                    if(intersects(xy(:,i),xy(:,ni),xy(:,j),xy(:,nj))) return
                end do
            end do
            actual=area2(xy,order(first:last))
            if(actual==0) return
            if(r>1) then
                expected=expected-abs(actual);total=total+abs(actual)
            end if
            if((r==1.and.actual<0).or.(r>1.and.actual>0)) order(first:last)=order(last:first:-1)
        end do
        error='Polygon: Innenringe berühren oder schneiden sich oder liegen nicht strikt innen'
        do r=2,rings
            if(.not.inside(xy,order(starts(1):starts(2)-1),xy(:,order(starts(r))))) return
            do s=1,r-1
                if(s>1) then
                    if(inside(xy,order(starts(s):starts(s+1)-1),xy(:,order(starts(r))))) return
                    if(inside(xy,order(starts(r):starts(r+1)-1),xy(:,order(starts(s))))) return
                end if
                do i=starts(r),starts(r+1)-1
                    ni=starts(r)+mod(i-starts(r)+1,starts(r+1)-starts(r))
                    do j=starts(s),starts(s+1)-1
                        nj=starts(s)+mod(j-starts(s)+1,starts(s+1)-starts(s))
                        if(intersects(xy(:,order(i)),xy(:,order(ni)),xy(:,order(j)),xy(:,order(nj)))) return
                    end do
                end do
            end do
        end do
        if(expected<=0) return
        walk=order(starts(1):starts(2)-1)
        allocate(merged(rings),rightmost(rings));merged=.false.;merged(1)=.true.
        do r=2,rings
            rightmost(r)=starts(r)
            do i=starts(r)+1,starts(r+1)-1
                if(xy(1,order(i))>xy(1,order(rightmost(r)))) rightmost(r)=i
            end do
        end do
        error='Polygon: keine eindeutige sichtbare Lochbrücke gefunden'
        do k=2,rings
            hole=0;maximum=-huge(1.0_real64)
            do r=2,rings
                if(merged(r)) cycle
                if(xy(1,order(rightmost(r)))<=maximum) cycle
                hole=r;maximum=xy(1,order(rightmost(r)))
            end do
            point=order(rightmost(hole));best=huge(1.0_real64);chosen=0
            do at=1,size(walk)
                distance=sum((xy(:,walk(at))-xy(:,point))**2)
                if(distance>=best) cycle
                if(.not.visible(xy,order,starts,walk,at,point)) cycle
                chosen=at;best=distance
            end do
            if(chosen==0) return
            m=starts(hole+1)-starts(hole);count=size(walk)
            allocate(grown(count+m+2));grown(:chosen)=walk(:chosen)
            do i=0,m-1
                grown(chosen+1+i)=order(starts(hole)+mod(rightmost(hole)-starts(hole)+i,m))
            end do
            grown(chosen+m+1)=point;grown(chosen+m+2)=walk(chosen)
            grown(chosen+m+3:)=walk(chosen+1:);call move_alloc(grown,walk);merged(hole)=.true.
        end do
        error='Polygon: Ear-Clipping scheitert an entarteter oder unklarer Topologie'
        call clip(xy,walk,raw,valid)
        if(.not.valid) return
        actual=0
        do i=1,size(raw,2)
            ids=raw(:,i);actual=actual+turn(xy(:,ids(1)),xy(:,ids(2)),xy(:,ids(3)))
        end do
        error='Polygon: Dreiecksfläche stimmt nicht mit Außenring abzüglich Löchern überein'
        if(abs(actual-expected)>512*epsilon(actual)*real(size(walk),real64)*total) return
        if(reverse) then
            ! Feste Komponenten tauschen, ohne allokierbare Selbstzuweisung mit Vektorindex.
            do i=1,size(raw,2)
                ids=raw(:,i)
                raw(2,i)=ids(3);raw(3,i)=ids(2)
            end do
        end if
        call move_alloc(raw,triangles);ok=.true.;error=''
    end subroutine
end module convert_polygon
