! Area: convert
! Unabhängige Flächen-, Randkanten- und Lochorakel für eigene Polygone.
program convert_polygon_check
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan
    use :: convert_polygon, only: triangulate_polygon
    implicit none
    real(real64) :: points(2,12),concave(2,6),many(2,40),bad(2,12),collinear(2,5)
    integer, allocatable :: triangles(:,:)
    character(len=:), allocatable :: error
    integer :: i,j,k,r,offset,starts(11),holes
    logical :: ok
    points=reshape([0.,0.,20.,0.,20.,12.,0.,12., &
        3.,3.,3.,6.,6.,6.,6.,3.,11.,2.,15.,2.,15.,5.,11.,5.],[2,12])
    call check_polygon(points,[1,5],240.0_real64,2,4)
    call check_polygon(points,[1,5,9],231.0_real64,8,8)
    call check_polygon(points,[1,5,9,13],219.0_real64,14,12)
    call check_polygon(points(:,[4,3,2,1,5,6,7,8,9,10,11,12]),[1,5,9,13],-219.0_real64,14,12)
    bad=points+spread([730000.0_real64,5722000.0_real64],2,12)
    call check_polygon(bad,[1,5,9,13],219.0_real64,14,12)
    concave=reshape([0.,0.,8.,0.,8.,3.,3.,3.,3.,9.,0.,9.],[2,6])
    call check_polygon(concave,[1,7],42.0_real64,4,6)
    collinear=reshape([0.,0.,5.,0.,10.,0.,10.,10.,0.,10.],[2,5])
    call check_polygon(collinear,[1,6],100.0_real64,3,5)
    many(:,1:4)=reshape([0.,0.,100.,0.,100.,100.,0.,100.],[2,4]);starts(1)=1;starts(2)=5
    do holes=1,9
        offset=4*holes
        many(:,offset+1:offset+4)=reshape([real(8*holes,real64),real(7*holes,real64), &
            real(8*holes+4,real64),real(7*holes,real64),real(8*holes+4,real64),real(7*holes+4,real64), &
            real(8*holes,real64),real(7*holes+4,real64)],[2,4])
        starts(holes+2)=offset+5
        call check_polygon(many,starts(:holes+2),10000.0_real64-16*holes,6*holes+2,4+4*holes)
    end do
    bad=points;bad(:,5)=[0.,3.];call rejected(bad,[1,5,9])
    bad=points;bad(:,5:8)=bad(:,5:8)+30;call rejected(bad,[1,5,9])
    bad=points;bad(:,9:12)=reshape([4.,4.,5.,4.,5.,5.,4.,5.],[2,4]);call rejected(bad,[1,5,9,13])
    bad=points;bad(:,6)=bad(:,5);call rejected(bad,[1,5,9])
    bad=points;bad(:,1:4)=reshape([0.,0.,10.,10.,0.,10.,10.,0.],[2,4]);call rejected(bad,[1,5])
    bad=points;bad(1,2)=ieee_value(0.0_real64,ieee_quiet_nan);call rejected(bad,[1,5])
    call rejected(points,[1,-huge(1),5])
    call rejected(points,[1,huge(1),5])
    print '(a)','convert_polygon_check: alle Prüfungen bestanden'
contains
    subroutine need(condition,message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if(condition) return
        print '(a)','FEHLER: '//message
        error stop 1
    end subroutine
    subroutine check_polygon(input,borders,expected,count,vertices)
        real(real64), intent(in) :: input(:,:),expected
        integer, intent(in) :: borders(:),count,vertices
        integer :: uses(vertices,vertices),direction(vertices,vertices)
        logical :: boundary(vertices,vertices)
        real(real64) :: a(2),b(2),c(2),area,partial
        call triangulate_polygon(input(:,:vertices),borders,triangles,ok,error)
        call need(ok,'Polygonaufbau: '//error)
        call need(size(triangles,2)==count,'Unabhängige Euler-Dreieckszahl mit Löchern')
        call need(minval(triangles)>=1.and.maxval(triangles)<=vertices,'Nur ursprüngliche Eckpunkte')
        uses=0;direction=0;boundary=.false.;area=0
        do i=1,count
            a=input(:,triangles(1,i));b=input(:,triangles(2,i));c=input(:,triangles(3,i))
            partial=0.5_real64*((b(1)-a(1))*(c(2)-a(2))-(b(2)-a(2))*(c(1)-a(1)))
            call need(partial*expected>0,'Jedes Dreieck hat die Außenringorientierung')
            area=area+partial
            do j=1,3
                r=min(triangles(j,i),triangles(mod(j,3)+1,i));k=max(triangles(j,i),triangles(mod(j,3)+1,i))
                uses(r,k)=uses(r,k)+1
                direction(r,k)=direction(r,k)+merge(1,-1,triangles(j,i)<triangles(mod(j,3)+1,i))
            end do
        end do
        call need(abs(area-expected)<1.e-9_real64,'Analytische Gesamtfläche abzüglich aller Löcher')
        do r=1,size(borders)-1
            do i=borders(r),borders(r+1)-1
                j=borders(r)+mod(i-borders(r)+1,borders(r+1)-borders(r))
                boundary(min(i,j),max(i,j))=.true.
            end do
        end do
        do i=1,vertices
            do j=i+1,vertices
                if(boundary(i,j)) then
                    call need(uses(i,j)==1,'Jede originale Außen-/Lochkante genau einmal')
                else
                    call need(uses(i,j)==0.or.uses(i,j)==2,'Jede innere Kante genau zweimal')
                    call need(direction(i,j)==0,'Innere Kanten werden entgegengesetzt durchlaufen')
                end if
            end do
        end do
    end subroutine
    subroutine rejected(input,borders)
        real(real64), intent(in) :: input(:,:)
        integer, intent(in) :: borders(:)
        integer :: last
        last=borders(size(borders))-1
        call triangulate_polygon(input(:,:last),borders,triangles,ok,error)
        call need(.not.ok,'Ungültiger Ringaufbau abgewiesen')
        call need(.not.allocated(triangles),'Keine erfolgreiche Teiltriangulierung')
        call need(len(error)>0,'Konkrete Fehlerursache vorhanden')
    end subroutine
end program convert_polygon_check
