! Area: render
program pixel_scroll_check
    use, intrinsic :: iso_c_binding, only: rk=>c_float
    use :: pixel_canvas, only: snap_camera
    implicit none
    real(rk) :: axes(2,3),eye(3),target(3),rest(2),original(3),offset(3),previous,progress,px
    integer :: frame
    axes(1,:)=[0.8_rk,0.6_rk,0.0_rk]
    axes(2,:)=[-0.6_rk,0.8_rk,0.0_rk]
    previous=-100
    ! Nachbildung von 60 Spielschritten je Sekunde und 144 gemischten Bildern je Sekunde.
    do frame=-144,144
        px=0.3_rk*frame*60/144
        original=(axes(1,:)*px-axes(2,:)*px/3)/16
        eye=original+[0,0,5]
        target=original
        call snap_camera(eye,target,axes,4.0_rk,[64,64],rest)
        offset=eye-[0,0,5]
        if (maxval(abs(eye-target-[0,0,5]))>1e-5_rk) error stop 1
        if (maxval(abs(matmul(axes,offset)*16-anint(matmul(axes,offset)*16)))>1e-5_rk) error stop 2
        if (maxval(abs(rest))>0.500001_rk) error stop 3
        progress=dot_product(axes(1,:),offset)*16+rest(1)
        if (abs(progress-px)>1e-5_rk .or. progress<=previous) error stop 4
        if (abs(dot_product(axes(2,:),offset)*16-rest(2)+px/3)>1e-5_rk) error stop 5
        previous=progress
    end do
    eye=[0,0,5]
    target=0
    call snap_camera(eye,target,axes,217.0_rk,[385,217],rest)
    if (maxval(abs(abs(matmul(axes,eye))-0.5_rk))>1e-5_rk) error stop 'Raster 385 x 217'
    print '(a)', 'pixel_scroll_check: Kameraraster und Rest über 289 Bilder bei 144 Hz bestanden'
    print '(a)', 'pixel_scroll_check: alle Prüfungen bestanden'
end program
