! Area: render
! Farborakel ohne GPU: Float-Rechenkern gegen unabhängige Double-Rechnung des Farbvertrags.
program color_grade_check
    use, intrinsic :: iso_c_binding, only: c_float, c_double
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_is_finite
    use :: color_grade, only: color_settings, color_hdr, color_sdr, srgb_encode, srgb_decode, white_matrix
    implicit none
    type(color_settings) :: grade, before
    real(c_float) :: samples(3, 8), actual(3), bad(2), lift(3), gamma(3), gain(3), matrix(3,3)
    real(c_double) :: expected(3), input(3), code(3), luminance, value
    logical :: ok
    integer :: i, j, k

    samples(:,1) = 0
    samples(:,2) = 1
    samples(:,3) = .18_c_float
    samples(:,4) = [.0031307_c_float, .0031308_c_float, .0031309_c_float]
    samples(:,5) = [.0001_c_float, .04_c_float, .7_c_float]
    samples(:,6) = [16._c_float, .2_c_float, .01_c_float]
    samples(:,7) = [.01_c_float, 32._c_float, .5_c_float]
    samples(:,8) = [.001_c_float, 1._c_float, 65504._c_float]
    call require(.not. grade%active(), 'Vorgabe wählt den alten Weg')
    ok = grade%set_white(6500._c_float, 0._c_float)
    call require(ok .and. .not. grade%active(), '6500/0 bleibt ausdrücklich neutral')
    call require(all(grade%balance == reshape([1.,0.,0.,0.,1.,0.,0.,0.,1.],[3,3])), 'Weißmatrix exakt Identität')
    do i = 1, 8
        actual = color_hdr(samples(:,i), grade)
        call require(all(actual == samples(:,i)), 'HDR neutral unverändert')
        input = real(min(samples(:,i), 1._c_float), c_double)
        actual = color_sdr(samples(:,i), grade)
        call near(actual, input, 3e-7_c_double, 'LGG-neutral, Schwarz/Weiß/Grau/Knick/HDR')
        do j = 1, 3
            value = real(samples(j,i), c_double)
            if (value <= 1) then
                call scalar_near(real(srgb_encode(samples(j,i)), c_double), encode(value), 2e-7_c_double, 'sRGB kodieren')
                call scalar_near(real(srgb_decode(samples(j,i)), c_double), decode(value), 2e-7_c_double, 'sRGB dekodieren')
            end if
        end do
    end do
    do k = 0, 2
        ok = grade%set_basic(real(k,c_float), 0._c_float)
        call require(ok, 'Kontrast/Sättigung gültig')
        actual = color_hdr([.18_c_float,.18_c_float,.18_c_float], grade)
        call near(actual, [.18_c_double,.18_c_double,.18_c_double], 1e-7_c_double, 'Kontrastpivot')
        do i = 1, 8
            input = real(samples(:,i),c_double)
            if (k /= 1) input = .18_c_double * 2._c_double**min(log(65504._c_double/.18_c_double)/log(2._c_double), &
                real(k,c_double)*log(max(input,1e-6_c_double)/.18_c_double)/log(2._c_double))
            luminance = dot_product(input,[.2126_c_double,.7152_c_double,.0722_c_double])
            expected = min(luminance,65504._c_double)
            call near(color_hdr(samples(:,i),grade),expected, max(2e-6_c_double, maxval(expected)*2e-6_c_double), &
                      'Sättigung null nach Kontrast, Double')
        end do
    end do
    ok = grade%set_basic(1._c_float,1._c_float)
    call require(ok, 'Sättigung eins')
    call require(all(color_hdr(samples(:,5),grade) == samples(:,5)), 'Sättigung eins überspringt Mischen')
    lift = [-.1_c_float,.2_c_float,.03_c_float]
    gamma = [.5_c_float,1.7_c_float,4._c_float]
    gain = [1.2_c_float,0._c_float,4._c_float]
    ok = grade%set_lgg(lift,gamma,gain)
    call require(ok, 'LGG gültig')
    do i = 1, 8
        do j = 1, 3
            value = encode(min(real(samples(j,i),c_double),1._c_double))
            code(j) = max((value+real(lift(j),c_double)*(1-value))*real(gain(j),c_double),0._c_double) &
                **(1._c_double/real(gamma(j),c_double))
            expected(j) = decode(min(code(j),1._c_double))
        end do
        call near(color_sdr(samples(:,i),grade),expected, 8e-7_c_double, 'LGG-Formel im Codewertraum')
    end do
    ! Bradford-Gegenprobe: Quellweiß muss auf D65 abgebildet werden; Quelle unabhängig im Orakel gebildet.
    do i = 2000, 12000, 1000
        do k = -1, 1
            matrix = white_matrix(real(i,c_float),real(k,c_float))
            call require(all(ieee_is_finite(matrix)), 'Bradford endlich an Bereichsrändern')
            input = source_rgb(real(i,c_double),real(k,c_double))
            call near(matmul(matrix, real(input,c_float)), [1._c_double,1._c_double,1._c_double], &
                      4e-6_c_double, 'Bradford adaptiert Quellweiß nach D65')
        end do
    end do
    matrix = white_matrix(2000._c_float,0._c_float)
    actual = matmul(matrix,[1._c_float,1._c_float,1._c_float])
    call require(actual(3) > actual(1), 'Niedrige angenommene Temperatur korrigiert kühl')
    matrix = white_matrix(12000._c_float,0._c_float)
    actual = matmul(matrix,[1._c_float,1._c_float,1._c_float])
    call require(actual(1) > actual(3), 'Hohe angenommene Temperatur korrigiert warm')

    ! Atomare Ablehnung: jeder einzelne Parameter, NaN/Inf und Bereichsfehler lassen den Stand stehen.
    ok = grade%set_white(4200._c_float,.2_c_float)
    call require(ok, 'Nichtneutraler Ausgangsstand')
    ok = grade%set_ev(2._c_float)
    call require(ok .and. grade%active(), 'EV aktiviert')
    before = grade
    bad = [ieee_value(0._c_float,ieee_quiet_nan),ieee_value(0._c_float,ieee_positive_inf)]
    do i = 1, 2
        ok = grade%set_white(bad(i),0._c_float)
        call require(.not. ok, 'Temperatur nicht endlich abgewiesen')
        ok = grade%set_white(6500._c_float,bad(i))
        call require(.not. ok, 'Tönung nicht endlich abgewiesen')
        ok = grade%set_basic(bad(i),1._c_float)
        call require(.not. ok, 'Kontrast nicht endlich abgewiesen')
        ok = grade%set_basic(1._c_float,bad(i))
        call require(.not. ok, 'Sättigung nicht endlich abgewiesen')
        ok = grade%set_ev(bad(i))
        call require(.not. ok, 'EV nicht endlich abgewiesen')
        do j = 1, 3
            lift = before%lift
            gamma = before%gamma
            gain = before%gain
            lift(j) = bad(i)
            ok = grade%set_lgg(lift,gamma,gain)
            call require(.not. ok, 'Lift nicht endlich abgewiesen')
            lift = before%lift
            gamma(j) = bad(i)
            ok = grade%set_lgg(lift,gamma,gain)
            call require(.not. ok, 'Gamma nicht endlich abgewiesen')
            gamma = before%gamma
            gain(j) = bad(i)
            ok = grade%set_lgg(lift,gamma,gain)
            call require(.not. ok, 'Gain nicht endlich abgewiesen')
        end do
    end do
    ok = grade%set_white(1999._c_float,0._c_float)
    call require(.not. ok,'Temperatur unter Grenze')
    ok = grade%set_white(12001._c_float,0._c_float)
    call require(.not. ok,'Temperatur über Grenze')
    ok = grade%set_white(6500._c_float,1.01_c_float)
    call require(.not. ok,'Tönung über Grenze')
    ok = grade%set_basic(-.01_c_float,1._c_float)
    call require(.not. ok,'Kontrast unter Grenze')
    ok = grade%set_basic(1._c_float,2.01_c_float)
    call require(.not. ok,'Sättigung über Grenze')
    ok = grade%set_lgg([1.01_c_float,0._c_float,0._c_float],before%gamma,before%gain)
    call require(.not. ok,'Lift über Grenze')
    ok = grade%set_lgg(before%lift,[.09_c_float,1._c_float,1._c_float],before%gain)
    call require(.not. ok,'Gamma unter Grenze')
    ok = grade%set_lgg(before%lift,before%gamma,[-.01_c_float,1._c_float,1._c_float])
    call require(.not. ok,'Gain unter Grenze')
    ok = grade%set_ev(16.01_c_float)
    call require(.not. ok,'EV über Grenze')
    call require(grade%temperature == before%temperature .and. grade%tint == before%tint &
        .and. all(grade%balance == before%balance) .and. grade%contrast == before%contrast &
        .and. grade%saturation == before%saturation .and. all(grade%lift == before%lift) &
        .and. all(grade%gamma == before%gamma) .and. all(grade%gain == before%gain) &
        .and. grade%exposure_ev == before%exposure_ev, 'Alle abgewiesenen Aufrufe unverändert')
    call grade%clear()
    call require(.not. grade%active(), 'Clear wählt wieder alten Weg')
    print '(a)', 'color_grade_check: alle Prüfungen bestanden'
contains
    subroutine require(condition, label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if (.not. condition) then
            print '(2a)', 'FEHLER: ',label
            error stop 1
        end if
    end subroutine require
    subroutine near(actual, expected, tolerance, label)
        real(c_float), intent(in) :: actual(3)
        real(c_double), intent(in) :: expected(3), tolerance
        character(len=*), intent(in) :: label
        call require(all(ieee_is_finite(actual)),label)
        if (maxval(abs(real(actual,c_double)-expected)) > tolerance) then
            print *, label, actual, expected
            error stop 1
        end if
    end subroutine near
    subroutine scalar_near(actual, expected, tolerance, label)
        real(c_double), intent(in) :: actual, expected, tolerance
        character(len=*), intent(in) :: label
        call require(abs(actual-expected) <= tolerance,label)
    end subroutine scalar_near
    pure real(c_double) function encode(v) result(s)
        real(c_double), intent(in) :: v
        if (v <= .0031308_c_double) then
            s = 12.92_c_double*v
        else
            s = 1.055_c_double*v**(1._c_double/2.4_c_double)-.055_c_double
        end if
    end function encode
    pure real(c_double) function decode(s) result(v)
        real(c_double), intent(in) :: s
        if (s <= .04045_c_double) then
            v = s/12.92_c_double
        else
            v = ((s+.055_c_double)/1.055_c_double)**2.4_c_double
        end if
    end function decode
    pure function uv_at(t) result(uv)
        real(c_double), intent(in) :: t
        real(c_double) :: uv(2), x, y
        if (t <= 4000) then
            x = .179910_c_double + (.8776956e3_c_double + (-.2343580e6_c_double-.2661239e9_c_double/t)/t)/t
        else
            x = .240390_c_double + (.2226347e3_c_double + (2.1070379e6_c_double-3.0258469e9_c_double/t)/t)/t
        end if
        if (t <= 2222) then
            y = ((-1.1063814_c_double*x-1.34811020_c_double)*x+2.18555832_c_double)*x-.20219683_c_double
        else if (t <= 4000) then
            y = ((-.9549476_c_double*x-1.37418593_c_double)*x+2.09137015_c_double)*x-.16748867_c_double
        else
            y = ((3.0817580_c_double*x-5.87338670_c_double)*x+3.75112997_c_double)*x-.37001483_c_double
        end if
        uv = [4*x,6*y]/(3-2*x+12*y)
    end function uv_at
    ! Unabhängige Gegenrechnung: Quelle -> XYZ -> Rec.709 per Gauß-Elimination statt Bradford-Inversen.
    function source_rgb(t, tint) result(rgb)
        real(c_double), intent(in) :: t, tint
        real(c_double) :: rgb(3), uv(2), xyz(3), a(3,4), row(4), factor, x, y, denom
        integer :: column, r, pivot
        x = .3127_c_double
        y = .3290_c_double
        uv = uv_at(t)-uv_at(6500._c_double)+[4*x,6*y]/(3-2*x+12*y)
        uv(2) = uv(2)+.005_c_double*tint
        denom = 2*uv(1)-8*uv(2)+4
        x = 3*uv(1)/denom
        y = 2*uv(2)/denom
        xyz = [x/y,1._c_double,(1-x-y)/y]
        a(:,1:3) = transpose(reshape([.4123907993_c_double,.3575843394_c_double,.1804807884_c_double, &
            .2126390059_c_double,.7151686788_c_double,.0721923154_c_double, &
            .0193308187_c_double,.1191947798_c_double,.9505321522_c_double],[3,3]))
        a(:,4) = xyz
        do column = 1, 3
            pivot = column-1+maxloc(abs(a(column:3,column)),dim=1)
            row = a(column,:)
            a(column,:) = a(pivot,:)
            a(pivot,:) = row
            a(column,:) = a(column,:)/a(column,column)
            do r = 1, 3
                if (r == column) cycle
                factor = a(r,column)
                a(r,:) = a(r,:)-factor*a(column,:)
            end do
        end do
        rgb = a(:,4)
    end function source_rgb
end program color_grade_check
