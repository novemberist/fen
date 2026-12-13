! CPU-Gegenstück der Parallax-Suche in shaders/mesh.frag (parallax_offset): dieselben Schritte in Float32, für
! Modultests und als lesbare Beschreibung des Verfahrens. Keine Bildwirkung.
module height_parallax
    use, intrinsic :: iso_c_binding, only: c_float
    use :: height_maps, only: height_data, height_assignment
    implicit none
    private

    public :: parallax_per_height, parallax_weight, parallax_search32, parallax_steps
contains
    ! UV-Versatz je Meter Höhe über der Fläche entlang des Blickstrahls. px, py: Ableitungen des Weltorts, ux, uy:
    ! Ableitungen der UV0 nach dem Bildpunkt; normal: Flächennormale, view: Richtung zur Kamera (beide Länge 1).
    ! ok falsch bei streifendem Blick (c ≤ 0,08) oder entarteter UV-Lage; dann bleibt die UV unverändert.
    pure subroutine parallax_per_height(px, py, ux, uy, normal, view, per_height, c, ok)
        real(c_float), intent(in) :: px(3), py(3), ux(2), uy(2), normal(3), view(3)
        real(c_float), intent(out) :: per_height(2), c
        logical, intent(out) :: ok
        real(c_float) :: det, a(3), b(3), aa, ab, bb, gram, along(3), g(2)

        per_height = 0.0_c_float
        ok = .false.
        c = dot_product(normal, view)
        if (.not. (c > 0.08_c_float)) return
        det = ux(1) * uy(2) - ux(2) * uy(1)
        if (.not. (abs(det) > 1e-6_c_float * (abs(ux(1) * uy(2)) + abs(ux(2) * uy(1))))) return
        a = (px * uy(2) - py * ux(2)) / det
        b = (py * ux(1) - px * uy(1)) / det
        a = a - normal * dot_product(normal, a)
        b = b - normal * dot_product(normal, b)
        aa = dot_product(a, a)
        ab = dot_product(a, b)
        bb = dot_product(b, b)
        gram = aa * bb - ab * ab
        if (.not. (gram > 1e-6_c_float * aa * bb)) return
        along = view - normal * c
        g = [dot_product(a, along), dot_product(b, along)] / c
        per_height = [bb * g(1) - ab * g(2), aa * g(2) - ab * g(1)] / gram
        ok = .true.
    end subroutine parallax_per_height

    ! Gewicht des Hubs (0..1) aus Winkel, Entfernung, Mipstufe der Höhe (lambda) und größtem UV-Versatz bei vollem Hub.
    pure function parallax_weight(c, away, fade_start, fade_end, lambda, reach) result(weight)
        real(c_float), intent(in) :: c, away, fade_start, fade_end, lambda, reach
        real(c_float) :: weight
        weight = smooth(0.08_c_float, 0.20_c_float, c) * (1.0_c_float - smooth(fade_start, fade_end, away)) &
                 * (1.0_c_float - smooth(2.0_c_float, 4.0_c_float, lambda)) &
                 * (1.0_c_float - smooth(0.075_c_float, 0.10_c_float, reach))
    end function parallax_weight

    pure function smooth(low, high, x) result(s)
        real(c_float), intent(in) :: low, high, x
        real(c_float) :: s, t
        t = min(max((x - low) / (high - low), 0.0_c_float), 1.0_c_float)
        s = t * t * (3.0_c_float - 2.0_c_float * t)
    end function smooth

    ! Zahl der gleichmäßigen Schritte: mehr bei flachem Blick, höchstens 32.
    pure integer function parallax_steps(c, min_steps, max_steps) result(count)
        real(c_float), intent(in) :: c
        integer, intent(in) :: min_steps, max_steps
        real(c_float) :: s
        s = real(min_steps, c_float) + (real(max_steps, c_float) - real(min_steps, c_float)) &
            * (1.0_c_float - min(max(c, 0.0_c_float), 1.0_c_float))
        count = int(min(max(real(ceiling(s), c_float), 1.0_c_float), 32.0_c_float))
    end function parallax_steps

    ! Suche wie im Shader: linear von der obersten Höhe (t = 0) zur untersten (t = depth), erste Klammer
    ! f(t) = t − depth·(1 − h) von negativ nach nichtnegativ, dann höchstens zwei Proben an Sekantenschnitten und ein
    ! letzter Schnitt ohne Probe. depth ist der schon gewichtete Hub, p liefert Bezugshöhe und Lage der Höhenkarte.
    ! shift: UV-Versatz; samples: Zahl der Höhenproben (höchstens count + 3).
    pure subroutine parallax_search32(data, p, depth, uv, per_height, count, shift, samples)
        type(height_data), intent(in) :: data
        type(height_assignment), intent(in) :: p
        real(c_float), intent(in) :: depth, uv(2), per_height(2)
        integer, intent(in) :: count
        real(c_float), intent(out) :: shift(2)
        integer, intent(out) :: samples
        real(c_float) :: top, q0(2), q_per(2), t_low, f_low, t_high, f_high, t, f, span
        integer :: i, k

        shift = 0.0_c_float
        samples = 0
        if (.not. (depth > 1e-5_c_float)) return
        top = depth * (1.0_c_float - p%midlevel)
        q0 = uv * p%uv_scale + p%uv_offset
        q_per = per_height * p%uv_scale
        t_low = 0.0_c_float
        f_low = -depth * (1.0_c_float - data%sample32(q0 + q_per * top))
        samples = 1
        if (f_low >= 0.0_c_float) then
            shift = per_height * top
            return
        end if
        t_high = depth
        f_high = 0.0_c_float
        do i = 1, count
            t = depth * real(i, c_float) / real(count, c_float)
            if (i == count) t = depth
            f = t - depth * (1.0_c_float - data%sample32(q0 + q_per * (top - t)))
            samples = samples + 1
            if (f >= 0.0_c_float) then
                t_high = t
                f_high = f
                exit
            end if
            t_low = t
            f_low = f
        end do
        do k = 0, 2
            span = f_high - f_low
            if (span > 1e-9_c_float * depth) then
                t = t_low - f_low * (t_high - t_low) / span
            else
                t = 0.5_c_float * (t_low + t_high)
            end if
            t = min(max(t, t_low), t_high)
            if (k == 2) exit
            f = t - depth * (1.0_c_float - data%sample32(q0 + q_per * (top - t)))
            samples = samples + 1
            if (f >= 0.0_c_float) then
                t_high = t
                f_high = f
            else
                t_low = t
                f_low = f
            end if
        end do
        shift = per_height * (top - t)
    end subroutine parallax_search32
end module height_parallax
