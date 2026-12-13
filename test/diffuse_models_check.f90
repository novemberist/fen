! Area: materials
! Prüft die Diffusmodelle in doppelter Genauigkeit (src/core/diffuse_models.f90, Gegenstück zu shaders/diffuse.glsl):
! Namen, Lambert genau als bisheriger Term, Werte senkrecht, Reziprozität, Grenzfälle ohne NaN und den weißen Ofen
! (Richtungsalbedo über die Halbkugel) für die energieerhaltenden Modelle.
program diffuse_models_check
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: diffuse_models
    implicit none

    real(real64), parameter :: PI = 3.141592653589793_real64
    real(real64), parameter :: UP(3) = [0.0_real64, 0.0_real64, 1.0_real64]
    real(real64), parameter :: ROUGHS(5) = [0.0_real64, 0.05_real64, 0.3_real64, 0.7_real64, 1.0_real64]
    integer :: failures = 0, checks = 0

    call names()
    call lambert_exact()
    call facing_values()
    call reciprocity()
    call limits()
    call furnace()

    if (failures > 0) then
        print '(a, i0, a, i0, a)', "diffuse_models_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if
    print '(a, i0, a)', "diffuse_models_check: ", checks, " Prüfungen"
    print '(a)', "diffuse_models_check: alle Prüfungen bestanden"

contains

    subroutine check(what, ok)
        character(len=*), intent(in) :: what
        logical, intent(in) :: ok
        checks = checks + 1
        if (.not. ok) then
            failures = failures + 1
            print '(2a)', "gescheitert: ", what
        end if
    end subroutine check

    ! Richtung mit Kosinus mu zur Normale und Azimut phi.
    pure function direction(mu, phi) result(d)
        real(real64), intent(in) :: mu, phi
        real(real64) :: d(3)
        real(real64) :: s
        s = sqrt(max(1.0_real64 - mu * mu, 0.0_real64))
        d = [s * cos(phi), s * sin(phi), mu]
    end function direction

    subroutine names()
        integer :: k
        do k = 0, DIFFUSE_MODEL_COUNT - 1
            call check("Name und Nummer passen zusammen: " // diffuse_model_name(k), &
                       diffuse_model_code(diffuse_model_name(k)) == k)
        end do
        call check("Unterstrich gilt wie Bindestrich", diffuse_model_code("oren_nayar") == DIFFUSE_OREN_NAYAR)
        call check("unbekannter Name ist -1", diffuse_model_code("phong") == -1 .and. diffuse_model_code("") == -1)
        call check("Vorgabe ist Burley", DIFFUSE_DEFAULT == DIFFUSE_BURLEY .and. diffuse_model_name(DIFFUSE_DEFAULT) == "burley")
    end subroutine names

    ! Lambert ist genau die stumpfe Farbe; mit (1 - F) und n·l davor ist das der bisherige Term von mesh.frag.
    subroutine lambert_exact()
        integer :: i, j
        real(real64) :: rho, l(3), v(3)
        logical :: same
        same = .true.
        do i = 1, 9
            do j = 1, 9
                rho = 0.1_real64 * i
                l = direction(0.11_real64 * i, 0.7_real64 * j)
                v = direction(0.1_real64 * j, -0.3_real64 * i)
                same = same .and. diffuse_reflectance(DIFFUSE_LAMBERT, rho, UP, l, v, 0.1_real64 * j) == rho
            end do
        end do
        call check("Lambert liefert genau rho (bisheriger Term)", same)
    end subroutine lambert_exact

    ! Senkrecht beleuchtet und betrachtet: weißes Material.
    subroutine facing_values()
        integer :: k
        real(real64) :: r, a, average, value
        do k = 1, size(ROUGHS)
            r = ROUGHS(k)
            call check("Burley senkrecht 1", abs(diffuse_reflectance(DIFFUSE_BURLEY, 1.0_real64, UP, UP, UP, r) - 1.0_real64) &
                       < 1.0e-14_real64)
            value = diffuse_reflectance(DIFFUSE_BURLEY_RENORMALIZED, 1.0_real64, UP, UP, UP, r)
            call check("renormiertes Burley senkrecht mix(1, 1/1,51, r)", &
                       abs(value - (1.0_real64 + (1.0_real64 / 1.51_real64 - 1.0_real64) * r)) < 1.0e-14_real64)
            a = 1.0_real64 / (1.0_real64 + (0.5_real64 - 2.0_real64 / (3.0_real64 * PI)) * r)
            average = a * (1.0_real64 + (2.0_real64 / 3.0_real64 - 28.0_real64 / (15.0_real64 * PI)) * r)
            value = diffuse_reflectance(DIFFUSE_OREN_NAYAR, 1.0_real64, UP, UP, UP, r)
            ! Senkrecht ist s = 0; die Mehrfachstreuung hat dort ihren Anteil (1 - A)² / (1 - mittlere Albedo).
            if (r > 0.0_real64) then
                call check("EON senkrecht A + (1 - A)²/(1 - E)", &
                           abs(value - (a + (1.0_real64 - a)**2 / (1.0_real64 - average))) < 1.0e-12_real64)
            else
                call check("EON glatt ist Lambert", abs(value - 1.0_real64) < 1.0e-6_real64)
            end if
            value = diffuse_reflectance(DIFFUSE_HAMMON, 1.0_real64, UP, UP, UP, r)
            call check("Hammon senkrecht mix(1,05, 0,75, α) + 0,1159 π α", &
                       abs(value - (1.05_real64 + (0.75_real64 - 1.05_real64) * r**2 + 0.1159_real64 * PI * r**2)) &
                       < 1.0e-12_real64)
            value = diffuse_reflectance(DIFFUSE_CHAN, 1.0_real64, UP, UP, UP, r)
            call check("Chan senkrecht zwischen 1 und 1,06", value >= 1.0_real64 - 1.0e-12_real64 .and. value < 1.06_real64)
        end do
        call check("Chan ganz rau senkrecht 1 + 24,5 · 2^-8,9", &
                   abs(diffuse_reflectance(DIFFUSE_CHAN, 1.0_real64, UP, UP, UP, 1.0_real64) &
                       - (1.0_real64 + 24.5_real64 * 2.0_real64**(-8.9_real64))) < 1.0e-12_real64)
    end subroutine facing_values

    ! Alle sechs Modelle sind symmetrisch in Licht und Blick.
    subroutine reciprocity()
        integer :: model, k, i, j
        real(real64) :: l(3), v(3), a, b, worst
        do model = 0, DIFFUSE_MODEL_COUNT - 1
            worst = 0.0_real64
            do k = 1, size(ROUGHS)
                do i = 1, 12
                    do j = 1, 12
                        l = direction(0.08_real64 * i, 0.5_real64 * j)
                        v = direction(0.08_real64 * j, 1.3_real64 * i)
                        a = diffuse_reflectance(model, 0.8_real64, UP, l, v, ROUGHS(k))
                        b = diffuse_reflectance(model, 0.8_real64, UP, v, l, ROUGHS(k))
                        worst = max(worst, abs(a - b) / max(abs(a), 1.0e-12_real64))
                    end do
                end do
            end do
            call check("reziprok: " // diffuse_model_name(model), worst < 1.0e-12_real64)
        end do
    end subroutine reciprocity

    ! Grenzfälle: Rauheit 0 und 1, n·l und n·v gegen 0, abgewandter Blick, Licht genau gegen den Blick, Albedo 0 und
    ! über 1: endlich und nicht negativ; ohne Licht (n·l <= 0) null.
    subroutine limits()
        integer :: model, k, i, j, j2
        real(real64) :: l(3), v(3), value
        real(real64), parameter :: TINY_COS(4) = [1.0e-7_real64, 1.0e-4_real64, 0.01_real64, 1.0_real64]
        real(real64), parameter :: RHOS(4) = [0.0_real64, 0.5_real64, 1.0_real64, 1.6_real64]
        logical :: finite, zero_rho, unlit
        do model = 0, DIFFUSE_MODEL_COUNT - 1
            finite = .true.
            zero_rho = .true.
            unlit = .true.
            do k = 1, size(ROUGHS)
                do i = 1, size(TINY_COS)
                    do j = 1, size(TINY_COS)
                        l = direction(TINY_COS(i), 0.0_real64)
                        v = direction(TINY_COS(j), PI)
                        value = diffuse_reflectance(model, 1.0_real64, UP, l, v, ROUGHS(k))
                        finite = finite .and. ieee_is_finite(value) .and. value >= 0.0_real64
                        value = diffuse_reflectance(model, 1.0_real64, UP, l, -v, ROUGHS(k))
                        finite = finite .and. ieee_is_finite(value) .and. value >= 0.0_real64
                        value = diffuse_reflectance(model, 1.0_real64, UP, l, -l, ROUGHS(k))
                        finite = finite .and. ieee_is_finite(value) .and. value >= 0.0_real64
                        do j2 = 1, size(RHOS)
                            value = diffuse_reflectance(model, RHOS(j2), UP, l, v, ROUGHS(k))
                            finite = finite .and. ieee_is_finite(value) .and. value >= 0.0_real64
                        end do
                        zero_rho = zero_rho .and. diffuse_reflectance(model, 0.0_real64, UP, l, v, ROUGHS(k)) == 0.0_real64
                        unlit = unlit .and. diffuse_reflectance(model, 1.0_real64, UP, -l, v, ROUGHS(k)) == 0.0_real64
                    end do
                end do
            end do
            call check("endlich und nicht negativ: " // diffuse_model_name(model), finite)
            call check("Albedo 0 ergibt 0 (Klarlack): " // diffuse_model_name(model), zero_rho)
            call check("kein Licht von hinten: " // diffuse_model_name(model), unlit)
        end do
    end subroutine limits

    ! Richtungsalbedo eines weißen Materials: (1/π) ∫ f · n·l dω über die Halbkugel, in den Einheiten der Engine
    ! (f ist schon π mal BRDF). Mittelpunktregel in μ und φ.
    function albedo(model, n_dot_v, roughness) result(total)
        integer, intent(in) :: model
        real(real64), intent(in) :: n_dot_v, roughness
        real(real64) :: total
        integer, parameter :: STEPS_MU = 256, STEPS_PHI = 128
        integer :: i, j
        real(real64) :: mu, v(3)
        v = direction(n_dot_v, 0.0_real64)
        total = 0.0_real64
        do i = 1, STEPS_MU
            mu = (i - 0.5_real64) / STEPS_MU
            do j = 1, STEPS_PHI
                total = total + diffuse_reflectance(model, 1.0_real64, UP, direction(mu, 2.0_real64 * PI * (j - 0.5_real64) &
                                                    / STEPS_PHI), v, roughness) * mu
            end do
        end do
        total = total * (1.0_real64 / STEPS_MU) * (2.0_real64 * PI / STEPS_PHI) / PI
    end function albedo

    ! EON erhält die Energie (weißer Ofen 1); die Toleranz 0,005 deckt die Näherung der FON-Albedo (unter 0,1 %
    ! laut Quelle, hier nachgerechnet) und die Mittelpunktregel bei streifendem Blick. Das renormierte Burley soll
    ! nicht über 1 kommen (Ziel der Renormierung, Lagarde 2014); dieselbe Toleranz. Burley selbst gewinnt bei rauem,
    ! streifendem Blick Energie (bekannt, Albedo bis etwa 1,46): Das hält die Prüfung als Kennzeichen fest.
    subroutine furnace()
        integer :: k, i
        real(real64), parameter :: VIEWS(5) = [1.0_real64, 0.7_real64, 0.4_real64, 0.15_real64, 0.05_real64]
        real(real64) :: worst_eon, most_renormalized, worst_fit, e, mu
        worst_eon = 0.0_real64
        most_renormalized = 0.0_real64
        do k = 1, size(ROUGHS)
            do i = 1, size(VIEWS)
                e = albedo(DIFFUSE_OREN_NAYAR, VIEWS(i), ROUGHS(k))
                worst_eon = max(worst_eon, abs(e - 1.0_real64))
                most_renormalized = max(most_renormalized, albedo(DIFFUSE_BURLEY_RENORMALIZED, VIEWS(i), ROUGHS(k)))
            end do
        end do
        print '(a, es10.3, a, f7.4)', "diffuse_models_check: EON |Albedo − 1| höchstens", worst_eon, &
            ", renormiertes Burley höchstens", most_renormalized
        call check("EON besteht den weißen Ofen (|E - 1| < 0,005)", worst_eon < 0.005_real64)
        call check("renormiertes Burley bleibt unter 1,005", most_renormalized < 1.005_real64)
        call check("Burley gewinnt rau und streifend Energie (bekannt)", albedo(DIFFUSE_BURLEY, 0.05_real64, 1.0_real64) &
                   > 1.3_real64)
        worst_fit = 0.0_real64
        do k = 1, size(ROUGHS)
            do i = 1, 99
                mu = 0.01_real64 * i
                worst_fit = max(worst_fit, abs(fon_albedo(mu, ROUGHS(k)) - fon_albedo_exact(mu, ROUGHS(k))) &
                                / fon_albedo_exact(mu, ROUGHS(k)))
            end do
        end do
        call check("FON-Albedo als Polynom auf 0,1 % genau", worst_fit < 1.0e-3_real64)
    end subroutine furnace

end program diffuse_models_check
