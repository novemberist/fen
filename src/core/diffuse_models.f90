! Diffusmodelle des direkten Lichts: Nummern, Namen und die Rechnung in doppelter Genauigkeit.
!
! Der Shader rechnet dasselbe in shaders/diffuse.glsl; diese Fassung ist das Orakel für test/diffuse_models_check.f90
! und die eine Stelle, an der die Namen für Skript und project.game stehen. Ergebnis ist der stumpfe Anteil in den
! Lichteinheiten der Engine: Licht 1 senkrecht auf eine weiße Lambert-Fläche ergibt 1, also π mal die BRDF (ohne
! den Kosinus n·l und ohne den Anteil 1 − F, den mesh.frag für alle Modelle gleich davor setzt).
!
! Rauheit ist die perzeptive Rauheit der Engine (Material, Karte, Nässe), α = Rauheit² wie in GGX.
!   Lambert       ρ
!   Burley        ρ (1 + (F90 − 1)(1 − n·l)⁵)(1 + (F90 − 1)(1 − n·v)⁵), F90 = 0,5 + 2 r (l·h)²
!                 (Burley 2012, „Physically-Based Shading at Disney“, Abschnitt 5.3)
!   renormiert    wie Burley mit F90 = 0,5 r + 2 r (l·h)² und Faktor mix(1, 1/1,51, r)
!                 (Lagarde, de Rousiers 2014, „Moving Frostbite to PBR“, Listing 1; r ist dort linearRoughness)
!   Oren-Nayar    EON: FON-Einzelstreuung ρ A (1 + r s/t) plus Mehrfachstreuung aus den Richtungsalbedos
!                 (Portsmouth, Kutz, Hill 2025, JCGT 14(1), „EON: A practical energy-preserving rough diffuse BRDF“;
!                 Näherung der Albedo als Polynom in 1 − μ wie dort, Fehler unter 0,1 %), r = Rauheit
!   Chan          ρ (f_d + f_b) mit Glanz g aus α = sqrt(2 / (1 + 2^(18 g)))
!                 (Chan 2018, „Material Advances in Call of Duty: WWII“, Gleichungen 2 und 64 bis 69)
!   Hammon        ρ (mix(glatt, rau, α) + ρ · 0,1159 π α)
!                 (Hammon 2017, „PBR Diffuse Lighting for GGX+Smith Microsurfaces“, GDC, Folie 113)
!
! Die feste Pipeline (fixed) ist kein BRDF, sondern ein ganzes Lichtmodell, wie es Direct3D 7/8 mit fester Pipeline
! rechnete (MODULATE2X): Jedes Licht trägt in Bildschirmwerten (Gamma-Raum)
! clamp(Abfall · n·l, 0, 1) · Farbe bei, Lambert ohne Glanz. Punktlichter fallen linear ab,
! max(0, fern − d) / (fern − nah); die Summe mit der Umgebung wird auf 2 begrenzt, und das Bild ist die Textur
! (Bildschirmwert) mal dieser Summe, danach linear weiter. diffuse_reflectance liefert für dieses Modell die
! Grundfarbe (Lambert): Der Shader geht für das Modell in einen eigenen Zweig, und die Rechnung steht als Orakel in
! fixed_falloff, fixed_light, fixed_screen und srgb_encode/srgb_decode weiter unten.
module diffuse_models
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private

    public :: diffuse_model_code, diffuse_model_name, diffuse_reflectance, fon_albedo_exact, fon_albedo
    public :: fixed_falloff, fixed_light, fixed_screen, fixed_self_lit, srgb_encode, srgb_decode

    integer, parameter, public :: DIFFUSE_LAMBERT = 0, DIFFUSE_BURLEY = 1, DIFFUSE_BURLEY_RENORMALIZED = 2, &
                                  DIFFUSE_OREN_NAYAR = 3, DIFFUSE_CHAN = 4, DIFFUSE_HAMMON = 5, DIFFUSE_FIXED = 6
    integer, parameter, public :: DIFFUSE_MODEL_COUNT = 7
    ! Vorgabe der Engine.
    integer, parameter, public :: DIFFUSE_DEFAULT = DIFFUSE_BURLEY

    real(real64), parameter :: PI = 3.141592653589793_real64
    ! Konstanten der FON-Albedo (EON, Gleichungen der Listing 1).
    real(real64), parameter :: FON_ONE = 0.5_real64 - 2.0_real64 / (3.0_real64 * PI)
    real(real64), parameter :: FON_TWO = 2.0_real64 / 3.0_real64 - 28.0_real64 / (15.0_real64 * PI)

contains

    ! Nummer zum Namen; -1, wenn es den Namen nicht gibt. Unterstrich gilt wie Bindestrich.
    pure function diffuse_model_code(name) result(code)
        character(len=*), intent(in) :: name
        integer :: code

        character(len=len(name)) :: plain
        integer :: k

        plain = adjustl(name)
        do k = 1, len(plain)
            if (plain(k:k) == "_") plain(k:k) = "-"
        end do
        select case (trim(plain))
        case ("lambert")
            code = DIFFUSE_LAMBERT
        case ("burley")
            code = DIFFUSE_BURLEY
        case ("burley-renormalized")
            code = DIFFUSE_BURLEY_RENORMALIZED
        case ("oren-nayar")
            code = DIFFUSE_OREN_NAYAR
        case ("chan")
            code = DIFFUSE_CHAN
        case ("hammon")
            code = DIFFUSE_HAMMON
        case ("fixed")
            code = DIFFUSE_FIXED
        case default
            code = -1
        end select
    end function diffuse_model_code

    pure function diffuse_model_name(code) result(name)
        integer, intent(in) :: code
        character(len=:), allocatable :: name

        select case (code)
        case (DIFFUSE_LAMBERT)
            name = "lambert"
        case (DIFFUSE_BURLEY)
            name = "burley"
        case (DIFFUSE_BURLEY_RENORMALIZED)
            name = "burley-renormalized"
        case (DIFFUSE_OREN_NAYAR)
            name = "oren-nayar"
        case (DIFFUSE_CHAN)
            name = "chan"
        case (DIFFUSE_HAMMON)
            name = "hammon"
        case (DIFFUSE_FIXED)
            name = "fixed"
        case default
            name = ""
        end select
    end function diffuse_model_name

    ! Stumpfer Anteil für Albedo rho, Normale n, Richtung zum Licht l und zum Auge v (alle Länge 1) und die
    ! perzeptive Rauheit roughness. n·v wird wie in mesh.frag auf 1e-4 gehoben; für n·l <= 0 gibt es kein Licht.
    pure function diffuse_reflectance(model, rho, n, l, v, roughness) result(value)
        integer, intent(in) :: model
        real(real64), intent(in) :: rho, n(3), l(3), v(3), roughness
        real(real64) :: value

        real(real64) :: n_dot_l, n_dot_v, l_dot_v, h(3), h_length, l_dot_h, n_dot_h, alpha, f90, r

        value = 0.0_real64
        n_dot_l = dot_product(n, l)
        if (n_dot_l <= 0.0_real64) return
        n_dot_v = max(dot_product(n, v), 1.0e-4_real64)
        l_dot_v = dot_product(l, v)
        h = l + v
        h_length = norm2(h)
        if (h_length > 0.0_real64) then
            h = h / h_length
        else
            h = n
        end if
        l_dot_h = max(dot_product(l, h), 0.0_real64)
        n_dot_h = max(dot_product(n, h), 0.0_real64)
        r = min(max(roughness, 0.0_real64), 1.0_real64)
        alpha = r * r
        select case (model)
        case (DIFFUSE_BURLEY)
            f90 = 0.5_real64 + 2.0_real64 * r * l_dot_h * l_dot_h
            value = rho * schlick(f90, n_dot_l) * schlick(f90, n_dot_v)
        case (DIFFUSE_BURLEY_RENORMALIZED)
            f90 = 0.5_real64 * r + 2.0_real64 * r * l_dot_h * l_dot_h
            value = rho * schlick(f90, n_dot_l) * schlick(f90, n_dot_v) * (1.0_real64 + (1.0_real64 / 1.51_real64 - 1.0_real64) * r)
        case (DIFFUSE_OREN_NAYAR)
            value = eon(rho, n_dot_l, n_dot_v, l_dot_v, r)
        case (DIFFUSE_CHAN)
            value = rho * chan(n_dot_l, n_dot_v, n_dot_h, l_dot_h, alpha)
        case (DIFFUSE_HAMMON)
            value = rho * hammon(rho, n_dot_l, n_dot_v, n_dot_h, l_dot_v, alpha)
        case (DIFFUSE_FIXED)
            ! Kein BRDF: Die feste Pipeline rechnet der Shader in einem eigenen Zweig; hier bleibt die Grundfarbe.
            value = rho
        case default
            value = rho
        end select
    end function diffuse_reflectance

    ! 1 + (f90 − 1)(1 − μ)⁵: Schlick von 1 nach f90.
    pure real(real64) function schlick(f90, mu)
        real(real64), intent(in) :: f90, mu
        schlick = 1.0_real64 + (f90 - 1.0_real64) * (1.0_real64 - mu)**5
    end function schlick

    ! Richtungsalbedo der FON-Einzelstreuung, Näherung als Polynom (wie im Shader).
    pure real(real64) function fon_albedo(mu, r)
        real(real64), intent(in) :: mu, r
        real(real64) :: m, g
        m = 1.0_real64 - mu
        g = m * (0.0571085289_real64 + m * (0.491881867_real64 + m * (-0.332181442_real64 + m * 0.0714429953_real64)))
        fon_albedo = (1.0_real64 + r * g) / (1.0_real64 + FON_ONE * r)
    end function fon_albedo

    ! Dieselbe Albedo geschlossen (für die Prüfung der Näherung).
    pure real(real64) function fon_albedo_exact(mu, r)
        real(real64), intent(in) :: mu, r
        real(real64) :: a, b, s, g
        a = 1.0_real64 / (1.0_real64 + FON_ONE * r)
        b = r * a
        s = sqrt(max(1.0_real64 - mu * mu, 0.0_real64))
        g = s * (acos(min(max(mu, -1.0_real64), 1.0_real64)) - s * mu) &
            + (2.0_real64 / 3.0_real64) * ((s / mu) * (1.0_real64 - s * s * s) - s)
        fon_albedo_exact = a + (b / PI) * g
    end function fon_albedo_exact

    pure real(real64) function eon(rho, mu_i, mu_o, l_dot_v, r)
        real(real64), intent(in) :: rho, mu_i, mu_o, l_dot_v, r
        real(real64), parameter :: EPS = 1.0e-7_real64
        real(real64) :: s, over_t, a, single, average, rho_ms, multi

        s = l_dot_v - mu_i * mu_o
        over_t = s
        if (s > 0.0_real64) over_t = s / max(mu_i, mu_o)
        a = 1.0_real64 / (1.0_real64 + FON_ONE * r)
        ! Für Blick und Licht auf derselben Halbkugel ist s/t >= -1; nur ein Blick von unten (Normalenkarten) käme
        ! darunter, dann bleibt es bei null statt negativ.
        single = rho * a * max(1.0_real64 + r * over_t, 0.0_real64)
        average = a * (1.0_real64 + FON_TWO * r)
        rho_ms = rho * rho * average / max(1.0e-4_real64, 1.0_real64 - rho * (1.0_real64 - average))
        multi = rho_ms * max(EPS, 1.0_real64 - fon_albedo(mu_o, r)) * max(EPS, 1.0_real64 - fon_albedo(mu_i, r)) &
                / max(EPS, 1.0_real64 - average)
        eon = single + multi
    end function eon

    pure real(real64) function chan(n_dot_l, n_dot_v, n_dot_h, l_dot_h, alpha)
        real(real64), intent(in) :: n_dot_l, n_dot_v, n_dot_h, l_dot_h, alpha
        real(real64) :: gloss, rough, smooth, t, fd, bump_a, bump_b

        ! Glanz aus α nach Gleichung 2, umgekehrt: g = log2(2/α² − 1) / 18.
        gloss = log(max(2.0_real64 / max(alpha * alpha, 1.0e-12_real64) - 1.0_real64, 1.0_real64)) / log(2.0_real64) / 18.0_real64
        gloss = min(max(gloss, 0.0_real64), 1.0_real64)
        rough = l_dot_h + (1.0_real64 - l_dot_h)**5
        smooth = (1.0_real64 - 0.75_real64 * (1.0_real64 - n_dot_l)**5) * (1.0_real64 - 0.75_real64 * (1.0_real64 - n_dot_v)**5)
        t = min(max(2.2_real64 * gloss - 0.5_real64, 0.0_real64), 1.0_real64)
        fd = rough + (smooth - rough) * t
        bump_a = 34.5_real64 * gloss * gloss - 59.0_real64 * gloss + 24.5_real64
        bump_b = max(73.2_real64 * gloss - 21.2_real64, 8.9_real64)
        chan = fd + bump_a * 2.0_real64**(-bump_b * sqrt(n_dot_h)) * l_dot_h
    end function chan

    pure real(real64) function hammon(rho, n_dot_l, n_dot_v, n_dot_h, l_dot_v, alpha)
        real(real64), intent(in) :: rho, n_dot_l, n_dot_v, n_dot_h, l_dot_v, alpha
        real(real64) :: facing, rough, smooth

        facing = 0.5_real64 + 0.5_real64 * l_dot_v
        rough = facing * (0.9_real64 - 0.4_real64 * facing) * ((0.5_real64 + n_dot_h) / max(n_dot_h, 1.0e-4_real64))
        smooth = 1.05_real64 * (1.0_real64 - (1.0_real64 - n_dot_l)**5) * (1.0_real64 - (1.0_real64 - n_dot_v)**5)
        hammon = smooth + (rough - smooth) * alpha + rho * 0.1159_real64 * PI * alpha
    end function hammon

    ! --- Feste Pipeline (DIFFUSE_FIXED), Orakel zu shaders/mesh.frag und shaders/lamps.glsl ---
    ! Alles in Bildschirmwerten (sRGB-Gamma), wie Direct3D 7/8 sie rechnete.

    ! Linearer Abfall eines Punktlichts zwischen Nah- und Fernwert: max(0, fern − d) / (fern − nah). Innerhalb des
    ! Nahwerts ist er größer als 1 (nicht begrenzt); erst das Produkt mit n·l wird auf 1 begrenzt. Ohne Fernwert 0.
    pure function fixed_falloff(distance, near, far) result(value)
        real(real64), intent(in) :: distance, near, far
        real(real64) :: value

        value = 0.0_real64
        if (far <= 0.0_real64) return
        value = max(0.0_real64, far - distance) / max(far - near, 1.0e-4_real64)
    end function fixed_falloff

    ! Beitrag eines Lichts: clamp(Abfall · n·l, 0, 1) mal Farbe (Bildschirmwerte).
    pure function fixed_light(attenuation, n_dot_l, color) result(contribution)
        real(real64), intent(in) :: attenuation, n_dot_l, color(3)
        real(real64) :: contribution(3)

        contribution = min(max(attenuation * n_dot_l, 0.0_real64), 1.0_real64) * max(color, 0.0_real64)
    end function fixed_light

    ! Bild = Textur (Bildschirmwert) mal der auf 2 begrenzten Summe aus Umgebung und Lichtern.
    pure function fixed_screen(texture_screen, total) result(screen)
        real(real64), intent(in) :: texture_screen(3), total(3)
        real(real64) :: screen(3)

        screen = max(texture_screen, 0.0_real64) * min(max(total, 0.0_real64), 2.0_real64)
    end function fixed_screen

    ! Eigenleuchten in allen Kanälen ab 1: Das Material zeigt nur die Textur (selbstleuchtend).
    pure function fixed_self_lit(emission) result(on)
        real(real64), intent(in) :: emission(3)
        logical :: on

        on = all(emission >= 1.0_real64)
    end function fixed_self_lit

    ! sRGB-Kurve wie die Hardware beim Schreiben (oben auf 1 begrenzt).
    pure function srgb_encode(linear) result(screen)
        real(real64), intent(in) :: linear(3)
        real(real64) :: screen(3)

        real(real64) :: v
        integer :: k

        do k = 1, 3
            v = min(max(linear(k), 0.0_real64), 1.0_real64)
            if (v <= 0.0031308_real64) then
                screen(k) = 12.92_real64 * v
            else
                screen(k) = 1.055_real64 * v**(1.0_real64 / 2.4_real64) - 0.055_real64
            end if
        end do
    end function srgb_encode

    ! Umgekehrte sRGB-Kurve; oben nicht begrenzt, damit Werte über 1 (Summe bis 2) erhalten bleiben.
    pure function srgb_decode(screen) result(linear)
        real(real64), intent(in) :: screen(3)
        real(real64) :: linear(3)

        real(real64) :: v
        integer :: k

        do k = 1, 3
            v = max(screen(k), 0.0_real64)
            if (v <= 0.04045_real64) then
                linear(k) = v / 12.92_real64
            else
                linear(k) = ((v + 0.055_real64) / 1.055_real64)**2.4_real64
            end if
        end do
    end function srgb_decode

end module diffuse_models
