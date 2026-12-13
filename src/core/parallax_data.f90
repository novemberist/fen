! Parallax je Materialteil und Zeichenauftrag: die Höhenkarte auf der
! Grafikkarte und die Werte des Material-Blocks in mesh.frag. Ohne Höhe (c_null_ptr) zeichnet der Teil wie bisher.
! Dazu der Abhängigkeitsplatz der UV-Programme: dieselbe Bindung, eine
! eigene Karte und eigene Samplerwahl je Teil.
module parallax_data
    use, intrinsic :: iso_c_binding, only: c_float, c_ptr, c_null_ptr
    implicit none
    private

    integer, parameter, public :: PARALLAX_VALUES = 12

    ! values in der Folge von Material.parallax_height, parallax_fade, parallax_uv: Hub in Weltmetern, Bezugshöhe,
    ! kleinste und größte Zahl der Suchschritte; Beginn und Ende der Abblendung in Metern, zwei frei; UV-Maßstab und
    ! Versatz der Höhenkarte (q = UV0 · Maßstab + Versatz).
    type, public :: parallax_draw
        type(c_ptr) :: height = c_null_ptr
        real(c_float) :: values(PARALLAX_VALUES) = 0.0_c_float
    end type parallax_draw

    ! Abhängigkeitskarte eines Teils mit UV-Programm, das `sample 0` liest: Textur (c_null_ptr: keine; dann bindet
    ! der Renderer ein beliebiges Bild, das kein Programm liest) und Sampler aus dem Vorrat dependent_sampler: Rand je
    ! Achse 1 wiederholen, 2 Rand, 3 spiegeln; nächster Nachbar statt linear; Mips.
    ! Dazu die Programmkarten 1 und 2 der Materialprogramme (`sample 1`, `sample 2`) mit denselben Angaben je Karte
    ! (program_*(k), k = 1, 2); die Kopien der Aufträge nehmen den ganzen Typ. Dazu der Würfel (Programmkarte 3,
    ! `cube`) mit Filter, Mips und Anisotropie; Rand je Achse hat er keinen (Vulkan filtert über die Flächenkanten).
    type, public :: dependent_draw
        ! Anisotropie der sechs Teilkarten (Farbe bis Emission), 0 bisheriger Weg.
        integer :: part_anisotropy(0:5) = 0
        type(c_ptr) :: texture = c_null_ptr
        integer :: wrap(2) = 1
        integer :: anisotropy = 0 ! 0 bisheriger Filter; sonst ausdrücklich 2, 4, 8 oder 16.
        logical :: nearest = .false., mips = .true.
        ! Mipfilter unabhängig vom Filter (nächste Stufe statt linear).
        logical :: mip_nearest = .false.
        type(c_ptr) :: program_texture(2) = c_null_ptr
        integer :: program_wrap(2, 2) = 1
        integer :: program_anisotropy(2) = 0
        logical :: program_nearest(2) = .false., program_mips(2) = .true.
        logical :: program_mip_nearest(2) = .false.
        type(c_ptr) :: cube_texture = c_null_ptr
        integer :: cube_anisotropy = 0
        logical :: cube_nearest = .false., cube_mips = .true., cube_mip_nearest = .false.
    end type dependent_draw
end module parallax_data
