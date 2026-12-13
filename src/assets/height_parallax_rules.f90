! Parallax: dauerhafte Regeln je Modell und Material, ob ein Teil POM bekommt und mit welchen Schritten und
! welcher Abblendung. Die Höhe selbst kommt aus dem Höhenvertrag (height_materials, Datei-extras); diese Regeln
! schalten nur das Verfahren. Material vor Modell, false sperrt, nil (inherit) nimmt die eigene Regel zurück; ohne
! Regel gilt die Datei (extras.parallax mit Hub über 0). Weltleeren und F5 lassen die Regeln stehen.
module height_parallax_rules
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: height_import, only: height_parallax_settings
    use :: model_rules, only: model_rule_index
    implicit none
    private

    ! Grenzen: 4..32 Schritte, Abblendung bis 1000 m.
    integer, parameter, public :: MIN_PARALLAX_STEPS = 4, MAX_PARALLAX_STEPS = 32
    real(c_float), parameter, public :: MAX_PARALLAX_FADE = 1000.0_c_float
    ! Größter Hub, den Parallax annimmt (der Höhenvertrag erlaubt 1 m für die spätere Verschiebung).
    real(c_float), parameter, public :: MAX_PARALLAX_DEPTH = 0.10_c_float
    integer, parameter :: MAX_PARALLAX_RULES = 256

    type :: parallax_rule
        logical :: enabled = .false.
        type(height_parallax_settings) :: settings
    end type parallax_rule

    type, public :: parallax_registry
        type(parallax_rule), private :: rules(MAX_PARALLAX_RULES)
        type(model_rule_index), private :: index
        ! Zählt jede gelungene Änderung (refresh_parallax in models.f90 bestimmt danach die Teile neu).
        integer :: changes = 0
    contains
        procedure :: set => set_parallax_rule
        procedure :: get => get_parallax_rule
        procedure :: destroy => destroy_parallax
    end type parallax_registry

    public :: valid_parallax_settings
contains
    pure logical function valid_parallax_settings(settings) result(ok)
        type(height_parallax_settings), intent(in) :: settings
        ok = .false.
        if (settings%min_steps < MIN_PARALLAX_STEPS .or. settings%max_steps > MAX_PARALLAX_STEPS) return
        if (settings%min_steps > settings%max_steps) return
        if (.not. all(ieee_is_finite([settings%fade_start, settings%fade_end]))) return
        if (settings%fade_start < 0.0_c_float .or. settings%fade_end <= settings%fade_start) return
        if (settings%fade_end > MAX_PARALLAX_FADE) return
        ok = .true.
    end function valid_parallax_settings

    ! Atomar: Bei falschen Werten oder vollem Vorrat bleibt alles, wie es war, und das Ergebnis ist falsch.
    logical function set_parallax_rule(self, path, material, inherit, enabled, settings) result(ok)
        class(parallax_registry), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit, enabled
        type(height_parallax_settings), intent(in) :: settings
        integer :: selected, free

        ok = .false.
        selected = 0
        free = 0
        if (len(path) == 0 .or. len(path) > 1024 .or. len(material) > 1024) return
        if (enabled .and. .not. inherit) then
            if (.not. valid_parallax_settings(settings)) return
        end if
        selected = self%index%exact(path, material)
        free = self%index%vacant(MAX_PARALLAX_RULES)
        if (inherit) then
            if (selected > 0) then
                call self%index%remove(path, material)
                self%rules(selected) = parallax_rule()
                self%changes = self%changes + 1
            end if
            ok = .true.
            return
        end if
        if (selected == 0) selected = free
        if (selected == 0) return
        call self%index%put(path, material, selected)
        self%rules(selected)%enabled = enabled
        self%rules(selected)%settings = height_parallax_settings()
        if (enabled) self%rules(selected)%settings = settings
        self%changes = self%changes + 1
        ok = .true.
    end function set_parallax_rule

    ! Wirksame Regel: die des Materials, sonst die des Modells (Material leer); found falsch, wenn keine besteht.
    subroutine get_parallax_rule(self, path, material, settings, found, enabled)
        class(parallax_registry), intent(in) :: self
        character(len=*), intent(in) :: path, material
        type(height_parallax_settings), intent(out) :: settings
        logical, intent(out) :: found, enabled
        integer :: selected

        selected = 0
        found = .false.
        enabled = .false.
        settings = height_parallax_settings()
        selected = self%index%effective(path, material)
        if (selected == 0) return
        found = .true.
        enabled = self%rules(selected)%enabled
        settings = self%rules(selected)%settings
    end subroutine get_parallax_rule
    subroutine destroy_parallax(self)
        class(parallax_registry), intent(inout) :: self
        self%rules = parallax_rule()
        call self%index%clear()
        ! Den Änderungszähler fortführen, damit auch ein wiederverwendeter Cache neu bestimmt wird.
        self%changes = self%changes + 1
    end subroutine destroy_parallax
end module height_parallax_rules
