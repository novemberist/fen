! Dauerhafte Modellregeln halten Höhen unabhängig von geladenen Netzen; Weltleeren und F5 erhalten sie.
module height_materials
    use :: height_maps
    use :: model_rules, only: model_rule_index
    implicit none
    private
    integer, parameter :: MAX_HEIGHT_RULES = 256 ! Setzer liefert false und lässt den alten Stand bestehen.
    type :: height_rule
        logical :: enabled = .false.
        type(height_assignment) :: assignment
    end type
    type, public :: height_registry
        type(height_pool) :: maps
        type(height_rule), private :: rules(MAX_HEIGHT_RULES)
        type(model_rule_index), private :: index
        ! Zählt jede gelungene Änderung der Regeln (Parallax bestimmt danach seine Stände neu).
        integer :: changes = 0
    contains
        procedure :: set => set_height_rule
        procedure :: get => get_height_rule
        procedure :: destroy => destroy_heights
    end type
contains
    logical function set_height_rule(self,path,material,inherit,enabled,p) result(ok)
        class(height_registry), intent(inout) :: self
        character(len=*), intent(in) :: path,material
        logical, intent(in) :: inherit,enabled
        type(height_assignment), intent(in) :: p
        integer :: selected,free,old
        ok=.false.; selected=0; free=0
        if(len(path)==0.or.len(path)>1024.or.len(material)>1024) return
        if(enabled.and..not.inherit) then
            if(.not.valid_assignment(p)) return
            if(self%maps%resolve(p%id)==0) return
        end if
        selected = self%index%exact(path, material)
        free = self%index%vacant(MAX_HEIGHT_RULES)
        if(selected==0) then
            if(inherit) then
                ok=.true.
                return
            end if
            selected=free
        end if
        if(selected==0) return
        old=self%rules(selected)%assignment%id
        if(enabled.and..not.inherit) then
            if(.not.self%maps%retain(p%id)) return
        end if
        if(old>0) call self%maps%drop(old)
        self%rules(selected)=height_rule()
        if (inherit) call self%index%remove(path, material)
        if(.not.inherit) then
            call self%index%put(path, material, selected)
            self%rules(selected)%enabled=enabled
            if(enabled) self%rules(selected)%assignment=p
        end if
        self%changes=self%changes+1
        ok=.true.
    end function
    ! Materialregel vor Modellregel; false ist eine ausdrückliche Sperre, found trennt sie von Vererbung.
    subroutine get_height_rule(self,path,material,p,found,enabled)
        class(height_registry), intent(in) :: self
        character(len=*), intent(in) :: path,material
        type(height_assignment), intent(out) :: p
        logical, intent(out) :: found,enabled
        integer :: selected
        selected=0; found=.false.; enabled=.false.; p=height_assignment()
        selected = self%index%effective(path, material)
        if(selected==0) return
        found=.true.; enabled=self%rules(selected)%enabled; p=self%rules(selected)%assignment
    end subroutine
    subroutine destroy_heights(self)
        class(height_registry), intent(inout) :: self
        integer :: i
        do i=1,MAX_HEIGHT_RULES
            if(self%rules(i)%assignment%id>0) call self%maps%drop(self%rules(i)%assignment%id)
            self%rules(i)=height_rule()
        end do
        call self%index%clear()
        call self%maps%destroy()
        ! Nur Cache-Abbau, niemals Weltleeren; Generationen werden nicht zurückgesetzt.
    end subroutine
end module height_materials
