! Zeilenauftrag für ein Kleinbild. Das Programm samt festen Eingaben gehört dem Auftrag.
! Beim Rezept benutzt die Anzeige dieselben Torusfelder und Normalen wie die Materialkarte.
module material_grid
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: uv_programs, only: uv_inputs, uv_program, evaluate_program32, MAX_UV_OUTPUTS, UV_OK
    use :: uv_program_maps, only: uv_sample_map
    use :: procedural_recipe, only: texture_recipe, field_kernel
    use :: derived_maps, only: srgb_byte, map_byte, height_normal
    implicit none
    private
    public :: grid_job, grid_size_ok, program_grid_rows, texel_point, GRID_COLOR, GRID_VALUE, GRID_NORMAL
    integer, parameter :: GRID_COLOR = 1, GRID_VALUE = 2, GRID_NORMAL = 3

    type :: grid_job
        type(uv_program) :: program
        type(uv_inputs) :: inputs
        type(uv_sample_map) :: texels
        type(texture_recipe) :: recipe
        integer :: channel = GRID_COLOR, output = 1, next = 0
        logical :: from_recipe = .false., deriving = .false.
        integer(c_int8_t), allocatable :: pixels(:,:,:)
        real(c_float), allocatable :: heights(:)
    contains
        procedure :: advance
    end type
contains
    pure logical function grid_size_ok(width, height)
        integer, intent(in) :: width, height
        grid_size_ok = min(width,height) >= 1 .and. max(width,height) <= 128
    end function

    ! first zählt ab null. uv und Objektort werden wie die FFI-Eingaben des Einzelorakels
    ! getrennt auf Float32 gerundet. Die Rückgabe enthält die vier Float32-Komponenten vor der Byte-Umrechnung.
    subroutine program_grid_rows(job, width, height, first, rgba, ok)
        type(grid_job), intent(in) :: job
        integer, intent(in) :: width, height, first
        real(c_float), intent(out) :: rgba(:,:,:)
        logical, intent(out) :: ok
        type(uv_inputs) :: point
        real(c_float) :: values(4, MAX_UV_OUTPUTS)
        integer :: x, y, status(MAX_UV_OUTPUTS)
        logical :: mapped

        ok = .false.
        point = job%inputs
        mapped = job%texels%valid()
        do y = 1, size(rgba,3)
            do x = 1, width
                call texel_point(width, height, x, first + y, point)
                if (mapped) then
                    call evaluate_program32(job%program, point, values, status, texels=job%texels)
                else
                    call evaluate_program32(job%program, point, values, status)
                end if
                if (status(job%output) /= UV_OK) return
                rgba(:,x,y) = values(:,job%output)
            end do
        end do
        ok = .true.
    end subroutine

    ! Eingaben am Mittelpunkt des Texels in Spalte x und Zeile y (beide ab 1, y im ganzen Bild): UV und Objektort wie die
    ! FFI-Eingaben des Einzelorakels getrennt auf Float32 gerundet. Gemeinsam für Kleinbild und Bildexport.
    pure subroutine texel_point(width, height, x, y, point)
        integer, intent(in) :: width, height, x, y
        type(uv_inputs), intent(inout) :: point
        real(real64) :: u, v
        v = (y - 0.5_real64) / height
        u = (x - 0.5_real64) / width
        point%uv(1,:) = real(u,c_float)
        point%uv(2,:) = real(v,c_float)
        point%object = real([u-0.5_real64, 0.5_real64-v, 0.0_real64],c_float)
        point%world = point%object
    end subroutine

    ! -1 Fehler, 0 weitere Arbeit, 1 vollständig. Eine zweite Phase liest erst das ganze Höhenfeld.
    integer function advance(self, rows) result(status)
        class(grid_job), intent(inout) :: self
        integer, intent(in) :: rows
        integer :: width, height, count, x, y, i, first, last
        real(c_float), allocatable :: rgba(:,:,:), fields(:,:)
        logical :: ok

        status = -1
        if (rows < 1) return
        width = size(self%pixels,2)
        height = size(self%pixels,3)
        if (self%next == height) then
            status = 1
            return
        end if
        count = min(rows, height - self%next)
        first = self%next + 1
        last = self%next + count
        if (self%deriving) then
            do concurrent (y=first:last,x=1:width)
                self%pixels(:,x,y) = height_normal(self%heights,x,y,width,height,self%recipe%normal_strength,.true.)
            end do
        else if (self%from_recipe) then
            allocate(fields(7,width*count))
            call field_kernel(self%recipe, fields, self%next*width+1, width, height)
            if (self%channel == GRID_NORMAL) then
                self%heights(self%next*width+1:last*width) = fields(4,:)
            else
                do y=first,last
                    do x=1,width
                        i = (y-first)*width+x
                        if (self%channel == GRID_VALUE) then
                            self%pixels(1:3,x,y) = srgb_byte(fields(4,i))
                        else
                            self%pixels(1:3,x,y) = srgb_byte(fields(1:3,i))
                        end if
                    end do
                end do
            end if
        else
            allocate(rgba(4,width,count))
            call program_grid_rows(self,width,height,self%next,rgba,ok)
            if (.not. ok) return
            ! Das Orakel erlaubt den ganzen Float32-Bereich. Die Anzeige sättigt bereits
            ! hier, damit auch sehr große negative Zahlen im linearen Ast von sRGB gelten.
            if (self%channel /= GRID_NORMAL) rgba = max(0.0_c_float,min(1.0_c_float,rgba))
            select case (self%channel)
            case (GRID_NORMAL)
                self%pixels(1:3,:,first:last) = map_byte(0.5_c_float + 0.5_c_float*rgba(1:3,:,:))
            case (GRID_VALUE)
                do i=1,3
                    self%pixels(i,:,first:last) = srgb_byte(rgba(1,:,:))
                end do
            case default
                self%pixels(1:3,:,first:last) = srgb_byte(rgba(1:3,:,:))
            end select
        end if
        self%pixels(4,:,first:last) = -1_c_int8_t
        self%next = last
        if (last == height .and. allocated(self%heights) .and. .not. self%deriving) then
            self%deriving = .true.
            self%next = 0
        end if
        status = merge(1, 0, self%next == height)
    end function
end module material_grid
