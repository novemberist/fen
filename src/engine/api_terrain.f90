! Skript-API für Gelände aus einer Höhenkarte (src/scene/terrain.f90): Das Bild wird zu einem Raster von Höhen, das
! Raster zu Stücken, jedes Stück zu einem Modell in mehreren Feinheiten (die gröberen als Fernfassungen) und zu
! einer Entity mit dem feinsten Netz als Kollision. Alles Weitere (Licht, Schatten, Decals, Bewuchs, Wegfindung)
! behandelt die Stücke wie jedes andere Modell.
module api_terrain
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use :: api_entities, only: api_despawn, api_spawn
    use :: api_models, only: api_model_set_detail
    use :: api_textures, only: api_model_set_textures
    use :: api_physics, only: api_body_set_mesh
    use :: engine_world, only: model_far, MAX_MODELS, model_bounds, model_centers, model_high, model_low, model_files, scene_entities, texture_files
    use :: images, only: decode_file, decoded_image
    use :: model_source, only: ALPHA_OPAQUE, source_model
    use :: models, only: model, offer_model
    use :: project, only: asset_path
    use :: terrain, only: terrain_field
    implicit none
    private

    public :: api_terrain_set_textures, api_terrain_create, api_terrain_height, api_terrain_remove, api_terrain_clear

    integer, parameter :: MAX_TERRAINS = 8
    ! Feiner als so wird kein Raster: Ein größeres Bild wird in Schritten gelesen.
    integer, parameter :: MAX_SAMPLES = 2049
    ! Höchstens so viele Stücke je Seite, und Felder je Stück mindestens so viele.
    integer, parameter :: CHUNKS_PER_SIDE = 16, LEAST_CELLS = 16
    ! Detailstufen: jede halb so fein wie die vorige; ein Stück hat in der gröbsten noch mindestens so viele Felder.
    integer, parameter :: LEVELS = 4, COARSEST_CELLS = 4

    type :: terrain_record
        logical :: used = .false.
        type(terrain_field) :: field
        integer, allocatable :: chunks(:)      ! Kennungen der Entities der Stücke
    end type terrain_record

    type(terrain_record), target :: terrains(MAX_TERRAINS)
    ! Zählt alle je angelegten Gelände, damit die Namen ihrer Modelle nie doppelt vorkommen.
    integer :: made = 0

contains

    ! Legt ein Gelände an: heights_path ist ein Bild, dessen Helligkeit die Höhe gibt (Schwarz 0, Weiß height; in
    ! farbigen Bildern zählt Rot grob und Grün fein, zusammen 65536 Stufen). (x, y, z) ist die Mitte seiner
    ! Grundfläche, size_x und size_z deren Kanten. texture_path ist das Bild auf dem Boden, tiles wie oft es über
    ! das Gelände gekachelt ist (1: einmal über das Ganze gespannt). detail: Entfernung, ab der die erste gröbere
    ! Fassung eines Stücks gilt (0: das Dreifache seiner Kante). Liefert seine Nummer ab 0 oder -1.
    function api_terrain_create(heights_path, x, y, z, size_x, size_z, height, texture_path, tiles, detail) result(id)
        character(len=*), intent(in) :: heights_path, texture_path
        real(c_float), intent(in) :: x, y, z, size_x, size_z, height, tiles, detail
        integer(c_int) :: id

        type(decoded_image) :: image
        type(source_model) :: made_model
        type(model), pointer :: shape
        character(len=64) :: name(LEVELS)
        real(c_float) :: centre(3), low, high, skirt, switch
        integer :: place, stride, nx, nz, i, j, column, row, first, cells, per_side_x, per_side_z, ci, cj, i0, j0, cx, cz
        integer :: level, levels_here, step, surface, entity, count, model_index
        logical(c_bool) :: has_body

        id = -1
        do place = 1, MAX_TERRAINS
            if (.not. terrains(place)%used) exit
        end do
        if (place > MAX_TERRAINS) then
            print '(a, i0, a)', "terrain_create: kein Platz mehr (höchstens ", MAX_TERRAINS, " Gelände)"
            return
        end if
        image = decode_file(asset_path(heights_path))
        if (.not. image%valid() .or. min(image%width, image%height) < 2 .or. size_x <= 0.0_c_float &
            .or. size_z <= 0.0_c_float) then
            print '(3a)', "terrain_create: Die Höhenkarte ", heights_path, " ist nicht lesbar oder zu klein."
            return
        end if

        associate (t => terrains(place))
            ! Das Bild als Raster von Höhen; ein zu großes in gleichmäßigen Schritten.
            stride = max(1, (max(image%width, image%height) - 2) / (MAX_SAMPLES - 1) + 1)
            nx = (image%width - 1) / stride + 1
            nz = (image%height - 1) / stride + 1
            if (allocated(t%field%heights)) deallocate (t%field%heights)
            allocate (t%field%heights(nx, nz))
            do j = 1, nz
                row = (j - 1) * stride + 1
                do i = 1, nx
                    column = (i - 1) * stride + 1
                    first = 4 * (column - 1)
                    ! Vorzeichenbehaftete Bytes; Rot zählt 256-fach, Grün einfach. Ein graues Bild (Rot gleich Grün)
                    ! ergibt so dieselben 256 Stufen wie seine Helligkeit.
                    t%field%heights(i, j) = height * real(256 * iand(int(image%rows(first + 1, row)), 255) &
                                                          + iand(int(image%rows(first + 2, row)), 255), c_float) / 65535.0_c_float
                end do
            end do
            call image%release()
            t%field%origin = [x - 0.5_c_float * size_x, y, z - 0.5_c_float * size_z]
            t%field%spacing = [size_x / real(nx - 1, c_float), size_z / real(nz - 1, c_float)]

            ! Stücke: so viele Felder je Stück, dass es je Seite höchstens CHUNKS_PER_SIDE werden.
            cells = LEAST_CELLS
            do while ((max(nx, nz) - 2) / cells + 1 > CHUNKS_PER_SIDE)
                cells = 2 * cells
            end do
            per_side_x = (nx - 2) / cells + 1
            per_side_z = (nz - 2) / cells + 1
            if (allocated(t%chunks)) deallocate (t%chunks)
            allocate (t%chunks(per_side_x * per_side_z))
            made = made + 1
            count = 0
            low = minval(t%field%heights)
            high = maxval(t%field%heights)
            ! Die Schürze reicht so tief, wie zwei Stücke verschiedener Feinheit an einer Kante auseinanderliegen
            ! können: großzügig bemessen aus der Steilheit des ganzen Geländes.
            skirt = max(0.5_c_float * maxval(t%field%spacing), 0.03_c_float * (high - low))
            do cj = 1, per_side_z
                do ci = 1, per_side_x
                    i0 = (ci - 1) * cells + 1
                    j0 = (cj - 1) * cells + 1
                    cx = min(cells, nx - i0)
                    cz = min(cells, nz - j0)
                    centre = t%field%origin + [(real(i0 - 1, c_float) + 0.5_c_float * real(cx, c_float)) * t%field%spacing(1), &
                                               0.5_c_float * (low + high), &
                                               (real(j0 - 1, c_float) + 0.5_c_float * real(cz, c_float)) * t%field%spacing(2)]
                    ! Von der gröbsten zur feinsten Fassung, damit jede ihre Fernfassung schon vorfindet.
                    levels_here = 1
                    do level = 2, LEVELS
                        step = 2**(level - 1)
                        if (mod(cx, step) /= 0 .or. mod(cz, step) /= 0 .or. min(cx, cz) / step < COARSEST_CELLS) exit
                        levels_here = level
                    end do
                    do level = levels_here, 1, -1
                        step = 2**(level - 1)
                        write (name(level), '(a, i0, a, i0, a, i0, a, i0)') "terrain:", made, ":", ci, ":", cj, "#mesh", level - 1
                        if (allocated(made_model%parts)) deallocate (made_model%parts)
                        call t%field%chunk(i0, j0, cx, cz, step, centre, max(tiles, 1.0e-3_c_float), skirt, &
                                           made_model%mesh%vertices, made_model%mesh%indices, surface)
                        allocate (made_model%parts(1))
                        made_model%parts(1)%material = "Gelände"
                        made_model%parts(1)%first_index = 0
                        made_model%parts(1)%index_count = size(made_model%mesh%indices)
                        made_model%parts(1)%texture_path = ""
                        if (len_trim(texture_path) > 0) made_model%parts(1)%texture_path = asset_path(trim(texture_path))
                        made_model%parts(1)%roughness = 0.9_c_float
                        made_model%parts(1)%alpha_mode = ALPHA_OPAQUE
                        call offer_model(asset_path(trim(name(level))), made_model)
                        model_index = model_files%index_of(asset_path(trim(name(level))), texture_files)
                        if (model_index > MAX_MODELS) then
                            print '(a, i0, a)', "terrain_create: zu viele verschiedene Modelle (höchstens ", MAX_MODELS, ")"
                            exit
                        end if
                        shape => model_files%loaded_model(model_index)
                        model_bounds(model_index) = shape%bound
                        model_centers(:, model_index) = shape%center
                        model_low(:, model_index) = shape%low
                        model_high(:, model_index) = shape%high
                        ! Kollidiert wird nur mit der Oberfläche, nicht mit der Schürze: Deren senkrechte Flächen
                        ! lägen als unsichtbare Wände unter jeder Kante zwischen zwei Stücken.
                        if (level == 1 .and. allocated(shape%collision_indices)) then
                            shape%collision_indices = shape%collision_indices(:surface)
                        end if
                    end do
                    if (model_index > MAX_MODELS) cycle
                    ! Ab switch gilt die erste gröbere Fassung, jede weitere beim Doppelten.
                    switch = detail
                    if (switch <= 0.0_c_float) switch = 3.0_c_float * real(cells, c_float) * maxval(t%field%spacing)
                    do level = 1, levels_here - 1
                        call api_model_set_detail(trim(name(level)), trim(name(level + 1)), switch * 2.0_c_float**(level - 1))
                    end do
                    entity = api_spawn(trim(name(1)))
                    if (entity < 0) cycle
                    call scene_entities%set_transform(scene_entities%resolve(entity), centre, [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                                      [1.0_c_float, 1.0_c_float, 1.0_c_float])
                    has_body = api_body_set_mesh(int(entity, c_int))
                    count = count + 1
                    t%chunks(count) = entity
                end do
            end do
            t%chunks = t%chunks(:count)
            t%used = .true.
            print '(3a, i0, a, i0, a, i0, a, i0, a)', "Gelände angelegt: ", heights_path, " (", nx, " x ", nz, " Höhen, ", count, &
                " Stücke zu ", cells, " Feldern)"
        end associate
        id = int(place - 1, c_int)
    end function api_terrain_create

    ! Gelände besteht aus gewöhnlichen Modellen: alle Stücke und ihre von Hand angelegten Fernfassungen tauschen.
    function api_terrain_set_textures(id, texture) result(count)
        integer(c_int), intent(in) :: id, texture
        integer(c_int) :: count
        integer :: k,slot,index,level
        character(len=:), allocatable :: path
        count=0
        if(id<0.or.id>=MAX_TERRAINS) return
        if(.not.terrains(id+1)%used) return
        do k=1,size(terrains(id+1)%chunks)
            slot=scene_entities%resolve(terrains(id+1)%chunks(k))
            if(slot<0) cycle
            index=scene_entities%model_of(slot+1)
            do level=1,LEVELS
                if(index<1.or.index>MAX_MODELS) exit
                if(.not.model_files%is_loaded(index)) exit
                path=model_files%path_of(index)
                count=count+api_model_set_textures(path,0_c_int,'Gelände',texture)
                index=model_far(index)
            end do
        end do
    end function api_terrain_set_textures

    ! Höhe des Geländes über dem Ort (x, z); ein sehr kleiner Wert (unter -1e8), wo es nicht liegt.
    function api_terrain_height(id, x, z) result(height)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, z
        real(c_float) :: height

        logical :: inside

        height = -1.0e9_c_float
        if (id < 0 .or. id >= MAX_TERRAINS) return
        if (.not. terrains(id + 1)%used) return
        call terrains(id + 1)%field%height_at(x, z, height, inside)
        if (.not. inside) height = -1.0e9_c_float
    end function api_terrain_height

    ! Entfernt alle Gelände (für das Leeren der Welt).
    subroutine api_terrain_clear()
        integer :: id

        do id = 0, MAX_TERRAINS - 1
            call api_terrain_remove(int(id, c_int))
        end do
    end subroutine api_terrain_clear

    ! Entfernt das Gelände: Seine Stücke verschwinden aus der Welt. Ihre Modelle bleiben im Vorrat der Engine.
    subroutine api_terrain_remove(id)
        integer(c_int), intent(in) :: id

        integer :: k

        if (id < 0 .or. id >= MAX_TERRAINS) return
        if (.not. terrains(id + 1)%used) return
        do k = 1, size(terrains(id + 1)%chunks)
            call api_despawn(int(terrains(id + 1)%chunks(k), c_int))
        end do
        terrains(id + 1)%used = .false.
    end subroutine api_terrain_remove

end module api_terrain
