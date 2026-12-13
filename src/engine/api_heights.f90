! Gemeinsame Höhe: Daten und Regeln; Bildwirkung nur über die ausdrückliche Parallaxregel.
module api_heights
    use, intrinsic :: iso_c_binding, only: c_float,c_double,c_int,c_bool
    use :: height_maps
    use :: project, only: asset_path
    use :: api_textures, only: texture_height_copy
    use :: engine_world, only: model_files
    use :: height_import, only: height_parallax_settings
    implicit none
    private
    public :: api_material_file_height
    public :: api_height_map,api_texture_height,api_remove_height_map,api_set_model_height
    public :: api_derived_height_map,api_height_map_sample,api_height_map_count,api_height_map_bytes
    public :: api_set_model_parallax,api_parallax_part_count,api_parallax_texture_bytes
contains
    integer(c_int) function api_material_file_height(model,material,path,old) result(id)
        character(*), intent(in) :: model,material,path
        integer(c_int), intent(in) :: old
        id=model_files%material_file_height(asset_path(model),material,asset_path(path),int(old))
    end function

    function api_height_map(path,encoding,wrap) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: encoding
        logical(c_bool), intent(in) :: wrap
        integer(c_int) :: id
        type(height_data) :: data
        character(len=:), allocatable :: error
        call height_from_file(asset_path(path),int(encoding),logical(wrap),data,error)
        id=-1
        if(len(error)==0) id=int(model_files%heights%maps%publish(data,error),c_int)
        ! Die Meldung nennt die Datei (wie „datei: Grund“ der übrigen Leser).
        if(len(error)>0) print '(3a)',path,': ',error
    end function
    function api_texture_height(texture,wrap) result(id)
        integer(c_int), intent(in) :: texture
        logical(c_bool), intent(in) :: wrap
        integer(c_int) :: id
        real(c_float), allocatable :: field(:,:)
        character(len=:), allocatable :: key,error
        logical :: ok
        type(height_data) :: data
        id=-1
        call texture_height_copy(int(texture),field,key,ok)
        if(.not.ok) then
            print '(a)', 'Höhe: ungültiger Textursatz oder Speicher nicht verfügbar.'
            return
        end if
        call height_from_float(field,'texture-set:'//key,logical(wrap),data,error)
        if(len(error)==0) id=int(model_files%heights%maps%publish(data,error),c_int)
        if(len(error)>0) print '(a)',error
    end function
    function api_derived_height_map(path,material) result(id)
        character(len=*), intent(in) :: path,material
        integer(c_int) :: id
        type(height_data) :: data
        character(len=:), allocatable :: error
        data=model_files%derived_height(asset_path(path),material,error)
        id=-1
        if(len(error)==0) id=int(model_files%heights%maps%publish(data,error),c_int)
        if(len(error)>0) print '(a)',error
    end function
    subroutine api_remove_height_map(height)
        integer(c_int), intent(in) :: height
        call model_files%heights%maps%remove(int(height))
    end subroutine
    function api_set_model_height(path,material,inherit,enabled,height,scale,midlevel, &
        u_scale,v_scale,u_offset,v_offset) result(ok)
        character(len=*), intent(in) :: path,material
        logical(c_bool), intent(in) :: inherit,enabled
        integer(c_int), intent(in) :: height
        real(c_float), intent(in) :: scale,midlevel,u_scale,v_scale,u_offset,v_offset
        logical(c_bool) :: ok
        type(height_assignment) :: p
        p%id=int(height); p%scale=scale; p%midlevel=midlevel
        p%uv_scale=[u_scale,v_scale]; p%uv_offset=[u_offset,v_offset]
        ok=logical(model_files%heights%set(asset_path(path),material,logical(inherit),logical(enabled),p),c_bool)
        if(.not.ok) print '(a)', 'Höhe: ungültige Zuweisung oder Regelvorrat erschöpft; alter Stand bleibt.'
    end function
    function api_height_map_sample(height,u,v) result(h)
        integer(c_int), intent(in) :: height
        real(c_double), intent(in) :: u,v
        real(c_double) :: h
        h=model_files%heights%maps%sample(int(height),[u,v])
    end function
    function api_height_map_count() result(n)
        integer(c_int) :: n
        n=int(model_files%heights%maps%count(),c_int)
    end function
    function api_height_map_bytes() result(n)
        integer(c_int) :: n
        n=int(model_files%heights%maps%bytes(),c_int)
    end function
    ! Parallax: Regel je Modell oder Material, unabhängig von Laden und Höhe; atomar.
    function api_set_model_parallax(path,material,inherit,enabled,min_steps,max_steps,fade_start,fade_end) result(ok)
        character(len=*), intent(in) :: path,material
        logical(c_bool), intent(in) :: inherit,enabled
        integer(c_int), intent(in) :: min_steps,max_steps
        real(c_float), intent(in) :: fade_start,fade_end
        logical(c_bool) :: ok
        type(height_parallax_settings) :: settings
        settings=height_parallax_settings(int(min_steps),int(max_steps),fade_start,fade_end)
        ok=logical(model_files%parallax%set(asset_path(path),material,logical(inherit),logical(enabled),settings),c_bool)
        if(.not.ok) print '(a)', 'Parallax: ungültige Regel oder Regelvorrat erschöpft; alter Stand bleibt.'
    end function
    function api_parallax_part_count() result(n)
        integer(c_int) :: n
        call model_files%refresh_parallax()
        n=int(model_files%parallax_parts,c_int)
    end function
    function api_parallax_texture_bytes() result(n)
        integer(c_int) :: n
        call model_files%refresh_parallax()
        n=int(model_files%height_gpu%bytes,c_int)
    end function
end module api_heights
