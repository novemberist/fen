! Rezepte sind Anlegeoperationen. CPU-Karten und GPU-Cache leben bis remove_texture, auch über world_clear.
! Bildplätze der Decals (decal_image_place, forget_decal_place): F6 hängt ihre Halter über follow_decal_slot um.
module api_textures
    use, intrinsic :: iso_c_binding, only: c_float,c_bool,c_int,c_int8_t,c_ptr,c_loc,c_null_ptr,c_associated
    use, intrinsic :: iso_fortran_env, only: int64
    use :: procedural_recipe
    use :: procedural_maps
    use :: derived_maps, only: srgb_byte
    use :: texture_baker, only: bake_recipe,load_baked_texture,cached_texture_maps
    use :: baked_maps, only: text_hash
    use :: models, only: model, model_part, set_part_procedural, clear_part_procedural
    use :: material_png, only: observe_png
    use :: convert_files, only: canonical
    use :: convert_zip, only: safe_member_name
    use :: images, only: write_png
    use :: api_models, only: model_number,part_chosen
    use :: image_sources, only: begin_images, end_images
    use :: project, only: game_directory, workspace_directory, asset_path, is_symbolic_link, write_root_rest, write_root_directory
    use :: sdl3_filesystem, only: path_information, SDL_PATHTYPE_DIRECTORY, sdl_path_info
    use :: engine_world, only: hud,model_files,texture_files,scene_decals,decal_image_count,decal_image_paths,decal_images, &
        MAX_DECAL_IMAGES,shared_text,decal_image_slots
    use :: decals, only: decal_text, named, names
    implicit none
    private
    public :: api_texture_recipe_buffer,api_make_texture,api_remove_texture,api_model_set_textures,api_texture_save
    public :: api_material_png_state
    public :: api_texture_count,api_texture_bytes,texture_decal_image,collect_decal_textures,texture_set_maps
    public :: texture_height_copy, save_target
    public :: read_recipe
    public :: api_bake_texture,api_load_texture_set
    public :: decal_image_place,forget_decal_place,follow_decal_slot
    integer, parameter :: MAX_TEXTURE_SETS=64 ! Fehler beim Anlegen, keine Wiedervergabe alter Kennungen.
    integer(int64), parameter :: MAX_TEXTURE_CPU_BYTES=268435456_int64 ! 256 MiB; Anlegen liefert 0 bei Überschreitung.
    ! 688 Floats der übrigen Eingaben, der Holzblock (689..707), Übergang und Farbraum der Rampe (708, 709), Startwert
    ! je Knoten (710..741: 0 nach dem Platz, sonst Startwert + 1).
    integer, parameter :: RECIPE_BUFFER_SIZE=RECIPE_FLOATS
    real(c_float), target, save :: recipe_buffer(RECIPE_BUFFER_SIZE)=0
    type :: cached_set
        integer :: id=0,width=0,rows=0,image=0
        logical :: pending=.false.
        integer(int64) :: bytes=0
        real(c_float) :: emission_color(3)=0
        character(len=:), allocatable :: key
        type(texture_maps) :: maps
        type(c_ptr) :: textures(3)=c_null_ptr
    end type cached_set
    type(cached_set), save :: cache(MAX_TEXTURE_SETS)
    integer, save :: last_id=0
    ! Längste Zielpfade von save-texture: absolute Projektpfade sind länger als die 180 von build/.
    integer, parameter :: SAVE_PATH_LIMIT=1024

contains
    ! Nur die Float-Höhe kopieren, keine unnötigen drei Farb-/PBR-Karten als Zwischenstand.
    subroutine texture_height_copy(id,field,key,ok)
        integer, intent(in) :: id
        real(c_float), allocatable, intent(out) :: field(:,:)
        character(len=:), allocatable, intent(out) :: key
        logical, intent(out) :: ok
        integer :: slot,status
        slot=set_slot(id); ok=.false.; key=''
        if(slot==0) return
        if(.not.allocated(cache(slot)%maps%height)) return
        allocate(field(size(cache(slot)%maps%height,1),size(cache(slot)%maps%height,2)),stat=status)
        if(status/=0) return
        field=cache(slot)%maps%height
        key=cache(slot)%key
        ok=.true.
    end subroutine

    function api_texture_recipe_buffer() result(pointer)
        type(c_ptr) :: pointer
        pointer=c_loc(recipe_buffer)
    end function api_texture_recipe_buffer

    ! Der Leser steht als recipe_from_floats in procedural_recipe (auch für Bildnamen recipe:…).
    function read_recipe(seed,count,stops,r) result(ok)
        integer(c_int), intent(in) :: seed,count,stops
        type(texture_recipe), intent(out) :: r
        logical :: ok
        call recipe_from_floats(int(seed),int(count),int(stops),recipe_buffer,r,ok)
    end function read_recipe

    function api_make_texture(width,rows,seed,nodes,stops) result(id)
        integer(c_int), intent(in) :: width,rows,seed,nodes,stops
        integer(c_int) :: id
        type(texture_recipe) :: r
        character(len=:), allocatable :: key
        integer :: i,slot
        integer(int64) :: bytes
        call collect_decal_textures()
        id=0
        if(width<2.or.rows<2.or.width>MAX_TEXTURE_SIDE.or.rows>MAX_TEXTURE_SIDE) then
            print '(a)', 'Prozedurale Textur: Größe außerhalb 2..2048.'
            return
        end if
        if(.not.read_recipe(seed,nodes,stops,r)) then
            print '(a)', 'Prozedurale Textur: ungültiges Rezept.'
            return
        end if
        key=recipe_key(r,int(width),int(rows))
        slot=0
        do i=1,MAX_TEXTURE_SETS
            if(cache(i)%id==0) then
                if(slot==0) slot=i
                cycle
            end if
            if(cache(i)%key/=key) cycle
            cache(i)%pending=.false.
            id=int(cache(i)%id,c_int)
            return
        end do
        bytes=int(width,int64)*int(rows,int64)*int(16+merge(4,0,r%outputs(5)>0),int64)
        if(slot==0.or.bytes+api_texture_bytes_wide()>MAX_TEXTURE_CPU_BYTES.or.last_id==huge(last_id) &
            .or.count_active()>=MAX_TEXTURE_SETS) then
            print '(a)', 'Prozedurale Textur: Satz- oder Speichergrenze erreicht.'
            return
        end if
        call cached_texture_maps(r,int(width),int(rows),cache(slot)%maps)
        if(.not.allocated(cache(slot)%maps%height)) return
        id=publish_set(slot,key,width,rows,r%emission)
    end function api_make_texture

    function publish_set(slot,key,width,rows,emission) result(id)
        integer, intent(in) :: slot
        character(len=*), intent(in) :: key
        integer(c_int), intent(in) :: width,rows
        real(c_float), intent(in) :: emission(3)
        integer(c_int) :: id
        integer :: k
        integer(int64) :: bytes
        logical :: previous_mode
        id=0
        bytes=maps_bytes(cache(slot)%maps)
        previous_mode=texture_files%for_models
        texture_files%for_models=.false.
        associate(m=>cache(slot)%maps)
            if(allocated(m%albedo_mips)) then
                cache(slot)%textures(1)=upload('#albedo',m%albedo,linear=.false.,mips=m%albedo_mips)
                cache(slot)%textures(2)=upload('#normal',m%normal,mips=m%normal_mips)
                cache(slot)%textures(3)=upload('#surface',m%surface,mips=m%surface_mips)
            else
                cache(slot)%textures(1)=upload('#albedo',m%albedo)
                cache(slot)%textures(2)=upload('#normal',m%normal)
                cache(slot)%textures(3)=upload('#surface',m%surface)
            end if
        end associate
        texture_files%for_models=previous_mode
        call texture_files%set_generated_mean(key//'#albedo',albedo_mean(cache(slot)%maps%albedo))
        if(texture_files%has_device()) then
            do k=1,3
                if(c_associated(cache(slot)%textures(k))) cycle
                call texture_files%erase_generated(key//'#albedo')
                call texture_files%erase_generated(key//'#normal')
                call texture_files%erase_generated(key//'#surface')
                cache(slot)=cached_set()
                return
            end do
        end if
        last_id=last_id+1
        cache(slot)%id=last_id
        cache(slot)%key=key
        cache(slot)%width=int(width)
        cache(slot)%rows=int(rows)
        cache(slot)%bytes=bytes
        cache(slot)%emission_color=emission
        id=int(last_id,c_int)
    contains
        ! Die einzige Stelle, an der Satzkarten entstehen: immer in der Satztabelle.
        function upload(suffix,pixels,linear,mips) result(texture)
            character(len=*), intent(in) :: suffix
            integer(c_int8_t), intent(in) :: pixels(:,:,:)
            logical, intent(in), optional :: linear
            integer(c_int8_t), intent(in), optional :: mips(:)
            type(c_ptr) :: texture
            texture=texture_files%from_pixels(key//suffix,pixels,linear=linear,mip_bytes=mips,of_set=.true.)
        end function upload
    end function publish_set

    function api_bake_texture(width,rows,seed,nodes,stops,path) result(ok)
        integer(c_int), intent(in) :: width,rows,seed,nodes,stops
        character(len=*), intent(in) :: path
        logical :: ok
        type(texture_recipe) :: r
        ok=.false.
        if(.not.read_recipe(seed,nodes,stops,r)) return
        ok=bake_recipe(r,int(width),int(rows),path)
    end function api_bake_texture

    function api_load_texture_set(path) result(id)
        character(len=*), intent(in) :: path
        integer(c_int) :: id
        type(texture_maps) :: m
        character(len=:), allocatable :: source,key
        real(c_float) :: emission(3)
        integer :: i,slot,width,rows
        integer(int64) :: bytes
        logical :: ok
        id=0
        call collect_decal_textures()
        slot=0
        do i=1,MAX_TEXTURE_SETS
            if(cache(i)%id==0) then
                slot=i
                exit
            end if
        end do
        if(slot==0.or.last_id==huge(last_id).or.count_active()>=MAX_TEXTURE_SETS) return
        call load_baked_texture(path,m,emission,source,ok)
        if(.not.ok) return
        ! Dateiinhalte statt Pfad: erneutes Backen am selben Ziel darf keinen alten RAM-Treffer liefern.
        ! Vollständige Quellkennung plus Kartenbytes im Dateilader geprüft; eigene Kennung je Laden.
        key='baked:'//source//':'//text_hash(path)
        width=size(m%albedo,2)
        rows=size(m%albedo,3)
        bytes=maps_bytes(m)
        if(allocated(m%albedo_mips)) key='procedural-v1:loaded-mips:'//key
        if(bytes+api_texture_bytes_wide()>MAX_TEXTURE_CPU_BYTES) return
        cache(slot)%maps=m
        ! Kennungen im GPU-Key verhindern Überlagerung bereits gehaltener Dateisätze.
        block
            character(len=32) :: label
            write(label,'(i0)') last_id+1
            key=key//':'//trim(label)
        end block
        id=publish_set(slot,key,int(width,c_int),int(rows,c_int),emission)
    end function api_load_texture_set


    pure integer(int64) function maps_bytes(m) result(n)
        type(texture_maps), intent(in) :: m
        n=0
        if(allocated(m%height)) n=4_int64*size(m%height,kind=int64)
        if(allocated(m%albedo)) n=n+size(m%albedo,kind=int64)
        if(allocated(m%normal)) n=n+size(m%normal,kind=int64)
        if(allocated(m%surface)) n=n+size(m%surface,kind=int64)
        if(allocated(m%emission)) n=n+size(m%emission,kind=int64)
        if(allocated(m%albedo_mips)) n=n+size(m%albedo_mips,kind=int64)
        if(allocated(m%normal_mips)) n=n+size(m%normal_mips,kind=int64)
        if(allocated(m%surface_mips)) n=n+size(m%surface_mips,kind=int64)
    end function
    ! Mittlere Farbe der Albedo eines Satzes (für das Laufzeitlicht ohne Gerät); weiß ohne Karte.
    pure function set_mean(slot) result(color)
        integer, intent(in) :: slot
        real(c_float) :: color(3)
        color=1
        if(allocated(cache(slot)%maps%albedo)) color=albedo_mean(cache(slot)%maps%albedo)
    end function set_mean

    pure function albedo_mean(pixels) result(color)
        integer(c_int8_t), intent(in) :: pixels(:,:,:)
        real(c_float) :: color(3)
        integer(int64) :: total(3)
        integer :: x,y
        total=0
        do y=1,size(pixels,3)
            do x=1,size(pixels,2)
                total=total+int(iand(int(pixels(:3,x,y)),255),int64)
            end do
        end do
        color=real(total,c_float)/(255.0_c_float*real(size(pixels,2)*size(pixels,3),c_float))
    end function albedo_mean

    pure function set_slot(id) result(slot)
        integer(c_int), intent(in) :: id
        integer :: slot,i
        slot=0
        if(id<=0) return
        do i=1,MAX_TEXTURE_SETS
            if(cache(i)%id/=id) cycle
            slot=i
            return
        end do
    end function set_slot

    subroutine restore_part(part)
        type(model_part), intent(inout) :: part
        ! Werte von unter dem Satz, Bindung aus Tausch und Grund (compose_part; auch das Kennzeichen der Verdeckung).
        call clear_part_procedural(part)
    end subroutine restore_part

    function api_model_set_textures(path,number,material,id) result(count)
        character(len=*), intent(in) :: path,material
        integer(c_int), intent(in) :: number,id
        integer(c_int) :: count
        integer :: slot,index,k
        type(model), pointer :: shape
        count=0
        slot=set_slot(id)
        if(id/=0.and.slot==0) return
        ! Zur Freigabe vorgemerkt (ein Decal hält den Satz noch): Der Sammler prüft nur Decals und gäbe gebundene Karten
        ! frei. Ein echter Cachetreffer (api_make_texture) hebt die Vormerkung auf.
        if(slot>0) then
            if(cache(slot)%pending) return
        end if
        index=model_number(path)
        if(index==0) return
        shape=>model_files%material_model(index)
        do k=1,size(shape%parts)
            if(.not.part_chosen(shape,k,int(number),material)) cycle
            count=count+1
            associate(part=>shape%parts(k))
                call restore_part(part)
                ! Der Satz ist die oberste Schicht (surface(3) = 2: R=AO, A=Emissionsmaske, eigene Normale); er ersetzt
                ! die Oberflächenkarte der Datei samt ihrer Verdeckung. Tausch und Grund darunter bleiben eingetragen.
                if(slot>0) call set_part_procedural(part,int(id),cache(slot)%textures(1:3),cache(slot)%emission_color, &
                                                    set_mean(slot))
            end associate
        end do
        call model_files%follow(index)
    end function api_model_set_textures

    subroutine api_remove_texture(id)
        integer(c_int), intent(in) :: id
        type(model), pointer :: shape
        integer :: slot,i,k
        slot=set_slot(id)
        if(slot==0) return
        do i=1,model_files%count()
            if(.not.model_files%is_loaded(i)) cycle
            shape=>model_files%material_model(i)
            if(.not.allocated(shape%parts)) cycle
            do k=1,size(shape%parts)
                if(shape%parts(k)%procedural_id==id) call restore_part(shape%parts(k))
            end do
            call model_files%follow(i)
        end do
        if (model_files%open_index > 0) then
            shape => model_files%loaded_model(model_files%open_index)
            if (allocated(shape%parts)) then
                do k = 1, size(shape%parts)
                    if (shape%parts(k)%procedural_id == id) call restore_part(shape%parts(k))
                end do
            end if
        end if
        cache(slot)%pending=.true.
        call collect_decal_textures()
    end subroutine api_remove_texture

    ! Normalen- und Oberflächenkarte eines Satzes für ein Decal mit Material (ohne Satz leer).
    subroutine texture_set_maps(id,maps)
        integer(c_int), intent(in) :: id
        type(c_ptr), intent(out) :: maps(2)
        integer :: slot
        maps=c_null_ptr
        slot=set_slot(id)
        if(slot==0) return
        maps=cache(slot)%textures(2:3)
    end subroutine texture_set_maps

    ! Das Decal-Bild bindet dieselbe lineare Albedo mit Mipmaps; kein zweiter Upload.
    function texture_decal_image(id) result(image)
        integer(c_int), intent(in) :: id
        integer :: image,slot,i
        call collect_decal_textures()
        image=0
        slot=set_slot(id)
        if(slot==0) then
            print '(a)', 'decal_texture: ungültige Satzkennung.'
            return
        end if
        ! Vorgemerkt: Ein neues Decal hielte den freigegebenen Satz über das Ende des bisherigen Halters hinaus.
        if(cache(slot)%pending) then
            print '(a)', 'decal_texture: Satz ist zur Freigabe vorgemerkt.'
            return
        end if
        image=cache(slot)%image
        if(image>0) return
        do i=1,decal_image_count
            if(named(decal_image_paths(i))) cycle
            image=i
            exit
        end do
        if(image==0) then
            if(decal_image_count==MAX_DECAL_IMAGES) then
                print '(a,i0,a)', 'decal_texture: höchstens ',MAX_DECAL_IMAGES,' verschiedene Bilder'
                return
            end if
            decal_image_count=decal_image_count+1
            image=decal_image_count
        end if
        decal_image_paths(image)=decal_text(of_set=.true.)
        decal_images(image)=cache(slot)%textures(1)
        cache(slot)%image=image
    end function texture_decal_image

    ! Bildplatz der Datei path für ein Decal (256 Plätze): ein Platz derselben Datei, sonst ein freier, geladen mit
    ! get(decal); 0, wenn alle belegt sind (dann ohne Laden). created: neu belegt. Setzt den Rückruf, über den F6 die
    ! Halter umhängt.
    function decal_image_place(path,created) result(place)
        character(len=*), intent(in) :: path
        logical, intent(out), optional :: created
        integer :: place,i
        if(present(created)) created=.false.
        place=0
        do i=1,decal_image_count
            if(names(decal_image_paths(i),path)) then
                place=i
                return
            end if
        end do
        do i=1,decal_image_count
            if(named(decal_image_paths(i))) cycle
            place=i
            exit
        end do
        if(place==0) then
            if(decal_image_count==MAX_DECAL_IMAGES) return
            place=decal_image_count+1
        end if
        decal_images(place)=texture_files%get(path,decal=.true.)
        decal_image_slots(place)=texture_files%last
        texture_files%decal_follow=>follow_decal_slot
        decal_image_count=max(decal_image_count,place)
        decal_image_paths(place)%text=path
        if(present(created)) created=.true.
    end function decal_image_place

    ! Gibt den Bildplatz place samt seiner Karte frei (der Aufrufer prüft, dass niemand ihn mehr nennt).
    subroutine forget_decal_place(place)
        integer, intent(in) :: place
        call texture_files%release_decal(decal_image_slots(place))
        decal_image_slots(place)=0
        decal_image_paths(place)=decal_text()
        decal_images(place)=c_null_ptr
        do while(decal_image_count>0)
            if(named(decal_image_paths(decal_image_count))) exit
            decal_image_count=decal_image_count-1
        end do
    end subroutine forget_decal_place

    ! Decals folgen F6 (Rückruf decal_follow des Texturvorrats): Jeder Bildplatz und jede
    ! Programmkarte eines lebenden Decals, die den Platz old nennt, nennt danach new mit dessen Textur. Liest den Vorrat
    ! nicht (er ruft gerade).
    subroutine follow_decal_slot(old,new,texture)
        integer, intent(in) :: old,new
        type(c_ptr), intent(in) :: texture
        integer :: i,m
        do i=1,decal_image_count
            if(decal_image_slots(i)/=old) cycle
            decal_image_slots(i)=new
            decal_images(i)=texture
        end do
        do i=1,scene_decals%highest
            if(.not.scene_decals%items(i)%used) cycle
            do m=1,2
                if(scene_decals%items(i)%map_slots(m)/=old) cycle
                scene_decals%items(i)%map_slots(m)=new
                scene_decals%items(i)%maps(m)=texture
            end do
        end do
    end subroutine follow_decal_slot

    ! Nur an Lebensdaueroperationen, nicht je Bild. Weltleeren ruft dies nach dem Decal-Abräumen auf.
    subroutine collect_decal_textures()
        integer :: slot,i,image
        logical :: held
        do slot=1,MAX_TEXTURE_SETS
            if(cache(slot)%id==0.or..not.cache(slot)%pending) cycle
            held=.false.
            do i=1,scene_decals%highest
                if(.not.scene_decals%items(i)%used) cycle
                if(scene_decals%items(i)%texture_id/=cache(slot)%id) cycle
                held=.true.
                exit
            end do
            if(held) cycle
            image=cache(slot)%image
            if(image>0) then
                decal_image_paths(image)=decal_text()
                decal_images(image)=c_null_ptr
            end if
            call texture_files%erase_generated(cache(slot)%key//'#albedo')
            call texture_files%erase_generated(cache(slot)%key//'#normal')
            call texture_files%erase_generated(cache(slot)%key//'#surface')
            cache(slot)=cached_set()
        end do
        do while(decal_image_count>0)
            if(named(decal_image_paths(decal_image_count))) exit
            decal_image_count=decal_image_count-1
        end do
    end subroutine collect_decal_textures

    function api_texture_count() result(count)
        integer(c_int) :: count
        count=int(count_active(),c_int)
    end function api_texture_count

    pure function count_active() result(n)
        integer :: n,i
        n=0
        do i=1,MAX_TEXTURE_SETS
            if(cache(i)%id>0) n=n+1
        end do
    end function count_active

    pure function api_texture_bytes_wide() result(bytes)
        integer(int64) :: bytes
        integer :: i
        bytes=0
        do i=1,MAX_TEXTURE_SETS
            bytes=bytes+cache(i)%bytes
        end do
    end function api_texture_bytes_wide

    function api_texture_bytes() result(bytes)
        integer(c_int) :: bytes
        bytes=int(api_texture_bytes_wide(),c_int)
    end function api_texture_bytes


    ! Der einfache Weg: ein einfacher Name unter build/ oder unter der Schreibwurzel W (Kleinbilder des Editors in
    ! einer Installation), kein Verzeichnisanlegen.
    function build_target(path) result(ok)
        character(len=*), intent(in) :: path
        logical :: ok
        character(len=:), allocatable :: name
        integer :: i,n
        ok=.false.
        if(len(path)>SAVE_PATH_LIMIT) return
        name=write_root_rest(path)
        if(len(name)<5.or.len(name)>174) return
        if(name(len(name)-3:)/='.png') return
        do i=1,len(name)-4
            n=iachar(name(i:i))
            if(n>=iachar('a').and.n<=iachar('z')) cycle
            if(n>=iachar('A').and.n<=iachar('Z')) cycle
            if(n>=iachar('0').and.n<=iachar('9')) cycle
            if(name(i:i)=='_'.or.name(i:i)=='-') cycle
            return
        end do
        ok=.true.
    end function build_target

    ! Zeichen eines Projektziels: Buchstaben, Ziffern, Leerzeichen sowie _ - . /; alles andere (auch |) ist abgewiesen.
    pure logical function target_character(c)
        character, intent(in) :: c
        integer :: n
        n=iachar(c)
        target_character=.true.
        if(n>=iachar('a').and.n<=iachar('z')) return
        if(n>=iachar('A').and.n<=iachar('Z')) return
        if(n>=iachar('0').and.n<=iachar('9')) return
        if(c=='_'.or.c=='-'.or.c=='.'.or.c=='/'.or.c==' ') return
        target_character=.false.
    end function target_character

    ! Schreibweise eines Ziels unterhalb seiner Wurzel: erlaubte Zeichen, keine leeren Pfadteile (auch kein / am
    ! Anfang), kein . und kein .. .
    pure function target_spelling(path) result(ok)
        character(len=*), intent(in) :: path
        logical :: ok
        integer :: i,n,start
        ok=.false.
        n=len(path)
        if(n==0) return
        do i=1,n
            if(.not.target_character(path(i:i))) return
        end do
        start=1
        do i=1,n+1
            if(i<=n) then
                if(path(i:i)/='/') cycle
            end if
            if(i==start) return
            if(i-start<=2) then
                if(path(start:i-1)=='.') return
                if(path(start:i-1)=='..') return
            end if
            start=i+1
        end do
        ok=.true.
    end function target_spelling

    ! Pfad im Dateisystem, wie ihn das Betriebssystem meint: absolut bleibt, relatives kommt vor das Arbeitsverzeichnis.
    function absolute_target(path) result(full)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: full
        character(len=4096) :: current
        integer :: status
        full=''
        if(len(path)==0) return
        if(path(1:1)=='/') then
            full=path
            return
        end if
        call getcwd(current,status)
        if(status/=0) return
        full=trim(current)//'/'//path
    end function absolute_target

    ! Wurzel, unter der ein absoluter Pfad liegt, und der Rest darunter. Arbeitsbereich vor Spiel-/Anwendungsordner
    ! (dieselbe Folge wie bei Assets); ohne geöffneten Arbeitsbereich und ohne Spiel gibt es keine solche Wurzel.
    function target_root(full,root,rest) result(found)
        character(len=*), intent(in) :: full
        character(len=:), allocatable, intent(out) :: root,rest
        logical :: found
        character(len=:), allocatable :: candidate,base
        integer :: k
        found=.false.
        root=''
        rest=''
        do k=1,2
            if(k==1) then
                candidate=workspace_directory()
            else
                candidate=game_directory()
            end if
            if(len(candidate)==0) cycle
            base=absolute_target(candidate)
            do while(len(base)>1)
                if(base(len(base):len(base))/='/') exit
                base=base(:len(base)-1)
            end do
            if(len(base)<1) cycle
            if(len(full)<=len(base)+1) cycle
            if(full(:len(base)+1)/=base//'/') cycle
            root=base
            rest=full(len(base)+2:)
            found=.true.
            return
        end do
    end function target_root

    ! Symbolische Verweise jeder Stufe unterhalb der Wurzel, auch das Ziel selbst: sie werden nicht befolgt.
    function target_linked(root,rest) result(linked)
        character(len=*), intent(in) :: root,rest
        logical :: linked
        character(len=:), allocatable :: prefix
        integer :: i,n,start
        linked=.false.
        prefix=root
        n=len(rest)
        start=1
        do i=1,n+1
            if(i<=n) then
                if(rest(i:i)/='/') cycle
                prefix=prefix//'/'//rest(start:i-1)
            else
                prefix=prefix//'/'//rest(start:n)
            end if
            if(is_symbolic_link(prefix)) then
                linked=.true.
                return
            end if
            start=i+1
        end do
    end function target_linked

    ! Ziel von save-texture: unter build/ als einfacher Name, sonst unter der Wurzel des Arbeitsbereichs bzw. des
    ! Spiel-/Anwendungsordners. Ein relativer Pfad, der nicht schon mit einer Wurzel beginnt, ist ein Projektpfad und
    ! wird wie bei set-model-maps aufgelöst (asset_path: Arbeitsbereich vor Spiel), so nennen beide dieselbe Datei mit
    ! demselben Text. Ordner müssen bestehen, symbolische Verweise unterhalb der Wurzel und | sind abgewiesen; angelegt
    ! wird nie ein Verzeichnis. Jeder Grund nennt ein Stichwort.
    function save_target(path,destination,reason) result(ok)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: destination,reason
        logical :: ok
        character(len=:), allocatable :: resolved,full,root,rest,parent
        type(sdl_path_info) :: information
        logical :: exists
        integer :: n,cut
        ok=.false.
        reason=''
        destination=''
        n=len(path)
        if(n>SAVE_PATH_LIMIT) then
            reason="Ziel zu lang (mehr als 1024 Zeichen)"
            return
        end if
        if(index(path,achar(0))>0) then
            reason="Ziel '"//path//"': NUL-Zeichen"
            return
        end if
        if(n<5) then
            reason="Ziel '"//path//"': die Endung muss .png sein"
            return
        end if
        if(path(n-3:)/='.png') then
            reason="Ziel '"//path//"': die Endung muss .png sein"
            return
        end if
        if(build_target(path)) then
            destination=path
            ok=.true.
            return
        end if
        if(index(path,'|')>0) then
            reason="Ziel '"//path//"': kein | im Pfad"
            return
        end if
        resolved=path
        if(path(1:1)/='/') resolved=asset_path(path)
        full=absolute_target(resolved)
        if(len(full)==0) then
            reason="Ziel '"//path//"': der Pfad lässt sich nicht auflösen"
            return
        end if
        if(.not.target_root(full,root,rest)) then
            reason="Ziel '"//path//"': unter build/ wie bisher oder unter dem Arbeitsbereich bzw. Spiel-/Anwendungsordner"
            return
        end if
        ! Die Wurzel hat der Nutzer gewählt; geprüft wird die Schreibweise darunter.
        if(.not.target_spelling(rest)) then
            reason="Ziel '"//path//"': Schreibweise unter der Wurzel (nur Buchstaben, Ziffern, Leerzeichen, _ - . und /,"// &
                " keine leeren Pfadteile, kein . oder ..)"
            return
        end if
        if(target_linked(root,rest)) then
            reason="Ziel '"//path//"': ein symbolischer Verweis im Pfad wird nicht befolgt"
            return
        end if
        cut=index(full,'/',back=.true.)
        parent='/'
        if(cut>1) parent=full(:cut-1)
        exists=path_information(parent,information)
        if(exists) exists=information%path_type==SDL_PATHTYPE_DIRECTORY
        if(.not.exists) then
            reason="Ziel '"//path//"': der Ordner "//parent//" fehlt"
            return
        end if
        exists=path_information(full,information)
        if(exists) exists=information%path_type==SDL_PATHTYPE_DIRECTORY
        if(exists) then
            reason="Ziel '"//path//"': dort liegt ein Ordner"
            return
        end if
        destination=full
        ok=.true.
    end function save_target

    function api_material_png_state(path,side,force) result(message)
        character(*), intent(in) :: path
        integer(c_int), intent(in) :: side
        logical(c_bool), intent(in) :: force
        type(c_ptr) :: message, texture
        character(:), allocatable :: root, resolved, result, full, scope, member, physical
        logical :: changed, retired, workspace
        integer :: old, new, freed
        message = shared_text('ungültiger Bildpfad oder ungültige Größe')
        if (side<16 .or. side>2048) return
        if (iand(side,side-1)/=0) return
        if (len(path)<5 .or. len(path)>1024) return
        if (path(len(path)-3:)/='.png' .or. scan(path,'|#:')/=0 .or. safe_member_name(path)/=path) return
        root = workspace_directory()
        workspace = root /= ''
        if (.not.workspace) root = game_directory()
        full = path
        if (root/='') full = root//'/'//path
        if (root=='') root = '.'
        resolved = asset_path(path)
        scope = root
        member = path
        if (resolved /= full) then
            ! Im Paket können die eigenen Assets unter der Schreibwurzel liegen.
            ! Festgehaltene Umwandlergenerationen nur innerhalb der wirksamen Wurzel lesen.
            scope = write_root_directory()
            if (workspace .or. scope=='' .or. resolved/=scope//'/'//path) then
                scope = canonical(root)
                physical = canonical(resolved)
                if (resolved/=asset_path(full) .or. scope=='' .or. index(physical,scope//'/')/=1) then
                    message = shared_text(path//': Bild liegt außerhalb der gewählten Projektwurzel')
                    return
                end if
                member = physical(len(scope)+2:)
            end if
        end if
        call begin_images()
        call observe_png(scope,member,resolved,int(side),logical(force),changed,result,project=root)
        if (changed) then
            call texture_files%source_changed(resolved,old,new,texture,retired,channel=.true.)
            call hud%boxes%replace_file_image(old,new,texture)
            if (retired) call model_files%release_unused_textures(texture_files,freed)
        end if
        call end_images()
        message = shared_text(result)
    end function

    function api_texture_save(id,channel,path) result(message)
        integer(c_int), intent(in) :: id
        character(len=*), intent(in) :: channel,path
        type(c_ptr) :: message
        integer :: slot,x,y,k,n,plane
        real(c_float) :: value
        logical :: ok
        integer(c_int8_t), allocatable :: pixels(:,:,:)
        character(len=:), allocatable :: reason,destination
        message=shared_text('')
        slot=set_slot(id)
        if(slot==0) then
            message=shared_text("save-texture: die Satzkennung gibt es nicht mehr")
            return
        end if
        if(.not.save_target(path,destination,reason)) then
            message=shared_text(reason)
            return
        end if
        ok=.false.
        if(channel=='emission'.or.channel=='glow') then
            if(.not.allocated(cache(slot)%maps%emission)) then
                message=shared_text("save-texture: der Satz hat keine Emissionskarte")
                return
            end if
        end if
        associate(m=>cache(slot)%maps)
            select case(channel)
            case('normal')
                ok=write_png(destination,m%normal)
            case('surface')
                ok=write_png(destination,m%surface)
            case('emission')
                ok=write_png(destination,m%emission)
            case('albedo','height','roughness','metal','ao','orm','glow','value')
                allocate(pixels(4,cache(slot)%width,cache(slot)%rows))
                pixels=-1_c_int8_t
                plane=1
                if(channel=='roughness') plane=2
                if(channel=='metal') plane=3
                do y=1,cache(slot)%rows
                    do x=1,cache(slot)%width
                        if(channel=='albedo') then
                            pixels(4,x,y)=m%albedo(4,x,y)
                            do k=1,3
                                value=real(iand(int(m%albedo(k,x,y)),255),c_float)/255
                                pixels(k,x,y)=srgb_byte(value)
                            end do
                        else if(channel=='height') then
                            n=nint(m%height(x,y)*65535)
                            pixels(1,x,y)=map_byte(real(n/256,c_float)/255)
                            pixels(2,x,y)=map_byte(real(modulo(n,256),c_float)/255)
                            pixels(3,x,y)=0
                        else if(channel=='orm') then
                            pixels(1:3,x,y)=m%surface(1:3,x,y)
                            pixels(4,x,y)=-1_c_int8_t
                        else if(channel=='glow') then
                            do k=1,3
                                value=real(iand(int(m%emission(k,x,y)),255),c_float)/255
                                pixels(k,x,y)=srgb_byte(value)
                            end do
                            pixels(4,x,y)=-1_c_int8_t
                        else if(channel=='value') then
                            pixels(1:3,x,y)=m%albedo(4,x,y)
                            pixels(4,x,y)=-1_c_int8_t
                        else
                            pixels(1:3,x,y)=m%surface(plane,x,y)
                        end if
                    end do
                end do
                ok=write_png(destination,pixels)
            case default
                message=shared_text("save-texture: unbekannter Kanal '"//trim(channel)//"'")
                return
            end select
        end associate
        if(.not.ok) message=shared_text("save-texture: Bild nicht schreibbar ("//destination//")")
    end function api_texture_save
end module api_textures
