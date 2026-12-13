! Der Hauptthread entdeckt Blender-Quellen schrittweise. Ein ruhiges Verzeichnis
! kostet nur eine Zeitabfrage, seine Einträge werden erst bei Änderung gelesen.
module blend_watch
    use, intrinsic :: iso_fortran_env, only: int64
    use :: files, only: file_time
    use :: project, only: is_symbolic_link
    use :: sdl3_filesystem, only: enumerate_directory, path_information, sdl_path_info, &
        SDL_PATHTYPE_DIRECTORY, SDL_ENTRY_NAME_MAX
    use :: string_map_module, only: string_map
    implicit none
    private
    public :: scan_blend_paths, blender_changed

    type :: watched_path
        character(:), allocatable :: name
        integer(int64) :: stamp=-1
    end type
    type(watched_path), allocatable :: directories(:), files_seen(:)
    type(string_map) :: known
    character(SDL_ENTRY_NAME_MAX), allocatable :: names(:)
    integer :: cursor=1, member=1, count=0
contains
    subroutine remember(path,list)
        character(*), intent(in) :: path
        type(watched_path), allocatable, intent(inout) :: list(:)
        integer :: slot
        if(known%find(path,slot)) return
        list=[list,watched_path(path,-1_int64)]
        call known%set(path,size(list))
    end subroutine

    subroutine scan_blend_paths()
        type(sdl_path_info) :: info
        character(:), allocatable :: path,error
        character(4096) :: line
        integer :: unit,status,last
        integer(int64) :: stamp
        if(.not.allocated(directories)) then
            allocate(directories(0),files_seen(0))
            call remember('assets',directories)
            call remember('games',directories)
            open(newunit=unit,file='assets/blend_manifest.txt',status='old',action='read',iostat=status)
            if(status==0) then
                do
                    read(unit,'(a)',iostat=status) line
                    if(status/=0) exit
                    if(len_trim(line)>66) call remember(trim(line(67:)),files_seen)
                end do
                close(unit)
            end if
        end if
        if(.not.allocated(names)) then
            stamp=file_time(directories(cursor)%name)
            if(stamp/=directories(cursor)%stamp) then
                directories(cursor)%stamp=stamp
                if(stamp>=0.and..not.is_symbolic_link(directories(cursor)%name)) &
                    call enumerate_directory(directories(cursor)%name,names,count,error)
            end if
            member=1
        end if
        if(allocated(names)) then
            last=min(count,member+31)
            do while(member<=last)
                path=directories(cursor)%name//'/'//trim(names(member))
                member=member+1
                if(is_symbolic_link(path)) cycle
                if(.not.path_information(path,info)) cycle
                if(info%path_type==SDL_PATHTYPE_DIRECTORY) then
                    call remember(path,directories)
                else if(len(path)>=6) then
                    if(path(len(path)-5:)=='.blend') call remember(path,files_seen)
                end if
            end do
            if(member<=count) return
            deallocate(names)
        end if
        cursor=mod(cursor,size(directories))+1
    end subroutine

    logical function blender_changed(stamp_path) result(changed)
        character(*), intent(in) :: stamp_path
        integer(int64) :: stamp
        integer :: i
        changed=.false.
        if(.not.allocated(files_seen)) return
        stamp=file_time(stamp_path)
        if(stamp<0) return
        do i=1,size(files_seen)
            changed=file_time(files_seen(i)%name)>stamp
            if(changed) return
        end do
    end function
end module
