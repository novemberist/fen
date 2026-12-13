! Nachschlagetexturen von SMAA 1x (Jimenez u. a. 2012, Referenz https://github.com/iryoku/smaa): AreaTex (RG8,
! 160 x 560, Flächen unter den Kantenformen) und SearchTex (R8, 64 x 16, Längen der Kantensuche). Beide liegen als
! rohe Bytes unter assets/smaa/, unverändert aus Textures/AreaTex.h und Textures/SearchTex.h der Referenz
! übernommen (Lizenz: assets/smaa/LICENSE). Geladen werden sie erst, wenn ein Bild SMAA nimmt; Größe und CRC-32
! müssen stimmen, sonst bleibt es mit einer Zeile bei FXAA.
! Die Durchgänge selbst stehen in post.f90, die Shader in shaders/smaa_*.frag.
module smaa
    use, intrinsic :: iso_c_binding, only: c_associated, c_int8_t, c_int64_t, c_null_ptr, c_ptr
    use :: textures, only: upload_lookup_texture
    use :: byte_crc32, only: crc32
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    public :: smaa_lookup

    integer, parameter, public :: AREA_WIDTH = 160, AREA_HEIGHT = 560, SEARCH_WIDTH = 64, SEARCH_HEIGHT = 16
    character(len=*), parameter :: AREA_PATH = "assets/smaa/area_tex.rg8", SEARCH_PATH = "assets/smaa/search_tex.r8"
    ! CRC-32 der beiden Dateien (SHA-256: assets/smaa/SHA256SUMS).
    integer(c_int64_t), parameter :: AREA_CRC = int(z'ED2BC181', c_int64_t), SEARCH_CRC = int(z'77423453', c_int64_t)

    type :: smaa_lookup
        type(c_ptr) :: area = c_null_ptr, search = c_null_ptr
        ! Einmal gescheitert (Datei fehlt, falsche Prüfsumme, Anlage): kein zweiter Versuch bis release.
        logical :: failed = .false.
    contains
        procedure :: ready
        procedure :: load
        procedure :: release
    end type smaa_lookup

contains

    logical function ready(self)
        class(smaa_lookup), intent(in) :: self

        ready = c_associated(self%area) .and. c_associated(self%search)
    end function ready

    ! Lädt beide Texturen auf die Karte (einmal; danach liefert es sofort). Falsch: Grund ist gemeldet.
    function load(self, device) result(ok)
        class(smaa_lookup), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical :: ok

        integer(c_int8_t), allocatable :: area_bytes(:), search_bytes(:)
        character(len=:), allocatable :: problem

        ok = self%ready()
        if (ok .or. self%failed) return
        problem = ""
        call read_bytes(AREA_PATH, 2 * AREA_WIDTH * AREA_HEIGHT, AREA_CRC, area_bytes, problem)
        if (len(problem) == 0) call read_bytes(SEARCH_PATH, SEARCH_WIDTH * SEARCH_HEIGHT, SEARCH_CRC, search_bytes, problem)
        if (len(problem) == 0) then
            self%area = upload_lookup_texture(device, SDL_GPU_TEXTUREFORMAT_R8G8_UNORM, AREA_WIDTH, AREA_HEIGHT, area_bytes)
            self%search = upload_lookup_texture(device, SDL_GPU_TEXTUREFORMAT_R8_UNORM, SEARCH_WIDTH, SEARCH_HEIGHT, search_bytes)
            if (.not. self%ready()) problem = "Anlage auf der Karte: " // sdl_get_error()
        end if
        ok = len(problem) == 0
        if (.not. ok) then
            print '(2a)', "SMAA nicht verfügbar, Kanten bleiben bei FXAA: ", problem
            call self%release(device)
            self%failed = .true.
        end if
    end function load

    subroutine release(self, device)
        class(smaa_lookup), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        if (c_associated(self%area)) call sdl_release_gpu_texture(device, self%area)
        if (c_associated(self%search)) call sdl_release_gpu_texture(device, self%search)
        self%area = c_null_ptr
        self%search = c_null_ptr
        self%failed = .false.
    end subroutine release

    ! Liest eine Datei genau der Länge size_bytes mit der Prüfsumme checksum; sonst steht in problem der Grund.
    subroutine read_bytes(path, size_bytes, checksum, bytes, problem)
        character(len=*), intent(in) :: path
        integer, intent(in) :: size_bytes
        integer(c_int64_t), intent(in) :: checksum
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        character(len=:), allocatable, intent(inout) :: problem

        integer :: unit, status, file_size

        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) then
            problem = path // " fehlt"
            return
        end if
        inquire (unit=unit, size=file_size)
        if (file_size /= size_bytes) then
            close (unit)
            problem = path // " hat die falsche Größe"
            return
        end if
        allocate (bytes(size_bytes))
        read (unit, iostat=status) bytes
        close (unit)
        if (status /= 0) then
            problem = path // " ist nicht lesbar"
        else if (crc32(bytes) /= checksum) then
            problem = path // " hat die falsche Prüfsumme"
        end if
    end subroutine read_bytes

end module smaa
