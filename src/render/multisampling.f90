! Mehrfachabtastung (MSAA) des Szenendurchgangs: zulässige Abtastzahlen, Prüfung des Geräts und die wirksame Zahl.
!
! Angeboten werden 2 und 4 Abtastungen; 1 (und 0) heißt aus. Die Zahl gehört zum Fenster wie die Auflösung der Szene:
! Weltleeren und F5 lassen sie stehen. Gesetzt wird sie über Skript (set_multisampling) oder project.game
! (multisampling = 4); der Renderer bekommt sie je Bild aus dem Hauptprogramm (scene_renderer%set_multisampling).
!
! Was das Gerät dafür können muss: das Szenenformat (RGBA16F), die beiden Ganzzahlziele (Oberfläche als Bits der vier
! Halbzahlen in RGBA16_UINT, Tiefe als Bits von gl_FragCoord.z in R32_UINT) und das Tiefenformat mit der Abtastzahl,
! dazu die Ganzzahlziele mit einer Abtastung als Farbziel, das ein Shader als Speicherbild liest (SDL3 GPU verbietet
! Sampler auf Ganzzahlformaten). Fehlt etwas, lehnt die Engine mit einer Zeile ab und zeichnet wie ohne.
module multisampling
    use, intrinsic :: iso_c_binding, only: c_associated, c_int, c_ptr
    use :: sdl3_gpu, only: SDL_GPU_SAMPLECOUNT_1, SDL_GPU_SAMPLECOUNT_2, SDL_GPU_SAMPLECOUNT_4, SDL_GPU_SAMPLECOUNT_8, &
                           SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT, SDL_GPU_TEXTUREFORMAT_R16G16B16A16_UINT, &
                           SDL_GPU_TEXTURETYPE_2D, SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, &
                           SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ, sdl_gpu_texture_supports_format, &
                           sdl_gpu_texture_supports_sample_count
    implicit none
    private

    public :: multisampling_allowed, sample_count_code, multisampling_refusal, stage_pass_refusal

    ! Vorgabe ohne Angabe in der Projektdatei (1: aus); dieselbe Zahl meldet project_default nach Skripten.
    integer, parameter, public :: MULTISAMPLING_DEFAULT = 1

    ! Die wirksame Zahl der Abtastungen (1: aus), nach der Prüfung des Geräts; gehört zum Fenster, nicht zur Welt.
    integer, save, public :: multisampling_samples = MULTISAMPLING_DEFAULT

    ! Formate der beiden Ganzzahlziele im Durchgang mit mehreren Abtastungen. Das Binding nennt
    ! SDL_GPU_TEXTUREFORMAT_R32_UINT mit 30 (das ist R32_FLOAT); im Header ist es die 40.
    integer(c_int), parameter, public :: SURFACE_BITS_FORMAT = SDL_GPU_TEXTUREFORMAT_R16G16B16A16_UINT
    integer(c_int), parameter, public :: DEPTH_BITS_FORMAT = 40

contains

    ! Ob eine Angabe zulässig ist: 0 und 1 (aus), 2 und 4. Acht und mehr bietet die Engine nicht an.
    pure logical function multisampling_allowed(samples) result(allowed)
        integer, intent(in) :: samples

        allowed = any(samples == [0, 1, 2, 4])
    end function multisampling_allowed

    ! Was begin_msaa_pass auf den Zielen einer Bühne nicht kann (leer: alles gut). Die Bühne
    ! löscht immer, löst am Ende auf und hat keine Schablone; keep, stencil und load_color gibt es dort nicht.
    pure function stage_pass_refusal(keep, stencil, load_color) result(reason)
        logical, intent(in) :: keep, stencil, load_color
        character(len=:), allocatable :: reason

        reason = ""
        if (keep) reason = reason // " keep"
        if (stencil) reason = reason // " stencil"
        if (load_color) reason = reason // " load_color"
    end function stage_pass_refusal

    ! Die Aufzählung von SDL zu einer Abtastzahl 1, 2, 4 oder 8 (alles andere: eine Abtastung).
    pure function sample_count_code(samples) result(code)
        integer, intent(in) :: samples
        integer(c_int) :: code

        select case (samples)
        case (2)
            code = SDL_GPU_SAMPLECOUNT_2
        case (4)
            code = SDL_GPU_SAMPLECOUNT_4
        case (8)
            code = SDL_GPU_SAMPLECOUNT_8
        case default
            code = SDL_GPU_SAMPLECOUNT_1
        end select
    end function sample_count_code

    ! Warum das Gerät samples Abtastungen nicht kann (leer: es kann sie). depth_format ist das Tiefenformat des
    ! Renderers (supported_depth_format). Ohne Gerät (ohne Grafik) gibt es keinen Durchgang, also auch keine Abtastungen.
    function multisampling_refusal(device, depth_format, samples) result(reason)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: depth_format
        integer, intent(in) :: samples
        character(len=:), allocatable :: reason

        integer(c_int) :: code

        reason = ""
        if (samples <= 1) return
        if (.not. c_associated(device)) then
            reason = "ohne Grafik"
            return
        end if
        code = sample_count_code(samples)
        if (.not. sdl_gpu_texture_supports_sample_count(device, SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT, code)) &
            reason = reason // " RGBA16F"
        if (.not. sdl_gpu_texture_supports_sample_count(device, SURFACE_BITS_FORMAT, code)) reason = reason // " RGBA16_UINT"
        if (.not. sdl_gpu_texture_supports_sample_count(device, DEPTH_BITS_FORMAT, code)) reason = reason // " R32_UINT"
        if (.not. sdl_gpu_texture_supports_sample_count(device, depth_format, code)) reason = reason // " Tiefe"
        if (.not. sdl_gpu_texture_supports_format(device, SURFACE_BITS_FORMAT, SDL_GPU_TEXTURETYPE_2D, &
                                                  ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, &
                                                      SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ))) &
            reason = reason // " RGBA16_UINT lesbar"
        if (.not. sdl_gpu_texture_supports_format(device, DEPTH_BITS_FORMAT, SDL_GPU_TEXTURETYPE_2D, &
                                                  ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, &
                                                      SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ))) &
            reason = reason // " R32_UINT lesbar"
        if (len(reason) > 0) reason = "das Gerät kann es nicht für" // reason
    end function multisampling_refusal

end module multisampling
