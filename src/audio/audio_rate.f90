! Gemeinsame Abtastrate von Mischer und Filter, ohne zyklische Modulabhängigkeit.
module audio_rate
    implicit none
    private
    integer, parameter, public :: MIX_RATE = 48000
end module audio_rate
