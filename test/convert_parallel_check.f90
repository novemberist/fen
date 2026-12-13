! Area: convert
! Feste Datenformel und unabhängig mit Python/zlib berechneter Adler; gespeicherter RFC-1951-Block.
program convert_parallel_check
    use, intrinsic :: iso_c_binding, only: c_int8_t,c_int64_t
    use :: parallel, only: set_thread_count
    use :: convert_hashes, only: adler32_parallel
    use :: convert_inflate, only: inflate
    implicit none
    integer(c_int8_t), allocatable :: bytes(:),packed(:),one_thread(:),four_threads(:)
    integer(c_int64_t) :: one_hash,four_hash
    integer :: i,n,status
    allocate(bytes(1048576),packed(65540),one_thread(65535),four_threads(65535))
    do i=1,size(bytes)
        n=modulo((i-1)*17+3,256)
        bytes(i)=int(n-merge(256,0,n>127),c_int8_t)
    end do
    call set_thread_count(1)
    one_hash=adler32_parallel(bytes)
    call set_thread_count(4)
    four_hash=adler32_parallel(bytes)
    if(one_hash/=four_hash.or.one_hash/=562657161_c_int64_t) stop 1
    packed(1:5)=[1_c_int8_t,-1_c_int8_t,-1_c_int8_t,0_c_int8_t,0_c_int8_t]
    packed(6:)=bytes(:65535)
    call set_thread_count(1)
    call inflate(packed,one_thread,.false.,status)
    if(status/=0) stop 2
    call set_thread_count(4)
    call inflate(packed,four_threads,.false.,status)
    if(status/=0) stop 3
    if(any(one_thread/=bytes(:65535)).or.any(four_threads/=bytes(:65535))) stop 4
    call set_thread_count(1)
    print '(a)', 'convert_parallel_check: alle Prüfungen bestanden'
end program convert_parallel_check
