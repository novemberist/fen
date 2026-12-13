! Prüfsummen des Umwandlers: ausschließlich unsigned Rechnen in ausreichend breiten Integern.
module convert_hashes
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int64_t
    use :: parallel, only: chunk_count
    use :: convert_control, only: interrupted
    use :: byte_crc32, only: crc32
    implicit none
    private
    public :: crc32, adler32, adler32_parallel, sha256, sha256_state
    integer(c_int64_t), parameter :: MASK32 = int(z'ffffffff', c_int64_t)
    integer(c_int64_t), parameter :: K(64) = [ &
        int(z'428a2f98',c_int64_t), int(z'71374491',c_int64_t), int(z'b5c0fbcf',c_int64_t), int(z'e9b5dba5',c_int64_t), &
        int(z'3956c25b',c_int64_t), int(z'59f111f1',c_int64_t), int(z'923f82a4',c_int64_t), int(z'ab1c5ed5',c_int64_t), &
        int(z'd807aa98',c_int64_t), int(z'12835b01',c_int64_t), int(z'243185be',c_int64_t), int(z'550c7dc3',c_int64_t), &
        int(z'72be5d74',c_int64_t), int(z'80deb1fe',c_int64_t), int(z'9bdc06a7',c_int64_t), int(z'c19bf174',c_int64_t), &
        int(z'e49b69c1',c_int64_t), int(z'efbe4786',c_int64_t), int(z'0fc19dc6',c_int64_t), int(z'240ca1cc',c_int64_t), &
        int(z'2de92c6f',c_int64_t), int(z'4a7484aa',c_int64_t), int(z'5cb0a9dc',c_int64_t), int(z'76f988da',c_int64_t), &
        int(z'983e5152',c_int64_t), int(z'a831c66d',c_int64_t), int(z'b00327c8',c_int64_t), int(z'bf597fc7',c_int64_t), &
        int(z'c6e00bf3',c_int64_t), int(z'd5a79147',c_int64_t), int(z'06ca6351',c_int64_t), int(z'14292967',c_int64_t), &
        int(z'27b70a85',c_int64_t), int(z'2e1b2138',c_int64_t), int(z'4d2c6dfc',c_int64_t), int(z'53380d13',c_int64_t), &
        int(z'650a7354',c_int64_t), int(z'766a0abb',c_int64_t), int(z'81c2c92e',c_int64_t), int(z'92722c85',c_int64_t), &
        int(z'a2bfe8a1',c_int64_t), int(z'a81a664b',c_int64_t), int(z'c24b8b70',c_int64_t), int(z'c76c51a3',c_int64_t), &
        int(z'd192e819',c_int64_t), int(z'd6990624',c_int64_t), int(z'f40e3585',c_int64_t), int(z'106aa070',c_int64_t), &
        int(z'19a4c116',c_int64_t), int(z'1e376c08',c_int64_t), int(z'2748774c',c_int64_t), int(z'34b0bcb5',c_int64_t), &
        int(z'391c0cb3',c_int64_t), int(z'4ed8aa4a',c_int64_t), int(z'5b9cca4f',c_int64_t), int(z'682e6ff3',c_int64_t), &
        int(z'748f82ee',c_int64_t), int(z'78a5636f',c_int64_t), int(z'84c87814',c_int64_t), int(z'8cc70208',c_int64_t), &
        int(z'90befffa',c_int64_t), int(z'a4506ceb',c_int64_t), int(z'bef9a3f7',c_int64_t), int(z'c67178f2',c_int64_t)]
    type :: sha256_state
        integer(c_int64_t) :: h(8) = [int(z'6a09e667',c_int64_t), int(z'bb67ae85',c_int64_t), &
            int(z'3c6ef372',c_int64_t), int(z'a54ff53a',c_int64_t), int(z'510e527f',c_int64_t), &
            int(z'9b05688c',c_int64_t), int(z'1f83d9ab',c_int64_t), int(z'5be0cd19',c_int64_t)]
        integer(c_int8_t) :: block(64) = 0
        integer :: used = 0
        integer(c_int64_t) :: total = 0
    contains
        procedure :: update => sha_update
        procedure :: finish => sha_finish
    end type
contains
    pure function adler32(bytes) result(checksum)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer(c_int64_t) :: checksum, a, b
        integer :: i
        a = 1; b = 0
        do i = 1, size(bytes)
            a = modulo(a + iand(int(bytes(i),c_int64_t),255_c_int64_t),65521_c_int64_t)
            b = modulo(b+a,65521_c_int64_t)
        end do
        checksum = shiftl(b,16)+a
    end function
    function adler32_parallel(bytes) result(checksum)
        integer(c_int8_t), contiguous, intent(in) :: bytes(:)
        integer(c_int64_t) :: checksum,a,b,part
        integer(c_int64_t), allocatable :: results(:,:)
        integer :: pieces,workers,chunk,first,last
        integer, parameter :: MIN_HASH_BYTES=262144 ! Vorläufige OpenMP-Schwelle, noch zu messen.
        pieces=max(1,(size(bytes)+MIN_HASH_BYTES-1)/MIN_HASH_BYTES)
        workers=chunk_count(size(bytes),MIN_HASH_BYTES)
        if(pieces==1) then
            checksum=adler32(bytes)
            return
        end if
        ! Ein Ergebnis je Cachezeile; keine geteilten Zähler und keine Reihenfolge der Threads im Ergebnis.
        allocate(results(16,pieces))
        !$omp parallel do schedule(static) private(first,last) num_threads(workers) if(workers>1)
        do chunk=1,pieces
            if(interrupted/=0) cycle
            first=(chunk-1)*MIN_HASH_BYTES+1
            last=min(size(bytes),chunk*MIN_HASH_BYTES)
            results(1,chunk)=adler32(bytes(first:last))
            results(2,chunk)=last-first+1
        end do
        !$omp end parallel do
        checksum=0
        if(interrupted/=0) return
        a=1; b=0
        do chunk=1,pieces
            part=results(1,chunk)
            b=modulo(b+shiftr(part,16)+results(2,chunk)*(a-1),65521_c_int64_t)
            a=modulo(a+iand(part,65535_c_int64_t)-1,65521_c_int64_t)
        end do
        checksum=shiftl(b,16)+a
    end function
    ! Drehung in den unteren 32 Bit; die Bits darüber bleiben stehen und fallen beim nächsten iand(…,MASK32) weg.
    elemental function rotate(x,n) result(y)
        integer(c_int64_t), intent(in) :: x
        integer, intent(in) :: n
        integer(c_int64_t) :: y
        y = ior(shiftr(x,n),shiftl(x,32-n))
    end function
    ! Ein 64-Byte-Block direkt aus dem Feld, ohne Zwischenkopie. Alle Werte bleiben unter 2^35 in 64 Bit;
    ! maskiert wird nur, wo ein Wert in die nächste Runde geht. ch und maj in gleichwertiger Form mit weniger Schritten.
    pure subroutine compress(h,block)
        integer(c_int64_t), intent(inout) :: h(8)
        integer(c_int8_t), intent(in) :: block(64)
        integer(c_int64_t) :: w(64), a,b,c,d,e,f,g,hh,t1,t2,s0,s1
        integer :: i
        do i = 1,16
            w(i)=ior(ior(shiftl(iand(int(block(4*i-3),c_int64_t),255_c_int64_t),24), &
                shiftl(iand(int(block(4*i-2),c_int64_t),255_c_int64_t),16)), &
                ior(shiftl(iand(int(block(4*i-1),c_int64_t),255_c_int64_t),8), &
                iand(int(block(4*i),c_int64_t),255_c_int64_t)))
        end do
        do i=17,64
            s0=ieor(ieor(rotate(w(i-15),7),rotate(w(i-15),18)),shiftr(w(i-15),3))
            s1=ieor(ieor(rotate(w(i-2),17),rotate(w(i-2),19)),shiftr(w(i-2),10))
            w(i)=iand(w(i-16)+iand(s0,MASK32)+w(i-7)+iand(s1,MASK32),MASK32)
        end do
        a=h(1); b=h(2); c=h(3); d=h(4)
        e=h(5); f=h(6); g=h(7); hh=h(8)
        do i=1,64
            s1=iand(ieor(ieor(rotate(e,6),rotate(e,11)),rotate(e,25)),MASK32)
            t1=hh+s1+ieor(g,iand(e,ieor(f,g)))+K(i)+w(i)
            s0=iand(ieor(ieor(rotate(a,2),rotate(a,13)),rotate(a,22)),MASK32)
            t2=s0+ior(iand(a,b),iand(c,ior(a,b)))
            hh=g; g=f; f=e; e=iand(d+t1,MASK32); d=c; c=b; b=a; a=iand(t1+t2,MASK32)
        end do
        h=iand(h+[a,b,c,d,e,f,g,hh],MASK32)
    end subroutine
    subroutine sha_update(self,bytes)
        class(sha256_state), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer :: pos,take,last
        pos=1
        last=size(bytes)
        self%total=self%total+size(bytes,kind=c_int64_t)
        if(self%used>0) then
            take=min(64-self%used,last)
            self%block(self%used+1:self%used+take)=bytes(1:take)
            self%used=self%used+take; pos=take+1
            if(self%used<64) return
            call compress(self%h,self%block)
            self%used=0
        end if
        do while(pos+63<=last)
            call compress(self%h,bytes(pos:pos+63))
            pos=pos+64
        end do
        if(pos<=last) then
            self%block(1:last-pos+1)=bytes(pos:last)
            self%used=last-pos+1
        end if
    end subroutine
    function sha_finish(self) result(hex)
        class(sha256_state), intent(in) :: self
        character(len=64) :: hex
        type(sha256_state) :: tail
        integer :: i
        integer(c_int64_t) :: bit_count
        tail=self
        bit_count=shiftl(tail%total,3)
        tail%used=tail%used+1
        tail%block(tail%used)=int(-128,c_int8_t)
        if(tail%used>56) then
            tail%block(tail%used+1:)=0
            call compress(tail%h,tail%block)
            tail%used=0
        end if
        tail%block(tail%used+1:56)=0
        do i=1,8
            tail%block(56+i)=int(ibits(bit_count,8*(8-i),8)- &
                merge(256_c_int64_t,0_c_int64_t,btest(bit_count,8*(8-i)+7)),c_int8_t)
        end do
        call compress(tail%h,tail%block)
        do i=1,8
            write(hex(8*i-7:8*i),'(z8.8)') tail%h(i)
        end do
        do i=1,64
            if(hex(i:i)>='A'.and.hex(i:i)<='F') hex(i:i)=achar(iachar(hex(i:i))+32)
        end do
    end function
    function sha256(bytes) result(hex)
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=64) :: hex
        type(sha256_state) :: state
        call state%update(bytes)
        hex=state%finish()
    end function
end module convert_hashes
