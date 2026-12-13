! Begrenzter RFC-1951-Leser. Keine Allocation im Kern: Der Aufrufer reserviert die exakte Ausgabe.
module convert_inflate
    use, intrinsic :: iso_c_binding, only: c_int8_t, c_int64_t
    use :: convert_control, only: interrupted
    use :: convert_hashes, only: adler32_parallel
    use :: parallel, only: chunk_count,chunk_range
    implicit none
    private
    public :: inflate
    integer, parameter :: MAX_BITS = 15
    integer, parameter :: LENGTH_BASE(29) = [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,67,83,99,115,131,163,195,227,258]
    integer, parameter :: LENGTH_EXTRA(29) = [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0]
    integer, parameter :: DIST_BASE(30) = [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,257,385,513,769, &
        1025,1537,2049,3073,4097,6145,8193,12289,16385,24577]
    integer, parameter :: DIST_EXTRA(30) = [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,12,12,13,13]
    integer, parameter :: CODE_ORDER(19) = [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]
    type :: huffman
        integer :: count(0:MAX_BITS) = 0
        integer :: symbol(0:287) = 0
        integer :: nonzero = 0
    end type
contains
    function bits(src,pos,n,ok) result(value)
        integer(c_int8_t), intent(in) :: src(:)
        integer(c_int64_t), intent(inout) :: pos
        integer, intent(in) :: n
        logical, intent(inout) :: ok
        integer :: value,j,byte
        value=0
        if (.not.ok) return
        if(pos<0.or.pos>size(src,kind=c_int64_t)*8-n) then
            ok=.false.
            return
        end if
        do j=0,n-1
            byte=iand(int(src(int(pos/8)+1)),255)
            if(btest(byte,int(modulo(pos,8_c_int64_t)))) value=ibset(value,j)
            pos=pos+1
        end do
    end function
    subroutine construct(tree,lens,complete,ok)
        type(huffman), intent(out) :: tree
        integer, intent(in) :: lens(0:)
        logical, intent(in) :: complete
        logical, intent(out) :: ok
        integer :: i,left,offsets(0:MAX_BITS),n
        tree%count=0; tree%symbol=0; tree%nonzero=0
        ok=.false.
        do i=0,size(lens)-1
            n=lens(i)
            if(n<0.or.n>MAX_BITS) return
            tree%count(n)=tree%count(n)+1
        end do
        tree%nonzero=size(lens)-tree%count(0)
        left=1
        do i=1,MAX_BITS
            left=left*2-tree%count(i)
            if(left<0) return
        end do
        ! Inkomplette Bäume sind nur leer (Distanz ohne Matches) oder ein einzelner Einbitcode zulässig.
        if(left/=0) then
            if(complete) return
            if(tree%nonzero/=0) then
                if(tree%nonzero/=1.or.tree%count(1)/=1) return
            end if
        end if
        offsets=0
        do i=2,MAX_BITS
            offsets(i)=offsets(i-1)+tree%count(i-1)
        end do
        do i=0,size(lens)-1
            n=lens(i)
            if(n==0) cycle
            tree%symbol(offsets(n))=i
            offsets(n)=offsets(n)+1
        end do
        ok=.true.
    end subroutine
    function decode(src,pos,tree,ok) result(symbol)
        integer(c_int8_t), intent(in) :: src(:)
        integer(c_int64_t), intent(inout) :: pos
        type(huffman), intent(in) :: tree
        logical, intent(inout) :: ok
        integer :: symbol,code,first,index,n,bit
        symbol=-1
        if(.not.ok) return
        if(tree%nonzero==0) then
            ok=.false.
            return
        end if
        code=0; first=0; index=0
        do n=1,MAX_BITS
            bit=bits(src,pos,1,ok)
            if(.not.ok) return
            code=code+bit
            if(code>=first.and.code<first+tree%count(n)) then
                symbol=tree%symbol(index+code-first)
                return
            end if
            index=index+tree%count(n)
            first=shiftl(first+tree%count(n),1)
            code=shiftl(code,1)
        end do
        ok=.false.
    end function
    subroutine trees(src,pos,kind,lit,dist,ok)
        integer(c_int8_t), intent(in) :: src(:)
        integer(c_int64_t), intent(inout) :: pos
        integer, intent(in) :: kind
        type(huffman), intent(out) :: lit,dist
        logical, intent(inout) :: ok
        integer :: lens(0:319),clens(0:18),nlen,ndist,ncode,i,sym,repeat,previous,j
        type(huffman) :: codes
        if(kind==1) then
            lens(0:143)=8; lens(144:255)=9; lens(256:279)=7; lens(280:287)=8
            call construct(lit,lens(:287),.true.,ok)
            lens(:31)=5
            call construct(dist,lens(:31),.true.,ok)
            return
        end if
        nlen=bits(src,pos,5,ok)+257
        ndist=bits(src,pos,5,ok)+1
        ncode=bits(src,pos,4,ok)+4
        if(.not.ok) return
        if(nlen>286) then
            ok=.false.
            return
        end if
        clens=0
        do i=1,ncode
            clens(CODE_ORDER(i))=bits(src,pos,3,ok)
        end do
        if(.not.ok) return
        call construct(codes,clens,.true.,ok)
        if(.not.ok) return
        i=0; previous=0; lens=0
        do while(i<nlen+ndist)
            sym=decode(src,pos,codes,ok)
            if(.not.ok) return
            if(sym<16) then
                lens(i)=sym; previous=sym; i=i+1
                cycle
            end if
            select case(sym)
            case(16)
                if(i==0) then
                    ok=.false.
                    return
                end if
                repeat=bits(src,pos,2,ok)+3
            case(17)
                repeat=bits(src,pos,3,ok)+3; previous=0
            case(18)
                repeat=bits(src,pos,7,ok)+11; previous=0
            case default
                ok=.false.
                return
            end select
            if(.not.ok) return
            if(repeat>nlen+ndist-i) then
                ok=.false.
                return
            end if
            do j=1,repeat
                lens(i)=previous; i=i+1
            end do
        end do
        if(lens(256)==0) then
            ok=.false.
            return
        end if
        call construct(lit,lens(:nlen-1),.false.,ok)
        if(.not.ok) return
        call construct(dist,lens(nlen:nlen+ndist-1),.false.,ok)
    end subroutine
    ! Status 0: vollständig; 1: Strom kaputt; 2: Ausgabe-/Verhältnisgrenze; 3: Adler-Prüfung.
    subroutine inflate(src,out,zlib,status)
        integer(c_int8_t), intent(in) :: src(:)
        integer(c_int8_t), intent(out) :: out(:)
        logical, intent(in) :: zlib
        integer, intent(out) :: status
        integer(c_int64_t) :: pos,expected
        integer :: first,last,cmf,flg,window,final,kind,n,inv,sym,dist_sym,run,back,j,used,extra
        logical :: ok
        integer :: chunks,chunk,begin_byte,end_byte,source_byte
        integer, parameter :: MIN_INFLATE_BYTES=16384 ! Stored-Blöcke bis 65535 Bytes; noch zu messen.
        type(huffman) :: lit,dist
        status=1; first=1; last=size(src); pos=0; used=0; window=32768
        if(size(out,kind=c_int64_t)>268435456_c_int64_t) then
            status=2
            return
        end if
        if(size(out,kind=c_int64_t)>max(1_c_int64_t,size(src,kind=c_int64_t))*1024) then
            status=2
            return
        end if
        if(zlib) then
            if(size(src)<6) return
            cmf=iand(int(src(1)),255); flg=iand(int(src(2)),255)
            if(iand(cmf,15)/=8.or.shiftr(cmf,4)>7.or.modulo(cmf*256+flg,31)/=0.or.btest(flg,5)) return
            window=2**(shiftr(cmf,4)+8)
            first=3; last=last-4
        end if
        ok=.true.; final=0
        do while(final==0)
            if(interrupted/=0) return
            final=bits(src(first:last),pos,1,ok)
            kind=bits(src(first:last),pos,2,ok)
            if(.not.ok) return
            if(kind==0) then
                pos=((pos+7)/8)*8
                n=bits(src(first:last),pos,16,ok)
                inv=bits(src(first:last),pos,16,ok)
                if(.not.ok) return
                if(ieor(n,inv)/=65535) return
                if(n>size(out)-used) then
                    status=2
                    return
                end if
                if(pos/8>int(last-first+1,c_int64_t)-n) return
                source_byte=first+int(pos/8)-1
                chunks=chunk_count(n,MIN_INFLATE_BYTES)
                !$omp parallel do schedule(static) private(begin_byte,end_byte,j) num_threads(chunks) if(chunks>1)
                do chunk=1,chunks
                    call chunk_range(n,chunks,chunk,begin_byte,end_byte)
                    do concurrent(j=begin_byte:end_byte)
                        out(used+j)=src(source_byte+j)
                    end do
                end do
                !$omp end parallel do
                used=used+n
                pos=pos+8_c_int64_t*n
            else if(kind==1.or.kind==2) then
                call trees(src(first:last),pos,kind,lit,dist,ok)
                if(.not.ok) return
                do
                    if(interrupted/=0) return
                    sym=decode(src(first:last),pos,lit,ok)
                    if(.not.ok) return
                    if(sym==256) exit
                    if(sym<256) then
                        if(used==size(out)) then
                            status=2
                            return
                        end if
                        used=used+1
                        out(used)=int(sym-merge(256,0,sym>127),c_int8_t)
                    else
                        if(sym>285) return
                        sym=sym-256
                        extra=bits(src(first:last),pos,LENGTH_EXTRA(sym),ok)
                        run=LENGTH_BASE(sym)+extra
                        dist_sym=decode(src(first:last),pos,dist,ok)
                        if(.not.ok) return
                        if(dist_sym<0.or.dist_sym>29) return
                        extra=bits(src(first:last),pos,DIST_EXTRA(dist_sym+1),ok)
                        if(.not.ok) return
                        back=DIST_BASE(dist_sym+1)+extra
                        if(back>used.or.back>window) return
                        if(run>size(out)-used) then
                            status=2
                            return
                        end if
                        do j=1,run
                            used=used+1
                            out(used)=out(used-back)
                        end do
                    end if
                end do
            else
                return
            end if
        end do
        if(used/=size(out)) return
        if((pos+7)/8/=last-first+1) return
        if(zlib) then
            expected=0
            do j=last+1,last+4
                expected=shiftl(expected,8)+iand(int(src(j),c_int64_t),255_c_int64_t)
            end do
            if(adler32_parallel(out)/=expected) then
                status=3
                return
            end if
        end if
        status=0
    end subroutine
end module convert_inflate
