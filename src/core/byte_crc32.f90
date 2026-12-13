! Gemeinsame CRC-32 für Umwandler und private Bildcontainer; keine Geräte-/VM-Abhängigkeit.
module byte_crc32
    use, intrinsic :: iso_c_binding, only: c_int8_t,c_int64_t
    implicit none
    private
    public :: crc32
    integer(c_int64_t), parameter :: MASK32=int(z'ffffffff',c_int64_t)
    integer(c_int64_t), parameter :: POLYNOMIAL=int(z'edb88320',c_int64_t)
contains
    pure function crc32(bytes) result(checksum)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer(c_int64_t) :: checksum,table(0:255,0:7),value,low,high
        integer :: i,j,index
        checksum=MASK32
        if(size(bytes)<=256) then
            do i=1,size(bytes)
                checksum=ieor(checksum,iand(int(bytes(i),c_int64_t),255_c_int64_t))
                do j=1,8
                    if(btest(checksum,0)) then
                        checksum=ieor(shiftr(checksum,1),POLYNOMIAL)
                    else
                        checksum=shiftr(checksum,1)
                    end if
                end do
            end do
        else
            ! Lokale feste Tabellen statt veränderlicher Initialisierung zwischen Threads. Acht Bytes je Schritt
            ! (Slicing-by-8): dieselbe Prüfsumme wie Byte für Byte, rund fünfmal schneller (Pflanzenvorrat, FMIP).
            do i=0,255
                value=i
                do j=1,8
                    if(btest(value,0)) then
                        value=ieor(shiftr(value,1),POLYNOMIAL)
                    else
                        value=shiftr(value,1)
                    end if
                end do
                table(i,0)=value
            end do
            do j=1,7
                do i=0,255
                    table(i,j)=ieor(shiftr(table(i,j-1),8),table(iand(table(i,j-1),255_c_int64_t),0))
                end do
            end do
            i=1
            do while(i+7<=size(bytes))
                low=ieor(checksum,ior(ior(byte(i),shiftl(byte(i+1),8)),ior(shiftl(byte(i+2),16),shiftl(byte(i+3),24))))
                high=ior(ior(byte(i+4),shiftl(byte(i+5),8)),ior(shiftl(byte(i+6),16),shiftl(byte(i+7),24)))
                checksum=ieor(ieor(ieor(table(iand(low,255_c_int64_t),7),table(iand(shiftr(low,8),255_c_int64_t),6)), &
                    ieor(table(iand(shiftr(low,16),255_c_int64_t),5),table(shiftr(low,24),4))), &
                    ieor(ieor(table(iand(high,255_c_int64_t),3),table(iand(shiftr(high,8),255_c_int64_t),2)), &
                    ieor(table(iand(shiftr(high,16),255_c_int64_t),1),table(shiftr(high,24),0))))
                i=i+8
            end do
            do while(i<=size(bytes))
                index=int(iand(ieor(checksum,byte(i)),255_c_int64_t))
                checksum=ieor(shiftr(checksum,8),table(index,0))
                i=i+1
            end do
        end if
        checksum=ieor(checksum,MASK32)
    contains
        pure integer(c_int64_t) function byte(k)
            integer, intent(in) :: k
            byte=iand(int(bytes(k),c_int64_t),255_c_int64_t)
        end function
    end function
end module byte_crc32
