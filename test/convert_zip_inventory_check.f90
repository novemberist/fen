! Area: convert
! Eigene dünn belegte ZIP-Datei: große Nutzlast nur inventarisieren, niemals allokieren/entpacken.
program convert_zip_inventory_check
    use, intrinsic :: iso_c_binding, only: c_int,c_int8_t,c_int64_t
    use :: convert_zip, only: zip_archive,zip_open,zip_read
    implicit none
    integer(c_int64_t), parameter :: PAYLOAD=268435457_c_int64_t
    integer(c_int8_t) :: local(35),central(51),tail(22),out(1)
    integer :: unit,status,clock_value,i
    character(len=96) :: path
    character(len=*), parameter :: MEMBER_NAME='large'
    type(zip_archive) :: archive
    interface
        function process_id() bind(C,name='getpid') result(value)
            import :: c_int
            integer(c_int) :: value
        end function
    end interface
    call system_clock(clock_value)
    write(path,'(a,i0,a,i0,a)') 'build/tmp/zip-inventory-',process_id(),'-',clock_value,'.zip'
    local=0; central=0; tail=0
    call put(local,1,int(z'04034b50',c_int64_t),4)
    call put(local,5,20_c_int64_t,2)
    call put(local,19,PAYLOAD,4); call put(local,23,PAYLOAD,4)
    call put(local,27,5_c_int64_t,2)
    call put(central,1,int(z'02014b50',c_int64_t),4)
    call put(central,5,20_c_int64_t,2); call put(central,7,20_c_int64_t,2)
    call put(central,21,PAYLOAD,4); call put(central,25,PAYLOAD,4)
    call put(central,29,5_c_int64_t,2)
    do i=1,5
        local(30+i)=int(iachar(MEMBER_NAME(i:i)),c_int8_t)
        central(46+i)=local(30+i)
    end do
    call put(tail,1,int(z'06054b50',c_int64_t),4)
    call put(tail,9,1_c_int64_t,2); call put(tail,11,1_c_int64_t,2)
    call put(tail,13,51_c_int64_t,4); call put(tail,17,35_c_int64_t+PAYLOAD,4)
    open(newunit=unit,file=trim(path),access='stream',form='unformatted',status='new',action='write')
    write(unit) local
    write(unit,pos=36_c_int64_t+PAYLOAD) central,tail
    close(unit)
    call zip_open(trim(path),archive,status)
    if(status/=2) error stop 'Normales ZIP muss große Mitglieder ablehnen'
    call zip_open(trim(path),archive,status,.true.)
    if(status/=0) error stop 'ZIP-Inventar muss große Mitglieder beschreiben'
    if(size(archive%members)/=1) error stop 'Falsches Inventar'
    if(archive%members(1)%unpacked/=PAYLOAD) error stop 'Größe abgeschnitten'
    call zip_read(archive,1,out,status)
    if(status/=2) error stop 'Inventarmodus darf Entpackgrenze nicht umgehen'
    call archive%close()
    open(newunit=unit,file=trim(path),status='old')
    close(unit,status='delete')
    print '(a)', 'convert_zip_inventory_check: alle Prüfungen bestanden'
contains
    subroutine put(bytes,at,value,width)
        integer(c_int8_t), intent(inout) :: bytes(:)
        integer, intent(in) :: at,width
        integer(c_int64_t), intent(in) :: value
        integer :: j,n
        do j=0,width-1
            n=int(iand(shiftr(value,8*j),255_c_int64_t))
            bytes(at+j)=int(n-merge(256,0,n>127),c_int8_t)
        end do
    end subroutine
end program convert_zip_inventory_check
