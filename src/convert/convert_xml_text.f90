! Begrenzte XML-1.0-Zeichenverarbeitung für die XML-Leser (SVG); keine DTD-Auflösung.
module convert_xml_text
    implicit none
    private
    public :: xml_codepoint,xml_character,xml_name_start,xml_name_character,xml_normalize
    integer, parameter :: MAX_XML_TEXT=1048576 ! Höchstens 1 MiB je Text-/Attributtoken.
contains
    pure logical function xml_character(code) result(valid)
        integer, intent(in) :: code
        valid=code==9.or.code==10.or.code==13.or.(code>=32.and.code<=55295) &
            .or.(code>=57344.and.code<=65533).or.(code>=65536.and.code<=1114111)
    end function

    pure logical function xml_name_start(code) result(valid)
        integer, intent(in) :: code
        ! NCName: Der Doppelpunkt wird ausschließlich vom QName-Leser behandelt.
        valid=code==95.or.(code>=65.and.code<=90).or.(code>=97.and.code<=122) &
            .or.(code>=192.and.code<=214).or.(code>=216.and.code<=246) &
            .or.(code>=248.and.code<=767).or.(code>=880.and.code<=893) &
            .or.(code>=895.and.code<=8191).or.(code>=8204.and.code<=8205) &
            .or.(code>=8304.and.code<=8591).or.(code>=11264.and.code<=12271) &
            .or.(code>=12289.and.code<=55295).or.(code>=63744.and.code<=64975) &
            .or.(code>=65008.and.code<=65533).or.(code>=65536.and.code<=983039)
    end function

    pure logical function xml_name_character(code) result(valid)
        integer, intent(in) :: code
        valid=xml_name_start(code).or.code==45.or.code==46.or.(code>=48.and.code<=57) &
            .or.code==183.or.(code>=768.and.code<=879).or.(code>=8255.and.code<=8256)
    end function

    pure subroutine xml_codepoint(text,at,code,bytes,ok)
        character(len=*), intent(in) :: text
        integer, intent(in) :: at
        integer, intent(out) :: code,bytes
        logical, intent(out) :: ok
        integer :: first,next,i,least
        ok=.false.;code=0;bytes=0
        if(at<1.or.at>len(text)) return
        first=iachar(text(at:at))
        if(first<128) then
            code=first;bytes=1;ok=xml_character(code);return
        else if(first>=194.and.first<=223) then
            bytes=2;code=first-192;least=128
        else if(first>=224.and.first<=239) then
            bytes=3;code=first-224;least=2048
        else if(first>=240.and.first<=244) then
            bytes=4;code=first-240;least=65536
        else
            return
        end if
        if(bytes>len(text)-at+1) return
        do i=1,bytes-1
            next=iachar(text(at+i:at+i))
            if(next<128.or.next>191) return
            code=64*code+next-128
        end do
        ok=code>=least.and.xml_character(code)
    end subroutine

    pure subroutine encode(code,text,bytes)
        integer, intent(in) :: code
        character(len=4), intent(out) :: text
        integer, intent(out) :: bytes
        text=''
        if(code<128) then
            bytes=1;text(1:1)=achar(code)
        else if(code<2048) then
            bytes=2;text(1:1)=achar(192+code/64);text(2:2)=achar(128+mod(code,64))
        else if(code<65536) then
            bytes=3;text(1:1)=achar(224+code/4096);text(2:2)=achar(128+mod(code/64,64))
            text(3:3)=achar(128+mod(code,64))
        else
            bytes=4;text(1:1)=achar(240+code/262144);text(2:2)=achar(128+mod(code/4096,64))
            text(3:3)=achar(128+mod(code/64,64));text(4:4)=achar(128+mod(code,64))
        end if
    end subroutine

    pure subroutine reference(name,text,bytes,ok)
        character(len=*), intent(in) :: name
        character(len=4), intent(out) :: text
        integer, intent(out) :: bytes
        logical, intent(out) :: ok
        integer :: code,base,i,digit,first
        ok=.true.;bytes=1;text=''
        select case(name)
        case('amp');text='&';return
        case('lt');text='<';return
        case('gt');text='>';return
        case('apos');text="'";return
        case('quot');text='"';return
        end select
        ok=.false.
        if(len(name)<2) return
        if(name(1:1)/='#') return
        base=10;first=2
        if(name(2:2)=='x') then
            base=16;first=3
        end if
        if(first>len(name)) return
        code=0
        do i=first,len(name)
            digit=index('0123456789abcdef',name(i:i))-1
            if(digit<0) digit=index('0123456789ABCDEF',name(i:i))-1
            if(digit<0.or.digit>=base) return
            if(code>(1114111-digit)/base) return
            code=base*code+digit
        end do
        if(.not.xml_character(code)) return
        call encode(code,text,bytes);ok=.true.
    end subroutine

    subroutine xml_normalize(source,attribute,references,text,ok,error)
        character(len=*), intent(in) :: source
        logical, intent(in) :: attribute,references
        character(len=:), allocatable, intent(out) :: text,error
        logical, intent(out) :: ok
        character(len=:), allocatable :: work
        character(len=4) :: replacement
        integer :: at,used,code,bytes,finish,reference_bytes
        logical :: valid
        ok=.false.;error='XML: Texttoken überschreitet 1 MiB'
        if(len(source)>MAX_XML_TEXT) return
        error='XML: ungültiges UTF-8 oder nicht erlaubtes Zeichen'
        if(references.and..not.attribute) then
            if(index(source,']]>')>0) return
        end if
        allocate(character(len=len(source)) :: work)
        at=1;used=0
        do while(at<=len(source))
            call xml_codepoint(source,at,code,bytes,valid)
            if(.not.valid) return
            if(references.and.code==38) then
                error='XML: unbekannte oder ungültige Zeichenreferenz'
                finish=index(source(at:),';')
                if(finish<3) return
                finish=at+finish-1
                call reference(source(at+1:finish-1),replacement,reference_bytes,valid)
                if(.not.valid) return
                work(used+1:used+reference_bytes)=replacement(:reference_bytes)
                used=used+reference_bytes;at=finish+1
            else
                error='XML: ungültiges UTF-8 oder nicht erlaubtes Zeichen'
                if(references.and.code==60) return
                if(code==13) then
                    if(at<len(source)) then
                        if(source(at+1:at+1)==achar(10)) at=at+1
                    end if
                    code=10
                end if
                if(attribute.and.(code==9.or.code==10)) code=32
                if(code<128) then
                    work(used+1:used+1)=achar(code);used=used+1
                else
                    work(used+1:used+bytes)=source(at:at+bytes-1);used=used+bytes
                end if
                at=at+bytes
            end if
        end do
        text=work(:used);ok=.true.;error=''
    end subroutine
end module convert_xml_text
