! Begrenzter namespacefähiger XML-Tokenleser; keine DTD, externen Quellen oder Schemaausführung.
module convert_xml
    use :: convert_xml_text, only: xml_codepoint,xml_name_start,xml_name_character,xml_normalize
    implicit none
    private
    integer, parameter, public :: XML_END=2,XML_START=1,XML_TEXT=3,XML_EOF=0
    integer, parameter :: MAX_XML_BYTES=67108864,MAX_XML_DEPTH=128,MAX_XML_ATTRIBUTES=64
    integer, parameter :: MAX_XML_BINDINGS=1024,MAX_XML_NAME=256,MAX_XML_URI=2048,MAX_XML_ATTRIBUTE_BYTES=65536
    character(len=*), parameter :: XML_URI='http://www.w3.org/XML/1998/namespace'
    character(len=*), parameter :: XMLNS_URI='http://www.w3.org/2000/xmlns/'
    type, public :: xml_attribute
        character(len=:), allocatable :: name,prefix,local,uri,value
    end type
    type, public :: xml_event
        integer :: kind=XML_EOF,depth=0,offset=0
        character(len=:), allocatable :: name,local,uri,text
        type(xml_attribute), allocatable :: attributes(:)
    end type
    type :: xml_binding
        character(len=:), allocatable :: prefix,uri
    end type
    type :: xml_frame
        character(len=:), allocatable :: name,local,uri
        integer :: binding_base=0
    end type
    type, public :: xml_reader
        private
        character(len=:), allocatable :: source
        type(xml_binding), allocatable :: bindings(:)
        type(xml_frame), allocatable :: stack(:)
        integer :: at=1,depth=0,binding_count=1,roots=0,declaration_at=1
        logical :: failed=.false.,pending_end=.false.,declared=.false.
    contains
        procedure :: init => reader_init
        procedure :: next => reader_next
    end type
contains
    pure logical function same_text(a,b)
        character(len=*), intent(in) :: a,b
        ! Fortrans aufgefüllter Zeichenvergleich genügt für XML-Werte nicht.
        same_text=len(a)==len(b).and.a==b
    end function
    pure logical function space(c)
        character(len=1), intent(in) :: c
        space=c==' '.or.c==achar(9).or.c==achar(10).or.c==achar(13)
    end function
    subroutine skip_space(self)
        class(xml_reader), intent(inout) :: self
        do while(self%at<=len(self%source))
            if(.not.space(self%source(self%at:self%at))) exit
            self%at=self%at+1
        end do
    end subroutine
    logical function matches(self,value)
        class(xml_reader), intent(in) :: self
        character(len=*), intent(in) :: value
        matches=.false.
        if(len(value)>len(self%source)-self%at+1) return
        matches=self%source(self%at:self%at+len(value)-1)==value
    end function
    subroutine reader_init(self,source,ok,error)
        class(xml_reader), intent(out) :: self
        character(len=*), intent(in) :: source
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        integer :: at,code,bytes
        logical :: valid
        ok=.false.;self%failed=.true.;error='XML: Eingabe überschreitet 64 MiB'
        if(len(source)>MAX_XML_BYTES) return
        error='XML: ungültiges UTF-8 oder nicht erlaubtes Zeichen'
        at=1
        do while(at<=len(source))
            call xml_codepoint(source,at,code,bytes,valid)
            if(.not.valid) return
            at=at+bytes
        end do
        self%source=source
        allocate(self%stack(MAX_XML_DEPTH),self%bindings(MAX_XML_BINDINGS))
        self%bindings(1)%prefix='xml';self%bindings(1)%uri=XML_URI
        if(len(source)>=3) then
            if(source(:3)==char(239)//char(187)//char(191)) self%at=4
        end if
        self%declaration_at=self%at
        self%failed=.false.;ok=.true.;error=''
    end subroutine
    subroutine read_name(self,name,prefix,local,ok)
        class(xml_reader), intent(inout) :: self
        character(len=:), allocatable, intent(out) :: name,prefix,local
        logical, intent(out) :: ok
        integer :: began,code,bytes,colon
        logical :: valid,first
        ok=.false.;began=self%at;colon=0;first=.true.
        do while(self%at<=len(self%source))
            call xml_codepoint(self%source,self%at,code,bytes,valid)
            if(.not.valid) return
            if(code==58) then
                if(first.or.colon/=0) return
                colon=self%at;first=.true.
            else if(first) then
                if(.not.xml_name_start(code)) return
                first=.false.
            else
                if(.not.xml_name_character(code)) exit
            end if
            self%at=self%at+bytes
            if(self%at-began>MAX_XML_NAME) return
        end do
        if(first) return
        name=self%source(began:self%at-1);prefix='';local=name
        if(colon>0) then
            prefix=self%source(began:colon-1);local=self%source(colon+1:self%at-1)
        end if
        ok=.true.
    end subroutine
    subroutine read_attributes(self,closing,attributes,count,ok)
        class(xml_reader), intent(inout) :: self
        character(len=*), intent(in) :: closing
        type(xml_attribute), intent(out) :: attributes(MAX_XML_ATTRIBUTES)
        integer, intent(out) :: count
        logical, intent(out) :: ok
        character(len=:), allocatable :: error
        character(len=1) :: quote
        integer :: before,began,finish,total,i
        logical :: valid
        ok=.false.;count=0;total=0
        do
            before=self%at;call skip_space(self)
            if(matches(self,closing)) exit
            if(closing=='>') then
                if(matches(self,'/>')) exit
            end if
            if(self%at==before.or.count==MAX_XML_ATTRIBUTES) return
            count=count+1
            call read_name(self,attributes(count)%name,attributes(count)%prefix,attributes(count)%local,valid)
            if(.not.valid) return
            do i=1,count-1
                if(attributes(i)%name==attributes(count)%name) return
            end do
            call skip_space(self)
            if(.not.matches(self,'=')) return
            self%at=self%at+1;call skip_space(self)
            if(self%at>len(self%source)) return
            quote=self%source(self%at:self%at)
            if(quote/='"'.and.quote/="'") return
            self%at=self%at+1;began=self%at
            finish=index(self%source(began:),quote)
            if(finish==0) return
            finish=began+finish-1
            if(finish-began>MAX_XML_ATTRIBUTE_BYTES-total) return
            total=total+finish-began
            call xml_normalize(self%source(began:finish-1),.true.,.true.,attributes(count)%value,valid,error)
            if(.not.valid) return
            self%at=finish+1
        end do
        ok=.true.
    end subroutine
    subroutine namespace_uri(self,prefix,element,uri,ok)
        class(xml_reader), intent(in) :: self
        character(len=*), intent(in) :: prefix
        logical, intent(in) :: element
        character(len=:), allocatable, intent(out) :: uri
        logical, intent(out) :: ok
        integer :: i
        uri='';ok=.true.
        if(len(prefix)==0.and..not.element) return
        do i=self%binding_count,1,-1
            if(self%bindings(i)%prefix/=prefix) cycle
            uri=self%bindings(i)%uri;return
        end do
        ok=len(prefix)==0
    end subroutine
    subroutine bind_namespaces(self,attributes,count,ok)
        class(xml_reader), intent(inout) :: self
        type(xml_attribute), intent(in) :: attributes(:)
        integer, intent(in) :: count
        logical, intent(out) :: ok
        character(len=:), allocatable :: prefix,uri
        integer :: i,j
        ok=.false.
        do i=1,count
            if(attributes(i)%name=='xmlns') then
                prefix=''
            else if(attributes(i)%prefix=='xmlns') then
                prefix=attributes(i)%local
                if(len(attributes(i)%value)==0) return
            else
                cycle
            end if
            uri=attributes(i)%value
            if(len(uri)>MAX_XML_URI.or.prefix=='xmlns'.or.uri==XMLNS_URI) return
            do j=1,len(uri)
                if(space(uri(j:j))) return
            end do
            if(prefix=='xml') then
                if(.not.same_text(uri,XML_URI)) return
            else
                if(uri==XML_URI) return
            end if
            if(self%binding_count==MAX_XML_BINDINGS) return
            self%binding_count=self%binding_count+1
            self%bindings(self%binding_count)%prefix=prefix;self%bindings(self%binding_count)%uri=uri
        end do
        ok=.true.
    end subroutine
    subroutine close_frame(self,event)
        class(xml_reader), intent(inout) :: self
        type(xml_event), intent(inout) :: event
        event%kind=XML_END;event%depth=self%depth
        event%name=self%stack(self%depth)%name;event%local=self%stack(self%depth)%local
        event%uri=self%stack(self%depth)%uri
        self%binding_count=self%stack(self%depth)%binding_base;self%depth=self%depth-1
        self%pending_end=.false.
    end subroutine
    subroutine start_element(self,event,ok)
        class(xml_reader), intent(inout) :: self
        type(xml_event), intent(inout) :: event
        logical, intent(out) :: ok
        type(xml_attribute) :: attributes(MAX_XML_ATTRIBUTES)
        character(len=:), allocatable :: prefix
        integer :: count,i,j,kept,base
        logical :: valid
        ok=.false.
        if(self%depth==MAX_XML_DEPTH) return
        if(self%depth==0) then
            if(self%roots/=0) return
            self%roots=1
        end if
        base=self%binding_count;self%at=self%at+1
        call read_name(self,event%name,prefix,event%local,valid)
        if(.not.valid) return
        if(prefix=='xmlns') return
        call read_attributes(self,'>',attributes,count,valid)
        if(.not.valid) return
        call bind_namespaces(self,attributes,count,valid)
        if(.not.valid) return
        call namespace_uri(self,prefix,.true.,event%uri,valid)
        if(.not.valid) return
        kept=0
        do i=1,count
            if(attributes(i)%name=='xmlns'.or.attributes(i)%prefix=='xmlns') cycle
            call namespace_uri(self,attributes(i)%prefix,.false.,attributes(i)%uri,valid)
            if(.not.valid) return
            do j=1,i-1
                if(.not.allocated(attributes(j)%uri)) cycle
                if(same_text(attributes(j)%uri,attributes(i)%uri).and.attributes(j)%local==attributes(i)%local) return
            end do
            kept=kept+1
        end do
        allocate(event%attributes(kept));kept=0
        do i=1,count
            if(.not.allocated(attributes(i)%uri)) cycle
            kept=kept+1;event%attributes(kept)=attributes(i)
        end do
        self%depth=self%depth+1
        self%stack(self%depth)%name=event%name;self%stack(self%depth)%local=event%local
        self%stack(self%depth)%uri=event%uri;self%stack(self%depth)%binding_base=base
        event%kind=XML_START;event%depth=self%depth
        self%pending_end=matches(self,'/>')
        self%at=self%at+1
        if(self%pending_end) self%at=self%at+1
        ok=.true.
    end subroutine
    subroutine declaration(self,ok)
        class(xml_reader), intent(inout) :: self
        logical, intent(out) :: ok
        type(xml_attribute) :: attributes(MAX_XML_ATTRIBUTES)
        integer :: count,i,j
        character(len=:), allocatable :: value
        call read_attributes(self,'?>',attributes,count,ok)
        if(.not.ok) return
        ok=.false.
        if(count<1.or.count>3) return
        if(attributes(1)%name/='version'.or..not.same_text(attributes(1)%value,'1.0')) return
        j=1
        if(count>=2) then
            if(attributes(2)%name=='encoding') then
                value=attributes(2)%value
                do i=1,len(value)
                    if(value(i:i)>='A'.and.value(i:i)<='Z') value(i:i)=achar(iachar(value(i:i))+32)
                end do
                if(.not.same_text(value,'utf-8')) return
                j=2
            end if
        end if
        if(count>j) then
            if(count/=j+1) return
            if(attributes(count)%name/='standalone') return
            if(.not.same_text(attributes(count)%value,'yes').and..not.same_text(attributes(count)%value,'no')) return
        end if
        self%at=self%at+2;ok=.true.
    end subroutine
    subroutine reader_next(self,event,ok,error)
        class(xml_reader), intent(inout) :: self
        type(xml_event), intent(out) :: event
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: name,prefix,local,body,detail
        integer :: began,finish,i
        logical :: valid
        ok=.false.;error='XML: Leser nicht initialisiert oder nach Fehler gesperrt'
        if(self%failed.or..not.allocated(self%source)) return
        if(self%pending_end) then
            call close_frame(self,event);ok=.true.;error='';return
        end if
        self%failed=.true.
        do
            began=self%at;event%offset=began
            error='XML: unerwartetes Ende oder fehlendes Wurzelelement'
            if(self%at>len(self%source)) then
                if(self%depth/=0.or.self%roots/=1) return
                event%kind=XML_EOF;exit
            end if
            error='XML: ungültiges Markup oder überschrittenes Tokenbudget'
            if(matches(self,'<!--')) then
                finish=index(self%source(self%at+4:),'-->')
                if(finish==0.or.finish>1048576) return
                finish=self%at+4+finish-1
                if(index(self%source(self%at+4:finish-1),'--')>0) return
                if(finish>self%at+4) then
                    if(self%source(finish-1:finish-1)=='-') return
                end if
                self%at=finish+3;cycle
            else if(matches(self,'<![CDATA[')) then
                if(self%depth==0) return
                finish=index(self%source(self%at+9:),']]>')
                if(finish==0) return
                finish=self%at+9+finish-1
                call xml_normalize(self%source(self%at+9:finish-1),.false.,.false.,event%text,valid,detail)
                if(.not.valid) then
                    error=detail;return
                end if
                self%at=finish+3;event%kind=XML_TEXT;event%depth=self%depth;exit
            else if(matches(self,'<?')) then
                self%at=self%at+2
                call read_name(self,name,prefix,local,valid)
                if(.not.valid) return
                if(name=='xml') then
                    if(began/=self%declaration_at.or.self%declared) return
                    ! XML-Deklarationen erlauben keine Zeichenreferenzen in ihren Pseudoattributen.
                    finish=index(self%source(self%at:),'?>')
                    if(finish==0) return
                    if(index(self%source(self%at:self%at+finish-2),'&')>0) return
                    call declaration(self,valid)
                    if(.not.valid) return
                    self%declared=.true.;cycle
                end if
                body=name
                do i=1,len(body)
                    if(body(i:i)>='A'.and.body(i:i)<='Z') body(i:i)=achar(iachar(body(i:i))+32)
                end do
                if(body=='xml') return
                if(.not.matches(self,'?>')) then
                    if(self%at>len(self%source)) return
                    if(.not.space(self%source(self%at:self%at))) return
                end if
                finish=index(self%source(self%at:),'?>')
                if(finish==0.or.finish>1048576) return
                self%at=self%at+finish+1;cycle
            else if(matches(self,'</')) then
                if(self%depth==0) return
                self%at=self%at+2
                call read_name(self,name,prefix,local,valid)
                if(.not.valid) return
                call skip_space(self)
                if(.not.matches(self,'>')) return
                if(name/=self%stack(self%depth)%name) return
                self%at=self%at+1;call close_frame(self,event);exit
            else if(matches(self,'<!')) then
                error='XML: DTD und sonstige Deklarationen werden nicht unterstützt';return
            else if(matches(self,'<')) then
                call start_element(self,event,valid)
                if(.not.valid) return
                exit
            else
                finish=index(self%source(self%at:),'<')
                if(finish==0) finish=len(self%source)-self%at+2
                finish=self%at+finish-1
                if(self%depth==0) then
                    ! Außerhalb der Wurzel ist nur literaler XML-Leerraum erlaubt, keine Referenz darauf.
                    do i=self%at,finish-1
                        if(.not.space(self%source(i:i))) return
                    end do
                    self%at=finish;cycle
                end if
                call xml_normalize(self%source(self%at:finish-1),.false.,.true.,event%text,valid,detail)
                if(.not.valid) then
                    error=detail;return
                end if
                self%at=finish
                event%kind=XML_TEXT;event%depth=self%depth;exit
            end if
        end do
        self%failed=.false.;ok=.true.;error=''
    end subroutine
end module convert_xml
