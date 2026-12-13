! Area: convert
! Eigene XML-Dokumente mit unabhängigen erwarteten Namen, URI und Ereignisfolgen.
program convert_xml_reader_check
    use :: convert_xml, only: xml_reader,xml_event,XML_START,XML_END,XML_TEXT,XML_EOF
    implicit none
    type(xml_reader) :: reader
    type(xml_event) :: event
    character(len=:), allocatable :: error,source
    integer :: i,starts,ends
    logical :: ok
    source='<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'// &
        '<a:root xmlns:a="urn:first" xmlns="urn:default" plain="x" a:id="7">'// &
        '<child xmlns:a="urn:second" a:id="8"/><a:after/><free xmlns=""/>'// &
        '<![CDATA[<&unaufgelöst]]>&#228;<!--Kommentar--><?probe weiter?></a:root>'
    call reader%init(source,ok,error);call need(ok,'Initialisierung')
    call next(XML_START,'root','urn:first')
    call need(size(event%attributes)==2,'Namespaceangaben sind keine gewöhnlichen Attribute')
    call need(event%attributes(1)%uri==''.and.event%attributes(1)%local=='plain','Defaultnamespace gilt nicht für Attribute')
    call need(event%attributes(2)%uri=='urn:first'.and.event%attributes(2)%local=='id','Präfixattribut aufgelöst')
    call next(XML_START,'child','urn:default')
    call need(event%attributes(1)%uri=='urn:second','Lokale Bindung gilt bereits am eigenen Element')
    call next(XML_END,'child','urn:default')
    call next(XML_START,'after','urn:first');call next(XML_END,'after','urn:first')
    call next(XML_START,'free','');call next(XML_END,'free','')
    call reader%next(event,ok,error);call need(ok.and.event%kind==XML_TEXT,'CDATA als Text')
    call need(event%text=='<&unaufgelöst','CDATA behält literale Sonderzeichen')
    call reader%next(event,ok,error);call need(ok.and.event%kind==XML_TEXT,'Referenz als Text')
    call need(event%text=='ä','Referenz dekodiert')
    call next(XML_END,'root','urn:first')
    call reader%next(event,ok,error);call need(ok.and.event%kind==XML_EOF,'Genau ein vollständiges Dokument')
    call accepted(char(239)//char(187)//char(191)//'<?xml version="1.0"?><root xml:lang="de"/>')
    call accepted('<!--a--><?probe?><root/><!---->')
    call accepted('<r xmlns="urn:r"><x xmlns=""><a/></x><b/></r>')
    call rejected('')
    call rejected('<a>')
    call rejected('<a/><b/>')
    call rejected('<a></b>')
    call rejected('<a:b/>')
    call rejected('<xmlns:a/>')
    call rejected('<a xmlns:p=""/>')
    call rejected('<a xmlns:xml="urn:falsch"/>')
    call rejected('<a xmlns="http://www.w3.org/XML/1998/namespace"/>')
    call rejected('<a xmlns:xmlns="urn:a"/>')
    call rejected('<a xmlns:p="urn:u" xmlns:q="urn:u" p:x="1" q:x="2"/>')
    call rejected('<a xmlns:p="urn:u" xmlns:q="urn:u"></q:a>')
    call rejected('<a x="1" x="2"/>')
    call rejected('<a x="<"/>')
    call rejected('<a x="1"y="2"/>')
    call rejected('<a><!--a--b--></a>')
    call rejected('<a><!--a---></a>')
    call rejected('<a><![CDATA[offen</a>')
    call rejected('<!DOCTYPE a><a/>')
    call rejected('<?xml version="1.1"?><a/>')
    call rejected('<?xml version="1.0 "?><a/>')
    call rejected('<?xml version="1.0" encoding="UTF-8 "?><a/>')
    call rejected('<?xml version="1.0" standalone="yes "?><a/>')
    call rejected('<a xmlns:p="urn:u "/>')
    call rejected('<?xml version="1&#46;0"?><a/>')
    call rejected('<?xml version="1.0" encoding="UTF-16"?><a/>')
    call rejected(' <?xml version="1.0"?><a/>')
    call rejected('<?XML version="1.0"?><a/>')
    call rejected('<a/>&#32;')
    call rejected('<a/>Text')
    call rejected('<a: xmlns:a="urn:a"/>')
    call rejected('<1a/>')
    call accepted(repeat('<a>',128)//repeat('</a>',128))
    call rejected(repeat('<a>',129)//repeat('</a>',129))
    print '(a)','convert_xml_reader_check: alle Prüfungen bestanden'
contains
    subroutine need(condition,message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if(condition) return
        print '(a)','FEHLER: '//message
        error stop 1
    end subroutine
    subroutine next(kind,local,uri)
        integer, intent(in) :: kind
        character(len=*), intent(in) :: local,uri
        call reader%next(event,ok,error)
        call need(ok,'Ereignis: '//error)
        call need(event%kind==kind,'Unabhängige Ereignisfolge')
        call need(event%local==local.and.event%uri==uri,'Unabhängiger erweiterter Elementname')
    end subroutine
    subroutine accepted(input)
        character(len=*), intent(in) :: input
        call reader%init(input,ok,error);call need(ok,'Gültige UTF-8-Eingabe')
        starts=0;ends=0
        do i=1,1000
            call reader%next(event,ok,error)
            call need(ok,'Gültiges Dokument: '//error)
            if(event%kind==XML_START) starts=starts+1
            if(event%kind==XML_END) ends=ends+1
            if(event%kind==XML_EOF) exit
        end do
        call need(i<=1000.and.starts==ends.and.starts>0,'Vollständiger endlicher Ereignisstrom')
    end subroutine
    subroutine rejected(input)
        character(len=*), intent(in) :: input
        call reader%init(input,ok,error)
        if(ok) then
            do i=1,1000
                call reader%next(event,ok,error)
                if(.not.ok) exit
                call need(event%kind/=XML_EOF,'Ungültiges Dokument darf nicht vollständig gelingen: '//input)
            end do
        end if
        call need(.not.ok,'Ungültiges Dokument abgewiesen')
        call need(len(error)>0,'Fehlertext vorhanden')
        call reader%next(event,ok,error)
        call need(.not.ok,'Leser bleibt nach Fehler gesperrt')
    end subroutine
end program convert_xml_reader_check
