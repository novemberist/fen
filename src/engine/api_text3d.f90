! 3D-Text als gewöhnliches Modell: Text aus einer TrueType-Schrift wird zu einem geschlossenen Netz mit
! Tiefe, triangulierten Vorder-/Rückseiten, Seitenwänden und optionaler Fase (text_mesh.f90) und geht denselben Weg
! wie die prozeduralen Netze (offer_model, model_number). Material, Licht, Schatten und Mehrfachabtastung kommen
! damit umsonst. Kein eigener Zeichenweg, kein neuer Welt-/Rendererzustand.
!
! Fester Transferbereich (text3d_buffer) mit sechs Feldern; nur unmittelbar vor text3d_model beschreiben. Zeichen,
! die sich nicht triangulieren lassen, werden ausgelassen und einmal je Aufruf gemeldet (die Ausgabe bleibt damit
! unter der Grenze je Lauf); ein Überschreiten des Netzbudgets ist ein Fehler des ganzen Aufrufs.
module api_text3d
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_int32_t, c_ptr, c_loc
    use, intrinsic :: iso_fortran_env, only: real64
    use :: text_mesh, only: text_parameters, build_text_mesh, MAX_TEXT_BYTES
    use :: model_source, only: source_model, ALPHA_OPAQUE
    use :: models, only: offer_model
    use :: project, only: asset_path
    use :: api_models, only: model_number, api_model_ready, api_model_detail_triangles
    use :: engine_world, only: shared_text
    implicit none
    private

    public :: api_text3d_buffer, api_text3d_model, api_text3d_error, api_text3d_skipped

    ! 0 Größe (Gevierthöhe), 1 Tiefe, 2 Fase, 3 Fasenstufen, 4 Ausrichtung, 5 Glättungswinkel (Grad).
    integer, parameter :: TRANSFER_FIELDS = 6
    ! So viele ausgelassene Zeichen nennt die Meldung einzeln; der Rest steht als Summe dahinter.
    integer, parameter :: REPORTED_SKIPS = 8
    real(c_float), target, save :: transfer_data(TRANSFER_FIELDS) = 0.0_c_float
    character(len=:), allocatable, save :: last_error
    integer(c_int), save :: last_skipped = 0

contains

    ! Adresse des festen Transferbereichs für den synchronen Textmodellbau.
    function api_text3d_buffer() result(address)
        type(c_ptr) :: address

        address = c_loc(transfer_data)
    end function api_text3d_buffer

    ! Fehler des letzten text3d_model; sofort kopieren.
    function api_text3d_error() result(address)
        type(c_ptr) :: address

        if (.not. allocated(last_error)) last_error = ''
        address = shared_text(last_error)
    end function api_text3d_error

    ! Zahl der Zeichen des letzten text3d_model, die ausgelassen wurden (nicht triangulierbar).
    function api_text3d_skipped() result(count)
        integer(c_int) :: count

        count = last_skipped
    end function api_text3d_skipped

    ! Erzeugt aus text in der Schrift font_path ein Modell am Pfad path und liefert sein Netzvolumen in m³ oder -1.
    ! Die Maße stehen in transfer_data (text3d_buffer).
    function api_text3d_model(path, font_path, text) result(volume)
        character(len=*), intent(in) :: path, font_path, text
        real(c_float) :: volume

        type(text_parameters) :: p
        type(source_model) :: made
        real(c_float), allocatable :: vertices(:, :)
        integer :: skipped, i, number
        integer, allocatable :: skipped_codes(:)
        integer(c_int32_t), allocatable :: indices(:)
        real(real64) :: measured
        real(c_float) :: bevel_used
        character(len=8) :: raw
        character(len=:), allocatable :: message, note, padded
        logical :: ok

        volume = -1.0_c_float
        last_skipped = 0
        last_error = 'ungültiger Modellpfad oder Transfer'
        if (len_trim(path) < 1 .or. len_trim(path) > 240) return
        if (len_trim(font_path) < 1 .or. len_trim(font_path) > 240) return
        if (len(text) < 1 .or. len(text) > MAX_TEXT_BYTES) then
            last_error = 'Text: Länge 1 bis 8192 Bytes'
            return
        end if
        last_error = 'Text: ungültige Maße (Größe/Tiefe 0,001..100, Fase < halbe Tiefe und höchstens ein '// &
                     'Viertel der Größe, Stufen 1..32, Ausrichtung 0..2, Glättung 0..180 Grad)'
        do i = 1, TRANSFER_FIELDS
            if (.not. (abs(transfer_data(i)) <= huge(1.0_c_float))) return
        end do
        if (.not. (transfer_data(1) >= 0.001_c_float)) return
        if (.not. (transfer_data(1) <= 100.0_c_float)) return
        if (.not. (transfer_data(2) >= 0.001_c_float)) return
        if (.not. (transfer_data(2) <= 100.0_c_float)) return
        if (.not. (transfer_data(3) >= 0.0_c_float)) return
        if (.not. (2.0_c_float * transfer_data(3) < transfer_data(2))) return
        if (.not. (transfer_data(3) <= 0.25_c_float * transfer_data(1))) return
        if (transfer_data(4) /= anint(transfer_data(4))) return
        if (transfer_data(4) < 1.0_c_float .or. transfer_data(4) > 32.0_c_float) return
        if (transfer_data(5) /= anint(transfer_data(5))) return
        if (transfer_data(5) < 0.0_c_float .or. transfer_data(5) > 2.0_c_float) return
        if (.not. (transfer_data(6) >= 0.0_c_float)) return
        if (.not. (transfer_data(6) <= 180.0_c_float)) return
        p%em_size = transfer_data(1)
        p%depth = transfer_data(2)
        p%bevel = transfer_data(3)
        p%bevel_steps = int(transfer_data(4))
        p%align = int(transfer_data(5))
        p%smooth_angle = transfer_data(6)
        if (api_model_ready(path)) then
            last_error = 'bereits geladener Modellpfad darf nicht überschrieben werden'
            return
        end if

        call build_text_mesh(font_path, text, p, vertices, indices, measured, skipped, skipped_codes, ok, message, &
                             bevel_used)
        if (.not. ok) then
            last_error = message
            return
        end if
        if (bevel_used < p%bevel - 1.0e-6_c_float) then
            print '(a,f0.4,a,f0.4,a)', "3D-Text: Fase auf ", bevel_used, " verkleinert (statt ", p%bevel, &
                ", enge Stellen im Zeichen)"
        end if
        made%mesh%vertices = vertices
        made%mesh%indices = indices
        allocate (made%parts(1))
        made%parts(1)%material = ''
        made%parts(1)%texture_path = ''
        made%parts(1)%alpha_mode = ALPHA_OPAQUE
        made%parts(1)%roughness = 0.6_c_float
        made%parts(1)%first_index = 0
        made%parts(1)%index_count = size(indices)

        call offer_model(asset_path(path), made)
        number = model_number(path)
        if (number == 0) then
            last_error = 'Modellvorrat oder Upload fehlgeschlagen'
            return
        end if
        if (api_model_detail_triangles(path, 0) /= size(indices) / 3) then
            last_error = 'Modellupload hat kein vollständiges Netz geliefert'
            return
        end if
        volume = real(measured, c_float)
        last_skipped = int(skipped, c_int)
        last_error = ''
        if (skipped > 0) then
            note = ''
            do i = 1, min(REPORTED_SKIPS, size(skipped_codes))
                write (raw, '(z6)') skipped_codes(i)
                raw = adjustl(raw)
                padded = trim(raw)
                if (len(padded) < 4) padded = repeat('0', 4 - len(padded))//padded
                if (i > 1) note = note//', '
                note = note//'U+'//padded
            end do
            if (size(skipped_codes) > REPORTED_SKIPS) note = note//', …'
            print '(a,i0,2a)', "3D-Text: ", skipped, " Zeichen ausgelassen (nicht triangulierbar): ", note
        end if
    end function api_text3d_model

end module api_text3d
