! Skript-API: Schablonenmasken. Ein geschlossenes Volumen aus einem
! gelieferten Modell baut gegen die vorhandene Szenentiefe einen Schablonenzähler auf (Rückseiten erhöhen, Vorderseiten
! verringern, nur bei Tiefentestfehler); ein ausdrücklich gewähltes Modellmaterial wirkt danach nur, wo der Zähler null
! ist. Die Einstellungen je Maske (Löschen, Vergleich) stehen in engine_world; welche Modelle Volumen aufbauen und
! welche Beiträge geprüft werden, steht am Modell (models%model%stencil_volume/stencil_gate). Beides sind
! Modellregeln wie die Materialeinstellungen: Freigeben und Neuladen nehmen sie zurück, Detailstufen übernehmen sie.
module api_stencil
    use, intrinsic :: iso_c_binding, only: c_bool, c_int
    use :: engine_world, only: MAX_MODELS, MAX_STENCIL_MASKS, model_files, stencil_mask_clear, stencil_mask_compare
    use :: api_models, only: model_number
    implicit none
    private

    public :: api_model_set_stencil_volume, api_model_set_stencil_gate
    public :: api_set_stencil_mask_clear, api_set_stencil_mask_compare
    public :: api_stencil_mask_clear, api_stencil_mask_compare

contains

    ! Markiert das Modell als Volumen der Maske (1..MAX_STENCIL_MASKS) oder nimmt die Marke mit 0 zurück. Netz und
    ! Pose kommen wie bei jedem Modell, auch mit Haut. Liefert false bei unbekannter Maske oder nicht ladbarem Modell.
    function api_model_set_stencil_volume(model_path, mask) result(ok)
        character(len=*), intent(in) :: model_path
        integer(c_int), intent(in) :: mask
        logical(c_bool) :: ok

        ok = set_mark(model_path, int(mask), volume=.true.)
    end function api_model_set_stencil_volume

    ! Lässt die Teile des Modells nur zeichnen, wo der Zähler der Maske null ist (Beitrag eines Lichts oder eines
    ! Materials); 0 nimmt die Bedingung zurück.
    function api_model_set_stencil_gate(model_path, mask) result(ok)
        character(len=*), intent(in) :: model_path
        integer(c_int), intent(in) :: mask
        logical(c_bool) :: ok

        ok = set_mark(model_path, int(mask), volume=.false.)
    end function api_model_set_stencil_gate

    ! Ob die Maske vor dem Aufbau ihres Volumens gelöscht wird (Vorgabe ja). Aus: Sie zählt auf dem Stand der vorigen
    ! Maske weiter, sodass deren Volumen mitzählt (nur zum Messen und für Sonderfälle sinnvoll).
    function api_set_stencil_mask_clear(mask, on) result(ok)
        integer(c_int), intent(in) :: mask
        logical(c_bool), intent(in) :: on
        logical(c_bool) :: ok

        ok = .false.
        if (.not. valid_mask(int(mask))) return
        stencil_mask_clear(int(mask)) = logical(on)
        ok = .true.
    end function api_set_stencil_mask_clear

    ! Ob die Beiträge der Maske gegen den Zähler geprüft werden (Vorgabe ja). Aus: Sie zeichnen wie ohne Wahl, etwa um
    ! den Beitrag im Bild zu sehen, den die Maske sonst verbirgt.
    function api_set_stencil_mask_compare(mask, on) result(ok)
        integer(c_int), intent(in) :: mask
        logical(c_bool), intent(in) :: on
        logical(c_bool) :: ok

        ok = .false.
        if (.not. valid_mask(int(mask))) return
        stencil_mask_compare(int(mask)) = logical(on)
        ok = .true.
    end function api_set_stencil_mask_compare

    function api_stencil_mask_clear(mask) result(on)
        integer(c_int), intent(in) :: mask
        logical(c_bool) :: on

        on = .true.
        if (valid_mask(int(mask))) on = logical(stencil_mask_clear(int(mask)))
    end function api_stencil_mask_clear

    function api_stencil_mask_compare(mask) result(on)
        integer(c_int), intent(in) :: mask
        logical(c_bool) :: on

        on = .true.
        if (valid_mask(int(mask))) on = logical(stencil_mask_compare(int(mask)))
    end function api_stencil_mask_compare

    pure logical function valid_mask(mask) result(valid)
        integer, intent(in) :: mask

        valid = mask >= 1 .and. mask <= MAX_STENCIL_MASKS
    end function valid_mask

    ! Setzt die Marke am geladenen Modell und an seinen Detailstufen; eine Marke der anderen Art fällt dabei weg (ein
    ! Modell ist entweder Volumen oder Beitrag). follow trägt sie den Stufen nach.
    function set_mark(model_path, mask, volume) result(ok)
        character(len=*), intent(in) :: model_path
        integer, intent(in) :: mask
        logical, intent(in) :: volume
        logical :: ok

        integer :: model_index, level, slot

        ok = .false.
        if (mask < 0 .or. mask > MAX_STENCIL_MASKS) return
        model_index = model_number(model_path)
        if (model_index == 0) return
        call mark_one(model_index, mask, volume)
        ok = .true.
        if (model_index == model_files%open_index) return
        do level = 1, model_files%detail_count(model_index)
            slot = model_files%detail_slot(model_index, level)
            if (slot <= 0 .or. slot > MAX_MODELS) cycle
            call mark_one(slot, mask, volume)
        end do
        call model_files%follow(model_index)
    end function set_mark

    subroutine mark_one(model_index, mask, volume)
        integer, intent(in) :: model_index, mask
        logical, intent(in) :: volume

        if (model_index < 1 .or. model_index > MAX_MODELS) return
        if (volume) then
            associate (shape => model_files%material_model(model_index))
                shape%stencil_volume = mask
                if (mask > 0) shape%stencil_gate = 0
            end associate
        else
            associate (shape => model_files%material_model(model_index))
                shape%stencil_gate = mask
                if (mask > 0) shape%stencil_volume = 0
            end associate
        end if
    end subroutine mark_one

end module api_stencil
