! Area: materials
! Rezept-/Dateirückweg und Backen ohne Datei; keine GPU.
program texture_baker_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: procedural_recipe
    use :: procedural_maps
    use :: texture_baker
    use :: baked_maps, only: baked_set,read_baked_set,write_baked_set,baked_diagnostic,begin_baked_read
    implicit none
    type(texture_recipe) :: r,changed
    type(texture_maps) :: original,loaded
    type(baked_set) :: s
    type(baked_diagnostic) :: diagnostic
    real(c_float) :: emission(3)
    character(len=:), allocatable :: key
    logical :: ok
    r%ramp(:,1)=[0.0_c_float,0.01_c_float,0.2_c_float,0.3_c_float]
    r%ramp(:,2)=[1.0_c_float,0.9_c_float,0.6_c_float,0.5_c_float]
    r%emission=[0.1234567_c_float,0.2_c_float,0.3_c_float]
    r%outputs(5:6)=1
    call begin_baked_read(diagnostic,'build/tmp/texture-baker-unit',recipe_key(r,33,17))
    call make_maps(r,33,17,original)
    ok=bake_recipe(r,33,17,'build/tmp/texture-baker-unit')
    call require(ok,'Backen')
    call load_baked_texture('build/tmp/texture-baker-unit',loaded,emission,key,ok,diagnostic=diagnostic)
    diagnostic%expected_key=recipe_key(r,33,17)
    call require(ok,'Dateisatz lesen')
    call same_maps()
    call require(all(transfer(emission,[0],3)==transfer(r%emission,[0],3)),'Emissionsfarbe unverändert')
    call require(key==recipe_key(r,33,17),'vollständige Quellbits und Größe')
    changed=r
    changed%normal_strength=nearest(r%normal_strength,1.0_c_float)
    call require(recipe_key(changed,33,17)/=key,'benachbarte Floatbits trennen Schlüssel')
    call require(recipe_key(r,34,17)/=key,'Größe trennt Schlüssel')
    changed=r; changed%seed=r%seed+1
    call require(recipe_key(changed,33,17)/=key,'Startwert trennt Schlüssel')
    call cached_texture_maps(r,33,17,loaded)
    call same_maps()
    call read_baked_set('build/tmp/texture-baker-unit',s,ok,expected=recipe_key(r,33,17),diagnostic=diagnostic)
    call require(ok,'Begleitdatei bleibt lesbar')
    call require(s%maps(4)%format=='rg8-u16be','Höhenformat 16 Bit')
    s%algorithm='procedural-older-test'
    ok=write_baked_set('build/tmp/texture-baker-unit',s)
    call require(ok,'ältere Erzeugerfassung speichern')
    call load_baked_texture('build/tmp/texture-baker-unit',loaded,emission,key,ok,diagnostic=diagnostic)
    diagnostic%expected_key=recipe_key(r,33,17)
    call require(ok,'dauerhafte Bilder unabhängig von Erzeugerfassung')
    call same_maps()
    print '(a)', 'texture_baker_check: alle Prüfungen bestanden'
contains
    subroutine same_maps()
        call require(all(original%albedo==loaded%albedo),'lineare Farbe samt Alpha bytegleich')
        call require(all(original%normal==loaded%normal),'Normalen bytegleich')
        call require(all(original%surface==loaded%surface),'Oberfläche bytegleich')
        call require(all(original%emission==loaded%emission),'Emission bytegleich')
        call require(all(transfer(original%height,[0],33*17)==transfer(loaded%height,[0],33*17)),'Höhe bitgleich')
    end subroutine
    subroutine require(value,name)
        logical, intent(in) :: value
        character(len=*), intent(in) :: name
        if(value) return
        print '(2a)', 'FEHLER: ',name
        call diagnostic%report()
        error stop 1
    end subroutine
end program
