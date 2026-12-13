! Area: core
! Exportangaben bleiben Text; Vorgaben, erneutes Lesen und fehlende Datei.
program project_export_check
    use, intrinsic :: iso_c_binding, only: c_int
    use :: project, only: game_project, read_project, project_value, project_default, set_game_root
    implicit none

    interface
        function getpid() bind(C, name="getpid") result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function getpid
    end interface
    type(game_project) :: settings
    character(len=32) :: number
    character(len=:), allocatable :: directory
    integer :: unit

    write (number, '(i0)') getpid()
    directory = "build/tmp/project_export_check-" // trim(number)
    call execute_command_line("mkdir -p " // directory)
    call set_game_root("games/example/")
    call expect(project_default("export-path") == "dist/example", "Pfadvorgabe")
    call expect(project_default("export-target") == "native", "Zielvorgabe")
    call expect(project_default("export-form") == "folder", "Formvorgabe")
    call expect(project_default("export-fennel") == "off", "Fennelvorgabe")
    call expect(project_value("export-target") == "", "vor dem ersten Lesen leer")

    open (newunit=unit, file=directory // "/project.game", status="replace")
    write (unit, '(a)') "export-path = dist/example", "export-target = native", &
        "export-target = windows", "export-form = archive", "export-fennel = on"
    close (unit)
    call expect(read_project(directory, settings), "Projekt gelesen")
    call expect(settings%export_path == "dist/example", "Pfad gelesen")
    call expect(settings%export_target == "windows", "letzter Wert ohne Deutung")
    call expect(settings%export_form == "archive", "Form gelesen")
    call expect(settings%export_fennel == "on", "Fennel gelesen")
    call expect(project_value("export-path") == "dist/example", "Pfad weitergereicht")
    call expect(project_value("export-target") == "windows", "unbekannten Zielwert weitergereicht")
    call expect(project_value("export-form") == "archive", "Form weitergereicht")
    call expect(project_value("export-fennel") == "on", "Fennel weitergereicht")
    call expect(project_value("export-foo") == "", "unbekannter Schlüssel bleibt leer")
    call expect(project_default("export-target") == "native", "Vorgabe bleibt unabhängig von Angabe")

    open (newunit=unit, file=directory // "/project.game", status="replace")
    write (unit, '(a)') "title = Ohne Exportangaben"
    close (unit)
    call expect(read_project(directory, settings), "zweites Projekt gelesen")
    call expect(project_value("export-path") == "", "alter Pfad entfernt")
    call expect(project_value("export-target") == "", "altes Ziel entfernt")
    call expect(project_value("export-form") == "", "alte Form entfernt")
    call expect(project_value("export-fennel") == "", "alte Fennelangabe entfernt")
    call expect(settings%export_target == "", "ohne Zeile keine ausdrückliche Angabe")
    open (newunit=unit, file=directory // "/project.game", status="replace")
    write (unit, '(a)') "export-target = portable"
    close (unit)
    call expect(read_project(directory, settings), "Angabe vor fehlender Datei erneut geladen")
    call expect(project_value("export-target") == "portable", "Wert vor fehlender Datei vorhanden")
    call execute_command_line("rm -rf " // directory)
    call expect(.not. read_project(directory, settings), "fehlende Datei abgewiesen")
    call expect(project_value("export-target") == "", "nach fehlender Datei kein alter Wert")
    print '(a)', "project_export_check: alle Prüfungen bestanden"

contains

    subroutine expect(condition, label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label

        if (condition) return
        print '(2a)', "FEHLER: ", label
        call execute_command_line("rm -rf " // directory)
        error stop 1
    end subroutine expect

end program project_export_check
