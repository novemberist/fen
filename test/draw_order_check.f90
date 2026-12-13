! Area: render
! Modultest für draw_order: Durchsichtiges von hinten nach vorn über Aufträge hinweg, feste Reihenfolge bei Gleichstand,
! Zusammenfassen zu Läufen und was jenseits der Obergrenze gilt.
program draw_order_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: draw_order
    implicit none

    integer, parameter :: MOST = 64
    integer :: sequence(MOST), scratch(MOST), first(MOST), count(MOST), owner(MOST), runs, dropped
    integer :: failures, i, k, group(MOST), seen
    real(c_float) :: distance(MOST)
    logical :: ok

    failures = 0

    ! Zwei Aufträge, nicht verschränkt: Auftrag 1 ganz hinten, Auftrag 2 davor. Zwei Läufe.
    distance(:4) = [9.0, 8.0, 3.0, 2.0]
    group(:4) = [1, 1, 2, 2]
    call arrange(distance(:4), group(:4), 2, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("getrennt hintereinander: zwei Läufe, der ferne Auftrag zuerst", runs == 2 .and. dropped == 0 &
               .and. all(sequence(:4) == [1, 2, 3, 4]) .and. all(owner(:2) == [1, 2]) .and. all(count(:2) == [2, 2]) &
               .and. all(first(:2) == [1, 3]))

    ! Dieselben in umgekehrter Folge der Aufträge: Die Reihenfolge im Bild ist dieselbe.
    distance(:4) = [3.0, 2.0, 9.0, 8.0]
    group(:4) = [1, 1, 2, 2]
    call arrange(distance(:4), group(:4), 2, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("die Folge der Aufträge ist gleichgültig", runs == 2 .and. all(sequence(:4) == [3, 4, 1, 2]) &
               .and. all(owner(:2) == [2, 1]))

    ! Verschränkt: 1 fern, 2 mittel, 1 nah. Der Auftrag 1 wird geteilt.
    distance(:3) = [9.0, 1.0, 5.0]
    group(:3) = [1, 1, 2]
    call arrange(distance(:3), group(:3), 2, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("verschränkt: der Auftrag wird geteilt", runs == 3 .and. all(sequence(:3) == [1, 3, 2]) &
               .and. all(owner(:3) == [1, 2, 1]) .and. all(count(:3) == 1) .and. all(first(:3) == [1, 2, 3]))

    ! Gleichstand: die kleinere Nummer zuerst, gleich wie oft.
    distance(:6) = 4.0
    group(:6) = [2, 1, 2, 1, 1, 2]
    call arrange(distance(:6), group(:6), 2, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("bei gleicher Entfernung gilt die Nummer", all(sequence(:6) == [1, 2, 3, 4, 5, 6]) .and. runs == 5 &
               .and. all(owner(:5) == [2, 1, 2, 1, 2]) .and. all(count(:5) == [1, 1, 1, 2, 1]))

    ! Ein einzelner Auftrag bleibt ein Lauf, von hinten nach vorn.
    distance(:5) = [1.0, 5.0, 3.0, 4.0, 2.0]
    group(:5) = 1
    call arrange(distance(:5), group(:5), 1, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("ein Auftrag: ein Lauf, das Fernste zuerst", runs == 1 .and. count(1) == 5 &
               .and. all(sequence(:5) == [2, 4, 3, 5, 1]))

    ! Nichts.
    call arrange(distance(:0), group(:0), 1, MOST, sequence, scratch, first, count, owner, runs, dropped)
    call check("ohne Stücke keine Läufe", runs == 0 .and. dropped == 0)

    ! Obergrenze: zwölf Stücke, zwei Aufträge im Wechsel, das Stück i in der Entfernung 13 - i. Genau geordnet
    ! wären es zwölf Läufe. Mit sechs erlaubten bleiben zwei für den fernen Rest (je Auftrag einer) und vier für
    ! das Nächste: Die vier nächsten Stücke sind genau geordnet, die acht fernen je Auftrag zusammengefasst. Das
    ! erste der nächsten gehört zum selben Auftrag wie der Lauf vor ihm und schließt sich ihm an: fünf Läufe.
    do i = 1, 12
        distance(i) = real(13 - i, c_float)
        group(i) = 1 + mod(i, 2)
    end do
    call arrange(distance(:12), group(:12), 2, 6, sequence, scratch, first, count, owner, runs, dropped)
    call check("über der Grenze: nichts fehlt, nicht mehr Läufe als erlaubt", runs == 5 .and. dropped == 0 &
               .and. sum(count(:5)) == 12)
    call check("der ferne Rest je Auftrag, in jedem von hinten nach vorn", all(owner(:2) == [1, 2]) &
               .and. all(count(:2) == [4, 5]) .and. all(sequence(:4) == [2, 4, 6, 8]) .and. all(sequence(5:8) == [1, 3, 5, 7]))
    call check("das Nächste bleibt genau geordnet", all(sequence(9:12) == [9, 10, 11, 12]) .and. all(count(3:5) == 1) &
               .and. all(owner(3:5) == [1, 2, 1]))

    ! Grenze genau erreicht: nichts wird zusammengefasst.
    call arrange(distance(:12), group(:12), 2, 12, sequence, scratch, first, count, owner, runs, dropped)
    call check("genau an der Grenze bleibt alles geordnet", runs == 12 .and. all(sequence(:12) == [(i, i = 1, 12)]))

    ! Weniger Läufe als Aufträge: alles je Auftrag, und der mit der höchsten Nummer fehlt.
    do i = 1, 9
        distance(i) = real(i, c_float)
        group(i) = 1 + mod(i, 3)
    end do
    call arrange(distance(:9), group(:9), 3, 2, sequence, scratch, first, count, owner, runs, dropped)
    call check("weniger Läufe als Aufträge: die ersten Aufträge ganz, der letzte fehlt", runs == 2 .and. dropped == 3 &
               .and. all(owner(:2) == [1, 2]) .and. all(count(:2) == 3) .and. all(sequence(:3) == [9, 6, 3]) &
               .and. all(sequence(4:6) == [7, 4, 1]))

    ! Viele Stücke mit festen Zufallszahlen: Jeder Lauf nennt nur Stücke seines Auftrags, jedes Stück kommt genau
    ! einmal vor, die Entfernung fällt, und das Ergebnis ist bei jedem Aufruf dasselbe.
    do i = 1, MOST
        distance(i) = real(mod(i * 7919, 23), c_float)
        group(i) = 1 + mod(i * 31, 5)
    end do
    call arrange(distance, group, 5, MOST, sequence, scratch, first, count, owner, runs, dropped)
    ok = dropped == 0 .and. sum(count(:runs)) == MOST
    seen = 0
    do k = 1, runs
        do i = first(k), first(k) + count(k) - 1
            ok = ok .and. group(sequence(i)) == owner(k)
            seen = seen + sequence(i)
        end do
        if (k > 1) ok = ok .and. owner(k) /= owner(k - 1)
    end do
    do i = 2, MOST
        ok = ok .and. distance(sequence(i)) <= distance(sequence(i - 1))
        if (distance(sequence(i)) == distance(sequence(i - 1))) ok = ok .and. sequence(i) > sequence(i - 1)
    end do
    call check("viele Stücke: vollständig, je Lauf ein Auftrag, fallend, Gleichstand nach Nummer", &
               ok .and. seen == MOST * (MOST + 1) / 2)

    if (failures == 0) then
        print '(a)', "draw_order_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "draw_order_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program draw_order_check
