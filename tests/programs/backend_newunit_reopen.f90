! SFORT-OPTIONS: --newunit
! With --newunit, a unit found by a free-unit search and opened again after
! a CLOSE (one unit for several files, as Burkardt's codes write) has
! NEWUNIT= in every OPEN, since a NEWUNIT= number is not valid once closed.
! A unit whose number is printed keeps its search and UNIT=, since NEWUNIT=
! would give another number.
program nur
    implicit none
    integer :: out_unit, msg_unit, ios, k
    call get_unit(out_unit)
    open (unit=out_unit, file='nur_a.txt', status='replace', iostat=ios)
    write (out_unit, '(i3)') 1
    close (unit=out_unit)
    open (unit=out_unit, file='nur_b.txt', status='replace', iostat=ios)
    write (out_unit, '(i3)') 2
    close (unit=out_unit)
    open (unit=out_unit, file='nur_a.txt', status='old', iostat=ios)
    read (out_unit, *) k
    close (unit=out_unit, status='delete')
    print *, 'read', k
    open (unit=out_unit, file='nur_b.txt', status='old', iostat=ios)
    read (out_unit, *) k
    close (unit=out_unit, status='delete')
    print *, 'read', k
    call get_unit(msg_unit)
    open (unit=msg_unit, file='nur_c.txt', status='replace', iostat=ios)
    print *, 'opened on unit', msg_unit
    close (unit=msg_unit, status='delete')
end program nur

subroutine get_unit(iunit)
    implicit none
    integer i, ios, iunit
    logical lopen
    iunit = 0
    do i = 1, 99
        if (i /= 5 .and. i /= 6 .and. i /= 9) then
            inquire (unit=i, opened=lopen, iostat=ios)
            if (ios == 0) then
                if (.not. lopen) then
                    iunit = i
                    return
                end if
            end if
        end if
    end do
end subroutine get_unit
! EMIT-CONTAINS: open (newunit=out_unit, file='nur_a.txt', status='replace', iostat=ios)
! EMIT-CONTAINS: open (newunit=out_unit, file='nur_b.txt', status='replace', iostat=ios)
! EMIT-CONTAINS: open (newunit=out_unit, file='nur_a.txt', status='old', iostat=ios)
! EMIT-CONTAINS: open (newunit=out_unit, file='nur_b.txt', status='old', iostat=ios)
! EMIT-CONTAINS: call get_unit(msg_unit)
! EMIT-CONTAINS: open (unit=msg_unit, file='nur_c.txt', status='replace', iostat=ios)
