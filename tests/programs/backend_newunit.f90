! SFORT-OPTIONS: --newunit
! With --newunit a call of a free-unit search (GET_UNIT, an INQUIRE loop)
! followed by an OPEN of that unit is left out and the OPEN given NEWUNIT=,
! also with statements between that do not mention the unit, and for a
! scratch file; not where the unit's value is used before the OPEN.
program nu
    implicit none
    integer :: data_unit, iunit, other_unit, s_unit, ios
    character(len=40) :: data_filename
    real :: x
    call get_unit(data_unit)
    open (unit=data_unit, file='nu_a.txt', status='replace', iostat=ios)
    write (data_unit, '(a)') '1.5'
    close (unit=data_unit)
    call get_unit(iunit)
    data_filename = 'nu_' // 'a.txt'
    open (unit=iunit, file=data_filename, status='old', iostat=ios)
    read (iunit, *) x
    close (iunit)
    print *, 'read', x
    call get_unit(other_unit)
    if (other_unit == 0) then
        print *, 'no free unit'
        stop
    end if
    open (unit=other_unit, file='nu_b.txt', status='replace')
    write (other_unit, *) 'b'
    close (other_unit, status='delete')
    call get_unit(s_unit)
    open (s_unit, status='scratch')
    write (s_unit, *) 42
    rewind (s_unit)
    read (s_unit, *) ios
    close (s_unit)
    print *, 'scratch', ios
    open (unit=10, file='nu_a.txt', status='old')
    close (10, status='delete')
end program nu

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
! EMIT-CONTAINS: open (newunit=data_unit, file='nu_a.txt', status='replace', iostat=ios)
! EMIT-CONTAINS: open (newunit=iunit, file=data_filename, status='old', iostat=ios)
! EMIT-CONTAINS: open (newunit=s_unit, status='scratch')
! EMIT-CONTAINS: call get_unit(other_unit)
! EMIT-CONTAINS: open (unit=other_unit, file='nu_b.txt', status='replace')
! EMIT-LACKS: call get_unit(data_unit)
! EMIT-LACKS: call get_unit(iunit)
! EMIT-LACKS: call get_unit(s_unit)
