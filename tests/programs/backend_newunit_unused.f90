! SFORT-OPTIONS: --newunit
! With --newunit, when every call of the free-unit search pairs with an
! OPEN, the search is no longer called and is left out.
program newunit_unused
    implicit none
    integer :: output_unit
    integer :: n
    call get_unit(output_unit)
    open (unit=output_unit, file='newunit_unused.txt', status='replace')
    do n = 1, 3
        write (output_unit, '(i4)') n*n
    end do
    close (unit=output_unit, status='delete')
    print *, 'written'
end program newunit_unused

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
! EMIT-CONTAINS: open (newunit=output_unit, file='newunit_unused.txt', status='replace')
! EMIT-LACKS: get_unit
