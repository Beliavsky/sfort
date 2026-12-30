! SFORT-OPTIONS: --newunit
! With --newunit, a unit the backend copies as written (here, for its
! interface body) keeps its calls of the free-unit search, so the search is
! kept too.
program nuc
    implicit none
    interface
        subroutine show(x)
            real, intent(in) :: x
        end subroutine show
    end interface
    integer :: data_unit
    real :: x
    call get_unit(data_unit)
    open (unit=data_unit, file='nuc_a.txt', status='replace')
    write (data_unit, *) 2.5
    close (unit=data_unit)
    call get_unit(data_unit)
    open (unit=data_unit, file='nuc_a.txt', status='old')
    read (data_unit, *) x
    close (unit=data_unit, status='delete')
    call show(x)
end program nuc

subroutine show(x)
    implicit none
    real, intent(in) :: x
    print *, 'x =', x
end subroutine show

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
! EMIT-CONTAINS: subroutine get_unit
! EMIT-CONTAINS: call get_unit(data_unit)
