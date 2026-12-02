program t11
    implicit none
    character(len=3) :: mode
    integer :: i
    mode = 'no'
    do i = 1, 3
        write (*, '(i0, 1x)', advance=mode) i
    end do
    mode = 'yes'
    write (*, '(a)', advance=trim(mode)) 'end'
    call put('x', .false.)
    call put('y', .true.)
contains
    subroutine put(s, last)
        character(*), intent(in) :: s
        logical, intent(in) :: last
        write (*, '(a)', advance=merge('yes', 'no ', last)) s
    end subroutine put
end program t11
