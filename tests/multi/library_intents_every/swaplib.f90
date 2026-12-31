! A library written alone with --intents=every: a dummy changed only
! sometimes is INTENT(INOUT) though its users' calls are not seen, and one
! given its value by an internal WRITE is INTENT(OUT).
subroutine copy_one(res, x, y)
    implicit none
    character(len=*), intent(in) :: res
    real :: x, y
    if (res == 'x') then
        x = y
    else if (res == 'y') then
        y = x
    end if
end subroutine copy_one

subroutine stamp(n, string)
    implicit none
    integer, intent(in) :: n
    character(len=*) :: string
    write (string, '(a, i0)') 'item ', n
end subroutine stamp
