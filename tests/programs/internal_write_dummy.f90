! A WRITE to an internal file that is a dummy argument (without INTENT)
! changes it: the actual argument gets the text (sfort passed it in only).
program internal_write_dummy
    implicit none
    character(len=8) :: str, list(2)
    str = 'none'
    list = 'none'
    call label(str, 42)
    call labels(list)
    print *, '[', str, '] [', list(1), '] [', list(2), ']'
end program internal_write_dummy

subroutine label(s, n)
    character(len=*) :: s
    integer :: n
    write (s, '(i8)') n
end subroutine label

subroutine labels(t)
    character(len=8) :: t(2)
    write (t, '(a)') 'one', 'two'
end subroutine labels
! EMIT-LACKS: character(len=*), intent(in) :: s
