subroutine hello(n)
    integer, intent(in) :: n
    print *, 'hello', n
end subroutine hello
integer function twice(n)
    integer, intent(in) :: n
    twice = 2 * n
end function twice
program p
    implicit none (type, external)
    integer, external :: twice
    call hello(twice(3))
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_none_external_undeclared.f90:12:5: error: subroutine "hello" is not explicitly declared; IMPLICIT NONE (EXTERNAL) requires an EXTERNAL statement or attribute, or an interface block
