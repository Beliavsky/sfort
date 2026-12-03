integer function twice(n)
    integer, intent(in) :: n
    twice = 2 * n
end function twice
program p
    implicit none (type, external)
    integer :: twice
    print *, twice(3)
end program p
