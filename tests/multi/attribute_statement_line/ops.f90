! The first file, so that the lines of main.f90 do not start at 1 in the
! joined source: a message quoting a line of main.f90 ("declared at line
! 5") must give its line in main.f90.
module ops
    implicit none
contains
    integer function twice(a)
        integer, intent(in) :: a
        twice = 2*a
    end function twice
end module ops
