! Names of gfortran's extensions (AND, EXIT, RAND, LNBLNK) given to the
! program's own procedures and variables are those, not the extensions.
module gnu_names_own_m
  implicit none
contains
  integer function and(a, b)
    integer, intent(in) :: a, b
    and = a + b
  end function
  subroutine exit(code)
    integer, intent(in) :: code
    print *, 'own exit', code
  end subroutine
end module gnu_names_own_m
program gnu_names_own
  use gnu_names_own_m
  implicit none
  real :: rand(3) = [1., 2., 3.]
  integer :: lnblnk
  lnblnk = 5
  print *, and(2, 3), rand(2), lnblnk
  call exit(7)
  print *, 'after'
end program gnu_names_own
