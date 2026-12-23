! The backend gives each attribute that a statement of its own gives
! (OPTIONAL, INTENT, DIMENSION, ALLOCATABLE, PARAMETER, TARGET, SAVE) in the
! entity's type declaration.
module bas_m
  implicit none
  real :: table(3) = [1.0, 2.0, 3.0]
  target :: table
contains
  subroutine show(a, b, c)
    integer :: a
    integer, optional :: b
    integer :: c
    intent(in) :: a, b, c
    optional :: c
    print *, a, present(b), present(c), sum(table)
  end subroutine show
end module bas_m

program backend_attribute_statements
  use bas_m
  implicit none
  integer :: n, k
  real :: x
  allocatable :: x(:)
  dimension :: k(2)
  save :: k
  parameter (n = 3)
  allocate (x(n))
  k = [4, 5]
  x = 1.5
  call show(1, c=2)
  print *, n, k, x
end program backend_attribute_statements
! EMIT-CONTAINS: real, target :: table(3)
! EMIT-CONTAINS: integer, intent(in), optional :: b, c
! EMIT-CONTAINS: integer, intent(in) :: a
! EMIT-CONTAINS: real, allocatable :: x(:)
! EMIT-CONTAINS: integer, parameter :: n = 3
! EMIT-LACKS: optional :: c
! EMIT-LACKS: real :: x
