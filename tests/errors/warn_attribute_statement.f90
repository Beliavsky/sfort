! -Wattribute-statement: an attribute given by a statement of its own to an
! entity with a type declaration, before or after the statement. Not
! reported: INTRINSIC, SAVE with no list, and entities typed implicitly
! (y, z), which have no type declaration to give the attribute.
module was_m
  implicit none
  real :: table(3)
  target :: table
contains
  subroutine s(a, b, c, y)
    integer :: a
    integer, intent(in), optional :: b
    integer, intent(in) :: c
    real :: y
    intent(in) :: a
    optional :: c
    print *, a, present(b), present(c)
  end subroutine s
end module was_m

subroutine old(n, z)
  integer n
  parameter (m = 2)
  dimension z(n)
  save
  intrinsic sqrt
  z = sqrt(real(m))
end subroutine old

program warn_attribute_statement
  use was_m
  implicit none
  integer :: n
  real :: x
  allocatable :: x(:)
  parameter (n = 3)
  allocate (x(n))
  call s(1, c=2, y=0.0)
end program warn_attribute_statement
! SFORT-OPTIONS: -Wattribute-statement --implicit-typing
! EXPECT-EXIT: 0
! EXPECT-STDERR: warn_attribute_statement.f90:8:13: warning: TARGET statement for "table", declared at line 7: give the attribute in its type declaration [-Wattribute-statement]
! EXPECT-STDERR: warn_attribute_statement.f90:15:19: warning: INTENT statement for "a", declared at line 11: give the attribute in its type declaration [-Wattribute-statement]
! EXPECT-STDERR: warn_attribute_statement.f90:16:17: warning: OPTIONAL statement for "c", declared at line 13: give the attribute in its type declaration [-Wattribute-statement]
! EXPECT-STDERR: warn_attribute_statement.f90:35:18: warning: ALLOCATABLE statement for "x", declared at line 34: give the attribute in its type declaration [-Wattribute-statement]
! EXPECT-STDERR: warn_attribute_statement.f90:36:14: warning: PARAMETER statement for "n", declared at line 33: give the attribute in its type declaration [-Wattribute-statement]
