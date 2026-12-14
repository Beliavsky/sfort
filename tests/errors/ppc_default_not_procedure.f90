! The default of a procedure pointer component must be a procedure.
module m
  abstract interface
    integer function f(x)
      integer, intent(in) :: x
    end function f
  end interface
  type :: t
    procedure(f), nopass, pointer :: h => nothere
  end type t
end module m
program ppc_default_not_procedure
  use m
  type(t) :: a
end program ppc_default_not_procedure
! EXPECT-EXIT: 1
! EXPECT-STDERR: ppc_default_not_procedure.f90:9:43: error: "nothere" is not a procedure
