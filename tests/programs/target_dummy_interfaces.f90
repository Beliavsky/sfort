! Scalar TARGET dummies (see target_dummy) through procedure pointers, dummy
! procedures and an interface block for an external subroutine.
module m4
  implicit none
  integer, pointer :: gp => null()
  abstract interface
    subroutine keeper(x)
      integer, target :: x
    end subroutine
  end interface
contains
  subroutine keep(x)
    integer, target :: x
    gp => x
  end subroutine
  subroutine apply(f, y)
    procedure(keeper) :: f
    integer, target :: y
    call f(y)
  end subroutine
end module
subroutine ext(x)
  use m4, only: gp
  integer, target :: x
  gp => x
end subroutine
program t4
  use m4
  implicit none
  interface
    subroutine ext(x)
      integer, target :: x
    end subroutine
  end interface
  procedure(keeper), pointer :: pp
  integer, target :: a = 1, b = 2, c = 3
  pp => keep
  call pp(a)
  gp = 10
  call apply(keep, b)
  gp = 20
  call ext(c)
  gp = 30
  print *, a, b, c
end program
