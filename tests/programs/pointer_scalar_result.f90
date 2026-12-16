! Functions with scalar POINTER results of intrinsic type: p => f(...)
! associates p with the target the function points to (an element of a
! module array, a module variable, an element of an actual argument, a
! deferred-length CHARACTER variable), so assigning through p changes it;
! a reference elsewhere is the target's value; a null result;
! ASSOCIATED(f(...)); a recursive function; a call in an argument of
! another.
module pointer_scalar_result_m
  implicit none
  real, target :: table(4) = [1., 2., 3., 4.]
  character(len=:), allocatable, target :: word
  integer, target :: count = 7
  integer, target :: depth_store(5) = 0
contains
  function elem(i) result(p)
    integer, intent(in) :: i
    real, pointer :: p
    p => table(i)
  end function
  function counter() result(p)
    integer, pointer :: p
    p => count
  end function
  function word_ptr() result(p)
    character(len=:), pointer :: p
    p => word
  end function
  function fixed_ptr() result(p)
    character(len=3), pointer :: p
    allocate (p)
    p = 'xyz'
  end function
  function none() result(p)
    real, pointer :: p
    nullify (p)
  end function
  function biggest(x) result(p)
    real, target, intent(in) :: x(:)
    real, pointer :: p
    p => x(maxloc(x, 1))
  end function
  recursive function deep(n) result(p)
    integer, intent(in) :: n
    integer, pointer :: p
    if (n == 1) then
      p => depth_store(1)
    else
      p => deep(n - 1)
    end if
  end function
end module

program pointer_scalar_result
  use pointer_scalar_result_m
  implicit none
  real, pointer :: q
  integer, pointer :: ip
  character(len=:), pointer :: cp
  character(len=3), pointer :: fp
  real, target :: v(3) = [3., 9., 5.]
  q => elem(3)
  q = 30.
  print *, table
  print *, elem(2) + 1., 2*counter()
  ip => counter()
  ip = ip + 1
  print *, count, counter()
  word = 'cat'
  cp => word_ptr()
  print *, cp == 'cat', len(cp), '[', word_ptr(), ']', len(word_ptr())
  fp => fixed_ptr()
  print *, fp, len(fixed_ptr())
  deallocate (fp)
  q => none()
  print *, associated(q), associated(none()), associated(elem(1))
  q => biggest(v)
  q = -1.
  print *, v, elem(int(elem(2)))
  ip => deep(4)
  ip = 99
  print *, depth_store
end program
