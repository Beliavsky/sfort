! PRESENT of OPTIONAL CLASS dummies and of OPTIONAL pointers to a derived
! type (which are passed as handles).
module m
  implicit none
  type t
    integer :: n = 0
  end type
contains
  subroutine s(a, b)
    class(t), optional :: a
    type(t), pointer, optional :: b
    print *, present(a), present(b)
    if (present(a)) print *, a%n
    if (present(b)) print *, b%n
  end subroutine
end module
program p
  use m
  implicit none
  type(t) :: x
  type(t), pointer :: q
  x%n = 3
  allocate(q)
  q%n = 4
  call s(x, q)
  call s()
  call s(b=q)
end program
