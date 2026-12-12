! A derived-type dummy argument without INTENT, changed by the procedure,
! is copied back to the actual argument; the procedure's body is compiled
! before the call, which once hid the change (a leaf x%v of the dummy).
module derived_dummy_no_intent_m
  implicit none
  type :: t
    integer :: v = 0
    real :: w
  end type
contains
  subroutine set_t(x, n)
    type(t) :: x
    integer, intent(in) :: n
    x%v = n
    x%w = 0.5*n
  end subroutine
  subroutine bump(x)
    type(t) :: x
    call set_t(x, x%v + 1)
  end subroutine
  integer function twice(x)
    type(t) :: x
    x%v = 2*x%v
    twice = x%v
  end function
  subroutine look(x, n)
    type(t) :: x
    integer, intent(out) :: n
    n = x%v
  end subroutine
end module

subroutine external_user
  use derived_dummy_no_intent_m
  implicit none
  type(t) :: a
  integer :: n
  call set_t(a, 4)
  print *, a%v, a%w
  call bump(a)
  print *, a%v, a%w
  print *, twice(a), a%v
  call look(a, n)
  print *, n
end subroutine

program derived_dummy_no_intent
  use derived_dummy_no_intent_m
  implicit none
  type(t) :: b
  call external_user
  b%w = 1.0
  call set_t(b, -3)
  print *, b%v, b%w
end program
