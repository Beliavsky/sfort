! TYPE(intrinsic-type-spec) as the type of a function in its prefix (F2008),
! as in a declaration (Fujitsu 0055).
module type_intrinsic_function_m
  implicit none
contains
  type(integer) function f()
    f = 1
  end function f
  type(real(8)) function g(x)
    real(8), intent(in) :: x
    g = 2*x
  end function g
  type(character(3)) function h()
    h = 'abc'
  end function h
  pure type(logical) function t()
    t = .true.
  end function t
end module type_intrinsic_function_m

program type_intrinsic_function
  use type_intrinsic_function_m
  implicit none
  print *, f(), g(1.25d0), h(), t(), kind(g(1d0))
end program type_intrinsic_function
