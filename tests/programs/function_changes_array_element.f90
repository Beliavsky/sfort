! A function that passes an element of its dummy array to a function that
! changes it (as RAN1F of John Burkardt's pink_noise passes U(I) to RANH):
! the change reaches the caller's array.
program function_changes_array_element
  implicit none
  double precision :: u(2) = [1.0d0, 2.0d0], w(2) = [1.0d0, 2.0d0], s, t
  integer :: q(2) = [0, 0]
  s = outer(2, u, q)
  print *, s, u, q
  t = bump(w(1), q(1))
  print *, t, w, q
contains
  double precision function outer(b, u, q)
    integer b
    double precision u(b)
    integer q(b)
    integer i
    outer = 0
    do i = 1, b
      outer = outer + bump(u(i), q(i))
    end do
  end function outer
  double precision function bump(v, k)
    double precision v
    integer k
    bump = v
    v = v + 10
    k = k + 1
  end function bump
end program function_changes_array_element
