! Assignments to consecutive elements of an array written as one
! assignment to the section: equal values as a(1:3) = 0, others as an
! array constructor, converted to the array's type and kind; runs of 2
! too, where they fit on a line (X, after a run the line's width ended).
! Not across a value that refers to the array (S), a comment (FL), or a
! later statement with a label something branches to (W).
program backend_element_runs
  implicit none
  integer :: imach(10), k
  double precision :: rmach(5), eps, xmin, xmax
  real :: s(4)
  logical :: fl(3)
  eps = 1d-16; xmin = 1d-300; xmax = 1d300
  imach(1) = 0
  imach(2) = 0
  imach(3) = 0
  rmach(1) = eps
  rmach(2) = xmin
  rmach(3) = xmax
  imach(4) = 2
  imach(5) = 53
  imach(6) = -1021
  rmach(4) = 1
  rmach(5) = imach(5)
  s(1) = 1.5
  s(2) = s(1)
  s(3) = 2
  s(4) = 3
  fl(1) = .true.
  fl(2) = .false.
  ! a comment
  fl(3) = .true.
  k = 7
  imach(7) = k
  imach(8) = k + 1
  imach(9) = k + 2
  imach(10) = k + 3
  print *, imach, rmach, s, fl
  call conv()
  call long_values()
end program backend_element_runs

subroutine long_values()
  implicit none
  double precision :: x(5)
  x(1) = 3.419821460249725d-04
  x(2) = 9.296593430187960d-03
  x(3) = 5.406214771755252d-02
  x(4) = 6.999994560568667d+00
  x(5) = 8.000000000000000d+00
  print *, x
end subroutine long_values

subroutine conv()
  implicit none
  double precision :: r(4), eps
  real :: w(3)
  integer :: n
  eps = 1d-16
  n = 5
  r(1) = 1
  r(2) = n
  r(3) = eps
  r(4) = 2.5
  w(1) = 1
  w(2) = 2
  if (n > 3) go to 10
  w(3) = 4
10 w(3) = 3
  print *, r, w
end subroutine conv
! EMIT-CONTAINS: imach(1:3) = 0
! EMIT-CONTAINS: rmach(1:3) = [eps, xmin, xmax]
! EMIT-CONTAINS: imach(4:6) = [2, 53, -1021]
! EMIT-CONTAINS: imach(7:10) = [k, k + 1, k + 2, k + 3]
! EMIT-CONTAINS: r(1:4) = [1.0_dp, real(n, kind=dp), eps, real(2.5, kind=dp)]
! EMIT-CONTAINS: s(2) = s(1)
! EMIT-CONTAINS: fl(1:2) = [.true., .false.]
! EMIT-CONTAINS: fl(3) = .true.
! EMIT-CONTAINS: w(1:2) = [1.0, 2.0]
! EMIT-LACKS: w(1:3)
! EMIT-CONTAINS: x(4:5) = [6.999994560568667_dp, 8.000000000000000_dp]
