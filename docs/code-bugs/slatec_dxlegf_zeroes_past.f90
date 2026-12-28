! SLATEC's DXLEGF (dxlegf.f:139) zeroes L = MU2-MU1+NUDIFF+1 elements of
! its output arrays PQA and IPQA before it checks its arguments; test 5 of
! the quick check FCNQX2 (fcnqx2.f:325) passes deliberately wrong ones
! (MU2 = MU1+5 and NUDIFF = 5, both nonzero) with arrays of 10, so L = 11
! elements are written. An element past those of the actual argument may not
! be referenced (F2018 15.5.2.11, 9.5.3.1).
program slatec_dxlegf_zeroes_past
  implicit none
  double precision :: p(10)
  integer :: ip(10), ierror
  call legf(5, 10, 15, p, ip, ierror)
  print *, ierror
end program slatec_dxlegf_zeroes_past
subroutine legf(nudiff, mu1, mu2, pqa, ipqa, ierror)
  implicit none
  integer nudiff, mu1, mu2, ipqa(*), ierror, i, l
  double precision pqa(*)
  l = (mu2 - mu1) + nudiff + 1
  do i = 1, l
    pqa(i) = 0.d0
    ipqa(i) = 0
  end do
  ierror = 0
  if (nudiff /= 0 .and. mu2 /= mu1) ierror = 211
end subroutine legf
