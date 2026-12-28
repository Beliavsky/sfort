! SLATEC's quick check DBSPCK (dbspck.f:375) tests DPPVAL's error
! handling with LXI = W(1) = 11, the number of data points, where the
! piecewise polynomial in C(4,10) has 10 pieces. In the case meant to
! succeed (I = 4), DPPVAL reads C(J,11), past the array; only the error
! count is checked, so the value is not used. An element past those of the
! actual argument may not be referenced (F2018 15.5.2.11).
program slatec_dbspck_lxi
  implicit none
  double precision :: c(4, 10), ppval
  c = 1
  print *, ppval(4, c, 11, 4, 11)
end program slatec_dbspck_lxi
double precision function ppval(ldc, c, lxi, k, i)
  implicit none
  integer ldc, lxi, k, i, j
  double precision c(ldc, *)
  ppval = 0
  do j = k, 1, -1
    ppval = ppval + c(j, min(i, lxi))
  end do
end function ppval
