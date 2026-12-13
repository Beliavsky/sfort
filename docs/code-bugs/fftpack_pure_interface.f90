! fftpack (commit 0fffe7c), src/fftpack.f90: the module's interface bodies
! declare zffti, zfftf, ..., dsint (16 procedures) PURE, but their
! definitions (src/zffti.f90, ...) are not pure, and calling them from the
! pure functions of the module (fftpack_dct.f90: dct_rk calls dcosqi) relies
! on it. An interface body may leave out PURE, but not give it to a
! procedure that is not pure (F2018 15.4.3.2). gfortran compiles each file
! separately and does not see it. The interfaces also give COMPLEX c(*)
! where the definitions have REAL, and INTENT(IN) wsave where they have
! INTENT(INOUT).
module m
  interface
    pure subroutine dcosqi(n, wsave)
      integer, intent(in) :: n
      real, intent(out) :: wsave(*)
    end subroutine dcosqi
  end interface
end module m
subroutine dcosqi(n, wsave)
  integer, intent(in) :: n
  real, intent(out) :: wsave(*)
  wsave(1:n) = 0
end subroutine dcosqi
program fftpack_pure_interface
  use m
  real :: w(4)
  call dcosqi(4, w)
  print *, w
end program fftpack_pure_interface
