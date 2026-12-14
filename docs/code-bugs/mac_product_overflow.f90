! MAC (commit c650492), src/MAC.F90:133, in specify_char (and the other
! specify procedures): to detect that the product of the extents overflows,
! it compares real(product(self%dimension_specifier), wp) with the product
! computed in REAL, so it relies on PRODUCT wrapping around. A Fortran
! INTEGER operation whose result is outside the kind's range is not defined.
! gfortran wraps (and with -ftrapv stops); sfort stops with "INTEGER
! overflow" (with -fwrapv it wraps, as gfortran does, and the program's
! check reports the overflow).
program mac_product_overflow
  implicit none
  integer :: d(5)
  d = 75
  if (abs(product(real(d, kind(1d0))) - real(product(d), kind(1d0))) > epsilon(1d0)) then
    print *, 'overflow detected'
  end if
end program mac_product_overflow
