! SFORT-OPTIONS: --keep-common
! A SAVE statement without a list saves every local variable, but not the
! objects of a COMMON block, which may not have the SAVE attribute (the
! block is saved, F2018 8.5.16): the Fortran backend gives SAVE to n, not
! to itpv (Akima's IDPTIP, in Burkardt's bivar, has this form).
subroutine s ( k )
  implicit none
  integer k
  integer n
  integer itpv
  save
  common /idpi/ itpv
  data n / 0 /
  n = n + k
  itpv = n
end

program backend_save_common
  implicit none
  integer itpv
  common /idpi/ itpv
  call s ( 3 )
  call s ( 4 )
  print *, itpv
end
! EMIT-CONTAINS: integer, save :: n
! EMIT-CONTAINS: integer :: itpv
! EMIT-LACKS: integer, save :: n, itpv
