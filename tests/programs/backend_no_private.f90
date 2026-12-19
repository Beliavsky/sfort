! SFORT-OPTIONS: --no-private
! --no-private: modules are left PUBLIC by default (backend_private.f90
! shows the default).
module backend_no_private_m
  implicit none
  integer :: count = 0
contains
  subroutine bump()
    count = count + 1
  end subroutine bump
end module backend_no_private_m
program backend_no_private
  use backend_no_private_m
  implicit none
  call bump()
  print *, count
end program backend_no_private
! EMIT-LACKS: public ::
