! TRANSFER of a CLASS(*) value in CLASS DEFAULT (as yaftree hashes its
! keys): the bytes of the value it holds, by its dynamic type.
program transfer_class_star
use iso_fortran_env, only: int8
implicit none
call h(3); call h(34); call h(1.0); call h('abc'); call h(2.5d0)
contains
subroutine h(key)
  class(*), intent(in) :: key
  integer(int8), allocatable :: b(:)
  select type (key)
  type is (character(len=*))
    b = transfer(key, b)
  class default
    b = transfer(key, b)
  end select
  print *, size(b), b
end subroutine
end program transfer_class_star
