! A component of an INTENT(IN) dummy passed to an ALLOCATABLE dummy without
! INTENT that the procedure does not change (as M_list's dict_delete passes
! self%key to locate).
module intent_in_to_allocatable_dummy_m
  implicit none
  type dict
    character(len=:), allocatable :: key(:)
  end type
contains
  subroutine locate(list, value, place)
    character(len=:), allocatable :: list(:)
    character(len=*), intent(in) :: value
    integer, intent(out) :: place
    integer :: i
    place = 0
    do i = 1, size(list)
      if (list(i) == value) place = i
    end do
  end subroutine
  subroutine find(self, key)
    type(dict), intent(in) :: self
    character(len=*), intent(in) :: key
    integer :: place
    call locate(self%key, key, place)
    print *, key, place
  end subroutine
end module

program intent_in_to_allocatable_dummy
  use intent_in_to_allocatable_dummy_m
  implicit none
  type(dict) :: d
  d%key = [character(len=3) :: 'ann', 'bob', 'cy']
  call find(d, 'bob')
  call find(d, 'dan')
end program
