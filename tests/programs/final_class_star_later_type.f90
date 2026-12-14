! A CLASS(*) component deallocated in a module compiled before the type of
! its value, whose FINAL subroutine runs (as flist's list holds values of a
! type its user defines): the subroutine is found by the dynamic type at
! run time.
module final_class_star_later_type_store
implicit none
type :: slot_t
  class(*), pointer :: value => null()
end type
contains
subroutine put(s, v)
  type(slot_t), intent(inout) :: s
  class(*), intent(in) :: v
  if (associated(s%value)) deallocate (s%value)
  allocate (s%value, source=v)
end subroutine
subroutine clear(s)
  type(slot_t), intent(inout) :: s
  if (associated(s%value)) deallocate (s%value)
end subroutine
end module
module final_class_star_later_type_items
implicit none
type :: item_t
  character(len=8) :: name = ''
contains
  final :: fin_item
end type
contains
subroutine fin_item(it)
  type(item_t), intent(inout) :: it
  print *, 'fin_item ', it%name
end subroutine
end module
program final_class_star_later_type
use final_class_star_later_type_store
use final_class_star_later_type_items
implicit none
type(slot_t) :: s
call put(s, item_t('first'))
call put(s, item_t('second'))
call put(s, 3.5)
call put(s, item_t('third'))
call clear(s)
print *, 'end'
end program final_class_star_later_type
