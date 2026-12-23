! A module that declares EXTERNAL a function defined later in the file, and
! calls it from a module procedure and through USE, renamed too (Fujitsu
! 0064): the module is compiled before the external procedures.
module module_external_later_m
  implicit none
  integer, external :: v
contains
  integer function twice(n)
    integer, intent(in) :: n
    twice = 2*v(n)
  end function twice
end module module_external_later_m

program module_external_later
  use module_external_later_m, only: twice, w => v
  implicit none
  print *, twice(5), w(7)
end program module_external_later

integer function v(n)
  implicit none
  integer, intent(in) :: n
  v = n + 1
end function v
