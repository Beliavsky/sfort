module adder
implicit none
contains
pure integer function add(i, j)
   integer, intent(in) :: i, j
   add = i + j
end function add
end module adder
