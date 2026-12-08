module text_lib
implicit none
contains
integer function count_blanks(s)
   integer :: i
   character(*), intent(in) :: s
   count_blanks = count([(s(i:i) == ' ', i = 1, len(s))])
end function count_blanks
end module text_lib
