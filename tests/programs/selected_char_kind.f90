! SELECTED_CHAR_KIND: in constant expressions (as M_orderpack names the
! default kind, for CHARACTER(KIND=...) declarations) and at run time, with
! case and trailing blanks ignored.
program selected_char_kind_test
  implicit none
  integer, parameter :: f_char = selected_char_kind("DEFAULT")
  integer, parameter :: ascii = selected_char_kind('ascii')
  character(kind=f_char, len=5) :: s = 'hello'
  character(len=12) :: names(4) = [character(len=12) :: 'Default', 'ASCII  ', 'iso_10646', 'EBCDIC']
  integer :: i
  print *, f_char, ascii, kind(s), s
  do i = 1, size(names)
    print *, trim(names(i)), selected_char_kind(names(i))
  end do
  print *, show(s)
contains
  function show(x) result(n)
    character(kind=selected_char_kind('default'), len=*), intent(in) :: x
    integer :: n
    n = len(x)
  end function
end program
