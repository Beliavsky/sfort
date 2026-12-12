! M_io src/M_io.F90 (line 4304), in get_arg_character: when the command
! argument is blank, the result is set from the OPTIONAL argument DEFAULT
! without testing that it is present.
program m_io_absent_default
  implicit none
  print *, '[', get_arg(), ']'
contains
  function get_arg(default) result(arg)
    character(len=*), intent(in), optional :: default
    character(len=:), allocatable :: arg
    arg = ''
    if (arg == '') arg = default
  end function
end program
