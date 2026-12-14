! Namelist input of a whole structure, dot=10,20,"green": values for its
! components in order (M_CLI2's demo11), from an internal file that is a
! CHARACTER array; fewer values leave the rest unchanged.
program namelist_input_structure
  implicit none
  type point
    integer :: x = 0
    integer :: y = 0
    character(len=20) :: color = 'red'
  end type point
  type(point) :: dot
  integer :: n = 1
  namelist /nml_dot/ dot, n
  character(len=80) :: readme(3)
  character(len=80) :: one
  readme = [character(len=80) :: '&nml_dot', 'dot=10,20,"green" ,', '/']
  read (readme, nml=nml_dot)
  write (*, *) dot%x, dot%y, dot%color, n
  one = '&nml_dot dot=3, n=9 /'
  read (one, nml=nml_dot)
  write (*, *) dot%x, dot%y, dot%color, n
  one = '&nml_dot dot%y=7, dot%color="blue" /'
  read (one, nml=nml_dot)
  write (*, nml=nml_dot)
end program namelist_input_structure
