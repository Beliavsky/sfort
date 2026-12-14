! Components of a structure named constant in the values of other named
! constants (as M_fixedform's bootstrap fpm.F90 has, toml_escape%tabulator),
! in a module and in a program.
module struct_constant_components_m
  implicit none
  type :: enum_escape
    character(len=1) :: tabulator = achar(9)
    integer :: n = 3
  end type enum_escape
  type(enum_escape), parameter :: toml_escape = enum_escape()
  character(len=*), parameter :: ws = ' '//toml_escape%tabulator
  integer, parameter :: m = toml_escape%n + 1
end module struct_constant_components_m

program struct_constant_components
  use struct_constant_components_m
  implicit none
  type :: pt
    integer :: x, y
  end type pt
  type(pt), parameter :: p = pt(4, 5)
  integer, parameter :: area = p%x*p%y
  integer :: a(p%y)
  print *, len(ws), iachar(ws(2:2)), m, area, size(a)
end program struct_constant_components
