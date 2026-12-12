! A format given by a CHARACTER value stays in force while an output item
! calls a function whose own WRITE and READ have run-time formats (as
! M_CLI2's demos print with a named format).
program nested_io_runtime_format
  implicit none
  character(len=*), parameter :: all = '(*(g0))'
  character(len=20) :: outer
  outer = '(a,f6.2,a,i3)'
  print all, 'b ', f(), ' c ', 7
  print outer, 'x=', f(), ' n=', 42
  write (*, outer) 'y=', f() + 1, ' n=', 43
contains
  real function f()
    character(len=20) :: s, fw, fr
    fw = '(i5)'
    fr = '(f5.0)'
    write (s, fw) 12
    read (s, fr) f
  end function
end program
