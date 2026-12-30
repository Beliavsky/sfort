! SFORT-OPTIONS: --rename-intrinsic-names
! --rename-intrinsic-names: a variable or named constant with the name of
! an intrinsic function, which hides it, renamed with "_" after it (also
! where an internal procedure uses its host's); not one that a READ's
! SIZE= specifier could be taken for (NREAD keeps SIZE, and so does the
! program, whose text, with its internal procedures, has SIZE=).
program backend_rename_intrinsics
  implicit none
  real :: sum, x(3) = [1.0, 2.0, 3.0]
  integer :: index, i, size
  character(len=20) :: line = 'hello'
  sum = 0
  do i = 1, 3
    sum = sum + x(i)
  end do
  index = 2
  size = 4
  print *, sum, index, size, total(x), scan_it(line), nread()
contains
  integer function nread()
    integer :: size, u
    character(len=10) :: buf
    open (newunit=u, status='scratch')
    write (u, '(a)') 'abc'
    rewind (u)
    read (u, '(a)', advance='no', size=size, eor=10) buf
10  nread = size
    close (u)
  end function nread
  real function total(v)
    real, intent(in) :: v(:)
    real :: max
    max = maxval(v)
    total = sum + max
  end function total
  integer function scan_it(s)
    character(len=*), intent(in) :: s
    integer :: len_trim_
    len_trim_ = 0
    scan_it = len_trim(s) + len_trim_
  end function scan_it
end program backend_rename_intrinsics
! EMIT-CONTAINS: real :: sum_
! EMIT-CONTAINS: real, parameter :: x(3) = [1.0, 2.0, 3.0]
! EMIT-CONTAINS: integer :: index_, i, size
! EMIT-CONTAINS: total_res = sum_ + max_
! EMIT-CONTAINS: integer :: len_trim_
! EMIT-CONTAINS: size=size
