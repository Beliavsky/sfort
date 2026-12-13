! Substrings s(i:j) and a(k)(i:j) as actual arguments of dummies that change
! them (INTENT(INOUT), INTENT(OUT), without INTENT, fixed-length, TARGET, a
! function's): copied back into the substring, whose range is the one
! when the call starts. Also components of structures and deferred-length
! variables.
module msb
  implicit none
  type :: rec
    character(6) :: s = 'abcdef'
  end type
contains
  subroutine up(c)
    character(*) :: c
    c = 'ZZ'
  end subroutine
  subroutine upio(c)
    character(*), intent(inout) :: c
    c(1:1) = '#'
  end subroutine
  subroutine upout(c)
    character(*), intent(out) :: c
    c = repeat('*', len(c))
  end subroutine
  subroutine look(c)
    character(*) :: c
    print *, '[', c, ']', len(c)
  end subroutine
  subroutine fixed(c)
    character(2) :: c
    c = 'QQ'
  end subroutine
  subroutine tgt(c)
    character(*), target :: c
    character(:), pointer :: p
    p => c
    p = 'TT'
  end subroutine
  subroutine moves(c, i)
    character(*), intent(inout) :: c
    integer, intent(inout) :: i
    c = 'MM'
    i = 1
  end subroutine
  integer function f(c)
    character(*) :: c
    c = 'FF'
    f = len(c)
  end function
end module
program sb
  use msb
  implicit none
  character(8) :: w = 'abcdefgh', ws(2) = ['uvwxyzab', 'ghijklmn']
  character(:), allocatable :: d
  type(rec) :: r, rs(2)
  integer :: i, n
  call up(w(2:3)); print *, w
  call upio(w(5:)); print *, w
  call upout(w(:2)); print *, w
  call look(w(3:5)); print *, w
  call fixed(w(7:8)); print *, w
  call tgt(w(4:5)); print *, w
  call up(ws(2)(3:4)); print *, ws
  call upio(ws(1)(8:8)); print *, ws
  d = 'hello world'
  call up(d(7:8)); print *, d
  call up(r%s(1:2)); print *, r%s
  call upout(rs(2)%s(4:6)); print *, rs(1)%s, ' ', rs(2)%s
  i = 3
  call moves(w(i:i+1), i); print *, w, i
  n = f(w(1:4)); print *, w, n
  do i = 1, 2
    call up(ws(i)(i:i+1))
  end do
  print *, ws
end program
