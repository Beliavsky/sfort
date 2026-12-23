! COMPLEX(16) in procedures (elemental too), ALLOCATABLE arrays, array
! intrinsics, mixed kinds, internal I/O, CLASS(*) and inquiries.
module complex16_procs_m
implicit none
contains
  function f(x, n) result(r)
    complex(16), intent(in) :: x(:)
    integer, intent(in) :: n
    complex(16) :: r(n)
    r = x(1:n)*2
  end function
  subroutine s(z)
    complex(kind=16), intent(inout) :: z
    z = z + (1, 1)
  end subroutine
  elemental complex(16) function sq(x)
    complex(16), intent(in) :: x
    sq = x*x
  end function
end module
program complex16_procs
use complex16_procs_m
implicit none
complex(16), allocatable :: a(:), m2(:, :)
complex(16), parameter :: tab(3) = [(1.0_16, 0.0_16), (0.0_16, 1.0_16), (2.0_16, -1.0_16)]
complex(16) :: z, w(2)
complex(8) :: c8(3)
real(16) :: q
character(200) :: line
class(*), allocatable :: u
allocate (a(3))
a = tab
print *, f(a, 2), sq(a(2:3))
z = (2, 3)
call s(z)
print *, z, exp(a(1)), sum(a, mask=real(a) > 0), any(a == tab), all(a /= z)
m2 = reshape([a, a], [3, 2])
print *, matmul(transpose(m2), m2), sum(m2, dim=1), product(m2, dim=2)
c8 = a
a = c8 * 2.5_16
print *, a, c8
q = 2
print *, q*z, z/q, z**2, z**q, z**z, cmplx(q, q, 16), cmplx(1.5d0, kind=16)
w = [z, conjg(z)]
print *, merge(w, w*2, [.true., .false.]), spread(z, 1, 2), pack(a, [.true., .false., .true.])
write (line, *) z
print *, trim(line)
read (line, *) w(1)
print *, w(1)
write (line, '(4f10.3)') a(1:2)
print *, trim(line)
read (line, '(4f10.3)') w
print *, w
u = z
select type (u)
type is (complex(16)); print *, 'c16', u
type is (complex(8)); print *, 'c8'
end select
print *, storage_size(z), size(transfer(z, [1_8])), precision(z), range(z), kind(cmplx(1, 2, kind=16))
end program complex16_procs
