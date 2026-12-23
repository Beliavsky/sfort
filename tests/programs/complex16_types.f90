! COMPLEX(16) components of derived types (default initialization, arrays,
! structure assignment) and COMPLEX(16) values in CLASS(*) scalars and arrays.
program complex16_types
  implicit none
  type :: t
    complex(16) :: z = (1.5_16, -0.5_16)
    complex(16) :: w(2)
  end type
  type(t) :: a, b(2)
  class(*), allocatable :: u, v(:)
  a%w = [(1, 2), (3, 4)]
  b = a
  b(2)%z = b(2)%z * 2
  print *, a%z, a%w
  print *, b(2)%z, sum(b(1)%w)
  u = (2.0_16, 3.0_16)
  select type (u)
  type is (complex(16)); print *, 'c16', u
  type is (complex(8)); print *, 'c8', u
  end select
  v = [(1.0_16, 1.0_16), (2.0_16, -2.0_16)]
  select type (v)
  type is (complex(16)); print *, 'c16 array', v, storage_size(v)
  end select
end program complex16_types
