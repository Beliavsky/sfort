! Views: a CLASS pointer to a component (dispatch, SELECT TYPE), ASSOCIATED
! of two views of one target, a pointer to a parent component, ALLOCATE
! with SOURCE= a view, and POINTER components pointing to components of
! objects of a heap while the heap grows.
module vm2
  implicit none
  type :: base_t
    integer :: k = 1
  contains
    procedure :: describe => base_describe
  end type
  type, extends(base_t) :: ext_t
    real :: r = 2.0
  contains
    procedure :: describe => ext_describe
  end type
  type :: holder_t
    type(ext_t) :: e
    type(base_t) :: b
  end type
  type :: cell_t
    integer :: id = 0
    type(base_t) :: inner
    type(cell_t), pointer :: next => null()
    type(base_t), pointer :: link => null()
  end type
contains
  subroutine base_describe(self)
    class(base_t), intent(in) :: self
    print '(a,i0)', 'base ', self%k
  end subroutine
  subroutine ext_describe(self)
    class(ext_t), intent(in) :: self
    print '(a,i0,1x,f4.1)', 'ext ', self%k, self%r
  end subroutine
end module
program p
  use vm2
  implicit none
  type(holder_t), target :: h
  class(base_t), pointer :: c
  type(base_t), pointer :: b1, b2
  class(base_t), allocatable :: copy
  type(cell_t), pointer :: first, cur
  integer :: i
  c => h%e
  call c%describe()
  select type (c)
  type is (ext_t)
    c%r = 3.5
  end select
  call h%e%describe()
  c => h%b
  call c%describe()
  b1 => h%b
  b2 => h%b
  print *, associated(b1, b2), associated(b1)
  b2 => h%e%base_t
  print *, associated(b1, b2)
  b2%k = 42
  print *, h%e%k
  allocate (copy, source=c)
  h%b%k = 7
  call copy%describe()
  call c%describe()
  ! Views into objects of a heap, which grows.
  allocate (first)
  first%id = 1
  first%inner%k = 100
  first%link => first%inner
  cur => first
  do i = 2, 200
    allocate (cur%next)
    cur => cur%next
    cur%id = i
    cur%inner%k = 100 + i
    cur%link => cur%inner
  end do
  cur => first
  do i = 1, 200
    if (cur%link%k /= 100 + i) print *, 'wrong', i, cur%link%k
    cur%link%k = -cur%link%k
    cur => cur%next
  end do
  print *, first%inner%k, first%next%next%inner%k
end program
