! Arrays of derived type passed to CLASS(*) array dummies (whole arrays of
! rank 1): SELECT TYPE with TYPE IS and CLASS IS of derived types (changes
! reach the actual argument), elements passed to CLASS(*) scalar dummies
! (and copied back), SIZE and STORAGE_SIZE, and the array passed on.
module class_star_array_derived_m
  implicit none
  type :: point
    real :: x = 0, y = 0
  end type
  type, extends(point) :: point3
    real :: z = 0
  end type
  type :: tag
    character(len=4) :: name = '????'
    integer :: n = 0
  end type
contains
  subroutine describe(v)
    class(*), intent(in) :: v(:)
    integer :: i
    write (*, '(a,i0,a,i0)', advance='no') 'size ', size(v), ' bits ', storage_size(v)
    select type (v)
    type is (integer)
      print *, ' integers', v
    type is (point)
      print *, ' points', (v(i)%x, i = 1, size(v)), v(size(v))%y
    class is (point)
      print *, ' a point extension'
    type is (tag)
      print *, ' tags ', (v(1)%name), (v(i)%n, i = 1, size(v))
    class default
      print *, ' something else'
    end select
  end subroutine
  subroutine shift(v, dx)
    class(*), intent(inout) :: v(:)
    real, intent(in) :: dx
    integer :: i
    select type (v)
    type is (point)
      do i = 1, size(v)
        v(i)%x = v(i)%x + dx
      end do
    end select
    call one(v(1))
  end subroutine
  subroutine one(e)
    class(*), intent(inout) :: e
    select type (e)
    type is (point)
      e%y = -1
    end select
  end subroutine
  subroutine pass_on(v)
    class(*), intent(in) :: v(:)
    call describe(v)
  end subroutine
end module

program class_star_array_derived
  use class_star_array_derived_m
  implicit none
  type(point) :: p(3)
  type(point3) :: q(2)
  type(tag) :: t(2)
  p = [point(1, 2), point(3, 4), point(5, 6)]
  call describe(p)
  call describe([1, 2, 3])
  call describe(q)
  t(2)%n = 7
  call describe(t)
  call shift(p, 10.0)
  print *, p
  call pass_on(t)
end program
