! NOPASS bindings called through a CLASS object run the procedure of the
! object's dynamic type, though the object is not passed: DEFERRED ones
! (smart-pointers' test_t), overridden ones, functions and subroutines.
module shapes
  implicit none
  type, abstract :: shape_t
  contains
    procedure(name_iface), nopass, deferred :: name
    procedure, nopass :: sides
    procedure, nopass :: show
    procedure :: report
  end type
  abstract interface
    pure function name_iface() result(s)
      character(len=:), allocatable :: s
    end function
  end interface
  type, extends(shape_t) :: square_t
  contains
    procedure, nopass :: name => square_name
    procedure, nopass :: sides => square_sides
  end type
  type, extends(square_t) :: cube_t
  contains
    procedure, nopass :: name => cube_name
    procedure, nopass :: show => cube_show
  end type
contains
  integer function sides(k)
    integer, intent(in) :: k
    sides = -k
  end function
  subroutine show(x, y)
    integer, intent(in) :: x
    integer, intent(out) :: y
    y = x + 1
    print '(a,i0)', 'show ', x
  end subroutine
  subroutine cube_show(x, y)
    integer, intent(in) :: x
    integer, intent(out) :: y
    y = 10*x
    print '(a,i0)', 'cube_show ', x
  end subroutine
  pure function square_name() result(s)
    character(len=:), allocatable :: s
    s = 'square'
  end function
  pure function cube_name() result(s)
    character(len=:), allocatable :: s
    s = 'cube'
  end function
  integer function square_sides(k)
    integer, intent(in) :: k
    square_sides = 4*k
  end function
  subroutine report(self)
    class(shape_t), intent(in) :: self
    integer :: y
    print '(a,a,i0)', self%name(), ' ', self%sides(2)
    call self%show(3, y)
    print '(i0)', y
  end subroutine
end module

program p
  use shapes
  implicit none
  class(shape_t), allocatable :: a
  type(square_t) :: s
  type(cube_t) :: c
  integer :: y
  call s%report()
  call c%report()
  allocate (cube_t :: a)
  print '(a,1x,i0)', a%name(), a%sides(5)
  call a%show(7, y)
  print '(i0)', y
  deallocate (a)
  allocate (square_t :: a)
  print '(a,1x,i0)', a%name(), a%sides(5)
  call a%show(7, y)
  print '(i0)', y
  print '(a)', c%name()
end program
