! Structures (scalars and array elements) of a type with an ALLOCATABLE
! component passed to CLASS dummies: copied into an object of the heap,
! components included, and back after the call.
module m
  type t
    real, allocatable :: v(:)
    integer :: n = 0
  contains
    procedure :: total
    procedure :: push
  end type
contains
  real function total(this)
    class(t), intent(in) :: this
    total = 0
    if (allocated(this%v)) total = sum(this%v)
  end function
  subroutine push(this, x)
    class(t), intent(inout) :: this
    real, intent(in) :: x
    if (.not. allocated(this%v)) allocate(this%v(0))
    this%v = [this%v, x]
    this%n = this%n + 1
  end subroutine
end module
program p
  use m
  type(t) :: arr(3), s
  type(t), allocatable :: al(:)
  call arr(2)%push(1.5)
  call arr(2)%push(2.5)
  call s%push(4.0)
  print *, arr(2)%total(), arr(1)%total(), arr(2)%n, s%total()
  allocate(al(2))
  call al(1)%push(3.0)
  print *, al(1)%total(), al(2)%total()
end program
