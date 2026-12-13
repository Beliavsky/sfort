! CLASS(*) ALLOCATABLE and POINTER scalar dummies: INTENT(OUT) deallocates,
! ALLOCATE, DEALLOCATE and changes in the callee reach the actual (variables,
! components, components of heap objects); POINTER dummies associated in the
! callee; absent OPTIONAL ones; functions with such dummies.
module m
  type box
    class(*), allocatable :: d
    class(*), pointer :: p => null()
  end type
contains
  subroutine put(raw, v)
    class(*), allocatable, intent(out) :: raw
    class(*), intent(in) :: v
    if (allocated(raw)) stop 'not deallocated'
    allocate(raw, source=v)
  end subroutine
  subroutine bump(raw)
    class(*), allocatable, intent(inout) :: raw
    logical :: was_real
    was_real = .false.
    select type (raw)
    type is (integer)
      raw = raw + 1
    type is (real)
      was_real = .true.
    end select
    if (was_real) then
      deallocate(raw)
      allocate(raw, source='was real')
    end if
  end subroutine
  subroutine drop(raw)
    class(*), allocatable, intent(inout) :: raw
    if (allocated(raw)) deallocate(raw)
  end subroutine
  subroutine show(x)
    class(*), allocatable, intent(in) :: x
    if (.not. allocated(x)) then
      print *, 'unallocated'
      return
    end if
    select type (x)
    type is (integer)
      print *, 'int', x
    type is (real)
      print *, 'real', x
    type is (character(*))
      print *, 'char ', x
    class default
      print *, 'other'
    end select
  end subroutine
  subroutine point(p, b)
    class(*), pointer, intent(out) :: p
    type(box), intent(in), target :: b
    if (allocated(b%d)) then
      p => b%d
    else
      p => b%p
    end if
  end subroutine
  subroutine get(raw, ptr, b)
    class(*), allocatable, intent(out), optional :: raw
    class(*), pointer, intent(out), optional :: ptr
    type(box), intent(in), target :: b
    if (present(raw)) allocate(raw, source=b%d)
    if (present(ptr)) ptr => b%d
  end subroutine
  logical function has(x)
    class(*), allocatable, intent(in) :: x
    has = allocated(x)
  end function
  logical function linked(p)
    class(*), pointer, intent(in) :: p
    linked = associated(p)
  end function
end module
program p
  use m
  class(*), allocatable :: a, c
  class(*), pointer :: q
  type(box), target :: b
  type(box), pointer :: bp
  call put(a, 5)
  call show(a)
  call bump(a)
  call show(a)
  call put(a, 2.5)
  call bump(a)
  call show(a)
  call drop(a)
  call show(a)
  print *, has(a)
  call put(b%d, 'in a component')
  call show(b%d)
  allocate(bp)
  call put(bp%d, 42)
  call bump(bp%d)
  call show(bp%d)
  call point(q, bp)
  print *, linked(q)
  select type (q)
  type is (integer)
    q = 7
  end select
  call show(bp%d)
  call get(c, b=bp)
  call show(c)
  nullify(q)
  call get(ptr=q, b=b)
  print *, linked(q), has(c)
  call get(b=b)
  select type (q)
  type is (character(*))
    print *, q
  end select
end program
