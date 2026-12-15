! A function result whose type has an ALLOCATABLE array of structures with
! a deferred-length CHARACTER component (fhash's custom key), passed to a
! CLASS dummy and stored with SOURCE=.
module km
  implicit none
  type, abstract :: key_t
  contains
    procedure(eq_i), deferred :: equals
  end type
  abstract interface
    pure logical function eq_i(a, b)
      import key_t
      class(key_t), intent(in) :: a, b
    end function
  end interface
  type :: str_t
    character(:), allocatable :: s
  end type
  type, extends(key_t) :: skey_t
    type(str_t), allocatable :: value(:)
  contains
    procedure :: equals => skey_eq
  end type
  type :: node_t
    class(key_t), allocatable :: key
  end type
contains
  pure logical function skey_eq(a, b)
    class(skey_t), intent(in) :: a
    class(key_t), intent(in) :: b
    integer :: i
    skey_eq = .false.
    select type (b)
    type is (skey_t)
      if (size(a%value) /= size(b%value)) return
      do i = 1, size(a%value)
        if (a%value(i)%s /= b%value(i)%s) return
      end do
      skey_eq = .true.
    end select
  end function
  function mk(src) result(k)
    type(str_t), intent(in) :: src(:)
    type(skey_t) :: k
    k%value = src
  end function
  subroutine store(node, key)
    type(node_t), intent(inout) :: node
    class(key_t), intent(in) :: key
    allocate (node%key, source=key)
  end subroutine
end module
program p
  use km
  type(node_t) :: n
  type(str_t) :: a, b
  a%s = 'Hello'
  b%s = 'world!'
  call store(n, mk([a, b]))
  print *, n%key%equals(mk([a, b])), n%key%equals(mk([b, a])), n%key%equals(mk([a]))
end program
