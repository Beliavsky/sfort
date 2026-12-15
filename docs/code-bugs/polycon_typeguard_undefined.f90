! PolyCon (cmacmackin, commit 724b349): set allocates the container's
! storage and, to check the type of the value, calls typeguard, which
! copies the storage through contents() before set stores anything in it
! (doc/src/abstract_container_mod.F90:198, and contents at 171). A variable
! must be defined when it is referenced (F2018 19.6.6); gfortran copies
! whatever the new storage holds, and set then overwrites it.
module containers
  implicit none
  type :: container
    character(len=1), allocatable :: storage(:)
  contains
    procedure :: contents, set, typeguard
  end type
contains
  pure function contents(this)
    class(container), intent(in) :: this
    character(len=1), allocatable :: contents(:)
    contents = this%storage               ! storage(1) is undefined here
  end function
  logical function typeguard(this, lhs)
    class(container), intent(in) :: this
    class(*), intent(inout) :: lhs
    typeguard = .false.
    select type (lhs)
    type is (integer)
      lhs = transfer(this%contents(), lhs)
      typeguard = .true.
    end select
  end function
  subroutine set(this, content)
    class(container), intent(out) :: this
    class(*), intent(in) :: content
    class(*), allocatable :: tmp
    allocate(tmp, source=content)
    allocate(this%storage(1))
    if (this%typeguard(tmp)) this%storage = transfer(content, this%storage)
  end subroutine
end module

program polycon_typeguard_undefined
  use containers
  implicit none
  type(container) :: c
  call c%set(42)
  print *, size(c%storage)
end program
