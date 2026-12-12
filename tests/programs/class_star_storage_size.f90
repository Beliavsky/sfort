! STORAGE_SIZE of a CLASS(*) scalar, array and element: that of the
! dynamic type (gfortran gives 8 for a whole CLASS(*) CHARACTER array, so
! that case is not here).
program class_star_storage_size
  implicit none
  type pt
    real :: x, y
    integer(8) :: id
  end type
  call show(5); call show(2.5d0); call show('abcde'); call show(1_1); call show((1.0, 2.0)); call show(pt(1, 2, 3_8))
  call showa([1, 2]); call showa([1d0])
contains
  subroutine show(a)
    class(*), intent(in) :: a
    print *, storage_size(a), storage_size(a, kind=8)
  end subroutine
  subroutine showa(a)
    class(*), intent(in) :: a(:)
    print *, storage_size(a), storage_size(a(1))
  end subroutine
end program
