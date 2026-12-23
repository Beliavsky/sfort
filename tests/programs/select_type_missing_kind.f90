! TYPE IS guards of a kind gfortran has and sfort lacks, integer(16), as in
! M_io: no value can have the kind in sfort, so the branch is never taken
! (with gfortran it is not taken either, as no such value is given here);
! and complex(16) and real(real128), which sfort has.
program select_type_missing_kind
  use, intrinsic :: iso_fortran_env, only: int64, real32, real64, real128
  implicit none
  call show(1.5_real64)
  call show(2_int64)
  call show('text')
  call show_array([1.0_real32, 2.0_real32])
contains
  subroutine show(x)
    class(*), intent(in) :: x
    select type (x)
    type is (real(kind=real64)); print *, 'real64', x
    type is (real(kind=real128)); print *, 'real128', x
    type is (complex(kind=16)); print *, 'complex16', x
    type is (integer(kind=16)); print *, 'integer16', x
    type is (integer(kind=int64)); print *, 'int64', x
    class default; print *, 'other'
    end select
  end subroutine
  subroutine show_array(x)
    class(*), intent(in) :: x(:)
    select type (x)
    type is (real(kind=real128)); print *, 'real128', x
    type is (real(kind=real32)); print *, 'real32', x
    end select
  end subroutine
end program
