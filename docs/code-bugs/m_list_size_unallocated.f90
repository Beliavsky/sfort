! M_list (urbanjost, commit c783653), app/main.f90: update takes SIZE of
! the ALLOCATABLE array arr before anything has allocated it (main.f90:21).
! An unallocated array may not be the argument of SIZE (F2018 16.9.180);
! gfortran's code returns whatever the descriptor holds.
program m_list_size_unallocated
  implicit none
  character(len=:), allocatable :: arr(:)
  call update(arr)
contains
  subroutine update(arr)
    character(len=:), allocatable :: arr(:)
    integer :: end
    end = size(arr)                ! arr is not allocated
    print *, end
  end subroutine
end program
