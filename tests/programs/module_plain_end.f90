! A module closed by a plain END, with and without module procedures
! (END [MODULE [name]], F90), as John Burkardt's hb_io and plot_points have.
module plain_end_data
  integer, save :: k = 3
end
module plain_end_procs
  implicit none
contains
  subroutine show ( )
    print *, 'show'
  end
end
program module_plain_end
  use plain_end_data
  use plain_end_procs
  call show ( )
  print *, k
end
! EMIT-CONTAINS: end module plain_end_data
! EMIT-CONTAINS: end module plain_end_procs
