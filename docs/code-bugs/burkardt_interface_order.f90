! John Burkardt's flame_exact.f90:44 (and flame_exact_test.f90:26): the
! interface body of flame_parameters lists its dummies as (t0_in, tstop_in,
! y0_in, t0_out, tstop_out, y0_out), but the subroutine is defined with
! (t0_in, y0_in, tstop_in, t0_out, y0_out, tstop_out). A call by keyword
! through the interface passes each value by the interface's position, so
! y0_out receives tstop and tstop_in sets y0. An interface body must agree
! with the procedure's characteristics, including the dummies' names and
! order (F2018 15.4.3.2, 15.5.2.1).
program burkardt_interface_order
  implicit none
  interface
    subroutine parameters ( t0_in, tstop_in, y0_in, t0_out, tstop_out, y0_out )
      real, optional :: t0_in, tstop_in, y0_in, t0_out, tstop_out, y0_out
    end subroutine parameters
  end interface
  real :: t0, y0, tstop
  call parameters ( t0_out = t0, y0_out = y0, tstop_out = tstop )
  print *, 't0 =', t0, ' y0 =', y0, ' tstop =', tstop
end program burkardt_interface_order

subroutine parameters ( t0_in, y0_in, tstop_in, t0_out, y0_out, tstop_out )
  implicit none
  real, optional :: t0_in, y0_in, tstop_in, t0_out, y0_out, tstop_out
  real, save :: t0 = 0.0, y0 = 0.01, tstop = 200.0
  if ( present ( t0_in ) ) t0 = t0_in
  if ( present ( y0_in ) ) y0 = y0_in
  if ( present ( tstop_in ) ) tstop = tstop_in
  if ( present ( t0_out ) ) t0_out = t0
  if ( present ( y0_out ) ) y0_out = y0
  if ( present ( tstop_out ) ) tstop_out = tstop
end subroutine parameters
