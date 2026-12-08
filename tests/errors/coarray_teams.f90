program p
use, intrinsic :: iso_fortran_env
type(team_type) :: t
form team (1, t)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: coarray_teams.f90:4:1: error: teams (FORM TEAM, CHANGE TEAM) are not supported yet
