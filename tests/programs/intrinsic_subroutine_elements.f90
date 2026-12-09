! Array elements as the arguments that CPU_TIME, SYSTEM_CLOCK and
! RANDOM_SEED(SIZE=) set.
program intrinsic_subroutine_elements
implicit none
integer, parameter :: dp = kind(1.0d0)
real(kind=dp) :: tt(4)
real :: t4(2)
integer :: counts(3), sizes(2)
integer(kind=8) :: c8(2)
tt = -1
call cpu_time(tt(1))
call cpu_time(tt(2))
call cpu_time(t4(2))
print *, tt(1) >= 0, tt(2) >= tt(1), tt(3:4), t4(2) >= 0
counts = -1
call system_clock(counts(1), counts(2), counts(3))
print *, counts(1) >= 0, counts(2) > 0, counts(3) > 0
call system_clock(count=c8(2))
print *, c8(2) >= 0
call random_seed(size=sizes(2))
print *, sizes(2) > 0
end program intrinsic_subroutine_elements
