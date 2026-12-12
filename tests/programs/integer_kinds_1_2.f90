! INTEGER kinds 1 and 2: list-directed and formatted output, the numeric
! inquiry functions, SELECTED_INT_KIND, mixed kinds, conversions, reductions
! and TRANSFER.
program integer_kinds_1_2
  use iso_fortran_env
  integer(int8) :: a(3) = [1_int8, -127_int8-1_int8, 127_int8]
  integer(int16) :: b = -32767_int16-1_int16
  print *, a, b, 5_1, 5_2
  print '(*(i0,1x))', a, b
  write(*,'(b8.8,1x,z2,1x,o3)') a(2), a(2), a(2)
  print *, huge(a), range(a), digits(a), bit_size(a), kind(a), storage_size(a), huge(b), range(b), digits(b)
  print *, selected_int_kind(2), selected_int_kind(4), selected_int_kind(9)
  print *, a(1) + a(1), kind(a(1)+a(3)), kind(a(1)+b), kind(a(1)+1)
  print *, not(a(1)), ishft(a(2), -1), leadz(a(1)), trailz(0_int8), popcnt(a(2)), maskl(3, int8), ishftc(a(1), 1)
  print *, int(300.7, int16), int(-3.5, int8), real(a(3)), mod(a(3), 10_int8), abs(a(1)), iand(a(2), 15_int8)
  print *, sum(a(1:1)), maxval(a), minval(a), product([2_int8,3_int8]), [integer(int8) :: 1, 2]
  print *, transfer(-1_int8, 0_int8), transfer(258_int16, [0_int8]), size(transfer(1_int32, [0_int8]))
end program
