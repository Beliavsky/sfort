! LOGICAL kinds 1, 2 and 8 (and C_BOOL): declarations, literals with kinds
! (.true._1, .false._c_bool), KIND of operations (the larger kind of the
! operands; comparisons are default), ANY/ALL/PARITY/PACK/SPREAD/MERGE of the
! kind of their argument, the LOGICAL intrinsic, STORAGE_SIZE, TRANSFER,
! formatted and list-directed I/O.
program logical_kinds
use iso_c_binding, only: c_bool
implicit none
logical(1) :: b = .true., arr(3) = [.true._1, .false._1, .true._1]
logical(2) :: h = .false.
logical(8) :: w = .true.
logical(c_bool) :: cb = .false._c_bool
logical :: d
character(16) :: s
b = d_of(3)
d = b
print *, kind(b), kind(h), kind(w), kind(cb), kind(.true._1), kind(.false._8)
print *, kind(b .and. d), kind(d .or. b), kind(b .eqv. b), kind(.not. b), kind(b .and. w), kind(h .neqv. b)
print *, kind(any(arr)), kind(all(arr)), kind(arr .and. b), kind(merge(b, arr(1), d)), kind(3 > 2)
print *, storage_size(b), storage_size(h), storage_size(w), storage_size(arr), size(arr), count(arr)
print *, kind(logical(d, 1)), kind(logical(b)), kind(logical(b, kind=8)), logical(b, 2) .eqv. .true._2
print *, b, h, w, cb, arr, any(arr), all(arr), parity(arr)
write (s, '(L2, 3L3, L4)') b, arr, w
print *, '[', s, ']'
print *, transfer(w, 0_8), transfer([.true._2, .true._2], 0), transfer(1, .false._1)
s = 'T F'
read (s, *) b, h
print *, b, h
cb = .true.
print *, cb .eqv. b, pack(arr, arr), kind(pack(arr, arr)), shape(spread(b, 1, 2)), kind(spread(b, 1, 2))
contains
logical function d_of(i)
   integer, intent(in) :: i
   d_of = i > 2
end function d_of
end program logical_kinds
