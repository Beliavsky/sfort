! IANY, IALL, IPARITY and PARITY (F2008): whole arrays, DIM=, MASK= (both,
! by keyword or position), INTEGER(8) and empty arrays.
program iany_iall_parity
implicit none
integer :: m(2,3) = reshape([1, 2, 4, 8, 16, 3], [2, 3]), i
integer(8) :: b(3) = [5_8, 12_8, -1_8]
logical :: l(2,3) = reshape([.true., .false., .true., .true., .false., .false.], [2, 3])
print *, iany([1, 2, 4]), iall([7, 3]), iparity([1, 3]), parity([.true., .false.])
print *, iany(m), iall(m), iparity(m), parity(l)
print *, iany(m, dim=1), iall(m, 2), iparity(m, dim=2)
print *, parity(l, dim=1), parity(l, 2)
print *, iany(m, mask=m > 2), iall(m, mask=m > 2), iparity(m, m < 10)
print *, iany(m, dim=1, mask=m > 2), iall(m, 1, m > 1), iparity(m, 2, m /= 16)
print *, iany(b), iall(b), iparity(b), kind(iany(b))
print *, iall([integer ::]), iany([integer ::]), parity([logical ::])
print *, [(iany(m(:, i)), i = 1, 3)], sum(m)
end program iany_iall_parity
