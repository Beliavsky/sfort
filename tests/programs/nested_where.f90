! Nested WHERE constructs and statements (F95): masks within masks, with
! masked ELSEWHERE, three levels deep, and assignments beside the nested
! construct.
program nested_where
implicit none
real :: a(6) = [1., -2., 3., -4., 5., 0.], b(6), m(2,3)
integer :: i
b = -9
where (a > 0)
   where (a > 2)
      b = 2
   elsewhere (a > 4)
      b = 4
   elsewhere
      b = 1
   end where
   b = b * 10
elsewhere (a < -3)
   b = -4
elsewhere
   where (a == 0) b = 100
end where
print *, b
m = reshape([(real(i), i = 1, 6)], [2, 3])
where (m > 1)
   where (mod(int(m), 2) == 0)
      where (m > 3)
         m = -m
      end where
   elsewhere
      m = m + 0.5
   end where
end where
print *, m
end program nested_where
