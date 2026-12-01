program array_features
    implicit none
    integer :: i, v(6), m(2, 3), w(6)
    real(8) :: x(5), y(5)
    logical :: odd(6)
    character(len=3) :: words(4)
    v = [5, -2, 8, -1, 3, 0]
    x = [1d0, -4d0, 9d0, -16d0, 25d0]
    ! WHERE statement and construct
    y = 0
    where (x > 0) y = sqrt(x)
    print *, y
    where (v > 0)
        w = v * 10
    elsewhere (v < 0)
        w = -1
    elsewhere
        w = 99
    end where
    print *, w
    where (x < 0) x = -x
    print *, x
    m = reshape([(i, i = 1, 6)], [2, 3])
    where (mod(m, 2) == 0) m = 0
    print *, m
    w = 1
    where (v(2:5) > 0) w(1:4) = v(2:5)
    print *, w
    ! MERGE
    print *, merge(1, 0, v > 0), merge('yes', 'no ', v(1) > 4), merge(x, -x, x > 5)
    ! PACK and UNPACK
    print *, pack(v, v > 0), size(pack(v, v > 100)), pack(v, .true.)
    print *, pack(v, v > 0, [0, 0, 0, 0, 0, 0, 7])
    odd = [(mod(i, 2) == 1, i = 1, 6)]
    print *, unpack([10, 20, 30], odd, 0)
    print *, unpack([10, 20, 30], odd, v)
    ! SPREAD
    print *, spread([1, 2, 3], 1, 2)
    print *, spread([1, 2, 3], 2, 2), shape(spread([1, 2, 3], 2, 4)), spread(7, 1, 3)
    ! CSHIFT and EOSHIFT
    print *, cshift(v, 2), cshift(v, -1), eoshift(v, 2), eoshift(v, -2, 9)
    m = reshape([(i, i = 1, 6)], [2, 3])
    print *, cshift(m, 1, 2), eoshift(m, 1, dim=1)
    words = ['ab ', 'cd ', 'ef ', 'gh ']
    print *, eoshift(words, 1), cshift(words, 3)
    ! FINDLOC, BACK
    v = [3, 7, 3, 9, 7, 1]
    print *, findloc(v, 7), findloc(v, 7, back=.true.), findloc(v, 4), findloc(v, 3, dim=1)
    print *, findloc(words, 'ef'), findloc(v, 7, mask=v /= 7)
    print *, maxloc(v), maxloc(v, back=.true.), minloc([2, 1, 1, 5], back=.true.)
    print *, findloc(reshape(v, [2, 3]), 9)
    ! DIM with MASK
    m = reshape([1, -2, 3, -4, 5, -6], [2, 3])
    print *, sum(m, dim=1, mask=m > 0), sum(m, 2, m > 0), product(m, 1, m < 0)
    print *, maxval(m, dim=2, mask=m < 0), minval(m, dim=1, mask=m > 0)
end program array_features
