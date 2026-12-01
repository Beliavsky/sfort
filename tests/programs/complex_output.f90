program p
    implicit none
    complex :: z
    complex(8) :: w
    complex :: za(3)
    z = (1.0, 2.0); print *, z
    z = (-1.5, -2.25e-3); print *, z
    z = (1.0e10, 0.0); print *, z
    z = (0.0, -0.0); print *, z
    w = (1d0, 2d0); print *, w
    w = (-3.141592653589793d0, 1d-20); print *, w
    print *, 'x', z, 3, w, 'y'
    za = [(1.0, 1.0), (2.0, -2.0), (3.0, 0.5)]
    print *, za
    print '(2f8.3)', z
    print '(f8.3, " + ", f8.3, "i")', w
    print '(4es12.4)', za(1:2)
    print *, 1.0, z
    write (*, '(a, 2g12.4)') 'g:', (1.0, -2.0)
end program p
