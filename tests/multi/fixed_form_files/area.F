      DOUBLE PRECISION FUNCTION AREA(R)
      USE SHAPES
#ifdef __GFORTRAN__
      AREA = PI * R * R
#else
      AREA = -1
#endif
      END
      INTEGER FUNCTION NSQ(K)
      NSQ = K * K
      END
