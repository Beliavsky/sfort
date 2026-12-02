program p
enum, bind(c)
  enumerator :: red = 1, green, blue
end enum
print *, red, green, blue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_enum.f90:2:1: error: enumerations (ENUM) are not supported yet
