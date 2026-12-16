program p
  call flush()
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: gnu_unsupported.f90:2:3: error: the GNU extension "flush" is not supported; the standard has the FLUSH statement
