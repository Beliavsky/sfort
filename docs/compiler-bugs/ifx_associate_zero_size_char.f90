! An ASSOCIATE name has the length of its selector, here 6, even when the
! selector has no elements. ifx 2025 gives 0.
program associate_zero_size_char
  implicit none
  associate (c => [character(len=6) ::])
    print *, size(c), len(c)
  end associate
end program
