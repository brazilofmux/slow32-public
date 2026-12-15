! records longer than the runtime's first buffers
program iolong
  integer :: i
  real :: a(20000), b(20000)
  character(len=3000) :: c, d
  do i = 1, 20000
    a(i) = i
  end do
  open (10, file='u.dat', form='unformatted')
  write (10) a
  rewind 10
  read (10) b
  print *, b(1), b(20000)
  close (10)
  do i = 1, 3000
    c(i:i) = achar(65 + mod(i, 26))
  end do
  open (11, file='l.txt')
  write (11, '(a)') c
  rewind 11
  read (11, '(a)') d
  print *, c == d, len_trim(d)
  write (11, '(1500i4)') (i, i = 1, 1500)
  close (11)
end program iolong
