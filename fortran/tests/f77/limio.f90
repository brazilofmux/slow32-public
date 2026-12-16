! A NAMELIST value longer than a line, a unit past 99, a FILE= name padded past
! 255 characters, and DATA for a million elements.
program limio
  character(2500) c, d
  character(400) f
  integer a(1000, 1000)
  namelist /n/ c
  data ((a(i, j), i = 1, 1000), j = 1, 1000) /1000000*2/
  c = repeat("ab'", 833)
  d = c
  open (500, status='scratch')
  write (500, nml=n)
  c = ' '
  rewind 500
  read (500, nml=n)
  print *, c == d, len_trim(c), sum(a)
  f = 'limio.tmp'
  open (501, file=f)
  write (501, *) 5
  inquire (501, name=d)
  print *, trim(d)
  close (501, status='delete')
end program
