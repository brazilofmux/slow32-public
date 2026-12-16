! INQUIRE: RECL= of a sequential file, POSITION= only while it is true, and
! ACTION= of the standard units.
program inqpos
  character(10) :: a, b
  integer :: n
  open (10, file='inqpos.tmp', position='rewind')
  inquire (10, position=a, recl=n)
  print *, a, n > 1000000
  write (10, *) 1
  write (10, *) 2
  inquire (10, position=a)
  print *, a == 'REWIND'
  close (10)
  open (10, file='inqpos.tmp', position='append')
  inquire (10, position=a)
  print *, a
  rewind 10
  inquire (10, position=a)
  print *, a == 'APPEND'
  read (10, *) n
  inquire (10, position=a)
  print *, a == 'APPEND', n
  read (10, *) n
  print *, n
  close (10, status='delete')
  inquire (5, action=a, read=b)
  print *, a, b
  inquire (6, action=a, write=b)
  print *, a, b
end program
