! OPEN, CLOSE, INQUIRE and IOSTAT=
program iounits
  integer :: ios, n
  logical :: ex, op
  character(len=20) :: nm, ac
  open (10, file='no.txt', status='old', iostat=ios)
  print *, 'old', ios /= 0
  open (10, file='d.dat', access='direct', recl=8, form='unformatted')
  write (10, rec=3) 1.5d0
  write (10, rec=1) 2.5d0
  inquire (10, exist=ex, opened=op, nextrec=n, access=ac)
  print *, ex, op, n, ac
  read (10, rec=9, iostat=ios) x
  print *, 'rec', ios /= 0
  open (12, file='d.dat', iostat=ios)
  print *, 'twice', ios /= 0
  close (10, iostat=ios)
  print *, 'close', ios
  close (10, iostat=ios)
  print *, 'again', ios
  inquire (file='d.dat', exist=ex, opened=op, number=n)
  print *, ex, op, n
  open (13, status='scratch')
  write (13, *) 1, 2, 3
  rewind 13
  read (13, *) i, j
  print *, i, j
  close (13, status='keep', iostat=ios)
  print *, 'keep', ios /= 0
  read (*, *, iostat=ios) i
  print *, 'stdin', ios < 0
  nm = 'abc'
  read (nm, '(i3)', iostat=ios) i
  print *, 'bad', ios > 0
end program iounits
