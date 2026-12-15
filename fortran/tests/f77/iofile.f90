! the same of files: unformatted, direct access, NAMELIST, the end of a record
program iofile
  implicit none
  integer :: ios, n, sz, i
  real(8) :: d(2)
  character(len=6) :: c
  namelist /g/ n, i
  open (10, file='u.dat', form='unformatted')
  write (10) 1, 2
  write (10) 3.0d0
  rewind 10
  read (10, iostat=ios) d
  print *, 'u', ios == 0
  read (10, iostat=ios) d
  print *, 'short', ios > 0
  read (10, iostat=ios) d
  print *, 'eof', ios < 0
  write (10, '(i3)', iostat=ios) 5
  print *, 'form', ios > 0
  close (10)
  open (11, file='r.dat', access='direct', recl=4, form='formatted')
  write (11, '(i4)', rec=2, iostat=ios) 5
  print *, 'ok', ios
  read (11, '(i4)', rec=2, iostat=ios) n
  print *, n, ios
  read (11, '(i4)', rec=7, iostat=ios) n
  print *, 'norec', ios /= 0
  read (11, '(i4)', iostat=ios) n
  print *, 'norec=', ios > 0
  close (11)
  open (12, file='s.txt')
  write (12, '(a)') 'abcd', 'zz', '&g n=1 i=x /', '&g n=3 i=4 /'
  write (12, '(i2)', rec=1, iostat=ios) 1
  print *, 'seqrec', ios > 0
  rewind 12
  read (12, '(a6)', advance='no', iostat=ios, size=sz) c
  print *, 'eor', ios < 0
  read (12, '(a1)', advance='no', iostat=ios) c
  print *, ios, c
  read (12, '(a)') c
  print *, c
  read (12, g, iostat=ios)
  print *, 'nml', ios > 0
  read (12, g, iostat=ios)
  print *, 'nml', ios, n, i
  read (12, g, iostat=ios)
  print *, 'nml', ios < 0
  close (12, status='delete')
  open (13, file='x.txt', action='read', status='old', iostat=ios)
  print *, 'old', ios > 0
  c = 'weird'
  open (13, file='y.txt', status=c, iostat=ios)
  print *, 'weird', ios > 0
  open (13, file='y.txt', action=c, iostat=ios)
  print *, 'action', ios > 0
  close (13, status=c, iostat=ios)
  print *, 'end'
end program iofile
