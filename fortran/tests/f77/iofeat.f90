! structures, INQUIRE, direct access, IOLENGTH=, non-advancing output
program iofeat
  implicit none
  type pt
    character(len=3) :: n
    integer :: x(2)
  end type pt
  type(pt) :: p, q(2)
  integer :: i, j, n, m(2,3), ios, u
  real :: r(3)
  character(len=8) :: t(3), c
  character(len=30) :: acc, frm, pos, act, del, blk, seq, dir, rd, wr, rw, pd, nam, ufm, fm
  logical :: ex, op, nm
  p = pt('abc', (/ 1, 2 /))
  q = p
  q(2)%x = 9
  print *, p
  print *, q
  open (20, file='d.txt', status='replace', action='readwrite', delim='quote')
  write (20, *) 'say "hi"', 5, 'x'
  write (20, *) p
  rewind 20
  read (20, *) c, i
  print *, c, i
  read (20, *) q(1)
  print *, q(1)%n, q(1)%x
  inquire (20, access=acc, form=frm, position=pos, action=act, delim=del, blank=blk, &
     sequential=seq, direct=dir, read=rd, write=wr, readwrite=rw, pad=pd, name=nam, named=nm, &
     formatted=fm, unformatted=ufm, exist=ex, opened=op, number=u)
  print *, acc, frm
  print *, act, del, blk
  print *, rd, wr, rw
  print *, pd, nm, ex, op, u
  close (20)
  open (20, file='d.txt', position='append')
  write (20, '(a)') 'more'
  endfile 20
  backspace 20
  backspace 20
  read (20, '(a)') c
  print *, c
  close (20)
  m = reshape((/ 1, 2, 3, 4, 5, 6 /), (/ 2, 3 /))
  write (t, '(3i2)') ((m(i, j), j = 1, 3), i = 1, 2)
  print *, t(1), t(2)
  c = ' 1 , ,3'
  r = 7
  read (c, *) r
  print *, r
  c = '2*4 /'
  n = 0
  read (c, *) r
  print *, r
  open (21, file='x.dat', form='unformatted', access='direct', recl=12)
  do i = 1, 4
    write (21, rec=i) i, real(i), 'ab', achar(64 + i)
  end do
  read (21, rec=3) i, r(1), c(1:2), c(3:3)
  print *, i, r(1), c(1:3)
  inquire (21, recl=n, nextrec=j, access=acc, form=frm)
  print *, n, j, acc, frm
  close (21)
  inquire (iolength=n) i, r, m, p%x, 'abcd'
  print *, n
  inquire (file='d.txt', opened=op, exist=ex, number=n)
  print *, op, ex
  open (22, status='scratch', form='unformatted')
  write (22) m(:, 2:3)
  write (22) m
  rewind 22
  read (22) i, j
  print *, i, j
  read (22)
  read (22, iostat=ios) i
  print *, ios < 0
  close (22)
  write (*, '(a)', advance='no') ' one'
  write (*, '(a)', advance='no') ' two'
  write (*, *)
  write (*, '(a, i3)') ' three', 3
  open (30, file='fort.30')
  close (30, status='delete')
  write (31, *) 'pre', 1
  rewind 31
  read (31, *) c, i
  print *, c, i
end program iofeat
