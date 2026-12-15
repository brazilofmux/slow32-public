! list-directed output and input
program listout1
  implicit none
  integer :: i, n(4), k(3)
  real :: x, v(3)
  double precision :: d
  complex :: z
  logical :: l
  character(len=8) :: c, e
  character(len=80) :: s
  print *, 0.0, -0.0, 1.0, 0.1, 123456.789, 1e6, 9999999.0, 1e7, 1e8, 1e-1, 0.01, 1e-5, 1e30, -1e-30
  print *, 0d0, 1d0, 0.1d0, 1d15, 1d16, 1d17, 1d18, 1d-2, 1d100, 1d-100, -1d-300
  print *, 1, -1, 2147483647, -2147483647
  print *, .true., .false.
  print *, 'a', 'b', 1, 'c', 'd', 2
  print *, (1.5, -2.5), (1d0, 2d0)
  print *, 'a''b'
  print *, (i, i = 1, 12)
  print *, ('abcdefghijklmnopqrstuvwxyz', i = 1, 5)
  print *, (1.5, i = 1, 12)
  print *, ''
  print *, 'x', '', 'y'
  s = '1, 2,,4'
  n = -1
  read (s, *) n
  print *, n
  s = '2*7, 2*, '
  n = -1
  read (s, *) n
  print *, n
  s = "'it''s' ""q"" plain"
  read (s, *) c, e
  print *, c, e
  s = 'ab,cd/ef'
  e = 'zz'
  read (s, *) c, e
  print *, c, e
  s = '1.5e3 2d1 3'
  read (s, *) v
  print *, v
  s = '(1,2) t 4.'
  read (s, *) z, l, x
  print *, z, l, x
  s = '3*1.5'
  read (s, *) v
  print *, v
  s = '1;2'
  s = "( 1 , 2 ) ,, .TRUE."
  l = .false.
  x = 7
  read (s, *) z, x, l
  print *, z, x, l
  s = "2*'ab' 5"
  read (s, *) c, e, i
  print *, c, e, i
  s = '1 2 3 4 5'
  read (s, *) k(1), k(3)
  print *, k(1), k(3)
  s = '+1 -2 +3.5'
  read (s, *) k(1), k(2), x
  print *, k(1), k(2), x
  s = 'inf nan -infinity'
  read (s, *) v
  print *, v
  write (*, '(3f10.2)') v
  write (*, '(3f3.1)') v
  write (*, '(3f2.1)') v
  write (*, '(3e12.3)') v
  write (*, '(sp,f10.2)') v(1)
  d = 1d0/3
  write (*, *) d, real(d)
end program listout1
