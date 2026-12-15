! edit descriptors: G for every type, scale factors, rounding at the ends of the ranges
program fmtedit1
  implicit none
  integer :: i, j, ios
  real :: x, v(6)
  double precision :: d
  complex :: z
  logical :: l, m
  character(len=4) :: c
  character(len=60) :: s
  s = '  12  34'
  read (s, '(2g4.2)') i, j
  print *, i, j
  read (s, '(g4.2,g4.0)') x, i
  print *, x, i
  s = 'T  F abcd'
  read (s, '(g2.1,g2.0,1x,g4.0)') l, m, c
  print *, l, m, c
  print '(g5.2,g5.0,g6.1,g3.0,g8.1)', 12, 3, 'abcd', .true., 'xy'
  v = (/ 0.285, 0.125, 1.005, 12.345, 0.0005, 99.995 /)
  print '(2pf10.1)', v
  print '(2pf12.4)', v
  print '(-2pf12.6)', v
  print '(-3pf8.1)', 12345.0, 49999.0, 50.0
  print '(1pf30.20)', 0.1d0
  print '(3pf25.15)', 1.0d0/3, 2.675d0
  print '(3pe12.5,-1pe12.5,0pe12.5)', v(1), v(2), v(3)
  print '(1pg12.4)', 0.01, 12.0, 1e6
  print '(f10.2,f10.2)', (1.0, 2.0), (3.0, 4.0)
  print '(1x,((((((i2)))))))', 5
  print '(2(1x,2(i1,2(a))))', 1, 'a', 'b', 2, 'c', 'd', 3, 'e', 'f', 4, 'g', 'h'
  print '(f6.1)', 0.05, 0.15, 0.25, 0.35, 2.5, -0.05
  print '(f4.0)', 0.5, 1.5, 2.5, 0.49
  print '(1pe9.0)', 1.5
  print '(g12.5)', 0.1, 99999.4, 99999.6
  print '(en12.3)', 999.9996, 0.9999996, 1000.0, 0.0, 12345.678
  print '(es9.2)', 9.996, 0.0
  print '(es12.2e3,en12.2e1,e12.2e1)', 1.5, 1.5e4, 1.5
  print '(e8.2,e7.2,e6.2)', 1.5, 1.5, 1.5
  print '(e12.4e1)', 1e15
  s = '1,2,3'
  s = '12'
  read (s, '(i4,i4)') i, j
  print *, i, j
  read (s, '(bz,i4)') i
  print *, i
  s = '1.234E+02-1.5E-1 1 . 5'
  read (s, '(e9.2,f7.3,f6.2)') v(1:3)
  print *, v(1:3)
  s = 'infnan -inf+Infinity'
  read (s, '(f3.0,f3.0,f5.0,f9.0)') v(1:4)
  print *, v(1:4)
  s = 'ab'
  c = 'zzzz'
  read (s, '(a3,tl3,a1)') c, s(50:53)
  print *, c, '|', s(50:53), '|'
  print '(i5,tl5,i3)', 7, 12
  print '(a,t3,a)', 'abcde', 'X'
  print '(i3,'' items'',:,'' more '',i3)', 1
  print '(ss,i3,sp,i3,s,i3)', 1, 1, 1
  print '(sp,g10.3,e10.2,f0.1,es10.2,i0)', 1.5, 1.5, 1.5, 1.5, 3
end program fmtedit1
