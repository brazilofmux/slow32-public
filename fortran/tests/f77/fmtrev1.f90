! reversion, colon, T and TL, formatted input
program fmtrev1
  implicit none
  integer :: i, j, k, a(3), b(7)
  real :: x, y, z
  character(len=30) :: s, t
  character(len=5) :: c, e
  character(len=20) :: f
  logical :: l
  b = (/ 1, 2, 3, 4, 5, 6, 7 /)
  print '(3i3)', b
  print '(i2,2(i3,1x),'' |'')', b
  print '(i2,(2i3),'' x'')', b
  print '(2(i2,2(i3)),/,(i5,i6))', b, b
  print '(1x,i2,:,'','',i2)', 1
  print '(1x,i2,:,'','',i2)', 1, 2
  print '(a,t10,a,t5,a)', 'abcdefghijk', 'XX', 'YY'
  print '(a,tr3,a,tl2,a)', 'ab', 'cdef', 'ZZ'
  print '(a,t20)', 'ab'
  print '(a,5x)', 'ab'
  print '(5x,a,tl20,a)', 'ab', 'c'
  print '(a/''.''/a)', 'p', 'q'
  print '(''.''/a/''.'')', 'mid'


  print '(''it''''s'',1x,"q""q")'
  print '(''lit'',i3)'
  write (*, 10) 1, 2.5
10 format (' n=', i2, ' x=', f5.2)
  f = '(i4, f6.1)'
  print f, 3, 4.5
  s = '  12 3  4.5 '
  read (s, '(i4,i3,f5.0)') i, j, x
  print *, i, j, x
  read (s, '(bz,i5,i4)') i, j
  print *, i, j
  read (s, '(bn,i7)') i
  print *, i
  s = '12345678901234567890'
  read (s, '(f5.2,f5.0,e5.1)') x, y, z
  print *, x, y, z
  read (s, '(2pf5.2,f5.0)') x, y
  print *, x, y
  read (s, '(i3,t1,i2,tr2,i1,tl3,i2)') i, j, k, a(1)
  print *, i, j, k, a(1)
  s = '1.5E2 1.5+2 1.5D2 15E-1 .5  1e2'
  read (s, '(f6.0,f6.0,f6.0,f6.0,f4.0)') x, y, z
  print *, x, y, z
  s = 'T .FALSE.  tx f'
  read (s, '(l2,l9,l3)') l
  print *, l
  s = 'abcdefghij'
  read (s, '(a7,a2)') c, e
  print *, c, '|', e, '|'
  read (s, '(a)') c
  print *, c
  s = 'ff 777 101'
  read (s, '(z2,1x,o3,1x,b3)') i, j, k
  print *, i, j, k
  s = '+5-6'
  read (s, '(2i2)') i, j
  print *, i, j
  s = ' '
  i = 9
  x = 9
  read (s, '(i3,f5.0)') i, x
  print *, i, x
  read (s, '(5x,i3//)', iostat=k) i
  print *, k
  write (t, '(i5,a)') 12, 'z'
  print *, t, '|'
  print '(3(a,i1,:,'',''))', 'a', 1, 'b', 2
  print '(f6.2,2(/,f6.2))', 1.0, 2.0, 3.0
  print '(2(2(i1,''-''),''/''))', 1, 2, 3, 4, 5, 6
end program fmtrev1
