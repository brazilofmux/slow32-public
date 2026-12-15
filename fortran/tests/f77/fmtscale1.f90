! kP moves the point in the digits; 2/; Z, O and B of a REAL
program fmtscale1
  implicit none
  integer :: i, k
  double precision :: d, w(14)
  w = (/ 0d0, 1d0, -1d0, 0.5d0, 5d0, 50d0, 51d0, 99.96d0, 999.96d0, 1d10, -1234567.891d0, 1.5d-5, 1d22, -0.4d0 /)
  do i = 1, 14
    print '(1pf28.3,2pf28.1,5pf34.0,3pf30.6)', w(i), w(i), w(i), w(i)
    print '(-1pf28.3,-2pf28.1,-5pf34.0,-3pf30.6,-4pf20.2)', w(i), w(i), w(i), w(i), w(i)
  end do
  print '(-1pf4.2,-2pf4.2,1pf0.2,-1pf0.2,sp,-1pf6.2)', 1.0, -1.0, 0.01, 0.5, 5.0
  print '(g5.2,g5.0,g5.3,g6.3)', 3, 0, 7, -7
  print '(z8,b40,o12,z16.12)', 1.5, 1.5, 1.5, 1.5d0
  print '(i4,1/,i4,1/,i4)', 1, 2, 3
  print '(2(i3,1x,f4.1,1/),a)', 1, 2.0, 3, 4.0, 'x'
end program fmtscale1
