! 2,000 numbers through F, E, G, EN, ES and P
program fmtbulk1
  implicit none
  integer :: i, k
  double precision :: d
  k = 12345
  do i = 1, 200
    k = mod(k * 1103 + 12345, 1000003)
    d = (k - 500000) * 10d0 ** (mod(i, 25) - 14) / 7d0
    print '(f20.5,1x,e13.5,1x,1pe13.5,1x,0pg13.5,1x,en14.4,1x,es12.3,1x,2pf24.3,-2pf24.3,-1pe12.4,3pe13.5)', d, d, d, d, d, d, d, d, d, d
  end do
end program fmtbulk1
