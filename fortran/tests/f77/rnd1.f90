! A REAL constant, and a REAL read, is the float nearest its decimal,
! rounded once: through the double nearest it, these two were a bit off
! (3F800000 and 15AE43FE).  A logical constant's kind (F90 4.3.2.2),
! which was refused; -2147483648, which is taken after its minus.
program rnd1
  real :: x, y, rx, ry, cr(2)
  complex :: c
  integer :: ix, iy, irx, iry, i
  logical :: l
  equivalence (x, ix), (y, iy), (rx, irx), (ry, iry), (c, cr)
  x = 1.00000005960464477550
  y = 7.038531e-26_4
  read (*, *) rx
  read (*, '(E30.0)') ry
  write (*, '(4(Z8.8, 1X))') ix, iy, irx, iry
  read (*, *) c
  write (*, '(2(Z8.8, 1X))') transfer(cr(1), 1), transfer(cr(2), 1)
  l = .true._4 .and. .not. .false._4
  i = -2147483648
  print *, l, i, 5 - 2147483648
end program rnd1
