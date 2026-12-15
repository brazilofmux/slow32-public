! TRANSFER with an array result (F90 13.13.110) anywhere an array may be:
! assigned, printed, reduced, an assumed-shape actual, inside another
! TRANSFER, SOURCE an array expression; and SIZE of it and of any array
! expression (13.13.101).  All but the explicit-shape actual were refused.
! MAXVAL's argument is not a constant constructor: gfortran 16 folds
! MAXVAL(TRANSFER((/ 5, 9, 2 /), IV)) to 2, not 9.
program t
  real :: r(3)
  character :: c(12)
  character(len=4) :: w(3)
  integer :: iv(2), j
  logical :: l(2)
  r = (/ 1.0, 2.0, 3.0 /)
  c = transfer(r, c)
  print '(12Z3.2)', (ichar(c(j)), j = 1, 12)
  w = transfer(r, w)
  print '(3(Z8.8, 1X))', (transfer(w(j), 1), j = 1, 3)
  iv = transfer(1.0d0, iv)
  print '(2Z9.8)', iv
  print *, transfer(r, (/ 1 /), 2)
  print *, sum(transfer(r, iv)), maxval(transfer(r * 0 + (/ 5., 9., 2. /), (/ 1.0 /)))
  l = transfer((/ 1, 0 /), l)
  print *, l
  call show(transfer(r, (/ 1 /)))
  call fixed(transfer(r, (/ 1 /)), 3)
  print *, transfer(transfer(r, c), r)
  print *, size(transfer(r, 'x', 6)), size(iv + 1), size(r(2:3) * 2), &
           ubound(r(2:3) + 1, 1), lbound(r + 1, 1), transfer(r(1) * 2, 1)
  print *, transfer(1.0d0, iv(1:2)), transfer(r * 2, iv + 1), size(transfer(1.0d0, iv(1:2)))
contains
  subroutine show(v)
    integer :: v(:)
    print *, size(v), v(1)
  end subroutine show
  subroutine fixed(v, n)
    integer :: n, v(n)
    print *, v(n)
  end subroutine fixed
end program t
