program redmsk
  implicit none
  integer :: v(4), a(2, 3), j
  logical :: l, no
  v = (/ 4, 9, 2, 7 /)
  a = reshape((/ 1, 2, 3, 4, 5, 6 /), (/ 2, 3 /))
  l = .true.; no = .false.
  print *, sum(v, 1, .true.), sum(v, l), sum(v, no), sum(v, mask=no), sum(a, no), product(v, dim=1, mask=l)
  print *, sum(a, 1, l), sum(a, 2, no), sum(a, dim=2, mask=l)
  print *, maxval(v, .false.), minval(v, mask=no), maxval(a, 1, l), minval(a, dim=2, mask=l)
  print *, maxloc(v, mask=.false.), maxloc(v, l), minloc(a, no), minloc(a, mask=l), maxloc(v, 1, l)
  print *, maxloc(a, 1, l), maxloc(a, 2, mask=no)
  do j = 1, 3
    print *, sum(v, j > 1), sum(v, mask=j == 2), maxloc(v, j < 3)
  end do
  print *, ishftc(v, 3), ishftc(-8, 1), ishftc(shift=1, i=v, size=4)
end program redmsk
