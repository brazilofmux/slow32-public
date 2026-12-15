! a constructor as a vector subscript on the left of =; sections as explicit-shape actuals
program lvecacon
  implicit none
  integer :: v(6), m(3,3), i
  v = (/ (i, i = 1, 6) /)
  call twice(v(1:6:2), 3)
  print *, v
  v((/ 6, 1 /)) = (/ 60, 10 /)
  print *, v
  m = reshape((/ (i, i = 1, 9) /), (/ 3, 3 /))
  call twice(m(2,:), 3)
  print *, m
  print *, size(m(:, 2:1))
end program lvecacon
subroutine twice(x, n)
  integer n, x(n)
  x = 2 * x
end subroutine twice
