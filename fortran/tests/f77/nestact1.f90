! a function reference with an array section, inside another call's actual
program nestact1
  implicit none
  real :: a(3)
  double precision :: y
  a = (/ 1.0, 2.0, 3.0 /)
  y = half(a(1:3:2))
  print *, y
  print *, half(a(1:3:2))
  call note(half(a(1:3:2)))
  call note(2*half(a(1:3:2)))
  call both(half(a(1:2)), half(a(1:3:2)))
contains
  function half(v)
    real, intent(in) :: v(:)
    double precision :: half
    half = sum(v) / 2
  end function half
  subroutine note(x)
    double precision, intent(in) :: x
    print *, x
  end subroutine note
  subroutine both(x, y)
    double precision, intent(in) :: x, y
    print *, x, y
  end subroutine both
end program nestact1
