program act
  implicit none
  intrinsic sin, dsqrt, iabs, amod, isign, len, index, cabs, alog, nint, abs, exp, mod, idim, atan2, aint, tan, dprod, csin, aimag, conjg, dint
  call r1(sin, 0.5); call r1(alog, 2.0); call r1(abs, -3.5); call r1(exp, 1.0); call r1(aint, 2.7); call r1(tan, 0.5)
  call d1(dsqrt, 2d0); call d1(dint, 2.5d0)
  call i1(iabs, -4)
  call r2(amod, 7.5, 2.0); call r2(atan2, 1.0, 2.0)
  call i2(isign, 5, -1); call i2(mod, 17, 5); call i2(idim, 5, 3)
  call c1(len, 'hello')
  call c2(index, 'hello', 'l')
  call z1(cabs, (3.0, 4.0)); call z1(aimag, (3.0, 4.0))
  call n1(nint, 2.6)
contains
  subroutine r1(f, x); real, external :: f; real :: x; print *, f(x); end subroutine
  subroutine d1(f, x); double precision, external :: f; double precision :: x; print *, f(x); end subroutine
  subroutine i1(f, x); integer, external :: f; integer :: x; print *, f(x); end subroutine
  subroutine r2(f, x, y); real, external :: f; real :: x, y; print *, f(x, y); end subroutine
  subroutine i2(f, x, y); integer, external :: f; integer :: x, y; print *, f(x, y); end subroutine
  subroutine c1(f, x); integer, external :: f; character(*) :: x; print *, f(x); end subroutine
  subroutine c2(f, x, y); integer, external :: f; character(*) :: x, y; print *, f(x, y); end subroutine
  subroutine z1(f, x); real, external :: f; complex :: x; print *, f(x); end subroutine
  subroutine n1(f, x); integer, external :: f; real :: x; print *, f(x); end subroutine
end program act
