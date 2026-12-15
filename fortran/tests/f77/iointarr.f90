! internal files: ALLOCATABLE, adjustable, assumed-shape and component arrays
program iointarr
  implicit none
  type pt
    character(len=6) :: c(3)
    character(len=8) :: one
  end type pt
  type(pt) :: p
  character(len=6), allocatable :: a(:)
  character(len=6) :: b(2,2)
  integer :: i, n, m(2,3)
  real, allocatable :: r(:)
  allocate (a(3), r(5))
  write (a, '(i3)') 1, 2, 3
  print *, a
  call s(b, 2)
  print *, b
  call t(b(:, 1))
  print *, b
  write (p%one, '(i4)') 77
  print *, p%one
  write (p%c, '(a)') 'x', 'y'
  print *, p%c(1), p%c(2)
  write (a(2)(2:4), '(i3)') 555
  print *, a
  read (a, *) i, n
  print *, i, n
  inquire (iolength=n) m(:, 2:3), r, p%c, (i, i = 1, 4)
  print *, n
contains
  subroutine s(c, n)
    integer, intent(in) :: n
    character(len=*), intent(out) :: c(n, n)
    write (c, '(i2)') 1, 2, 3, 4
  end subroutine s
  subroutine t(c)
    character(len=*), intent(out) :: c(:)
    write (c, '(i2)') 8, 9
  end subroutine t
end program iointarr
