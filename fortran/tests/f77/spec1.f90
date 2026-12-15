! The attribute statements ALLOCATABLE and INTENT (F90 5.2.6, 5.2.1),
! beside the attributes; // in a constant expression (F77 6.7)
program spec1
  implicit none
  character(len=*), parameter :: title = 'RESULTS'
  character(len=*), parameter :: full = title // ' OF ' // 'RUN'
  character(len=len(full) + 2) :: framed
  integer :: w, k
  allocatable :: w(:)
  real, dimension(:,:), allocatable :: g
  real :: h
  allocatable h(:)
  allocate (w(3), g(2,2), h(4))
  w = 4; g = 1.5; h = 0.5
  framed = '<' // full // '>'
  print *, full, len(full), ' ', framed
  print *, size(w), sum(g), sum(h), allocated(w)
  call twice(1.5, h(1), k)
  print *, h(1), k
contains
  subroutine twice(a, b, n)
    real :: a, b
    integer :: n
    intent(in) :: a
    intent(out) :: b
    intent (inout) n
    b = 2.0 * a
    n = 7
  end subroutine twice
end program spec1
