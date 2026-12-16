! A module procedure and a generic of more than 16 arguments: the dummies past
! the 16th were taken for neither assumed-shape nor POINTER.
module limargm
  interface g
    module procedure gi, gr
  end interface
contains
  subroutine s(a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20, v, p, c, o)
    integer :: a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20
    integer :: v(:)
    integer, pointer :: p(:)
    character(*) :: c
    integer, optional :: o
    print *, a1, a20, size(v), sum(v), associated(p), size(p), len(c), present(o)
  end subroutine
  subroutine gi(a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20, z)
    integer :: a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20
    integer :: z
    print *, "gi", a20, int(z)
  end subroutine
  subroutine gr(a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20, z)
    integer :: a1, a2, a3, a4, a5, a6, a7, a8, &
    a9, a10, a11, a12, a13, a14, a15, a16, &
    a17, a18, a19, a20
    real :: z
    print *, "gr", a20, int(z)
  end subroutine
end module
program limarg
  use limargm
  integer :: x(5) = (/ 1, 2, 3, 4, 5 /)
  integer, pointer :: q(:)
  allocate (q(3))
  call s(1, 2, 3, 4, 5, 6, 7, 8, &
    9, 10, 11, 12, 13, 14, 15, 16, &
    17, 18, 19, 20, x(1:5:2), q, "hello")
  call s(1, 2, 3, 4, 5, 6, 7, 8, &
    9, 10, 11, 12, 13, 14, 15, 16, &
    17, 18, 19, 20, p=q, c="hi", v=x, o=1)
  call g(1, 2, 3, 4, 5, 6, 7, 8, &
    9, 10, 11, 12, 13, 14, 15, 16, &
    17, 18, 19, 20, 7)
  call g(1, 2, 3, 4, 5, 6, 7, 8, &
    9, 10, 11, 12, 13, 14, 15, 16, &
    17, 18, 19, 20, 8.0)
end program
