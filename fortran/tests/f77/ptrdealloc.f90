! DEALLOCATE frees only what ALLOCATE made (F90 6.3.3.2): a pointer to a
! TARGET or to a section is refused, a component's copy is freed
program ptrdealloc
  implicit none
  type bag
    integer, allocatable :: a(:)
  end type bag
  type(bag) :: x, y
  integer, target :: t(4)
  integer, pointer :: p(:), q(:)
  integer :: st
  allocate (x%a(3))
  x%a = (/ 1, 2, 3 /)
  y = x
  deallocate (y%a, stat=st)
  print *, st, allocated(y%a), x%a
  p => t
  st = 0
  deallocate (p, stat=st)
  print *, st > 0, associated(p)
  allocate (q(6))
  p => q(2:4)
  st = 0
  deallocate (p, stat=st)
  print *, st > 0
  deallocate (q, stat=st)
  print *, st, associated(q)
end program ptrdealloc
