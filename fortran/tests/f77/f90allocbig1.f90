program ovf2
  real, allocatable :: a(:,:)
  integer, pointer :: p(:,:)
  integer :: st, n
  n = 65536
  allocate (p(n, n), stat=st); print *, st /= 0
  n = -5
  allocate (a(n, 70000), stat=st); print *, st, size(a)
  deallocate (a)
  n = 1073741825
  allocate (a(n, 1), stat=st); print *, st /= 0, allocated(a)
end program
