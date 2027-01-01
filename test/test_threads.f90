!> A loop of a team, by directives alone. On FortOS, where a process has one thread, it tests fortos/fortrt_system.f90:
!> `make test-program` there runs the program that `ffc -fopenmp --system=fortos` makes of this file.
program test_threads
  implicit none
  integer :: i, total, visits(100)
  visits = 0
  total = 0
  !$omp parallel do schedule(dynamic) reduction(+: total)
  do i = 1, size(visits)
    visits(i) = visits(i) + 1
    total = total + i
  end do
  !$omp end parallel do
  if (any(visits /= 1) .or. total /= 5050) error stop 'a part of the loop is missing or done twice'
  print '(a)', 'All threads work'
end program test_threads
