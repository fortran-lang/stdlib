program example_loadtxt
  use stdlib_io, only: loadtxt
  implicit none
  real, allocatable :: x(:, :)
  character(256) :: srcdir
  integer :: ierr

  call get_command_argument(2, srcdir, status=ierr)
  if (ierr /= 0) srcdir = '.'

  call loadtxt(trim(srcdir) // '/example.dat', x)
  
  ! Can also use list directed format if the default read fails.
  call loadtxt(trim(srcdir) // '/example.dat', x, fmt='*')

  call loadtxt(trim(srcdir) // '/example.csv', x, delimiter=',')

end program example_loadtxt
