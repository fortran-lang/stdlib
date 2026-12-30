program example_loadnpy
  use stdlib_io_npy, only: load_npy
  implicit none
  real, allocatable :: x(:, :)
  character(256) :: srcdir
  integer :: ierr

  call get_command_argument(2, srcdir, status=ierr)
  if (ierr /= 0) srcdir = '.'

  call load_npy(trim(srcdir) // '/example.npy', x)

end program example_loadnpy
