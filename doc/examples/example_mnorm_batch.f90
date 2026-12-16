program example_mnorm_batch
    use stdlib_linalg, only: mnorm
    use stdlib_kinds, only: sp
    implicit none
    real(sp) :: b(3,3,4), nb(4)
    integer :: i

    do i = 1, 4
        b(:,:,i) = i * reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])
    end do

    ! Compute the infinity norm of each matrix (18, 36, 54, 72).
    nb = mnorm(b, 'inf', dim=[1,2])
    print *, "Infinity norms of matrices in b:", nb
end program example_mnorm_batch
