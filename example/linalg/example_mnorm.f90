program example_mnorm
    use stdlib_linalg, only: mnorm
    use stdlib_kinds, only: sp
    implicit none
    real(sp) :: a(3,3), na

    ! Initialize example matrix
    a = reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3])

    ! Compute Euclidean norm of single matrix
    na = mnorm(a, 'Euclidean')
    print *, "Euclidean norm of matrix a:", na
end program example_mnorm
