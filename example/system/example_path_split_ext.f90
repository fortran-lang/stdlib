! Usage of split_ext
program example_path_split_ext
    use stdlib_system, only: base_name, split_ext
    character(len=:), allocatable :: root, ext

    call split_ext('data/run1.csv', root, ext)
    print *, root // ' + ' // ext
    ! data/run1 + .csv

    ! Only the last extension is split off
    call split_ext('archive.tar.gz', root, ext)
    print *, root // ' + ' // ext
    ! archive.tar + .gz

    ! Leading dots do not start an extension
    call split_ext('.bashrc', root, ext)
    print *, root // ' + ' // ext
    ! .bashrc +

    ! Name a related file after the file name, with another extension
    call split_ext(base_name('data/run1.csv'), root, ext)
    print *, root // '.log'
    ! run1.log
end program example_path_split_ext
