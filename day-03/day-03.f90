program day03
    implicit none
    
    integer :: io, ios, ncols
    character(1), allocatable :: cells(:,:)
    integer, allocatable :: grid(:,:)
    character(256) :: fmt


    character(1024) :: line
 
    open (newunit=io, file="input.txt", status="old", action="read", form="formatted")


    read(io, *, iostat=ios) line
    ncols = len_trim(line)
    allocate(cells(ncols,ncols))

    rewind(io)
 
    write (fmt, '("(", i0, "a1)")') ncols
    read (io, fmt, iostat=ios) cells
    close (io)

    grid = merge(1,0,cells=='#')

    print *, grid


 
end program day03