program day03
    use aoc_day03
    
    implicit none

    integer :: io, ios, ncols, i, j, n, totals
    character(1), allocatable :: cells(:,:)
    logical, allocatable :: grid(:,:)
    integer, allocatable :: sqaureMask(:,:)
    character(256) :: fmt


    character(1024) :: line
 
    open (newunit=io, file="input.txt", status="old", action="read", form="formatted")


    read(io, '(a)', iostat=ios) line
    ncols = len_trim(line)
    allocate(cells(ncols,ncols))
    allocate(sqaureMask(ncols,ncols))

    rewind(io)
 
    write (fmt, '("(", i0, "a1)")') ncols
    read (io, fmt, iostat=ios) cells
    close (io)

    grid = cells=='#'

    
    print *, ncols
    
    totals = 0
    do n=1, ncols-1
        do concurrent (i=1:ncols, j=1:ncols)
            sqaureMask(i,j)=isSquare(grid,i,j,n)
        end do
        totals = totals + sum(sqaureMask)
    end do 

    print *, "Part 1:", totals

    totals = 0
    do n=1, ncols-1
        do concurrent (i=1:ncols, j=1:ncols)
            sqaureMask(i,j)=isSquareWithRotation(grid,i,j,n)
        end do
        totals = totals + sum(sqaureMask)
    end do 

    print *, "Part 2:", totals

end program day03