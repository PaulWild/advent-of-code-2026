program day03
    implicit none

    integer :: io, ncols, n, totals, rot
    character(1), allocatable :: cells(:,:)
    logical, allocatable :: grid(:,:)
    integer, allocatable :: sqaureMask(:,:)
    character(256) :: fmt
    character(1024) :: line
 
    open (newunit=io, file="input.txt", status="old", action="read", form="formatted")

    read(io, '(a)') line
    ncols = len_trim(line)
    allocate(cells(ncols,ncols))
    allocate(sqaureMask(ncols,ncols))

    rewind(io)
 
    write (fmt, '("(", i0, "a1)")') ncols
    read (io, fmt) cells
    close (io)

    grid = cells=='#'

    totals = 0
    do n=1,ncols-1       
        totals = totals + count(grid(:ncols-n,:ncols-n) .and. grid(1+n:,:ncols-n) &
            .and. grid(1+n:,1+n:) .and. grid(:ncols-n,1+n:))
    end do 

    print *, "Part 1:", totals

    totals = 0
    !  I stared into the abyss, and the maadness consumed me
    do n=1,ncols-1 
        do rot=0, n-1       
            totals = totals + count(grid(1+rot:ncols-n+rot, :ncols-n)    &
            .and. grid(1+n:, 1+rot:ncols-n+rot)                          &
            .and. grid(1+n-rot : ncols-rot, 1+n:)                        &
            .and. grid(:ncols-n,1+n-rot:ncols-rot))
        end do
    end do 

    print *, "Part 2:", totals

end program day03