module aoc_day03
    implicit none
    private
 
    public :: isSquare, isSquareWithRotation
 
 contains
    pure function isSquare(grid, i, j, n) result(is)
        integer :: is
        integer, intent(in) :: i, j,n
        logical, intent(in) :: grid(:,:)
        integer :: ncols

        ncols =  size(grid, 1)
        if (i+n > ncols .or. j+n > ncols) then
            is = 0
        else
            is = merge(1,0,  grid(i,j) .and. grid(i+n,j) .and. grid(i+n,j+n) .and. grid(i,j+n)) 
        end if
    end function isSquare

    pure function isSquareWithRotation(grid, i, j, n) result(is)
        integer :: is
        integer, intent(in) :: i, j,n 
        logical, intent(in) :: grid(:,:)
        integer :: ncols, rot 

        ncols =  size(grid, 1)
         
        is=0
        do rot =0, n-1
            if (i+n-rot > ncols .or. j+n > ncols .or. i-rot < 1) then  
            else     
            ! some weird patterns here
            is = is + merge(1,0,  grid(i,j) .and. grid(i+(n-rot),j+rot) .and. grid(i+n-(2*rot),j+n) .and. grid(i-rot,j+n-rot)) 
            end if
        end do

    end function isSquareWithRotation
end module aoc_day03
    
 

