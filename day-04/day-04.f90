program day04
   implicit none

   integer :: io, ios, width, accum
   character(32) :: tmp_row
   character(20460) :: full_row
   character(1), allocatable :: row(:), tmp_grid(:, :)

   accum = 0
   open (newunit=io, file="input.txt", status="old", action="read", form="formatted")
   do
      read (io, *, iostat=ios) tmp_row
      if (ios /= 0) exit

      row = transfer(trim(tmp_row), 'a', len_trim(tmp_row))

      do width = 1, size(row)
         tmp_grid = (reshape(row, [width, size(row)/width + 1], ['?']))
         if (isRepeatable(tmp_grid)) then
            accum = accum + width
            exit
         end if
      end do
   end do

   rewind (io)

   print *, 'Part 1:', accum

   full_row = ""

   do
      read (io, *, iostat=ios) tmp_row
      if (ios /= 0) exit

      full_row = trim(full_row)//trim(tmp_row)
   end do

   row = transfer(trim(full_row), 'a', len_trim(full_row))
   accum = 0
   do width = 1, size(row)
      tmp_grid = (reshape(row, [width, size(row)/width + 1], ['?']))
      if (isRepeatable(tmp_grid)) then
         accum = accum + width
         exit
      end if
   end do

   print *, 'Part 2:', accum
contains
   pure logical function isRepeatable(arr) result(res)
      character(1), intent(in) :: arr(:, :)
      integer idx

      logical :: collection(size(arr, DIM=1))

      do concurrent(idx=1:size(collection))
         collection(idx) = all(arr(idx, :) == '?' .or. arr(idx, :) == 'r') &
                           .or. all(arr(idx, :) == '?' .or. arr(idx, :) == 'o') &
                           .or. all(arr(idx, :) == '?' .or. arr(idx, :) == 'y') &
                           .or. all(arr(idx, :) == '?' .or. arr(idx, :) == 'g') &
                           .or. all(arr(idx, :) == '?' .or. arr(idx, :) == 'b') &
                           .or. all(arr(idx, :) == '?' .or. arr(idx, :) == 'v')

      end do

      res = all(collection)

   end function isRepeatable

end program day04
