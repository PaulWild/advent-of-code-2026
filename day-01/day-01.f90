program day01

   implicit none

   integer :: io, ios, i, n
   integer, allocatable :: nums(:), counts(:)

   open (newunit=io, file="input.txt", status="old", action="read", form='formatted')

   n = 0
   do
      read (io, *, iostat=ios)
      if (ios /= 0) exit
      n = n + 1
   end do

   rewind(io)
   allocate(nums(n))
   read (io, *) nums
   close (io)

   allocate (counts(maxval(nums)), source=0)
 
   do i = 1, size(nums)
      counts(nums(i)) = counts(nums(i)) + 1
   end do

   print *, 'Part 1:', product(top3(counts, 1))
   print *, 'Part 2:', product(top3(counts, 2))

contains
   function top3(array, part) result(idx)
      integer, intent(in) :: array(:)
      integer, intent(in) :: part
      integer :: k
      integer :: idx(3)
      logical :: available(size(array))

      available = array > 0
      do k = 1, 3
         if (part == 1) then
            idx(k) = maxloc(array, dim=1, mask=available)
         else
            idx(k) = minloc(array, dim=1, mask=available)
         end if
         available(idx(k)) = .false.
      end do
   end function top3

end program day01
