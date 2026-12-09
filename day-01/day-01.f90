program day01

   implicit none

   integer :: io, ios, n, loop
   integer, allocatable :: nums(:), counts(:)

   open (newunit=io, file="input.txt", status="old", action="read", form='formatted')

   n = 0
   do
      read (io, *, iostat=ios)
      if (ios /= 0) exit
      n = n + 1
   end do

   allocate (nums(n))
   rewind (io)
   do loop = 1, n
      read (io, *) nums(loop)
   end do

   close (io)

   allocate (counts(maxval(nums)))
   counts = 0

   do loop = 1, n
      counts(nums(loop)) = counts(nums(loop)) + 1
   end do

   print *, 'Part 1:', product(top3(counts, 1))
   print *, 'Part 2:', product(top3(counts, 2))

contains
   function top3(array, part) result(idx)
      integer, intent(in) :: array(:)
      integer, intent(in) :: part
      integer i, j
      integer :: idx(3)

      idx = 0
      do i = 1, size(array)
         if (array(i) == 0) cycle
         do j = 1, 3
            if (idx(j) == 0) then
               idx(j) = i
               exit
            else if (merge(array(i) > array(idx(j)), array(i) < array(idx(j)), part == 1)) then
               idx(j + 1:3) = idx(j:2)
               idx(j) = i
               exit
            end if
         end do
      end do
   end function top3

end program day01
