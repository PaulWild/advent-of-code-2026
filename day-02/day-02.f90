program day02
   implicit none

   character(*), parameter :: wheel = "roygbv"
   character(*), parameter :: order = "rvbgyo"
   integer :: io, i
   character(1024) :: line
   character(1), allocatable :: chars(:)

   open (newunit=io, file="input.txt", status="old", action="read")
   read (io, '(a)') line
   close (io)

   chars = transfer(trim(line), "a", len_trim(line))

   print *, "Part 1:", distance(chars)
   print *, "Part 2:", distance([(pack(chars, chars == order(i:i)), i = 1, len(order))])

contains

   pure integer function distance(c)
      character(1), intent(in) :: c(:)
      integer, allocatable :: pos(:)

      pos = [1, index(wheel, c)]
      distance = sum(modulo(pos(2:) - pos(:size(pos)-1) - 1, len(wheel)) + 1)
   end function distance

end program day02