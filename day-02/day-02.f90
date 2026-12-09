program day02
   use aoc_helpers

   implicit none

   integer :: io, ios, counts(6) = 0, s = 1,  i
   character(:), allocatable :: prog, rearranged_prog
   character(6) :: roygbv = "roygbv"
   character(6) :: roygbv_ordered = "rvbgyo"
   character(1) :: instruction

   character(1024) :: line

   open (newunit=io, file="input.txt", status="old", action="read", form="formatted")

   read (io, *, iostat=ios) line
   prog = trim(line)
   close (io)

   print *, "Part 1:", calculateDistance(prog, roygbv)

   rearranged_prog = prog
   do i = 1, len(prog)
      instruction = prog(i:i)
      counts(index(roygbv_ordered, instruction)) = counts(index(roygbv_ordered, instruction)) + 1
   end do

   do i = 1, size(counts)
      if (counts(i) .ne. 0) then
         rearranged_prog(s:(s + counts(i) - 1)) = repeat(roygbv_ordered(i:i), counts(i))
         s = s + counts(i)
      end if

   end do

   print *, "Part 2:", calculateDistance(rearranged_prog, roygbv)

end program day02
