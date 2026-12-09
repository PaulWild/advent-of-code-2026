program day02

   implicit none

   integer :: io, counts(6), s, i, travelled
   integer, allocatable :: pos(:)
   character(:), allocatable :: prog, rearranged_prog
   character(6) :: roygbv_ordered = "rvbgyo"
   character(1), allocatable :: chars(:)

   character(1024) :: line

   open (newunit=io, file="input.txt", status="old", action="read", form="formatted")

   read (io, *) line
   prog = trim(line)
   close (io)


   pos = [1, index("roygbv", transfer(prog, "a", len(prog)))]
   travelled = sum(modulo(pos(2:) - pos(:size(pos)-1) - 1, 6) + 1)
   print *, "Part 1:", travelled

   rearranged_prog = prog
   chars = transfer(prog, "a", len(prog))
   do i = 1, 6
      counts(i) = count(chars == roygbv_ordered(i:i))
   end do

   s=1
   do i = 1, size(counts)
         rearranged_prog(s:(s + counts(i) - 1)) = repeat(roygbv_ordered(i:i), counts(i))
         s = s + counts(i)
   end do

   pos = [1, index("roygbv", transfer(rearranged_prog, "a", len(rearranged_prog)))]
   travelled = sum(modulo(pos(2:) - pos(:size(pos)-1) - 1, 6) + 1)
   print *, "Part 2:", travelled
end program day02
