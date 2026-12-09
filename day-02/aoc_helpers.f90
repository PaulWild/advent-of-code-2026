module aoc_helpers
   implicit none
   private

   public :: calculateDistance

contains
   function calculateDistance(program, map) result(travelled)
      character(*), intent(in) :: program, map
      character(1) :: instruction
      integer ::  i, tmp_idx, program_idx, travelled

      tmp_idx = 1
      program_idx = 1
      travelled = 0
      do i = 1, len(program)
         instruction = program(i:i)

         tmp_idx = index(map, instruction)

         if (tmp_idx < program_idx) then
            travelled = travelled + (6 - (program_idx - tmp_idx))
         else if (tmp_idx > program_idx) then
            travelled = travelled + tmp_idx - program_idx
         else
            travelled = travelled + 6
         end if

         program_idx = tmp_idx
      end do
   end function calculateDistance
end module aoc_helpers
