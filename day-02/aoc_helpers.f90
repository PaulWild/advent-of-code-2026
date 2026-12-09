module aoc_helpers
   implicit none
   private

   public :: calculateDistance

contains
   function calculateDistance(program, map) result(travelled)
      character(*), intent(in) :: program, map
      integer :: travelled
      integer, allocatable :: pos(:)

      pos = [1, index(map, transfer(program, "a", len(program)))]
      travelled = sum(modulo(pos(2:) - pos(:size(pos)-1) - 1, len(map)) + 1)
   end function calculateDistance
end module aoc_helpers
