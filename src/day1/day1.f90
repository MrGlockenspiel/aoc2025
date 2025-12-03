module day1
    implicit none
    private

    public :: solutions
contains
    subroutine rotate(dial, input, counter, counter2)
        integer, intent(inout) :: dial, counter, counter2
        character(len=*), intent(in) :: input
        integer :: stat, change, i

        integer :: direction, rotation

        if (len(input) .lt. 2) return
        
        select case (input(1:1))
            case ('R')
                direction = 1
            case ('L')
                direction = -1
            case default
                print *, "invalid direction, expected 'L' or 'R'"
                return
        end select

        read(input(2:), *, iostat=stat) rotation
        
        if (stat .ne. 0) then
            print *, "failed to convert input '", input(2:), "' to integer"
            return
        end if

        do i = 1, abs(rotation)
            dial = dial + direction

            if (dial .eq. 100) dial = 0
            if (dial .eq. -1)  dial = 99

            if (dial .eq. 0) counter2 = counter2 + 1
        end do

        if (dial .eq. 0) counter = counter + 1
    end subroutine

    subroutine solutions
        integer :: dial, counter, counter2
        integer :: fd, stat
        character(len=64) :: line

        dial = 50
        counter = 0
        counter2 = 0
        
        open(newunit=fd, file="inputs/day1.txt", action="read", iostat=stat)
        
        do 
            read(fd, '(A)', iostat=stat) line
            if (stat .ne. 0) exit

            call rotate(dial, line, counter, counter2)
        end do

        close(fd)

        print *, "day 1 part 1: ", counter
        print *, "day 1 part 2: ", counter2
    end subroutine
end module
