program recurrence
        Implicit none
        integer::u_100,j
        u_100=3
        do j=2,u_100
            if (u_100>0) then
                u_100=u_100-4
            else
                u_100=3
            end if
        end do
        print*,u_100
end program
