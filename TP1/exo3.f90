program somme
        Implicit none
        Real(8)::s_10
        integer::j
        s_10=0
        do j=1,10,1
            s_10=s_10+cos((3.4*j*ATAN(Real(1)))*2)
        end do
        print*,s_10
end program
