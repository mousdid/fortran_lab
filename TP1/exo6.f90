program dichotomie
        Implicit none
        Real(8):: a,b,m
        a=9.
        b=20.
        m=((a+b)/2)
        do while (ABS(SQRT(10*m)-10)>10**(-2))
            if (((SQRT(10*a)-10)*(SQRT(10*m)-10))<0) then
                b=m
                m=((a+b)/2)
            else
                a=m
                m=((a+b)/2)
            end if
        end do
        print*,m
end program
