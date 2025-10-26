program exo2
        implicit none
        integer,parameter::PR=8
        integer          ::a
        real(PR)         ::b

        print*,'entrer n'
        read*,a
        b=un(a)
        print*,'le nieme terme est' ,b




    contains
        recursive function un(n) result(U_n)
            integer,    intent(in)::n
            real(PR)              ::U_n
            if (n==1) then
                U_n=1._PR
            elseif (n==2) then
                U_n=3._PR
            else
             U_n=(1._PR/un(n-2))+un(n-1)
            end if
        end function un



end program
