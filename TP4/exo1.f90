program exo1
        implicit none
        integer,parameter::PR=8
        integer          ::a
        real(PR)         ::b
        do a=1,10
            call compute_un(a,b)

            print*,'le terme pour n=',a,'est',b
        end do
    contains
        Subroutine compute_un(n,U_n)
            integer    ,intent(in)       ::n
            real(PR)   ,intent(out)      ::U_n
            U_n=(1._PR/(n-2))+COS(Real(n))
        end Subroutine compute_un





end program
