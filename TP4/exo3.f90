program exo3
        implicit none
        integer,parameter::PR=8
        integer          ::nmax
        real(PR)         ::seuil,sup
        logical          ::exist
        print*,'entrer nmax'
        read*,nmax
        print*,'entrer le reel seuil'
        read*,seuil

        call terme_sup_seuil(nmax,seuil,sup,exist)
        if (exist.eqv..False.)then
            print*,'la valeur n est pas atteinte'
        else
            print*,'la valeur est',sup
        end if


    contains
        Subroutine terme_sup_seuil(nmax,seuil,sup,exist)
            integer,intent(in)::nmax
            real(PR),intent(in)::seuil
            real(PR),intent(out)::sup
            logical,intent(out)::exist
            integer            ::i
            if (un(nmax)<seuil)then
                exist=.FALSE.
            else
                i=nmax
                do while (un(i)>=seuil)
                    i=i-1
                exist=.TRUE.
                sup= un(i)
                end do
            end if
        end Subroutine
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
