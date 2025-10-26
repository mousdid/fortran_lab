program  limite
        implicit none
        integer::k
        real(8)::limite_somme
        limite_somme=0
        do k=1,10**3
            limite_somme=limite_somme+(1._8/(k**3))
        end do
        print *, "nombre iterations ",k-1
        print *,"la limite est",limite_somme











end program limite
