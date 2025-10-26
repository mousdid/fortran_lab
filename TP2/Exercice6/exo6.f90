program approximation_e
        implicit none
        real(8)::e
        integer(8)::n,k,fact
        e=1_8
        do n=1,10
            fact=1
            do k=1,n
                fact=fact*k
            end do
            e=e+(1._8)/fact

        end do
        print*,"e=",e










end program approximation_e
