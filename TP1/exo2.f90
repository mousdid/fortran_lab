program deuxiemeprogramme
        Implicit none
        integer(8)::n
        print*,"entrer n"
        read*,n
        print*,"n+1",n+1
        print*,"n au carre",n**2
        print*,"inverse de n ",1./n
        print*,"n+1.5",n+1.5_10
        print*,"cos(n)",COS(Real(n))
        print*,"puissance de 2",2**n
end program
