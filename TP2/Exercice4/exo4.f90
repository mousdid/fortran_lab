program exercice4
    implicit none
    integer::n1,n2,n3
    complex(8)::j,z_20,z_2009,z_2010
    j=complex(-0.5,sqrt(real(3))/2)
    do n1=1,20
        z_20=j**n1
    end do
    print*,"pour n=20",z_2009

    do n2=1,2009
        z_20=j**n2
    end do
    print*,"pour n=2009",z_2009

    do n3=1,2010
        z_2010=j**n3
    end do
    print*,"pour n=2010",z_2010



















end program exercice4
