program exo2
    implicit none
    real(kind=8),dimension(10,20)::a,b,c
    integer                      ::i,j
    do j=1,20
        do i=1,10
            a(i,j)=5
        end do
    end do
    do j=1,20
        do i=1,10
            b(i,j)=a(i,j)
        end do
    end do
    do j=1,20
        do i=1,10
            c(i,j)=a(i,j)+sqrt(real(b(i,j)))
        end do
    end do
    do i=1,10
        print*,a(i,:)
    end do
end program
