Program exo11
    implicit none
    real(8),dimension(:),allocatable  ::V1,V2
    real(8),dimension(:,:),allocatable::A,B
    integer                           ::n,i,j
    print*,'entrer la taille '
    read*,n
    allocate(V1(-6:n-7),V2(n),A(n,n),B(n,n))
    do i=-6,n-7
        V1(i)=(4*i-(-1)**i)
    end do
    do i=1,n
        V2(i)=(7*(i-10))
    end do
    do j=1,n
        do i=1,n
            B(i,j)=V2(i)+V2(j)
            A(i,j)=V1(i-7)+V2(j)
        end do
    end do
    if (n>2) then
        print*,A(1,3)
        print*,B(2,2)
    end if
    deallocate(A,B,V1,V2)
end program
