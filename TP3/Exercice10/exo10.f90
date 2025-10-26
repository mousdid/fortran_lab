program exo10
    implicit none
    integer::i,j,n,m
    real(8),dimension(:,:),allocatable::A,B,R

    print*, 'entrer n'
    read*,n
    print*,'entrer m'
    read*,m
    allocate(A(n,m),B(n,m),R(n,m))
    do j=1,m
        do i=1,n
            a(i,j)=i**j
            b=j**i
        end do
    end do
    where (A==B)
        R=A+B
    elsewhere
        R=A*B
    endwhere
    do i=1,n
        print*,R(i,:)
    end do
    deallocate(A,B,R)
end program
