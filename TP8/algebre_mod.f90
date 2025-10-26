module algebre
    use constantes
    implicit none
contains
    subroutine lu(A,M)
        real(PR),dimension(:,:),intent(in)::A
        real(PR),dimension(size(A,1),size(A,2)),intent(out)::M
        integer                            ::k,n,i
        real(PR),dimension(:,:),allocatable::T
        real(PR),dimension(:),allocatable::S
        n=size(A,1)
        M=A
        do k=1,n-1
            M(k+1:n,k)=(M(k+1:n,k))/M(k,k)
            do i=1,n-k
                allocate(T(n-k,n-k),S(n-k))
                T=M(k+1:n,k+1:n)
                S=M(k+1:n,k)
                T(i,:)=T(i,:)-S(i)*M(k,k+1:n)
                M(k+1:n,k+1:n)=T
                deallocate(T,S)
            end do
        end do
    end subroutine lu

    subroutine chol(A,L,erreur)
        real(PR),dimension(:,:),intent(in)::A
        real(PR),dimension(size(A,1),size(A,2)),intent(out)::L
        logical,intent(out)                            ::erreur
        integer                                        ::i,j,n,k
        real(PR)                                       ::somme,test

        n=size(A,1)
        do i=1,n
            if ((i==1) .AND. A(i,i)>0) then
                L(i,i)=sqrt(A(i,i))
            else
                test=A(i,i)
                somme=0._PR
                do k=1,i-1
                    somme=somme+L(i,k)**2
                end do
                if (((A(i,i)-somme)>0) .AND. (test/=0._PR)) then
                    L(i,i)=sqrt(A(i,i)-somme)
                else
                    test=0._PR
                end if
            end if
            if (test /=0._PR) then
                do j=1,n
                    if(j<i) then
                        L(j,i)=0._PR
                    else if (j>i)then
                        somme=0._PR
                        do k=1,i-1
                            somme=somme+L(i,k)*L(j,k)
                        end do
                        L(j,i)=(A(j,i)-somme)/L(i,i)
                    end if
                end do
            end if
        end do
        if (test==0._PR) then
            erreur=.FAlSE.
        else
            erreur=.TRUE.
        end if
    end subroutine chol

    subroutine affiche(M)
        real(PR),dimension(:,:),intent(in)::M
        integer                           ::i
        do i=1,size(M,1)
            print*,M(i,:)
        end do
    end subroutine affiche

    subroutine reslu(M,b,x)
        real(PR),dimension(:,:),intent(in)::M
        real(PR),dimension(:),intent(in)::b
        real(PR),dimension(:),intent(out)::x
        real(PR),dimension(size(b))::y
        real(PR),dimension(size(M,1),size(M,2))::L,U,A
        integer                                ::i,j,n
        real(PR)                               ::somme
        n=size(M,1)

        call lu(M,A)
        do j=1,n
            do i=1,n
                if (j<i) then
                    L(i,j)=M(i,j)
                    U(i,j)=0._PR
                else if (j==i) then
                    L(i,j)=1._PR
                    U(i,j)=M(i,j)
                else
                    L(i,j)=0._PR
                    U(i,j)=M(i,j)
                end if
            end do
        end do
        do i=1,n
            if (i==1) then
                y(i)=b(i):L(i,i)
            else
                somme=0._PR
                do j=1,i-1
                    somme=somme+b(j)
                end do
                y(i)=(b(i)-somme)/L(i,i)
            end if
        end do
        do i=n,1,-1
            if (i==n) then
                x(i)=y(i)/U(i,i)
            else
                somme=0._PR
                do j=n,n-i
                    somme=somme+y(j)
                end do
                x(i)=(y(i)-somme)/U(i,i)
            end if
        end do
    end subroutine reslu






















end module
