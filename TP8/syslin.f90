program syslin
    use constantes
    use algebre
    implicit none
    real(PR),dimension(:,:),allocatable::A,M,L,U
    integer                            ::i,j,n
    logical                            ::erreur
    n=2
    allocate(A(n,n),L(n,n),U(n,n),M(n,n))
    open(unit=1,file='matrice.dat',status='unknown')
    do i=1,n
        read(1,*) A(i,:)
    end do

    call reslu(M,b,x)
    deallocate(M)
    print*,'la matrice L'
    call affiche(L)
    print*,'la matrice U'
    call affiche(U)
    deallocate(L,U)
    allocate(L(n,n))
    call chol(A,L,erreur)
    if (erreur .eqv. .TRUE.)then
        print*,'la matrice L'
        call affiche(L)
        print*,'la matrice Lt'
        call affiche(transpose(L))
    else
        print*,'erreur'
    end if

    deallocate(L)





end program
