program etude_err_quad
        use constantes
        use quadrature
        implicit none
        real(PR)::a,b,val_approche
        integer::n,meth,i,j
        real(PR),dimension(:,:),allocatable::tab_erreur


        print*,'entrer a'
        read*,a
        print*,'entrer b'
        read*,b
        print*,'entrer n'
        read*,n
        print*,'entrer meth'
        print*,'meth=1 rectangles a gauche'
        print*,'meth=2 point milieu'
        print*,'meth=3 trapezes'
        print*,'meth=4 simpson'

        read*,meth
        val_approche=quad(a,b,n,meth)
        print*,'la valeur approche est',val_approche
        print*,'erreur associee est',err_quad(a,b,n,val_exacte,meth)
        allocate(tab_erreur(4,0:nmax))
        do j=1,4
            do i=0,nmax
                tab_erreur(i,j)=err_quad(a,b,2**i,val_exacte,j)
            end do
            print*,tab_erreur(j,:)
        end do
        open(1,file='erreur_rectg.dat',action='write',status='unknown')
        do i=0,nmax
            write(1,*) (b-a)/2**i,err_quad(a,b,2**i,val_exacte,1)
        end do
        close (1)
        open(2,file='erreur_ptmil.dat',action='write',status='unknown')
        do i=0,nmax
            write(2,*) (b-a)/2**i,err_quad(a,b,2**i,val_exacte,2)
        end do
        close (2)
        open(3,file='erreur_trapz.dat',action='write',status='unknown')
        do i=0,nmax
            write(3,*) (b-a)/2**i,err_quad(a,b,2**i,val_exacte,3)
        end do
        close (3)
        open(4,file='erreur_simps.dat',action='write',status='unknown')
        do i=0,nmax
            write(4,*) (b-a)/2**i,err_quad(a,b,2**i,val_exacte,4)
        end do
        close(4)



        deallocate(tab_erreur)



    contains
















end program
