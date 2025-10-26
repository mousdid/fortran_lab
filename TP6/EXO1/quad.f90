Program quad
        implicit none
        Integer,parameter::PR=8
        real(PR)         ::a,b,h,val_approche,res
        integer          ::n,j,i,meth
        real(PR),dimension(:),allocatable::points_quadrature_elementaire,poids,subdivision
        print*,'entrer a'
        read*,a
        print*,'entrer b'
        read*,b
        print*,'entrer n'
        read*,n
        h=(b-a)/n
        print*,'entrer le numéro de la methode'
        read*,meth
        select case (meth)
        case(1)
            allocate(subdivision(0:n),poids(1),points_quadrature_elementaire(1))
            poids(1)=2._PR
            points_quadrature_elementaire(1)=-1._PR
        case(2)
            allocate(subdivision(0:n),poids(1),points_quadrature_elementaire(1))
            poids(1)=2._PR
            points_quadrature_elementaire(1)=0._PR
        case (3)
            allocate(subdivision(0:n),poids(2),points_quadrature_elementaire(2))
            poids(1)=1._PR
            poids(2)=1._PR
            points_quadrature_elementaire(1)=-1._PR
            points_quadrature_elementaire(2)=1._PR
        end select



        do i=0,n
            subdivision(i)=a+i*h
        end do


        val_approche=0._PR
        do i=0,n-1
            do j=1,size(poids)
                call g(i,points_quadrature_elementaire(j),h,subdivision,res)
                val_approche=val_approche+(h/2)*poids(j)*res

            end do
        end do
        deallocate(subdivision,poids,points_quadrature_elementaire)
        print*,'la valeur approche est',val_approche


    contains

        function f(x) result(res)
            real(PR),intent(in)::x
            real(PR)           ::res
            res=1._PR/x!valeur de la fonction
        end function
        subroutine g(i,t,h,subdivision,res)
            integer,intent(in)::i
            real(PR),intent(in)::t,h
            real(PR),dimension(0:),intent(in)::subdivision
            real(PR),intent(out)::res
            res=f(subdivision(i)+(h/2._PR)*(1._PR+t))



        end subroutine

















end program quad
