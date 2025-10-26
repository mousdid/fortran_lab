module quadrature
        use constantes
        implicit none







    contains
        function quad(a,b,n,meth) result(val_approche)
            real(PR),intent(in)::a,b
            integer,intent(in)::n,meth
            integer           ::i,j
            real(PR)          ::val_approche,h,res
            real(PR),dimension (:),allocatable::subdivision,poids,points_quadrature_elementaire
            h=(b-a)/n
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
            case(4)
                allocate(subdivision(0:n),poids(3),points_quadrature_elementaire(3))
                poids(1)=1/3._PR
                poids(2)=4/3._PR
                poids(3)=1/3._PR
                points_quadrature_elementaire(1)=-1._PR
                points_quadrature_elementaire(2)=0._PR
                points_quadrature_elementaire(3)=1._PR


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
        end function quad

        function f(x) result(res)
            real(PR),intent(in)::x
            real(PR)           ::res
            res=1._PR/(x)!valeur de la fonction
        end function f


        subroutine g(i,t,h,subdivision,res)
            integer,intent(in)::i
            real(PR),intent(in)::t,h
            real(PR),dimension(0:),intent(in)::subdivision
            real(PR),intent(out)::res
            res=f(subdivision(i)+(h/2._PR)*(1._PR+t))
        end subroutine g


        function err_quad(a,b,n,integrale_exacte,meth) result(erreur)
            real(PR),intent(in)::a,b,integrale_exacte
            integer,intent(in)::n,meth
            real(PR):: erreur
            erreur=abs(quad(a,b,n,meth)-integrale_exacte)
        end function err_quad








end module
