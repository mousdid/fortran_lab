program lagrange
        implicit none
        integer,parameter::PR=8
        real(PR)         ::a,b,val_p
        real(PR),dimension(0:1000)::m,diff_fxi_pxi
        integer                   ::i,nbr_interpol
        real(PR),dimension(:),allocatable::xi,fxi
        print*,'entrer a'
        read*,a
        print*,'entrer b'
        read*,b
        !a=-4*atan(1._PR)
        !b=12*atan(1._PR)


        do i=0,1000
            m(i)=a+i*(b-a)/1000
        end do
        print*,m(0),m(1),m(2),m(998),m(999),m(1000)
        print*,f(m(0)),f(m(1)),f(m(2)),f(m(998)),f(m(999)),f(m(1000))
        print*,'entrer m _points dinterpol'
        read*,nbr_interpol
        allocate(xi(0:nbr_interpol),fxi(0:nbr_interpol))
        call itp_points(a,b,nbr_interpol,xi,fxi)
        print*,xi
        print*,fxi
        do i=0,1000
            val_p=lagrange_itp_poly(m(i),xi,fxi)
            diff_fxi_pxi(i)=abs(f(m(i))-val_p)
        end do
        print *,diff_fxi_pxi
        open(unit=1,file='poly_lagrange.dat',status='unknown')
        do i=1,1000
            write(1,*) m(i),lagrange_itp_poly(m(i),xi,fxi),f(m(i))
        end do
        close(1)








    contains
        function f(x) result(res)
            real(PR),intent(in)::x
            real(PR)           ::res
            res=1._PR/(1+x**2)
        end function


        subroutine itp_points(a,b,nbr_interpol,xi,fxi)
            integer,intent(in)::nbr_interpol
            real(PR),intent(in)::a,b
            real(PR),dimension(0:),intent(out)::xi,fxi
            integer::i
            do i=0,nbr_interpol
                xi(i)=(a+b)/2+((b-a)/2)*cos(((2._PR*i-1)*4*atan(1._PR))/nbr_interpol+1)
                fxi(i)=f(xi(i))
            end do
        end subroutine

        function lagrange_basis_poly(x,i,tab_pts_interpol) result(i_base)
            real(PR),intent(in)::x
            integer,intent(in)::i
            real(PR),dimension(0:),intent(in)::tab_pts_interpol
            real(PR)                         ::i_base
            integer                          ::j
            if (i>=0 .AND. i<=size(tab_pts_interpol)) then
                i_base=1
                do j=0,i-1
                i_base=i_base*(x-tab_pts_interpol(j))/(tab_pts_interpol(i)-tab_pts_interpol(j))
                end do
                do j=i+1,size(tab_pts_interpol)-1
                i_base=i_base*(x-tab_pts_interpol(j))/(tab_pts_interpol(i)-tab_pts_interpol(j))
                end do
            else
                print*,'error'
            end if
        end function

        function lagrange_itp_poly(x,tab_pts_interpol,val_pts_interpol) result(val_p)
            real(PR),intent(in)::x
            real(PR),dimension(0:),intent(in)::tab_pts_interpol,val_pts_interpol
            real(PR)                         ::val_p
            integer                          ::i
            val_p=0
            do i=0,size(tab_pts_interpol)-1
                val_p=val_p+val_pts_interpol(i)*lagrange_basis_poly(x,i,tab_pts_interpol)
            end do
        end function






end program
