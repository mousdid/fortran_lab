program difference_divisee
        implicit none
        integer,parameter::PR=8
        real(PR),dimension(:,:),allocatable::coeff_dd
        real(PR),dimension(:),allocatable  ::points_interpol
        real(PR),dimension(0:1000)::Tab
        real(PR)             ::x,val_p,a,b,err
        integer              ::m,i
        print*,'entrer m'
        read*,m
        a=-4*atan(1._PR)
        b=12*atan(1._PR)
        open(unit=1,file='difference_divise',form='formatted',status='unknown',action='write')
        allocate(points_interpol(0:m),coeff_dd(0:m,0:m))
        do i=0,m
            points_interpol(i)=(a+b)/2+((b-a)/2)*cos((2*i-1)*4*atan(1._PR)/(m+1))
        end do

        call init_coeff_dd(coeff_dd,points_interpol)
        do i=0,1000
            tab(i)=a+i*(b-a)/1000
            call p(tab(i),coeff_dd,val_p)
            err=abs(val_p-f(tab(i)))
            write(1,*) tab(i),val_p,err


        end do
        close(1)
        deallocate(points_interpol,coeff_dd)















    contains
        function f(x) result(res)
            real(PR),intent(in)::x
            real(PR)           ::res
            res=cos(x)!fonction
        end function

        subroutine init_coeff_dd(coeff_dd,points_interpol)
            real(PR),dimension(:,:),intent(inout)::coeff_dd
            real(PR),dimension(:),intent(in)    ::points_interpol
            integer                           ::i,k,m
            m=size(points_interpol)
            do k=0,m
                do i=0,m
                    coeff_dd(i,k)=0
                end do
            end do
            do k=0,m
                do i=0,m
                    if (k==0) then
                        coeff_dd(i,k)=f(points_interpol(i))
                    elseif (k>i) then
                        coeff_dd(i,k)=0
                    else
                        coeff_dd(i,k)=(coeff_dd(i,k-1)-coeff_dd(i-1,k-1))/(points_interpol(i)-points_interpol(i-k))
                    end if
                end do
            end do
        end subroutine init_coeff_dd

         subroutine p(x,coeff_dd,val_p)
            real(PR),dimension(:,:),intent(in)::coeff_dd
            real(PR),intent(in)::x
            real(PR),intent(out)::val_p
            integer             ::m,i,j
            real(PR)            ::newton
            val_p=0
            do i=0,m
                newton=1
                if (i>0) then
                    do j=0,i-1
                        newton=newton*(x-points_interpol(j))
                    end do
                end if
                val_p=val_p+coeff_dd(i,i)*newton
            end do
        end subroutine p

end program
