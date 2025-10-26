program exo4
        implicit none
        integer,dimension(10)::tab1
        integer,dimension(10) ::tab2
        integer,dimension(:),allocatable::tab
        integer               ::n,i,m
        do i=1,10
            tab1(i)=i-1
        end do
        print*,'entrer n'
        read*,n
        call copy_and_add_scalar(n,tab1,tab2)
        print*,'le premier tableau',(tab1)
        print*,'le deuxieme tableau',(tab2)
        print*,'entrer m'
        read*,m
        allocate(tab(m))
        do i=1,m
            tab(i)=(i**2)-1
        end do
        call add_scalar(n,tab)
        print*,'le troixieme tableau',(tab)
        deallocate(tab)




    contains
        subroutine copy_and_add_scalar (n,tab1,tab2)
            integer,intent(in)::n
            integer,dimension(10),intent(in) ::tab1
            integer,dimension(10),intent(out)::tab2
            integer                          ::i
            do i=1,10
                tab2(i)=tab1(i)+n
            end do
        end subroutine copy_and_add_scalar
        subroutine add_scalar(k,tab)
            integer,intent(in)   ::k
            integer,dimension(:),intent(inout)::tab
            integer              ::i
            m=SIZE(tab)
            do i=1,m
                tab(i)=tab(i)+n
            end do
        end subroutine add_scalar

end program
