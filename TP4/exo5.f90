program exo5
         implicit none
         integer,parameter::PR=8
         integer          ::n
         real(PR),dimension(:),allocatable::tab
         n=5
         call dimension_tableau(tab,n)
     contains
         subroutine dimension_tableau(tab,n)
             integer,             intent(in)    ::n
             real(PR),dimension(:),intent(inout)::tab
             n=SIZE(tab)
             RANDOM_NUMBER(tab)
        end subroutine
end program
