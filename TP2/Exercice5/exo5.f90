program exercice5
        implicit none
        type cercle
            real(8)::rayon
            real(8),dimension(2)::centre
        end type cercle
        type (cercle)::c1,c2
        c1%rayon=5
        c1%centre(1)=1
        c1%centre(2)=7
        print*,c1%rayon
        print*, c1%centre










end program exercice5
