module shema_mod
    use constantes_mod
    use edo_mod
    implicit none
    type rk_type
        integer::s
        Real(PR),dimension(:,:),allocatable::A
        real(PR),dimension(:),allocatable::b
    end type





contains
    subroutine un_pas_temps(u,edo,rk)
        real(PR),dimension(:),intent(inout)::u
        type(edo_type),intent(in)        ::edo
        type(rk_type),intent(in)         ::rk
        real(PR),dimension(size(u))      ::res
        real(PR),dimension(size(u),edo%sch)      ::k
        integer                           ::i,j
        real(PR),dimension(size(u))             ::somme
        call f(u,edo,res)

        k(:,1)=res
        do j=2,edo%sch
            somme=u-u
            do i=1,j-1
                somme=edo%deltat*rk%A(j,i)*k(:,i)
            end do
            call f(u+somme,edo,res)
            k(:,j)=res
        end do
        somme=u-u
        do i=1,edo%sch
            somme=edo%deltat*k(:,i)*rk%b(i)
        end do
        u=u+somme
    end subroutine un_pas_temps









    subroutine init_rk(rk,edo)
        type(edo_type),intent(in)::edo
        type(rk_type),intent(inout)      ::rk
        rk%s=edo%sch
        allocate(rk%A(rk%s,rk%s),rk%b(rk%s))
        
    end subroutine init_rk

    subroutine free_rk(rk)
        type(rk_type),intent(inout)::rk
        deallocate(rk%A,rk%b)
    end subroutine free_rk













end module
