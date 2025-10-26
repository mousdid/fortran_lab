module edo_mod
    use constantes_mod

    implicit none
    type edo_type
        integer   :: case_edo,dim,nbparams,sch
        real(PR)  ::deltat,tfin
        real(PR),dimension(:),allocatable::U0,params
    end type edo_type




contains
    subroutine init_edo(edo)
        type(edo_type),intent(inout)     ::edo
        open(unit=1,file='Parameter.dat',action='read',status='unknown')
        read(1,*) edo%case_edo
        read(1,*) edo%dim
        read(1,*) edo%nbparams
        read(1,*) edo%deltat
        read(1,*) edo%tfin
        allocate(edo%U0(edo%dim),edo%params(edo%nbparams))
        read(1,*) edo%U0
        read(1,*) edo%params
        read(1,*) edo%sch
        close (1)
    end subroutine
    subroutine free_edo(edo)
         type(edo_type),intent(inout)      ::edo
         deallocate(edo%U0,edo%params)
    end subroutine free_edo
    subroutine f(v,edo,res)
            real(PR),dimension(:),intent(in)  ::v
            type(edo_type),intent(in)               ::edo
            real(PR),dimension(size(v)),intent(out) ::res
            select case(edo%case_edo)
            case(1)
                res=v
            case(2)
                res(1)=v(1)-v(1)*v(2)
                res(2)=v(1)*v(2)-v(2)
            case(3)
                res(1)=10._PR*(v(1)-v(2))
                res(2)=v(1)*(28._PR-v(3))-v(2)
                res(3)=v(1)*v(2)-(8._PR/3)*v(3)
            case(4)
            !open(unit=2,file='k/m',action='read',status='unknown')
                res(1)=-(2.6_PR*10**(-4)/5.314_PR)*sqrt(v(1)**2+v(2)**2)*v(1)
                res(2)=-(2.6_PR*10**(-4)/5.314_PR)*sqrt(v(1)**2+v(2)**2)*v(2)-9.81_PR
                res(3)=v(1)
                res(4)=v(2)
            end select
    end subroutine f




















end module
