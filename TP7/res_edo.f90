program res_edo
    use constantes_mod
    use shema_mod
    use edo_mod
    implicit none
    type(edo_type)                   ::edo
    type(rk_type)                    ::rk
    real(PR),dimension(:),allocatable::u
    real(PR)                         ::t
    integer                          ::n,i
    call init_edo(edo)
    call init_rk
    allocate(u(edo%dim))
    n=int(edo%tfin/edo%deltat)
    edo%deltat=edo%tfin/n
    open(unit=3,file='Resultats.dat',action='write',status='unknown')
    u=edo%u0
    do i=0,n
        write(3,*),i*edo%deltat,u
        call un_pas_temps(u,edo,rk)
    end do
    call free_edo(edo)
















end program
