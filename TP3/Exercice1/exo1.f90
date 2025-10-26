Program exo1
    implicit none
    integer, dimension(2:10,3:5)   ::T1
    integer, dimension(4,1:2,-3:10)::T2
    integer:: i
    !print*, 'rang de T1',rank(T1)
    !print*, 'rang de T2',rank(T2)
    !print*, 'profil de T1'
    write(*,*) (shape(T1)(i),i=1,rank(T1))
    !print*, 'profil de T2'
    !write(*,*) (shape(T2)(i),i=1,rank(T2))
    !print*,'la taille de T1',size(T1)
    !print*,'la taille de T2',size(T2)








end program
