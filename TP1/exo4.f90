program somme
    Implicit none
    integer::j,s_26
    s_26=0
    do j=1,26
        s_26=s_26+20*j
    end do
    print*,s_26
end program
