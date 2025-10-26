program calcul_Sk
        implicit none
        integer(8)::k,n,l,s
        Real(4)::sk,sk1
        print*,"entrer k"
        read*,k
        n=100
        sk=0
        sk1=1
        do while (((sk1-sk)/=0) .AND. (sk<=10**10))
            do l=1,n
                sk=sk+l**k
            end do
            do s=1,n+1
                sk1=sk1+s**k
            end do
        end do
        print*,"sk=",sk



end program
