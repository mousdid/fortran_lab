program calcul_Skn
        implicit none
        integer(8)::k,n,l
        Real::skn
        print*,"entrer n"
        read*,n
        print*,"entrer k"
        read*,k
        skn=0
        do l=1,n
            skn=skn+l**k
        end do
        print*,"skn est",skn
end program
