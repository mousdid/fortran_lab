program racines
        implicit none
        real(8)::a,b,c,delta
        complex(8)::racine1,racine2
        print *,"entrer a"
        read *,a
        print *,"entrer b"
        read *,b
        print *,"enter c"
        read *,c
        delta=b**2-4*a*c
        if (a==0) then
            if (b==0) then
                print*,"pas de racine"
            else
                print*,"le monome admet une racine"
                print*,-c/b
            end if
        else
            if (delta>0) then
                racine1=(-b+sqrt(delta))/2
                racine2=(-b-sqrt(delta))/2
                print *,"le polynome admet deux racines dans R"
                print *,"racine1=",Real(racine1)
                print *,"racine2=",Real(racine2)
            else if (delta==0) then
                print *,"le polynome admet une racine double"
                print *,"racine double=",Real(racine1)
            else if (delta<0) then
                racine1=(complex(-b,-sqrt(-delta)))/2*a
                racine2=(complex(-b,sqrt(-delta)))/2*a
                print *,"le polynome admet deux racines complexes"
                print *,"racine1=",racine1
                print *,"racine2=",racine2
            end if
        end if






end program racines
