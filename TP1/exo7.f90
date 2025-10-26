program newton
        Implicit none
        Real(8)::s,h
        h=10**(-2)
        s=3.
        do while (AbS(s**5+2*s**2-10)>10**(-2))
            s=s+2*h*(s**5+2*s**2-10)/(((s+h)**5+2*(s+h)**2-10)-((s-h)**5+2*(s-h)**2-10))
        end do
        print*,s
end program
