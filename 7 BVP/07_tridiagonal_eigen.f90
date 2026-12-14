
program eigenvalues_simple
    implicit none
    integer :: m, it
    real(8) :: left, right, mid, fl, fm, pi

    pi = acos(-1.0d0)

    ! Gi barame prvite tri sopstveni vrednosti
    do m = 1, 3

        ! Intervali: (3,4), (6,7), (9,10)
        left = 3.0d0*m
        right = left + 1.0d0

        fl = endpoint(left)

        ! Metod na bisekcija
        do it = 1, 100

            mid = (left + right)/2.0d0
            fm = endpoint(mid)

            ! Dali e zadovolen granicniot uslov?
            if (abs(fm) < 1.0d-10) exit
            if (right-left < 1.0d-10) exit

            ! Izbor na polovina od intervalot
            if (fl*fm < 0.0d0) then
                right = mid
            else
                left = mid
                fl = fm
            end if

        end do

        ! Reden broj, numericko i tocno lambda
        print *, m, mid**2, (m*pi)**2

    end do

contains

    function endpoint(k) result(f)

        real(8), intent(in) :: k
        real(8) :: f, h, a, y(0:400)
        integer :: i

        h = 1.0d0/400
        a = (h*k)**2/12.0d0

        ! Pocetni uslovi: y(0)=0, y'(0)=1
        y(0) = 0.0d0

        ! Vtora tocka so Taylorov razvoj
        y(1) = h - k**2*h**3/6.0d0 &
                 + k**4*h**5/120.0d0

        ! Integriranje so metodot na Numerov
        do i = 1, 399

            y(i+1) = (2*(1-5*a)*y(i) &
                     -(1+a)*y(i-1))/(1+a)

        end do

        ! Vrednost na funkcijata vo x=1
        f = y(400)

    end function endpoint

end program eigenvalues_simple
