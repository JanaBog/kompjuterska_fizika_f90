! 7.3.1 Numerov: y''=-k^2*y+r, here k=pi,r=0
! y(0)=0, y'(0)=pi => y(x)=sin(pi*x)
program numerov
 implicit none
 integer,parameter::n=200
 integer::i
 real(8)::h,k,y(0:n),x,a

 h=1d0/n;k=acos(-1d0) ! Presmetka na pi
 y(0)=0d0

 ! Taylor start through h^5
 y(1)=k*h-(k*h)**3/6d0+(k*h)**5/120d0 !Ni treba y_i+1, odnosno vtorata tocka
 a=h*h*k*k/12d0 !Faktor od metodot

 open(10,file='numerov.csv',status='replace')
 write(10,'(a)')'x,y_numeric,y_exact'
 write(10,'(3(es22.13,:,","))')0d0,y(0),0d0
 write(10,'(3(es22.13,:,","))')h,y(1),sin(k*h)
 
 do i=1,n-1
  y(i+1)=(2d0*(1d0-5d0*a)*y(i)-(1d0+a)*y(i-1))/(1d0+a) !Metodot
  x=(i+1)*h
  write(10,'(3(es22.13,:,","))')x,y(i+1),sin(k*x)
 end do
 
 close(10)
 print *,'y(1)=',y(n),' saved numerov.csv'
end program
