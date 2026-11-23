! 7.4 1D Poisson: phi''=-rho/eps0, phi(0)=phi(1)=0
! rho/eps0=2 => exact phi=x*(1-x)
program poisson
 implicit none
 integer,parameter::n=99
 integer::i
 real(8)::h,x,phi(0:n+1),a(n),b(n),c(n),d(n),fac
 h=1d0/(n+1)
 a=-1d0;b=2d0;c=-1d0;d=2d0*h*h
 do i=2,n
  fac=a(i)/b(i-1)
  b(i)=b(i)-fac*c(i-1)
  d(i)=d(i)-fac*d(i-1)
 end do
 phi(0)=0d0;phi(n+1)=0d0
 phi(n)=d(n)/b(n)
 do i=n-1,1,-1
  phi(i)=(d(i)-c(i)*phi(i+1))/b(i)
 end do
 open(10,file='poisson.csv',status='replace')
 write(10,'(a)')'x,phi_numeric,phi_exact'
 do i=0,n+1
  x=i*h
  write(10,'(3(es22.13,:,","))')x,phi(i),x*(1d0-x)
 end do
 close(10)
 print *,'Saved poisson.csv'
end program
