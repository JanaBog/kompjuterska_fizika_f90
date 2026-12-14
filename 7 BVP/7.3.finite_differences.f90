! 7.3 Central finite differences: y''=y, y(0)=0, y(1)=1
program finite_differences
 implicit none
 integer,parameter:: n=99 ! Broj na vnatresni tocki 
 real(8)::lower(n),diag(n),upper(n),rhs(n),sol(n),h,x
 integer::i
 
 h=1d0/(n+1)
 
 lower=-1d0;diag=2d0+h*h;upper=-1d0;rhs=0d0 ! Namesto cela matrica, samo tri nizi za trite dijagonali
 rhs(n)=1d0 ! Granicni uslovi
 
 call thomas(n,lower,diag,upper,rhs,sol) ! Resavanje tridijagonalen sistem
 
 open(10,file='finite_differences.csv',status='replace')
 write(10,'(a)')'x,y_numeric,y_exact'
 do i=1,n
  x=i*h
  write(10,'(3(es22.13,:,","))')x,sol(i),sinh(x)/sinh(1d0)
 end do
 close(10)
 print *,'Saved finite_differences.csv'


contains
 subroutine thomas(m,a,b,c,d,x)
 integer,intent(in)::m
 real(8),intent(in)::a(m),b(m),c(m),d(m)
 real(8),intent(out)::x(m)
 real(8)::bb(m),dd(m),fac
 integer::j
 bb=b;dd=d
 
 do j=2,m
  fac=a(j)/bb(j-1)
  bb(j)=bb(j)-fac*c(j-1)
  dd(j)=dd(j)-fac*dd(j-1)
 end do
 x(m)=dd(m)/bb(m)
 
 do j=m-1,1,-1
  x(j)=(dd(j)-c(j)*x(j+1))/bb(j)
 end do
 
 end subroutine
end program
