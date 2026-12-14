! 7.1 Linear shooting: y''=y, y(0)=0, y(1)=1
! Analiticko resenie: y(x) = sinh(x)/sinh(1); y'(0) = 0.850918
program linear_shooting
 implicit none
 integer,parameter:: n=200
 integer::i
 real(8)::h,x,u,v,w,z,c, alpha
 
 alpha = 0d0
 
 h=1d0/n
 u=alpha;v=0d0 ! particular: u(0)=0,u'(0)=0 (pomosni resenija)
 w=0d0;z=1d0 ! homogeneous: w(0)=0,w'(0)=1 
 
 ! RK4 for y'=v, v'=y
 do i=1,n
  call step(u,v,h) !Po sekoe povikuvanje na step, gi dobivame novite y i y'
  call step(w,z,h)
 end do
 c=(1d0-u)/w ! metod na gagjanje
 print *, 'y(1)=',u+c*w,' exact coefficient 1/sinh(1)=',1d0/sinh(1d0)
 print *, 'initial slope=',v*0d0+c

contains
 subroutine step(y,dy,dt) !RK4 za sistem od dve ravenki
 real(8),intent(inout)::y,dy
 real(8),intent(in)::dt
 real(8)::a1,b1,a2,b2,a3,b3,a4,b4
 
 a1=dy;b1=y
 a2=dy+dt*b1/2;b2=y+dt*a1/2
 a3=dy+dt*b2/2;b3=y+dt*a2/2
 a4=dy+dt*b3;b4=y+dt*a3
 
 y=y+dt*(a1+2*a2+2*a3+a4)/6
 dy=dy+dt*(b1+2*b2+2*b3+b4)/6
 
 end subroutine
end program
