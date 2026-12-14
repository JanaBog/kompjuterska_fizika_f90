! 7.2 Newton shooting: y''=y^2, y(0)=0, y(1)=1
! sensitivity z=dy/dt: z''=2*y*z; z(0)=0,z'(0)=1
program nonlinear_shooting
 implicit none
 integer,parameter:: n=400
 integer::it,i
 real(8)::t,y,v,z,w,h,res
 
 h=1d0/n;t=0.8d0
 
 do it=1,25 !Njutn-Rafson, resavanje ravenka res=0
  y=0d0;v=t;z=0d0;w=1d0
  do i=1,n !Integracija so zadaden poceten naklon t
   call rk4(y,v,z,w,h)
  end do
  
  res=y-1d0
  print '(i3,3es18.8)',it,t,res,z
  
  if(abs(res)<1d-10)exit ! Dali e ispolnet desniot granicen uslov 
  if(abs(z)<1d-14)stop 'Sensitivity too small' !Sprecuva delenje so nula
  t=t-res/z
 end do
 print *, 'final initial slope=',t


contains
 subroutine rhs(s,d)
    real(8),intent(in)::s(4)
    real(8),intent(out)::d(4)

    d(1)=s(2)
    d(2)=s(1)**2
    d(3)=s(4)
    d(4)=2d0*s(1)*s(3)
end subroutine

 subroutine rk4(a,b,c,d,h)
 real(8),intent(inout)::a,b,c,d
 real(8),intent(in)::h
 real(8)::s(4),k1(4),k2(4),k3(4),k4(4)
 
 s=[a,b,c,d]
 
 call rhs(s,k1);call rhs(s+h*k1/2,k2)
 call rhs(s+h*k2/2,k3);call rhs(s+h*k3,k4)
 
 s=s+h*(k1+2*k2+2*k3+k4)/6
 a=s(1);b=s(2);c=s(3);d=s(4)
 end subroutine
end program
