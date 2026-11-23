! 7.5 Eigenvalue shooting, phi''=-k^2 phi, phi(0)=0,phi'(0)=1
! Find first eigenvalue using bisection in k in (3,4).
program eigen_shooting
 implicit none
 integer::it
 real(8)::left,right,mid,fl,fm
 left=3d0;right=4d0
 fl=endpoint(left)
 do it=1,70
  mid=(left+right)/2d0
  fm=endpoint(mid)
  if(abs(fm)<1d-13.or.(right-left)<1d-13)exit
  if(fl*fm<=0d0)then
   right=mid
  else
   left=mid;fl=fm
  end if
 end do
 print *,'k=',mid,' lambda=',mid*mid
 print *,'exact lambda=',acos(-1d0)**2
contains
 function endpoint(k) result(y)
 real(8),intent(in)::k
 real(8)::y,v,h,aa,bb,cc,dd,ee,ff,gg,hh
 integer::j
 h=1d0/400;y=0d0;v=1d0
 do j=1,400
  aa=v;bb=-k*k*y
  cc=v+h*bb/2;dd=-k*k*(y+h*aa/2)
  ee=v+h*dd/2;ff=-k*k*(y+h*cc/2)
  gg=v+h*ff;hh=-k*k*(y+h*ee)
  y=y+h*(aa+2*cc+2*ee+gg)/6
  v=v+h*(bb+2*dd+2*ff+hh)/6
 end do
 end function
end program
