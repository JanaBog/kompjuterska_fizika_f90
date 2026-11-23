! 7.6 Symmetric tridiagonal eigenvalues via Sturm recurrence + bisection
! T=tridiag(-1,2,-1), n=5. Eigenvalues 2-2*cos(j*pi/(n+1))
program tridiagonal_eigen
 implicit none
 integer,parameter::n=5
 integer::j,it,count
 real(8)::lo,hi,mid,lambda,exact
 do j=1,n
  lo=0d0;hi=4d0
  do it=1,100
   mid=(lo+hi)/2d0
   count=sturm(mid)
   if(count<j)then
    lo=mid
   else
    hi=mid
   end if
  end do
  lambda=(lo+hi)/2
  exact=2d0-2d0*cos(j*acos(-1d0)/(n+1))
  print '(i3,2es22.12)',j,lambda,exact
 end do
contains
 integer function sturm(x) result(cnt)
 real(8),intent(in)::x
 real(8)::p,t
 integer::i
 cnt=0;p=2d0-x
 if(p<0d0)cnt=cnt+1
 do i=2,n
  if(abs(p)<1d-14)p=-1d-14
  t=2d0-x-1d0/p
  if(t<0d0)cnt=cnt+1
  p=t
 end do
 end function
end program
