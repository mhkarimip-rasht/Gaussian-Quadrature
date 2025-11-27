program GaussianQuadrature
implicit none
real::a,b,f,integral
integer::n
real, dimension(2,1)::R2
real, dimension(2,1)::C2
real, dimension(3,1)::R3
real, dimension(3,1)::C3
real, dimension(4,1)::R4
real, dimension(4,1)::C4
real, dimension(5,1)::R5
real, dimension(5,1)::C5
!==================================
R2(1,1)=0.5773502692
R2(2,1)=-0.5773502692
C2(1,1)=1.0000000000
C2(2,1)=1.0000000000
!==================================
R3(1,1)=0.7745966692
R3(2,1)=0.0000000000
R3(3,1)=-0.7745966692
C3(1,1)=0.5555555556
C3(2,1)=0.8888888889
C3(3,1)=0.5555555556
!==================================
R4(1,1)=0.8611363116
R4(2,1)=0.3399810436
R4(3,1)=-0.3399810436
R4(4,1)=-0.8611363116
C4(1,1)=0.3478548451
C4(2,1)=0.6521451549
C4(3,1)=0.6521451549
C4(4,1)=0.3478548451
!==================================
R5(1,1)=0.9061798459
R5(2,1)=0.5384693101
R5(3,1)=0.0000000000
R5(4,1)=-0.5384693101
R5(5,1)=-0.9061798459
C5(1,1)=0.2369268850
C5(2,1)=0.4786286705
C5(3,1)=0.5688888889
C5(4,1)=0.4786286705
C5(5,1)=0.2369268850
!==================================
print*,'Choose between n=2,3,4 and 5'
read*, n
1 if(n/=2) then
if(n/=3) then
if(n/=4) then
if(n/=5) then
print*,'Please enter n= 2 or 3 or 4 or 5'
read*, n
go to 1
end if
end if
end if
end if
print*,'please enter a and b'
read*, a,b
if (a==-1.and.b==1) then
if (n==2) then
integral=C2(1,1)*f(R2(1,1))+C2(2,1)*f(R2(2,1))
end if
if (n==3) then
integral=C3(1,1)*f(R3(1,1))+C3(2,1)*f(R3(2,1))+C3(3,1)*f(R3(3,1))
end if
if (n==4) then
integral=C4(1,1)*f(R4(1,1))+C4(2,1)*f(R4(2,1))+C4(3,1)*f(R4(3,1))+C4(4,1)*f(R4(4,1))
end if
if (n==5) then
integral=C5(1,1)*f(R5(1,1))+C5(2,1)*f(R5(2,1))+C5(3,1)*f(R5(3,1))+C5(4,1)*f(R5(4,1))+C5(5,1)*f(R5(5,1))
end if
print*,'the integral is ='  ,integral
!==================================
else
!==================================  
if (n==2) then
integral=(C2(1,1)*f(((b-a)*R2(1,1)+(b+a))/2))+(C2(2,1)*f(((b-a)*R2(2,1)+(b+a))/2))
end if
if (n==3) then
integral=(C3(1,1)*f(((b-a)*R3(1,1)+(b+a))/2))+(C3(2,1)*f(((b-a)*R3(2,1)+(b+a))/2))+(C3(3,1)*f(((b-a)*R3(3,1)+(b+a))/2))
end if
if (n==4) then
integral=(C4(1,1)*f(((b-a)*R4(1,1)+(b+a))/2))+(C4(2,1)*f(((b-a)*R4(2,1)+(b+a))/2))+(C4(3,1)*f(((b-a)*R4(3,1)+(b+a))/2))&
+(C4(4,1)*f(((b-a)*R4(4,1)+(b+a))/2))
end if
if (n==5) then
integral=(C5(1,1)*f(((b-a)*R5(1,1)+(b+a))/2))+(C5(2,1)*f(((b-a)*R5(2,1)+(b+a))/2))+(C5(3,1)*f(((b-a)*R5(3,1)+(b+a))/2))&
+(C5(4,1)*f(((b-a)*R5(4,1)+(b+a))/2))+(C5(5,1)*f(((b-a)*R5(5,1)+(b+a))/2))
end if
print*,'the integral is ='  ,integral
end if
end program GaussianQuadrature
!==================================
real function f(x)
implicit none
real:: x
f = (x**6)-((x**2)*sin(2*x))
end function f

