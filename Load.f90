!*****************************************************************************!
!*******     Calcul de la portance HD du palier par intégration 	   *******!
!*******     du champ de pression statique sur le palier complet	   *******!
!*****************************************************************************!
subroutine force(nx, nz, p, fx, fy)
	use variable, only       : dtheta, dz, theta
	implicit none
	integer							::	i, j
	integer, intent(in)				::	nx, nz
	double precision				::  ds, zero, st, ct, px
	double precision, intent(out)	::	fx, fy
	double precision, intent(in)	::	p(1:nx, 1:nz)
!	
	data zero/0.d0/
!
	ds  = dtheta * dz
	fx  = zero
	fy  = zero
	do i = 1, nx
		st    = dsin(theta(i))
		ct    = dcos(theta(i))
		px    = p(i,1) / 2.d0
		do j = 2, nz - 1
			px = px + p(i,j)
		enddo
		px = px + p(i,nz) / 2.d0
		if((i == 1).or.(i == nx)) then
			fx = fx + px * ct / 2.d0
			fy = fy + px * st / 2.d0
		else
			fx = fx + px * ct
			fy = fy + px * st
		endif
	enddo
	fx = - fx * ds	! avec signe (-)
	fy = - fy * ds	! avec signe (-)
	return
end subroutine force
!
!************************************************************************************!
! Calculates the integral of a function using Simpson's rule and non-even mesh nodes !
! fun	=(1-D) array holding the values of the function to be integrated			 !
! ki,k	=nodal points defining the domain of integration							 !
! pas	= step size																	 !
!************************************************************************************!
function simpson(fun, ki, k, pas)
	implicit none
	integer							::	i, kk, kp
	integer, intent(in)				::	ki, k
	double precision				::  a1, a2, a3, a4, a, b1, b2, b, c, zero, simpson
	double precision, intent(in)	::	fun(1)
	double precision, intent(in)	::	pas
	data zero/0.d0/
	kp = k
	if(ki == kp)goto 20
	kk = k
	simpson = zero
	do i = ki, kk, 2
		a1 = 2.d0 * (pas**2)
		a2 = 3.d0 * pas * pas	  
		a3 = (pas**3) / pas
		a4 = 6.d0 * (pas + pas)
		a  = (a1 + a2 - a3) / a4
		b1 = 2.d0 * (pas**2)
		b2 = (pas**3) / pas
		b  = (2.d0 * (a1 + a2 + b1) + a3 + b2) / a4
		c  = (a2 - b2 + b1) / a4

		simpson = simpson + a * fun(i) + b * fun(i+1) + c * fun(i+2)
	enddo
	goto 30
20	simpson = zero
30	return
end function simpson





