!--------------------------------------------------------------------------------!
!******* Calcul de la dérivée axiale (df/dz) par D.F. centrées d'ordre 2 ********!
!--------------------------------------------------------------------------------!
	subroutine grad_theta(nx, nz, func, dft)
	use variable, only : dtheta
	implicit none
	integer							::	i, j, im1, ip1 
	real(kind=8)					::  dtheta2
	integer,intent(in)				::	nx, nz
	double precision, intent(in)	::	func(1:nx, 1:nz)
	double precision, intent(out)	::  dft(1:nx, 1:nz)
!	
	dtheta2 = 2.d0 * dtheta
	do i = 1, nx
		im1 = i - 1
		ip1 = i + 1
		if(i == 1)  im1 = nx - 1			! Périodicité circonf.
		if(i == nx) ip1 = 2					! Périodicité circonf.
		do j = 1, nz
			dft(i, j) = ( func(ip1, j) - func(im1, j) ) / dtheta2
		enddo
	enddo
	return
	end subroutine grad_theta
!
!--------------------------------------------------------------------------------!
!******* Calcul de la dérivée axiale (df/dz) par D.F. centrées d'ordre 2 ********!
!--------------------------------------------------------------------------------!
	subroutine grad_z(nx, nz, func, dfz)
	use variable, only : dz
	implicit none
	integer							::	i, j, jm1, jp1 
	real(kind=8)					::  dz2
	integer,intent(in)				::	nx, nz
	double precision, intent(in)	::	func(1:nx, 1:nz)
	double precision, intent(out)	::  dfz(1:nx, 1:nz)	
!
	dz2 = 2.d0 * dz
!
	do i = 1, nx   
		dfz(i,1)  = ( 3.d0 * func(i,2) - 1.5d0 * func(i,3) + func(i,4) /3.d0 ) / dz
		dfz(i,nz) = ( -func(i,nz-2) / 3.d0 + 1.5d0 * func(i,nz-1) - 3.d0*func(i,nz) ) / dz
!		dfz(i,1)  = ( func(i,2) - func(i,1) ) / dz
!		dfz(i,m)  = ( func(i,m) - func(i,m-1) ) / dz
	enddo
!
	do i = 1, nx   
		do j = 2, nz - 1
			jp1 = j + 1
			jm1 = j - 1
			dfz(i,j) = ( func(i,jp1) - func(i,jm1) ) / dz2
		enddo
	enddo
    return
    end subroutine grad_z





