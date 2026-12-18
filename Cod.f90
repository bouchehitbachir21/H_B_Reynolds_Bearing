!------------------------------------------------------!
!****** Codage de la zone active du palier p_bar>0. ******!
!------------------------------------------------------!
	subroutine codage(nx, nz, p_bar, icod)
	implicit none
	integer							::	i,j 
	integer, intent(in)				::	nx, nz
	double precision, intent(in)	::	p_bar(1:nx, 1:nz)
	integer, intent(out)			::	icod(1:nx, 1:nz)
	!
	do i = 1, nx
		do j = 1, nz
			icod(i,j) = 0						! Codage de la zone active du palier p_bar>0.
			if(p_bar(i,j) == 0.d0) icod(i,j) = 1	! Zone cavitée du palier 
		enddo
	enddo			
	return
	end subroutine codage

