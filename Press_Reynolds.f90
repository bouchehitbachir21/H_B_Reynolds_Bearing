! =============================================================================
! SUBROUTINE 2 : RESOLUTION DE L'EQUATION DE REYNOLDS GENERALISEE (PSOR)
! =============================================================================
subroutine RESOLUTION_REYNOLDS_PSOR(nx, nz, align, omeg, max_psor, Gx, Gz, qx, p_bar)
    use variable, only :  dtheta, dz, rsl, dtheta2, dz2
	implicit none
    integer, intent(in) :: nx, nz, align, max_psor
    double precision, intent(in) :: omeg
    double precision, intent(in) :: Gx(nx, nz), Gz(nx, nz), qx(nx, nz)
    double precision, intent(inout) :: p_bar(nx, nz)
    double precision :: dmax, p_gs, p_new
    double precision :: Gx_m, Gx_p, Gz_m, Gz_p, a_diag, vois, source
    double precision :: p_jm1, p_jp1
    integer :: iter, i, j, im1, ip1, jm1, jp1, nn
    do iter = 1, max_psor
        dmax = 0.0d0
	!
	if(align == 1) then
		nn = nz / 2 + 1
	endif

	! Balayage de j = 1 (ligne mediane) a nz-1 (avant le bord libre j = nz)
		do j = 2, nz - 1
            jm1 = j - 1
            jp1 = j + 1
			do i = 1, nx
                im1 = i - 1
                ip1 = i + 1
				if(i == 1) im1 = nx - 1			! Périodicité circonf.
				if(i == nx) ip1 = 2			    ! Périodicité
	!
                Gx_m = 0.5d0 * (Gx(im1, j) + Gx(i, j))
                Gx_p = 0.5d0 * (Gx(ip1, j) + Gx(i, j))
	!
				if (j == nn .and. align == 1) then
                    ! Condition de symetrie axiale dp/dz = 0 a z = 0 -> p(i, j-1) = p(i, j+1)
                    Gz_m  = 0.5d0 * (Gz(i, nn) + Gz(i, nn - 1))
					Gz_p  = Gz_m
                    p_jm1 = p_bar(i, nn - 1)		   
                    p_jp1 = p_jm1		   
                else
                    Gz_m  = 0.5d0 * (Gz(i, jm1) + Gz(i, j))
                    Gz_p  = 0.5d0 * (Gz(i, jp1) + Gz(i, j))
                    p_jm1 = p_bar(i, jm1)
                    p_jp1 = p_bar(i, jp1)
                endif
	!
                a_diag = (Gx_m + Gx_p) / dtheta2 + (rsl**2) * (Gz_m + Gz_p) / dz2
                vois   = (Gx_m * p_bar(im1, j) + Gx_p * p_bar(ip1, j)) / dtheta2 + (rsl**2) * (Gz_m * p_jm1 + Gz_p * p_jp1) / dz2
	!
                ! Terme source de Couette (difference centree)
                source = (qx(ip1, j) - qx(im1, j)) / (2.0d0 * dtheta)
	!
                p_gs  = (vois - source) / a_diag
                p_new = p_bar(i, j) + omeg * (p_gs - p_bar(i, j))
	!
                ! Projection de cavitation (Reynolds / Gumbel : p >= 0)
                p_new = dmax1(0.0d0, p_new)
	!
                if (dabs(p_new - p_bar(i, j)) > dmax) then
                    dmax = dabs(p_new - p_bar(i, j))
                endif
	!
                p_bar(i, j) = p_new
            enddo
        enddo

		! --- CONDITIONS AUX LIMITES ---
        p_bar(:, 1) = 0.0d0				! Bord exterieur libre z = - 0.5 (p = 0)
		p_bar(:,nz) = 0.0d0				! Bord exterieur libre z = 0.5 (p = 0)
		p_bar(nx, :) = p_bar(1, :)		! Periodicité en theta
		!
		if (dmax < 1.0d-10) exit
    enddo
	return
end subroutine RESOLUTION_REYNOLDS_PSOR


