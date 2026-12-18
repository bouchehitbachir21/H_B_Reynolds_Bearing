! =============================================================================
! SUBROUTINE 1 : CALCUL DES INTEGRALES DE DOWSON F0, F1, F2 (QUADRATURE SUR Z)
! =============================================================================
subroutine CALCUL_INTEGRALES_DOWSON(nx, nz, ny, align, m_flow, K_dim, mu_0, h_bar, p_bar, F0, F1, F2, mu_val, f_val, tau_bar)
    use variable, only : dtheta, dy, dz, rsl, y_bar, T_tau, tau0_bar, m_reg
	implicit none
    integer :: i, j, k, im1, ip1, jm1, jp1, nn
	integer, intent(in) :: nx, nz, ny, align
    double precision, intent(in) :: m_flow, K_dim, mu_0
    double precision, intent(in) :: h_bar(nx, nz), p_bar(nx, nz)
    double precision, intent(inout) :: F0(nx, nz), F1(nx, nz), F2(nx, nz)
	double precision, intent(out) :: f_val(nx, nz, ny), mu_val(nx, nz, ny), tau_bar(nx, nz, ny)

    double precision :: F0_new(nx, nz), F1_new(nx, nz), F2_new(nx, nz)
    double precision :: f_sur_mu(ny)
    double precision :: dpx, dpz, h_loc, tau_cx, tau_cz, norm_tau, term_pap
    double precision :: tau_x, tau_z, y_val
    double precision :: int0, int1, int2
    double precision, parameter :: alpha_F = 0.1d0  !0.25d0 ! Sous-relaxation
	!
    if(align == 1) then
		nn = nz / 2 + 1
	endif
	do j = 1, nz
        jm1 = max(1, j - 1)
        jp1 = min(nz, j + 1)
	!
        do i = 1, nx
			ip1 = i + 1													  
			im1 = i - 1													  
			if(i == 1) im1 = nx - 1				! Périodicité circonf.	  
			if(i == nx ) ip1 = 2				! Périodicité			  
	!
            h_loc = h_bar(i, j)
	!
            ! Gradient 2D de pression
            dpx = (p_bar(ip1, j) - p_bar(im1, j)) / (dble(ip1 - im1) * dtheta)		 
            if (j == nn .and. align == 1) then
                dpz = 0.0d0 ! Symetrie a la ligne mediane
            elseif (j == 1) then
                dpz = (p_bar(i, jp1) - p_bar(i, j)) / dz
			elseif(j == nz) then
			    dpz = (p_bar(i, j) - p_bar(i, jm1)) / dz
            else
                dpz = (p_bar(i, jp1) - p_bar(i, jm1)) / (2.0d0 * dz)
            endif
            dpz = dpz * rsl
	!
            ! Contrainte de cisaillement a la paroi inferieure tau_c (Eq. 10)
            ! Avec ub = [1, 0] et ua = [0, 0]
            tau_cx = 1.0d0 / (h_loc * F0(i, j)) - h_loc * (F1(i, j) / F0(i, j)) * dpx
            tau_cz = - h_loc * (F1(i, j) / F0(i, j)) * dpz
	!
            ! Profil dans l'epaisseur z
            do k = 1, ny
                y_val = y_bar(k)
                
				! Profil lineaire exact du vecteur contrainte (Eq. 9)
                tau_x = y_val * h_loc * dpx + tau_cx
                tau_z = y_val * h_loc * dpz + tau_cz
                norm_tau = dsqrt(tau_x**2 + tau_z**2)
				!
				! Apparent viscosity (Eq. 7)
				mu_val(i,j,k) = ((K_dim**(1.0d0 / m_flow)) / mu_0) * ((norm_tau / T_tau)**(1.0d0 - 1.0d0 / m_flow))

				! 1. Protection contre la division par zero exacte
                if (norm_tau < 1.0d-12) then
                    norm_tau = 1.0d-12
                end if
	!
                ! Modele de Herschel-Bulkley non-regularise (Eqs. 3 & 4)
				!if (norm_tau > 1.0d-12) then

					! 2. Modele regularise de Papanastasiou securise
					! On utilise dmax1 pour eviter d'lever un nombre negatif a une puissance fractionnaire
				!	term_pap = 1.0d0 - (tau0_bar / norm_tau) * (1.0d0 - dexp(-dble(m_reg) * norm_tau))
				!	term_pap = dmax1(0.0d0, term_pap) 

				!	f_val(i,j,k)   = term_pap**(1.0d0 / m_flow)
                if (norm_tau >= tau0_bar) then
                    f_val(i,j,k)   = (1.0d0 - tau0_bar / norm_tau)**(1.0d0 / m_flow)
                    f_sur_mu(k) = f_val(i,j,k) / mu_val(i,j,k)
                else
                    f_val(i,j,k)   =  0.0d0
					f_sur_mu(k)    =  0.0d0 ! Zone solide (plug/core)
                endif
				tau_bar(i,j,k) =  norm_tau
            enddo
	!
            ! Quadrature des trapezes sur z in [0, 1] (Eq. 13)
            int0 = 0.5d0 * (f_sur_mu(1) + f_sur_mu(ny))
            int1 = 0.5d0 * (y_bar(1) * f_sur_mu(1) + y_bar(ny) * f_sur_mu(ny))
            int2 = 0.5d0 * ((y_bar(1)**2) * f_sur_mu(1) + (y_bar(ny)**2) * f_sur_mu(ny))
	!
            do k = 2, ny - 1
                int0 = int0 + f_sur_mu(k)
                int1 = int1 + y_bar(k) * f_sur_mu(k)
                int2 = int2 + (y_bar(k)**2) * f_sur_mu(k)
            enddo
	!
            F0_new(i, j) = dmax1(int0 * dy, 1.0d-6)
            F1_new(i, j) = int1 * dy
            F2_new(i, j) = int2 * dy
        enddo
    enddo

    ! Mise a jour avec sous-relaxation
    F0 = (1.0d0 - alpha_F) * F0 + alpha_F * F0_new
    F1 = (1.0d0 - alpha_F) * F1 + alpha_F * F1_new
    F2 = (1.0d0 - alpha_F) * F2 + alpha_F * F2_new
	return
end subroutine CALCUL_INTEGRALES_DOWSON






