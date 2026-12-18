!
!***********************************************************************************!
!--------------- SOUS PROGRAMME CALCUL DES VITESSES u et w ET LE DEBIT -------------!
!***********************************************************************************!  
subroutine CALCUL_VITESSES_FILM(nx, nz, ny, align, alpha_BJ, kp_bar, gradpt, gradpz, h_bar, F0, F1, mu_val, f_val, um, wm, qmoy1, qmoy2, du_dy, dw_dy, v_u, v_w)     
    use variable, only : dtheta, dy, dz, y_bar, xsi, rsl, dh0theta, gg, v_v   
    implicit none
    
    ! --- Arguments d'entrée ---
    integer, intent(in) :: nx, nz, ny, align
    double precision, intent(in) :: alpha_BJ, kp_bar
    double precision, intent(in) :: h_bar(nx, nz), gradpt(nx, nz), gradpz(nx, nz)
    double precision, intent(in) :: F0(nx, nz), F1(nx, nz)
	double precision, intent(in) :: f_val(nx, nz, ny), mu_val(nx, nz, ny)
    
	! --- Argument de sortie ---
	double precision				::	sa(1:nx) 
	double precision, intent(out)	:: 	qmoy1, qmoy2
	double precision, intent(out)	:: 	um(1:nx, 1:nz), wm(1:nx, 1:nz), du_dy(1:nx, 1:nz, 1:ny), dw_dy(1:nx, 1:nz, 1:ny) ,&
										v_u(1:nx, 1:nz, 1:ny), v_w(1:nx, 1:nz, 1:ny)

    ! --- Variables locales ---
    integer :: i, j, k, ip1, im1, jp1, jm1, kp1, km1, nn, ny1, ny2, ny3 
    double precision :: s1, s2, h_loc, dpx, dpz 
    double precision :: int_f_mu, int_f_mu_y
    double precision :: y_val, term_bracket_x, term_bracket_z, coeff_couette_x, terme1_x, terme1_z, terme2
    double precision, dimension(ny) :: f_sur_mu_loc, y_vals_loc
	double precision :: g(1:nx, 1:nz, 1:ny)

    ! Détermination de l'indice de symétrie (comme dans vos autres subroutines)
    if(align == 1) then
        nn = nz / 2 + 1
    endif

    do j = 1, nz
        do i = 1, nx
			s1 =  0.
			s2  = 0.
            h_loc = h_bar(i, j)
            dpx   = gradpt(i, j)
            dpz   = rsl * gradpz(i, j)
			!
            ! Calcul de f/mu pour ce noeud (i, j) dans l'épaisseur
            do k = 1, ny
                y_val = y_bar(k)
                y_vals_loc(k) = y_val
				f_sur_mu_loc(k) = f_val(i, j, k) / mu_val(i, j, k)
            enddo
			!
            ! Calcul du profil de vitesse à travers l'épaisseur pour chaque k
            do k = 1, ny
                ! Quadrature des trapèzes cumulée de 0 jusqu'à y_bar(k)
                call integrate_partial_y(ny, k, y_vals_loc, f_sur_mu_loc, int_f_mu, int_f_mu_y)

                ! Facteur f à l'interface (z = 0, k = 1)
                ! Composante Circonférentielle (m = 1, u_b = 1.0)
                term_bracket_x = int_f_mu_y   -   (F1(i, j) / F0(i, j)) * int_f_mu   -   (xsi(i, j) / mu_val(i, j, 1)) * (1.0d0 - (1.0d0 / F0(i, j)) * int_f_mu) * ((f_val(i, j, 1) * F1(i, j) / F0(i, j)) + alpha_BJ * dsqrt(kp_bar) / (mu_val(i, j, 1) * h_loc))
                
                coeff_couette_x = (1.0d0 / F0(i, j)) * int_f_mu   +   f_sur_mu_loc(1) * (xsi(i, j) / F0(i, j)) * (1.0d0 - (1.0d0 / F0(i, j)) * int_f_mu)

                v_u(i, j, k) = (h_loc**2) * dpx * term_bracket_x   +   1.0d0 * coeff_couette_x

                ! Composante Axiale (m = 2, u_b = 0.0)
                term_bracket_z = int_f_mu_y - (F1(i, j) / F0(i, j)) * int_f_mu - (xsi(i, j) / mu_val(i, j, 1)) * (1.0d0 - (1.0d0 / F0(i, j)) * int_f_mu) * ((f_val(i, j, 1) * F1(i, j) / F0(i, j)) + alpha_BJ * dsqrt(kp_bar) / (mu_val(i, j, 1) * h_loc))

                v_w(i, j, k) = (h_loc**2) * dpz * term_bracket_z					! u_b pour l'axe y est nul (0.0)
            
				! Application de l'Équation
				! Terme 1 : (h^2 / (f * mu_app)) * dP/dx * (z - F1/F0)
				terme1_x = ( (h_loc**2) * f_sur_mu_loc(k) ) * dpx * ( (y_vals_loc(k) - (F1(i, j) / F0(i, j)))   +   (F1(i, j) / F0(i, j)) * (xsi(i, j) * f_sur_mu_loc(1)) * (1.0d0 / F0(i, j))   +    (1.0d0 / (F0(i, j) * h_loc)) * (xsi(i, j) * alpha_BJ * dsqrt(kp_bar) / mu_val(i, j, 1)) )
				terme1_z = ( (h_loc**2) * f_sur_mu_loc(k) ) * dpz * ( (y_vals_loc(k) - (F1(i, j) / F0(i, j)))   +   (F1(i, j) / F0(i, j)) * (xsi(i, j) * f_sur_mu_loc(1)) * (1.0d0 / F0(i, j))   +    (1.0d0 / (F0(i, j) * h_loc)) * (xsi(i, j) * alpha_BJ * dsqrt(kp_bar) / mu_val(i, j, 1)) )


				! Terme 3 : (1 / F0) * [ (h * xi * alpha_bj * kp / mu_app(z=0)) + ... ]
				! (Ici on utilise mu_app comme approximation locale si la valeur à z=0 est proche)
				terme2 =  (f_sur_mu_loc(k) / F0(i, j)) * (1.0d0 - (1.0d0 / F0(i, j)) * xsi(i, j) * f_sur_mu_loc(1))

				! Somme finale correspondant à l'équation (30)
				
				du_dy(i, j, k) =  terme1_x  +  terme2	 	 		

				dw_dy(i, j, k) = 	terme1_z      
!
			  	s1 = s1 + v_u(i, j, k)
				s2 = s2 + v_w(i, j, k)
			enddo
			um(i, j) = s1 * dy
			wm(i, j) = s2 * dy
        enddo
    enddo
	!
	do j = 1, nz
		do k = 1, ny
			g(1, j, k) = 2.d0 * dtheta * ( - 3.d0 * v_u(1, j, k) + 4.d0 * v_u(2, j, k) - v_u(3, j, k) )
			do i = 2, nx - 1
				ip1 = i + 1
				im1 = i - 1
				g(i, j, k) = 2.d0 * dtheta * ( v_u( ip1, j, k) - v_u(im1, j, k) )	                   ! Derivee de v_u / x
			enddo
			g(nx, j, k) = 2.d0 * dtheta * ( v_u(nx - 2, j, k) - 4.d0 * v_u(nx - 1, j, k) + 3.d0 * v_u(nx, j, k) )
		enddo
	enddo
	do i = 1,nx
		do k = 1, ny
			gg(i, 1, k) = 2.d0 * dz * ( - 3.d0 * v_w(i, 1, k) + 4.d0 * v_w(i, 2, k) - v_w(i, 3, k) )
			do j = 2, nz - 1
				jp1 = j + 1
				jm1 = j - 1		                                                         
				gg(i, j, k) = 2.d0 * dz * ( v_w(i, jp1, k) - v_w(i, jm1, k) )	                       ! Derivee de v_w / z
			enddo
			gg(i, nz, k) = 2.d0 * dz * ( v_w(i, nz - 2, k) - 4.d0 * v_w(i, nz - 1, k) + 3.d0 * v_w(i, nz, k))
		enddo
	enddo
	do j = 1, nz
			do i = 1, nx														  
				do k = 1, ny						                                   ! Derivee de u / teta*  
					g(i, j, k) = g(i, j, k) - y_bar(k) * dh0theta(i, j) * du_dy(i, j, k) / h_bar(i, j)      +     rsl * gg(i, j, k)   !- rsl * y_bar(k) * dh0theta(i, j) * dw_dy(i, j, k) / h_bar(i, j)   
 				enddo
			enddo
	    enddo
	do j = 1, nz
		do i = 1, nx
			gg(i, j, 1) = - 2.d0 * dy * ( - g(i, j, 3) + 4.d0 * g(i, j, 2) - 3.d0 * g(i, j, 1) ) * h_bar(i, j) * dy**2.	  
			do k = 2, ny - 1
				kp1 = k + 1
				km1 = k - 1
				gg(i, j, k) = - 2.d0 * dy * ( g(i, j, kp1) - g(i, j, km1) ) * h_bar(i, j) * dy**2.           ! Derivee seconde de v / y  
			enddo
 			gg(i, j, ny) = - 2.d0 * dy * ( 3.d0 * g(i, j, ny) - 4.d0 * g(i, j, ny - 1) + g(i, j, ny - 2) ) * h_bar(i,j) * dy**2.	
		enddo
	enddo
	!
	!------------ Calcul de la vitesse v ---------
	call resol(nx, ny, nz)                 ! Resolution par difference finis et Gauss pour trouver la vitesse v
	!
	!---- Calcul du debit axial moyen en z = l / 2
	ny1  = ny - 1
	ny2  = ny - 2
	ny3  = ny - 3
	do i = 1, nx																							             
		sa(i) = ( 3.*(v_w(i, nz, 1) + v_w(i, nz, ny) ) / 8. + 7.*( v_w(i, nz, 2) + v_w(i, nz, ny1) ) / 6. + 23.*( v_w(i, nz, 3) + v_w(i, nz, ny2) ) / 24. ) * dy   		             
		do k = 4, ny3																							             
			sa(i) = sa(i) + v_w(i, nz, k) * dy																			             
		enddo																								             
	enddo																									             
	qmoy1 = .5 * dtheta * ( sa(1) * h_bar(1, nz) + sa(nx) * h_bar(nx, nz) )	  													             
	do i = 2, nx - 1																						             
		qmoy1 = qmoy1 + sa(i) * h_bar(i, nz) * dtheta																		             
	enddo																									             
	!
	!---- Calcul du debit axial moyen en z = - l / 2
	do i = 1, nx																						             
		sa(i)=( 3.*(v_w(i, 1, 1) + v_w(i, 1, ny) ) / 8. + 7.*( v_w(i, 1, 2) + v_w(i, 1, ny1) ) / 6. + 23.*( v_w(i, 1, 3) + v_w(i, 1, ny2) ) / 24. ) * dy   		             
		do j = 4, ny3																							             
			sa(i) = sa(i) + v_w(i, 1, j) * dy																			             
		enddo																								             
	enddo																									             
	qmoy2 = .5 * dtheta * ( sa(1) * h_bar(1, 1) + sa(nx) * h_bar(nx, 1) )	  													             
	do i = 2, nx - 1																						             
		qmoy2 = qmoy2 + sa(i) * h_bar(i, 1) * dtheta																		             
	enddo	
	return
end subroutine CALCUL_VITESSES_FILM

!*************************************************************************!
! ----- Sous-programme auxiliaire d'intégration partielle de 0 à z_k ---- !
!*************************************************************************!
subroutine integrate_partial_y(ny, k_idx, y_arr, f_mu_arr, int_0, int_y)
    implicit none
    integer, intent(in) :: ny, k_idx
    double precision, intent(in) :: y_arr(ny), f_mu_arr(ny)
    double precision, intent(out) :: int_0, int_y
    integer :: l
    double precision :: dy

    int_0 = 0.0d0
    int_y = 0.0d0

    if (k_idx <= 1) return

    do l = 1, k_idx - 1
        dy = y_arr(l+1) - y_arr(l)
        int_0 = int_0 + 0.5d0 * (f_mu_arr(l) + f_mu_arr(l+1)) * dy
        int_y = int_y + 0.5d0 * (f_mu_arr(l) * y_arr(l) + f_mu_arr(l+1) * y_arr(l+1)) * dy
    enddo
	return
end subroutine integrate_partial_y
!
!
!
!*************************************************************************
!--------------- SOUS PROGRAMME CALCUL DE LA VITESSE -v-  ----------------
!     Resolution d'un systeme d'equation par Elimination de GAUSS
!*************************************************************************
	subroutine resol(nx, ny, nz)
	use variable, only  :  gg, v_v 
	implicit none
	integer             :: i, j, k, n1, n2, km
	integer,intent(in)  :: nx, ny, nz
	double precision    :: a(1:ny, 3)
!
!----- Remplissage de la matrice (utilisant difference finis) -----
	n1 = ny - 1
	n2 = ny - 2
	a(2, 1) = 0.d0
	do i = 3, n1
		a(i, 1) = 1.d0
	enddo
	do i = 2, n1
		a(i, 2) = - 2.d0
	enddo
	do i = 2, n2
 		a(i, 3) = 1.d0
    enddo
	a(n1, 3) = 0.d0
!
!------- Application élimination de GAUSS --------
	do i = 3, n1
		a(i, 2) = a(i, 2) - a(i, 1) * a(i - 1, 3) / a(i - 1, 2)
	enddo
	do j = 1, nz
		do i = 1, nx
			do k = 3, n1
				gg(i, j, k) = gg(i, j, k) - gg(i, j, k - 1) * a(k, 1) / a(k - 1, 2)
			enddo
			v_v(i, j, n1) = gg(i, j, n1) / a(n1, 2)
		enddo
	enddo
	do j = 1, nz
		do i = 1, nx
			do k = 2, n2
				km = n1 + 1 - k
				v_v(i, j, km) = ( gg(i, j, km) - a(km, 3) * v_v(i, j, km + 1) ) / a(km, 2)
			enddo
		enddo
	enddo
!
!------------- Conditions aux limites sue -v- ------------
	do j = 1, nz
		do i = 1, nx
			v_v(i, j, ny) = 0.d0
			v_v(i, j, 1)  = 0.d0
		enddo
	enddo
    return
    end subroutine resol





