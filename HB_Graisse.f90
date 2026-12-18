!*****************************************************************************************************************************************!
! 09/08/2026  P a l i e r s   p o r o é l a s t i q u e s   m é s a l i g n é s	(modèle de Hershel-Bulkley)						          !
!									   !																								  !
!     L'équation de Reynolds modifiée (modèle de Herschel-Bukley cas explicité) est résolue en utilisant un schéma D.F			          !
!																																		  !
! Article : Numerical Modeling of Finite Porous Journal Bearings Lubricated with Grease Using Herschel-Bulkley Non-Newtonian Fluids		  !
! B. Bouchehit, P. Hasseler,B. Bou-Saïd																									  !
!   Department of Mechanical Engineering, Faculty of Technology, August 20 1955 University of Skikda, Algeria							  !
!   LaMCoS UMR 5259, CNRS INSA-Lyon,Villeurbanne, France																				  !
!   (Corresponding author: benyebka.bou-said@insa-lyon.fr																				  !
!*****************************************************************************************************************************************!
!
module variable
	implicit none
	integer			::	i, j, k, kt, ip1, im1, jp1, jm1, ndata, imp_eps, gliss, pore, nn      
	doubleprecision	:: 	zero, un, pi, epsilon, epsxt0, epsyt0, alfxt0, alfyt0, omegav, u_bar, tau0_bar, T_tau, rsl, dtheta, dy, dz,	coeff, dtheta2, dz2, &
						cangl, sangl  ,L_sur_D ,tol_p, diam, kp_bar, h_p_bar, cpres, sigma0, cdef, g_pore, G_1, G_2, G_3, alfxpt0, alfypt0, beta_p
!							   
	double precision, allocatable  :: theta(:)				! Position circonférentielle
	double precision, allocatable  :: z_bar(:)				! Position axiale
	double precision, allocatable  :: y_bar(:)				! Position radiale
	double precision, allocatable  :: dh0theta(:,:)
	double precision, allocatable  :: xsi(:,:)
	double precision, allocatable  :: gg(:,:,:)
	double precision, allocatable  :: v_v(:,:,:)
!
	parameter(ndata = 10)	
	data zero/0.d0/, un/1.d0/
	real, parameter    :: m_reg = 150.0          ! Paramètre de régularisation de Papanastasiou
end module
!
program DynGraisse  
	use variable
	implicit none
	integer*2 tmphour, tmpminute, tmpsecond, tmphund
!
	integer		    :: 	frelax, align, nw, nx, ny, nz, max_pic, iter_ext, max_psor, i_pmax, j_pmax, i_hmin, j_hmin                         
!			 
	double precision	::  K_dim, mu_0, tau_0, vrot, m_flow, k_p, h_p, alpha_BJ, eyoung, sigma, ray, length, cjeu, cload, cdebit, cfrot, omeg, load, &
							err_ext, diff_p, integral_value, fx0, fy0, portance, sommerfeld, simpson, qmoy1, qmoy2, frot1, frot2, frot, cpower, attitude_angl, &
							pmax, hmin, theta_pmax, theta_hmin, zed_pmax, zed_hmin, debit, debit1, debit2, power, drag_force, coupla, cfriction 
!
!---- Declaration des matrices de l'équation de Reynolds transitoire	
!
	double precision, allocatable  :: p_old(:, :)
	double precision, allocatable  :: u_old(:, :)
!
	double precision, allocatable  :: h_bar(:, :)
	double precision, allocatable  :: p_bar(:, :)
!
	double precision, allocatable  :: F0(:, :)
	double precision, allocatable  :: F1(:, :)
	double precision, allocatable  :: F2(:, :)
	double precision, allocatable  :: Gx(:, :)
	double precision, allocatable  :: Gz(:, :)
	double precision, allocatable  :: qx(:, :)
	double precision, allocatable  :: f_val(:, :, :)
	double precision, allocatable  :: mu_val(:, :, :)
	double precision, allocatable  :: tau_bar(:, :, :)
!
	double precision, allocatable  :: gradpt(:, :)
	double precision, allocatable  :: gradpz(:, :)
!
	doubleprecision, allocatable   :: afun(:)     
	doubleprecision, allocatable   :: pfun(:)
!
	double precision, allocatable  :: v_u(:,:,:)
	double precision, allocatable  :: v_w(:,:,:)
	double precision, allocatable  :: um(:,:)
	double precision, allocatable  :: wm(:,:)
	double precision, allocatable  :: du_dy(:, :, :)
	double precision, allocatable  :: dw_dy(:, :, :)
!
	nw = 5																	! Unité logique du fichier sortie
	open(nw, file = 'res.dat',status = 'unknown')							! Fichier de sortie
!
!---- Ouverture des fichiers de résultats	
	open(6,file='theta.dat',status='unknown')
	open(7,file='hij.dat',status='unknown')
	open(8,file='pij.dat',status='unknown')
!
	open(35,file='umij.dat')							! Fichier surfer
	open(36,file='wmij.dat')							! Fichier surfer
	open(37,file='vitu.dat')							! Fichier surfer
	open(38,file='vitv.dat')							! Fichier surfer
	open(39,file='vitw.dat')							! Fichier surfer
	open(40,file='vituh.dat')		! Fichier résultat vitesse circonférentielle dans le plan - xy -					!
	open(41,file='vitvh.dat')		! Fichier résultat vitesse radiale dans le plan - xy -								!
	open(42,file='vitwh.dat')		! Fichier résultat vitesse axiale dans le plan - xy -								!
	open(43,file='tau_ijk.dat')							! Fichier surfer
	open(44,file='tauh_ijk.dat')							! Fichier surfer
!
	pi = 4.d0 * datan(un)									! Valeur du nombre pi (rad)
!
!---- Ouverture fichier de données
	!open(unit=4,file='don_osc.txt',status='old',form='formatted')			! palier oscillant
	!open(unit=4,file='don_valid.txt',status='old',form='formatted')		! validation
	!open(unit=4,file='don_valid2.txt',status='old',form='formatted')		! validation
	!open(unit=4,file='don_valid3.txt',status='old',form='formatted')		! validation
	open(unit=4,file='don_non_osc.txt',status='old',form='formatted')		! pour palier a une vitesse de rotation constante
!
!***********************************************************************************!
!-------------      Donnees du probleme (moteur essence hirani)		----------------!
!***********************************************************************************!
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
	read(4,101) frelax
	read(4,101) align			! Palier aligné -->1	; Palier non aligné -> 0
	read(4,101) pore			! Palier Poreux -->1	; Palier non poreux -> 0
	read(4,101) gliss			! Glissement -->1	    ; Non glissement -> 0
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
	read(4,101) nx				! Nombre de mailles suivant theta à adopter pour les calculs ! 360  !360  !90
	read(4,101) ny				! Nombre de mailles suivant y direction radiale 
	read(4,101) nz				! Nombre de mailles (paire) dans la direction axiale à adopter pour les calculs	 ! 40																															  																															  
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
	read(4,102) K_dim			! Indice de consistance (Pa.s^n)
	read(4,102) mu_0			! Viscosité dynamique (Pa.s)
	read(4,102) tau_0			! Contrainte seuil de cisaillement (Pascal)
	read(4,102) m_flow			! Indice de comportement (n < 1 : rhéofluidifiant)
	read(4,102) vrot			! Fréquence pour palier oscillant (Hz) ou vitesse de rotation en (rpm) ! signe +
	read(4,102) load            ! Chargement (N)
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
	read(4,102) epsilon			! Excentricité relatique cas palier qui tourne a une vitesse constante (en statique) - pour validation du code 
	read(4,102) epsxt0			! Conditions initiales à t=0. :	  epsx0=-0.23 & epsy0=0.53 à utiliser pour le calcul du palier du moteur Diesel Ruston
	read(4,102) epsyt0			! Estimés initiaux	arbitraires	! position initiale	(sans dim.) à t=0.
	read(4,102) alfxt0			! Angle du mesalignement suivant ocx
	read(4,102) alfyt0			! Angle du mesalignement suivant ocy
	read(4,102) k_p				! Perméabilité du revetement poreux en (m2) !zero
	read(4,102) h_p				! Epaisseur de la couche élastique ou du revetement élastique en (m)			! 2.d-3 !zero ! 0.1d-3
	read(4,102) alpha_BJ		! Coef. de glissement de Beavers-Joseph (-)										!
	read(4,102) eyoung		    ! Module d'Young en (Pa): Babbitt, lead-base white metal (ref.Hamrock et al)	!52.d9  ! 0.9d9
	read(4,102) sigma			! Coef. de Poisson																!0.33d0
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
	read(4,102) ray				! Rayon du palier (m)
	read(4,102) length		    ! Longueur totale du palier   (m)
	read(4,102)	cjeu			! Jeu radial (m)
	read(4,*)																																	  
	read(4,*)																																	  
	read(4,*)
   	read(4,102)	tol_p		    !-12 Pour bien evaluer la matrice Jacobienne
	read(4,102)	omeg
	read(4,101)	max_pic
	read(4,101)	max_psor
!
!---- Allocation mémoire
	allocate(theta(1:nx))
	allocate(z_bar(1:nz))
	allocate(y_bar(1:ny))
!
	allocate(p_old(nx, nz))
	allocate(u_old(nx, nz))
	allocate(h_bar(nx, nz))
	allocate(p_bar(nx, nz))
	allocate(F0(nx, nz))
	allocate(F1(nx, nz))
	allocate(F2(nx, nz))
	allocate(Gx(nx, nz))
	allocate(Gz(nx, nz))
	allocate(qx(nx, nz))
    allocate(f_val(nx, nz, ny))
	allocate(mu_val(nx, nz, ny))
	allocate(tau_bar(nx, nz, ny))
!
	allocate(dh0theta(nx, nz))
	allocate(xsi(1:nx, 1:nz))
!
	allocate(gradpt(nx, nz))
	allocate(gradpz(nx, nz))
!
	allocate(gg(nx, nz, ny))
	allocate(v_u(nx, nz, ny))
	allocate(v_v(nx, nz, ny))
	allocate(v_w(nx, nz, ny))
	allocate(um(nx, nz))
	allocate(wm(nx, nz))
	allocate(du_dy(nx, nz, ny))
	allocate(dw_dy(nx, nz, ny))
!
	allocate(afun(1:nz))     
	allocate(pfun(1:nx))
!
!**********************************************************************************************************
	diam   = 2.d0 * ray							! (m)
	omegav   = pi*vrot/30.d0				! Vitesse angulaire du moteur ou du vilebrequin en (rad/s)
	u_bar  = omegav * ray						! Vitesse tangentielle maxi
!
!**********************************************************************************************************
!	ipas = 4						   
!	dthetav     = 3. * un												! Pas angulaire du palier en deg.
!	dthetav_rad = dthetav * pi / 180.d0									! Pas angulaire du palier en rad.
!	nbdt        = int(pi / dthetav_rad)									! Nombre pas angulaire du palier en rad.
	cpres       = mu_0 * omegav * (ray / cjeu)**2						! Coef. de pression (Pa)
	cload       = cpres * ray * length									! Coef. de charge (N)
	cdebit      = u_bar * cjeu * ray									! Coef. de débit en (m3/s)
  	cfrot       = mu_0 * u_bar * ray * length / cjeu					! Coef. de la force de frottement sur l'arbre en (N)
	cpower      = mu_0 * omegav**2 * length * ray**3 / cjeu				! coef. de puissance en (Watt)
!
!---- Ecriture des données
	write(nw,*)'Caracteristiques du maillage nx, ny et nz=',nx,ny,nz
	write(nw,*)'Facteur de sous-relaxation omeg=',omeg									! Méthode du point fixe
	write(nw,*)'Longueur du palier=',length,' m'
	write(nw,*)'Rayon du palier=',ray,' m'
	write(nw,*)'Jeu radial du palier=',cjeu,' m'
	write(nw,*)'Indice de connsistance=',K_dim,' pa.sn'
	write(nw,*)'Contrainte seuil=',tau_0,' pa'
	write(nw,*)'Power indices - Non Newtonian lubricant=',m_flow,' (-)'
	write(nw,*)'Vitesse de rotation du vilebrequin=',vrot,' rpm'
	write(nw,*)'Coef. de perméabilité du revetement de surface',k_p,' m2'
	write(nw,*)'Epaisseur du revetement de surface=',h_p*1.d3,' mm'
	write(nw,*)'Coef. de glissement de Beavers-Joseph=',alpha_BJ,' (-)'
	write(nw,*)'Module d''élasticité du revetement de surface=',eyoung*1.d-9,' GPa'
	write(nw,*)'Coef. de Poisson du revetement de surface=',sigma,' -'
!	write(nw,*)'Pas angulaire du vilebrequin=',dthetav,' deg.'
!
	if(align == 1) then
		alfxt0 = 0.d0
		alfyt0 = 0.d0
	endif							
!
	sigma0   =  (un + sigma) * (un - 2.d0 * sigma) / (un - sigma)
	cdef       =  (mu_0 * omegav * (ray / cjeu)**2) / eyoung						! Coef. de déformation sans dim.
    tau0_bar =  tau_0 * cjeu / ( u_bar * mu_0 )
	T_tau    =  cjeu / (mu_0 * u_bar)
	kp_bar   =  k_p / (cjeu**2)
	h_p_bar  =  h_p / cjeu
	if(pore == 1) then
		g_pore       =  kp_bar * h_p_bar
	elseif(pore == 0 .or. k_p == 0.)then
	 	g_pore = 0.d0
	endif
	L_sur_D  = length / diam					! Rapport L/D
    rsl      = 1.0d0 / (2.0D0 * L_sur_D)		! Facteur d'echelle R/L
!
	!write(*,*)' Epaisseur relative du revetement = ',h_p_bar,' (-)'
	!write(*,*)' Contrainte seuil = ',tau0_bar,' (-)'
	!write(*,*)' Permeabilite = ',kp_bar,' (-)'
!																										  
	dtheta = 2.d0 * pi / dble(nx)		! Pas circonferentiel (rad)										 
	dy     = un / dble(ny - 1)			! Pas radial du palier
	dz     = un / dble(nz - 1)			! Pas axial du palier mésaligné complet (sans dim.)
!
!---- Calcul de la valeur optimle du facteur de sur-relaxation omeg (algo. de G-Seidel)
	if(frelax == 1) then
		coeff = dcos(pi / dble(nx)) + dcos(pi / dble(nz))
		omeg  = 4.d0 / ( 2.d0 + dsqrt(4.d0 - coeff**2))
	endif
!
	write(nw,*)'Valeur optimale du facteur de sur-relaxation de Gauss-Seidel=',omeg
!
	dtheta2 = dtheta * dtheta
	dz2     = dz * dz
!
!----- Initialisation
	do i = 1, nx
        theta(i) = dble(i - 1) * dtheta
    enddo
!
    do j = 1, nz
		z_bar(j) = dble(j - 1) * dz - 0.5d0  ! Coord. axiale du palier sans dim.
    enddo
!
    do k = 1, ny
		y_bar(k) = dble(k - 1) * dy   ! Coord. radiale du palier sans dim.
    enddo
!
!---- Initialisation
	do i = 1, nx
		do j = 1, nz
			p_bar(i,j)   =  zero		! Estimé initial de la méthode itérative de Gauss-Seidel
			p_old(i,j)   =  zero		! Estimé initial de la méthode des subst. successives
			F0(i,j)      =  un
			F1(i,j)      =  un / 2.0d0
            F2(i,j)      =  un / 3.0d0 
		enddo
	enddo
!
!---- Calcul du temps de calculs CPU
	call gettim(tmphour, tmpminute, tmpsecond, tmphund)
!
	kt = 1							! Compteur d'itération vitesse de rotation harmonique

! --- 3. BOUCLE DE PICARD EXTERNE ---
    do iter_ext = 1, max_pic
		!	
		do i = 1, nx
			ip1 = i + 1
			im1 = i - 1
			if(i == 1) im1 = nx				! Périodicité circonf.
			if(i == nx ) ip1 = 2			! Périodicité
			cangl = dcos(theta(i)) 
			sangl = dsin(theta(i)) 
			!
			do j = 1, nz
!
!---- Expression de l'épaisseur du film dans le repère (o,x,y) lié au cylindre  (Eq. 2)    
				h_bar(i,j)       = un + epsilon   * cangl 
				dh0theta(i,j)    = - epsilon   * sangl     +    z_bar(j) * length *( alfyt0 * sangl + alfxt0  * cangl ) / cjeu  
			enddo
		enddo
!
! Appel de la subroutine 1 : Calcul des integrales de Dowson F0, F1, F2	 (Eq. 13)
        call CALCUL_INTEGRALES_DOWSON(nx, nz, ny, align, m_flow, K_dim, mu_0, h_bar, p_bar, F0, F1, F2, mu_val, f_val, tau_bar)
!
		do i = 1, nx
			do j = 1, nz
				!---- Calcul de la fonction xsi avec la prise en considération de la porosité du revetement (Modèle de Morgan-Cameron) (Eq. 17)
				if(gliss == 1 .or. alpha_BJ /= 0.) then
					xsi(i, j) = sqrt(kp_bar) / ( (sqrt(kp_bar) * f_val(i, j, 1) / (mu_val(i, j, 1) * F0(i, j))) + alpha_BJ * h_bar(i, j) )
				else
					xsi(i, j) = zero
				endif
			enddo
		enddo
!
! Calcul des coefficients effectifs de Reynolds (Eq. 29)
        do j = 1, nz
            do i = 1, nx
				G_1 = alpha_BJ * xsi(i, j) * sqrt(kp_bar) / ( mu_val(i, j, 1) * h_bar(i, j) )
				G_2 = F1(i, j) * xsi(i, j) * f_val(i, j, 1) / ( mu_val(i, j, 1) * F0(i, j) )
				G_3 = g_pore / ( (h_bar(i, j)**3) * mu_val(i, j, 1) )
                Gx(i, j) = (h_bar(i, j)**3) * dmax1(  ( F2(i, j) -  (F1(i, j) / F0(i, j)) * (F1(i, j) - G_1 - G_2 ) + G_3  ), 1.0d-6 )
                Gz(i, j) = Gx(i, j)
                ! qx pour arbre superieur en rotation ub = 1, douille fixe ua = 0
                qx(i, j) = h_bar(i, j) * ( (1.0d0 - F1(i, j) / F0(i, j)) + G_2 / F0(i, j) )
            enddo
        enddo
        ! Appel de la subroutine 2 : Resolution de l'equation de Reynolds par PSOR (Eq. 28)
        call RESOLUTION_REYNOLDS_PSOR(nx, nz, align, omeg, max_psor, Gx, Gz, qx, p_bar)
		!
		beta_p = 0.1d0
		do j = 1, nz
            do i = 1, nx
                p_bar(i, j) = beta_p * p_bar(i, j) + (1.0d0 - beta_p) * p_old(i, j)
            end do
        end do

		! Test de convergence globale Picard
        err_ext = 0.0d0
        do j = 1, nz
            do i = 1, nx
                diff_p = dabs(p_bar(i, j) - p_old(i, j))
                if (diff_p > err_ext) err_ext = diff_p
            enddo
        enddo	        
		do i = 1, nx
			do j = 1, nz
				p_old(i, j) = p_bar(i, j)
			enddo
		enddo	
		!
        write(*,'(A,I3,A,ES11.4)') ' Iteration Picard ', iter_ext, ' - Residu Max : ', err_ext
		!
        if (err_ext < tol_p .and. iter_ext > 100) then
            write(*,*) '--> Convergence globale atteinte avec succes.'
            exit
        endif
	enddo				! Fin de la boucle tant que	pour calcul de la pression
!	write(*,*)'convergence apres ',iter_ext,'iterations'
!
!************************************************************************************************************!
!-----  Calcul des composantes de la portance HD adim. dans le repère lié au cylindre (ou a la bielle)  -----!
!-----	  x est un axe vertical ascendant et y axe horizontal orienté d'un angle +pi/2 par rapport a x. -----!
!************************************************************************************************************!
	! Calcul des composantes de la portance HD dans le repère lié a la ligne des centres par la méthode des trapèzes (Eq. 31)
	call force(nx, nz, p_bar, fx0, fy0)
	
	portance   = dsqrt(fx0 * fx0 + fy0 * fy0)		! Calcul de la portance sans dimension
	sommerfeld = un / pi / portance			   		! Calcul du nombre de Sommerfeld S

	print*,'Nbre de Sommerfeld S=',sommerfeld
	print*,'Portance HD=',portance,' -'
	print*,'Portance HD=',portance * cload,' N'
	! Angle de calage
	attitude_angl = datan(-fy0 / fx0) * 180.d0 / pi
	print*,attitude_angl,' deg.'
!
!	write(*,*)'Force calcule f0 (N) =',portance, ' Force w0 =', dsqrt(wx0**2 + wy0**2) 
!			
!----- Fichiers résultats pour tracé du champ de pression dans le cas statique ---------------------------------------------------!
	if(imp_eps == 1) then
		do i = 1, nx
			write(6,103) theta(i)
			write(7,103) h_bar(i,:)
			write(8,103) p_bar(i,:)
		enddo
	endif
!
	open(unit=20, file='pression_mediane.dat', STATUS='REPLACE')
    !write(20,*) '# Angle_deg  Pression_bar'
    do i = 1, nx
        write(20,'(F8.3, 4X, ES14.6)') theta(i) * 180.0d0 / pi, p_bar(i, nz/2+1)
    enddo
    close(20)
    write(*,*) 'Fichier pression_mediane.dat genere (Pression a z = 0).'
!
	call grad_theta(nx, nz, p_bar, gradpt)
! 	 
	call grad_z(nx, nz, p_bar, gradpz)
!
!---- Calcul de pmax
	pmax = p_old(1,1)
	do i = 1, nx
		do j = 2, nz
			if( p_old(i,j) > pmax ) then
				pmax       = p_old(i,j)
				theta_pmax = dble(i - 1) * dtheta
				zed_pmax   = dble(j - 1) * dz - 0.5d0
				i_pmax = i
				j_pmax = j
			endif
		enddo
	enddo
!
!---- Calcul de hmin
	hmin = h_bar(1,1)
	do i = 1, nx
		do j = 2, nz
			if( h_bar(i,j) < hmin ) then
				hmin       = h_bar(i,j)
				theta_hmin = dble(i - 1) * dtheta
				zed_hmin   = dble(j - 1) * dz - 0.5d0
				i_hmin = i
				j_hmin = j
			endif
		enddo
	enddo
	write(*,*)'pmax = ', pmax * cpres*1.d-6, '   theta_pmax = ', theta_pmax
!
!***********************************************************************************!
!-------------------  Calcul des performances hydrodynamiques  ---------------------!
!-----------------------------------------------------------------------------------!
!     Calcul du debit dans la section gauche par intégration des vitesses moyennes	!
!***********************************************************************************!
!     
!---- Calcul des vitesses moyennes adimensionnelles de l'écoulement (Eq. 23), (Eq. 30) and (Eq. 36)
	call CALCUL_VITESSES_FILM(nx, nz, ny, align, alpha_BJ, kp_bar, gradpt, gradpz, h_bar, F0, F1, mu_val, f_val, um, wm, qmoy1, qmoy2, du_dy, dw_dy, v_u, v_w)
!
	if(imp_eps == 1) then
		do i = 1, nx
			write(35,103) um(i,:)
			write(36,103) wm(i,:)
		enddo
		!--- Fichiers résultat dans le plan xz ----
		do k = 1, ny
			do  i = 1, nx
				write(37,103) v_u(i, :, k)
				write(38,103) v_v(i, :, k)
				write(39,103) v_w(i, :, k)
				write(43,103) tau_bar(i, :, k)
			enddo
			write(37,*)(' ') 
			write(38,*)(' ') 
			write(39,*)(' ')
			write(43,*)(' ') 
		enddo
		!--- Fichiers résultat dans le plan xy ----
		do j = 1, nz
			do  i = 1, nx
				write(40,103) v_u(i, j, :)
				write(41,103) v_v(i, j, :)
				write(42,103) v_w(i, j, :)
				write(44,103) tau_bar(i, j, :)
			enddo
			write(40,*)(' ') 
			write(41,*)(' ') 
			write(42,*)(' ')
			write(44,*)(' ')
		enddo
	endif
!
!---- Calcul du debit axial moyen en z=l/2
	debit1 = dabs(qmoy1) !* cdebit * 1.d6					! En (cm3/s) ou (cc/s)
!
!---- Calcul du debit axial moyen en z=-l/2
	debit2 = dabs(qmoy2) !* cdebit * 1.d6					! En (cm3/s) ou (cc/s)
!
!---- Débit de fuite moyen total
	debit = debit1 + debit2						! En (cm3/s) ou (cc/s)
	write(nw,*)'debit total sans dim.= ',debit
!
!---------------------------------------------------------------------------------!
!****** Calcul de la force de frottement exercée par le fluide sur l'arbre *******!
!---------------------------------------------------------------------------------!
!--- Calcul de f1 (Eq. 34a)
	do j = 1, nz
		do i = 1, nx
			pfun(i) = mu_val(i, j, ny) * du_dy(i, j, ny) / h_bar(i, j)
		enddo
		afun(j) = simpson(pfun, 1, nx, dtheta)
	enddo
	integral_value = simpson(afun, 1, nz, dz)
	frot1 = integral_value
!
!--- Calcul de f2 (Eq. 34b)
	do j = 1, nz
		do i = 1, nx
			pfun(i) = mu_val(i, j, ny) * dw_dy(i,j, ny)	/ h_bar(i, j)
		enddo
		afun(j) = simpson(pfun, 1, nx, dtheta)
	enddo
	integral_value = simpson(afun, 1, nz, dz)
	frot2 = integral_value
!
!--- Calcul de la force de frottement résultante 
	frot = dsqrt(frot1 * frot1 + frot2 * frot2)			! (-)
	drag_force = dabs(frot) * cfrot						! (N)
!
!--- Calcul du coefficient de frottement (r/c)f
	cfriction = frot / portance
!
!---- Couple de frottement sur l'arbre en (N.m)
	coupla = drag_force * ray
	write(*,*)'Couple de frottement = ', drag_force
! 
!---- Puissance dissipée dans le contact [Watts]
	power = coupla * omegav           ! Palier en reotarion continue
	write(*,*)'Puissance = ',power / cpower
!	
	write(*,*)'fini ***** Merci *****'
!
	write(nw,*)'2_debit total sans dim.= ',debit

	if(imp_eps == 1) then
		write(nw,*)' ***    R E S U L T A T S    ***'
		write(nw,*)'Portance HD adimensionnelle = ',portance,' -' 
		write(nw,*)'Portance HD = ',portance * cload,' N'
		write(nw,*)' Angle de calage = ',attitude_angl,' deg.'
		write(nw,*)'Debit total = ',debit,' sans dim.'	  
		write(nw,*)'Debit total = ',debit * cdebit * 1.d6,' cm3/s'
		write(nw,*)'Coef. de frottement (r/c)f = ',cfriction 
		write(nw,*)'Force de frottement resultante f = ',frot,'  sans dim.'
		write(nw,*)'Force de frottement resultante f = ',frot * cfrot,'  N'
		write(nw,*)'Couple de frottement coupla = ',drag_force,'  sans dim.'
		write(nw,*)'Couple de frottement coupla = ',coupla,'  N.m'
		write(nw,*)'Puissance dissipée dans le contact power = ',power / cpower,'  sans dim.'
		write(nw,*)'Puissance dissipée dans le contact power = ',power,'  N'
	endif
!
	write(*,*)'*** CONSULTER LE FICHIER DE SORTIE: res.dat '
	close(nw)
	stop ' *** FIN DE CALCULS ***'
101 format(70X,I10)
102 format(70X,D15.9)
103 format(100000G15.7)
104	format(4(1x,E12.5))
	end program










