# DynGraisse — Paliers poroélastiques mésalignés (modèle de Herschel-Bulkley)

Solveur numérique en Fortran pour l'analyse hydrodynamique de paliers lisses finis, poreux, élastiques et potentiellement mésalignés, lubrifiés par une graisse non newtonienne modélisée par la loi de **Herschel-Bulkley** (régularisation de Papanastasiou, `m_reg = 150.0`), avec prise en compte de la porosité et du glissement interfacial (**Morgan-Cameron** / **Beavers-Joseph**).

## Article associé
* **Titre :** *Numerical Modeling of Finite Porous Journal Bearings Lubricated with Grease Using Herschel-Bulkley Non-Newtonian Fluids*
* **Auteurs :** B. Bouchehit, P. Hasseler, B. Bou-Saïd
* **Affiliations :**
  * Department of Mechanical Engineering, Faculty of Technology, University of 20 Août 1955 Skikda, Algérie
  * LaMCoS UMR 5259, CNRS INSA-Lyon, Villeurbanne, France
* **Auteur correspondant :** benyebka.bou-said@insa-lyon.fr
* **Date d'en-tête du code :** 09/08/2026

## Architecture du code (extrait fourni)
* `module variable` : déclaration des paramètres globaux, constantes (`ndata = 10`, `m_reg = 150.0`) et tableaux allouables (`theta`, `z_bar`, `y_bar`, `dh0theta`, `xsi`, `gg`, `v_v`).
* `program DynGraisse` :
  * Lecture des paramètres géométriques, rhéologiques, numériques et d'état (`align`, `pore`, `gliss`, `frelax`).
  * Calcul des grandeurs adimensionnelles (pression, charge, débit, frottement, puissance, perméabilité, épaisseur relative).
  * Boucle externe de Picard (relaxation `beta_p = 0.1d0`) couplant :
    * le calcul des intégrales de Dowson (`CALCUL_INTEGRALES_DOWSON`),
    * les coefficients effectifs de Reynolds (`Gx`, `Gz`, `qx`),
    * la résolution de l'équation de Reynolds par PSOR (`RESOLUTION_REYNOLDS_PSOR`).
  * Post-traitement : portance, nombre de Sommerfeld, angle de calage, gradients de pression, vitesses (`CALCUL_VITESSES_FILM`), intégration par Simpson (`simpson`), frottement et puissance dissipée.

> **Note sur la complétude du dépôt :** L'extrait fourni contient `module variable` et `program DynGraisse`. Assurez-vous d'ajouter dans le dépôt les routines externes référencées (`CALCUL_INTEGRALES_DOWSON`, `RESOLUTION_REYNOLDS_PSOR`, `force`, `grad_theta`, `grad_z`, `CALCUL_VITESSES_FILM`, `simpson`) ainsi que les fichiers d'entrée.

## Fichiers d'entrée attendus
* Fichier actif par défaut : `don_non_osc.txt` (rotation à vitesse constante).
* Variantes commentées dans le code : `don_osc.txt`, `don_valid.txt`, `don_valid2.txt`, `don_valid3.txt`.

## Fichiers de sortie générés
* **Synthèse & profils :** `res.dat`, `pression_mediane.dat`, `theta.dat`, `hij.dat`, `pij.dat` (ces trois derniers si `imp_eps == 1`).
* **Champs de vitesses et contraintes (si `imp_eps == 1`) :** `umij.dat`, `wmij.dat`, `vitu.dat`, `vitv.dat`, `vitw.dat`, `vituh.dat`, `vitvh.dat`, `vitwh.dat`, `tau_ijk.dat`, `tauh_ijk.dat`.

## Compilation et exécution
* **Environnement historique :** Fortran PowerStation / Microsoft Developer Studio (utilisation de `gettim` et formats `101`/`102` à largeur fixe `70X`).
* **Portabilité (gfortran) :** Si vous compilez avec `gfortran`, vérifiez la compatibilité de `gettim` (ou remplacez-la par `cpu_time` / `system_clock`) et conservez l'encodage/alignement strict des fichiers `don_*.txt`.

Exemple indicatif (après ajout des sous-programmes) :
```bash
gfortran -O2 -o DynGraisse variables.f90 routines.f90 DynGraisse.f90
./DynGraisse