!WRF:MODEL_LAYER:CHEMICS
!
!==============================================================================
! Unified all-layer modal gravitational settling and moment-shifted surface
! dry deposition utilities for MADE aerosol schemes (SORGAM, SORGAM-VBS,
! SOA-VBS, SOA-VBS-HET).
!==============================================================================

MODULE module_aer_settling

   IMPLICIT NONE

   PRIVATE
   PUBLIC :: calc_mode_vsed_gh, calc_mode_vturb_gh, made_vdvg_unified, &
             settle_column_implicit, made_settling_driver

   ! Fundamental and lognormal distribution constants matching MADE data modules
   REAL, PARAMETER :: pi      = 3.14159265
   REAL, PARAMETER :: sqrt2   = 1.4142135623730951
   REAL, PARAMETER :: sqrtpi  = 1.7724538509055159
   REAL, PARAMETER :: one3    = 1.0 / 3.0
   REAL, PARAMETER :: two3    = 2.0 / 3.0
   REAL, PARAMETER :: grav    = 9.80622
   REAL, PARAMETER :: boltz   = 1.380658E-23
   REAL, PARAMETER :: threepi = 3.0 * pi
   REAL, PARAMETER :: pss0    = 101325.0
   REAL, PARAMETER :: tss0    = 288.15
   REAL, PARAMETER :: conmin  = 1.0E-16
   REAL, PARAMETER :: f6dpim9 = 1.0E-9 * 6.0 / pi

   REAL, PARAMETER :: sginin = 1.70,   sginia = 2.00,   sginic = 2.5
   REAL, PARAMETER :: dginin = 0.01E-6, dginia = 0.07E-6, dginic = 1.0E-6

   REAL, PARAMETER :: rhoso4  = 1.8E3, rhonh4 = 1.8E3, rhono3 = 1.8E3
   REAL, PARAMETER :: rhona   = 2.2E3, rhocl  = 2.2E3, rhoorg = 1.0E3
   REAL, PARAMETER :: rhoanth = 2.2E3, rhosoil = 2.6E3, rhoseas = 2.2E3
   REAL, PARAMETER :: rhoh2o  = 1.0E3, rhoca  = 2.6E3, rhok   = 2.6E3, rhomg = 2.6E3

   REAL, PARAMETER :: so4fac  = f6dpim9 / rhoso4
   REAL, PARAMETER :: nh4fac  = f6dpim9 / rhonh4
   REAL, PARAMETER :: no3fac  = f6dpim9 / rhono3
   REAL, PARAMETER :: nafac   = f6dpim9 / rhona
   REAL, PARAMETER :: clfac   = f6dpim9 / rhocl
   REAL, PARAMETER :: orgfac  = f6dpim9 / rhoorg
   REAL, PARAMETER :: anthfac = f6dpim9 / rhoanth
   REAL, PARAMETER :: soilfac = f6dpim9 / rhosoil
   REAL, PARAMETER :: seasfac = f6dpim9 / rhoseas
   REAL, PARAMETER :: h2ofac  = f6dpim9 / rhoh2o
   REAL, PARAMETER :: cafac   = f6dpim9 / rhoca
   REAL, PARAMETER :: kfac    = f6dpim9 / rhok
   REAL, PARAMETER :: mgfac   = f6dpim9 / rhomg

   ! 7-point Gauss-Hermite nodes and weights
   INTEGER, PARAMETER :: ngh = 7
   REAL, PARAMETER, DIMENSION(ngh) :: y_gh = (/ &
        -2.651961356835233, -1.673551628767471, -0.816287882858965, 0.0, &
         0.816287882858965,  1.673551628767471,  2.651961356835233 /)
   REAL, PARAMETER, DIMENSION(ngh) :: w_gh = (/ &
         0.0009717812450995, 0.05451558281913, 0.4256072526101, 0.8102646175568, &
         0.4256072526101,    0.05451558281913, 0.0009717812450995 /)

CONTAINS

!==============================================================================

   SUBROUTINE calc_mode_vsed_gh(dg, ln_sg, pdens, rho_air, amu, xlm, vmax, v0, v3)
!
! Compute 0th-moment (number) and 3rd-moment (mass) lognormal gravitational
! settling velocities [m s-1] using moment-shifted 7-point Gauss-Hermite
! quadrature (0th moment centered at dg; 3rd moment centered analytically at
! mass median diameter dg3 = dg * exp(3 * ln(sigma_g)^2)) with Cunningham slip
! correction and iterative Schiller-Naumann non-Stokes drag.
!
      REAL, INTENT(IN)  :: dg, ln_sg, pdens, rho_air, amu, xlm, vmax
      REAL, INTENT(OUT) :: v0, v3

      INTEGER :: ipass, n, it
      REAL :: dconst2, dq, knq, cunq, vstokes, vq, rep, fdrag, sum_v
      REAL :: d_center(2), v_mom(2)

      v0 = 0.0
      v3 = 0.0
      IF (dg <= 0.0 .OR. pdens <= rho_air .OR. amu <= 0.0 .OR. vmax <= 0.0) RETURN

      dconst2     = grav * (pdens - rho_air) / (18.0 * amu)
      d_center(1) = dg
      d_center(2) = dg * EXP(3.0 * ln_sg * ln_sg)

      DO ipass = 1, 2
         sum_v = 0.0
         DO n = 1, ngh
            dq      = d_center(ipass) * EXP(y_gh(n) * sqrt2 * ln_sg)
            knq     = 2.0 * xlm / dq
            cunq    = 1.0 + knq * (1.257 + 0.4 * EXP(-1.1 / MAX(knq, 1.0E-6)))
            vstokes = MAX(0.0, dconst2 * cunq * dq * dq)

            vq = vstokes
            IF (rho_air * vstokes * dq / amu > 1.0E-4) THEN
               DO it = 1, 8
                  rep   = rho_air * vq * dq / amu
                  fdrag = 1.0 + 0.15 * (MAX(rep, 0.0) ** 0.687)
                  vq    = SQRT(MAX(vq * (vstokes / fdrag), 0.0))
               END DO
            END IF

            sum_v = sum_v + w_gh(n) * vq
         END DO
         v_mom(ipass) = MIN(vmax, MAX(0.0, sum_v / sqrtpi))
      END DO

      v3 = v_mom(2)
      v0 = MIN(v_mom(1), v3)

   END SUBROUTINE calc_mode_vsed_gh

!==============================================================================

   SUBROUTINE calc_mode_vturb_gh(dg, ln_sg, pdens, is_coarse, nu, &
                                 dconst1, dconst3, xlm, ra, utscale, zntt, &
                                 vt0, vt3)
!
! Compute 0th-moment (number) and 3rd-moment (mass) lognormal surface
! collection velocity <1 / R_surf(d)> [m s-1] using moment-shifted 7-point
! Gauss-Hermite quadrature matching MADE Peters-Eiden / McKeen / Slinn terms.
!
      REAL,    INTENT(IN)  :: dg, ln_sg, pdens, nu, dconst1, dconst3, xlm
      REAL,    INTENT(IN)  :: ra, utscale, zntt
      LOGICAL, INTENT(IN)  :: is_coarse
      REAL,    INTENT(OUT) :: vt0, vt3

      INTEGER :: ipass, n
      REAL :: dq, knq, cunq, scq, stq, eff_dif, eff_imp, eff_int, rbcor
      REAL :: vdplim, rsurfq, sum_v, d_center(2), v_mom(2)

      vt0 = 0.0
      vt3 = 0.0
      IF (dg <= 0.0 .OR. utscale <= 0.0) RETURN

      d_center(1) = dg
      d_center(2) = dg * EXP(3.0 * ln_sg * ln_sg)

      DO ipass = 1, 2
         sum_v = 0.0
         DO n = 1, ngh
            dq      = d_center(ipass) * EXP(y_gh(n) * sqrt2 * ln_sg)
            knq     = 2.0 * xlm / dq
            cunq    = 1.0 + knq * (1.257 + 0.4 * EXP(-1.1 / MAX(knq, 1.0E-6)))
            scq     = nu * dq / MAX(dconst1 * cunq, 1.0E-30)
            eff_dif = scq ** (-two3)
            stq     = dconst3 * pdens * dq * dq
            eff_imp = (stq / (0.8 + stq)) ** 2
            eff_int = (0.00116 + 0.0061 * zntt) * dq / 1.414E-7
            IF (is_coarse) THEN
               eff_int = MIN(1.0, eff_int)
               rbcor   = EXP(-2.0 * SQRT(MAX(stq, 0.0)))
            ELSE
               rbcor   = 1.0
            END IF
            vdplim = MIN(utscale * (eff_dif + eff_imp + eff_int) * rbcor, 0.02)
            rsurfq = ra + 1.0 / MAX(vdplim, 1.0E-12)
            sum_v  = sum_v + w_gh(n) / MAX(rsurfq, 1.0E-6)
         END DO
         v_mom(ipass) = MAX(0.0, sum_v / sqrtpi)
      END DO

      vt0 = v_mom(1)
      vt3 = v_mom(2)

   END SUBROUTINE calc_mode_vturb_gh

!==============================================================================

   SUBROUTINE made_vdvg_unified(layer, vmax_in, blkta, blkdens, ra, ustar,   &
                                pblh, zntt, rmolm, amu, dgnuc, dgacc, dgcor, &
                                xlm, pdensn, pdensa, pdensc,                 &
                                vsnnuc, vsmnuc, vsnacc, vsmacc,              &
                                vsncor, vsmcor,                              &
                                vdnnuc, vdmnuc, vdnacc, vdmacc,              &
                                vdncor, vdmcor)
!
! Unified surface VSED + VDEP calculation for MADE dry deposition drivers
! when aer_settle_opt > 0. Reuses calc_mode_vsed_gh (identical to aloft
! settling) and moment-shifted calc_mode_vturb_gh so surface removal matches
! the vertical profile. Legacy VDVG_2 remains untouched when aer_settle_opt = 0.
!
      INTEGER, INTENT(IN)  :: layer
      REAL,    INTENT(IN)  :: vmax_in, blkta, blkdens, ra, ustar, pblh, zntt
      REAL,    INTENT(IN)  :: rmolm, amu, dgnuc, dgacc, dgcor, xlm
      REAL,    INTENT(IN)  :: pdensn, pdensa, pdensc
      REAL,    INTENT(OUT) :: vsnnuc, vsmnuc, vsnacc, vsmacc, vsncor, vsmcor
      REAL,    INTENT(OUT) :: vdnnuc, vdmnuc, vdnacc, vdmacc, vdncor, vdmcor

      REAL, PARAMETER :: colctr_bigd = 2.0E-3
      REAL, PARAMETER :: pdens_min = 1000.0, pdens_max = 4000.0
      INTEGER, PARAMETER :: i_wes_cor = 0

      REAL :: vmax_loc, ln_sgn, ln_sga, ln_sgc
      REAL :: dg_i, dg_j, dg_c, rho_i, rho_j, rho_c
      REAL :: dconst1, dconst3, nu, utscale, czh, vt0, vt3

      vmax_loc = vmax_in
      IF (vmax_loc <= 0.0) vmax_loc = 0.50

      ln_sgn = LOG(sginin)
      ln_sga = LOG(sginia)
      ln_sgc = LOG(sginic)

      dg_i  = MIN(MAX(dgnuc, 0.2 * dginin), 10.0 * dginin)
      dg_j  = MIN(MAX(dgacc, 0.2 * dginia), 10.0 * dginia)
      dg_c  = MIN(MAX(dgcor, 0.2 * dginic), 10.0 * dginic)
      rho_i = MIN(pdens_max, MAX(pdens_min, pdensn))
      rho_j = MIN(pdens_max, MAX(pdens_min, pdensa))
      rho_c = MIN(pdens_max, MAX(pdens_min, pdensc))

      CALL calc_mode_vsed_gh(dg_i, ln_sgn, rho_i, blkdens, amu, xlm, vmax_loc, vsnnuc, vsmnuc)
      CALL calc_mode_vsed_gh(dg_j, ln_sga, rho_j, blkdens, amu, xlm, vmax_loc, vsnacc, vsmacc)
      CALL calc_mode_vsed_gh(dg_c, ln_sgc, rho_c, blkdens, amu, xlm, vmax_loc, vsncor, vsmcor)

      IF (layer .EQ. 1) THEN
         dconst1 = boltz * blkta / (threepi * amu)
         dconst3 = ustar / (9.0 * amu * colctr_bigd)
         nu      = amu / blkdens
         utscale = 1.0
         IF (i_wes_cor .EQ. 1 .AND. rmolm .LT. 0.0) THEN
            czh = -1.0 * pblh * rmolm
            IF (czh .GT. 30.0) THEN
               utscale = 0.45 * czh**0.6667
            ELSE
               utscale = 1.0 + (-300.0 * rmolm)**0.6667
            END IF
         END IF
         utscale = ustar * utscale

         CALL calc_mode_vturb_gh(dg_i, ln_sgn, rho_i, .FALSE., nu, dconst1, &
                                 dconst3, xlm, ra, utscale, zntt, vt0, vt3)
         vdnnuc = vsnnuc + vt0
         vdmnuc = vsmnuc + vt3

         CALL calc_mode_vturb_gh(dg_j, ln_sga, rho_j, .FALSE., nu, dconst1, &
                                 dconst3, xlm, ra, utscale, zntt, vt0, vt3)
         vdnacc = vsnacc + vt0
         vdmacc = vsmacc + vt3

         CALL calc_mode_vturb_gh(dg_c, ln_sgc, rho_c, .TRUE., nu, dconst1,  &
                                 dconst3, xlm, ra, utscale, zntt, vt0, vt3)
         vdncor = vsncor + vt0
         vdmcor = vsmcor + vt3
      END IF

   END SUBROUTINE made_vdvg_unified

!==============================================================================

   SUBROUTINE settle_column_implicit(kts, kte, dt, dz, alt_col, vsed_col, q_col)
!
! 1-pass top-down implicit backward-Euler flux-form vertical settling sweep in
! dry-air mass coordinates (m_k = dz_k / alt_k). Unconditionally stable,
! positive-definite, and strictly mass-conserving. Sets outflow v_s(kts)=0 at
! the lowest layer so surface removal stays solely in vertmx + ddvel.
!
      INTEGER, INTENT(IN) :: kts, kte
      REAL,    INTENT(IN) :: dt
      REAL, DIMENSION(kts:kte), INTENT(IN)    :: dz, alt_col, vsed_col
      REAL, DIMENSION(kts:kte), INTENT(INOUT) :: q_col

      INTEGER :: k
      REAL(KIND=8) :: dt8, m_k, alt_k, v_out, c_out, q_old, q_new, flux_in

      dt8     = DBLE(dt)
      flux_in = 0.0D0

      DO k = kte, kts, -1
         alt_k = MAX(DBLE(alt_col(k)), 1.0D-6)
         m_k   = MAX(DBLE(dz(k)), 1.0D-6) / alt_k
         IF (k > kts) THEN
            v_out = MAX(0.0D0, DBLE(vsed_col(k)))
         ELSE
            v_out = 0.0D0
         END IF
         c_out   = (v_out / alt_k) * dt8
         q_old   = MAX(0.0D0, DBLE(q_col(k)))
         q_new   = (m_k * q_old + flux_in * dt8) / (m_k + c_out)
         flux_in = (v_out / alt_k) * q_new
         q_col(k) = REAL(q_new)
      END DO

   END SUBROUTINE settle_column_implicit

!==============================================================================

   SUBROUTINE made_settling_driver( dtstep, config_flags,               &
              t_phy, p_phy, alt, dz8w, chem, h2oai, h2oaj,              &
              vsed_i0, vsed_i3, vsed_j0, vsed_j3, vsed_c0, vsed_c3,     &
              ids,ide, jds,jde, kds,kde,                                &
              ims,ime, jms,jme, kms,kme,                                &
              its,ite, jts,jte, kts,kte                                 )
!
! Generic column-wise aloft gravitational settling driver across all MADE
! aerosol mechanisms (SORGAM, SORGAM-VBS, SOA-VBS, SOA-VBS-HET).
!   aer_settle_opt = 0 : off (bit-identical baseline)
!   aer_settle_opt = 1 : coarse mode only (soila, seas, antha, corn)
!   aer_settle_opt = 2 : all 3 modes (Aitken i, Accumulation j, Coarse c)
!
      USE module_configure, ONLY: grid_config_rec_type
      USE module_state_description

      TYPE(grid_config_rec_type), INTENT(IN) :: config_flags
      INTEGER, INTENT(IN) :: ids,ide, jds,jde, kds,kde, &
                             ims,ime, jms,jme, kms,kme, &
                             its,ite, jts,jte, kts,kte
      REAL, INTENT(IN) :: dtstep

      REAL, DIMENSION(ims:ime, kms:kme, jms:jme), INTENT(IN) :: &
           t_phy, p_phy, alt, dz8w
      REAL, DIMENSION(ims:ime, kms:kme, jms:jme, num_chem), INTENT(INOUT) :: chem
      REAL, DIMENSION(ims:ime, kms:kme, jms:jme), INTENT(INOUT) :: h2oai, h2oaj
      REAL, DIMENSION(ims:ime, kms:kme, jms:jme), INTENT(INOUT) :: &
           vsed_i0, vsed_i3, vsed_j0, vsed_j3, vsed_c0, vsed_c3

      INTEGER, PARAMETER :: nfine = 27, ncor = 3
      REAL, PARAMETER :: pdens_min = 1000.0, pdens_max = 4000.0

      INTEGER :: idx_i(nfine), idx_j(nfine), idx_c(ncor)
      REAL    :: fac_fine(nfine), fac_cor(ncor)
      REAL    :: dz_col(kts:kte), alt_col(kts:kte), q_col(kts:kte)
      REAL    :: v_i0(kts:kte), v_i3(kts:kte), v_j0(kts:kte), v_j3(kts:kte), &
                 v_c0(kts:kte), v_c3(kts:kte)

      INTEGER :: i, j, k, m, p_idx
      REAL :: vmax, ln_sgn, ln_sga, ln_sgc, e36n, e36a, e36c
      REAL :: rho_air, temp, pres, amu, xlm, val
      REAL :: pm_i, m3_i, num_i, pdens_i, dg_i
      REAL :: pm_j, m3_j, num_j, pdens_j, dg_j
      REAL :: pm_c, m3_c, num_c, pdens_c, dg_c

      IF (config_flags%aer_settle_opt <= 0) RETURN

      vmax = config_flags%aer_settle_vmax
      IF (vmax <= 0.0) vmax = 0.50

      idx_i = (/ p_so4ai, p_nh4ai, p_no3ai, p_naai, p_clai,                 &
                 p_asoa1i, p_asoa2i, p_asoa3i, p_asoa4i,                    &
                 p_bsoa1i, p_bsoa2i, p_bsoa3i, p_bsoa4i,                    &
                 p_orgaro1i, p_orgaro2i, p_orgalk1i, p_orgole1i,            &
                 p_orgba1i, p_orgba2i, p_orgba3i, p_orgba4i,                &
                 p_orgpai, p_eci, p_caai, p_kai, p_mgai, p_p25i /)
      idx_j = (/ p_so4aj, p_nh4aj, p_no3aj, p_naaj, p_claj,                 &
                 p_asoa1j, p_asoa2j, p_asoa3j, p_asoa4j,                    &
                 p_bsoa1j, p_bsoa2j, p_bsoa3j, p_bsoa4j,                    &
                 p_orgaro1j, p_orgaro2j, p_orgalk1j, p_orgole1j,            &
                 p_orgba1j, p_orgba2j, p_orgba3j, p_orgba4j,                &
                 p_orgpaj, p_ecj, p_caaj, p_kaj, p_mgaj, p_p25j /)
      fac_fine = (/ so4fac, nh4fac, no3fac, nafac, clfac,                   &
                    orgfac, orgfac, orgfac, orgfac,                         &
                    orgfac, orgfac, orgfac, orgfac,                         &
                    orgfac, orgfac, orgfac, orgfac,                         &
                    orgfac, orgfac, orgfac, orgfac,                         &
                    orgfac, anthfac, cafac, kfac, mgfac, anthfac /)

      idx_c   = (/ p_soila, p_seas, p_antha /)
      fac_cor = (/ soilfac, seasfac, anthfac /)

      ln_sgn = LOG(sginin)
      ln_sga = LOG(sginia)
      ln_sgc = LOG(sginic)
      e36n   = EXP(4.5 * ln_sgn * ln_sgn)
      e36a   = EXP(4.5 * ln_sga * ln_sga)
      e36c   = EXP(4.5 * ln_sgc * ln_sgc)

      DO j = jts, jte
         DO i = its, ite
            DO k = kts, kte
               dz_col(k)  = dz8w(i,k,j)
               alt_col(k) = alt(i,k,j)
               rho_air    = 1.0 / MAX(alt_col(k), 1.0E-6)
               temp       = t_phy(i,k,j)
               pres       = p_phy(i,k,j)
               amu        = 1.458E-6 * temp * SQRT(temp) / (temp + 110.4)
               xlm        = 6.6328E-8 * pss0 * temp / (tss0 * MAX(pres, 1.0))

               ! --- Coarse mode ---
               pm_c = 0.0
               m3_c = 0.0
               DO m = 1, ncor
                  IF (idx_c(m) >= param_first_scalar) THEN
                     val  = MAX(0.0, chem(i,k,j,idx_c(m)) * rho_air)
                     pm_c = pm_c + val
                     m3_c = m3_c + fac_cor(m) * val
                  END IF
               END DO
               num_c = 0.0
               IF (p_corn >= param_first_scalar) &
                  num_c = MAX(0.0, chem(i,k,j,p_corn) * rho_air)

               IF (pm_c > conmin .AND. m3_c > 0.0 .AND. num_c > 0.0) THEN
                  pdens_c = MIN(pdens_max, MAX(pdens_min, f6dpim9 * pm_c / m3_c))
                  dg_c    = (m3_c / (num_c * e36c)) ** one3
                  dg_c    = MIN(MAX(dg_c, 0.2 * dginic), 10.0 * dginic)
                  CALL calc_mode_vsed_gh(dg_c, ln_sgc, pdens_c, rho_air, amu, xlm, &
                                         vmax, v_c0(k), v_c3(k))
               ELSE
                  v_c0(k) = 0.0
                  v_c3(k) = 0.0
               END IF

               ! --- Aitken and Accumulation modes (when aer_settle_opt >= 2) ---
               IF (config_flags%aer_settle_opt >= 2) THEN
                  pm_i = MAX(0.0, h2oai(i,k,j))
                  m3_i = h2ofac * pm_i
                  pm_j = MAX(0.0, h2oaj(i,k,j))
                  m3_j = h2ofac * pm_j

                  DO m = 1, nfine
                     IF (idx_i(m) >= param_first_scalar) THEN
                        val  = MAX(0.0, chem(i,k,j,idx_i(m)) * rho_air)
                        pm_i = pm_i + val
                        m3_i = m3_i + fac_fine(m) * val
                     END IF
                     IF (idx_j(m) >= param_first_scalar) THEN
                        val  = MAX(0.0, chem(i,k,j,idx_j(m)) * rho_air)
                        pm_j = pm_j + val
                        m3_j = m3_j + fac_fine(m) * val
                     END IF
                  END DO

                  num_i = 0.0
                  IF (p_nu0 >= param_first_scalar) &
                     num_i = MAX(0.0, chem(i,k,j,p_nu0) * rho_air)
                  IF (pm_i > conmin .AND. m3_i > 0.0 .AND. num_i > 0.0) THEN
                     pdens_i = MIN(pdens_max, MAX(pdens_min, f6dpim9 * pm_i / m3_i))
                     dg_i    = (m3_i / (num_i * e36n)) ** one3
                     dg_i    = MIN(MAX(dg_i, 0.2 * dginin), 10.0 * dginin)
                     CALL calc_mode_vsed_gh(dg_i, ln_sgn, pdens_i, rho_air, amu, xlm, &
                                            vmax, v_i0(k), v_i3(k))
                  ELSE
                     v_i0(k) = 0.0
                     v_i3(k) = 0.0
                  END IF

                  num_j = 0.0
                  IF (p_ac0 >= param_first_scalar) &
                     num_j = MAX(0.0, chem(i,k,j,p_ac0) * rho_air)
                  IF (pm_j > conmin .AND. m3_j > 0.0 .AND. num_j > 0.0) THEN
                     pdens_j = MIN(pdens_max, MAX(pdens_min, f6dpim9 * pm_j / m3_j))
                     dg_j    = (m3_j / (num_j * e36a)) ** one3
                     dg_j    = MIN(MAX(dg_j, 0.2 * dginia), 10.0 * dginia)
                     CALL calc_mode_vsed_gh(dg_j, ln_sga, pdens_j, rho_air, amu, xlm, &
                                            vmax, v_j0(k), v_j3(k))
                  ELSE
                     v_j0(k) = 0.0
                     v_j3(k) = 0.0
                  END IF
               ELSE
                  v_i0(k) = 0.0
                  v_i3(k) = 0.0
                  v_j0(k) = 0.0
                  v_j3(k) = 0.0
               END IF

               vsed_i0(i,k,j) = v_i0(k)
               vsed_i3(i,k,j) = v_i3(k)
               vsed_j0(i,k,j) = v_j0(k)
               vsed_j3(i,k,j) = v_j3(k)
               vsed_c0(i,k,j) = v_c0(k)
               vsed_c3(i,k,j) = v_c3(k)
            END DO

            ! --- Implicit column settling: Coarse mode ---
            DO m = 1, ncor
               p_idx = idx_c(m)
               IF (p_idx >= param_first_scalar) THEN
                  CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                              v_c3, chem(i,kts:kte,j,p_idx))
               END IF
            END DO
            IF (p_corn >= param_first_scalar) THEN
               CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                           v_c0, chem(i,kts:kte,j,p_corn))
            END IF

            ! --- Implicit column settling: Aitken and Accumulation modes ---
            IF (config_flags%aer_settle_opt >= 2) THEN
               DO m = 1, nfine
                  p_idx = idx_i(m)
                  IF (p_idx >= param_first_scalar) THEN
                     CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                                 v_i3, chem(i,kts:kte,j,p_idx))
                  END IF
                  p_idx = idx_j(m)
                  IF (p_idx >= param_first_scalar) THEN
                     CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                                 v_j3, chem(i,kts:kte,j,p_idx))
                  END IF
               END DO

               IF (p_nu0 >= param_first_scalar) THEN
                  CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                              v_i0, chem(i,kts:kte,j,p_nu0))
               END IF
               IF (p_ac0 >= param_first_scalar) THEN
                  CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, &
                                              v_j0, chem(i,kts:kte,j,p_ac0))
               END IF

               q_col(kts:kte) = h2oai(i,kts:kte,j) * alt_col(kts:kte)
               CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, v_i3, q_col)
               h2oai(i,kts:kte,j) = q_col(kts:kte) / MAX(alt_col(kts:kte), 1.0E-6)

               q_col(kts:kte) = h2oaj(i,kts:kte,j) * alt_col(kts:kte)
               CALL settle_column_implicit(kts, kte, dtstep, dz_col, alt_col, v_j3, q_col)
               h2oaj(i,kts:kte,j) = q_col(kts:kte) / MAX(alt_col(kts:kte), 1.0E-6)
            END IF
         END DO
      END DO

   END SUBROUTINE made_settling_driver

END MODULE module_aer_settling
