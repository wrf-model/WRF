!
MODULE module_nest_bdy_balance

!  The boundary values of a nest: potential temperature and geopotential are
!  interpolated from the parent each on its own, so in the nest's outermost
!  rows the two no longer balance. Here the geopotential crosses as its
!  departure from a hydrostatically balanced column, and the nest adds the
!  balanced column of its own boundary theta and column mass.

   USE module_domain
   USE module_configure
   IMPLICIT NONE
   PRIVATE
   PUBLIC :: nest_ph_departure, nest_bdy_balance_ph

CONTAINS

   SUBROUTINE balanced_ph( kds, kde, kms, kme, hypso, c1h, c2h, c3h, c4h, &
                           c3f, c4f, dnw, ptop, mut, th, phb, phh )

!  The geopotential perturbation of a column in hydrostatic balance on
!  its ground: the layer thickness from the column's own theta (moist
!  theta where the model carries it) at the pressure of the coordinate,
!  summed up from phb(kds), less phb.  The model's equation of state has
!  the inverse density proportional to theta, so a geopotential that
!  keeps this sum gives a pressure without the level-to-level noise of
!  the theta it goes with.  The thickness is the one the model inverts
!  for that density under each hypsometric_opt (calc_p_rho_phi).  What
!  the sum leaves out (the weight of the water vapour) stays in the
!  departure, on the parent and on the nest alike.

      USE module_model_constants, ONLY : r_d, cvpm, p1000mb
      IMPLICIT NONE

      INTEGER, INTENT(IN) :: kds, kde, kms, kme, hypso
      REAL, DIMENSION(kms:kme), INTENT(IN)  :: c1h, c2h, c3h, c4h, c3f, c4f, dnw
      REAL, DIMENSION(kms:kme), INTENT(IN)  :: th, phb
      REAL, INTENT(IN) :: ptop, mut
      REAL(KIND(0.d0)), DIMENSION(kms:kme), INTENT(OUT) :: phh

      REAL(KIND(0.d0)) :: phi, p, alt, pfd, pfu
      INTEGER :: k

      phh = 0.d0
      phi = DBLE( phb(kds) )
      DO k = kds, kde-1
         p   = DBLE( c3h(k) )*mut + c4h(k) + ptop
         alt = DBLE( r_d )/p1000mb*th(k)*( p/p1000mb )**cvpm
         IF ( hypso == 2 ) THEN
            pfd = DBLE( c3f(k)   )*mut + c4f(k)   + ptop
            pfu = DBLE( c3f(k+1) )*mut + c4f(k+1) + ptop
            phi = phi + alt*p*LOG( pfd/pfu )
         ELSE
            phi = phi - DBLE( dnw(k) )*( DBLE( c1h(k) )*mut + c2h(k) )*alt
         END IF
         phh(k+1) = phi - phb(k+1)
      END DO

   END SUBROUTINE balanced_ph

   SUBROUTINE nest_ph_departure( grid )

!  On a domain coupled for the boundary forcing (couple_or_uncouple_em):
!  replace the coupled geopotential perturbation by the coupled departure
!  from the balanced column (balanced_ph). The caller keeps the coupled
!  field and puts it back before the uncoupling. One row past the patch is
!  done too: the coupling has exchanged the halo.

      USE module_model_constants, ONLY : t0
      IMPLICIT NONE

      TYPE(domain), INTENT(INOUT) :: grid

      INTEGER :: ids, ide, kds, kde, jds, jde, ims, ime, kms, kme, jms, jme, &
                 ips, ipe, kps, kpe, jps, jpe
      INTEGER :: i, j, k, m
      REAL    :: mut
      REAL, ALLOCATABLE, DIMENSION(:) :: th, phb
      REAL(KIND(0.d0)), ALLOCATABLE, DIMENSION(:) :: phh

      CALL get_ijk_from_grid( grid,                                       &
                              ids, ide, jds, jde, kds, kde,             &
                              ims, ime, jms, jme, kms, kme,             &
                              ips, ipe, jps, jpe, kps, kpe )
      m = 1
      ALLOCATE( th(kms:kme), phb(kms:kme), phh(kms:kme) )
      th = 0. ; phb = 0. ; phh = 0.d0
      DO j = MAX( jds, jps-m, jms ), MIN( jde-1, jpe+m, jme )   ! clamp: the halo row inside the memory
      DO i = MAX( ids, ips-m, ims ), MIN( ide-1, ipe+m, ime )   ! clamp: the halo column inside the memory
         mut = grid%mub(i,j) + grid%mu_2(i,j)
         DO k = kds, kde-1
            th(k) = grid%t_2(i,k,j)/( grid%c1h(k)*mut + grid%c2h(k) ) + t0
         END DO
         phb(kds:kde) = grid%phb(i,kds:kde,j)
         CALL balanced_ph( kds, kde, kms, kme, grid%hypsometric_opt,                      &
                           grid%c1h(kms:kme), grid%c2h(kms:kme), grid%c3h(kms:kme),     &
                           grid%c4h(kms:kme), grid%c3f(kms:kme), grid%c4f(kms:kme),     &
                           grid%dnw(kms:kme), grid%p_top, mut, th, phb, phh )
         DO k = kds, kde
            grid%ph_2(i,k,j) = grid%ph_2(i,k,j) - ( grid%c1f(k)*mut + grid%c2f(k) )*phh(k)
         END DO
      END DO
      END DO
      DEALLOCATE( th, phb, phh )

   END SUBROUTINE nest_ph_departure

   SUBROUTINE nest_bdy_balance_ph( ngrid, config_flags, cdt )

!  The boundary arrays of ph hold the coupled departure from balance (the
!  nest's now, and the tendency toward the parent's, nest_ph_departure on
!  both).  Add the balanced column of the boundary's own theta and column
!  mass, at the start and at the end of the parent step (cdt), out to the
!  one row past the patch that bdy_interp1 fills and the relaxation reads.

      IMPLICIT NONE

      TYPE(domain), INTENT(INOUT) :: ngrid
      TYPE(grid_config_rec_type), INTENT(IN) :: config_flags
      REAL, INTENT(IN) :: cdt

      INTEGER :: ids, ide, kds, kde, jds, jde, ims, ime, kms, kme, jms, jme, &
                 ips, ipe, kps, kpe, jps, jpe
      INTEGER :: i, j, b, sbw, sz, i1, i2, j1, j2

      CALL get_ijk_from_grid( ngrid,                                       &
                              ids, ide, jds, jde, kds, kde,             &
                              ims, ime, jms, jme, kms, kme,             &
                              ips, ipe, jps, jpe, kps, kpe )
      sbw = config_flags%spec_bdy_width
      sz  = MIN( MAX( config_flags%spec_zone, config_flags%relax_zone + 1 ), sbw )
      i1 = MAX( ids, ips-1, ims ) ; i2 = MIN( ide-1, ipe+1, ime )   ! clamp: the halo column inside the memory
      j1 = MAX( jds, jps-1, jms ) ; j2 = MIN( jde-1, jpe+1, jme )   ! clamp: the halo row inside the memory

      DO b = 1, sz
         i = ids + b - 1
         IF ( i >= i1 .AND. i <= i2 ) THEN
            DO j = j1, j2
               CALL one_column( i, j, ngrid%mu_bxs(j,1,b), ngrid%mu_btxs(j,1,b),              &
                                ngrid%t_bxs(j,kms:kme,b),  ngrid%t_btxs(j,kms:kme,b),         &
                                ngrid%ph_bxs(j,kms:kme,b), ngrid%ph_btxs(j,kms:kme,b) )
            END DO
         END IF
         i = ide - b
         IF ( i >= i1 .AND. i <= i2 ) THEN
            DO j = j1, j2
               CALL one_column( i, j, ngrid%mu_bxe(j,1,b), ngrid%mu_btxe(j,1,b),              &
                                ngrid%t_bxe(j,kms:kme,b),  ngrid%t_btxe(j,kms:kme,b),         &
                                ngrid%ph_bxe(j,kms:kme,b), ngrid%ph_btxe(j,kms:kme,b) )
            END DO
         END IF
         j = jds + b - 1
         IF ( j >= j1 .AND. j <= j2 ) THEN
            DO i = i1, i2
               CALL one_column( i, j, ngrid%mu_bys(i,1,b), ngrid%mu_btys(i,1,b),              &
                                ngrid%t_bys(i,kms:kme,b),  ngrid%t_btys(i,kms:kme,b),         &
                                ngrid%ph_bys(i,kms:kme,b), ngrid%ph_btys(i,kms:kme,b) )
            END DO
         END IF
         j = jde - b
         IF ( j >= j1 .AND. j <= j2 ) THEN
            DO i = i1, i2
               CALL one_column( i, j, ngrid%mu_bye(i,1,b), ngrid%mu_btye(i,1,b),              &
                                ngrid%t_bye(i,kms:kme,b),  ngrid%t_btye(i,kms:kme,b),         &
                                ngrid%ph_bye(i,kms:kme,b), ngrid%ph_btye(i,kms:kme,b) )
            END DO
         END IF
      END DO

   CONTAINS

      SUBROUTINE one_column( i, j, mu0, mut0, tb, tbt, pb, pbt )
         USE module_model_constants, ONLY : t0
         INTEGER, INTENT(IN) :: i, j
         REAL, INTENT(IN)    :: mu0, mut0
         REAL, DIMENSION(kms:kme), INTENT(IN)    :: tb, tbt
         REAL, DIMENSION(kms:kme), INTENT(INOUT) :: pb, pbt
         REAL, DIMENSION(kms:kme) :: th, phb
         REAL(KIND(0.d0)), DIMENSION(kms:kme) :: phh, dep, now
         REAL    :: mut
         INTEGER :: k
         th = 0. ; phb = 0. ; phh = 0.d0 ; dep = 0.d0 ; now = 0.d0
         phb(kds:kde) = ngrid%phb(i,kds:kde,j)
!        the end of the parent step
         mut = ngrid%mub(i,j) + mu0 + cdt*mut0
         DO k = kds, kde-1
            th(k) = ( tb(k) + cdt*tbt(k) )/( ngrid%c1h(k)*mut + ngrid%c2h(k) ) + t0
         END DO
         CALL balanced_ph( kds, kde, kms, kme, ngrid%hypsometric_opt,                      &
                           ngrid%c1h(kms:kme), ngrid%c2h(kms:kme), ngrid%c3h(kms:kme),     &
                           ngrid%c4h(kms:kme), ngrid%c3f(kms:kme), ngrid%c4f(kms:kme),     &
                           ngrid%dnw(kms:kme), ngrid%p_top, mut, th, phb, phh )
         DO k = kds, kde
            dep(k) = DBLE( pb(k) ) + DBLE( cdt )*pbt(k)                              &
                   + ( ngrid%c1f(k)*mut + ngrid%c2f(k) )*phh(k)
         END DO
!        now
         mut = ngrid%mub(i,j) + mu0
         DO k = kds, kde-1
            th(k) = tb(k)/( ngrid%c1h(k)*mut + ngrid%c2h(k) ) + t0
         END DO
         CALL balanced_ph( kds, kde, kms, kme, ngrid%hypsometric_opt,                      &
                           ngrid%c1h(kms:kme), ngrid%c2h(kms:kme), ngrid%c3h(kms:kme),     &
                           ngrid%c4h(kms:kme), ngrid%c3f(kms:kme), ngrid%c4f(kms:kme),     &
                           ngrid%dnw(kms:kme), ngrid%p_top, mut, th, phb, phh )
         DO k = kds, kde
            now(k) = DBLE( pb(k) ) + ( ngrid%c1f(k)*mut + ngrid%c2f(k) )*phh(k)
            pb(k)  = now(k)
            pbt(k) = ( dep(k) - now(k) )/cdt
         END DO
      END SUBROUTINE one_column

   END SUBROUTINE nest_bdy_balance_ph

END MODULE module_nest_bdy_balance

!WRF:MEDIATION_LAYER:NESTING
!
SUBROUTINE med_force_domain ( parent_grid , nested_grid )
   USE module_domain
   USE module_configure
#ifdef DM_PARALLEL
   USE module_dm, ONLY : intercomm_active, &
                         mpi_comm_to_kid, mpi_comm_to_mom, which_kid
#else
   USE module_dm, ONLY : intercomm_active
#endif

   USE module_nest_bdy_balance, ONLY : nest_ph_departure, nest_bdy_balance_ph

   IMPLICIT NONE
   TYPE(domain), POINTER :: parent_grid , nested_grid
   LOGICAL :: balance_ph
   REAL, ALLOCATABLE, DIMENSION(:,:,:) :: ph_parent, ph_nest   ! the coupled geopotential, put back before the uncoupling
   TYPE(domain), POINTER :: grid
   INTEGER nlev, msize
#if !defined(MAC_KLUDGE)
   TYPE (grid_config_rec_type)            :: config_flags
#endif

! ----------------------------------------------------------
! ------------------------------------------------------
! Interface blocks
! ------------------------------------------------------
   INTERFACE
! ------------------------------------------------------
!    Interface definitions for EM CORE
! ------------------------------------------------------
#if (EM_CORE == 1)
#if !defined(MAC_KLUDGE)
! ------------------------------------------------------
!    These routines are supplied by module_dm.F from the
!    external communication package (e.g. external/RSL)
! ------------------------------------------------------
      SUBROUTINE interp_domain_em_part1 ( grid, intermediate_grid, ngrid, config_flags   &
!
#        include "dummy_new_args.inc"
!
                 )
         USE module_domain
         USE module_configure
         TYPE(domain), POINTER :: grid          ! name of the grid being dereferenced (must be "grid")
         TYPE(domain), POINTER :: intermediate_grid
         TYPE(domain), POINTER :: ngrid
         TYPE (grid_config_rec_type)            :: config_flags
#        include "dummy_new_decl.inc"
      END SUBROUTINE interp_domain_em_part1

      SUBROUTINE force_domain_em_part2 ( grid, nested_grid, parent_grid, config_flags   &
!
#        include "dummy_new_args.inc"
!
                 )
         USE module_domain
         USE module_configure
         TYPE(domain), POINTER :: grid          ! name of the grid being dereferenced (must be "grid")
         TYPE(domain), POINTER :: nested_grid
	 TYPE(domain), POINTER :: parent_grid   ! KAL added for vertical nesting
         TYPE (grid_config_rec_type)            :: config_flags
#        include "dummy_new_decl.inc"
      END SUBROUTINE force_domain_em_part2

! ----------------------------------------------------------
!    This routine is supplied by dyn_em/couple_or_uncouple_em.F
! ----------------------------------------------------------
      SUBROUTINE couple_or_uncouple_em ( grid, config_flags , couple  &
!
#        include "dummy_new_args.inc"
!
                 )
         USE module_domain
         USE module_configure
         TYPE(domain), INTENT(INOUT)            :: grid
         TYPE (grid_config_rec_type)            :: config_flags
         LOGICAL, INTENT(   IN) :: couple
#        include "dummy_new_decl.inc"
      END SUBROUTINE couple_or_uncouple_em
#endif
#endif
   END INTERFACE
! ----------------------------------------------------------
! End of Interface blocks
! ----------------------------------------------------------
! ----------------------------------------------------------
! ----------------------------------------------------------
! Executable code
! ----------------------------------------------------------
! ----------------------------------------------------------
!    Forcing calls for EM CORE.
! ----------------------------------------------------------
#if (EM_CORE == 1 && defined( DM_PARALLEL ))
# if !defined(MAC_KLUDGE)
   CALL model_to_grid_config_rec ( nested_grid%id , model_config_rec , config_flags )
   ! non-hydrostatic nests on the parent's levels
   balance_ph = config_flags%non_hydrostatic .AND. config_flags%vert_refine_method .EQ. 0

   grid => nested_grid%intermediate_grid
#  if (defined(MOVE_NESTS) || ((!defined(KEEP_INT_AROUND)) && (!defined(SGIALTIX)) && (!defined(FUJITSU_FX10))))
!   IF ( intercomm_active(grid%id) ) THEN
     CALL alloc_space_field ( grid, grid%id , 1 , 2 ,  .TRUE. , intercomm_active(grid%id),    &
                            grid%sd31, grid%ed31, grid%sd32, grid%ed32, grid%sd33, grid%ed33, &
                            grid%sm31,  grid%em31,  grid%sm32,  grid%em32,  grid%sm33,  grid%em33, &
                            grid%sp31,  grid%ep31,  grid%sp32,  grid%ep32,  grid%sp33,  grid%ep33, &
                            grid%sp31x, grid%ep31x, grid%sp32x, grid%ep32x, grid%sp33x, grid%ep33x,&
                            grid%sp31y, grid%ep31y, grid%sp32y, grid%ep32y, grid%sp33y, grid%ep33y,&
                            grid%sm31x, grid%em31x, grid%sm32x, grid%em32x, grid%sm33x, grid%em33x, &   ! x-xpose
                            grid%sm31y, grid%em31y, grid%sm32y, grid%em32y, grid%sm33y, grid%em33y  &   ! y-xpose
     )
!   ENDIF
#  endif

   ! couple parent domain
   grid => parent_grid
   IF ( grid%active_this_task ) THEN
     CALL push_communicators_for_domain(grid%id)
   ! swich config_flags to point to parent rconfig info
     CALL model_to_grid_config_rec ( grid%id , model_config_rec , config_flags )
     CALL couple_or_uncouple_em ( grid , config_flags ,  .true. &
!
#         include "actual_new_args.inc"
!
                                )
     IF ( balance_ph ) THEN
       ALLOCATE( ph_parent(LBOUND(grid%ph_2,1):UBOUND(grid%ph_2,1),LBOUND(grid%ph_2,2):UBOUND(grid%ph_2,2), &
                 LBOUND(grid%ph_2,3):UBOUND(grid%ph_2,3)) )
       ph_parent = grid%ph_2
       CALL nest_ph_departure ( grid )
     ENDIF
     CALL pop_communicators_for_domain
   ENDIF
   ! couple nested domain
   grid => nested_grid
   IF ( grid%active_this_task ) THEN
     CALL push_communicators_for_domain(grid%id)
     CALL model_to_grid_config_rec ( grid%id , model_config_rec , config_flags )
     CALL couple_or_uncouple_em ( grid , config_flags ,  .true. &
!
#         include "actual_new_args.inc"
!
                                   )
     IF ( balance_ph ) THEN
       ALLOCATE( ph_nest(LBOUND(grid%ph_2,1):UBOUND(grid%ph_2,1),LBOUND(grid%ph_2,2):UBOUND(grid%ph_2,2), &
                 LBOUND(grid%ph_2,3):UBOUND(grid%ph_2,3)) )
       ph_nest = grid%ph_2
       CALL nest_ph_departure ( grid )
     ENDIF
     CALL pop_communicators_for_domain
   ENDIF
   ! perform first part: transfer data from parent to intermediate domain
   ! at the same resolution but on the same decomposition as the nest
   ! note that this will involve communication on multiple DM procs
   grid => parent_grid
   CALL model_to_grid_config_rec ( grid%id , model_config_rec , config_flags )
   !
   ! Added following line to handle adaptive time step.  This should probably
   !   go somewhere else, but I'm not sure where.
   !   
   ! T. Hutchinson, WSI  1/23/07
   !

   IF ( parent_grid%active_this_task .AND. nested_grid%active_this_task ) THEN
     nested_grid%intermediate_grid%dt = grid%dt
   ENDIF
   IF ( parent_grid%active_this_task ) THEN
     CALL BYTE_BCAST( parent_grid%dt,RWORDSIZE,mpi_comm_to_kid( which_kid( nested_grid%id ) , parent_grid%id ))
   ELSE IF ( nested_grid%active_this_task ) THEN
     CALL BYTE_BCAST( nested_grid%dt,RWORDSIZE,mpi_comm_to_mom( nested_grid%id ) )
   ENDIF

   IF ( parent_grid%active_this_task .OR. nested_grid%active_this_task ) THEN
     CALL wrf_dm_nestexchange_init

     CALL interp_domain_em_part1 ( grid , nested_grid%intermediate_grid, nested_grid, config_flags  &
!
#         include "actual_new_args.inc"
!
                                    )
   ENDIF

  IF ( nested_grid%active_this_task ) THEN
   grid => nested_grid%intermediate_grid
      ! perform 2nd part: run interpolation on the intermediate domain
      ! and compute the values for the nest boundaries
      ! note that this is all local (no communication)
   CALL model_to_grid_config_rec ( nested_grid%id , model_config_rec , config_flags )
   CALL force_domain_em_part2 ( grid, nested_grid, parent_grid, config_flags   &
!
#          include "actual_new_args.inc"
!
                                   )
   IF ( balance_ph ) CALL nest_bdy_balance_ph ( nested_grid, config_flags, grid%dt )
  ENDIF
   ! uncouple the nest
   grid => nested_grid
   IF ( grid%active_this_task ) THEN
     CALL push_communicators_for_domain(grid%id)
     CALL model_to_grid_config_rec ( grid%id , model_config_rec , config_flags )
     IF ( balance_ph ) THEN
       grid%ph_2 = ph_nest
       DEALLOCATE( ph_nest )
     ENDIF
     CALL couple_or_uncouple_em ( grid , config_flags ,  .false.  &
!
#          include "actual_new_args.inc"
!
                                   )
     CALL pop_communicators_for_domain
   ENDIF
   ! uncouple the parent
   grid => parent_grid
   IF ( grid%active_this_task ) THEN
     CALL push_communicators_for_domain(grid%id)
     CALL model_to_grid_config_rec ( grid%id , model_config_rec , config_flags )
     IF ( balance_ph ) THEN
       grid%ph_2 = ph_parent
       DEALLOCATE( ph_parent )
     ENDIF
     CALL couple_or_uncouple_em ( grid , config_flags ,  .false.  &
!
#          include "actual_new_args.inc"
!
                                )
     CALL pop_communicators_for_domain
   ENDIF
   IF ( nested_grid%first_force ) THEN
      nested_grid%first_force = .FALSE.
   ENDIF
   nested_grid%dtbc = 0.
!
   grid => nested_grid%intermediate_grid
#  if (defined(MOVE_NESTS) || ((!defined(KEEP_INT_AROUND)) && (!defined(SGIALTIX)) && (!defined(FUJITSU_FX10))))
   IF ( intercomm_active(grid%id) ) THEN
     CALL dealloc_space_field ( grid )
   ENDIF
#  endif
# endif
#endif
! ------------------------------------------------------
!    End of Forcing calls for EM CORE.
! ------------------------------------------------------
   RETURN
END SUBROUTINE med_force_domain


