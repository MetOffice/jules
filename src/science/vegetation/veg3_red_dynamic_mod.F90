
! *****************************COPYRIGHT****************************************
! (c) Crown copyright, Met Office. All rights reserved.
!
! This routine has been licensed to the other JULES partners for use and
! distribution under the JULES collaboration agreement, subject to the terms and
! conditions set out therein.
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in Veg3 Ecosystem Demography
! *****************************COPYRIGHT****************************************
!
! Some of the content of this file has been produced with the assistance of
! Met Office Github Copilot Enterprise.

MODULE veg3_red_dynamic_mod

IMPLICIT NONE

PRIVATE
PUBLIC :: veg3_red_dynamic

CHARACTER(LEN=*), PARAMETER, PRIVATE :: ModuleName='VEG3_RED_DYNAMIC_MOD'

CONTAINS

!-----------------------------------------------------------------------------
SUBROUTINE veg3_red_dynamic(                                                   &
                !IN Control vars
                dt_red,veg_index_pts,veg_index,veg3_ctrl,land_pts,             &
                nnpft,nmasst,                                                  &
                !IN red_parms
                red_parms,                                                     &
                !IN fields
                growth,mort_add,                                               &
                !IN state
                veg_state,red_state                                            &
                !OUT Diagnostics
                )

!Only get the data structures - the data comes through the calling tree
USE veg3_parm_mod,ONLY:  red_parm_type, veg3_ctrl_type
USE veg3_field_mod,ONLY:  veg_state_type, red_state_type

IMPLICIT NONE

!-----------------------------------------------------------------------------
! Objects with INTENT IN
!-----------------------------------------------------------------------------
TYPE(red_state_type)  :: red_state
TYPE(red_parm_type)   :: red_parms
TYPE(veg_state_type)  :: veg_state
TYPE(veg3_ctrl_type)  :: veg3_ctrl

!----------------------------------------------------------------------------
! Integers with INTENT IN
!----------------------------------------------------------------------------
INTEGER, INTENT(IN) :: land_pts,nnpft,veg_index(land_pts),veg_index_pts,nmasst

!----------------------------------------------------------------------------
! Reals with INTENT IN
!----------------------------------------------------------------------------
REAL, INTENT(IN)   ::                                                          &
growth(land_pts,nnpft),                                                        &
              !  The total carbon assimilate across the PFT area. (kgC m-2 of PFT s-1)
mort_add(land_pts,nnpft,nmasst),                                               &
              !  Additional plant mortality across plant mass (s-1)
dt_red
              !  Dynamic vegetation time-step (s)

!-----------------------------------------------------------------------------
!Local Vars
!-----------------------------------------------------------------------------
INTEGER                ::l,n,k,j

REAL :: carbon_before ! Cohort carbon per gridbox area [kg C m-2].

REAL                   ::                                                      &
P_s(land_pts,nnpft),                                                           &
              !  Total gridbox carbon assimilate devoted to recruitment.
              ! (kgC m-2 s-1)
g0(land_pts,nnpft),                                                            &
              !  Boundary growth for an individual member of the smallest mass
              !  cohort. (kgC s-1)
frac_shade(land_pts,nnpft)
              !  Competitive shading of seedlings in each PFT. (-)


!End of headers

! Initialise vars
veg_state%mort_litC(:,:)    = 0.0
veg_state%cnsrv_veg_red(:)  = 0.0
P_s(:,:)                    = 0.0
g0(:,:)                     = 0.0
frac_shade(:,:)             = 0.0

! Dynamic demographic loop to update the number density of each PFT across the
! PFT mass classes.
DO l = 1,land_pts
  DO n = 1,nnpft
    ! Call to partition the PFT growth onto the mass class structure.
    CALL growth_onto_mass_class(                                               &
      !IN sizing
      red_parms%mclass(n),                                                     &
      !IN PFT parameters
      red_parms%alpha_recrt(n),                                                &
      !IN fields
      veg_state%frac(l,n),growth(l,n),                                         &
      !IN mass-cohort properties
      red_state%plantNumDensity(l,n,1:red_parms%mclass(n)),                    &
      red_state%g_mass_scale(n,1:red_parms%mclass(n)),                         &
      !OUT fields
      P_s(l,n),g0(l,n)                                                         &
      )

    !Estimate the inter-PFT competition.
    DO j = 1, nnpft
      frac_shade(l,n) = MIN(1.0,frac_shade(l,n) + red_parms%comp_coef(n,j)     &
          * veg_state%frac(l,j))
    END DO

    ! Call to update the PFT number density.
    k = red_parms%mclass(n)
    carbon_before = DOT_PRODUCT(red_state%plantNumDensity(l,n,1:k),            &
                                red_state%mass_cohort(n,1:k))
    CALL update_pft_size_structure(                                            &
      !IN sizing
      red_parms%mclass(n),                                                     &
      !IN Control vars
      dt_red,                                                                  &
      !IN PFT parameters
      red_parms%mort_base(n),red_parms%frac_min(n),                            &
      !IN fields
      mort_add(l,n,1:red_parms%mclass(n)),growth(l,n),                         &
      P_s(l,n),g0(l,n),frac_shade(l,n),                                        &
      !IN mass-cohort properties
      red_state%g_mass_scale(n,1:red_parms%mclass(n)),                         &
      red_state%mass_cohort(n,1:red_parms%mclass(n)),                          &
      red_state%crwn_area_mass(n,1:red_parms%mclass(n)),                       &
      !INOUT state
      red_state%plantNumDensity(l,n,1:red_parms%mclass(n)),                    &
      red_state%mort(l,n,1:red_parms%mclass(n)),                               &
      !OUT diagnostics
      veg_state%mort_litC(l,n)                                                 &
      )

    veg_state%cnsrv_veg_red(l) = veg_state%cnsrv_veg_red(l) +                  &
      (DOT_PRODUCT(red_state%plantNumDensity(l,n,1:k),                         &
                   red_state%mass_cohort(n,1:k)) - carbon_before) -            &
      (growth(l,n) * veg_state%frac(l,n) - veg_state%mort_litC(l,n)) * dt_red

      ! Divide mort_litC by the PFT fraction (not re-estimated yet)
    IF (veg_state%frac(l,n) > 0.0) THEN
      veg_state%mort_litC(l,n) = veg_state%mort_litC(l,n) /                    &
        veg_state%frac(l,n)
    ELSE
      veg_state%mort_litC(l,n) = 0.0
    END IF

  END DO
END DO

END SUBROUTINE veg3_red_dynamic
!-----------------------------------------------------------------------------

!-----------------------------------------------------------------------------
SUBROUTINE growth_onto_mass_class(                                             &
                !IN sizing
                mclass,                                                        &
                !IN PFT parameters
                alpha_recrt,                                                   &
                !IN fields
                frac,growth,                                                   &
                !IN mass-cohort properties
                plantNumDensity,g_mass_scale,                                  &
                !OUT fields
                P_s, g0                                                        &
                )

IMPLICIT NONE

!-----------------------------------------------------------------------------
! Integers with INTENT IN
!-----------------------------------------------------------------------------
INTEGER, INTENT(IN) :: mclass
              !  Number of mass classes for this PFT.

!-----------------------------------------------------------------------------
! Reals with INTENT IN
!-----------------------------------------------------------------------------
REAL, INTENT(IN)     ::                                                        &
alpha_recrt,                                                                   &
              !  Fraction of PFT growth devoted to recruitment. (-)
frac,                                                                          &
              !  PFT fraction across the gridbox. (-)
growth,                                                                        &
              !  The total carbon assimilate across the PFT area. (kgC m-2 s-1)
plantNumDensity(mclass),                                                       &
              !  Population density within each mass cohort. (m-2)
g_mass_scale(mclass)
              !  Allometric scaling of growth across the mass cohorts.

!-----------------------------------------------------------------------------
! Reals with INTENT OUT
!-----------------------------------------------------------------------------
REAL, INTENT(OUT)    ::                                                        &
P_s,                                                                           &
              !  Gridbox carbon assimilate devoted to recruitment. (kgC m-2 s-1)
g0
              !  Boundary growth for an individual member of the smallest mass
              !  cohort. (kgC s-1)

!-----------------------------------------------------------------------------
!Local Vars
!-----------------------------------------------------------------------------
INTEGER              :: k

REAL                 ::                                                        &
P_a,                                                                           &
              !  The total PFT carbon assimilate across the gridbox.
              !  (kgC m-2 s-1)
G_struct,                                                                      &
              ! Total gridbox carbon assimilate devoted to vegetation
              ! structural growth. (kgC m-2 s-1)
plantNumDensity_g_sum
              !  Summation of the relative cohort contribution towards the
              !  total PFT assimilate (m-2)

!End of headers

! Initialise vars
P_s                     = 0.0
g0                      = 0.0
plantNumDensity_g_sum   = 0.0

! Sum product of the number density and the allometric scaling
DO k = 1, mclass
  plantNumDensity_g_sum = plantNumDensity_g_sum                                &
    + plantNumDensity(k) * g_mass_scale(k)
END DO

! Partition the growth into recruitment and structural growth
P_a = frac * growth
P_s = alpha_recrt * P_a
G_struct = (1.0 - alpha_recrt) * P_a

IF (plantNumDensity_g_sum > 0) THEN
  g0 = G_struct / plantNumDensity_g_sum
END IF

IF (growth < 0.0) THEN
  ! Recruitment does not apply when growth is negative. The associated
  ! shrinkage is instead applied via g0/g_mass_scale metabolic (phi_g)
  ! scaling in update_pft_size_structure.
  P_s = 0.0

  ! Adjust g0 to account for the loss of recruitment
  IF (plantNumDensity_g_sum > 0) THEN
    g0 = P_a / plantNumDensity_g_sum
  END IF

END IF

END SUBROUTINE growth_onto_mass_class
!-----------------------------------------------------------------------------

!-----------------------------------------------------------------------------
SUBROUTINE update_pft_size_structure(                                          &
                !IN sizing
                mclass,                                                        &
                !IN Control vars
                dt_red,                                                        &
                !IN PFT parameters
                mort_base,frac_min,                                            &
                !IN fields
                mort_add,growth,P_s,g0,frac_shade,                             &
                !IN mass-cohort properties
                g_mass_scale,mass_cohort,crwn_area_mass,                       &
                !INOUT state
                plantNumDensity,mort,                                          &
                !OUT diagnostics
                mort_litC                                                      &
                )

IMPLICIT NONE

!-----------------------------------------------------------------------------
! Integers with INTENT IN
!-----------------------------------------------------------------------------
INTEGER, INTENT(IN) :: mclass
              !  Number of mass classes for this PFT.

!-----------------------------------------------------------------------------
! Reals with INTENT IN
!-----------------------------------------------------------------------------
REAL, INTENT(IN)     ::                                                        &
dt_red,                                                                        &
              !  Dynamic vegetation time-step (s)
mort_base,                                                                     &
              !  Background mortality rate for this PFT. (s-1)
frac_min,                                                                      &
              !  Minimum vegetation fraction for this PFT. (-)
mort_add(mclass),                                                              &
              !  Additional plant mortality across plant mass (s-1)
growth,                                                                        &
              !  The total carbon assimilate across the PFT area. (kgC m-2 s-1)
P_s,                                                                           &
              !  Gridbox carbon assimilate devoted to recruitment. (kgC m-2 s-1)
g0,                                                                            &
              !  Boundary growth for an individual member of the smallest mass
              !  cohort. (kgC s-1)
frac_shade,                                                                    &
              !  Competitive shading of seedlings in this PFT.
g_mass_scale(mclass),                                                          &
              !  Allometric scaling of growth across the mass cohorts.
mass_cohort(mclass),                                                           &
              !  Mass of an individual member of each mass cohort. (kgC)
crwn_area_mass(mclass)
              !  Crown area of an individual member of each mass cohort. (m2)

!-----------------------------------------------------------------------------
! Reals with INTENT INOUT
!-----------------------------------------------------------------------------
REAL, INTENT(IN OUT)  ::                                                       &
plantNumDensity(mclass),                                                       &
              !  Population density within each mass cohort. (m-2)
mort(mclass)
              !  Mortality rate within each mass cohort. (s-1)

!-----------------------------------------------------------------------------
! Reals with INTENT OUT
!-----------------------------------------------------------------------------
REAL, INTENT(OUT)    :: mort_litC
              !  Mortality/demographic litter for this PFT, normalised per
              !  unit gridbox area, veg3_red_dynamics renormalises to
              !  PFT canopy area. (kgC m-2 s-1)

!-----------------------------------------------------------------------------
!Local Vars
!-----------------------------------------------------------------------------
INTEGER              :: k

REAL                 ::                                                        &
g_mass(mclass),                                                                &
              !  Individual growth across the mass cohorts. (kgC s-1)
dplantNumDensity_dt(mclass),                                                   &
              !  Net rate of change of population density within each mass
              ! cohort. (m-2 s-1)
flux_in(mclass),                                                               &
              ! Rate of change of population growing into a mass cohort.
              ! (m-2 s-1)
flux_out(mclass),                                                              &
              ! Rate of change of population growing out of a mass cohort.
              ! (m-2 s-1)
frac_check
              ! The difference between the minimum vegetation fraction and the
              ! updated fraction. (-)

!End of headers

! Initialise vars
mort_litC               = 0.0
frac_check              = 0.0
dplantNumDensity_dt(:)  = 0.0
flux_in(:)              = 0.0
flux_out(:)             = 0.0

! Precompute growth for every cohort so downward transfers can use the
! metabolic scaling of the cohort above.
g_mass(:) = g0 * g_mass_scale(:)

DO k = 1, mclass
  IF (growth < 0.0) THEN
    ! Negative growth is represented as a downward shrinkage flux of
    ! individuals through the mass classes.
    mort(k) = mort_base + mort_add(k)

    IF (k < mclass) THEN
      ! Flux shrinking down into this class from the class above
      flux_in(k) = - plantNumDensity(k+1) * g_mass(k+1)                        &
        / (mass_cohort(k+1) - mass_cohort(k))
    ELSE
      flux_in(k) = 0.0
    END IF

    IF (k == 1) THEN
      ! Truncate shrinkage at the lowest mass class - individuals cannot
      ! shrink below the lowest mass class, so we reduce the litterfall flux
      ! to account for the negative growth.
      flux_out(k) = 0.0
      mort_litC = mort_litC + plantNumDensity(k) * g_mass(k)

    ELSE
      ! Flux shrinking out of this class into the class below
      flux_out(k) = - plantNumDensity(k) * g_mass(k)                           &
        / (mass_cohort(k) - mass_cohort(k-1))
    END IF

  ELSE
    mort(k) = mort_base + mort_add(k)

    IF (k == 1) THEN
      ! Seedling flux
      flux_in(k) = P_s / mass_cohort(k) * (1.0 - frac_shade)
      mort_litC = mort_litC + frac_shade * P_s

    ELSE
      ! Flux into mass class
      flux_in(k) = flux_out(k-1)

    END IF

    IF (k == mclass) THEN
      ! Truncate growth at the top mass class
      flux_out(k) = 0.0
      mort_litC = mort_litC + plantNumDensity(k) * g_mass(k)

    ELSE
      flux_out(k) = plantNumDensity(k) * g_mass(k) / (mass_cohort(k+1)         &
        - mass_cohort(k))

    END IF

  END IF

  ! Update the number density
  dplantNumDensity_dt(k) = flux_in(k) - flux_out(k)                            &
    - mort(k) * plantNumDensity(k)

  !Prevent the mass class from being exhausted over a timestep
  IF (plantNumDensity(k)                                                       &
      + (dplantNumDensity_dt(k) * dt_red) < 0.0 ) THEN
    dplantNumDensity_dt(k) = -plantNumDensity(k) / dt_red
    mort_litC =  mort_litC                                                     &
      + (dplantNumDensity_dt(k) - flux_out(k))                                 &
      * mass_cohort(k)

  ELSE
    mort_litC = mort_litC + mort(k)                                            &
    * plantNumDensity(k) * mass_cohort(k)

  END IF

  plantNumDensity(k) = plantNumDensity(k)                                      &
      + dplantNumDensity_dt(k) * dt_red
  frac_check = frac_check + plantNumDensity(k)                                 &
    * crwn_area_mass(k)

END DO

! If the resultant vegetation fraction is less than the minimum
! fraction, add trees to the lowest mass class to make up the difference
IF (frac_check < frac_min) THEN
  ! Take this additional carbon from the litterfall flux
  mort_litC = mort_litC - (frac_min - frac_check)/crwn_area_mass(1) *          &
              mass_cohort(1) / dt_red
  plantNumDensity(1) = plantNumDensity(1)                                      &
    +(frac_min - frac_check) / crwn_area_mass(1)

END IF

END SUBROUTINE update_pft_size_structure
!-----------------------------------------------------------------------------

END MODULE veg3_red_dynamic_mod
