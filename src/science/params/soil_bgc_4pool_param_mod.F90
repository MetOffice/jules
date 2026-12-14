! *****************************COPYRIGHT****************************************
! (c) Crown copyright, Met Office. All rights reserved.
!
! This routine has been licensed to the other JULES partners for use and
! distribution under the JULES collaboration agreement, subject to the terms and
! conditions set out therein.
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in Soil Biogeochemistry
! *****************************COPYRIGHT****************************************
!
! Some of the content of this file has been produced with the assistance of
! Met Office Github Copilot Enterprise.
!
! Description:
!   Parameters coupling vegetation litter to the 4-pool soil carbon model.
!   Allocation and initialisation are called from the existing RED setup.

MODULE soil_bgc_4pool_param_mod

IMPLICIT NONE

PRIVATE

PUBLIC :: soil_parm_type, soil_parms
PUBLIC :: soil_bgc_4pool_parm_allocate, soil_bgc_4pool_parm_init

TYPE :: soil_parm_type
  LOGICAL :: l_layeredc
              ! Layered (.TRUE.) or single-layer (.FALSE.) soil carbon.
  INTEGER :: soil_bgc_model
              ! Soil biogeochemistry model in use.
  INTEGER :: dim_cslayer
              ! Number of soil carbon layers.
  INTEGER :: dim_cs1
              ! Number of soil carbon pools.
  REAL    :: tau_lit
              ! Litter decomposition rate exponent for the vertical litter
              ! profile [m-1].
  REAL    :: litc_norm
              ! Normalisation for the vertical litter profile [m].
  REAL    :: resp_frac_a
  REAL    :: resp_frac_b
  REAL    :: resp_frac_c
              ! Dimensionless coefficients relating clay content to the
              ! fraction of soil respiration that forms new soil C.
  REAL, ALLOCATABLE :: dzsoil(:)
              ! Soil layer thicknesses [m].
END TYPE soil_parm_type

TYPE(soil_parm_type), PROTECTED :: soil_parms

CHARACTER(LEN=*), PARAMETER :: ModuleName = 'SOIL_BGC_4POOL_PARAM_MOD'

CONTAINS

SUBROUTINE soil_bgc_4pool_parm_allocate()

USE ancil_info,       ONLY: dim_cslayer
USE missing_data_mod, ONLY: rmdi

IMPLICIT NONE

ALLOCATE(soil_parms%dzsoil(dim_cslayer))
soil_parms%dzsoil = rmdi

END SUBROUTINE soil_bgc_4pool_parm_allocate

!-------------------------------------------------------------------------------

SUBROUTINE soil_bgc_4pool_parm_init()

USE jules_soil_biogeochem_mod, ONLY: l_layeredc, soil_bgc_model, tau_lit
USE ancil_info,               ONLY: dim_cslayer, dim_cs1
#if !defined(UM_JULES)
USE jules_soil_mod,           ONLY: dzsoil
USE veg_param,                ONLY: litc_norm
#endif
USE parkind1,                 ONLY: jpim, jprb
USE yomhook,                  ONLY: lhook, dr_hook

IMPLICIT NONE

! Coefficients relating clay content to the fraction of soil respiration
! that forms new soil C (i.e. is NOT released to the atmosphere).
REAL, PARAMETER :: resp_frac_a_local = 4.0895
REAL, PARAMETER :: resp_frac_b_local = 2.672
REAL, PARAMETER :: resp_frac_c_local = -0.0786

INTEGER(KIND=jpim), PARAMETER :: zhook_in = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb) :: zhook_handle
CHARACTER(LEN=*), PARAMETER :: RoutineName = 'SOIL_BGC_4POOL_PARM_INIT'

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

soil_parms%l_layeredc     = l_layeredc
soil_parms%soil_bgc_model = soil_bgc_model
soil_parms%dim_cslayer    = dim_cslayer
soil_parms%dim_cs1        = dim_cs1
soil_parms%tau_lit        = tau_lit
soil_parms%resp_frac_a    = resp_frac_a_local
soil_parms%resp_frac_b    = resp_frac_b_local
soil_parms%resp_frac_c    = resp_frac_c_local
#if !defined(UM_JULES)
soil_parms%litc_norm      = litc_norm
soil_parms%dzsoil(:)      = dzsoil(1:dim_cslayer)
#else
soil_parms%litc_norm      = 1.0
soil_parms%dzsoil(:)      = 0.0
#endif

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)

END SUBROUTINE soil_bgc_4pool_parm_init

END MODULE soil_bgc_4pool_param_mod
