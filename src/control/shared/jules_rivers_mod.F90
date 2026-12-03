! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************

MODULE jules_rivers_mod

!------------------------------------------------------------------------------
! Description:
!   Contains river routing options and a namelist for setting them
!   This currently holds both "physics" and control variables
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!------------------------------------------------------------------------------

USE missing_data_mod, ONLY: imdi, rmdi

USE um_types, ONLY: real_jlslsm

USE ereport_mod, ONLY: ereport

IMPLICIT NONE

!------------------------------------------------------------------------------
! Module constants
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! Scalar parameters.
INTEGER, PARAMETER ::                                                          &
   rivers_um_trip = 1
                            ! value of i_river_vn indicating that the UM
                            ! TRIP linear model is to be used.
INTEGER, PARAMETER ::                                                          &
   rivers_rfm = 2
                            ! value of i_river_vn indicating that the RFM
                            ! Kinematic Wave model is to be used.
INTEGER, PARAMETER ::                                                          &
   rivers_trip = 3
                            ! value of i_river_vn indicating that the TRIP
                            ! linear model is to be used.

INTEGER, PARAMETER ::                                                          &
   rivers_camaflood = 4
                            ! Value of i_river_vn indicating that the
                            ! local intertial equation version of
                            ! CaMa-Flood is to be used.

INTEGER, PARAMETER :: inland_drainage = -10
    ! The value of nextx_grid that indicates an inland drainage point, i.e. an
    ! endorheic catchment. This should be <0 and should not be either of sea or
    ! river_mouth, nor should it appear in flow_dir_river_edge.

INTEGER, PARAMETER :: river_mouth = -9
  ! The value of nextx_grid that indicates a river mouth. This should be <0 and
  ! should not be either of sea or inland_drainage, nor should it appear in
  ! flow_dir_river_edge.

INTEGER, PARAMETER :: sea = 0
    ! The value of flow direction that is used to indicate a sea point.
    ! This value is used to set the flow direction variable in this code, but
    ! it need not be the value used to indicate sea in the input ancillary
    ! file. This value should be <1 and must not be any of flow_dir_river(1:8),
    ! dir_mouth or dir_inland_drainage.
    ! This value is also used to indicate sea in river_mask.

INTEGER, PARAMETER :: rfm_land = 2
  ! The value of rfm_land_rp indicating a land point.
INTEGER, PARAMETER :: rfm_river = 1
  ! The value of rfm_land_rp indicating a river point.
INTEGER, PARAMETER :: rfm_sea = 0
  ! The value of rfm_land_rp indicating a sea point.
  ! This is only used in the UM.

! Values used with trip_globe_shape - selecting the shape of Earth used in TRIP
! river routing.
INTEGER, PARAMETER :: globe_spherical = 1
INTEGER, PARAMETER :: globe_ellipsoidal = 2

! Values used with lake_water_conserve_method - selecting different fields for
! use in water conservation of lake evaporation.
INTEGER, PARAMETER :: use_fqw_surft  = 1
INTEGER, PARAMETER :: use_elake_surft = 2

!------------------------------------------------------------------------------
! Array parameters.

! The values in any flow direction ancillary layer must be consistent with the
! size and values of flow_dir_delta, e.g. a flow direction of 1 is used with
! flow_dir_delta(1,:) to indicate flow to the north.

INTEGER,PARAMETER :: flow_dir_delta(8,2) = RESHAPE( [                          &
!       1    2     3    4     5    6      7   8
!       N    NE    E    SE    S    SW     W   NW
!  x offsets:
        0,   1,    1,    1,   0,   -1,   -1,  -1,                              &
!  y offsets:
        1,   1,    0,   -1,  -1,   -1,    0,   1                               &
         ], [ 8,2 ] )

!      Components of displacement (number of gridboxes) in x and
!      y directions to the immediately downstream gridbox.
!      The elements in the 2nd dimension are x and y respectively.
!             e.g. flow_dir_delta(1,1:2)=(/0,1/)
!             flow_dir_delta(1,2)=1 means 1 gridbox in the N (y) direction
!             flow_dir_delta(1,1)=0 means no displacement in the W-E (x)
!                                 direction

!------------------------------------------------------------------------------
! Items set in namelist
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! Namelist items used by more than one routing scheme.
!------------------------------------------------------------------------------
LOGICAL ::                                                                     &
   l_rivers = .FALSE.                                                          &
                            ! Switch for runoff routing
   ,l_minor_reservoirs = .FALSE.                                               &
                            ! Switch for minor_reservoirs.
                            ! .TRUE.  = consider minor reservoirs
                            ! .FALSE. = do not consider  minor reservoirs
   ,l_riv_overbank = .FALSE.                                                   &
                            ! Logical to control overbank inundation
   ,l_outflow_per_river = .FALSE.                                              &
                 ! Internal flag where exact usage depends on the parent model
                 ! as a result of the order of namelist reading:
                 !   oasis_rivers, jules_rivers_props, jules_output.
                 ! When TRUE:
                 ! - OASIS-Rivers: OASIS send field contains
                 !   outflow_per_river so river number ancillary should be
                 !   specified in jules_rivers_props.
                 ! - Standalone: The river number ancillary has been specified
                 !   so outflow_per_river should be present in jules_output.
                 ! Both cases are checked once the latter namelist is read.
                 ! Additionally, rivers_outflow_rp is added to the dump.
   ,l_inland_outflow = .FALSE.                                                 &
                 ! Internal flag which is set to TRUE when at least one of the
                 ! following is true:
                 ! - OASIS send field contains 'inland_outflow'
                 ! - The diagnostic 'inland_outflow_rp' has been requested
                 ! - UM-TRIP when l_inland = T
   ,l_init_storage = .FALSE.                                                   &
                 ! Set to true if an initial river storage ancillary file is
                 ! used
   ,l_reservoirs = .FALSE.
                            ! Switch for reservoirs.
                            ! .TRUE.  = consider major reservoirs
                            ! .FALSE. = do not consider reservoirs

INTEGER ::                                                                     &
   nstep_rivers = imdi                                                         &
                            ! Number of model timesteps between calls to
                            ! river routing.
   ,i_river_vn  = imdi                                                         &
                            ! integer representation of river routing type
                            !   1 == 'um_trip'
                            !   2 == 'rfm'
                            !   3 == 'trip'
                            !   4 == 'camaflood'
   ,a_thresh = imdi
                            ! threshold area (TRIP: pixels; RFM: km)

!------------------------------------------------------------------------------
! Namelist items for TRIP.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
   lake_water_conserve_method = imdi                                           &
                            ! Selects different fields for use in water
                            ! conservation of lake evaporation.
  ,trip_globe_shape = imdi
                            ! Selects the shape of Earth used in TRIP river
                            !routing.

REAL(KIND=real_jlslsm) ::                                                      &
   rivers_meander = rmdi                                                       &
                            ! meander ratio for rivers - the ratio of
                            ! actual river length to the calculated length
   ,rivers_speed = rmdi
                            ! flow speed for rivers (m s-1)

!------------------------------------------------------------------------------
! Namelist items for RFM.
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm) ::                                                      &
    runoff_factor = rmdi                                                       &
                            ! runoff volume factor
   ,cland  = rmdi                                                              &
                            ! land wave speed (m/s)
   ,criver = rmdi                                                              &
                            ! subsurface river wave speed (m/s)
   ,cbland  = rmdi                                                             &
                            ! subsurface land wave speed (m/s)
   ,cbriver = rmdi                                                             &
                            ! subsurface river wave speed (m/s)
   ,retl = rmdi                                                                &
                            ! return flow (land squares) (<1)
   ,retr = rmdi
                            ! return flow (river squares) (<1)

!------------------------------------------------------------------------------
! Namelist items for CaMa-Flood.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
   dt_rivers_len = imdi
     ! Maximum timestep length for CaMa-Flood river routing (s). This is input
     ! as an integer for convenience and converted to a REAL.

LOGICAL ::                                                                     &
   l_adapt_timestep = .FALSE.                                                  &
     ! Switch to select an adaptive timestep length.
     ! TRUE means use adaptive timestep.
     ! FALSE means use fixed timestep.
   ,l_sea_level = .FALSE.                                                      &
     ! Switch controlling how water level at river mouth is set.
     ! TRUE: the water level at mouth equals mean sea level.
     ! FALSE: the water level at mouth is set to the top of the river channel
     ! at the mouth.
     ! In both cases the value can be modified by l_vary_sea_level (q.v.).
   ,l_vary_sea_level = .FALSE.
     ! Switch activating time variation of water level at river mouths.
     ! TRUE: water level at mouth includes a time-varying component.
     ! FALSE: water level at mouth is constant in time.

REAL(KIND=real_jlslsm) ::                                                      &
   alpha_stability = rmdi                                                      &
     ! Coefficient used to improve stability by reducing timestep length below
     ! that calculated from the CFL condition.
   ,dt_rivers = rmdi                                                           &
     ! Maximum timestep length for CaMa-Flood river routing (s)
     ! = REAL(dt_rivers_len).
     ! The actual timestep length can be shorter if l_adapt_timestep=T.
   ,length_mouth = rmdi                                                        &
     ! Length scale used for calculations at river mouths and inland drainage
     ! points, replacing the distance to the next downstream point (m).
   ,manning_flood = rmdi
     ! Manning coefficient for floodplain (1)

!------------------------------------------------------------------------------
! Single namelist definition for UM and standalone
!------------------------------------------------------------------------------
NAMELIST  /jules_rivers/                                                       &
  l_rivers, l_reservoirs, l_minor_reservoirs, l_riv_overbank,                  &
  l_adapt_timestep, l_sea_level,                                               &
  l_vary_sea_level, i_river_vn, nstep_rivers,                                  &
  trip_globe_shape,                                                            &
  cland, criver, cbland, cbriver, runoff_factor, retl, retr,                   &
  a_thresh, rivers_meander, rivers_speed, lake_water_conserve_method,          &
  alpha_stability, dt_rivers_len, length_mouth, manning_flood

!------------------------------------------------------------------------------
! Note that items declared below here are not in the jules_rivers namelist.
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! Definitions and characteristics of the river routing grid
!------------------------------------------------------------------------------
! Scalar variables
INTEGER ::                                                                     &
    nx_rivers = 0                                                              &
                            ! row length for rivers grid
   ,ny_rivers = 0                                                              &
                            ! column length for rivers grid
   ,n_rivers = 0
                            ! number of rivers in the River number ancillary
                            ! - identifies the River an outflow gridbox belongs
                            !   to by assigning a river number [1:n_rivers]


REAL(KIND=real_jlslsm) ::                                                      &
   rivers_dx = rmdi                                                            &
                            ! Size of gridbox of regular rivers grid
                            ! in x direction. If l_coord_latlon=T, the units
                            ! are degrees of longitude, otherwise units are
                            ! unknown.
   ,rivers_dy = rmdi                                                           &
                            ! Size of gridbox of regular rivers grid
                            ! in y direction. If l_coord_latlon=T, the units
                            ! are degrees of latitude, otherwise units are
                            ! unknown.
   ,rivers_x1 = rmdi                                                           &
                            ! x coordinate of of westernmost (first) column of
                            ! gridpoints on the regular rivers grid.
   ,rivers_y1 = rmdi                                                           &
                            ! y coordinate of "southernmost" (first) row of
                            ! gridpoints on the regular rivers grid.
   ,rivers_length = rmdi
                            ! Size of gridbox of rivers grid (m).
      ! This is used:
      !   to calculate gridbox areas (if l_coord_latlon=F);
      !   as a length scale for RFM;
      !   as a length scale for overbank inundation with l_riv_hypsometry=F.

!------------------------------------------------------------------------------
! Variables that describe the land grid (not the river grid).
! If the model grid is 1-D, this is the notional 2-D grid across which the
! land points can be scattered. In many cases we expect this grid to
! be identical to the full JULES model grid (where that is 2D), but as these
! grid descriptors are input via a namelist this grid can in principle be
! larger than the model grid.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
   nx_land_grid  = imdi                                                        &
                            ! Row length of land grid.
   ,ny_land_grid = imdi
                            ! Column length of land grid.

REAL(KIND=real_jlslsm) ::                                                      &
   land_dx = rmdi                                                              &
                            ! Size in x direction of gridbox of (regular) full
                            ! land grid. If l_coord_latlon=T, this is
                            ! longitude in degrees, otherwise units are
                            ! unknown.
   ,land_dy = rmdi                                                             &
                            ! Size in y direction of gridbox of (regular) full
                            ! land grid. If l_coord_latlon=T, this is
                            ! latitude in degrees, otherwise units are
                            ! unknown.
   ,x1_land_grid  = rmdi                                                       &
                            ! x coordinate of "western-most" (i.e. first)
                            ! column of gridpoints on a regular full land
                            ! grid. If l_coord_latlon=T, this is longitude in
                            ! degrees, otherwise units are unknown.
   ,y1_land_grid  = rmdi
                            ! y coordinate of "southern-most" (i.e. first)
                            ! row of gridpoints on a regular full land
                            ! grid. If l_coord_latlon=T, this is latitude in
                            ! degrees, otherwise units are unknown.

!------------------------------------------------------------------------------
! Further river variables.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
    np_rivers = 0,                                                             &
                            ! Number of river points, i.e. the number of points
                            ! in the rivers grid at which routing is calculated
    np_rivers_upstream = 0
                            ! Used with CaMa-Flood, this is the number of
                            ! river points excluding both river mouths and
                            ! inland drainage (termination) points - that is,
                            ! it is the total number of points that are
                            ! upstream of these termination locations.

LOGICAL ::                                                                     &
   l_trivial_mapping = .FALSE.                                                 &
                            ! Flag indicating if the land and river points
                            ! are identical (and in the same order) and hence
                            ! fields can be moved between grids simply by
                            ! copying.
   ,rivers_reglatlon = .TRUE.                                                  &
                            ! Flag indicating if rivers grid is regular in
                            ! latitude and longitude. See above for
                            ! definition of a regular grid.
   ,rivers_regrid   = .FALSE.                                                  &
                            ! Flag indicating if variables on the land grid
                            ! need to be regridded (interpolated) to the river
                            ! routing grid.
                            ! Grids are considered consistent (and therefore
                            ! regridding is not required) if they are of the
                            ! same resolution and points on one coincide with
                            ! points on the other. These grids can be handled
                            ! by a 1:1 mapping. We do not require that all
                            ! locations have to be in both grids (though that
                            ! is desirable), nor do the points need to be
                            ! presented in the same order in both grids.
                            !   FALSE grids are consistent and fields can be
                            !     transferred between grids through a simple
                            !     mapping
                            !   TRUE grids differ and regridding is required.
   ,rivers_first    = .TRUE.                                                   &
                            ! TRUE indicates first river rivers timestep
   ,rivers_call     = .FALSE.
                            ! Flag that is TRUE on timesteps when rivers are
                            ! called, otherwise FALSE.

!------------------------------------------------------------------------------
! Further variables for TRIP.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
   nseqmax   = imdi
                            ! Maximum value of routing grid sequence.

CHARACTER(LEN=*), PARAMETER, PRIVATE :: ModuleName='JULES_RIVERS_MOD'

!------------------------------------------------------------------------------
TYPE :: rivers_data_type
  REAL, ALLOCATABLE :: tot_surf_runoff_gb(:)
                           !  accumulated surface runoff (production)
                           !  between calls to rivers (kg m-2 s-1)
  REAL, ALLOCATABLE :: tot_sub_runoff_gb(:)
                           !  accumulated sub-surface runoff (production)
                           !  rate between calls to rivers (kg m-2 s-1)
  REAL, ALLOCATABLE :: acc_lake_evap_gb(:,:)
                           !  accumulated lake evap over river routing
                           !  timestep (Kg/m2) - on 2D full global field
  REAL, ALLOCATABLE :: rivers_sto_per_m2_on_landpts(:)
                           ! Water storage (kg m-2) on land points
  REAL, ALLOCATABLE :: rivers_adj_on_landpts(:)
                           ! adjustment factor for water storage on landpts
  INTEGER, ALLOCATABLE :: map_river_to_land_points(:)
                           ! List of coincident land point numbers, on
                           ! river points.
                           ! For every river point, this is the matching land
                           ! point. Only used when rivers_regrid=F.
  INTEGER, ALLOCATABLE :: global_land_index(:)
                           ! List of indices for the land grid.
                           ! For every land point, this gives the location in a
                           ! 2-D grid. Only used after initialisation when
                           ! rivers_regrid=T.

  ! Arrays defined on rivers points
  INTEGER, ALLOCATABLE :: rfm_iarea_rp(:)
                            ! Number of pixels draining to a pixel
  INTEGER, ALLOCATABLE :: rfm_land_rp(:)
                            ! Flag to indicate river grid pixel type
                            !    0 = sea, 1 = river, 2 = land
  INTEGER, ALLOCATABLE :: rivers_index_rp(:)
                            ! Index of points where routing is calculated.
                            ! This index refers to position in the river grid.
  INTEGER, ALLOCATABLE :: rivers_next_rp(:)
                            ! Index (river point number) of the next downstream
                            ! point.
  INTEGER, ALLOCATABLE :: rivers_seq_rp(:)
                            ! River routing pathway sequence
  INTEGER, ALLOCATABLE :: rivers_outflow_number_rp(:)
                            ! Maps ocean outflow gridboxes to the river they
                            !    belong to (on river points)
                            ! Used for coupling to ocean model
  REAL(KIND=real_jlslsm), ALLOCATABLE :: land_fraction_rp(:)
                            ! Land fraction on river points
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_sto_rp(:)
                            ! Water storage (kg)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_lat_rp(:)
                            ! River routing point latitude
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_lon_rp(:)
                            ! River routing point longitude
  !*** These should be integers; sort later
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_ilat_rp(:)
                            ! River routing index in latitude direction
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_ilon_rp(:)
                            ! River routing index in longitude direction
  !*** These should be integers; sort later
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_x_coord_rp(:)
                            ! River routing point projection x coordinate.
                            ! Units can differ between input datasets.
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_y_coord_rp(:)
                            ! River routing point projection y coordinate.
                            ! Units can differ between input datasets.
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rflow_rp(:)
                            ! River outflow on river vector (kg/m2/s)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rrun_rp(:)
                            ! Runoff after river routing on river
                            ! vector (kg/m2/s)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rrun_surf_rp(:)
                            ! Surface runoff after river routing on river
                            ! vector (kg/m2/s)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rrun_sub_surf_rp(:)
                            ! Sub-surface runoff after river routing on river
                            ! vector (kg/m2/s)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: sub_surf_roff_rp(:)
    ! OASIS-Rivers: Sub-surface runoff on river vector (kg m-2 s-1)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: surf_roff_rp(:)
    ! OASIS-Rivers: Surface runoff on river vector (kg m-2 s-1)

  !----------------------------------------------------------------------------
  ! CaMa-Flood ancillary variables defined on land points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: sea_level_lp(:)
    ! Sea level at river mouth, relative to top of river channel (m). This is
    ! used to provide a time-varying lateral boundary condition and is defined
    ! on land points because that is the only way to get time-varying inputs
    ! to standalone JULES (time-varying river grid input is not coded for).

  !----------------------------------------------------------------------------
  ! CaMa-Flood ancillary variables defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: channel_depth(:)
    ! River channel depth (to bankfull level) (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: channel_width(:)
    ! River channel width (at bankfull level) (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: mean_sea_level(:)
    ! Mean sea level elevation at river mouth, relative to top of river
    ! channel (m). Only values at river mouths are used.
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_distance(:)
    ! Distance to next downstream gridpoint (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_elevation(:)
    ! Elevation of top of river channel (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_length(:)
    ! Length of river reach (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_manning(:)
    ! Manning roughness coefficient for river channel (1).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: sea_level(:)
    ! Sea level at river mouth, relative to top of river channel (m).

  !----------------------------------------------------------------------------
  ! CaMa-Flood prognostic variables defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: flood_flow(:)
    ! Flow on floodplain (m3 s-1).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: flood_flow_prev(:)
    ! Flow on floodplain on previous timestep (m3 s-1).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: flood_storage(:)
    ! Floodplain storage (m3).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: flood_storage_prev(:)
    ! Floodplain storage at start of previous timestep (m3).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_depth_prev(:)
    ! Depth of water in river channel at start of previous timestep (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_channel_flow(:)
    ! Flow in river channel (m3 s-1).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_channel_storage(:)
    ! River channel storage (m3). This includes storage above bankfull level
    ! but still over the river channel.
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_flow_prev(:)
    ! Flow in river channel from previous timestep (m3 s-1).

  !----------------------------------------------------------------------------
  ! CaMa-Flood diagnostic variables defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: river_depth(:)
    ! Depth of water in river channel (m).

  !----------------------------------------------------------------------------
  ! Minor reservoir ancillary variables, defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: minor_res_capacity(:)
    ! Storage capacity of minor reservoirs (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: minor_res_frac(:)
    ! Catchment area of minor reservoirs as fraction of area.

  !----------------------------------------------------------------------------
  ! Minor reservoir prognostic variables, defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: minor_res_storage(:)
    ! Water stored in minor reservoirs (kg).

  !----------------------------------------------------------------------------
  ! Variables for coupling with water resources.
  !----------------------------------------------------------------------------
  REAL, ALLOCATABLE :: tot_abstracted_minor_res_global(:)
                           !  Water abstracted from minor reservoirs over river
                           !  timestep, on global land points (kg).
  REAL, ALLOCATABLE :: tot_net_abstracted_river_global(:)
                           ! Water abstracted from rivers over river timestep,
                           ! on global land points(kg m-2).

  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_flowobs1_rp(:)
                            ! Initial (observed) river flow (kg m-2 s-1)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_surfstore_rp(:)
                            ! Surface storage (m3)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_substore_rp(:)
                            ! Sub-surface storage (m3)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_flowin_rp(:)
                            ! Surface lateral inflow (m3)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_bflowin_rp(:)
                            ! Sub-surface lateral inflow (m3)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_rivflow_rp(:)
                            ! Surface river flow (m3 s-1)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rfm_baseflow_rp(:)
                            ! Sub-surface flow (m3 s-1)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_boxareas_rp(:)
                            ! Gridbox area of each river grid pixel (m2)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: rivers_outflow_rp(:)
                            ! River outflow into the ocean (kg s-1)
  REAL(KIND=real_jlslsm), ALLOCATABLE :: inland_outflow_rp(:)
                            ! Inland basin flow into soil moisture (kg m-2 s-1)

  !----------------------------------------------------------------------------
  ! Reservoir ancillary variables, defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_capacity(:)
    ! Storage capacity of reservoirs (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_catch(:)
    ! Catchment area of reservoirs (m).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_year(:)
    ! Initialisation year of reservoirs.
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_critical(:)
    ! Critical storage of reservoir (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_flood(:)
    ! Flood storage of reservoir (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_emergency(:)
    ! Emergency storage of reservoir (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_normal_release(:)
    ! Normal release rate of reservoir (kg s-1).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_flood_release(:)
    ! Flood release rate of reservoir (kg s-1).

  !----------------------------------------------------------------------------
  ! Reservoir prognostic variables, defined on river points.
  !----------------------------------------------------------------------------
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_storage(:)
    ! Water stored in reservoirs (kg).
  REAL(KIND=real_jlslsm), ALLOCATABLE :: res_cap_current(:)
    ! Capacity of currently active reservoirs (kg).

  ! Variables for coupling with water resources.
  !----------------------------------------------------------------------------
  REAL, ALLOCATABLE :: tot_abstracted_res_global(:)
                           !  Water abstracted from reservoirs over river
                           !  timestep, on global land points (kg).
END TYPE rivers_data_type

TYPE :: rivers_type
  REAL, POINTER :: tot_surf_runoff_gb(:)
  REAL, POINTER :: tot_sub_runoff_gb(:)
  REAL, POINTER :: acc_lake_evap_gb(:,:)
  REAL, POINTER :: rivers_sto_per_m2_on_landpts(:)
  REAL, POINTER :: rivers_adj_on_landpts(:)
  INTEGER, POINTER :: map_river_to_land_points(:)
  INTEGER, POINTER :: global_land_index(:)
  INTEGER, POINTER :: rfm_iarea_rp(:)
  INTEGER, POINTER :: rfm_land_rp(:)
  INTEGER, POINTER :: rivers_index_rp(:)
  INTEGER, POINTER :: rivers_next_rp(:)
  INTEGER, POINTER :: rivers_seq_rp(:)
  INTEGER, POINTER :: rivers_outflow_number_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: land_fraction_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_sto_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_lat_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_lon_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_ilat_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_ilon_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_x_coord_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_y_coord_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rflow_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rrun_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rrun_surf_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rrun_sub_surf_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: sub_surf_roff_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: surf_roff_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: sea_level_lp(:)
  REAL(KIND=real_jlslsm), POINTER :: channel_depth(:)
  REAL(KIND=real_jlslsm), POINTER :: channel_width(:)
  REAL(KIND=real_jlslsm), POINTER :: mean_sea_level(:)
  REAL(KIND=real_jlslsm), POINTER :: river_distance(:)
  REAL(KIND=real_jlslsm), POINTER :: river_elevation(:)
  REAL(KIND=real_jlslsm), POINTER :: river_length(:)
  REAL(KIND=real_jlslsm), POINTER :: river_manning(:)
  REAL(KIND=real_jlslsm), POINTER :: sea_level(:)
  REAL(KIND=real_jlslsm), POINTER :: flood_flow(:)
  REAL(KIND=real_jlslsm), POINTER :: flood_flow_prev(:)
  REAL(KIND=real_jlslsm), POINTER :: flood_storage(:)
  REAL(KIND=real_jlslsm), POINTER :: flood_storage_prev(:)
  REAL(KIND=real_jlslsm), POINTER :: river_depth_prev(:)
  REAL(KIND=real_jlslsm), POINTER :: river_channel_flow(:)
  REAL(KIND=real_jlslsm), POINTER :: river_channel_storage(:)
  REAL(KIND=real_jlslsm), POINTER :: river_flow_prev(:)
  REAL(KIND=real_jlslsm), POINTER :: river_depth(:)
  REAL(KIND=real_jlslsm), POINTER :: minor_res_capacity(:)
  REAL(KIND=real_jlslsm), POINTER :: minor_res_frac(:)
  REAL(KIND=real_jlslsm), POINTER :: minor_res_storage(:)
  REAL(KIND=real_jlslsm), POINTER :: tot_abstracted_minor_res_global(:)
  REAL(KIND=real_jlslsm), POINTER :: tot_net_abstracted_river_global(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_flowobs1_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_surfstore_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_substore_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_flowin_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_bflowin_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_rivflow_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rfm_baseflow_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_boxareas_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: rivers_outflow_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: inland_outflow_rp(:)
  REAL(KIND=real_jlslsm), POINTER :: res_capacity(:)
  REAL(KIND=real_jlslsm), POINTER :: res_catch(:)
  REAL(KIND=real_jlslsm), POINTER :: res_storage(:)
  REAL(KIND=real_jlslsm), POINTER :: res_cap_current(:)
  REAL(KIND=real_jlslsm), POINTER :: res_year(:)
  REAL(KIND=real_jlslsm), POINTER :: res_critical(:)
  REAL(KIND=real_jlslsm), POINTER :: res_flood(:)
  REAL(KIND=real_jlslsm), POINTER :: res_emergency(:)
  REAL(KIND=real_jlslsm), POINTER :: res_normal_release(:)
  REAL(KIND=real_jlslsm), POINTER :: res_flood_release(:)
  REAL(KIND=real_jlslsm), POINTER :: tot_abstracted_res_global(:)
END TYPE rivers_type

CONTAINS

!##############################################################################

SUBROUTINE jules_rivers_alloc(global_land_pts, land_pts, t_i_length,           &
                              t_j_length, rivers_data)

!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

IMPLICIT NONE

!Arguments
INTEGER, INTENT(IN) ::                                                         &
  global_land_pts
    ! Number of land points (total over all tasks).
INTEGER, INTENT(IN) :: land_pts, t_i_length, t_j_length
TYPE(rivers_data_type), INTENT(IN OUT) :: rivers_data

!------------------------------------------------------------------------------
! Local scalar variables.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
  ERROR, error_sum, errcode,                                                   &
    ! Error flags.
  np_global_land_tmp,                                                          &
    ! Number of global land points (across all tasks) to allocate for.
  np_land_tmp,                                                                 &
    ! Number of land points to allocate for.
  t_i_length_tmp, t_j_length_tmp
    ! Length of theta field to allocate for.

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='JULES_RIVERS_ALLOC'

!end of header
!------------------------------------------------------------------------------

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

error_sum = 0
! LFRIC always has l_rivers = FALSE as Rivers is coupled standalone via OASIS
IF ( l_rivers ) THEN
  np_land_tmp         = land_pts
  t_i_length_tmp      = t_i_length
  t_j_length_tmp      = t_j_length
  np_global_land_tmp  = global_land_pts
ELSE
  np_land_tmp         = 1
  t_i_length_tmp      = 1
  t_j_length_tmp      = 1
  np_global_land_tmp  = 1
END IF

ALLOCATE(rivers_data%tot_surf_runoff_gb(np_land_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%tot_sub_runoff_gb(np_land_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_sto_per_m2_on_landpts(np_land_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_adj_on_landpts(np_land_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%acc_lake_evap_gb(t_i_length_tmp,t_j_length_tmp),          &
   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%global_land_index(np_global_land_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR

IF ( error_sum /= 0 ) THEN
  errcode = 101
  CALL ereport( RoutineName, errcode,                                          &
     "Error allocating river routing arrays - non river point")
END IF

rivers_data%tot_surf_runoff_gb(:)           = 0.0
rivers_data%tot_sub_runoff_gb(:)            = 0.0
rivers_data%acc_lake_evap_gb(:,:)           = 0.0
rivers_data%rivers_sto_per_m2_on_landpts(:) = 0.0
rivers_data%rivers_adj_on_landpts(:)        = 0.0
rivers_data%global_land_index(:)            = imdi

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)
RETURN
END SUBROUTINE jules_rivers_alloc

!##############################################################################

#if !defined(LFRIC)
SUBROUTINE check_jules_rivers()

USE ereport_mod, ONLY: ereport

USE jules_irrig_mod, ONLY: l_irrig_limit

USE timestep_mod, ONLY: timestep

USE jules_print_mgr, ONLY: jules_message, newline

!------------------------------------------------------------------------------
! Description:
!   Checks JULES_RIVERS namelist for consistency
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!------------------------------------------------------------------------------

IMPLICIT NONE

CHARACTER(LEN=*), PARAMETER :: RoutineName = 'CHECK_JULES_RIVERS'

INTEGER :: errcode

!end of header
!------------------------------------------------------------------------------

IF ( .NOT. l_rivers ) THEN

  IF (l_irrig_limit) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 'l_irrig_limit=T requires l_rivers=T ')
  END IF

  ! If rivers are not enabled, there is nothing further to check
  RETURN
END IF

!------------------------------------------------------------------------------
! Check that a valid river version is specified.
!------------------------------------------------------------------------------
IF ( i_river_vn == imdi ) THEN
  errcode = 101
  CALL ereport(RoutineName, errcode, 'No value found for i_river_vn.')
END IF

SELECT CASE ( i_river_vn )
CASE ( rivers_rfm, rivers_trip, rivers_um_trip )
  ! Valid options. Nothing to do.
  ! Note that although rivers_camaflood exists in the code, it is not yet
  ! allowed.
CASE DEFAULT
  errcode = 101
  CALL ereport(RoutineName, errcode,                                           &
               'Unrecognised river routing algorithm (i_river_vn)')
END SELECT

!------------------------------------------------------------------------------
! Check values that are used by all routing models.
!------------------------------------------------------------------------------
IF ( nstep_rivers == imdi ) THEN
  errcode = 101
  CALL ereport(RoutineName, errcode, 'No value found for nstep_rivers.')
ELSE IF ( nstep_rivers <= 0 ) THEN
  errcode = 101
  CALL ereport(RoutineName, errcode, 'nstep_rivers must be > 0')
END IF

!------------------------------------------------------------------------------
! Check that the required parameter values have been provided and are
! appropriate for the selected algorithm.
!------------------------------------------------------------------------------
SELECT CASE ( i_river_vn )

CASE ( rivers_camaflood )

  !----------------------------------------------------------------------------
  ! CaMa-Flood parameters.
  !----------------------------------------------------------------------------
  ! Check a value was provided for dt_rivers_len.
  IF ( dt_rivers_len == imdi ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "No value found for dt_rivers_len.")
  END IF

  ! Check that the timestep is acceptable - the interval between calls to river
  ! routing must be a complete number of river timesteps. If an adaptive
  ! timestep scheme is used this will also respect this condition.
  IF ( MOD( nstep_rivers*NINT(timestep), dt_rivers_len ) /= 0 ) THEN
    errcode = 101
    WRITE(jules_message,'(A,47x,A,2(2x,I0),2x,f7.2)')                          &
       "The river timestep length (dt_rivers_len) must be a factor "  //       &
       "of the river routing period (nstep_rivers*timestep)." // newline //"", &
       "These are respectively:", dt_rivers_len, nstep_rivers, timestep
    CALL ereport(RoutineName, errcode, jules_message)
  ELSE
    dt_rivers = REAL(dt_rivers_len)
  END IF

  ! alpha_stability
  IF ( l_adapt_timestep ) THEN
    IF ( ABS( alpha_stability - rmdi ) < EPSILON(1.0) ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                   "No value found for alpha_stability.")
    END IF
    ! Check value is reasonable.
    IF ( alpha_stability <= 0.0 .OR. alpha_stability > 1.0 ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                 "alpha_stability is outside the acceptable range.")
    END IF
  END IF

  ! length_mouth
  IF ( ABS( length_mouth - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "No value found for length_mouth.")
  END IF
  ! Check that distance is not very small (it appears in denominators).
  IF ( length_mouth < EPSILON(1.0) ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "length_mouth is too small (or negative).")
  END IF

  ! manning flood
  IF ( ABS( manning_flood - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "No value found for manning_flood.")
  END IF
  ! Check that value is >0.
  IF ( manning_flood <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "manning_flood must be > 0.")
  END IF

CASE ( rivers_rfm )
  !---------------------------------------------------------------------------
  ! RFM parameters.
  !---------------------------------------------------------------------------

  IF ( a_thresh == imdi ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for a_thresh")
  END IF

  IF ( ABS( cbland - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for cbland")
  ELSE IF ( cbland <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Sub surface land wave speed must be > 0")
  END IF

  IF ( ABS( cbriver - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for cbriver")
  ELSE IF ( cbriver <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Sub surface river wave speed must be > 0")
  END IF

  IF ( ABS( cland - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for cland")
  ELSE IF ( cland <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Surface wave land speed must be > 0")
  END IF

  IF ( ABS( criver - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for criver")
  ELSE IF ( criver <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Surface wave river speed must be > 0")
  END IF

  IF ( ABS( retl - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for retl")
  ELSE IF ( retl < -1.0 .OR. retl > 1.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "retl must be in the range -1 to 1")
  END IF

  IF ( ABS( retr - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for retr")
  ELSE IF ( retr < -1.0 .OR. retr > 1.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "retr must be in the range -1 to 1")
  END IF

  IF ( ABS( runoff_factor - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for runoff_factor")
  ELSE IF ( runoff_factor <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Runoff factor must be > 0")
  END IF

CASE ( rivers_trip, rivers_um_trip )
  !---------------------------------------------------------------------------
  ! TRIP and UM TRIP parameters.
  !---------------------------------------------------------------------------

  IF ( ABS( rivers_meander - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for rivers_meander")
  ELSE IF ( rivers_meander <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "Meander ratio must be > 0")
  END IF

  IF ( ABS( rivers_speed - rmdi ) < EPSILON(1.0) ) THEN
    errcode = 101  !  a hard error
    CALL ereport(RoutineName, errcode,                                         &
                 "No value for rivers_speed")
  ELSE IF ( rivers_speed <= 0.0 ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 "River speed must be > 0")
  END IF

  !----------------------------------------------------------------------------
  ! Deal with differences between versions of TRIP.
  !----------------------------------------------------------------------------
  SELECT CASE ( i_river_vn )

  CASE ( rivers_um_trip )
    !--------------------------------------------------------------------------
    ! UM TRIP only parameters.
    !--------------------------------------------------------------------------
    IF ( lake_water_conserve_method < 1 .OR.                                   &
         lake_water_conserve_method > 2 ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                   "lake_water_conserve_method must be 1 or 2")
    END IF

    IF ( trip_globe_shape < 1 .OR.                                             &
         trip_globe_shape > 2 ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                   "trip_globe_shape must be 1 or 2")
    END IF

  CASE ( rivers_trip )
    !---------------------------------------------------------------------------
    ! Standalone TRIP only parameters.
    !---------------------------------------------------------------------------
    IF ( lake_water_conserve_method /= imdi ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                   "lake_water_conserve_method is not used in standalone")
    END IF

    IF ( trip_globe_shape /= imdi ) THEN
      errcode = 101
      CALL ereport(RoutineName, errcode,                                       &
                   "trip_globe_shape is not used in standalone")
    END IF
  END SELECT  !  TRIP options

END SELECT

!------------------------------------------------------------------------------
! Check that options that are specific to CaMa-Flood are not used with other
! models. Note that in general this kind of testing for things that should not
! be provided is not comprehensive - we just target a few key variables.
!------------------------------------------------------------------------------
IF ( i_river_vn /= rivers_camaflood) THEN

  ! These models define the river timestep length using nstep_rivers and
  ! dt_rivers should not be provided.
  IF ( dt_rivers_len /= imdi ) THEN
    errcode = 101
    CALL ereport("check_jules_rivers", errcode,                                &
                 "dt_rivers_len should not be provided.")
  END IF

  IF ( l_adapt_timestep ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 'l_adapt_timestep=T requires i_river_vn=4 (rivers_camaflood)')
  END IF

  IF ( l_sea_level ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 'l_sea_level=T requires i_river_vn=4 (rivers_camaflood)')
  END IF

  IF ( l_vary_sea_level ) THEN
    errcode = 101
    CALL ereport(RoutineName, errcode,                                         &
                 'l_vary_sea_level=T requires i_river_vn=4 (rivers_camaflood)')
  END IF

END IF  !  i_river_vn

IF ( l_irrig_limit .AND. ( i_river_vn /= rivers_trip ) ) THEN
  errcode = 101
  CALL ereport(RoutineName, errcode,                                           &
               'l_irrig_limit=T requires i_river_vn=3')
END IF

END SUBROUTINE check_jules_rivers
#endif

!##############################################################################

SUBROUTINE print_nlist_jules_rivers()

USE jules_print_mgr, ONLY: jules_print

IMPLICIT NONE
CHARACTER(LEN=50000) :: lineBuffer

CHARACTER(LEN=*), PARAMETER :: RoutineName='PRINT_NLIST_JULES_RIVERS'

CALL jules_print('jules_rivers_inputs_mod',                                    &
   'Contents of namelist jules_rivers')

WRITE(lineBuffer,*)' l_rivers = ',l_rivers
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,*)' l_reservoirs = ',l_reservoirs
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,*)' l_minor_reservoirs = ',l_minor_reservoirs
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,*)' l_riv_overbank = ',l_riv_overbank
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,*)' i_river_vn = ',i_river_vn
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,*)' nstep_rivers = ',nstep_rivers
CALL jules_print('jules_rivers',lineBuffer)
WRITE(lineBuffer,'(A,I0)') ' lake_water_conserve_method = ',                   &
                           lake_water_conserve_method
CALL jules_print(ModuleName,lineBuffer)

SELECT CASE ( i_river_vn )

CASE ( rivers_trip, rivers_um_trip )
  WRITE(lineBuffer,*)' trip_globe_shape = ',trip_globe_shape
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' rivers_speed = ',rivers_speed
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' rivers_meander = ',rivers_meander
  CALL jules_print('jules_rivers',lineBuffer)

CASE ( rivers_rfm )
  WRITE(lineBuffer,*)' cland = ',cland
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' criver = ',criver
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' cbland = ',cbland
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' cbriver = ',cbriver
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' retl = ',retl
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' retr = ',retr
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' a_thresh = ',a_thresh
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' runoff_factor = ',runoff_factor
  CALL jules_print('jules_rivers',lineBuffer)

CASE ( rivers_camaflood )
  WRITE(lineBuffer,*)' l_sea_level = ',l_sea_level
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' l_vary_sea_level = ',l_vary_sea_level
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' alpha_stability=',alpha_stability
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' dt_rivers_len=',dt_rivers_len
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' length_mouth"=',length_mouth
  CALL jules_print('jules_rivers',lineBuffer)
  WRITE(lineBuffer,*)' manning_flood=',manning_flood
  CALL jules_print('jules_rivers',lineBuffer)

END SELECT

CALL jules_print('jules_rivers_mod',                                           &
   '- - - - - - end of namelist - - - - - -')

END SUBROUTINE print_nlist_jules_rivers

!##############################################################################

#if !defined(UM_JULES) && !defined(LFRIC)
SUBROUTINE read_nml_jules_rivers(nml_dir)

USE io_constants, ONLY: namelist_unit

USE string_utils_mod, ONLY: to_string

USE logging_mod, ONLY: log_info, log_fatal

IMPLICIT NONE

! Arguments
CHARACTER(LEN=*), INTENT(IN) :: nml_dir  ! The directory containing the
                                         ! namelists
! Work variables
INTEGER :: ERROR  ! Error indicator

CHARACTER(LEN=*), PARAMETER :: RoutineName='READ_NML_JULES_RIVERS'

!-----------------------------------------------------------------------------
! Read river routing namelist
!----------------------------------------------------------------------------
CALL log_info(RoutineName, "Reading JULES_RIVERS namelist...")

! Open the river routing parameters namelist file
OPEN(namelist_unit, FILE=(TRIM(nml_dir) // '/' // 'jules_rivers.nml'),         &
               STATUS='old', POSITION='rewind', ACTION='read', IOSTAT = ERROR)
IF ( ERROR /= 0 ) THEN
  CALL log_fatal(RoutineName,                                                  &
                 "Error opening namelist file jules_rivers.nml " //            &
                 "(IOSTAT=" // TRIM(to_string(ERROR)) // ")")
END IF

READ(namelist_unit, NML = jules_rivers, IOSTAT = ERROR)
IF ( ERROR /= 0 ) THEN
  CALL log_fatal(RoutineName,                                                  &
                 "Error reading namelist JULES_RIVERS " //                     &
                 "(IOSTAT=" // TRIM(to_string(ERROR)) // ")")
END IF

CLOSE(namelist_unit, IOSTAT = ERROR)
IF ( ERROR /= 0 ) THEN
  CALL log_fatal(RoutineName,                                                  &
                 "Error closing namelist file jules_rivers.nml " //            &
                 "(IOSTAT=" // TRIM(to_string(ERROR)) // ")")
END IF

END SUBROUTINE read_nml_jules_rivers
#endif

!##############################################################################

#if defined(UM_JULES) && !defined(LFRIC)
SUBROUTINE read_nml_jules_rivers(unit_in)

USE setup_namelist,   ONLY: setup_nml_type
USE check_iostat_mod, ONLY: check_iostat
USE UM_parcore,       ONLY: mype
USE parkind1,         ONLY: jprb, jpim
USE yomhook,          ONLY: lhook, dr_hook
USE errormessagelength_mod, ONLY: errormessagelength

IMPLICIT NONE

INTEGER,INTENT(IN) :: unit_in
INTEGER :: my_comm
INTEGER :: mpl_nml_type
INTEGER :: ErrorStatus
INTEGER :: icode
CHARACTER(LEN=errormessagelength) :: iomessage
REAL(KIND=jprb) :: zhook_handle
INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1

CHARACTER(LEN=*), PARAMETER :: RoutineName='READ_NML_JULES_RIVERS'

! set number of each type of variable in my_namelist type
INTEGER, PARAMETER :: no_of_types = 3
INTEGER, PARAMETER :: n_int = 5
INTEGER, PARAMETER :: n_real = 12
INTEGER, PARAMETER :: n_log = 7

TYPE :: my_namelist
  SEQUENCE
  INTEGER :: a_thresh
  INTEGER :: i_river_vn
  INTEGER :: lake_water_conserve_method
  INTEGER :: nstep_rivers
  INTEGER :: trip_globe_shape
  REAL(KIND=real_jlslsm) :: alpha_stability
  REAL(KIND=real_jlslsm) :: cbland
  REAL(KIND=real_jlslsm) :: cbriver
  REAL(KIND=real_jlslsm) :: cland
  REAL(KIND=real_jlslsm) :: criver
  REAL(KIND=real_jlslsm) :: length_mouth
  REAL(KIND=real_jlslsm) :: manning_flood
  REAL(KIND=real_jlslsm) :: retl
  REAL(KIND=real_jlslsm) :: retr
  REAL(KIND=real_jlslsm) :: rivers_meander
  REAL(KIND=real_jlslsm) :: rivers_speed
  REAL(KIND=real_jlslsm) :: runoff_factor
  LOGICAL :: l_adapt_timestep
  LOGICAL :: l_reservoirs
  LOGICAL :: l_minor_reservoirs
  LOGICAL :: l_riv_overbank
  LOGICAL :: l_rivers
  LOGICAL :: l_sea_level
  LOGICAL :: l_vary_sea_level
END TYPE my_namelist

TYPE (my_namelist) :: my_nml

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

CALL gc_get_communicator(my_comm, icode)

CALL setup_nml_type(no_of_types, mpl_nml_type, n_int_in = n_int,               &
                    n_real_in = n_real, n_log_in = n_log)

IF (mype == 0) THEN
  READ(UNIT = unit_in, NML = jules_rivers, IOSTAT = ErrorStatus,               &
                                           IOMSG = iomessage)
  CALL check_iostat(errorstatus, "namelist JULES_RIVERS", iomessage)

  my_nml % a_thresh = a_thresh
  my_nml % i_river_vn = i_river_vn
  my_nml % lake_water_conserve_method = lake_water_conserve_method
  my_nml % nstep_rivers = nstep_rivers
  my_nml % trip_globe_shape = trip_globe_shape
  my_nml % alpha_stability = alpha_stability
  my_nml % cbland = cbland
  my_nml % cbriver = cbriver
  my_nml % cland = cland
  my_nml % criver = criver
  my_nml % length_mouth = length_mouth
  my_nml % manning_flood = manning_flood
  my_nml % retl = retl
  my_nml % retr = retr
  my_nml % rivers_meander = rivers_meander
  my_nml % rivers_speed = rivers_speed
  my_nml % runoff_factor = runoff_factor
  my_nml % l_adapt_timestep = l_adapt_timestep
  my_nml % l_reservoirs = l_reservoirs
  my_nml % l_minor_reservoirs = l_minor_reservoirs
  my_nml % l_riv_overbank = l_riv_overbank
  my_nml % l_rivers = l_rivers
  my_nml % l_sea_level = l_sea_level
  my_nml % l_vary_sea_level = l_vary_sea_level
END IF

CALL mpl_bcast(my_nml,1,mpl_nml_type,0,my_comm,icode)

IF (mype /= 0) THEN
  a_thresh = my_nml % a_thresh
  i_river_vn = my_nml % i_river_vn
  lake_water_conserve_method = my_nml % lake_water_conserve_method
  nstep_rivers = my_nml % nstep_rivers
  trip_globe_shape = my_nml % trip_globe_shape
  alpha_stability = my_nml % alpha_stability
  cbland = my_nml % cbland
  cbriver = my_nml % cbriver
  cland = my_nml % cland
  criver = my_nml % criver
  length_mouth = my_nml % length_mouth
  manning_flood = my_nml % manning_flood
  retl = my_nml % retl
  retr = my_nml % retr
  rivers_meander = my_nml % rivers_meander
  rivers_speed = my_nml % rivers_speed
  runoff_factor = my_nml % runoff_factor
  l_adapt_timestep = my_nml % l_adapt_timestep
  l_reservoirs  = my_nml % l_reservoirs
  l_minor_reservoirs  = my_nml % l_minor_reservoirs
  l_riv_overbank = my_nml % l_riv_overbank
  l_rivers = my_nml % l_rivers
  l_sea_level = my_nml % l_sea_level
  l_vary_sea_level = my_nml % l_vary_sea_level
END IF

CALL mpl_type_free(mpl_nml_type,icode)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)

END SUBROUTINE read_nml_jules_rivers
#endif

!##############################################################################

SUBROUTINE rivers_dealloc(rivers_data)


!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

IMPLICIT NONE

!Arguments
TYPE(rivers_data_type), INTENT(IN OUT) :: rivers_data

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='RIVERS_DEALLOC'

!End of header

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

DEALLOCATE(rivers_data%tot_surf_runoff_gb)
DEALLOCATE(rivers_data%tot_sub_runoff_gb)
DEALLOCATE(rivers_data%acc_lake_evap_gb)
DEALLOCATE(rivers_data%rivers_sto_per_m2_on_landpts)
DEALLOCATE(rivers_data%rivers_adj_on_landpts)
DEALLOCATE(rivers_data%map_river_to_land_points)
DEALLOCATE(rivers_data%global_land_index)
DEALLOCATE(rivers_data%rfm_iarea_rp)
DEALLOCATE(rivers_data%rfm_land_rp)
DEALLOCATE(rivers_data%rivers_index_rp)
DEALLOCATE(rivers_data%rivers_next_rp)
DEALLOCATE(rivers_data%rivers_seq_rp)
DEALLOCATE(rivers_data%rivers_outflow_number_rp)
DEALLOCATE(rivers_data%land_fraction_rp)
DEALLOCATE(rivers_data%rivers_sto_rp)
DEALLOCATE(rivers_data%rivers_lat_rp)
DEALLOCATE(rivers_data%rivers_lon_rp)
DEALLOCATE(rivers_data%rivers_ilat_rp)
DEALLOCATE(rivers_data%rivers_ilon_rp)
DEALLOCATE(rivers_data%rivers_x_coord_rp)
DEALLOCATE(rivers_data%rivers_y_coord_rp)
DEALLOCATE(rivers_data%rflow_rp)
DEALLOCATE(rivers_data%rrun_rp)
DEALLOCATE(rivers_data%rrun_surf_rp)
DEALLOCATE(rivers_data%rrun_sub_surf_rp)
DEALLOCATE(rivers_data%sub_surf_roff_rp)
DEALLOCATE(rivers_data%surf_roff_rp)
DEALLOCATE(rivers_data%sea_level_lp)
DEALLOCATE(rivers_data%channel_depth)
DEALLOCATE(rivers_data%channel_width)
DEALLOCATE(rivers_data%mean_sea_level)
DEALLOCATE(rivers_data%river_distance)
DEALLOCATE(rivers_data%river_elevation)
DEALLOCATE(rivers_data%river_length)
DEALLOCATE(rivers_data%river_manning)
DEALLOCATE(rivers_data%sea_level)
DEALLOCATE(rivers_data%flood_flow)
DEALLOCATE(rivers_data%flood_flow_prev)
DEALLOCATE(rivers_data%flood_storage)
DEALLOCATE(rivers_data%flood_storage_prev)
DEALLOCATE(rivers_data%river_depth_prev)
DEALLOCATE(rivers_data%river_channel_flow)
DEALLOCATE(rivers_data%river_channel_storage)
DEALLOCATE(rivers_data%river_flow_prev)
DEALLOCATE(rivers_data%river_depth)
DEALLOCATE(rivers_data%minor_res_capacity)
DEALLOCATE(rivers_data%minor_res_frac)
DEALLOCATE(rivers_data%minor_res_storage)
DEALLOCATE(rivers_data%tot_abstracted_minor_res_global)
DEALLOCATE(rivers_data%tot_net_abstracted_river_global)
DEALLOCATE(rivers_data%rfm_flowobs1_rp)
DEALLOCATE(rivers_data%rfm_surfstore_rp)
DEALLOCATE(rivers_data%rfm_substore_rp)
DEALLOCATE(rivers_data%rfm_flowin_rp)
DEALLOCATE(rivers_data%rfm_bflowin_rp)
DEALLOCATE(rivers_data%rfm_rivflow_rp)
DEALLOCATE(rivers_data%rfm_baseflow_rp)
DEALLOCATE(rivers_data%rivers_boxareas_rp)
DEALLOCATE(rivers_data%rivers_outflow_rp)
DEALLOCATE(rivers_data%inland_outflow_rp)
DEALLOCATE(rivers_data%res_capacity)
DEALLOCATE(rivers_data%res_catch)
DEALLOCATE(rivers_data%res_storage)
DEALLOCATE(rivers_data%res_cap_current)
DEALLOCATE(rivers_data%res_year)
DEALLOCATE(rivers_data%res_critical)
DEALLOCATE(rivers_data%res_flood)
DEALLOCATE(rivers_data%res_emergency)
DEALLOCATE(rivers_data%res_normal_release)
DEALLOCATE(rivers_data%res_flood_release)
DEALLOCATE(rivers_data%tot_abstracted_res_global)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)
RETURN
END SUBROUTINE rivers_dealloc

!##############################################################################

SUBROUTINE rivers_assoc(rivers, rivers_data)


!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

IMPLICIT NONE

!Arguments
TYPE(rivers_type), INTENT(IN OUT) :: rivers
TYPE(rivers_data_type), INTENT(IN OUT), TARGET :: rivers_data

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='RIVERS_ASSOC'

!End of header

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

CALL rivers_nullify(rivers)

rivers%tot_surf_runoff_gb => rivers_data%tot_surf_runoff_gb
rivers%tot_sub_runoff_gb => rivers_data%tot_sub_runoff_gb
rivers%acc_lake_evap_gb => rivers_data%acc_lake_evap_gb
rivers%rivers_sto_per_m2_on_landpts => rivers_data%rivers_sto_per_m2_on_landpts
rivers%rivers_adj_on_landpts => rivers_data%rivers_adj_on_landpts
rivers%global_land_index => rivers_data%global_land_index

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)
RETURN
END SUBROUTINE rivers_assoc

!##############################################################################

SUBROUTINE rivers_nullify(rivers)


!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

IMPLICIT NONE

!Arguments
TYPE(rivers_type), INTENT(IN OUT) :: rivers

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='RIVERS_NULLIFY'

!End of header

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

NULLIFY(rivers%tot_surf_runoff_gb)
NULLIFY(rivers%tot_sub_runoff_gb)
NULLIFY(rivers%acc_lake_evap_gb)
NULLIFY(rivers%rivers_sto_per_m2_on_landpts)
NULLIFY(rivers%rivers_adj_on_landpts)
NULLIFY(rivers%map_river_to_land_points)
NULLIFY(rivers%global_land_index)
NULLIFY(rivers%rfm_iarea_rp)
NULLIFY(rivers%rfm_land_rp)
NULLIFY(rivers%rivers_index_rp)
NULLIFY(rivers%rivers_next_rp)
NULLIFY(rivers%rivers_seq_rp)
NULLIFY(rivers%rivers_outflow_number_rp)
NULLIFY(rivers%land_fraction_rp)
NULLIFY(rivers%rivers_sto_rp)
NULLIFY(rivers%rivers_lat_rp)
NULLIFY(rivers%rivers_lon_rp)
NULLIFY(rivers%rivers_ilat_rp)
NULLIFY(rivers%rivers_ilon_rp)
NULLIFY(rivers%rivers_x_coord_rp)
NULLIFY(rivers%rivers_y_coord_rp)
NULLIFY(rivers%rflow_rp)
NULLIFY(rivers%rrun_rp)
NULLIFY(rivers%rrun_surf_rp)
NULLIFY(rivers%rrun_sub_surf_rp)
NULLIFY(rivers%sub_surf_roff_rp)
NULLIFY(rivers%surf_roff_rp)
NULLIFY(rivers%sea_level_lp)
NULLIFY(rivers%channel_depth)
NULLIFY(rivers%channel_width)
NULLIFY(rivers%mean_sea_level)
NULLIFY(rivers%river_distance)
NULLIFY(rivers%river_elevation)
NULLIFY(rivers%river_length)
NULLIFY(rivers%river_manning)
NULLIFY(rivers%sea_level)
NULLIFY(rivers%flood_flow)
NULLIFY(rivers%flood_flow_prev)
NULLIFY(rivers%flood_storage)
NULLIFY(rivers%flood_storage_prev)
NULLIFY(rivers%river_depth_prev)
NULLIFY(rivers%river_channel_flow)
NULLIFY(rivers%river_channel_storage)
NULLIFY(rivers%river_flow_prev)
NULLIFY(rivers%river_depth)
NULLIFY(rivers%minor_res_capacity)
NULLIFY(rivers%minor_res_frac)
NULLIFY(rivers%minor_res_storage)
NULLIFY(rivers%tot_abstracted_minor_res_global)
NULLIFY(rivers%tot_net_abstracted_river_global)
NULLIFY(rivers%rfm_flowobs1_rp)
NULLIFY(rivers%rfm_surfstore_rp)
NULLIFY(rivers%rfm_substore_rp)
NULLIFY(rivers%rfm_flowin_rp)
NULLIFY(rivers%rfm_bflowin_rp)
NULLIFY(rivers%rfm_rivflow_rp)
NULLIFY(rivers%rfm_baseflow_rp)
NULLIFY(rivers%rivers_boxareas_rp)
NULLIFY(rivers%rivers_outflow_rp)
NULLIFY(rivers%inland_outflow_rp)
NULLIFY(rivers%res_capacity)
NULLIFY(rivers%res_catch)
NULLIFY(rivers%res_storage)
NULLIFY(rivers%res_cap_current)
NULLIFY(rivers%res_year)
NULLIFY(rivers%res_critical)
NULLIFY(rivers%res_flood)
NULLIFY(rivers%res_emergency)
NULLIFY(rivers%res_normal_release)
NULLIFY(rivers%res_flood_release)
NULLIFY(rivers%tot_abstracted_res_global)

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_out,zhook_handle)
RETURN
END SUBROUTINE rivers_nullify

!##############################################################################

SUBROUTINE jules_rivers_alloc_rp( global_land_pts, np_rivers,                  &
                                  l_is_master_task, rivers_data )

!------------------------------------------------------------------------------
! Description:
!   Allocate river point variables, initialise, and associate pointers.
!   Also allocates related variables on land points.
!------------------------------------------------------------------------------

!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

USE ancil_info, ONLY: land_pts

!*** These may need to be passed in through argument list
USE jules_model_environment_mod, ONLY: l_oasis_rivers

USE jules_water_resources_mod, ONLY: l_water_resources

USE coastal, ONLY: l_use_land_fraction
!*** These may need to be passed in through argument list

IMPLICIT NONE

!------------------------------------------------------------------------------
! Scalar arguments with INTENT(IN)
!------------------------------------------------------------------------------
INTEGER, INTENT(IN) ::                                                         &
  global_land_pts
    ! Number of land points (total over all tasks).
INTEGER, INTENT(IN) ::                                                         &
  np_rivers
    ! Number of river points.

LOGICAL, INTENT(IN) ::                                                         &
  l_is_master_task
    ! Flag indicating if this call is from the master task.

!------------------------------------------------------------------------------
! Arguments with INTENT(IN OUT)
!------------------------------------------------------------------------------
TYPE(rivers_data_type), INTENT(IN OUT), TARGET :: rivers_data

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName = 'JULES_RIVERS_ALLOC_RP'

!------------------------------------------------------------------------------
! Local scalar variables.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
  ERROR, error_sum, errcode,                                                   &
    ! Error flags.
  np_global_land_tmp,                                                          &
    ! Number of global land points (across all tasks) to allocate for.
  np_land_tmp,                                                                 &
    ! Number of land points to allocate for.
  np_rivers_tmp
    ! Number of river points to allocate for.

!end of header
!------------------------------------------------------------------------------

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

!------------------------------------------------------------------------------
! As river routing is performed on the master task, we only allocate arrays at
! full size on that task, and only if the run configuration requires it.
!------------------------------------------------------------------------------
error_sum = 0
!------------------------------------------------------------------------------
! Allocate variables that are required by all configurations.
!------------------------------------------------------------------------------
IF ( l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! Ancillaries and related fields.
ALLOCATE(rivers_data%rivers_boxareas_rp(np_rivers_tmp),  STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_index_rp(np_rivers_tmp),     STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_lat_rp(np_rivers_tmp),       STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_lon_rp(np_rivers_tmp),       STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_next_rp(np_rivers_tmp),      STAT = ERROR)
error_sum = error_sum + ERROR
!*** These may not need to be in the rivers TYPE, only used in standalone IO
!*** i.e. not by UM; deal with later.
ALLOCATE(rivers_data%rivers_x_coord_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_y_coord_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
!!!***
!!! This isn't required by UM at full size, but is used in science routine.
!!! Required by l_inland_outflow, but this isn't set by standalone until later.
ALLOCATE(rivers_data%land_fraction_rp(np_rivers_tmp),    STAT = ERROR)
error_sum = error_sum + ERROR

! Fluxes.
ALLOCATE(rivers_data%rflow_rp(np_rivers_tmp),            STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_outflow_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%inland_outflow_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rrun_rp(np_rivers_tmp),             STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rrun_sub_surf_rp(np_rivers_tmp),    STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rrun_surf_rp(np_rivers_tmp),        STAT = ERROR)
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate variable specific to remapping.
!------------------------------------------------------------------------------
ALLOCATE(rivers_data%map_river_to_land_points(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate CaMa-Flood variables
!------------------------------------------------------------------------------
IF ( i_river_vn == rivers_camaflood .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! CaMa-Flood ancillaries.
ALLOCATE( rivers_data%channel_depth(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%channel_width(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_distance(np_rivers_tmp),  STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_elevation(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_length(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_manning(np_rivers_tmp),   STAT = ERROR )

! CaMa-Flood ancillaries that depend on another switch.
! Mean sea level.
IF ( i_river_vn == rivers_camaflood .AND. l_sea_level                          &
     .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF
ALLOCATE( rivers_data%mean_sea_level(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR

! Sea level.
IF ( i_river_vn == rivers_camaflood .AND. l_vary_sea_level                     &
     .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF
ALLOCATE( rivers_data%sea_level(np_rivers_tmp),  STAT = ERROR )
error_sum = error_sum + ERROR

! Sea level defined on land points.
! l_vary_sea_level=T requires a land point field on every task.
IF ( i_river_vn == rivers_camaflood .AND. l_vary_sea_level ) THEN
  ! Full size.
  np_land_tmp   = land_pts
ELSE
  ! Minimum size.
  np_land_tmp   = 1
END IF
ALLOCATE( rivers_data%sea_level_lp(np_land_tmp), STAT = ERROR )
error_sum = error_sum + ERROR

! CaMa-Flood prognostic variables.
IF ( i_river_vn == rivers_camaflood .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

ALLOCATE( rivers_data%flood_flow(np_rivers_tmp),            STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%flood_flow_prev(np_rivers_tmp),       STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%flood_storage(np_rivers_tmp),         STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%flood_storage_prev(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_channel_flow(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_channel_storage(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_depth_prev(np_rivers_tmp),      STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%river_flow_prev(np_rivers_tmp),       STAT = ERROR )
error_sum = error_sum + ERROR

! CaMa-Flood diagnostic variables.
ALLOCATE( rivers_data%river_depth(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate RFM variables
!------------------------------------------------------------------------------
IF ( i_river_vn == rivers_rfm .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! RFM ancillaries and related fields.
! Note: rfm_flowobs1_rp is not used by standalone JULES
ALLOCATE(rivers_data%rfm_flowobs1_rp(np_rivers_tmp),  STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_iarea_rp(np_rivers_tmp),     STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_land_rp(np_rivers_tmp),      STAT = ERROR )
error_sum = error_sum + ERROR
! RFM fluxes and stores.
ALLOCATE(rivers_data%rfm_baseflow_rp(np_rivers_tmp),  STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_bflowin_rp(np_rivers_tmp),   STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_flowin_rp(np_rivers_tmp),    STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_rivflow_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_substore_rp(np_rivers_tmp),  STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rfm_surfstore_rp(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate TRIP variables
!------------------------------------------------------------------------------
IF ( i_river_vn == rivers_trip .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! TRIP ancillaries and related fields.
ALLOCATE(rivers_data%rivers_seq_rp(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR
! TRIP stores.
ALLOCATE(rivers_data%rivers_sto_rp(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate River coupling variables.
!------------------------------------------------------------------------------
IF ( l_oasis_rivers .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF
ALLOCATE(rivers_data%sub_surf_roff_rp(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%surf_roff_rp(np_rivers_tmp),     STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_ilat_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_ilon_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR

IF ( l_outflow_per_river .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF
ALLOCATE(rivers_data%rivers_outflow_number_rp(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate reservoir variables.
!------------------------------------------------------------------------------
IF ( l_reservoirs .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp      = np_rivers
  np_global_land_tmp = global_land_pts
ELSE
  ! Minimum size.
  np_rivers_tmp      = 1
  np_global_land_tmp = 1
END IF
! Reservoir ancillaries.
ALLOCATE( rivers_data%res_capacity(np_rivers_tmp),      STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_catch(np_rivers_tmp),         STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_year(np_rivers_tmp),          STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_critical(np_rivers_tmp),      STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_flood(np_rivers_tmp),         STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_emergency(np_rivers_tmp),     STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_normal_release(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_flood_release(np_rivers_tmp), STAT = ERROR )
error_sum = error_sum + ERROR
! Reservoir prognostics.
ALLOCATE( rivers_data%res_storage(np_rivers_tmp),       STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%res_cap_current(np_rivers_tmp),   STAT = ERROR )
error_sum = error_sum + ERROR
! Reservoir coupling to rivers.
ALLOCATE( rivers_data%tot_abstracted_res_global(np_global_land_tmp),           &
                                                              STAT = ERROR )
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate minor reservoir variables.
!------------------------------------------------------------------------------
IF ( l_minor_reservoirs .AND. l_is_master_task ) THEN
  ! Full size.
  np_rivers_tmp      = np_rivers
  np_global_land_tmp = global_land_pts
ELSE
  ! Minimum size.
  np_rivers_tmp      = 1
  np_global_land_tmp = 1
END IF

! Minor reservoir ancillaries.
ALLOCATE( rivers_data%minor_res_capacity(np_rivers_tmp),      STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%minor_res_frac(np_rivers_tmp),          STAT = ERROR )
error_sum = error_sum + ERROR
! Minor reservoir prognostics.
ALLOCATE( rivers_data%minor_res_storage(np_rivers_tmp),       STAT = ERROR )
error_sum = error_sum + ERROR
! Minor reservoir coupling to rivers.
ALLOCATE( rivers_data%tot_abstracted_minor_res_global(np_global_land_tmp),     &
                                                              STAT = ERROR )
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate further variables for coupling to water resources.
!------------------------------------------------------------------------------
IF ( l_water_resources .AND. l_is_master_task ) THEN
  ! Full size.
  np_global_land_tmp = global_land_pts
ELSE
  ! Minimum size.
  np_global_land_tmp = 1
END IF

! Coupling abstractions from rivers.
ALLOCATE( rivers_data%tot_net_abstracted_river_global(np_global_land_tmp),     &
                                                              STAT = ERROR )
error_sum = error_sum + ERROR

IF ( error_sum /= 0 ) THEN
  errcode = 101
  CALL ereport( RoutineName, errcode,                                          &
                "Error allocating river routing arrays - river point" )
END IF

!------------------------------------------------------------------------------
! Initialise array values to missing values, except fluxes can be zero to
! preserve existing results.
!------------------------------------------------------------------------------
! Ancillaries etc.
rivers_data%rivers_boxareas_rp(:) = rmdi
rivers_data%rivers_index_rp(:)    = imdi
rivers_data%rivers_lat_rp(:)      = rmdi
rivers_data%rivers_lon_rp(:)      = rmdi
rivers_data%rivers_next_rp(:)     = imdi
rivers_data%rivers_x_coord_rp(:)  = rmdi
rivers_data%rivers_y_coord_rp(:)  = rmdi
rivers_data%land_fraction_rp(:)   = 1.0
! Fluxes.
rivers_data%rflow_rp(:)          = 0.0
rivers_data%rivers_outflow_rp(:) = rmdi
rivers_data%rrun_rp(:)           = 0.0
rivers_data%rrun_sub_surf_rp(:)  = 0.0
rivers_data%rrun_surf_rp(:)      = 0.0
rivers_data%inland_outflow_rp(:) = rmdi

! Initialise regridding variable.
rivers_data%map_river_to_land_points(:) = imdi

! Initialise CaMa-Flood array values
! CaMa-Flood ancillary variables.
rivers_data%channel_depth(:)    = rmdi
rivers_data%channel_width(:)    = rmdi
rivers_data%river_distance(:)   = rmdi
rivers_data%river_elevation(:)  = rmdi
rivers_data%river_length(:)     = rmdi
rivers_data%river_manning(:)    = rmdi
rivers_data%mean_sea_level(:)   = rmdi
rivers_data%sea_level(:)        = rmdi
rivers_data%sea_level_lp(:)     = rmdi
! CaMa-Flood prognostic variables.
rivers_data%flood_flow(:)       = rmdi
rivers_data%flood_flow_prev(:)  = rmdi
rivers_data%flood_storage(:)    = rmdi
rivers_data%flood_storage_prev(:)    = rmdi
rivers_data%river_channel_flow(:)    = rmdi
rivers_data%river_channel_storage(:) = rmdi
rivers_data%river_depth_prev(:) = rmdi
rivers_data%river_flow_prev(:)  = rmdi
! CaMa-Flood diagnostic variables.
rivers_data%river_depth(:)      = rmdi

! Initialise RFM array values
rivers_data%rfm_flowobs1_rp(:)  = rmdi
rivers_data%rfm_iarea_rp(:)     = imdi
rivers_data%rfm_land_rp(:)      = imdi
rivers_data%rfm_baseflow_rp(:)  = 0.0
! rfm_bflowin_rp, rfm_flowin_rp, rfm_substore_rp and rfm_surfstore_rp should
! be initialised to zero to preserve existing results and until better
! initialisation is possible.
rivers_data%rfm_bflowin_rp(:)   = 0.0
rivers_data%rfm_flowin_rp(:)    = 0.0
rivers_data%rfm_rivflow_rp(:)   = 0.0
rivers_data%rfm_substore_rp(:)  = 0.0
rivers_data%rfm_surfstore_rp(:) = 0.0

! Initialise TRIP array values
rivers_data%rivers_seq_rp(:) = imdi
! rivers_sto_rp should be initialised to zero to preserve existing results and
! until better initialisation is possible.
rivers_data%rivers_sto_rp(:) = 0.0

! Initialise coupling variables.
rivers_data%rivers_outflow_number_rp(:) = imdi
rivers_data%sub_surf_roff_rp(:) = 0.0
rivers_data%surf_roff_rp(:)     = 0.0
!*** These should be integers; sort later
rivers_data%rivers_ilat_rp(:)   = rmdi
rivers_data%rivers_ilon_rp(:)   = rmdi
!*** These should be integers; sort later

! Initialise reservoir variables. Storage (the state variable) should be
! initialised to zero until better initialisation is possible.
rivers_data%res_capacity(:)      = rmdi
rivers_data%res_catch(:)         = rmdi
rivers_data%res_year(:)          = rmdi
rivers_data%res_critical(:)      = rmdi
rivers_data%res_flood(:)         = rmdi
rivers_data%res_emergency(:)     = rmdi
rivers_data%res_normal_release(:)= rmdi
rivers_data%res_flood_release(:) = rmdi
rivers_data%res_storage(:)       = 0.0
rivers_data%res_cap_current(:)   = 0.0

! Initialise minor reservoir variables. Storage (the state variable) should be
! initialised to zero until better initialisation is possible.
rivers_data%minor_res_capacity(:) = rmdi
rivers_data%minor_res_frac(:)     = rmdi
rivers_data%minor_res_storage(:)  = 0.0

! Initialise further variables to couple to water resources.
rivers_data%tot_abstracted_res_global(:)       = rmdi
rivers_data%tot_abstracted_minor_res_global(:) = rmdi
rivers_data%tot_net_abstracted_river_global(:) = rmdi

RETURN
END SUBROUTINE jules_rivers_alloc_rp

!##############################################################################

SUBROUTINE rivers_assoc_rp(rivers, rivers_data)

!No USE statements other than Dr Hook
USE parkind1,    ONLY: jprb, jpim
USE yomhook,     ONLY: lhook, dr_hook

IMPLICIT NONE

!Arguments
TYPE(rivers_type), INTENT(IN OUT) :: rivers
TYPE(rivers_data_type), INTENT(IN OUT), TARGET :: rivers_data

INTEGER(KIND=jpim), PARAMETER :: zhook_in  = 0
INTEGER(KIND=jpim), PARAMETER :: zhook_out = 1
REAL(KIND=jprb)               :: zhook_handle

CHARACTER(LEN=*), PARAMETER :: RoutineName='RIVERS_ASSOC_RP'

!End of header

IF (lhook) CALL dr_hook(ModuleName//':'//RoutineName,zhook_in,zhook_handle)

!------------------------------------------------------------------------------
! Associate pointers
!------------------------------------------------------------------------------
! Ancillaries etc.
rivers%rivers_boxareas_rp => rivers_data%rivers_boxareas_rp
rivers%rivers_index_rp => rivers_data%rivers_index_rp
rivers%rivers_lat_rp => rivers_data%rivers_lat_rp
rivers%rivers_lon_rp => rivers_data%rivers_lon_rp
rivers%rivers_ilat_rp => rivers_data%rivers_ilat_rp
rivers%rivers_ilon_rp => rivers_data%rivers_ilon_rp
rivers%rivers_next_rp => rivers_data%rivers_next_rp
rivers%rivers_x_coord_rp => rivers_data%rivers_x_coord_rp
rivers%rivers_y_coord_rp => rivers_data%rivers_y_coord_rp
rivers%land_fraction_rp => rivers_data%land_fraction_rp
! Fluxes.
rivers%rflow_rp => rivers_data%rflow_rp
rivers%rivers_outflow_rp => rivers_data%rivers_outflow_rp
rivers%rrun_rp => rivers_data%rrun_rp
rivers%rrun_sub_surf_rp => rivers_data%rrun_sub_surf_rp
rivers%rrun_surf_rp => rivers_data%rrun_surf_rp
rivers%inland_outflow_rp => rivers_data%inland_outflow_rp

! Regridding variable.
rivers%map_river_to_land_points => rivers_data%map_river_to_land_points

! CaMa-Flood variables.
! CaMa-Flood ancillary variables.
rivers%channel_depth      => rivers_data%channel_depth
rivers%channel_width      => rivers_data%channel_width
rivers%river_distance     => rivers_data%river_distance
rivers%river_elevation    => rivers_data%river_elevation
rivers%river_length       => rivers_data%river_length
rivers%river_manning      => rivers_data%river_manning
rivers%mean_sea_level     => rivers_data%mean_sea_level
rivers%sea_level          => rivers_data%sea_level
rivers%sea_level_lp       => rivers_data%sea_level_lp
! CaMa-Flood prognostic variables.
rivers%flood_flow         => rivers_data%flood_flow
rivers%flood_flow_prev    => rivers_data%flood_flow_prev
rivers%flood_storage      => rivers_data%flood_storage
rivers%flood_storage_prev => rivers_data%flood_storage_prev
rivers%river_channel_flow => rivers_data%river_channel_flow
rivers%river_channel_storage => rivers_data%river_channel_storage
rivers%river_depth_prev   => rivers_data%river_depth_prev
rivers%river_flow_prev    => rivers_data%river_flow_prev
! CaMa-Flood diagnostic variables.
rivers%river_depth        => rivers_data%river_depth

! RFM variables.
rivers%rfm_flowobs1_rp => rivers_data%rfm_flowobs1_rp
rivers%rfm_iarea_rp => rivers_data%rfm_iarea_rp
rivers%rfm_land_rp => rivers_data%rfm_land_rp
rivers%rfm_baseflow_rp => rivers_data%rfm_baseflow_rp
rivers%rfm_bflowin_rp => rivers_data%rfm_bflowin_rp
rivers%rfm_flowin_rp => rivers_data%rfm_flowin_rp
rivers%rfm_rivflow_rp => rivers_data%rfm_rivflow_rp
rivers%rfm_substore_rp => rivers_data%rfm_substore_rp
rivers%rfm_surfstore_rp => rivers_data%rfm_surfstore_rp

! TRIP variables.
rivers%rivers_seq_rp => rivers_data%rivers_seq_rp
rivers%rivers_sto_rp => rivers_data%rivers_sto_rp

! Coupling variables.
rivers%rivers_outflow_number_rp => rivers_data%rivers_outflow_number_rp
rivers%sub_surf_roff_rp => rivers_data%sub_surf_roff_rp
rivers%surf_roff_rp => rivers_data%surf_roff_rp

! Reservoir variables.
rivers%res_capacity      => rivers_data%res_capacity
rivers%res_catch         => rivers_data%res_catch
rivers%res_year          => rivers_data%res_year
rivers%res_critical      => rivers_data%res_critical
rivers%res_flood         => rivers_data%res_flood
rivers%res_emergency     => rivers_data%res_emergency
rivers%res_normal_release => rivers_data%res_normal_release
rivers%res_flood_release  => rivers_data%res_flood_release
rivers%res_storage       => rivers_data%res_storage
rivers%res_cap_current   => rivers_data%res_cap_current
rivers%tot_abstracted_res_global                                               &
                               => rivers_data%tot_abstracted_res_global

! Minor reservoir variables.
rivers%minor_res_capacity      => rivers_data%minor_res_capacity
rivers%minor_res_frac          => rivers_data%minor_res_frac
rivers%minor_res_storage       => rivers_data%minor_res_storage
rivers%tot_abstracted_minor_res_global                                         &
                               => rivers_data%tot_abstracted_minor_res_global

! Further variables to couple to water resources.
rivers%tot_net_abstracted_river_global                                         &
                               => rivers_data%tot_net_abstracted_river_global

RETURN
END SUBROUTINE rivers_assoc_rp

!##############################################################################

FUNCTION calc_outflow_per_river(rivers) RESULT(outflow_per_river)

USE jules_print_mgr, ONLY: jules_print, jules_message

IMPLICIT NONE

!-----------------------------------------------------------------------------
! Description:
!   Calculates river outflow for each river.
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!-----------------------------------------------------------------------------
! Arguments with intent(in)
TYPE(rivers_type), INTENT(IN) :: rivers

! Return type
REAL :: outflow_per_river(n_rivers)
  ! River outflow into the ocean for each river (kg s-1)
  ! Used in coupling to ocean model

! Local variables
INTEGER :: ip

CHARACTER(LEN=*), PARAMETER :: RoutineName='CALC_OUTFLOW_PER_RIVER'

outflow_per_river(:) = 0.0
! This might need is_master_task
DO ip = 1, np_rivers
  IF (rivers%rivers_outflow_number_rp(ip) > 0) THEN
    outflow_per_river(rivers%rivers_outflow_number_rp(ip)) =                   &
       outflow_per_river(rivers%rivers_outflow_number_rp(ip)) +                &
       rivers%rivers_outflow_rp(ip)
  END IF
END DO

END FUNCTION calc_outflow_per_river

END MODULE jules_rivers_mod

