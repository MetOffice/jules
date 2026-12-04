! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************
!
! Description:
!     Driver and science routines for calculating river flow routing
!     using a kinematic wave model
!     RFM: see Bell et al. 2007 Hydrol. Earth Sys. Sci. 11. 532-549
!     TRIP: see Oki et al 1999 J.Met.Soc.Japan, 77, 235-255.
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!------------------------------------------------------------------------------

MODULE rivers_route_mod

USE um_types, ONLY: real_jlslsm

IMPLICIT NONE

CONTAINS

!##############################################################################

SUBROUTINE rivers_route_rp( sw_river_source, abstracted_res_rp,                &
                            abstracted_minor_res_rp, net_abstracted_river_rp,  &
                            transfers_inflow_rp, rivers )

!------------------------------------------------------------------------------
!
! Description:
!   Perform the routing of surface and sub-surface runoff defined on riverpts
!   This passes the total runoff in the river grid to the appropriate routines
!   to be routed.
!
!------------------------------------------------------------------------------
! Modules used:

USE jules_rivers_mod, ONLY:                                                    &
!  imported scalars with intent(in)
     i_river_vn, l_reservoirs, l_minor_reservoirs, np_rivers, nstep_rivers,    &
     nseqmax, river_mouth, rivers_meander, rivers_speed,                       &
     nseqmax_transfers, transfers_meander, transfers_speed,                    &
     rivers_camaflood, rivers_rfm, rivers_trip, rivers_type

USE rivers_route_camaflood_mod, ONLY:                                          &
!  imported procedures
     rivers_route_camaflood

USE rivers_route_rfm_mod, ONLY:                                                &
!  imported procedures
     rivers_route_rfm

USE rivers_route_trip_mod, ONLY:                                               &
!  imported procedures
     rivers_route_trip

USE route_minor_reservoirs_mod, ONLY:                                          &
     route_minor_reservoirs

USE jules_water_resources_mod, ONLY: l_water_transfers

USE timestep_mod, ONLY: timestep

USE jules_print_mgr, ONLY:                                                     &
  jules_message,                                                               &
  jules_print

IMPLICIT NONE

!------------------------------------------------------------------------------
! Arguments with INTENT(IN)
!------------------------------------------------------------------------------
INTEGER, INTENT(IN) ::                                                         &
  sw_river_source
    ! A value > 0 indicates that rivers are used as a source of water for
    ! abstraction.

REAL(KIND=real_jlslsm), INTENT(IN) ::                                          &
  abstracted_res_rp(:),                                                        &
    ! Water abstracted from reservoirs over river timestep, on river
    ! points (kg).
  abstracted_minor_res_rp(:),                                                  &
    ! Water abstracted from minor reservoirs over river timestep, on river
    ! points (kg).
  transfers_inflow_rp(:)
    ! Water supplied to the explicit water transfer network over river
    ! timestep, on river points (kg).

!------------------------------------------------------------------------------
! Arguments with INTENT(IN OUT)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN OUT) ::                                      &
  net_abstracted_river_rp(:)
    ! Net water abstracted from rivers over river timestep, on river points
    ! (kg). On input this is the abstraction calculated by the water resource
    ! model. If l_water_transfers=T, the water delivered to the river at
    ! transfer outlets is subtracted here before river routing.

TYPE(rivers_type), INTENT(IN OUT) :: rivers

!------------------------------------------------------------------------------
! Local scalar variables
!------------------------------------------------------------------------------
INTEGER :: ip                        !  loop counter

!------------------------------------------------------------------------------
! Local array variables
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm) :: baseflow(np_rivers),                                 &
                             !  rate of channel base flow leaving
                             !  gridbox (kg m-2 s-1)
                          transfers_runoff(np_rivers),                         &
                             ! water supplied to the transfer network, as a
                             ! rate over the river timestep (kg m-2 s-1)
                          transfers_zeros(np_rivers),                          &
                             ! zeros in place of subsurface runoff for
                             ! transfer call
                          dummy_transfers(np_rivers)
                             ! dummy variable to take inland_outflow_rp

!end of header

!------------------------------------------------------------------------------
! Route surface runoff through minor reservoirs.
!------------------------------------------------------------------------------
IF ( l_minor_reservoirs ) THEN
  CALL route_minor_reservoirs( abstracted_minor_res_rp,                        &
                               rivers%minor_res_capacity,                      &
                               rivers%minor_res_frac,                          &
                               rivers%rivers_boxareas_rp,                      &
                               rivers%minor_res_storage,                       &
                               rivers%rrun_surf_rp )
END IF

!------------------------------------------------------------------------------
! Calculate total runoff diagnostic.
!------------------------------------------------------------------------------
DO ip = 1, np_rivers
  rivers%rrun_rp(ip) = rivers%rrun_surf_rp(ip) + rivers%rrun_sub_surf_rp(ip)
END DO

!------------------------------------------------------------------------------
! Update reservoir capacities at the start and on each year change.
!------------------------------------------------------------------------------
IF ( l_reservoirs ) THEN
  CALL update_reservoirs( rivers%res_capacity,                                 &
                          rivers%res_year,                                     &
                          rivers%res_cap_current )
END IF

!------------------------------------------------------------------------------
! If water transfers are enabled, route them here 
!------------------------------------------------------------------------------
IF ( l_water_transfers ) THEN
  ! Convert the water supplied to the transfer network from an amount over the
  ! river timestep (kg) to a rate per unit area (kg m-2 s-1), as for runoff.
  DO ip = 1, np_rivers
    transfers_runoff(ip) = transfers_inflow_rp(ip)                             &
                           / ( rivers%rivers_boxareas_rp(ip)                   &
                               * REAL(nstep_rivers) * timestep )
  END DO
  transfers_zeros(:) = 0.0

  CALL rivers_route_trip( 0, net_abstracted_river_rp,                          &
                          np_rivers, nstep_rivers, nseqmax_transfers,          &
                          river_mouth, transfers_meander, transfers_speed,     &                          
                          transfers_runoff, transfers_zeros,                   &
                          rivers%transfers_flow_rp, baseflow,                  &
                          rivers%transfers_outflow_rp,                         &
                          rivers%transfers_next_rp, rivers%transfers_seq_rp,   &
                          rivers%transfers_sto_rp,rivers%rivers_boxareas_rp,   &
                          rivers%rivers_lat_rp, rivers%rivers_lon_rp,          &
                          dummy_transfers, rivers%land_fraction_rp,            &
                          .False.,                                             &
                          abstracted_res_rp,                                   &
                          rivers%res_cap_current,                              &
                          rivers%res_catch,                                    &
                          rivers%res_critical, rivers%res_flood,               &
                          rivers%res_emergency,                                &
                          rivers%res_normal_release,                           &
                          rivers%res_flood_release,                            &
                          rivers%res_storage )

!------------------------------------------------------------------------------
! Add the water delivered at transfer outlets to the river by subtracting it
! from the net abstraction. Multiply by the river timestep to get kg.
!------------------------------------------------------------------------------
  DO ip = 1, np_rivers
    net_abstracted_river_rp(ip) = net_abstracted_river_rp(ip)                  &
                                  - rivers%transfers_outflow_rp(ip)            &
                                    * REAL(nstep_rivers) * timestep
  END DO
ENDIF

!------------------------------------------------------------------------------
! Call the routing science routine.
!------------------------------------------------------------------------------
SELECT CASE ( i_river_vn )

CASE ( rivers_camaflood )
  CALL rivers_route_camaflood( rivers%rivers_next_rp, rivers%mean_sea_level,   &
                               rivers%rivers_boxareas_rp,                      &
                               rivers%river_elevation, rivers%sea_level,       &
                               rivers%rrun_sub_surf_rp, rivers%rrun_surf_rp,   &
                               rivers%flood_flow, rivers%rflow_rp,             &
                               rivers%river_channel_flow, rivers%river_depth,  &
                               rivers%rivers_outflow_rp )

CASE ( rivers_rfm )
  CALL rivers_route_rfm( sw_river_source, net_abstracted_river_rp,             &
                         rivers%rrun_surf_rp, rivers%rrun_sub_surf_rp,         &
                         rivers%rflow_rp, baseflow,                            &
                         abstracted_res_rp,                                    &
                        !  imported river arrays
                         rivers)
CASE ( rivers_trip )
  CALL rivers_route_trip( sw_river_source, net_abstracted_river_rp,            &
                          np_rivers, nstep_rivers, nseqmax, river_mouth,       &
                          rivers_meander, rivers_speed,                        &
                          rivers%rrun_surf_rp, rivers%rrun_sub_surf_rp,        &
                          rivers%rflow_rp, baseflow, rivers%rivers_outflow_rp, &
                          rivers%rivers_next_rp, rivers%rivers_seq_rp,         &
                          rivers%rivers_sto_rp, rivers%rivers_boxareas_rp,     &
                          rivers%rivers_lat_rp, rivers%rivers_lon_rp,          &
                          rivers%inland_outflow_rp, rivers%land_fraction_rp,   &
                          l_reservoirs,                                        &
                          abstracted_res_rp,                                   &
                          rivers%res_cap_current,                              &
                          rivers%res_catch,                                    &
                          rivers%res_critical, rivers%res_flood,               &
                          rivers%res_emergency,                                &
                          rivers%res_normal_release,                           &
                          rivers%res_flood_release,                            &
                          rivers%res_storage )

CASE DEFAULT
  WRITE(jules_message,*) 'ERROR: rivers_drive: ' //                            &
                         'do not recognise i_river_vn=', i_river_vn
  CALL jules_print('rivers_route_drive',jules_message)

END SELECT

END SUBROUTINE rivers_route_rp

!##############################################################################

SUBROUTINE scatter_land_from_riv_field( global_var_riv, var_land,              &
                                        rivers )
!------------------------------------------------------------------------------
! Description:
!   Uses to the river variable on global river points array (e.g. a prognostic)
!   to fill a variable on land points array, scattered across all processors
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!------------------------------------------------------------------------------

USE jules_rivers_mod, ONLY:                                                    &
!  imported scalars with intent(in)
    np_rivers, rivers_type
USE rivers_regrid_mod, ONLY: rivpts_to_landpts

#if defined(UM_JULES)
USE um_parallel_mod, ONLY: is_master_task, scatter_land_field
USE atm_land_sea_mask, ONLY: global_land_pts => atmos_number_of_landpts
#else
USE parallel_mod, ONLY: is_master_task, scatter_land_field
USE model_grid_mod, ONLY: global_land_pts
#endif

USE ancil_info, ONLY: land_pts
USE ereport_mod, ONLY: ereport

IMPLICIT NONE

!------------------------------------------------------------------------------
! Array arguments with INTENT(IN)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN) :: global_var_riv(np_rivers)
                             ! Input variable on riverpoints

!------------------------------------------------------------------------------
! Array arguments with INTENT(OUT)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(OUT) :: var_land(land_pts)
                             ! Input variable on riverpoints

!------------------------------------------------------------------------------
! Local scalar variables
!------------------------------------------------------------------------------
INTEGER:: ERROR, errorstatus    ! Error status from ALLOCATE call
INTEGER:: l                     ! Loop counter

!------------------------------------------------------------------------------
! Local array variables
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), ALLOCATABLE :: global_rivers_var_on_landpts(:)
          ! River routing output variable defined on global model land points

TYPE(rivers_type), INTENT(IN) :: rivers

!------------------------------------------------------------------------------
! Initialise
DO l = 1, land_pts
  var_land(l) = 0.0
END DO

!------------------------------------------------------------------------------
! Allocate global variable on land points
IF ( is_master_task() ) THEN
  ALLOCATE(global_rivers_var_on_landpts(global_land_pts), STAT = ERROR)
  IF ( ERROR == 0 ) THEN
    DO l = 1, global_land_pts
      global_rivers_var_on_landpts(l) = 0.0
    END DO
  END IF
ELSE
  ALLOCATE(global_rivers_var_on_landpts(1), STAT = ERROR)
  IF ( ERROR == 0 ) THEN
    global_rivers_var_on_landpts = 0.0
  END IF
END IF

IF ( ERROR /= 0 ) THEN
  errorstatus = 10
  CALL ereport( 'scatter_land_from_riv_field', errorstatus,                    &
                "Error related to allocation in scatter_land_from_riv." )
END IF


!------------------------------------------------------------------------------
! Regrid/remap variable from rivers to land grid
IF ( is_master_task() ) THEN

  CALL rivpts_to_landpts( global_land_pts, np_rivers,                          &
                          rivers%map_river_to_land_points,                     &
                          rivers%global_land_index, rivers%rivers_index_rp,    &
                          global_var_riv, global_rivers_var_on_landpts )

END IF

!------------------------------------------------------------------------------
! Scatter land variable onto separate processors
CALL scatter_land_field(global_rivers_var_on_landpts, var_land,                &
                        rivers%global_land_index)

DEALLOCATE(global_rivers_var_on_landpts)

END SUBROUTINE scatter_land_from_riv_field

!##############################################################################

SUBROUTINE adjust_routestore(rivers_adj_on_landpts,                            &
                             rivers )
!------------------------------------------------------------------------------
! Description:
!   Uses to the river adjustment factor on land points (which accounts for
!   water extracted from the river storage for irrigation)
!   to adjust the river storage on river points array (a prognostic).
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in TECHNICAL
!
! Code Description:
!   Language: Fortran 90.
!   This code is written to JULES coding standards v1.
!------------------------------------------------------------------------------

USE jules_rivers_mod, ONLY:                                                    &
!  imported scalars with intent(in)
    np_rivers, rivers_type

USE rivers_regrid_mod, ONLY: landpts_to_rivpts

#if defined(UM_JULES)
USE um_parallel_mod, ONLY: is_master_task, gather_land_field
USE atm_land_sea_mask, ONLY: global_land_pts => atmos_number_of_landpts
#else
USE parallel_mod, ONLY: is_master_task, gather_land_field
USE model_grid_mod, ONLY: global_land_pts
#endif

IMPLICIT NONE

!------------------------------------------------------------------------------
! Array arguments with INTENT(IN)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN) :: rivers_adj_on_landpts(:)

TYPE(rivers_type), INTENT(IN) :: rivers

!------------------------------------------------------------------------------
! Local scalar variables.
!------------------------------------------------------------------------------
INTEGER :: ip ! array indices

!------------------------------------------------------------------------------
! Local array variables.
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), ALLOCATABLE :: global_rivers_adj_on_landpts(:)
          ! rivers adjustment factor on global model land points

REAL(KIND=real_jlslsm) :: rivers_adj_rgrid(np_rivers)
          ! rivers adjustment factor on routing grid

!------------------------------------------------------------------------------

IF ( is_master_task() ) THEN
  ALLOCATE(global_rivers_adj_on_landpts(global_land_pts))
ELSE
  ALLOCATE(global_rivers_adj_on_landpts(1))
END IF

CALL gather_land_field(rivers_adj_on_landpts, global_rivers_adj_on_landpts,    &
                       rivers%global_land_index)

IF ( is_master_task() ) THEN

  DO ip = 1, np_rivers
    rivers_adj_rgrid(ip) = 1.0
  END DO

  !----------------------------------------------------------------------------
  !   Regrid from land to rivers grid
  !----------------------------------------------------------------------------
  CALL landpts_to_rivpts( global_land_pts, np_rivers,                          &
                          rivers%map_river_to_land_points,                     &
                          rivers%global_land_index, rivers%rivers_index_rp,    &
                          global_rivers_adj_on_landpts,                        &
                          rivers_adj_rgrid )

  !----------------------------------------------------------------------------
  ! Apply the correction factor to the route storage, which is a prognostic
  !----------------------------------------------------------------------------
  DO ip = 1,np_rivers
    rivers%rivers_sto_rp(ip) = rivers_adj_rgrid(ip) * rivers%rivers_sto_rp(ip)
  END DO

END IF

DEALLOCATE(global_rivers_adj_on_landpts)

END SUBROUTINE adjust_routestore

!##############################################################################

SUBROUTINE update_reservoirs( res_capacity, res_year,                          &
            res_cap_current )

USE jules_rivers_mod, ONLY:                                                    &
! imported scalars
  np_rivers

USE time_info_mod, ONLY: current_model_time

USE missing_data_mod, ONLY: imdi

IMPLICIT NONE

!------------------------------------------------------------------------------
! Array arguments with intent(in).
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN) ::                                          &
  res_capacity(np_rivers),                                                     &
    ! Capacity of reservoirs (kg).
  res_year(np_rivers)
    ! Build year of reservoirs.

!------------------------------------------------------------------------------
! Array arguments with intent(inout).
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN OUT) ::                                      &
  res_cap_current(np_rivers)
    ! Capacity of currently active reservoirs (kg).

!------------------------------------------------------------------------------
! Local scalar variables.
!------------------------------------------------------------------------------
INTEGER :: i    ! Loop counter.
INTEGER :: year ! Current model year.
INTEGER, SAVE :: year_change = imdi ! year of last reservoir capacity update
!end of header
!------------------------------------------------------------------------------
CALL current_model_time(year)

IF ( year /= year_change ) THEN
  DO i = 1, np_rivers
    IF ( res_year(i) <= year ) THEN
      res_cap_current(i) = res_capacity(i)
    END IF
  END DO
  year_change = year
END IF

END SUBROUTINE update_reservoirs

!##############################################################################

END MODULE rivers_route_mod
