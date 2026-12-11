!******************************COPYRIGHT**************************************
! (c) UK Centre for Ecology & Hydrology.
! All rights reserved.
!
! This routine has been licensed to the other JULES partners for use and
! distribution under the JULES collaboration agreement, subject to the terms
! and conditions set out therein.
!
! [Met Office Ref SC0237]
!******************************COPYRIGHT**************************************

MODULE route_transfers_mod

USE um_types, ONLY: real_jlslsm

IMPLICIT NONE

PRIVATE  ! Private scope by default
PUBLIC route_transfers

CONTAINS

!##############################################################################

SUBROUTINE route_transfers( transfers_inflow_rp, net_abstracted_river_rp,      &
                            rivers )

!------------------------------------------------------------------------------
! Description:
!   Route water through the explicit water transfer network
!   (l_water_transfers=T), then deliver the water arriving at transfer outlets
!   to the river.
!
!   The transfer network is routed with the TRIP algorithm, whichever river
!   routing model is selected, using its own flow directions and sequence
!   (rivers%transfers_next_rp, rivers%transfers_seq_rp).
!------------------------------------------------------------------------------

USE jules_rivers_mod, ONLY:                                                    &
  np_rivers, nstep_rivers, nseqmax_transfers, river_mouth, transfers_meander,  &
  rivers_type

USE jules_water_resources_mod, ONLY: transfers_speed

USE rivers_route_trip_mod, ONLY: rivers_route_trip

USE timestep_mod, ONLY: timestep

IMPLICIT NONE

!------------------------------------------------------------------------------
! Array arguments with INTENT(IN)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN) ::                                          &
  transfers_inflow_rp(:)
    ! Water supplied to the explicit water transfer network over river
    ! timestep, on river points (kg).

!------------------------------------------------------------------------------
! Array arguments with INTENT(IN OUT)
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm), INTENT(IN OUT) ::                                      &
  net_abstracted_river_rp(:)
    ! Net water abstracted from rivers over river timestep, on river points
    ! (kg). On output, the water delivered to the river at transfer outlets
    ! has been subtracted.

TYPE(rivers_type), INTENT(IN OUT) :: rivers

!------------------------------------------------------------------------------
! Local scalar variables
!------------------------------------------------------------------------------
INTEGER :: ip  ! Loop counter.

LOGICAL, PARAMETER ::                                                          &
  l_transfers_res = .FALSE.
    ! Switch for reservoirs on the transfer network (no reservoirs on transfer
    ! network).

!------------------------------------------------------------------------------
! Local array variables
!------------------------------------------------------------------------------
REAL(KIND=real_jlslsm) ::                                                      &
  transfers_runoff(np_rivers),                                                 &
    ! Water supplied to the transfer network, as a rate over the river
    ! timestep (kg m-2 s-1).
  transfers_zeros(np_rivers),                                                  &
    ! Zeros in place of subsurface runoff.
  transfers_baseflow(np_rivers),                                               &
    ! Dummy variable to take baseflow (not used).
  dummy_transfers(np_rivers),                                                  &
    ! Dummy variable to take inland_outflow_rp (not used).
  no_res(np_rivers),                                                           &
    ! Zeros in place of the reservoir properties and abstraction (INTENT(IN)
    ! in rivers_route_trip), as there are no reservoirs on the transfer network
    ! (l_reservoirs=F).
  no_res_storage(np_rivers)
    ! Zeros in place of reservoir storage (INTENT(IN OUT) in
    ! rivers_route_trip, so kept separate from no_res). Not used.

!end of header
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! Convert the water supplied to the transfer network from an amount over the
! river timestep (kg) to a rate per unit area (kg m-2 s-1), as for runoff.
!------------------------------------------------------------------------------
DO ip = 1, np_rivers
  transfers_runoff(ip) = transfers_inflow_rp(ip)                               &
                         / ( rivers%rivers_boxareas_rp(ip)                     &
                             * REAL(nstep_rivers) * timestep )
END DO
transfers_zeros(:) = 0.0
no_res(:)          = 0.0
no_res_storage(:)  = 0.0

!------------------------------------------------------------------------------
! Route the water along the transfer network.
! TRIP is always used to route transfers, regardless of river model.
! sw_river_source=0: there is no abstraction from transfer channels.
! l_transfers_res=F: there are no reservoirs on the transfer network.
!------------------------------------------------------------------------------
CALL rivers_route_trip( 0, net_abstracted_river_rp,                            &
                        np_rivers, nstep_rivers, nseqmax_transfers,            &
                        river_mouth, transfers_meander, transfers_speed,       &
                        transfers_runoff, transfers_zeros,                     &
                        rivers%transfers_flow_rp, transfers_baseflow,          &
                        rivers%transfers_outflow_rp,                           &
                        rivers%transfers_next_rp, rivers%transfers_seq_rp,     &
                        rivers%transfers_sto_rp, rivers%rivers_boxareas_rp,    &
                        rivers%rivers_lat_rp, rivers%rivers_lon_rp,            &
                        dummy_transfers, rivers%land_fraction_rp,              &
                        l_transfers_res,                                       &
                        no_res, no_res, no_res, no_res, no_res, no_res,        &
                        no_res, no_res, no_res_storage )

!------------------------------------------------------------------------------
! Add the water delivered at transfer outlets to the river by subtracting it
! from the net abstraction. Multiply by the river timestep to get kg.
!------------------------------------------------------------------------------
DO ip = 1, np_rivers
  net_abstracted_river_rp(ip) = net_abstracted_river_rp(ip)                    &
                                - rivers%transfers_outflow_rp(ip)              &
                                  * REAL(nstep_rivers) * timestep
END DO

RETURN
END SUBROUTINE route_transfers

!##############################################################################

END MODULE route_transfers_mod
