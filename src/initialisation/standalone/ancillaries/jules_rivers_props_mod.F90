#if !defined(UM_JULES)
! *****************************COPYRIGHT**************************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT**************************************

!------------------------------------------------------------------------------
! Description:
!   Defines jules_rivers_props namelist and contains related routines
!
! Code Owner: Please refer to ModuleLeaders.txt
! This file belongs in HYDROLOGY
!------------------------------------------------------------------------------

MODULE jules_rivers_props_mod

USE io_constants, ONLY: max_sdf_name_len, max_file_name_len

USE jules_rivers_mod, ONLY: land_dx, land_dy, nx_land_grid, ny_land_grid,      &
   rivers_length, rivers_regrid, x1_land_grid, y1_land_grid

USE logging_mod, ONLY: log_fatal, log_info

USE missing_data_mod, ONLY: imdi, rmdi

USE model_interface_mod, ONLY: identifier_len

USE um_types, ONLY: real_jlslsm

IMPLICIT NONE

!-----------------------------------------------------------------------------
! Definition of the jules_rivers_props namelist
!-----------------------------------------------------------------------------

! Scalars in namelist.
INTEGER, PARAMETER :: nvars_max = 19
  ! The maximum possible number of ancillary variables that are read in.

INTEGER :: nvars
    ! The number of variables in this section

INTEGER :: nx_rivers, ny_rivers
    ! The sizes of the x and y dimensions of the river routing input grid.

LOGICAL ::                                                                     &
  l_find_grid = .FALSE.,                                                       &
    ! Switch controlling how characteristics of the land and rivers grids are
    ! determined.
    ! F = use namelist values for the variables nx_land_grid, ny_land_grid,
    !     x1_land_grid and y1_land_grid, which describe the land grid. Note
    !     that in this case rivers_regrid=F requires nx_land_grid and
    !     ny_land_grid only so as to ensure historical results are maintained.
    ! T = calculate details of the land grid from the known coordinates of
    !     land points. This also triggers differences in how the river domain
    !     is set up, including better treatment of the cases in which the
    !     resolutions of the land and river grids differ and/or land points
    !     (e.g. from a regional domain) straddle the longitudinal edges of a
    !     global river input grid.
  l_use_area = .FALSE.
    ! Switch (used with RFM) to use a drainage area ancillary field to identify
    ! river points.
    ! T means use ancillary data for area.
    ! F means no ancillary data provided. Area will be set above threshold so
    ! that all points will be identified as rivers.

LOGICAL ::                                                                     &
  l_ignore_ancil_rivers_check = .FALSE.
    ! Switch to check river routing & river number ancillary for compatibility.
    ! The current Rose stem test ancils are not compatible as the land sea
    ! mask is different. Setting this to true maintains bit comparability      &
    ! protects the calculation of the coupling field needed for the LFRic
    ! coupled miniapp.

! Information about the files to use
LOGICAL :: read_list = .FALSE.
    ! T - The given file contains a list of file names
    ! F - Ancillary data should be read directly from the given file template
CHARACTER(LEN=max_file_name_len) :: FILE
    ! The file to use for variables that need to be filled from a file.
    ! Exact usage depends on read_list:
    ! read_list = T
    ! Contains a list of files; cannot contain variable name templating.
    ! Coordinates variables are read from coordinate_file.
    ! read_list = F
    ! The name of the file (or variable name template).
    ! Coordinate variables are also read from this file, assuming file does not
    ! include variable-name templating.

CHARACTER(LEN=max_file_name_len) :: coordinate_file = ''
    ! The name of the file given for reading coordinate
    ! values from. This is only used if the ancillary file
    ! name includes templating (i.e. ancillary variables will
    ! come from multiple files), in which case this variable
    ! is used to provide clarity as to where the coordinates
    ! are read from.

CHARACTER(LEN=max_sdf_name_len) :: x_dim_name, y_dim_name
    ! The names of the x and y dimensions.

! Arrays in namelist.
REAL(KIND=real_jlslsm) :: const_val(nvars_max)
    ! The constant value to use for each variable if
    ! use_file = F for that variable

LOGICAL :: use_file(nvars_max)
    !   T - the variable uses the file
    !   F - the variable is set using a constant value

LOGICAL :: is_climatology(nvars_max)
    !   T - the file is a 12-month climatology
    !   F - the file is for the correct time

CHARACTER(LEN=max_sdf_name_len) :: tpl_name(nvars_max)
    ! The name to substitute in a template for each variable
CHARACTER(LEN=identifier_len) :: var(nvars_max)
    ! The variable identifiers of the variables
CHARACTER(LEN=max_sdf_name_len) :: var_name(nvars_max)
    ! The name of each variable in the file

NAMELIST  /jules_rivers_props/                                                 &
   x_dim_name, y_dim_name, nx_rivers, ny_rivers, FILE, coordinate_file,        &
   nvars, var, use_file, is_climatology, read_list, var_name, tpl_name,        &
   const_val,                                                                  &
   land_dx, land_dy, l_find_grid, l_use_area, nx_land_grid, ny_land_grid,      &
   rivers_length, rivers_regrid, x1_land_grid, y1_land_grid

!-----------------------------------------------------------------------------
! Scalers not in namelist
!-----------------------------------------------------------------------------
LOGICAL ::                                                                     &
  l_calc_rivers_length = .FALSE.
    ! Flag indicating if rivers_length will be calculated.

!------------------------------------------------------------------------------
! Array variables.
!------------------------------------------------------------------------------
INTEGER, ALLOCATABLE :: direction_grid(:,:)
  ! Integer version of rivers_dir (the river routing direction index).
  ! We use the REAL version for i.o (JULES cannot read an integer ancillary
  ! field) but thereafter the integer version is easier to use.

INTEGER, ALLOCATABLE :: grid_riv_pt_number(:,:)
  ! Map full river grid to river points. For each location on the grid, this
  ! is the river point number.

INTEGER, ALLOCATABLE :: nextx_grid(:,:)
  ! x index of the next downstream point.

INTEGER, ALLOCATABLE :: nexty_grid(:,:)
  ! y index of the next downstream point.

INTEGER, ALLOCATABLE :: river_mask(:,:)
  ! Indicates type of each point.
  ! Values are sea, land_off_domain or land_in_domain.

CHARACTER(LEN=max_file_name_len) :: file_name_coords
    ! The name of the file to be used to read coordinate values from.

CONTAINS

!##############################################################################

SUBROUTINE check_jules_rivers_props()

USE jules_rivers_mod, ONLY: nx_rivers_in=>nx_rivers, ny_rivers_in=>ny_rivers,  &
                            i_river_vn, land_dx, land_dy, l_init_storage,      &
                            l_minor_reservoirs, l_reservoirs,                  &
                            l_riv_overbank, nx_land_grid, ny_land_grid,        &
                            x1_land_grid, y1_land_grid, rivers_length,         &
                            l_outflow_per_river, rivers_camaflood,             &
                            rivers_regrid, rivers_rfm

USE jules_water_resources_mod, ONLY: l_water_transfers

USE model_grid_mod, ONLY: l_coord_latlon

USE overbank_inundation_mod, ONLY: overbank_simple, overbank_simple_rosgen,    &
                                   overbank_model

USE string_utils_mod, ONLY: to_string

USE templating_mod, ONLY: tpl_has_var_name

USE jules_print_mgr, ONLY: jules_message

IMPLICIT NONE

CHARACTER(LEN=*), PARAMETER :: RoutineName = 'CHECK_JULES_RIVERS_PROPS'

! Local variables
INTEGER :: i ! Loop counter

INTEGER, PARAMETER ::                                                          &
   nvar_values = 21         ! Number of recognised identifiers
CHARACTER(LEN=identifier_len) ::                                               &
   var_values(nvar_values) ! Names of recognised identifiers

!end of header
!------------------------------------------------------------------------------

!----------------------------------------------------------------------------
! Pass the values of nx_rivers and ny_rivers that were read from
! jules_rivers_props to the variables in jules_rivers_mod.
! Note that these are only needed by the master task.
!----------------------------------------------------------------------------
nx_rivers_in = nx_rivers
ny_rivers_in = ny_rivers

! Check that the requested identifiers are recognised.
var_values(:) = ['area                   ',                                    &
                 'direction              ',                                    &
                 'sequence               ',                                    &
                 'latitude_2d            ',                                    &
                 'longitude_2d           ',                                    &
                 'rivers_outflow_number  ',                                    &
                 'rivers_storage         ',                                    &
                 'logn_mean              ',                                    &
                 'logn_stdev             ',                                    &
                 'res_capacity_grid      ',                                    &
                 'res_catch_grid         ',                                    &
                 'res_year_grid          ',                                    &
                 'res_critical_grid      ',                                    &
                 'res_flood_grid         ',                                    &
                 'res_emergency_grid     ',                                    &
                 'res_normal_release_grid',                                    &
                 'res_flood_release_grid ',                                    &
                 'minor_res_capacity_grid',                                    &
                 'minor_res_frac_grid    ',                                    &
                 'transfers_direction    ',                                    &
                 'transfers_sequence     ']

DO i = 1, nvars
  IF ( .NOT. ANY( var_values(:) == var(i) ) ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "Unrecognised identifier '" // TRIM(var(i)) // "'")
  END IF
  IF ( var(i) == 'rivers_outflow_number' ) THEN
    IF ( .NOT. l_outflow_per_river ) THEN
      ! Diagnostic output is expected to be requested later in jules_output.
      WRITE(jules_message,*)                                                   &
         "'rivers_outflow_number' appears in var list; outflow_per_river " //  &
         "diagnostic is expected to be requested by jules_output."
      CALL log_info(RoutineName, jules_message)
      l_outflow_per_river = .TRUE.
    END IF
  END IF
  IF ( var(i) == 'rivers_storage' ) THEN
    WRITE(jules_message,*)                                                     &
       "'rivers_storage' appears in var list; this will be used to "       //  &
       "initialise 'rivers_sto_rp'."
    CALL log_info(RoutineName, jules_message)
    l_init_storage = .TRUE.
  END IF
END DO

!------------------------------------------------------------------------------
! Check that a file name was provided.
!------------------------------------------------------------------------------
IF ( LEN_TRIM(FILE) == 0 ) THEN
  CALL log_fatal( RoutineName, "No name given for file." )
END IF

! Set the name of the file to be used to read coordinates. This depends on
! whether variable-name templating or a list of files is used.
IF ( tpl_has_var_name(FILE) .OR. read_list ) THEN
  ! If templating is specified, or reading a list of files, check we have a
  ! coordinate_file.
  IF ( LEN_TRIM(coordinate_file) == 0 ) THEN
    CALL log_fatal( RoutineName, "No name given for coordinate_file." )
  ELSE
    file_name_coords = coordinate_file
  END IF
ELSE
  ! Use the only ancillary file.
  file_name_coords = FILE
  ! If another file was indicated, clarify that it will not be used.
  IF ( LEN_TRIM(coordinate_file) > 0 ) THEN
    CALL log_info( RoutineName,                                                &
       "No templating; coordinate_file will be ignored.")
  END IF
END IF

!------------------------------------------------------------------------------
! Regridding is only supported for (regular) lat-lon grids.
! The regularity is checked later.
!------------------------------------------------------------------------------
IF ( rivers_regrid .AND. .NOT. l_coord_latlon ) THEN
  CALL log_fatal( RoutineName,                                                 &
                 "Regridding can only be used with lat-lon grids." )
END IF

!------------------------------------------------------------------------------
! Explicit water transfers are defined point by point on the river grid, and
! the water supplied to them is passed from the land grid as an amount (kg),
! which is not conserved by regridding. Hence they cannot be used with
! regridding.
!------------------------------------------------------------------------------
IF ( rivers_regrid .AND. l_water_transfers ) THEN
  CALL log_fatal( RoutineName,                                                 &
                 "Water transfers (l_water_transfers=T) cannot be used "    // &
                 "with regridding (rivers_regrid=T)." )
END IF

!------------------------------------------------------------------------------
! Insist on a river grid that is at least 2 x 2. This is required for the
! calculations of rivers_dx and rivers_dy.
!------------------------------------------------------------------------------
IF ( nx_rivers < 2  .OR. ny_rivers < 2 ) THEN
  CALL log_fatal( RoutineName,                                                 &
                  "Routing grid must be at least 2x2. Dimensions provided: " //&
                  "nx_rivers = " // TRIM(to_string(nx_rivers))               //&
                  "ny_rivers = " // TRIM(to_string(ny_rivers)) )
END IF

!------------------------------------------------------------------------------
! land_dy and land_dx are required, and should be >0.
!------------------------------------------------------------------------------
IF ( ABS( land_dy - rmdi ) < EPSILON(1.0) .OR.                                 &
     ABS( land_dx - rmdi ) < EPSILON(1.0) ) THEN
  CALL log_fatal( RoutineName,                                                 &
                  "land_dy and land_dx must be provided." )
ELSE IF ( land_dx <= 0.0 .OR. land_dy <= 0.0 ) THEN
  CALL log_fatal( RoutineName,                                                 &
                  "land_dy and land_dx must be >0." )
END IF

!------------------------------------------------------------------------------
! Conditions for nx_land_grid, ny_land_grid, x1_land_grid and y1_land_grid.
!------------------------------------------------------------------------------
IF ( .NOT. l_find_grid ) THEN
  ! Values shoud be supplied. Note that we later test that nx_land_grid and
  ! ny_land_grid are large enough.
  IF ( nx_land_grid == imdi .OR. ny_land_grid == imdi .OR.                     &
       ABS( y1_land_grid - rmdi ) < EPSILON(1.0)  .OR.                         &
       ABS( x1_land_grid - rmdi ) < EPSILON(1.0) ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "nx_land_grid, ny_land_grid, x1_land_grid and "         // &
                    "y1_land_grid must be provided for this configuration." )
  ELSE IF ( nx_land_grid <= 0 .OR. ny_land_grid <= 0 ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "nx_land_grid and ny_land_grid must be >0.")
  END IF
ELSE
  ! l_find_grid = .TRUE.
  ! Values are not required as they will be calculated.
  IF ( nx_land_grid /= imdi .OR. ny_land_grid /= imdi .OR.                     &
       ABS( y1_land_grid - rmdi ) > EPSILON(1.0)  .OR.                         &
       ABS( x1_land_grid - rmdi ) > EPSILON(1.0) ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "nx_land_grid, ny_land_grid, x1_land_grid and "         // &
                    "y1_land_grid will be calculated and must not be "      // &
                    "provided for this configuration." )
  END IF
END IF  !  l_find_grid

!------------------------------------------------------------------------------
! Conditions for rivers_length.
!------------------------------------------------------------------------------
IF ( .NOT. l_coord_latlon ) THEN
  ! We don't have a latitude-longitude grid, and so must have rivers_length>0
  ! because that is used to calculate box areas.
  IF ( ABS( rivers_length - rmdi ) < EPSILON(1.0) .OR.                         &
       rivers_length <= 0.0 ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "rivers_length > 0 must be provided for this "          // &
                    "configuration." )
  END IF
END IF

! Note that this check requires that we have read the jules_overbank namelist.
IF ( i_river_vn == rivers_rfm .OR.                                             &
     ( l_riv_overbank .AND. ( overbank_model == overbank_simple .OR.           &
                              overbank_model == overbank_simple_rosgen ) )     &
   ) THEN
  ! These configurations require rivers_length. A value <=0 will later trigger
  ! calculation of rivers_length.
  IF ( ABS( rivers_length - rmdi ) < EPSILON(1.0) ) THEN
    CALL log_fatal( RoutineName,                                               &
                    "rivers_length must be provided for this configuration." )
  ELSE IF ( rivers_length <= 0.0 ) THEN
    ! A non-missing value has been provided but it is <= 0, hence a new value
    ! will be calculated - this is so as to mimic the behaviour of earlier
    ! versions of the code. Note that we will only get here for grids that are
    ! using lat and lon coords, because non-latlon grids were tested earlier
    ! to ensure rivers_length > 0.
    ! Set a switch to trigger later calculation of rivers_length.
    l_calc_rivers_length = .TRUE.
    CALL log_info( RoutineName,                                                &
                   "rivers_length <= 0: value will be calculated from grid." )
  END IF
END IF

! Outflow per river requires the use of the direction_grid variable which is
! only allocated if l_use_direction=T. At present this means it cannot be used
! with CaMa-Flood.
IF ( l_outflow_per_river .AND. i_river_vn == rivers_camaflood ) THEN
  CALL log_fatal(RoutineName, "River coupling is not yet possible with " //    &
                              "CaMa-Flood.")
END IF

RETURN
END SUBROUTINE check_jules_rivers_props

!##############################################################################

SUBROUTINE allocate_river_vars_grid( global_land_pts, nx_rivers, ny_rivers,    &
                                     l_use_direction,                          &
                                     rivers, rivers_data )

!------------------------------------------------------------------------------
! Description:
!   Allocate gridded river ancillary variables, initialise, and associate
!   pointers.
!------------------------------------------------------------------------------

USE jules_rivers_mod, ONLY: channel_depth_grid, channel_width_grid, i_river_vn,&
                            l_minor_reservoirs, l_sea_level,                   &
                            mean_sea_level_grid, minor_res_capacity_grid,      &
                            minor_res_frac_grid, rivers_camaflood,             &
                            river_distance_grid, river_elevation_grid,         &
                            river_length_grid, river_manning_grid,             &
                            river_nextx_grid, river_nexty_grid, rivers_rfm,    &
                            rivers_trip, rivers_data_type, rivers_type,        &
                            l_outflow_per_river, l_init_storage,               &
                            l_reservoirs, res_capacity_grid, res_catch_grid,   &
                            res_year_grid, res_critical_grid,                  &
                            res_flood_grid, res_emergency_grid,                &
                            res_normal_release_grid,                           &
                            res_flood_release_grid

USE jules_water_resources_mod, ONLY: l_water_transfers

IMPLICIT NONE

!------------------------------------------------------------------------------
! Scalar arguments with INTENT(IN)
!------------------------------------------------------------------------------
INTEGER, INTENT(IN) ::                                                         &
  global_land_pts,                                                             &
    ! Number of land points.
  nx_rivers, ny_rivers
    ! Grid sizes.

LOGICAL, INTENT(IN) ::                                                         &
  l_use_direction
    ! Flag indicating type of flow direction ancillary inputs.
    ! TRUE  = a flow direction field is provided
    ! FALSE = fields of nextx and nexty (indices of the location of the next
    !         downstream point) are provided.

!------------------------------------------------------------------------------
! Arguments with INTENT(IN OUT)
!------------------------------------------------------------------------------
TYPE(rivers_type), INTENT(IN OUT) :: rivers
TYPE(rivers_data_type), INTENT(IN OUT), TARGET :: rivers_data

CHARACTER(LEN=*), PARAMETER :: RoutineName = 'ALLOCATE_RIVER_VARS_GRID'

INTEGER ::                                                                     &
  ERROR, error_sum,                                                            &
    ! Error values.
  nx_size, ny_size
    ! Sizes used for allocations.

!end of header
!------------------------------------------------------------------------------

! This routine is only called by the master task. All variables are allocated,
! but they are only allocated at full size when required by the run
! configuration.

! Variables that are always required.
ALLOCATE( grid_riv_pt_number(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = ERROR
ALLOCATE( nextx_grid(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( nexty_grid(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_mask(nx_rivers,ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%rivers_lat2d(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%rivers_lon2d(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR

! A remapping variable.
ALLOCATE( rivers_data%global_land_index(global_land_pts), STAT = ERROR )
error_sum = error_sum + ERROR

! Flow direction - only needed if l_use_direction=T.
IF ( l_use_direction ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%rivers_dir(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( direction_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! nextx_grid and nexty_grid (REAL variables, for i.o) - only needed if
! l_use_direction=F.
IF ( .NOT. l_use_direction ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( river_nextx_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_nexty_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! CaMa-Flood variables.
IF ( i_river_vn == rivers_camaflood ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
! CaMa-Flood 2D ancillary variables.
ALLOCATE( channel_depth_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( channel_width_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_distance_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_elevation_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_length_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( river_manning_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%land_fraction_2d(nx_rivers, ny_rivers), STAT = ERROR )
error_sum = error_sum + ERROR

! CaMa-Flood variables that depend on a further switch.
IF ( i_river_vn == rivers_camaflood .AND. l_sea_level ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( mean_sea_level_grid(nx_size, ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! RFM variables.
IF ( i_river_vn == rivers_rfm ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%rivers_dra(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! TRIP variables.
IF ( i_river_vn == rivers_trip ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%rivers_seq(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! Explicit water transfer variables.
IF ( l_water_transfers ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%transfers_dir(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( rivers_data%transfers_seq(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! River coupling variables.
IF ( l_outflow_per_river ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%rivers_outflow_number(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! River storage.
IF ( l_init_storage ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( rivers_data%rivers_storage(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

! Reservoir 2D ancillary variables.
IF ( l_reservoirs ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( res_capacity_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_catch_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_year_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_critical_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_flood_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_emergency_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_normal_release_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( res_flood_release_grid(nx_size,ny_size), STAT = ERROR )
! Minor reservoir 2D ancillary variables.
IF ( l_minor_reservoirs ) THEN
  nx_size = nx_rivers
  ny_size = ny_rivers
ELSE
  nx_size = 1
  ny_size = 1
END IF
ALLOCATE( minor_res_capacity_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR
ALLOCATE( minor_res_frac_grid(nx_size,ny_size), STAT = ERROR )
error_sum = error_sum + ERROR

IF ( error_sum /= 0 ) THEN
  CALL log_fatal( RoutineName, "Error allocating for rivers arrays." )
END IF

! Initialise to missing data.
grid_riv_pt_number(:,:)                = imdi
nextx_grid(:,:)                        = imdi
nexty_grid(:,:)                        = imdi
river_mask(:,:)                        = imdi
rivers_data%rivers_lat2d(:,:)          = rmdi
rivers_data%rivers_lon2d(:,:)          = rmdi
rivers_data%global_land_index(:)       = imdi
rivers_data%rivers_dir(:,:)            = rmdi
direction_grid(:,:)                    = imdi
river_nextx_grid(:,:)                  = rmdi
river_nexty_grid(:,:)                  = rmdi
channel_depth_grid(:,:)                = rmdi
channel_width_grid(:,:)                = rmdi
river_distance_grid(:,:)               = rmdi
river_elevation_grid(:,:)              = rmdi
river_length_grid(:,:)                 = rmdi
river_manning_grid(:,:)                = rmdi
rivers_data%rivers_dra(:,:)            = rmdi
rivers_data%rivers_seq(:,:)            = rmdi
rivers_data%rivers_outflow_number(:,:) = rmdi
rivers_data%rivers_storage(:,:)        = rmdi
rivers_data%land_fraction_2d(:,:)      = rmdi
rivers_data%transfers_dir(:,:)         = rmdi
rivers_data%transfers_seq(:,:)         = rmdi
res_capacity_grid(:,:)        = rmdi
res_catch_grid(:,:)           = rmdi
res_year_grid(:,:)            = rmdi
res_critical_grid(:,:)        = rmdi
res_flood_grid(:,:)           = rmdi
res_emergency_grid(:,:)       = rmdi
res_normal_release_grid(:,:)  = rmdi
res_flood_release_grid(:,:)   = rmdi
minor_res_capacity_grid(:,:)  = rmdi
minor_res_frac_grid(:,:)  = rmdi

! Associate pointers
rivers%rivers_dir        => rivers_data%rivers_dir
rivers%rivers_lat2d      => rivers_data%rivers_lat2d
rivers%rivers_lon2d      => rivers_data%rivers_lon2d
rivers%global_land_index => rivers_data%global_land_index
rivers%rivers_dra        => rivers_data%rivers_dra
rivers%rivers_seq        => rivers_data%rivers_seq
rivers%rivers_outflow_number => rivers_data%rivers_outflow_number
rivers%rivers_storage    => rivers_data%rivers_storage
rivers%land_fraction_2d  => rivers_data%land_fraction_2d
rivers%transfers_dir     => rivers_data%transfers_dir
rivers%transfers_seq     => rivers_data%transfers_seq

RETURN
END SUBROUTINE allocate_river_vars_grid

!##############################################################################

SUBROUTINE allocate_rivers_vars_rp( np_rivers, rivers, rivers_data )

!------------------------------------------------------------------------------
! Description:
!   Allocate river point variables, initialise, and associate pointers.
!   Also allocates related variables on land points.
!------------------------------------------------------------------------------

USE ancil_info, ONLY: land_pts

#if defined(UM_JULES)
USE atm_land_sea_mask, ONLY: global_land_pts => atmos_number_of_landpts
#else
USE model_grid_mod, ONLY: global_land_pts
#endif

USE jules_model_environment_mod, ONLY: l_oasis_rivers

USE jules_rivers_mod, ONLY: i_river_vn, l_sea_level, l_vary_sea_level,         &
                            rivers_camaflood, rivers_data_type, rivers_rfm,    &
                            rivers_trip, rivers_type, l_outflow_per_river,     &
                            l_reservoirs, l_minor_reservoirs

USE jules_water_resources_mod, ONLY: l_water_resources, l_water_transfers

USE missing_data_mod, ONLY: imdi, rmdi

USE parallel_mod, ONLY: is_master_task

IMPLICIT NONE

!------------------------------------------------------------------------------
! Scalar arguments with INTENT(IN)
!------------------------------------------------------------------------------
INTEGER, INTENT(IN) ::                                                         &
  np_rivers
    ! Number of river points.

!------------------------------------------------------------------------------
! Arguments with INTENT(IN OUT)
!------------------------------------------------------------------------------
TYPE(rivers_type), INTENT(IN OUT) :: rivers
TYPE(rivers_data_type), INTENT(IN OUT), TARGET :: rivers_data

CHARACTER(LEN=*), PARAMETER :: RoutineName = 'ALLOCATE_RIVERS_VARS_RP'

!------------------------------------------------------------------------------
! Local scalar variables.
!------------------------------------------------------------------------------
INTEGER ::                                                                     &
  ERROR, error_sum,                                                            &
    ! Error flags.
  np_global_land_tmp,                                                          &
    ! Number of global land points (across all tasks) to allocate for.
  np_land_tmp,                                                                 &
    ! Number of land points to allocate for.
  np_rivers_tmp
    ! Number of river points to allocate for.

!end of header
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! As river routing is performed on the master task, we only allocate arrays at
! full size on that task, and only if the run configuration requires it.
!------------------------------------------------------------------------------

!------------------------------------------------------------------------------
! Allocate variables that are required by all configurations.
!------------------------------------------------------------------------------
IF ( is_master_task() ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! Ancillaries and related fields.
ALLOCATE(rivers_data%rivers_boxareas_rp(np_rivers_tmp),  STAT = ERROR)
error_sum = ERROR
ALLOCATE(rivers_data%rivers_index_rp(np_rivers_tmp),     STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_lat_rp(np_rivers_tmp),       STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_lon_rp(np_rivers_tmp),       STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_next_rp(np_rivers_tmp),      STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_x_coord_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_y_coord_rp(np_rivers_tmp),   STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%land_fraction_rp(np_rivers),        STAT = ERROR)
error_sum = error_sum + ERROR

! Fluxes.
ALLOCATE(rivers_data%rflow_rp(np_rivers_tmp),            STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%rivers_outflow_rp(np_rivers),       STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%inland_outflow_rp(np_rivers),       STAT = ERROR)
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
IF ( i_river_vn == rivers_camaflood .AND. is_master_task() ) THEN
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
     .AND. is_master_task() ) THEN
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
     .AND. is_master_task() ) THEN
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
IF ( i_river_vn == rivers_camaflood .AND. is_master_task() ) THEN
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
IF ( i_river_vn == rivers_rfm .AND. is_master_task() ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF

! RFM ancillaries and related fields.
! Note: rfm_flowobs1_rp is not used by standalone JULES - but is left here
!       for now.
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
IF ( i_river_vn == rivers_trip .AND. is_master_task() ) THEN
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
! Allocate explicit water transfer variables (routed with TRIP).
!------------------------------------------------------------------------------
IF ( l_water_transfers .AND. is_master_task() ) THEN
  ! Full size.
  np_rivers_tmp = np_rivers
ELSE
  ! Minimum size.
  np_rivers_tmp = 1
END IF
ALLOCATE(rivers_data%transfers_next_rp(np_rivers_tmp),    STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%transfers_seq_rp(np_rivers_tmp),     STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%transfers_sto_rp(np_rivers_tmp),     STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%transfers_flow_rp(np_rivers_tmp),    STAT = ERROR)
error_sum = error_sum + ERROR
ALLOCATE(rivers_data%transfers_outflow_rp(np_rivers_tmp), STAT = ERROR)
error_sum = error_sum + ERROR

!------------------------------------------------------------------------------
! Allocate River coupling variables.
!------------------------------------------------------------------------------
IF ( l_oasis_rivers .AND. is_master_task() ) THEN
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

IF ( l_outflow_per_river .AND. is_master_task() ) THEN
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
IF ( l_reservoirs .AND. is_master_task() ) THEN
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
IF ( l_minor_reservoirs .AND. is_master_task() ) THEN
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
IF ( l_water_resources .AND. is_master_task() ) THEN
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

! Coupling inflow to the explicit water transfer network.
IF ( l_water_resources .AND. l_water_transfers .AND. is_master_task() ) THEN
  ! Full size.
  np_global_land_tmp = global_land_pts
ELSE
  ! Minimum size.
  np_global_land_tmp = 1
END IF
ALLOCATE( rivers_data%tot_transfers_inflow_global(np_global_land_tmp),         &
                                                              STAT = ERROR )
error_sum = error_sum + ERROR

IF ( error_sum /= 0 ) THEN
  CALL log_fatal( RoutineName, "Error allocating for routing point arrays." )
END IF

!------------------------------------------------------------------------------
! Initialise array values to missing values, except fluxes can be zero to
! preserve existing results.
!------------------------------------------------------------------------------
! Ancillaries etc.
rivers_data%rivers_boxareas_rp(:) = rmdi
rivers_data%rivers_index_rp(:)   = imdi
rivers_data%rivers_lat_rp(:)     = rmdi
rivers_data%rivers_lon_rp(:)     = rmdi
rivers_data%rivers_next_rp(:)    = imdi
rivers_data%rivers_x_coord_rp(:) = rmdi
rivers_data%rivers_y_coord_rp(:) = rmdi
rivers_data%land_fraction_rp(:)  = 1.0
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

! Initialise water transfer array values.
rivers_data%transfers_next_rp(:)    = imdi
rivers_data%transfers_seq_rp(:)     = 0
rivers_data%transfers_sto_rp(:)     = 0.0
rivers_data%transfers_flow_rp(:)    = 0.0
rivers_data%transfers_outflow_rp(:) = 0.0

! Initialise coupling variables.
rivers_data%rivers_outflow_number_rp(:) = imdi
rivers_data%sub_surf_roff_rp(:) = 0.0
rivers_data%surf_roff_rp(:)     = 0.0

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
rivers_data%tot_transfers_inflow_global(:)     = rmdi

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

! Associate pointers for water transfer variables.
rivers%transfers_next_rp    => rivers_data%transfers_next_rp
rivers%transfers_seq_rp     => rivers_data%transfers_seq_rp
rivers%transfers_sto_rp     => rivers_data%transfers_sto_rp
rivers%transfers_flow_rp    => rivers_data%transfers_flow_rp
rivers%transfers_outflow_rp => rivers_data%transfers_outflow_rp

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
rivers%tot_transfers_inflow_global                                             &
                               => rivers_data%tot_transfers_inflow_global

RETURN
END SUBROUTINE allocate_rivers_vars_rp

!##############################################################################

SUBROUTINE deallocate_river_props( )

!------------------------------------------------------------------------------
! Description:
!   Deallocate river variables that are not needed any further.
!------------------------------------------------------------------------------

USE jules_rivers_mod, ONLY:                                                    &
  channel_depth_grid, channel_width_grid, minor_res_capacity_grid,             &
  minor_res_frac_grid, river_distance_grid, river_elevation_grid,              &
  river_length_grid, river_manning_grid, river_nextx_grid, river_nexty_grid,   &
  res_capacity_grid, res_catch_grid, res_year_grid,                            &
  res_critical_grid, res_flood_grid, res_emergency_grid,                       &
  res_normal_release_grid, res_flood_release_grid


IMPLICIT NONE

!------------------------------------------------------------------------------
! Variables that are only allocated in some configurations and/or on master
!  task - hence first check if allocated.
!------------------------------------------------------------------------------
IF ( ALLOCATED(direction_grid) ) THEN
  DEALLOCATE( direction_grid )
END IF

IF ( ALLOCATED(grid_riv_pt_number) ) THEN
  DEALLOCATE( grid_riv_pt_number )
END IF

IF ( ALLOCATED(nextx_grid) ) THEN
  DEALLOCATE( nextx_grid )
END IF

IF ( ALLOCATED(nexty_grid) ) THEN
  DEALLOCATE( nexty_grid )
END IF

IF ( ALLOCATED(river_mask) ) THEN
  DEALLOCATE( river_mask )
END IF

IF ( ALLOCATED(river_nextx_grid) ) THEN
  DEALLOCATE( river_nextx_grid )
END IF

IF ( ALLOCATED(river_nexty_grid) ) THEN
  DEALLOCATE( river_nexty_grid )
END IF

! CaMa-Flood variables.
IF ( ALLOCATED( channel_depth_grid ) ) THEN
  DEALLOCATE( channel_depth_grid )
END IF

IF ( ALLOCATED( channel_width_grid ) ) THEN
  DEALLOCATE( channel_width_grid )
END IF

IF ( ALLOCATED( river_distance_grid ) ) THEN
  DEALLOCATE( river_distance_grid )
END IF

IF ( ALLOCATED( river_elevation_grid ) ) THEN
  DEALLOCATE( river_elevation_grid )
END IF

IF ( ALLOCATED( river_length_grid ) ) THEN
  DEALLOCATE( river_length_grid )
END IF

IF ( ALLOCATED( river_manning_grid ) ) THEN
  DEALLOCATE( river_manning_grid )
END IF

! Reservoir variables.
IF ( ALLOCATED( res_capacity_grid ) ) THEN
  DEALLOCATE( res_capacity_grid )
END IF
IF ( ALLOCATED( res_catch_grid ) ) THEN
  DEALLOCATE( res_catch_grid )
END IF
IF ( ALLOCATED( res_year_grid ) ) THEN
  DEALLOCATE( res_year_grid )
END IF
IF ( ALLOCATED( res_critical_grid ) ) THEN
  DEALLOCATE( res_critical_grid )
END IF
IF ( ALLOCATED( res_flood_grid ) ) THEN
  DEALLOCATE( res_flood_grid )
END IF
IF ( ALLOCATED( res_emergency_grid ) ) THEN
  DEALLOCATE( res_emergency_grid )
END IF
IF ( ALLOCATED( res_normal_release_grid ) ) THEN
  DEALLOCATE( res_normal_release_grid )
END IF
IF ( ALLOCATED( res_flood_release_grid ) ) THEN
  DEALLOCATE( res_flood_release_grid )
END IF

! Minor reservoir variables.
IF ( ALLOCATED( minor_res_capacity_grid ) ) THEN
  DEALLOCATE( minor_res_capacity_grid )
END IF

IF ( ALLOCATED( minor_res_frac_grid ) ) THEN
  DEALLOCATE( minor_res_frac_grid )
END IF

RETURN
END SUBROUTINE deallocate_river_props

!##############################################################################

END MODULE jules_rivers_props_mod
#endif