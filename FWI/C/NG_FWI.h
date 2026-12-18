/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/


/*
Functions to run hourly FWI, see NG_FWI_main.c for the main script.
*/


/*** Include guard ***********************************************************/

#ifndef _NG_FWI_H
#define _NG_FWI_H


/*** Variable definitions ****************************************************/

// Only change these if you know what you are doing, or reach out to the CFS
// Fire Danger Group for info (firedanger-dangerincendie@nrcan-rncan.gc.ca).
// Default startup moisture code values.
static const double FFMC_DEFAULT = 85.0;
static const double DMC_DEFAULT = 6.0;
static const double DC_DEFAULT = 15.0;
static const double PMC_DEFAULT = 10.0;
// Canopy intercept.
// Consecutive hours of no precipitation to reset canopy_drying.
static const double CANOPY_DRYING_LIMIT = 5.0;
static const double PREC_MIN_FFMC = 0.5;
static const double PREC_MIN_DMC = 1.5;
static const double PREC_MIN_DC = 2.8;
// Drying variables
static const double DMC_DRY_RATE = 2.22e-4;
static const double DC_DRY_RATE = 0.015;
static const double DMC_OFFSET_TEMP = 0.0;
static const double DC_OFFSET_TEMP = 0.0;
static const double DRYING_DAY_ZA = 90.833;  // Zenith angle [°].
// Default grassland fuel load used when it is not provided as input [kg/m^2].
static const double DEFAULT_GRASS_FUEL_LOAD = 0.35;
// Start of grassland fuels green-up curve (default March 12th). Python and R
// versions define these as default function parameters in grassland_curing().
static const int MON_GREEN_UP = 3;
static const int DAY_GREEN_UP = 12;
// Transition from matted to standing grassland fuels (default July 1st). Use
// S_HEMISPHERE = 1 if typical transition date is the year after start of data.
static const bool GRASS_TRANSITION = true;  // Default True to start matted.
static const int MON_STANDING = 7;
static const int DAY_STANDING = 1;
static const int S_HEMISPHERE = 0;


/*** Forward declarations ****************************************************/

/**
 * Calculate effective precipitation for a specific moisture code with default
 * (threshold, subtract, rate) for: FFMC (0.5, 0.5, 1), DMC (1.5, 1.27, 0.92),
 * DC (2.8, 1.27, 0.83), GFMC (0, 0, 1) (no intercept), and PMC (1, 0, 1)
 * 
 * @param    prec         Hourly precipitation [mm]
 * @param    prec_sum0    Previous cumulative precipitation [mm]
 * @param    threshold    Canopy intercept threshold [mm]
 * @param    subtract     Canopy intercept reduction [mm]
 * @param    rate         Canopy intercept precipitation scaling
 * @return                Moisture code specific effective precipitation [mm]
 */
double prec_effective(double prec, double prec_sum0, double threshold,
                      double subtract, double rate);

/**
 * Calculate the amount of drying done to the canopy this timestep
 * (doesn't account for sub-hourly timesteps)
 * 
 * @return    1 drying unit every hour
 */
double drying_units();

/**
 * Determine if the canopy is dry enough to reset cumulative precipitation
 * 
 * @param    prec         Precipitation [mm]
 * @param    canopy       Array of: prec_sum0, canopy_drying
 */
void canopy_intercept(double prec, double *canopy);

/**
 * Convert Fine Fuel Moisture Code (FFMC) to fine fuel moisture content [%]
 *
 * @param    ffmc    FFMC
 * @return           Fine fuel moisture content [%]
 */
double ffmc_to_mcffmc(double mcffmc);

/**
 * Convert fine fuel moisture content [%] to FFMC
 *
 * @param    mcffmc    Fine fuel moisture content [%]
 * @return             FFMC
 */
double mcffmc_to_ffmc(double ffmc);

/**
 * Convert Duff Moisture Code (DMC) to duff moisture content [%]
 * 
 * @param    dmc    DMC
 * @return          Duff moisture content [%]
 */
double dmc_to_mcdmc(double dmc);

/**
 * Convert duff moisture content [%] to DMC
 * 
 * @param    mcdmc    Duff moisture content [%]
 * @return            DMC
 */
double mcdmc_to_dmc(double mcdmc);

/**
 * Convert Drought Code (DC) to DC moisture content [%]
 * 
 * @param    dc    DC
 * @return         DC moisture content [%]
 */
double dc_to_mcdc(double dc);

/**
 * Convert DC moisture content [%] to DC
 * 
 * @param    mcdc    DC moisture content [%]
 * @return           DC
 */
double mcdc_to_dc(double mcdc);

/**
 * Calculate hourly fine fuel moisture content [%]
 *
 * @param    mc0          Previous fine fuel moisture content [%]
 * @param    temp         Temperature [°C]
 * @param    rh           Relative humidity [%]
 * @param    ws           Wind speed at 10 m [km/h]
 * @param    prec         Precipitation [mm]
 * @param    prec_sum0    Previous cumulative prec this rain event [mm]
 * @param    delta_t      Duration of timestep [h] (default 1)
 * @return                Fine fuel moisture content [%]
 */
double fine_fuel_moisture_code(double mc0, double temp, double rh, double ws,
                               double prec, double prec_sum0, double delta_t);

// Alias for fine_fuel_moisture_code().
#define hourly_fine_fuel_moisture fine_fuel_moisture_code

/**
 * Calculate hourly duff moisture content [%]
 * 
 * @param    mc0          Previous duff moisture content [%]
 * @param    hr           Time of day [h]
 * @param    temp         Temperature [°C]
 * @param    rh           Relative humidity [%]
 * @param    prec         Precipitation [mm]
 * @param    sr           Sunrise [h]
 * @param    ss           Sunset [h]
 * @param    prec_sum0    Previous cumulative prec this rain event [mm]
 * @param    delta_t      Duration of timestep [h] (default 1.0)
 * @return                Duff moisture content [%]
 */
double duff_moisture_code(double mc0, double hr, double temp, double rh,
                          double prec, double sr, double ss,
                          double prec_sum0, double delta_t);

/**
 * Calculate hourly DC moisture content [%]
 * 
 * @param    mc0          Previous DC moisture content [%]
 * @param    hr           Time of day [h]
 * @param    temp         Temperature [°C]
 * @param    prec         Precipitation [mm]
 * @param    sr           Sunrise [h]
 * @param    ss           Sunset [h]
 * @param    prec_sum0    Previous cumulative prec this rain event [mm]
 * @param    delta_t      Duration of timestep [h] (default 1.0)
 * @return                DC moisture content (%)
 */
double drought_code(double mc0, double hr, double temp, double prec, double sr,
                    double ss, double prec_sum0, double delta_t);

/**
 * Calculate hourly Initial Spread Index (ISI)
 *
 * @param    ffmc    FFMC
 * @param    ws      Wind speed at 10 m [km/h]
 * @return           ISI
 */
double initial_spread_index(double ffmc, double ws);

/**
 * Calculate hourly Build-up Index (BUI)
 *
 * @param    dmc    DMC
 * @param    dc     DC
 * @return          BUI
 */
double buildup_index(double dmc, double dc);

/**
 * Calculate hourly Fire Weather Index (FWI)
 *
 * @param    isi    ISI
 * @param    bui    BUI
 * @return          FWI
 */
double fire_weather_index(double isi, double bui);

/**
 * Calculate hourly Daily Severity Rating (DSR)
 * 
 * @param    fwi    FWI
 * @return          DSR
 */
double daily_severity_rating(double fwi);

/**
 * Calculate hourly grassland fuel moisture content [%]
 *
 * @param    mc0         Previous grassland fuel moisture content [%]
 * @param    temp        Temperature [°C]
 * @param    rh          Relative humidity [%]
 * @param    ws          Wind speed at 10 m [km/h]
 * @param    prec        Precipitation [mm]
 * @param    solrad      Solar radiation [kW/m^2]
 * @param    gfl         Grassland fuel load [kg/m^2]
 * @param    standing    Standing grassland fuel adjustments or not
 * @param    delta_t     Duration of timestep [h] (default 1.0)
 * @return               Grassland fuel moisture content [%]
 */
double grassland_fuel_moisture_code(double mc0, double temp, double rh,
                                    double ws, double prec, double solrad,
                                    double gfl, bool standing, double delta_t);

// Aliases for grassland_fuel_moisture_code().
#define hourly_grass_fuel_moisture grassland_fuel_moisture_code
#define grass_fuel_moisture_code grassland_fuel_moisture_code

/**
 * Calculate the curing factor from grassland curing [%]
 * From Cruz et al. (2015), also in Australian CSIRO Grassland model
 * 
 * @param    cur    Grassland fuel curing (inverse of greenness) [%]
 * @return          Grassland curing factor
 */
double grassland_curing_factor(double cur);

// Aliases for grassland_curing_factor().
#define curing_factor grassland_curing_factor
#define grass_curing_factor grassland_curing_factor

/**
 * Convert grassland fuel moisture content [%] to
 * Grassland Fuel Moisture Code (GFMC)
 * 
 * @param    mc     Grassland fuel moisture content [%]
 * @param    ws     Wind speed at 10 m [km/h]
 * @param    cur    Grassland curing [%]
 * @return          GFMC
 */
double mcgfmc_to_gfmc(double mc, double ws, double cur);

/**
 * Calculate hourly Grassland Spread Index (GSI)
 *
 * @param    mcgfmc      Grassland fuel moisture content [%]
 * @param    ws          Hourly wind speed [km/h]
 * @param    cur         Grassland fuel curing [%]
 * @param    standing    Whether grassland fuels are standing
 * @return               GSI
 */
double grassland_spread_index(double mcgfmc, double ws, double cur,
                              bool standing);

// Alias for grassland_spread_index().
#define grass_spread_index grassland_spread_index

/**
 * Calculate hourly Grassland Fire Weather Index (GFWI)
 *
 * @param    gsi    GSI
 * @param    gfl    Grassland fuel load [kg/m^2]
 * @return          GFWI
 */
double grassland_fire_weather_index(double gsi, double gfl);

// Alias for grassland_fire_weather_index().
#define grass_fire_weather_index grassland_fire_weather_index

/**
 * Calculate hourly Peatland Moisture Code (PMC)
 * Note: PMC is calculated directly without input/output of a moisture content.
 * 
 * @param    pmc0         Previous PMC
 * @param    temp         Temperature [°C]
 * @param    prec         Hourly precipitation [mm]
 * @param    solrad       Solar radiation [kW/m^2]
 * @param    prec_sum0    Previous cumulative prec this rain event [mm]
 * @return                PMC
 */
double peatland_moisture_code(double pmc0, double temp, double prec,
                              double solrad, double prec_sum0);

// Alias for peatland_moisture_code().
#define peat_moisture_code peatland_moisture_code

// /**
//  * Calculate hourly Peatland Spead Index (PSI)
//  * 
//  * @param    pmc    PMC
//  * @param    isi    ISI
//  * @return          PSI
//  */
// double peatland_spread_index(double pmc, double isi);

// // Alias for peatland_spread_index().
// #define peat_spread_index = peatland_spread_index

#endif
