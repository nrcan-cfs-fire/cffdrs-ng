# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.


# Compute hourly FWI indices for an input hourly weather stream.


### Import packages ###########################################################

from math import exp, log, pow, sqrt
import argparse
import datetime
import pandas as pd
import util


### Variable Definitions ######################################################

# Only change these if you know what you are doing, or reach out to the CFS
# Fire Danger Group for info (firedanger-dangerincendie@nrcan-rncan.gc.ca).
# Default startup moisture code values.
FFMC_DEFAULT = 85
DMC_DEFAULT = 6
DC_DEFAULT = 15
PMC_DEFAULT = 10
# Canopy intercept.
CANOPY_DRYING_LIMIT = 5  # Consecutive hours of no prec to reset canopy_drying.
PREC_MIN_FFMC = 0.5
PREC_MIN_DMC = 1.5
PREC_MIN_DC = 2.8
# Drying variables.
DMC_DRY_RATE = 2.22e-4
DC_DRY_RATE = 0.015
DMC_OFFSET_TEMP = 0
DC_OFFSET_TEMP = 0
DRYING_DAY_ZA = 90.833  # Zenith angle [°].
# Default grassland fuel load used when it is not provided as input [kg/m^2].
DEFAULT_GRASS_FUEL_LOAD = 0.35
# Transition from matted to standing grassland fuels (default July 1st). Use
# S_HEMISPHERE = 1 if typical transition date is the year after start of data.
GRASS_TRANSITION = True  # Default True, False for GFMC to always be standing.
MON_STANDING = 7
DAY_STANDING = 1
S_HEMISPHERE = 0
# Whether to split input data by year (default False).
# If True, each station in data needs to be sequential (one continuous run).
CONTINUOUS_MULTIYEAR = False  # Default False, True to not split by year.
# Whether to output columns detailing every calculation step.
DEBUG = False


### Functions #################################################################

##
# Calculate effective precipitation for a specific moisture code with default
# (threshold, subtract, rate) for: FFMC (0.5, 0.5, 1), DMC (1.5, 1.27, 0.92),
# DC (2.8, 1.27, 0.83), GFMC (0, 0, 1) (no intercept), and PMC (1, 0, 1)
#
# @param    prec         Hourly precipitation [mm]
# @param    prec_sum0    Previous cumulative precipitation [mm]
# @param    threshold    Canopy intercept threshold [mm]
# @param    subtract     Canopy intercept reduction [mm]
# @param    rate         Canopy intercept precipitation scaling
# @return                Moisture code specific effective precipitation [mm]
def prec_effective(prec, prec_sum0, threshold, subtract, rate):
    if round(prec + prec_sum0, 1) <= threshold:
        # Not enough rain to saturate canopy.
        return 0
    elif round(prec_sum0, 1) > threshold:
        # Already saturated canopy previously.
        return prec * rate
    else:
        # Canopy just saturated this timestep, apply intercept.
        return (prec_sum0+prec)*rate - subtract

##
# Calculate the amount of drying done to the canopy this timestep
# (doesn't account for sub-hourly timesteps)
#
# @return    1 drying unit every hour
def drying_units():
    # Possible factors might include: temp, rh, ws, rain, solrad.
    return 1

##
# Determine if the canopy is dry enough to reset cumulative precipitation
#
# @param    prec         Precipitation [mm]
# @param    prec_sum0    Previous cumulative precipitation [mm]
# @param    drying       Canopy drying
# @return                Updated dictionary of canopy variables
def canopy_intercept(prec, prec_sum0, drying):
    if round(prec, 1) > 0 or prec_sum0 == 0:  # If raining.
        drying = 0
    else:
        drying += drying_units()
        if drying >= CANOPY_DRYING_LIMIT:  # If dry.
            prec_sum0 = 0
            drying = 0
    return prec_sum0, drying

##
# Convert Fine Fuel Moisture Code (FFMC) to fine fuel moisture content [%]
#
# @param    ffmc    FFMC
# @return           Fine fuel moisture content [%]
def ffmc_to_mcffmc(ffmc):
    return (14875/101) * (101-ffmc) / (59.5+ffmc)

##
# Convert fine fuel moisture content [%] to FFMC
#
# @param    mcffmc    Fine fuel moisture content [%]
# @return             FFMC
def mcffmc_to_ffmc(mcffmc):
    return 59.5 * (250-mcffmc) / ((14875/101)+mcffmc)

##
# Convert Duff Moisture Code (DMC) to duff moisture content [%]
#
# @param    dmc    DMC
# @return          Duff moisture content [%]
def dmc_to_mcdmc(dmc):
   return (280/exp(dmc/43.43)) + 20

##
# Convert duff moisture content [%] to DMC
#
# @param    mcdmc    Duff moisture content [%]
# @return            DMC
def mcdmc_to_dmc(mcdmc):
   return 43.43 * log(280/(mcdmc-20))

##
# Convert Drought Code (DC) to DC moisture content [%]
#
# @param    dc    DC
# @return         DC moisture content [%]
def dc_to_mcdc(dc):
   return 400 * exp(-dc/400)

##
# Convert DC moisture content [%] to DC
#
# @param    mcdc    DC moisture content [%]
# @return           DC
def mcdc_to_dc(mcdc):
   return 400 * log(400/mcdc)

##
# Calculate hourly fine fuel moisture content [%]
#
# @param    mc0          Previous fine fuel moisture content [%]
# @param    temp         Temperature [°C]
# @param    rh           Relative humidity [%]
# @param    ws           Wind speed at 10 m [km/h]
# @param    prec         Precipitation [mm]
# @param    prec_sum0    Previous cumulative precipitation this rain event [mm]
# @param    delta_t      Duration of timestep [h] (default 1)
# @return                Tuple of: Fine fuel moisture content [%],
#                            FFMC effective prec [mm], mc after wetting [%],
#                            equilibrium mc by wetting [%],
#                            equilibrium mc by drying [%],
#                            log drying/wetting rate [1/h]
def fine_fuel_moisture_code(
    mc0,
    temp,
    rh,
    ws,
    prec,
    prec_sum0,
    delta_t = 1
):
    ### Calculate effective precipitation ###
    # Default FFMC: threshold = 0.5, subtract = 0.5, and rate = 1.
    prec_ffmc = prec_effective(prec, prec_sum0, PREC_MIN_FFMC, 0.5, 1)
    ### Calculate wetting phase ###
    if prec_ffmc > 0:
        var0 = prec_ffmc * exp(-100/(251-mc0)) * (1-exp(-6.93/prec_ffmc))
        mcr = mc0 + 42.5*var0
        if mc0 > 150:
            mcr += 1.5e-3 * pow(mc0-150, 2) * sqrt(prec_ffmc)
        # Cap fine fuel moisture content at 250%.
        mcr = min(mcr, 250)
    else:
        mcr = mc0
    ### Calculate atmospheric phase (drying or wetting) ###
    e_1 = 0.18 * (21.1-temp) * (1-exp(-0.115*rh))
    e_w = 0.618*pow(rh, 0.753) + 10*exp((rh-100)/10) + e_1
    e_d = 0.942*pow(rh, 0.679) + 11*exp((rh-100)/10) + e_1
    if mcr < e_w:  # Moisture content below equilibrium, wet by adsorption.
        eta = (100-rh) / 100
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8))
        k = 0.1158 * exp(0.0365*temp) * k0
        mc = e_w + (mcr-e_w)*pow(10, -delta_t*k)
    elif mcr <= e_d:  # MC at equilibrium, no change after precipitation.
        k = None
        mc = mcr
    else:  # MC above equilibrium, dry by evaporation.
        eta = rh / 100
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8))
        k = 0.1158 * exp(0.0365*temp) * k0
        mc = e_d + (mcr-e_d)*pow(10, -delta_t*k)
    return mc, prec_ffmc, mcr, e_w, e_d, k

# Alias for fine_fuel_moisture_code().
hourly_fine_fuel_moisture = fine_fuel_moisture_code

##
# Calculate hourly duff moisture content [%]
#
# @param    mc0          Previous duff moisture content [%]
# @param    hr           Time of day [h]
# @param    temp         Temperature [°C]
# @param    rh           Relative humidity [%]
# @param    prec         Precipitation [mm]
# @param    sr           Sunrise [h]
# @param    ss           Sunset [h]
# @param    prec_sum0    Previous cumulative precipitation this rain event [mm]
# @param    delta_t      Duration of timestep [h] (default 1)
# @return                Tuple of: Duff moisture content [%],
#                            DMC effective prec [mm], DMC b parameter,
#                            mc after wetting [%],
#                            log drying/wetting rate [1/h]
def duff_moisture_code(
    mc0,
    hr,
    temp,
    rh,
    prec,
    sr,
    ss,
    prec_sum0,
    delta_t = 1
):
    ### Calculate effective precipitation ###
    # Default DMC: threshold = 1.5, subtract = 1.27, and rate = 0.92.
    prec_dmc = prec_effective(prec, prec_sum0, PREC_MIN_DMC, 1.27, 0.92)
    ### Calculate wetting phase ###
    dmc0 = mcdmc_to_dmc(mc0)
    if dmc0 <= 33:
        b = 100 / (0.3*dmc0+0.5)
    elif dmc0 <= 65:
        b = -1.3*log(dmc0) + 14
    else:
        b = 6.2*log(dmc0) - 17.2
    mcr = mc0 + (1e3*prec_dmc)/(b*prec_dmc+48.77)
    # Cap duff moisture content after wetting at 300%.
    mcr = min(mcr, 300)
    ### Calculate drying phase ###
    # Since sunset can be > 24, check hr + 24 (ignoring change between days).
    if (sr <= hr <= ss or (hr < 6 and sr <= hr + 24 <= ss)):  # Daytime.
        if temp <= 0:
            k = 0
        else:
            k = DMC_DRY_RATE * (temp+DMC_OFFSET_TEMP) * (100-rh) / 43.43
        mc = (mcr-20)*exp(-delta_t*k) + 20
    else:  # Nighttime.
        k = None
        mc = mcr
    mc = min(mc, 300)
    return mc, prec_dmc, b, mcr, k

##
# Calculate hourly DC moisture content [%]
#
# @param    mc0          Previous DC moisture content [%]
# @param    hr           Time of day [h]
# @param    temp         Temperature [°C]
# @param    prec         Precipitation [mm]
# @param    sr           Sunrise [h]
# @param    ss           Sunset [h]
# @param    prec_sum0    Previous cumulative precipitation this rain event [mm]
# @param    delta_t      Duration of timestep [h] (default 1)
# @return                Tuple of: DC moisture content [%],
#                            DC effective prec [mm], mc after wetting [%],
#                            DC log drying/wetting rate [1/h]
def drought_code(
    mc0,
    hr,
    temp,
    prec,
    sr,
    ss,
    prec_sum0,
    delta_t = 1
):
    ### Calculate effective precipitation ###
    # Default DC: threshold = 2.8, subtract = 1.27, and rate = 0.83.
    prec_dc = prec_effective(prec, prec_sum0, PREC_MIN_DC, 1.27, 0.83)
    ### Calculate wetting phase ###
    mcr = mc0 + 3.937*prec_dc/2
    # Cap DC moisture content after wetting at 400%.
    mcr = min(mcr, 400)
    ### Calculate drying phase ###
    # Since sunset can be > 24, check hr + 24 (ignoring change between days).
    if (sr <= hr <= ss or (hr < 6 and sr <= hr + 24 <= ss)):  # Daytime.
        if temp <= 0:
            pe = 0
        else:
            pe = DC_DRY_RATE*(temp+DC_OFFSET_TEMP) + 3/16
        k = pe / 400
        mc = mcr * exp(-delta_t*k)
    else:  # Nighttime.
        k = None
        mc = mcr
    return mc, prec_dc, mcr, k

##
# Calculate hourly Initial Spread Index (ISI)
#
# @param    ffmc    FFMC
# @param    ws      Wind speed at 10 m [km/h]
# @return           ISI
def initial_spread_index(ffmc, ws):
    mcffmc = ffmc_to_mcffmc(ffmc)
    # Wind effect.
    if ws < 40:
        f_w = exp(0.05039 * ws)
    else:
        f_w = 12 * (1-exp(-0.0818*(ws-28)))
    # Fine fuel moisture effect.
    f_f = 91.9 * exp(-0.1386*mcffmc) * ((pow(mcffmc, 5.31)/4.93e7)+1)
    isi = 0.208 * f_w * f_f
    return isi

##
# Calculate hourly Build-up Index (BUI)
#
# @param    dmc    DMC
# @param    dc     DC
# @return          BUI
def buildup_index(dmc, dc):
    if dmc == 0 and dc == 0:
        bui = 0
    elif dmc <= (0.4 * dc):
        bui = 0.8 * dc * dmc / (dmc+0.4*dc)
    else:
        bui = dmc - (1-0.8*dc/(dmc+0.4*dc))*(0.92+pow(0.0114*dmc, 1.7))
    # Make sure BUI is nonnegative.
    bui = max(bui, 0)
    return bui

##
# Calculate hourly Fire Weather Index (FWI)
#
# @param    isi    ISI
# @param    bui    BUI
# @return          FWI
def fire_weather_index(isi, bui):
    if bui <= 80:
        b = 0.1 * isi * (0.626*pow(bui, 0.809)+2)
    else:
        b = 100 * isi / (108.64/exp(0.023*bui)+25)
    if b <= 1:
        fwi = b
    else:
        fwi = exp(2.72 * pow(0.434*log(b), 0.647))
    return fwi

##
# Calculate hourly Daily Severity Rating (DSR)
#
# @param    fwi    FWI
# @return          DSR
def daily_severity_rating(fwi):
    return 0.0272 * pow(fwi, 1.77)

##
# Calculate hourly grassland fuel moisture content [%]
#
# @param    mc0         Previous grassland fuel moisture content [%]
# @param    temp        Temperature [°C]
# @param    rh          Relative humidity [%]
# @param    ws          Wind speed at 10 m [km/h]
# @param    prec        Precipitation [mm]
# @param    solrad      Solar radiation [kW/m^2]
# @param    gfl         Grassland fuel load [kg/m^2]
# @param    standing    Standing grassland fuel adjustments or not
# @param    delta_t     Duration of timestep [h] (default 1)
# @return               Tuple of: grassland fuel moisture content [%],
#                           mc after wetting [%], fuel temp [°C], fuel rh [%],
#                           equilibrium mc by wetting [%],
#                           equilibrium mc by drying [%],
#                           log drying/wetting rate [1/h]
def grassland_fuel_moisture_code(
    mc0,
    temp,
    rh,
    ws,
    prec,
    solrad,
    gfl,
    standing,
    delta_t = 1
):
    ### Adjust prec and solrad if grassland fuels are standing ###
    # From Echo Bay study, prec and solrad don't affect standing grass much.
    if standing:
        prec = 0.06 * prec
        solrad = 0
    ### Calculate wetting phase ###
    # No canopy intercept for GFMC, i.e. threshold = 0, subtract = 0, rate = 1.
    if prec <= 0:
        mcr = mc0
    else:
        mcr = mc0 + 100*prec/gfl
        # Cap grassland fuel moisture content after wetting at 250%.
        mcr = min(mcr, 250)
    ### Calculate atmospheric phase (drying or wetting) ###
    # Grassland fuel temp relationship is from CEVW.
    temp_g = temp + 17.9*solrad*exp(-0.034*ws)
    if temp_g <= temp:
        rh_g = rh
    else:
        rh_g = rh * pow(10, 7.5*(temp/(temp+237)-temp_g/(temp_g+237)))
    # Minimum relative humidity of grassland fuels is 2%.
    rh_g = max(rh_g, 2)
    e_1 = 0.27 * (26.7-temp_g) * (1-exp(-0.115*rh_g))
    e_w = 1.42*pow(rh_g, 0.512) + 12*exp((rh_g-100)/18) + e_1
    e_d = 1.62*pow(rh_g, 0.532) + 13.7*exp((rh_g-100)/13) + e_1
    if mcr < e_w:  # Moisture content below equilibrium, wet by adsorption.
        eta = (100-rh_g) / 100
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8))
        k = 0.389633 * k0 * exp(0.0365*temp_g)
        mc = e_w + (mcr-e_w)*pow(10, -delta_t*k)
    elif mcr <= e_d:  # MC at equilibrium, no change after precipitation.
        k = None
        mc = mcr
    else:  # MC above equilibrium, dry by evaporation.
        eta = rh_g / 100
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8))
        k = 0.389633 * k0 * exp(0.0365*temp_g)
        mc = e_d + (mcr-e_d)*pow(10, -delta_t*k)
    return mc, mcr, temp_g, rh_g, e_w, e_d, k

# Aliases for grassland_fuel_moisture_code().
hourly_grass_fuel_moisture = grassland_fuel_moisture_code
grass_fuel_moisture_code = grassland_fuel_moisture_code

##
# Calculate the curing factor from grassland curing [%]
# From Cruz et al. (2015), also in Australian CSIRO Grassland model
#
# @param    cur    Grassland fuel curing (inverse of greenness) [%]
# @return          Grassland curing factor
def grassland_curing_factor(cur):
    if cur < 20:
        f_cur = 0
    else:
        f_cur = 1.036 / (1+103.989*exp(-0.0996*(cur-20)))
    return f_cur

# Aliases for grassland_curing_factor().
curing_factor = grassland_curing_factor
grass_curing_factor = grassland_curing_factor

##
# Convert grassland fuel moisture content [%] to
# Grassland Fuel Moisture Code (GFMC)
#
# @param    mc     Grassland fuel moisture content [%]
# @param    ws     Wind speed at 10 m [km/h]
# @param    cur    Grassland curing [%]
# @return          GFMC
def mcgfmc_to_gfmc(mc, ws, cur):
    # Estimate 2 m open wind speed as 75% of 10 m open wind speed.
    ws_2m = 0.75 * ws
    # Calculate the probability of sustained flaming due to a small ember.
    c_mc = -0.11
    c_ws = 0.075
    intercept = 1.49
    p_sf0 = 1 / (1+exp(-(c_mc*mc+c_ws*ws_2m+intercept)))
    # Adjust the probability of sustained flaming with the curing factor.
    p_sf1 = grassland_curing_factor(cur) * p_sf0
    # Back-calculate an effective mc with the adjusted probability.
    mc_eff = -(1/c_mc) * (log((1-p_sf1)/p_sf1)+c_ws*ws_2m+intercept)
    # Cap effective grassland moisture content at 250%.
    mc_eff = min(mc_eff, 250)
    # Use the same FF scale as FFMC to convert effective mc to GFMC.
    return mcffmc_to_ffmc(mc_eff)

##
# Calculate hourly Grassland Spread Index (GSI)
#
# @param    mcgfmc      Grassland fuel moisture content [%]
# @param    ws          Hourly wind speed [km/h]
# @param    cur         Grassland fuel curing [%]
# @param    standing    Whether grassland fuels are standing
# @return               GSI
def grassland_spread_index(mcgfmc, ws, cur, standing):
    ### Wind effect ###
    if standing:
        # Standing grass wind effect from Cheney et al. (1998), also in CSIRO.
        if ws < 5:
            f_w = 16.67 * (0.269*ws+0.054)
        else:
            f_w = 16.67 * (0.838*pow(ws-5, 0.844)+1.4)
    else:
        # Cut grass wind effect from Cheney et al. (1998), also in CSIRO.
        if ws < 5:
            f_w = 16.67 * (0.209*ws+0.054)
        else:
            f_w = 16.67 * (0.715*pow(ws-5, 0.844)+1.1)
    ### Fine fuel moisture effect ###
    if mcgfmc < 12:
        f_f = exp(-0.108 * mcgfmc)
    elif mcgfmc < 20 and ws < 10:
        f_f = -0.0342*mcgfmc + 0.6838
    elif mcgfmc < 23.9 and ws >= 10:
        f_f = -0.0228*mcgfmc + 0.547
    else:
        f_f = 0
    # Make sure fine fuel moisture effect is nonnegative.
    f_f = max(f_f, 0)
    # Calculate grassland rate of spread [m/min].
    ros = f_w * f_f * grassland_curing_factor(cur)
    return 1.11 * ros

# Alias for grassland_spread_index().
grass_spread_index = grassland_spread_index

##
# Calculate hourly Grassland Fire Weather Index (GFWI)
#
# @param    gsi    GSI
# @param    gfl    Grassland fuel load [kg/m^2]
# @return          GFWI
def grassland_fire_weather_index(gsi, gfl):
    ros = gsi / 1.11
    f_int = 300 * gfl * ros
    if f_int <= 100:
        gfwi = f_int / 25
    else:
        gfwi = log(f_int/60) / 0.14
    return gfwi

# Alias for grassland_fire_weather_index().
grass_fire_weather_index = grassland_fire_weather_index

##
# Calculate hourly Peatland Moisture Code (PMC)
# Note: PMC is calculated directly without input/output of a moisture content.
#
# @param    pmc0         Previous PMC
# @param    temp         Temperature [°C]
# @param    prec         Hourly precipitation [mm]
# @param    solrad       Solar radiation [kW/m^2]
# @param    prec_sum0    Previous cumulative precipitation this rain event [mm]
# @return                Tuple of: PMC, PMC effective precipitation [mm],
#                            specific yield, and actual evapotranspiration [cm]
def peatland_moisture_code(pmc0, temp, prec, solrad, prec_sum0):
    ### Calculate effective precipitation ###
    # Default PMC: threshold = 1, subtract = 0, rate = 1.
    prec_pmc = prec_effective(prec, prec_sum0, 1, 0, 1)
    ### Calculate evapotranspiration ###
    l_vap = 1e3 * (2.501-2.37e-3*temp)
    sy = 0.8674 * exp(-0.054*pmc0)
    # Specific yield has a maximum of 1 and a minimum set at 0.1.
    sy = min(max(sy, 0.1), 1)
    if temp <= 0:
        aet = 0
    else:
        f_pet = 0.6135 * exp(17.052*temp/(240.97+temp)) * (
            17.502/(240.97+temp) - 17.502*temp/pow(240.97+temp, 2)
        )
        # Factor of 3.6 is to convert solar radiation from kW/m^2 to MJ/h/m^2.
        pet = 100 * (3.6*solrad) * f_pet / (l_vap*(f_pet+0.063))
        if pmc0 <= 0:
            aet = pet
        else:
            aet = pet * (1-0.85/(1+pow(exp(3.743)/pmc0, 3.45)))
    ### Calculate updated PMC ###
    # Factor of 0.1 is to convert precipitation from mm to cm.
    pmc = pmc0 + (aet-0.1*prec_pmc)/sy
    # Make sure PMC is greater than or equal to -10.
    pmc = max(pmc, -10)
    return pmc, prec_pmc, sy, aet

# Alias for peatland_moisture_code().
peat_moisture_code = peatland_moisture_code

##
# Calculate hourly Peatland Spead Index (PSI)
#
# @param    pmc    PMC
# @param    isi    ISI
# @return          PSI
def peatland_spread_index(pmc, isi):
    psi = pmc * isi / 14
    # Make sure PSI is nonnegative.
    psi = max(psi, 0)
    return psi

# Alias for peatland_spread_index().
peat_spread_index = peatland_spread_index

##
# Calculate hourly FWI components for a single station year
# This is an internal function, always use `hfwi()` directly instead!!
#
# @param    df_stnyr               Dataframe of hourly weather stream
# @param    mcffmc_old             Previous value for mcffmc [%]
# @param    dmc_old                Previous value for DMC
# @param    dc_old                 Previous value for DC
# @param    mcgfmc_matted_old      Previous value for matted mcgfmc [%]
# @param    mcgfmc_standing_old    Previous value for standing mcgfmc [%]
# @param    pmc_old                Previous value for PMC
# @param    prec_cumulative_old    Previous cumulative precipitation this
#                                      rainfall [mm]
# @param    canopy_drying_old      Previous canopy drying
# @return                          Dataframe with calculated FWI components
def _hfwi_stnyr(
    df_stnyr,
    mcffmc_old,
    dmc_old,
    dc_old,
    mcgfmc_matted_old,
    mcgfmc_standing_old,
    pmc_old,
    prec_cumulative_old_old,
    canopy_drying_old
):
    df = df_stnyr.copy().reset_index(drop = True)
    ### Check station year variables ###
    if not CONTINUOUS_MULTIYEAR and len(df["yr"].unique()) != 1:
        print("Warning: _hfwi_stnyr() received more than one year")
    if len(df["id"].unique()) != 1:
        raise RuntimeError("_hfwi_stnyr only accepts a single ID at a time")
    stnyr = " ".join([df["id"].iat[0], str(df["yr"].iat[0])])
    if not util.is_sequential_hours(df, print_gaps = False):
        raise RuntimeError(f"Weather input in {stnyr} not sequential")
    if len(df["lat"].unique()) != 1:
        raise RuntimeError(f"Expected one latitude (lat) in {stnyr}")
    if len(df["long"].unique()) != 1:
        raise RuntimeError(f"Expected one longitude (long) in {stnyr}")
    if len(df["timezone"].unique()) != 1:
        raise RuntimeError(f"Expected one UTC offset (timezone) in {stnyr}")
    if len(df["grass_fuel_load"].unique()) != 1:
        raise RuntimeError(f"Expected one grass_fuel_load in {stnyr}")
    ### Initialize ###
    mcffmc = mcffmc_old
    mcdmc = dmc_to_mcdmc(dmc_old)
    mcdc = dc_to_mcdc(dc_old)
    mcgfmc_matted = mcgfmc_matted_old
    mcgfmc_standing = mcgfmc_standing_old
    pmc = pmc_old
    prec_sum0 = prec_cumulative_old_old
    drying = canopy_drying_old
    # Use first year in data for matted to standing transition date and adjust
    # between Northern or Southern Hemisphere (S_HEMISPHERE = 0 or 1 resp.).
    # Does not account for fire seasons continuous across multiple years.
    DATE_GRASS_STANDING = datetime.date(
        year = df.at[0, "yr"] + S_HEMISPHERE,
        month = MON_STANDING,
        day = DAY_STANDING
    )
    results = []  # List of dictionaries that are the output rows.
    ### Loop over every row of weather data ###
    for i in range(df.shape[0]):
        cur = df.iloc[i].to_dict()
        ### Update canopy variables ###
        prec_sum0, drying = canopy_intercept(cur["prec"], prec_sum0, drying)
        prec_sum = prec_sum0 + cur["prec"]
        cur["prec_cumulative"] = prec_sum
        cur["canopy_drying"] = drying
        if DEBUG:
            cur["prec_cumulative_prev"] = prec_sum0
        ### Calculate new pine components ###
        FFMC = fine_fuel_moisture_code(
            mc0 = mcffmc,
            temp = cur["temp"],
            rh = cur["rh"],
            ws = cur["ws"],
            prec = cur["prec"],
            prec_sum0 = prec_sum0
        )
        DMC = duff_moisture_code(
            mc0 = mcdmc,
            hr = cur["hr"],
            temp = cur["temp"],
            rh = cur["rh"],
            prec = cur["prec"],
            sr = cur["sunrise"],
            ss = cur["sunset"],
            prec_sum0 = prec_sum0
        )
        DC = drought_code(
            mc0 = mcdc,
            hr = cur["hr"],
            temp = cur["temp"],
            prec = cur["prec"],
            sr = cur["sunrise"],
            ss = cur["sunset"],
            prec_sum0 = prec_sum0
        )
        # Set values for output.
        mcffmc = FFMC[0]
        cur["mcffmc"] = mcffmc
        # Convert to moisture code for output, but loop over moisture contents.
        cur["ffmc"] = mcffmc_to_ffmc(mcffmc)
        if DEBUG:
            cur["prec_ffmc"] = FFMC[1]
            cur["mc_r_ffmc"] = FFMC[2]
            cur["e_w_ffmc"] = FFMC[3]
            cur["e_d_ffmc"] = FFMC[4]
            cur["k_ffmc"] = FFMC[5]
        mcdmc = DMC[0]
        cur["dmc"] = mcdmc_to_dmc(mcdmc)
        if DEBUG:
            cur["prec_dmc"] = DMC[1]
            cur["b"] = DMC[2]
            cur["mc_r_dmc"] = DMC[3]
            cur["k_dmc"] = DMC[4]
        mcdc = DC[0]
        cur["dc"] = mcdc_to_dc(mcdc)
        if DEBUG:
            cur["prec_dc"] = DC[1]
            cur["mc_r_dc"] = DC[2]
            cur["k_dc"] = DC[3]
        # Indices.
        cur["isi"] = initial_spread_index(cur["ffmc"], cur["ws"])
        cur["bui"] = buildup_index(cur["dmc"], cur["dc"])
        cur["fwi"] = fire_weather_index(cur["isi"], cur["bui"])
        cur["dsr"] = daily_severity_rating(cur["fwi"])
        ### Calculate new grassland components ###
        GFMC_M = grassland_fuel_moisture_code(
            mc0 = mcgfmc_matted,
            temp = cur["temp"],
            rh = cur["rh"],
            ws = cur["ws"],
            prec = cur["prec"],
            solrad = cur["solrad"],
            gfl = cur["grass_fuel_load"],
            standing = False
        )
        GFMC_S = grassland_fuel_moisture_code(
            mc0 = mcgfmc_standing,
            temp = cur["temp"],
            rh = cur["rh"],
            ws = cur["ws"],
            prec = cur["prec"],
            solrad = cur["solrad"],
            gfl = cur["grass_fuel_load"],
            standing = True
        )
        # Always output both matted and standing versions in case of restart.
        mcgfmc_matted = GFMC_M[0]
        cur["mcgfmc_matted"] = mcgfmc_matted
        if DEBUG:
            cur["mc_r_gfmc_m"] = GFMC_M[1]
            cur["temp_g_m"] = GFMC_M[2]
            cur["rh_g_m"] = GFMC_M[3]
            cur["e_w_gfmc_m"] = GFMC_M[4]
            cur["e_d_gfmc_m"] = GFMC_M[5]
            cur["k_gfmc_m"] = GFMC_M[6]
        mcgfmc_standing = GFMC_S[0]
        cur["mcgfmc_standing"] = mcgfmc_standing
        if DEBUG:
            cur["mc_r_gfmc_s"] = GFMC_S[1]
            cur["temp_g_s"] = GFMC_S[2]
            cur["rh_g_s"] = GFMC_S[3]
            cur["e_w_gfmc_s"] = GFMC_S[4]
            cur["e_d_gfmc_s"] = GFMC_S[5]
            cur["k_gfmc_s"] = GFMC_S[6]
        # Check if matted to standing transition happened already.
        if GRASS_TRANSITION and cur["date"] < DATE_GRASS_STANDING:
            grass_standing = False
            mcgfmc = mcgfmc_matted
        else:
            grass_standing = True
            mcgfmc = mcgfmc_standing
        cur["gfmc"] = mcgfmc_to_gfmc(mcgfmc, cur["ws"], cur["percent_cured"])
        cur["gsi"] = grassland_spread_index(
            mcgfmc = mcgfmc,
            ws = cur["ws"],
            cur = cur["percent_cured"],
            standing = grass_standing
        )
        cur["gfwi"] = grassland_fire_weather_index(
            gsi = cur["gsi"],
            gfl = cur["grass_fuel_load"]
        )
        ### Calculate new peatland components ###
        PMC = peatland_moisture_code(
            pmc0 = pmc,
            temp = cur["temp"],
            prec = cur["prec"], 
            solrad = cur["solrad"],
            prec_sum0 = prec_sum0
        )
        pmc = PMC[0]
        cur["pmc"] = PMC[0]
        if DEBUG:
            cur["prec_pmc"] = PMC[1]
            cur["sy"] = PMC[2]
            cur["aet_pmc"] = PMC[3]
        cur["psi"] = peatland_spread_index(cur["pmc"], cur["isi"])
        ### Prepare for next row ###
        prec_sum0 = prec_sum
        results.append(cur)
    # Convert list of dictionaries into output dataframe all at once.
    return pd.DataFrame(results)

##
# Calculate hourly FWI indices from an hourly weather stream
#
# @param    df_wx                  Dataframe of hourly weather stream, columns:
#                                      [id], lat, long, [timezone], yr, mon,
#                                      day, hr, temp, rh, ws, prec, [solrad],
#                                      [percent_cured], [grass_fuel_load]
# @param    timezone               UTC offset [h] (default None, for column 
#                                      provided in df_wx)
# @param    ffmc_old               Previous FFMC value (default 85, None for 
#                                      input in mcffmc_old instead)
# @param    mcffmc_old             Previous mcffmc value [%] (default None for
#                                      input in ffmc_old instead)
# @param    dmc_old                Previous DMC value (default 6)
# @param    dc_old                 Previous DC value (default 15)
# @param    mcgfmc_matted_old      Previous matted mcgfmc value [%] (default
#                                      is mcffmc equivalent to FFMC = 85)
# @param    mcgfmc_standing_old    Previous standing mcgfmc value [%] (default
#                                      is mcffmc equivalent to FFMC = 85)
# @param    pmc_old                Previous PMC value (default 10)
# @param    prec_cumulative_old    Previous cumulative precipitation 
#                                      this rain event [mm] (default 0)
# @param    canopy_drying_old      Previous canopy drying (default 0)
# @param    silent                 Suppresses informative print statements
#                                      (default False)
# @param    round_out              Number of decimal places to round output
#                                      to, None for no rounding (default 4)
# @return                          Dataframe including hourly FWI components
def hfwi(
    df_wx,
    timezone: float | None = None,
    ffmc_old: float | None = FFMC_DEFAULT,
    mcffmc_old: float | None = None,
    dmc_old = DMC_DEFAULT,
    dc_old = DC_DEFAULT,
    mcgfmc_matted_old = ffmc_to_mcffmc(FFMC_DEFAULT),
    mcgfmc_standing_old = ffmc_to_mcffmc(FFMC_DEFAULT),
    pmc_old = PMC_DEFAULT,
    prec_cumulative_old = 0,
    canopy_drying_old = 0,
    silent = False,
    round_out: int | None = 4
):
    if not silent:
        print("\n########\nFWI2025 (" + util.version() + ")\n")
    df = df_wx.copy()
    # Convert all column names to lower case.
    df.columns = map(str.lower, df.columns)
    cols_in = df.columns
    ### Check for required columns ###
    cols_req = ["lat", "long", "yr", "mon", "day", "hr",
                "temp", "rh", "ws", "prec"]
    for col in cols_req:
        if not col in cols_in:
            raise RuntimeError(f"Missing required input column: {col}")
    ### Check for optional columns ###
    if timezone is None:
        if not "timezone" in cols_in:
            raise RuntimeError("Either provide a timezone column in df_wx or "
                               "specify function argument in hfwi()")
    else:
        df["timezone"] = float(timezone)
    # `id` and `minute` columns have placeholders if not provided.
    had_id = "id" in cols_in
    had_minute = "minute" in cols_in
    if not had_id:
        df["id"] = "STN"
    if not had_minute:
        df["minute"] = 0
    if not "grass_fuel_load" in cols_in:
        df["grass_fuel_load"] = DEFAULT_GRASS_FUEL_LOAD
    # Check for optional columns that can be calculated.
    had_timestamp = "timestamp" in cols_in
    had_date = "date" in cols_in
    if not had_timestamp:
        # `timezone` column is used for UTC offset instead of `timestamp`.
        R = {"yr": "year", "mon": "month", "hr": "hour"}
        T = ["yr", "mon", "day", "hr", "minute"]
        df["timestamp"] = pd.to_datetime(df[T].rename(columns = R))
    if not had_date:
        df["date"] = df["timestamp"].apply(lambda ts: ts.date())
    if not "percent_cured" in cols_in:
        df["percent_cured"] = df.apply(
            lambda x: util.grassland_curing(x["yr"], x["mon"], x["day"]),
            axis = 1
        )
    if not "solrad" in cols_in:
        need_solrad = True
    else:
        need_solrad = False
    ### Warn for columns that will be overridden ###
    cols_ovrt = ["sunrise", "sunset", "sunlight_hours"]
    for col in cols_ovrt:
        if col in cols_in:
            print(f"Warning: {col} will be overwritten")
    ### Check for input values outside valid ranges ###
    if any(isinstance(tz, str) for tz in df["timezone"]):
        raise ValueError("UTC offset (timezone) should be a float, not string")
    if not (all(df["rh"] >= 0) and all(df["rh"] <= 100)):
        raise ValueError("All relative humidity (rh) must be between 0-100%")
    # if any(df["rh"].between(0, 2)):
    #     print("Warning: relative humidity (rh) below 2% used as 2%\n")
    #     had_low_rh = True
    #     df["rh_in"] = df["rh"]  # Save input rh to preserve as output. 
    #     df.loc[df["rh"].between(0, 2), "rh"] = 2
    else:
        had_low_rh = False
    if not df["ws"].ge(0).all():
        raise ValueError("All wind speed (ws) must be >= 0")
    if not df["prec"].ge(0).all():
        raise ValueError("All precipitation (prec) must be >= 0")
    if not df["mon"].between(1, 12).all():
        raise ValueError("All months (mon) must be between 1-12")
    if not need_solrad and not df["solrad"].ge(0).all():
        raise ValueError("All solar radiation (solrad) must be >= 0")
    if ("percent_cured" in cols_in and
            not df["percent_cured"].between(0, 100).all()):
        raise ValueError("All percent_cured must be between 0-100%")
    if "grass_fuel_load" in cols_in and not df["grass_fuel_load"].gt(0).all():
        raise ValueError("All grass_fuel_load must be > 0")
    if not df["day"].between(1, 31).all():
        raise ValueError("All days (day) must be between 1-31")
    if mcffmc_old is None or mcffmc_old == "None":
        if ffmc_old is None or ffmc_old == "None":
            raise ValueError("Either ffmc_old OR mcffmc_old should be None,"
                             "not both")
        elif not (0 <= ffmc_old <= 101):
            raise ValueError("ffmc_old must be between 0-101")
        else:
            mcffmc = ffmc_to_mcffmc(ffmc_old)
    else:
        if ffmc_old is None or ffmc_old == "None":
            if not (0 <= mcffmc_old <= 250):
                raise ValueError("mcffmc_old must be between 0-250%")
            else:
                mcffmc = mcffmc_old
        else:
            raise ValueError("One of ffmc_old OR mcffmc_old should be None,"
                             "not neither")
    if not (dmc_old >= 0):
        raise ValueError("dmc_old must be >= 0")
    if not (dc_old >= 0):
        raise ValueError("dc_old must be >= 0")
    if not (mcgfmc_matted_old >= 0):
        raise ValueError("mcgfmc_matted_old must be >= 0")
    if not (mcgfmc_standing_old >= 0):
        raise ValueError("mcgfmc_standing_old must be >= 0")
    if not (pmc_old >= -10):
        raise ValueError("pmc_old must be >= -10")
    ### Print message with the startup values used ###
    if not silent:
        print("Startup values used:")
        if ffmc_old is None:
            print(f"FFMC = None and mcffmc = {mcffmc_old:.4f} %")
        elif mcffmc_old is None:
            print(f"FFMC = {ffmc_old:.4f} and mcffmc = None")
        print(f"DMC = {dmc_old:.4f} and DC = {dc_old:.4f}")
        print(f"mcgfmc matted = {mcgfmc_matted_old:.4f} % "
              f"and standing = {mcgfmc_standing_old:.4f} %")
        print(f"PMC = {pmc_old:.4f}")
        print(f"cumulative precipitation = {prec_cumulative_old:.4f} mm and "
              f"canopy drying = {canopy_drying_old}\n")
    ### Loop over every station year if not continuous multiyear data ###
    df_out_list = []
    split = ["id", "yr"]
    if CONTINUOUS_MULTIYEAR:
        split = ["id"]  # If continuous multiyear data, only split by ID.
    for stnyr, df_stnyr in df.groupby(split, sort = False):
        if not silent and not CONTINUOUS_MULTIYEAR:
            print("Running " + str(stnyr[0]) + " for " + str(stnyr[1]))
        elif not silent and CONTINUOUS_MULTIYEAR:
            print("Running station " + str(stnyr[0]))
        df_stnyr = util.sun_times(df_stnyr, DRYING_DAY_ZA, need_solrad)
        df_stnyr = _hfwi_stnyr(
            df_stnyr = df_stnyr,
            mcffmc_old = mcffmc,
            dmc_old = dmc_old,
            dc_old = dc_old,
            mcgfmc_matted_old = mcgfmc_matted_old,
            mcgfmc_standing_old = mcgfmc_standing_old,
            pmc_old = pmc_old,
            prec_cumulative_old_old = prec_cumulative_old,
            canopy_drying_old = canopy_drying_old
        )
        df_out_list.append(df_stnyr)
    df_out = pd.concat(df_out_list).reset_index(drop = True)
    ### Remove added optional/placeholder variables ###
    if not had_id:
        df_out = df_out.drop(columns = "id")
    if not had_minute:
        df_out = df_out.drop(columns = "minute")
    if not had_timestamp:
        df_out = df_out.drop(columns = "timestamp")
    if not had_date:
        df_out = df_out.drop(columns = "date")
    if had_low_rh:
        df_out["rh"] = df_out["rh_in"]
        df_out = df_out.drop(columns = "rh_in")
    ### Round decimal places of output columns ###
    if not (round_out is None or round_out == "None"):
        cols_out = ["sunrise", "sunset", "sunlight_hours", "prec_cumulative",
                    "canopy_drying", "mcffmc", "ffmc", "dmc", "dc", "isi",
                    "bui", "fwi", "dsr", "mcgfmc_matted", "mcgfmc_standing",
                    "gfmc", "gsi", "gfwi", "pmc", "psi"]
        if "solrad" not in cols_in:
            cols_out.insert(0, "solrad")
        if "percent_cured" not in cols_in:
            cols_out.insert(0, "percent_cured")
        if "grass_fuel_load" not in cols_in:
            cols_out.insert(0, "grass_fuel_load")
        df_out[cols_out] = df_out[cols_out].map(round, int(round_out))
    if not silent:
        print("########\n")
    return df_out

# Alias for hfwi().
hFWI = hfwi


### Command line file execution ###############################################

# Run with option -h or --help to see usage.
if __name__ == "__main__":
    parser = argparse.ArgumentParser(prog = "NG_FWI")
    ### Add arguments ###
    parser.add_argument("input", help = "Input csv data file")
    parser.add_argument("output", help = "Output csv file name and location")
    parser.add_argument(
        "timezone",
        nargs = "?",
        default = None,
        help = "UTC offset (default None for column provided in input)"
    )
    parser.add_argument(
        "ffmc_old",
        nargs = "?",
        default = FFMC_DEFAULT,
        help = "Previous value for FFMC (default 85, None for mcffmc_old)"
    )
    parser.add_argument(
        "mcffmc_old",
        nargs = "?",
        default = None,
        help = "Previous value for mcffmc (default None for ffmc_old input)"
    )
    parser.add_argument(
        "dmc_old",
        nargs = "?",
        default =
        DMC_DEFAULT,
        type = float,
        help = "Previous DMC (default 6)"
    )
    parser.add_argument(
        "dc_old",
        nargs = "?",
        default = DC_DEFAULT,
        type = float,
        help = "Previous DC (default 15)"
    )
    parser.add_argument(
        "mcgfmc_matted_old",
        nargs = "?",
        default = ffmc_to_mcffmc(FFMC_DEFAULT),
        type = float,
        help = ("Previous mcgfmc for matted fuels (default is mcffmc "
                "equivalent to FFMC = 85")
    )
    parser.add_argument(
        "mcgfmc_standing_old",
        nargs = "?",
        default = ffmc_to_mcffmc(FFMC_DEFAULT),
        type = float,
        help = ("Previous mcgfmc for standing fuels (default is mcffmc "
                "equivalent to FFMC = 85)")
    )
    parser.add_argument(
        "pmc_old",
        nargs = "?",
        default = PMC_DEFAULT,
        type = float,
        help = ("Previous PMC (default 10)")
    )
    parser.add_argument(
        "prec_cumulative",
        nargs = "?",
        default = 0.0,
        type = float,
        help = "Cumulative precipitation of rain event (default 0)"
    )
    parser.add_argument(
        "canopy_drying",
        nargs = "?",
        default = 0.0,
        type = float,
        help = "Canopy drying, or consecutive hours of no prec (default 0)"
    )
    parser.add_argument("-s", "--silent", action = "store_true")
    parser.add_argument(
        "-r",
        "--round_out",
        default = 4,
        nargs = "?",
        help = ("Number of decimal places to round outputs to, None for no "
                "rounding (default 4)")
    )
    ### Parse argument and run hfwi() ###
    args = parser.parse_args()
    df_in = pd.read_csv(args.input)
    df_out = hfwi(
        df_wx = df_in,
        timezone = args.timezone,
        ffmc_old = args.ffmc_old,
        mcffmc_old = args.mcffmc_old,
        dmc_old = args.dmc_old,
        dc_old = args.dc_old,
        mcgfmc_matted_old = args.mcgfmc_matted_old,
        mcgfmc_standing_old = args.mcgfmc_standing_old,
        pmc_old = args.pmc_old,
        prec_cumulative_old = args.prec_cumulative,
        canopy_drying_old = args.canopy_drying,
        silent = args.silent,
        round_out = args.round_out
    )
    df_out.to_csv(args.output, index = False)
