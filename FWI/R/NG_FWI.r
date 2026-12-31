# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.


# Compute hourly FWI indices for an input hourly weather stream.


### Import packages ###########################################################

library(data.table)
library(lubridate)
source("util.r")


### Variable Definitions ######################################################

# Only change these if you know what you are doing, or reach out to the CFS
# Fire Danger Group for info (firedanger-dangerincendie@nrcan-rncan.gc.ca).
# Default startup moisture code values.
FFMC_DEFAULT <- 85
DMC_DEFAULT <- 6
DC_DEFAULT <- 15
PMC_DEFAULT <- 10
# Canopy intercept.
CANOPY_DRYING_LIMIT <- 5  # Consecutive hrs of no prec to reset canopy_drying.
PREC_MIN_FFMC <- 0.5
PREC_MIN_DMC <- 1.5
PREC_MIN_DC <- 2.8
# Drying variables.
DMC_DRY_RATE <- 2.22e-4
DC_DRY_RATE <- 0.015
DMC_OFFSET_TEMP <- 0
DC_OFFSET_TEMP <- 0
DRYING_DAY_ZA <- 90.833  # Zenith angle [°].
# Default grassland fuel load used when it is not provided as input [kg/m^2].
DEFAULT_GRASS_FUEL_LOAD <- 0.35
# Transition from matted to standing grassland fuels (default July 1st). Use
# S_HEMISPHERE = 1 if typical transition date is the year after start of data.
GRASS_TRANSITION <- TRUE  # default TRUE, FALSE for GFMC to always be standing.
MON_STANDING <- 7
DAY_STANDING <- 1
S_HEMISPHERE <- 0
# Whether to split input data by year (default False).
# If True, each station in data needs to be sequential (one continuous run).
CONTINUOUS_MULTIYEAR <- FALSE  # default FALSE, TRUE to not split by year
# Whether to output columns detailing every calculation step.
DEBUG <- FALSE


### Functions #################################################################

#' Calculate effective precipitation for a specific moisture code with default
#' (threshold, subtract, rate) for: FFMC (0.5, 0.5, 1), DMC (1.5, 1.27, 0.92),
#' DC (2.8, 1.27, 0.83), GFMC (0, 0, 1) (no intercept), and PMC (1, 0, 1)
#'
#' @param    prec         Hourly precipitation [mm]
#' @param    prec_sum0    Previous cumulative precipitation [mm]
#' @param    threshold    Canopy intercept threshold [mm]
#' @param    subtract     Canopy intercept reduction [mm]
#' @param    rate         Canopy intercept precipitation scaling
#' @return                Moisture code specific effective precipitation [mm]
prec_effective <- function(prec, prec_sum0, threshold, subtract, rate) {
    if (prec + prec_sum0 <= threshold) {
        # Not enough rain to saturate canopy.
        return(0)
    }
    else if (prec_sum0 > threshold) {
        # Already saturated canopy previously.
        return(prec * rate)
    }
    else {
        # Canopy just saturated this timestep, apply intercept.
        return((prec_sum0+prec)*rate - subtract)
    }
}

#' Calculate the amount of drying done to the canopy this timestep
#' (doesn't account for sub-hourly timesteps)
#'
#' @return    1 drying unit every hour
drying_units <- function() {
    # Possible factors might include: temp, rh, ws, rain, solrad.
    return(1)
}

#' Determine if the canopy is dry enough to reset cumulative precipitation
#'
#' @param    prec         Precipitation [mm]
#' @param    prec_sum0    Previous cumulative precipitation [mm]
#' @param    drying       Canopy drying [h]
#' @return                Updated dictionary of canopy variables
canopy_intercept <- function(prec, prec_sum0, drying) {
    if (prec > 0 || prec_sum0 == 0) {  # If raining.
        drying <- 0
    }
    else {
        drying <- drying + drying_units()
        if (drying >= CANOPY_DRYING_LIMIT) {  # If dry.
            prec_sum0 <- 0
            drying <- 0
        }
    }
    return(c(prec_sum0, drying))
}

#' Convert Fine Fuel Moisture Code (FFMC) to fine fuel moisture content [%]
#' 
#' @param    ffmc    FFMC
#' @return           Fine fuel moisture content [%]
ffmc_to_mcffmc <- function(ffmc) {
    return((14875/101) * (101-ffmc) / (59.5+ffmc))
}

#' Convert fine fuel moisture content [%] to FFMC
#' 
#' @param    mcffmc    Fine fuel moisture content [%]
#' @return             FFMC
mcffmc_to_ffmc <- function(mcffmc) {
    return(59.5 * (250-mcffmc) / ((14875/101)+mcffmc))
}

#' Convert Duff Moisture Code (DMC) to duff moisture content [%]
#' 
#' @param    dmc    DMC
#' @return          Duff moisture content [%]
dmc_to_mcdmc <- function(dmc) {
    return((280/exp(dmc/43.43)) + 20)
}

#' Convert duff moisture content [%] to DMC
#' 
#' @param    mcdmc    Duff moisture content [%]
#' @return            DMC
mcdmc_to_dmc <- function(mcdmc) {
    return(43.43 * log(280/(mcdmc-20)))
}

#' Convert Drought Code (DC) to DC moisture content [%]
#' 
#' @param    dc    DC
#' @return         DC moisture content [%]
dc_to_mcdc <- function(dc) {
    return(400 * exp(-dc/400))
}

#' Convert DC moisture content [%] to DC
#' 
#' @param    mcdc    DC moisture content [%]
#' @return           DC
mcdc_to_dc <- function(mcdc) {
    return(400 * log(400/mcdc))
}

#' Calculate hourly fine fuel moisture content (%)
#'
#' @param    mc0          Previous fine fuel moisture content [%]
#' @param    temp         Temperature [°C]
#' @param    rh           Relative humidity [%]
#' @param    ws           Wind speed at 10 m [km/h]
#' @param    prec         Precipitation [mm]
#' @param    prec_sum0    Previous cumulative prec this rain event [mm]
#' @param    delta_t      Duration of timestep [h] (default 1)
#' @return                Vector of: Fine fuel moisture content [%],
#'                            FFMC effective prec [mm], mc after wetting [%],
#'                            equilibrium mc by wetting [%],
#'                            equilibrium mc by drying [%],
#'                            log drying/wetting rate [1/h]
fine_fuel_moisture_code <- function(
    mc0,
    temp,
    rh,
    ws,
    prec,
    prec_sum0,
    delta_t = 1
) {
    ### Calculate effective precipitation ###
    # Default FFMC: threshold = 0.5, subtract = 0.5, and rate = 1.
    prec_ffmc <- prec_effective(prec, prec_sum0, PREC_MIN_FFMC, 0.5, 1)
    ### Calculate wetting phase ###
    if (prec_ffmc > 0) {
        var0 <- prec_ffmc * exp(-100/(251-mc0)) * (1-exp(-6.93/prec_ffmc))
        mcr <- mc0 + 42.5*var0
        if (mc0 > 150) {
            mcr <- mcr + 1.5e-3*(mc0-150)^2*sqrt(prec_ffmc)
        }
        # Cap fine fuel moisture content at 250%.
        mcr <- min(mcr, 250)
    }
    else {
        mcr <- mc0
    }
    ### Calculate atmospheric phase (drying or wetting) ###
    e_1 <- 0.18 * (21.1-temp) * (1-(exp(-0.115*rh)))
    e_w <- 0.618*(rh^0.753) + (10*exp((rh-100)/10)) + e_1
    e_d <- 0.942*(rh^0.679) + (11*exp((rh-100)/10)) + e_1
    if (mcr < e_w) {  # Moisture content below equilibrium, wet by adsorption.
        eta <- (100-rh) / 100
        k0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
        k <- 0.1158 * exp(0.0365*temp) * k0
        mc <- e_w + (mcr-e_w)*(10^(-delta_t*k))
    }
    else if (mcr <= e_d) {  # MC at equilibrium, no change after precipitation.
        k <- NA
        mc <- mcr
    }
    else {  # MC above equilibrium, dry by evaporation.
        eta <- rh / 100
        k0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
        k <- 0.1158 * exp(0.0365*temp) * k0
        mc <- e_d + (mcr-e_d)*(10^(-k*delta_t))
    }
    return(c(mc, prec_ffmc, mcr, e_w, e_d, k))
}

# Alias for fine_fuel_moisture_code().
hourly_fine_fuel_moisture <- fine_fuel_moisture_code

#' Calculate hourly duff moisture content [%]
#'
#' @param    mc0          Previous duff moisture content [%]
#' @param    hr           Time of day [h]
#' @param    temp         Temperature [°C]
#' @param    rh           Relative humidity [%]
#' @param    prec         Precipitation [mm]
#' @param    sr           Sunrise [h]
#' @param    ss           Sunset [h]
#' @param    prec_sum0    Previous cumulative prec this rain event [mm]
#' @param    delta_t      Duration of timestep [h] (default 1)
#' @return                List of: Duff moisture content [%],
#'                            DMC effective prec [mm], DMC b parameter,
#'                            mc after wetting [%],
#'                            log drying/wetting rate [1/h]
duff_moisture_code <- function(
    mc0,
    hr,
    temp,
    rh,
    prec,
    sr,
    ss,
    prec_sum0,
    delta_t = 1
) {
    ### Calculate effective precipitation ###
    # Default DMC: threshold = 1.5, subtract = 1.27, and rate = 0.92.
    prec_dmc <- prec_effective(prec, prec_sum0, PREC_MIN_DMC, 1.27, 0.92)
    ### Calculate wetting phase ###
    dmc0 <- mcdmc_to_dmc(mc0)
    if (dmc0 <= 33) {
        b <- 100 / (0.3*dmc0+0.5)
    }
    else if (dmc0 <= 65) {
        b <- -1.3*log(dmc0) + 14
    }
    else {
        b <- 6.2*log(dmc0) - 17.2
    }
    mcr <- mc0 + (1e3*prec_dmc)/(b*prec_dmc+89.6)
    # Cap duff moisture content after wetting at 300%.
    mcr <- min(mcr, 300)
    ### Calculate drying phase ###
    # Since sunset can be > 24, check hr + 24 (ignoring change between days).
    if ((hr >= sr && hr <= ss) ||
            (hr < 6 && (hr + 24 >= sr && hr + 24 <= ss))) {  # Daytime.
        if (temp <= 0) {
            k <- 0
        }
        else {
            k <- DMC_DRY_RATE * (temp+DMC_OFFSET_TEMP) * (100-rh) / 43.43
        }
        mc <- (mcr-20)*exp(-delta_t*k) + 20
    }
    else {  # Nighttime.
        k <- NA
        mc <- mcr
    }
    mc <- min(mc, 300)
    return(c(mc, prec_dmc, b, mcr, k))
}

#' Calculate hourly DC moisture content [%]
#'
#' @param    mc0          Previous DC moisture content [%]
#' @param    hr           Time of day [h]
#' @param    temp         Temperature [°C]
#' @param    prec         Precipitation [mm]
#' @param    sr           Sunrise [h]
#' @param    ss           Sunset [h]
#' @param    prec_sum0    Previous cumulative prec this rain event [mm]
#' @param    delta_t      Duration of timestep [h] (default 1)
#' @return                List of: DC moisture content [%],
#'                            DC effective prec [mm], mc after wetting [%],
#'                            DC log drying/wetting rate [1/h]
drought_code <- function(
    mc0,
    hr,
    temp,
    prec,
    sr,
    ss,
    prec_sum0,
    delta_t = 1
) {
    ### Calculate effective precipitation ###
    # Default DC: threshold = 2.8, subtract = 1.27, and rate = 0.83.
    prec_dc <- prec_effective(prec, prec_sum0, PREC_MIN_DC, 1.27, 0.83)
    ### Calculate wetting phase ###
    mcr <- mc0 + 3.937*prec_dc/2
    # Cap DC moisture content after wetting at 400%.
    mcr <- min(mcr, 400)
    ### Calculate drying phase ###
    # Since sunset can be > 24, check hr + 24 (ignoring change between days).
    if ((hr >= sr && hr <= ss) ||
            (hr < 6 && (hr + 24 >= sr && hr + 24 <= ss))) {  # Daytime.
        if (temp <= 0) {
            pe <- 0
        }
        else{
            pe <- DC_DRY_RATE*(temp+DC_OFFSET_TEMP) + 3/16
        }
        k <- pe / 400
        mc <- mcr * exp(-delta_t * k)
    }
    else {  # Nighttime.
        k <- NA
        mc <- mcr
    }
    return(c(mc, prec_dc, mcr, k))
}

#' Calculate hourly Initial Spread Index (ISI)
#'
#' @param    ffmc    FFMC
#' @param    ws      Wind speed at 10 m [km/h]
#' @return           ISI
initial_spread_index <- Vectorize(function(ffmc, ws) {  # Vectorize for daysum.
    mcffmc <- ffmc_to_mcffmc(ffmc)
    # Wind effect.
    if (ws < 40) {
        f_w <- exp(0.05039 * ws)
    }
    else {
        f_w <- 12 * (1-exp(-0.0818*(ws-28)))
    }
    # Fine fuel moisture effect.
    f_f <- 91.9 * exp(-0.1386*mcffmc) * (mcffmc^5.31/4.93e7+1)
    isi <- 0.208 * f_w * f_f
    return(isi)
})

#' Calculate hourly Build-up Index (BUI)
#'
#' @param    dmc    DMC
#' @param    dc     DC
#' @return          BUI
buildup_index <- function(dmc, dc) {
    if (dmc == 0 && dc == 0) {
        bui <- 0
    }
    else if (dmc <= (0.4 * dc)) {
        bui <- 0.8 * dc * dmc / (dmc+0.4*dc)
    }
    else {
        bui <- dmc - (1-0.8*dc/(dmc+0.4*dc))*(0.92+(0.0114*dmc)^1.7)
    }
    # Make sure BUI is nonnegative.
    bui <- max(bui, 0)
    return(bui)
}

#' Calculate hourly Fire Weather Index (FWI)
#'
#' @param    isi    ISI
#' @param    bui    BUI
#' @return          FWI
fire_weather_index <- function(isi, bui) {
    if (bui <= 80) {
        b = 0.1 * isi * (0.626*bui^0.809+2)
    }
    else {
        b <- 100 * isi / (108.64/exp(0.023*bui)+25)
    }
    if (b <= 1) {
        fwi <- b
    }
    else {
        fwi <- exp(2.72 * (0.434*log(b))^0.647)
    }
    return(fwi)
}

#' Calculate hourly Daily Severity Rating (DSR)
#'
#' @param    fwi    FWI
#' @return          DSR
daily_severity_rating <- function(fwi) {
  return(0.0272 * fwi^1.77)
}

#' Calculate hourly grassland fuel moisture content [%]
#'
#' @param    mc0         Previous grassland fuel moisture content [%]
#' @param    temp        Temperature [°C]
#' @param    rh          Relative humidity [%]
#' @param    ws          Wind speed at 10 m [km/h]
#' @param    prec        Precipitation [mm]
#' @param    solrad      Solar radiation [kW/m^2]
#' @param    gfl         Grassland fuel load [kg/m^2]
#' @param    standing    Standing grassland fuel adjustments or not
#' @param    delta_t     Duration of timestep [h] (default 1)
#' @return               Vector of: grassland fuel moisture content [%],
#'                           mc after wetting [%], fuel temp [°C], fuel rh [%],
#'                           equilibrium mc by wetting [%],
#'                           equilibrium mc by drying [%],
#'                           log drying/wetting rate [1/h]
grassland_fuel_moisture_code <- function(
    mc0,
    temp,
    rh,
    ws,
    prec,
    solrad,
    gfl,
    standing,
    delta_t = 1
) {
    ### Adjust prec and solrad if grassland fuels are standing ###
    # From Echo Bay study, prec and solrad don't affect standing grass much.
    if (standing) {
        prec <- 0.06 * prec
        solrad <- 0
    }
    ### Calculate wetting phase ###
    # No canopy intercept for GFMC, i.e. threshold = 0, subtract = 0, rate = 1.
    if (prec <= 0) {
        mcr <- mc0
    }
    else {
        mcr <- mc0 + 100*prec/gfl
        # Cap grassland fuel moisture content after wetting at 250%.
        mcr <- min(mcr, 250)
    }
    ### Calculate atmospheric phase (drying or wetting) ###
    # Grassland fuel temp relationship is from CEVW.
    temp_g <- temp + 17.9*solrad*exp(-0.034*ws)
    if (temp_g <= temp) {
        rh_g <- rh
    }
    else {
        rh_g <- rh * 10^(7.5*(temp/(temp+237)-temp_g/(temp_g+237)))
    }
    # Minimum relative humidity of grassland fuels is 2%.
    rh_g <- max(rh_g, 2)
    e_1 <- 0.27 * (26.7-temp_g) * (1-exp(-0.115*rh_g))
    e_w <- 1.42*rh_g^0.512 + 12*exp((rh_g-100)/18) + e_1
    e_d <- 1.62*rh_g^0.532 + 13.7*exp((rh_g-100)/13) + e_1
    if (mcr > e_d) {  # MC above equilibrium, dry by exaporation.
        eta <- rh_g / 100
        k0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
        k <- 0.389633 * k0 * exp(0.0365*temp_g)
        mc <- e_d + (mcr-e_d)*10^(-delta_t*k)
    }
    else if (mcr >= e_w) {  # MC at equilibrium, no change after precipitation.
        k <- NA
        mc <- mcr
    }
    else {  # Moisture content below equilibrium, wet by adsorption.
        eta <- (100-rh_g) / 100
        k0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
        k <- 0.389633 * k0 * exp(0.0365*temp_g)
        mc <- e_w + (mcr-e_w)*10^(-delta_t*k)
    }
    return(c(mc, mcr, temp_g, rh_g, e_w, e_d, k))
}

# Aliases for grassland_fuel_moisture_code().
hourly_grass_fuel_moisture <- grassland_fuel_moisture_code
grass_fuel_moisture_code <- grassland_fuel_moisture_code

#' Calculate the curing factor from grassland curing [%]
#' From Cruz et al. (2015), also in Australian CSIRO Grassland model
#'
#' @param    cur    Grassland fuel curing (inverse of greenness) [%]
#' @return          Grassland curing factor
grassland_curing_factor <- function(cur) {
    if (cur < 20) {
        f_cur <- 0
    }
    else {
        f_cur <- 1.036 / (1+103.989*exp(-0.0996*(cur-20)))
    }
    return(f_cur)
}

# Aliases for grassland_curing_factor().
curing_factor <- grassland_curing_factor
grass_curing_factor <- grassland_curing_factor

#' Convert grassland fuel moisture content [%] to
#' Grassland Fuel Moisture Code (GFMC)
#'
#' @param    mc     Grassland fuel moisture content [%]
#' @param    ws     Wind speed at 10 m [km/h]
#' @param    cur    Grassland curing [%]
#' @return          GFMC
mcgfmc_to_gfmc <- function(mc, ws, cur) {
    # Estimate 2 m open wind speed as 75% of 10 m open wind speed.
    ws_2m <- 0.75 * ws
    # Calculate the probability of sustained flaming due to a small ember.
    c_mc <- -0.11
    c_ws <- 0.075
    intercept <- 1.49
    p_sf0 = 1 / (1+exp(-(c_mc*mc+c_ws*ws_2m+intercept)))
    # Adjust the probability of sustained flaming with the curing factor.
    p_sf1 <- grassland_curing_factor(cur) * p_sf0
    # Back-calculate an effective mc with the adjusted probability.
    mc_eff <- -(1/c_mc) * (log((1-p_sf1)/p_sf1)+c_ws*ws_2m+intercept)
    # Cap effective grassland moisture content at 250%.
    mc_eff <- min(mc_eff, 250)
    # Use the same FF scale as FFMC to convert effective mc to GFMC.
    return(mcffmc_to_ffmc(mc_eff))
}

#' Calculate hourly Grassland Spread Index (GSI)
#'
#' @param    mcgfmc      Grassland fuel moisture content [%]
#' @param    ws          Hourly wind speed [km/h]
#' @param    cur         Grassland fuel curing [%]
#' @param    standing    Whether grassland fuels are standing
#' @return               GSI
grassland_spread_index <- function(mcgfmc, ws, cur, standing) {
    ### Wind effect ###
    if (standing) {
        # Standing grass wind effect from Cheney et al. (1998), also in CSIRO.
        if (ws < 5) {
            f_w <- 16.67 * (0.269*ws+0.054)
        }
        else {
            f_w <- 16.67 * (0.838*(ws-5)^0.844+1.4)
        }
    }
    else {
        if (ws < 5) {
            f_w <- 16.67 * (0.209*ws+0.054)
        }
        else {
            f_w <- 16.67 * (0.715*(ws-5)^0.844+1.1)
        }
    }
    ### Fine fuel moisture effect ###
    if (mcgfmc < 12) {
        f_f <- exp(-0.108 * mcgfmc)
    }
    else if (mcgfmc < 20 && ws < 10) {
        f_f <- -0.0342*mcgfmc + 0.6838
    }
    else if (mcgfmc < 23.9 && ws >= 10) {
        f_f <- -0.0228*mcgfmc + 0.547
    }
    else {
        f_f <- 0
    }
    # Make sure fine fuel moisture effect is nonnegative.
    f_f <- max(f_f, 0)
    # Calculate grassland rate of spread [m/min].
    ros <- f_w * f_f * grassland_curing_factor(cur)
    return(1.11 * ros)
}

# Alias for grassland_spread_index().
grass_spread_index <- grassland_spread_index

#' Calculate hourly Grassland Fire Weather Index (GFWI)
#'
#' @param    gsi    GSI
#' @param    gfl    Grassland fuel load [kg/m^2]
#' @return          GFWI
grassland_fire_weather_index <- function(gsi, gfl) {
    ros <- gsi / 1.11
    f_int <- 300 * gfl * ros
    if (f_int <= 100) {
        gfwi <- f_int / 25
    } else {
        gfwi <- log(f_int/60) / 0.14
    }
    return(gfwi)
}

# Alias for grassland_fire_weather_index().
grass_fire_weather_index <- grassland_fire_weather_index

#' Calculate hourly Peatland Moisture Code (PMC)
#' Note: PMC is calculated directly without input/output of a moisture content.
#'
#' @param    pmc0         Previous PMC
#' @param    temp         Temperature [°C]
#' @param    prec         Hourly precipitation [mm]
#' @param    solrad       Solar radiation [kW/m^2]
#' @param    prec_sum0    Previous cumulative prec this rain event [mm]
#' @return                Tuple of: PMC, PMC effective precipitation [mm],
#'                            specific yield, and
#'                            actual evapotranspiration [cm]
peatland_moisture_code <- function(pmc0, temp, prec, solrad, prec_sum0) {
    ### Calculate effective precipitation ###
    prec_pmc <- prec_effective(prec, prec_sum0, 1, 0, 1)
    ### Calculate evapotranspiration ###
    l_vap <- 1e3 * (2.501-2.37e-3*temp)
    sy <- 0.8674 * exp(-0.054*pmc0)
    # Specific yield has a maximum of 1 and a minimum set at 0.1.
    sy <- min(max(sy, 0.1), 1)
    if (temp <= 0) {
        aet <- 0
    }
    else {
        f_pet <- 0.6135 * exp(17.052*temp/(240.97+temp)) * (
            17.502/(240.97+temp) - 17.502*temp/(240.97+temp)^2
        )
        # Factor of 3.6 is to convert solar radiation from kW/m^2 to MJ/h/m^2.
        pet <- 100 * (3.6*solrad) * f_pet / (l_vap*(f_pet+0.063))
        if (pmc0 <= 0) {
            aet <- pet
        }
        else {
            aet <- pet * (1-0.85/(1+(exp(3.743)/pmc0)^3.45))
        }
    }
    ### Calculate updated PMC ###
    # Factor of 0.1 is to convert precipitation from mm to cm.
    pmc <- pmc0 + (aet-0.1*prec_pmc)/sy
    # Make sure PMC is graeter than or equal to -10.
    pmc <- max(pmc, -10)
    return(c(pmc, prec_pmc, sy, aet))
}

# Alias for peatland_moisture_code().
peat_moisture_code <- peatland_moisture_code

#' Calculate hourly FWI components for a single station year
#' This is an internal function, always use `hfwi()` directly instead!!
#'
#' @param    df_stnyr               Dataframe of hourly weather stream
#' @param    mcffmc_old             Previous value for mcffmc [%]
#' @param    dmc_old                Previous value for DMC
#' @param    dc_old                 Previous value for DC
#' @param    mcgfmc_matted_old      Previous value for matted mcgfmc [%]
#' @param    mcgfmc_standing_old    Previous value for standing mcgfmc [%]
#' @param    pmc_old                Previous value for PMC
#' @param    prec_cumulative_old    Previous cumulative precipitation this
#'                                      rainfall [mm]
#' @param    canopy_drying_old      Previous canopy drying
#' @return                          Dataframe with calculated FWI components
.hfwi_stnyr <- function(
    df_stnyr,
    mcffmc_old,
    dmc_old,
    dc_old,
    mcgfmc_matted_old,
    mcgfmc_standing_old,
    pmc_old,
    prec_cumulative_old,
    canopy_drying_old
) {
    dt <- as.data.table(copy(df_stnyr))
    ### Check station year variables ###
    if (!CONTINUOUS_MULTIYEAR && length(na.omit(unique(dt$yr))) != 1) {
        # only a warning for cases where data extends between years
        # (e.g. southern hemisphere)
        warning(".hfwi_stnyr() received more than one year")
    }
    if (length(na.omit(unique(dt$id))) != 1) {
        stop(".hfwi_stnyr() only accepts a single ID at a time")
    }
    stnyr <- paste(dt[1, id], dt[1, yr])
    if (!is_sequential_hours(dt, print_gaps = FALSE)) {
        stop(paste("Weather input in", stnyr, "not sequential"))
    }
    if (length(na.omit(unique(dt$lat))) != 1) {
        stop(paste("Expected one latitude (lat) in", stnyr))
    }
    if (length(na.omit(unique(dt$long))) != 1) {
        stop(paste("Expected one longitude (long) in", stnyr))
    }
    if (length(na.omit(unique(dt$timezone))) != 1) {
        stop(paste("Expected one UTC offset (timezone) in", stnyr))
    }
    if (length(na.omit(unique(dt$grass_fuel_load))) != 1) {
        stop(paste("Expected one grass_fuel_load in", stnyr))
    }
    ### Initialize ###
    mcffmc <- mcffmc_old
    mcdmc <- dmc_to_mcdmc(dmc_old)
    mcdc <- dc_to_mcdc(dc_old)
    mcgfmc_matted <- mcgfmc_matted_old
    mcgfmc_standing <- mcgfmc_standing_old
    pmc <- pmc_old
    prec_sum0 <- prec_cumulative_old
    drying <- canopy_drying_old
    # Use first year in data for matted to standing transition date and adjust
    # between Northern or Southern Hemisphere (S_HEMISPHERE = 0 or 1 resp.).
    # Does not account for fire seasons continuous across multiple years.
    DATE_GRASS_STANDING <- make_date(
        dt[1, yr] + S_HEMISPHERE,
        MON_STANDING,
        DAY_STANDING
    )
    dt_stnyr_list <- list()  # List of one row output data tables.
    ### Loop over every row of weather data ###
    for (i in 1:nrow(dt)) {
        cur <- copy(dt[i])
        ### Update canopy variables ###
        CANOPY <- canopy_intercept(cur$prec, prec_sum0, drying)
        prec_sum0 <- CANOPY[1]
        drying <- CANOPY[2]
        prec_sum <- prec_sum0 + cur$prec
        cur$prec_cumulative <- prec_sum
        cur$canopy_drying <- drying
        if (DEBUG) {
            cur$prec_cumulative_prev <- prec_sum0
        }
        ### Calculate new pine components ###
        FFMC <- fine_fuel_moisture_code(
            mc0 = mcffmc,
            temp = cur$temp,
            rh = cur$rh,
            ws = cur$ws,
            prec = cur$prec,
            prec_sum0 = prec_sum0
        )
        DMC <- duff_moisture_code(
            mc0 = mcdmc,
            hr = cur$hr,
            temp = cur$temp,
            rh = cur$rh,
            prec = cur$prec,
            sr = cur$sunrise,
            ss = cur$sunset,
            prec_sum0 = prec_sum0
        )
        DC <- drought_code(
            mc0 = mcdc,
            hr = cur$hr,
            temp = cur$temp,
            prec = cur$prec,
            sr = cur$sunrise,
            ss = cur$sunset,
            prec_sum0 = prec_sum0
        )
        # Set values for output.
        mcffmc <- FFMC[[1]]
        cur$mcffmc <- mcffmc
        # Convert to moisture code for output, but loop over moisture contents.
        cur$ffmc <- mcffmc_to_ffmc(mcffmc)
        if (DEBUG) {
            cur$prec_ffmc <- FFMC[[2]]
            cur$mc_r_ffmc <- FFMC[[3]]
            cur$e_w_ffmc <- FFMC[[4]]
            cur$e_d_ffmc <- FFMC[[5]]
            cur$k_ffmc <- FFMC[[6]]
        }
        mcdmc <- DMC[[1]]
        cur$dmc <- mcdmc_to_dmc(mcdmc)
        if (DEBUG) {
            cur$prec_dmc <- DMC[[2]]
            cur$b <- DMC[[3]]
            cur$mc_r_dmc <- DMC[[4]]
            cur$k_dmc <- DMC[[5]]
        }
        mcdc <- DC[[1]]
        cur$dc <- mcdc_to_dc(mcdc)
        if (DEBUG) {
            cur$prec_dc <- DC[[2]]
            cur$mc_r_dc <- DC[[3]]
            cur$k_dc <- DC[[4]]
        }
        # Indices.
        cur$isi <- initial_spread_index(cur$ffmc, cur$ws)
        cur$bui <- buildup_index(cur$dmc, cur$dc)
        cur$fwi <- fire_weather_index(cur$isi, cur$bui)
        cur$dsr <- daily_severity_rating(cur$fwi)
        ### Calculate new grassland components ###
        GFMC_M <- grassland_fuel_moisture_code(
            mc0 = mcgfmc_matted,
            temp = cur$temp,
            rh = cur$rh,
            ws = cur$ws,
            prec = cur$prec,
            solrad = cur$solrad,
            gfl = cur$grass_fuel_load,
            standing = FALSE
        )
        GFMC_S <- grassland_fuel_moisture_code(
            mc0 = mcgfmc_standing,
            temp = cur$temp,
            rh = cur$rh,
            ws = cur$ws,
            prec = cur$prec,
            solrad = cur$solrad,
            gfl = cur$grass_fuel_load,
            standing = TRUE
        )
        # Always output both matted and standing versions in case of restart.
        mcgfmc_matted <- GFMC_M[[1]]
        cur$mcgfmc_matted <- mcgfmc_matted
        if (DEBUG) {
            cur$mc_r_gfmc_m <- GFMC_M[[2]]
            cur$temp_g_m <- GFMC_M[[3]]
            cur$rh_g_m <- GFMC_M[[4]]
            cur$e_w_gfmc_m <- GFMC_M[[5]]
            cur$e_d_gfmc_m <- GFMC_M[[6]]
            cur$k_gfmc_m <- GFMC_M[[7]]
        }
        mcgfmc_standing <- GFMC_S[[1]]
        cur$mcgfmc_standing <- mcgfmc_standing
        if (DEBUG) {
            cur$mc_r_gfmc_s <- GFMC_S[[2]]
            cur$temp_g_s <- GFMC_S[[3]]
            cur$rh_g_s <- GFMC_S[[4]]
            cur$e_w_gfmc_s <- GFMC_S[[5]]
            cur$e_d_gfmc_s <- GFMC_S[[6]]
            cur$k_gfmc_s <- GFMC_S[[7]]
        }
        # Check if matted to standing transition happened already.
        if (GRASS_TRANSITION && cur$date < DATE_GRASS_STANDING) {
            standing <- FALSE
            mcgfmc <- mcgfmc_matted
        } else {
            standing <- TRUE
            mcgfmc <- mcgfmc_standing
        }
        cur$gfmc <- mcgfmc_to_gfmc(mcgfmc, cur$ws, cur$percent_cured)
        cur$gsi <- grassland_spread_index(
            mcgfmc = mcgfmc,
            ws = cur$ws,
            cur = cur$percent_cured,
            standing = standing
        )
        cur$gfwi <- grassland_fire_weather_index(cur$gsi, cur$grass_fuel_load)
        ### Calculate new peatland components ###
        PMC <- peatland_moisture_code(
            pmc0 = pmc,
            temp = cur$temp,
            prec = cur$prec,
            solrad = cur$solrad,
            prec_sum0 = prec_sum0
        )
        pmc <- PMC[[1]]
        cur$pmc <- PMC[[1]]
        if (DEBUG) {
            cur$prec_pmc <- PMC[[2]]
            cur$sy <- PMC[[3]]
            cur$aet_pmc <- PMC[[4]]
        }
        # cur$psi <- peatland_spread_index(cur$pmc, cur$isi)
        ### Prepare for next row ###
        prec_sum0 <- prec_sum
        dt_stnyr_list <- append(dt_stnyr_list, list(cur))
    }
    # Combine by row the list of output data tables all at once.
    return(rbindlist(dt_stnyr_list))
}

#' Calculate hourly FWI indices from an hourly weather stream
#'
#' @param    df_wx                  Dataframe or data table of hourly weather
#'                                      stream, columns:
#'                                      [id], lat, long, [timezone], yr, mon,
#'                                      day, hr, temp, rh, ws, prec, [solrad],
#'                                      [percent_cured], [grass_fuel_load]
#' @param    timezone               UTC offset [h], NA for column provided
#'                                      in df_wx (default NA)
#' @param    ffmc_old               Previous FFMC value, NA for input in
#'                                      mcffmc_old instead (default 85)
#' @param    mcffmc_old             Previous mcffmc value [%], NA for input
#'                                      in ffmc_old instead (default NA)
#' @param    dmc_old                Previous DMC value (default 6)
#' @param    dc_old                 Previous DC value (default 15)
#' @param    mcgfmc_matted_old      Previous matted mcgfmc value [%] (default
#'                                      is mcffmc equivalent to FFMC = 85)
#' @param    mcgfmc_standing_old    Previous standing mcgfmc value [%] (default
#'                                      is mcffmc equivalent to FFMC = 85)
#' @param    pmc_old                Previous PMC value (default 10)
#' @param    prec_cumulative_old    Previous cumulative precipitation this
#'                                      rainfall [mm] (default 0)
#' @param    canopy_drying_old      Previous canopy drying (default 0)
#' @param    silent                 Suppresses informative print statements
#'                                      (default False)
#' @param    round_out              Number of decimal places to round output
#'                                      to, NA for no rounding (default 4)
#' @return                          Dataframe or data table with hourly FWI
#'                                      components
hfwi <- function(
    df_wx,
    timezone = NA,
    ffmc_old = FFMC_DEFAULT,
    mcffmc_old = NA,
    dmc_old = DMC_DEFAULT,
    dc_old = DC_DEFAULT,
    mcgfmc_matted_old = ffmc_to_mcffmc(FFMC_DEFAULT),
    mcgfmc_standing_old = ffmc_to_mcffmc(FFMC_DEFAULT),
    pmc_old = PMC_DEFAULT,
    prec_cumulative_old = 0,
    canopy_drying_old = 0,
    silent = FALSE,
    round_out = 4
) {
    if (!silent) {
        writeLines(paste0("\n########\nFWI2025 (", version(), ")\n"))
    }
    # Check df_wx class for data.frame or data.table.
    wasDT <- is.data.table(df_wx)
    if (wasDT) {
        dt <- copy(df_wx)
    }
    else if (is.data.frame(df_wx)) {
        dt <- copy(df_wx)
        setDT(dt)
    }
    else {
        stop("Input df_wx needs to be a data.frame or data.table!")
    }
    # Convert all column names to lower case.
    names(dt) <- tolower(names(dt))
    cols_in <- names(dt)
    ### Check for required columns ###
    cols_req <- c("lat", "long", "yr", "mon", "day", "hr",
                  "temp", "rh", "ws", "prec")
    for (col in cols_req) {
        if (!col %in% cols_in) {
            stop(paste("Missing required input column:", col))
        }
    }
    ### Check for optional columns ###
    if (is.na(timezone) || timezone == "NA") {
        if (!"timezone" %in% cols_in) {
            stop(paste("Either provide a timezone column in df_wx or specify",
                       "function argument in hfwi()"))
        }
    }
    else {
        dt[, timezone := as.numeric(..timezone)]
    }
    # `id` and `minute` columns have placeholders if not provided.
    had_id <- "id" %in% cols_in
    had_minute <- "minute" %in% cols_in
    if (!had_id) dt[, id := "STN"]
    if (!had_minute) dt[, minute := 0]
    if (!"grass_fuel_load" %in% cols_in) {
        dt[, grass_fuel_load := DEFAULT_GRASS_FUEL_LOAD]
    }
    # Check for optional columns that can be calculated.
    had_timestamp <- "timestamp" %in% cols_in
    had_date <- "date" %in% cols_in
    if (!had_timestamp) {
        # `timezone` column is used for UTC offset instead of `timestamp`.
        dt[, timestamp := make_datetime(yr, mon, day, hr, minute)]
    }
    if (!had_date) {
        dt[, date := make_date(yr, mon, day)]
    }
    if (!"percent_cured" %in% cols_in) {
        dt[, percent_cured := grassland_curing(yr, mon, day)]
    }
    if (!"solrad" %in% cols_in) {
        need_solrad <- TRUE
    }
    else {
        need_solrad <- FALSE
    }
    ### Warn for columns that will be overridden ###
    cols_ovrt <- c("sunrise", "sunset", "sunlight_hours")
    for (col in cols_ovrt) {
        if (col %in% cols_in) {
            warning(paste(col, "will be overwritten"))
        }
    }
    ### Check for input values outside valid ranges ###
    if (class(dt$timezone) == "character") {
        stop("UTC offset (timezone) should be a numeric, not character")
    }
    stopifnot(all(dt$rh >= 0 & dt$rh <= 100))
    stopifnot(all(dt$ws >= 0))
    stopifnot(all(dt$prec >= 0))
    if (!all(dt$prec == round(dt$prec, 1))) {
        rounded_prec <- TRUE
        prec_og <- dt$prec
        # Rounding by *10/10 is better than round(, 1), but still not perfect
        # due to floating point representation. Might vary w.r.t. C and Python.
        dt$prec <- round(10*dt$prec) / 10
        warning(paste("Precipitation rounded to nearest 0.1 mm in",
                      "calculations but preserved as provided in output\n"))
    }
    else {
        rounded_prec <- FALSE
    }
    stopifnot(all(dt$mon >= 1 & dt$mon <= 12))
    stopifnot(all(dt$day >= 1 & dt$day <= 31))
    stopifnot(dt$solrad >= 0)
    stopifnot(dt$grass_fuel_load > 0)
    stopifnot(dt$percent_cured >= 0 & dt$percent_cured <= 100)
    if (is.na(mcffmc_old)) {
        if (is.na(ffmc_old)) {
            stop("Either ffmc_old OR mcffmc_old should be NA, not both")
        }
        else {
            if (!(ffmc_old >= 0 && ffmc_old <= 101)) {
                stop("ffmc_old must be between 0-101")
            }
            else {
                mcffmc <- ffmc_to_mcffmc(ffmc_old)
            }
        }
    }
    else {
        if (is.na(ffmc_old)) {
            if (!(mcffmc_old >= 0 && mcffmc_old <= 250)) {
                stop("mcffmc_old must be between 0-250%")
            }
            else {
                mcffmc <- mcffmc_old
            }
        }
        else {
            stop("One of ffmc_old OR mcffmc_old should be NA, not neither")
        }
    }
    stopifnot(dmc_old >= 0)
    stopifnot(dc_old >= 0)
    stopifnot(mcgfmc_matted_old >= 0)
    stopifnot(mcgfmc_standing_old >= 0)
    stopifnot(pmc_old >= -10)
    ### Print message with the startup values used ###
    if (!silent) {
        writeLines("Startup values used:")
        if (is.na(ffmc_old)) {
            writeLines(paste(
                "FFMC = NA and mcffmc =",
                round(mcffmc_old, 4),
                "%"
            ))
        }
        else if (is.na(mcffmc_old)) {
            writeLines(paste("FFMC =", round(ffmc_old, 4), "and mcffmc = NA"))
        }
        writeLines(paste("DMC =", round(dmc_old, 4), "and DC =",
                         round(dc_old, 4)))
        writeLines(paste(
            "mcgfmc matted =",
            round(mcgfmc_matted_old, 4),
            "% and standing =",
            round(mcgfmc_standing_old, 4),
            "%"
        ))
        writeLines(paste("PMC =", round(pmc_old, 4)))
        writeLines(paste(
            "cumulative precipitation =",
            round(prec_cumulative_old, 4),
            "mm and canopy drying =",
            canopy_drying_old,
            "\n"
        ))
    }
    ### Loop over every station year if not continuous multiyear data ###
    dt_out_list <- list()
    for (stn in unique(dt$id)) {
        dt_id <- dt[id == stn]
        split <- unique(dt_id$yr)
        if (CONTINUOUS_MULTIYEAR) {
            split <- 1  # Reduce loop to one pass.
        }
        for (y in split) {
            dt_yr <- dt_id[yr == y, ]
            if (CONTINUOUS_MULTIYEAR) {
                dt_yr <- copy(dt_id)
            }
            if (!silent && !CONTINUOUS_MULTIYEAR) {
                writeLines(paste0("Running ", stn, " for ", y))
            }
            else if (!silent && CONTINUOUS_MULTIYEAR) {
                writeLines(paste0("Running station ", stn))
            }
            dt_yr <- sun_times(dt_yr, DRYING_DAY_ZA, need_solrad)
            dt_yr <- .hfwi_stnyr(
                df_stnyr = dt_yr,
                mcffmc_old = mcffmc,
                dmc_old = dmc_old,
                dc_old = dc_old,
                mcgfmc_matted_old = mcgfmc_matted_old,
                mcgfmc_standing_old = mcgfmc_standing_old,
                pmc_old = pmc_old,
                prec_cumulative_old = prec_cumulative_old,
                canopy_drying_old = canopy_drying_old
            )
            dt_out_list <- rbind(dt_out_list, list(dt_yr))
        }
    }
    dt_out <- rbindlist(dt_out_list)
    ### Remove added optional/placeholder variables ###
    if (!had_id) dt_out <- dt_out[, -c("id")]
    if (!had_minute) dt_out <- dt_out[, -c("minute")]
    if (!had_timestamp) dt_out <- dt_out[, -c("timestamp")]
    if (!had_date) dt_out <- dt_out[, -c("date")]
    if (rounded_prec) dt_out$prec <- prec_og
    ### Round decimal places of output columns ###
    if (!(is.na(round_out) || round_out == "NA")) {
        cols_out <- c("sunrise", "sunset", "sunlight_hours", "prec_cumulative",
                      "canopy_drying", "mcffmc", "ffmc", "dmc", "dc", "isi",
                      "bui", "fwi", "dsr", "mcgfmc_matted", "mcgfmc_standing",
                      "gfmc", "gsi", "gfwi", "pmc")
        if (!"solrad" %in% cols_in) cols_out <- c('solrad', cols_out)
        if (!"percent_cured" %in% cols_in) {
            cols_out <- c('percent_cured', cols_out)
        }
        if (!"grass_fuel_load" %in% cols_in) {
            cols_out <- c('grass_fuel_load', cols_out)
        }
        set(
            dt_out,
            j = cols_out,
            value = round(dt_out[, ..cols_out], as.integer(round_out))
        )
    }
    # Convert back to input df_wx class if applicable.
    if (!wasDT) {
        setDF(dt_out)
    }
    if (!silent) {
        writeLines("########\n")
    }
    return(dt_out)
}

# Alias for hfwi().
hFWI <- hfwi


### Command line file execution (Rscript) #####################################

# Run hfwi() by command line via Rscript
# Required arguments: input csv, output csv.
# Optional arguments: timezone, ffmc_old, mcffmc_old, dmc_old, dc_old,
#                     mcgfmc_matted_old, mcgfmc_standing_old, pmc_old,
#                     prec_cumulative, canopy_drying, round_out, silent.
if ("--args" %in% commandArgs() && sys.nframe() == 0) {
    args <- commandArgs(trailingOnly = TRUE)
    if (length(args) < 2) {
        stop("at least 2 arguments required: input csv and output csv")
    }
    ### Process arguments by position ###
    input <- args[1]
    output <- args[2]
    if (length(args) >= 3) timezone <- args[3]
    else timezone <- NA
    if (length(args) >= 4) ffmc_old <- as.numeric(args[4])
    else ffmc_old <- FFMC_DEFAULT
    if (length(args) >= 5) mcffmc_old <- as.logical(args[5])
    else mcffmc_old <- NA
    if (length(args) >= 6) dmc_old <- as.numeric(args[6])
    else dmc_old <- DMC_DEFAULT
    if (length(args) >= 7) dc_old <- as.numeric(args[7])
    else dc_old <- DC_DEFAULT
    if (length(args) >= 8) mcgfmc_matted_old <- as.numeric(args[8])
    else mcgfmc_matted_old <- ffmc_to_mcffmc(FFMC_DEFAULT)
    if (length(args) >= 9) mcgfmc_standing_old <- as.numeric(args[9])
    else mcgfmc_standing_old <- ffmc_to_mcffmc(FFMC_DEFAULT)
    if (length(args) >= 10) pmc_old <- as.numeric(args[10])
    else pmc_old <- PMC_DEFAULT
    if (length(args) >= 11) prec_cumulative_old <- as.numeric(args[11])
    else prec_cumulative_old <- 0
    if (length(args) >= 12) canopy_drying_old <- as.numeric(args[12])
    else canopy_drying_old <- 0
    if (length(args) >= 13) silent <- as.logical(args[13])
    else silent <- FALSE
    if (length(args) >= 14) round_out <- args[14]
    else round_out <- 4
    if (length(args) >= 15) warning("Too many input arguments, some unused")
    ### Run hfwi() ###
    df_in <- read.csv(input)
    if (!silent) {
        writeLines(paste("\nOpening input file >>> ", input))
    }
    df_out <- hfwi(
        df_wx = df_in,
        timezone = timezone,
        ffmc_old = ffmc_old,
        mcffmc_old = mcffmc_old,
        dmc_old = dmc_old,
        dc_old = dc_old,
        mcgfmc_matted_old = mcgfmc_matted_old,
        mcgfmc_standing_old = mcgfmc_standing_old,
        pmc_old = pmc_old,
        prec_cumulative_old = prec_cumulative_old,
        canopy_drying_old = canopy_drying_old,
        silent = silent,
        round_out = round_out
    )
    write.csv(df_out, output, row.names = FALSE)
}
