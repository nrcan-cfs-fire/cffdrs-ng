#' Computes hourly FWI indices for an input hourly weather stream

### Import packages ###
library(lubridate)
library(data.table)

# Import from other CFFDRS code files
source("util.r")

### Variable Definitions ###
# Only change these if you know what you are doing, or
# reach out to the CFS Fire Danger Group for more info

# Startup moisture code values
FFMC_DEFAULT <- 85.0
DMC_DEFAULT <- 6.0
DC_DEFAULT <- 15.0

# Canopy intercept
PREC_MIN_FFMC <- 0.5
PREC_MIN_DMC <- 1.5
PREC_MIN_DC <- 2.8

# Drying variables
DMC_REGRESSION <- 2.22e-4
DC_REGRESSION <- 1.5e-2
DMC_OFFSET_TEMP <- 0.0
DC_OFFSET_TEMP <- 0.0

# Grassland fuel load (grass_fuel_load, kg/m^2)
DEFAULT_GRASS_FUEL_LOAD <- 0.35

# Transition from matted to standing grass in a calendar year (default July 1st)
GRASS_TRANSITION <- TRUE  # default TRUE, FALSE for GFMC to always be standing
MON_STANDING <- 7
DAY_STANDING <- 1

# For input data that can't be split by year (i.e. data runs between Dec 31 - Jan 1)
# If TRUE, every station's data needs to be sequential (one continuous run)
CONTINUOUS_MULTIYEAR <- FALSE  # default FALSE, TRUE to not split by year

### Functions ###

#' Calculate effective precipitation after applying any canopy intercept
#'
#' @param prec       Hourly precipitation (mm)
#' @param prec_sum   Cumulative precipitation since start of rain (mm)
#' @param threshold  Canopy intercept threshold (mm)
#' @param subtract   Canopy intercept reduction (mm)
#' @param rate       Canopy intercept precipitation scaling
#' @return           Moisture code specific effective precipitation (mm)
prec_effective <- function(prec, prec_sum, threshold, subtract, rate) {
  if (round(prec + prec_sum, 1) <= threshold) {
    # Not enough rain to saturate canopy.
    return(0)
  }
  else if (round(prec_sum, 1) > threshold) {
    # Already saturated canopy previously.
    return(prec * rate)
  }
  else {
    # Canopy just saturated this timestep, apply intercept.
    return((prec_sum+prec)*rate - subtract)
  }
}

# Calculate number of drying "units" this hour contributes
drying_units <- function() {  # temp, rh, ws, rain, solrad
  # for now, just add 1 drying "unit" per hour
  return(1.0)
}

rain_since_intercept_reset <- function(rain, canopy) {
  # for now, want 5 "units" of drying (which is 1 per hour to start)
  TARGET_DRYING_SINCE_INTERCEPT <- 5.0
  # if raining, reset drying
  if (round(rain, 1) > 0 || canopy$rain_total_prev == 0) {
    canopy$drying_since_intercept <- 0.0
  } else {
    canopy$drying_since_intercept <- canopy$drying_since_intercept + drying_units()
    if (canopy$drying_since_intercept >= TARGET_DRYING_SINCE_INTERCEPT) {
      # reset rain if intercept reset criteria met
      canopy$rain_total_prev <- 0.0
      canopy$drying_since_intercept <- 0.0
    }
  }
  return(canopy)
}

# Fine Fuel Moisture Code (FFMC) to fine fuel moisture content (%) conversion
ffmc_to_mcffmc <- function(ffmc) {
  C_FFMC <- 14875 / 101
  return(C_FFMC * (101 - ffmc) / (59.5 + ffmc))
}

# fine fuel moisture content (%) to FFMC
mcffmc_to_ffmc <- function(mcffmc) {
  C_FFMC <- 14875 / 101
  return(59.5 * (250 - mcffmc) / (C_FFMC + mcffmc))
}

# Duff Moisture Code (DMC) to duff moisture content (%)
dmc_to_mcdmc <- function(dmc) {
  return((280 / exp(dmc / 43.43)) + 20)
}

# duff moisture content (%) to DMC
mcdmc_to_dmc <- function(mcdmc) {
  return(43.43 * log(280 / (mcdmc - 20)))
}

# Drought Code (DC) to DC moisture content(%)
dc_to_mcdc <- function(dc) {
  return(400 * exp(-dc / 400))
}

# DC moisture content (%) to DC
mcdc_to_dc <- function(mcdc) {
  return(400 * log(400 / mcdc))
}

#' Calculate hourly fine fuel moisture content (%)
#'
#' @param mc_0            Previous fine fuel moisture content (%)
#' @param temp            Hourly temperature (°C)
#' @param rh              Hourly relative humidity (%)
#' @param ws              Hourly wind speed (km/h)
#' @param prec            Hourly precipitation (mm)
#' @param prec_sum        Cumulative precipitation since start of rain (mm)
#' @param delta_t         Duration of timestep (hr, default 1.0)
#' @return                Hourly fine fuel moisture content (%)
fine_fuel_moisture_code <- function(
  mc_0,
  temp,
  rh,
  ws,
  prec,
  prec_sum,
  delta_t = 1
) {
  ### calculate effective precipitation ###
  prec_ffmc <- prec_effective(prec, prec_sum, PREC_MIN_FFMC, PREC_MIN_FFMC, 1)
  ### calculate moisture content after rain ###
  if (prec_ffmc > 0) {
    var0 <- prec_ffmc * exp(-100/(251-mc_0)) * (1-exp(-6.93/prec_ffmc))
    mc_r <- mc_0 + 42.5*var0
    if (mc_0 > 150) {
      mc_r <- mc_r + 1.5e-3*(mc_0-150)^2*sqrt(prec_ffmc)
    }
    # Cap fine fuel moisture content at 250%.
    if (mc_r > 250) {
      mc_r <- 250
    }
  }
  else {
    mc_r <- mc_0
  }
  ### calculate drying phase (drying or wetting) ###
  e_1 <- 0.18 * (21.1-temp) * (1-(exp(-0.115*rh)))
  e_w <- 0.618*(rh^0.753) + (10*exp((rh-100)/10)) + e_1
  e_d <- 0.942*(rh^0.679) + (11*exp((rh-100)/10)) + e_1
  if (mc_r < e_w) {  # mc below equilibrium, wet by adsorption
    eta <- (100-rh) / 100
    k_0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
    k <- 0.1158 * exp(0.0365*temp) * k_0
    mc <- e_w + (mc_r-e_w)*(10^(-k*delta_t))
  }
  else if (mc_r <= e_d) {  # mc at equilibrium, no change after precipitation
    mc <- mc_r
  }
  else {  # mc above equilibrium, dry by evaporation
    eta <- rh / 100
    k_0 <- 0.424*(1-eta^1.7) + 0.0694*sqrt(ws)*(1-eta^8)
    k <- 0.1158 * exp(0.0365*temp) * k_0
    mc <- e_d + (mc_r-e_d)*(10^(-k*delta_t))
  }
  return(mc)
}

#' Calculate duff moisture content
#'
#' @param last_mcdmc             Previous duff moisture content (%)
#' @param hr                     Time of day (hr)
#' @param temp                   Temperature (Celcius)
#' @param rh                     Relative Humidity (%)
#' @param prec                   Hourly precipitation (mm)
#' @param sunrise                Sunrise (hr)
#' @param sunset                 Sunset (hr)
#' @param prec_cumulative_prev   Cumulative precipitation since start of rain (mm)
#' @param time_increment         Duration of timestep (hr, default 1.0)
#' @return                       Hourly duff moisture content (%)
duff_moisture_code <- function(
  last_mcdmc,
  hr,
  temp,
  rh,
  prec,
  sunrise,
  sunset,
  prec_sum,
  time_increment = 1.0
) {
  # wetting
  rw <- prec_effective(prec, prec_sum, PREC_MIN_DMC, 1.27, 0.92)

  last_dmc <- mcdmc_to_dmc(last_mcdmc)
  if (last_dmc <= 33) {
    b <- 100.0 / (0.3 * last_dmc + 0.5)
  } else if (last_dmc <= 65) {
    b <- -1.3 * log(last_dmc) + 14.0
  } else {
    b <- 6.2 * log(last_dmc) - 17.2
  }

  mr <- last_mcdmc + (1e3 * rw) / (b * rw + 48.77)

  if (mr > 300.0) {
    mr <- 300.0
  }

  # drying
  # since sunset can be > 24, check hr + 24 (ignoring change between days)
  if ((hr >= sunrise && hr <= sunset) ||
    (hr < 6 && (hr + 24 >= sunrise && hr + 24 <= sunset))) {  # daytime
    if (round(temp, 1) < 0) {
      temp <- 0.0
    }
    rk <- DMC_REGRESSION * (temp + DMC_OFFSET_TEMP) * (100.0 - rh)
    invtau <- rk / 43.43
    mcdmc <- (mr - 20.0) * exp(-time_increment * invtau) + 20.0
  } else {  # nighttime
    mcdmc <- mr
  }

  if (mcdmc > 300.0) {
    mcdmc <- 300.0
  }

  return(mcdmc)
}

#' Calculate drought code moisture content
#'
#' @param last_mcdc              Previous drought code moisture content (%)
#' @param hr                     Time of day (hr)
#' @param temp                   Temperature (Celcius)
#' @param prec                   Hourly precipitation (mm)
#' @param sunrise                Sunrise (hr)
#' @param sunset                 Sunset (hr)
#' @param prec_cumulative_prev   Cumulative precipitation since start of rain (mm)
#' @param time_increment         Duration of timestep (hr, default 1.0)
#' @return                       Hourly drought code moisture content (%)
drought_code <- function(
  last_mcdc,
  hr,
  temp,
  prec,
  sunrise,
  sunset,
  prec_sum,
  time_increment = 1.0
) {
  # wetting
  rw <- prec_effective(prec, prec_sum, PREC_MIN_DC, 1.27, 0.83)

  mr <- last_mcdc + 3.937 * rw / 2.0

  if (mr > 400.0) {
    mr <- 400.0
  }

  # drying
  # since sunset can be > 24, check hr + 24 (ignoring change between days)
  if ((hr >= sunrise && hr <= sunset) ||
    (hr < 6 && (hr + 24 >= sunrise && hr + 24 <= sunset))) {  # daytime
    if (round(temp, 1) > 0) {
      pe <- DC_REGRESSION * (temp + DC_OFFSET_TEMP) + 3.0 / 16.0
    } else {
      pe <- 0
    }
    invtau <- pe / 400.0
    mcdc <- mr * exp(-time_increment * invtau)
  } else {  # nighttime
    mcdc <- mr
  }

  if (mcdc > 400.0) {
    mcdc <- 400.0
  }

  return(mcdc)
}

#' Calculate Initial Spread Index (ISI)
#'
#' @param ws              Wind Speed (km/h)
#' @param ffmc            Fine Fuel Moisure Code
#' @return                Initial Spread Index
initial_spread_index <- function(ws, ffmc) {
  fm <- ffmc_to_mcffmc(ffmc)
  fw <- ifelse(40 <= round(ws),
    12 * (1 - exp(-0.0818 * (ws - 28))),
    exp(0.05039 * ws)
  )
  ff <- 91.9 * exp(-0.1386 * fm) * (1.0 + (fm^5.31) / 4.93e07)
  isi <- 0.208 * fw * ff
  return(isi)
}

#' Calculate Build-up Index (BUI)
#'
#' @param dmc             Duff Moisture Code
#' @param dc              Drought Code
#' @return                Build-up Index
buildup_index <- function(dmc, dc) {
  bui <- ifelse(dmc == 0 & dc == 0,
    0,
    0.8 * dc * dmc / (dmc + 0.4 * dc)
  )
  # use ifelse so table works still
  bui <- ifelse(bui < dmc,
    {
      p <- (dmc - bui) / dmc
      cc <- 0.92 + ((0.0114 * dmc)^1.7)
      dmc - cc * p
    },
    bui
  )
  bui <- ifelse(bui <= 0, 0, bui)
  return(bui)
}

#' Calculate Fire Weather Index (FWI)
#'
#' @param isi             Initial Spread Index
#' @param bui             Build-up Index
#' @return                Fire Weather Index
fire_weather_index <- function(isi, bui) {
  bb <- (0.1 * isi
    * ifelse(bui > 80,
      1000 / (25 + 108.64 / exp(0.023 * bui)),
      0.626 * (bui^0.809) + 2
    )
  )
  fwi <- ifelse(bb <= 1,
    bb,
    exp(2.72 * ((0.434 * log(bb))^0.647))
  )
  return(fwi)
}

daily_severity_rating <- function(fwi) {
  return(0.0272 * (fwi^1.77))
}

#' Calculate Hourly Grass Fuel Moisture. Needs to be converted to get GFMC.
#'
#' @param lastmc          Previous grass fuel moisture (percent)
#' @param temp            Temperature (Celcius)
#' @param rh              Relative Humidity (percent, 0-100)
#' @param ws              Wind Speed (km/h)
#' @param rain            Rainfall (mm)
#' @param solrad          Solar radiation (kW/m^2)
#' @param load            Grassland Fuel Load (kg/m^2)
#' @return                Grass Fuel Moisture (percent)
hourly_grass_fuel_moisture <- function(
  lastmc,
  temp,
  rh,
  ws,
  rain,
  solrad,
  load,
  time_increment = 1.0
) {
  # MARK II of the model (2016) wth new solar rad model specific to grass
  #
  # DRF of 1/16.1 comes from reducting the standard response time curve
  # at 26.7C, 20%RH, 2 km/h to 0.85hr.
  #
  # bmw

  rf <- 0.27
  drf <- 0.389633
  # use moisture directly instead of converting to/from ffmc
  # expects any rain intercept to already be applied
  mo <- lastmc
  if (rain != 0) {
    mo <- mo + (rain / load * 100.0)
    if (mo > 250.0) {
      mo <- 250.0
    }
  }
  # fuel temp from CEVW*/
  tf <- temp + 17.9 * solrad * exp(-0.034 * ws)
  # fuel humidity
  if (tf > temp) {
    rhf <- (rh * 6.107 * (10.0^(7.5 * temp / (temp + 237.0))) /
      (6.107 * (10.0^(7.5 * tf / (tf + 237.0)))))
  } else {
    rhf <- rh
  }
  # 18.85749879,18.85749879,7.77659602,21.24361786,19.22479551,19.22479551
  # duplicated in both formulas, so calculate once
  e1 <- rf * (26.7 - tf) * (1.0 - (1.0 / exp(0.115 * rhf)))
  # GRASS EMC
  ed <- 1.62 * (rhf^0.532) + (13.7 * exp((rhf - 100) / 13.0)) + e1
  ew <- 1.42 * (rhf^0.512) + (12.0 * exp((rhf - 100) / 18.0)) + e1

  moed <- mo - ed
  moew <- mo - ew

  e <- NULL
  a1 <- NULL
  m <- NULL
  moe <- NULL

  if (moed == 0 || (moew >= 0 && moed < 0)) {
    m <- mo
    if (moed == 0) {
      e <- ed
    }
    if (moew >= 0) {
      e <- ew
    }
  } else {
    if (moed > 0) {
      a1 <- rhf / 100.0
      e <- ed
      moe <- moed
    } else {
      a1 <- (100.0 - rhf) / 100.0
      e <- ew
      moe <- moew
    }
    if (a1 < 0) {
      #avoids complex number in a1^1.7 xkd calculation
      a1 <- 0
    }
    xkd <- 0.424 * (1 - a1^1.7) + (0.0694 * sqrt(ws) * (1 - a1^8))
    xkd <- xkd * drf * exp(0.0365 * tf)
    m <- e + moe * exp(-1.0 * log(10.0) * xkd * time_increment)
  }
  return(m)
}

Pign <- function(mc, wind2m, Cint, Cmc, Cws) {
  #  Thisd is the general standard form for the probability of sustained flaming models for each FF cover type
  #     here :
  #       mc is cured moisture (%) in the litter fuels being ignited
  #       wind2m (km/h)  is the estimated 2 metre standard height for wind at hte site of the fire ignition
  #       Cint, Cmc and Cws   are coefficients for the standard Pign model form for a given FF cover type

  #       return >> is the Probability of Sustained flaming from a single small flaming ember/brand
  Prob <- 1.0 / (1.0 + exp(-1.0 * (Cint + Cmc * mc + Cws * wind2m)))

  return(Prob)
}

curing_factor <- function(cur) {
  # cur is the percentage cure of the grass fuel complex.  100= fully cured
  #   ....The OPPOSITE (100-x) of greenness...

  #    This is the Cruz et al (2015) model with the original precision of the coefficent estimates
  #    and as in CSIRO code:https://research.csiro.au/spark/resources/model-library/csiro-grassland-models/
  cf <- ifelse(cur >= 20.0,
    1.036 / (1 + 103.989 * exp(-0.0996 * (cur - 20))),
    0.0
  )
  return(cf)
}

mcgfmc_to_gfmc <- function(mc, cur, wind) {
  #   THIS is the way to get the CODE value from cured grassland moisture
  #     IT takes fully cured grass moisture  (from the grass moisture model (100% cured)  (from the FMS...updated version of Wotton 2009)
  #        and a estimate of the fuel complex curing (as percent cured)
  #        and estimated wind speed (necessary for a calc
  #     and calculated the probability of sustainable flaming ignition  (a funciton of MC  and wind)
  #     THEN it accounts for curing effect on probability of fire spread sustainability, using the curing factor from Cruz et al (2015) for grass
  #     THEN from this calcuates an 'effective moisture content' which is the moisture content that would be required to achieve
  #        the curing adjusted probabiltiy of sustained flaming if one were calcuating it directly through the standard Pign equation.
  #     and THEN converts this effective moisture content to a CODE value via the FF-scale the FFMC uses for consistency

  #     relies on models of:
  #        Prob of sustained flaming for grass model (PsusF(grass)
  #        and  the curing_factor  function
  #        AND and estiamte of open 10 m to 2 m wind reduction (0.75)...hardcoded in here now.....

  # MC is moisture content (%)
  # cur=percent curing of the grassland  (%)
  # wind=  10 m open wind (km/h)

  #     currently (NOv 2023) the coefficients for the PsusF(grass) models are hardcoded into the GFMC function
  wind2m_open_factor <- 0.75

  Intercept <- 1.49
  Cmoisture <- -0.11
  Cwind <- 0.075
  # GRASS: these coefficients (above) could change down the road .....explicitly coded in above*/
  # /* convert from 10 m wind in open to 2 m wind in open COULD be updated */
  wind2m <- wind2m_open_factor * wind

  probign <- Pign(mc, wind2m, Intercept, Cmoisture, Cwind)

  # /* adjust ignition diretctly with the curing function on ROS */
  newPign <- curing_factor(cur) * probign

  # /* now to back calc effective moisture - algebraically reverse the Pign equation*/
  # /* 250 is a saturation value just a check*/
  egmc <- ifelse(newPign > 0.0,
    (log(newPign / (1.0 - newPign)) - Intercept - Cwind * wind2m) / Cmoisture,
    250
  )

  if (egmc > 250.0) {
    egmc <- 250.0
  }
  return(mcffmc_to_ffmc(egmc))
}

matted_grass_spread_ROS <- function(ws, mc, cur) {
  #  /*  CUT grass  Rate  of spread from cheney 1998  (and new CSIRO grassland code
  #   We use this for MATTED grass in our post-winter context
  #   --ws=10 m open wind km/h
  #   --mc = moisture content in  cured grass  (%)
  #   --cur = percentage of grassland cured  (%)
  #   output should be ROS in m/min   */
  fw <- 16.67 * ifelse(ws < 5,
    0.054 + 0.209 * ws,
    1.1 + 0.715 * (ws - 5.0)**0.844
  )
  fm <- ifelse(mc < 12,
    exp(-0.108 * mc),
    ifelse(mc < 20.0 && round(ws) < 10.0,
      0.6838 - 0.0342 * mc,
      ifelse(mc < 23.9 && round(ws) >= 10.0,
        0.547 - 0.0228 * mc,
        0.0
      )
    )
  )
  if (fm < 0){
    fm <- 0.0
  }
  cf <- curing_factor(cur)
  return(fw * fm * cf)
}

standing_grass_spread_ROS <- function(ws, mc, cur) {
  #  /*  standing grass  Rate  of spread from cheney 1998  (and new CSIRO grassland code)
  #   We use this for standing grass in our post-winter context
  #   ITS only the WIND function that chnges here between cut and standing
  #   --ws=10 m open wind km/h
  #   --mc = moisture content in grass  (%)
  #   --cur = percentage of grassland cured  (%)
  #   output should be ROS in m/min   */
  fw <- 16.67 * ifelse(ws < 5,
    0.054 + 0.269 * ws,
    1.4 + 0.838 * (ws - 5.0)**0.844
  )
  # print_out <- c(mc,ws)
  # print(print_out)
  fm <- ifelse(mc < 12,
    exp(-0.108 * mc),
    ifelse(mc < 20.0 && round(ws) < 10.0,
      0.6838 - 0.0342 * mc,
      ifelse(mc < 23.9 && round(ws) >= 10.0,
        0.547 - 0.0228 * mc,
        0.0
      )
    )
  )
  if (fm < 0){
    fm <- 0.0
  }
  cf <- curing_factor(cur)
  return(fw * fm * cf)
}

#' Calculate Grassland Spread Index (GSI)
#'
#' @param ws              Wind Speed (km/h)
#' @param mc              Grass moisture content (percent)
#' @param cur             Degree of curing (percent, 0-100)
#' @param standing        Grass standing (True/False)
#' @return                Grassland Spread Index
grass_spread_index <- function(ws, mc, cur, standing) {
  #  So we don't have to transition midseason between standing and matted grass spread rate models
  #  We will simply scale   GSI   by the average of the   matted and standing spread rates
  #ros <- (matted_grass_spread_ROS(ws, mc, cur) + standing_grass_spread_ROS(ws, mc, cur)) / 2.0
  
  
  #now allowing switch between standing and matted grass
  ros <- NULL
  if (standing){
    #standing
    ros <- standing_grass_spread_ROS(ws, mc, cur)
  }
  else {
    #matted
    ros <- matted_grass_spread_ROS(ws, mc, cur)
  }
  
  return(1.11 * ros)
}

#' Calculate Grassland Fire Weather Index
#'
#' @param gsi               Grassland Spread Index
#' @param load              Grassland Fuel Load (kg/m^2)
#' @return                  Grassland Fire Weather Index
grass_fire_weather_index <- Vectorize(function(gsi, load) {
  # this just converts back to ROS in m/min
  ros <- gsi / 1.11
  Fint <- 300.0 * load * ros
  if (Fint > 100) {
    return(log(Fint / 60.0) / 0.14)
  } else {
    return(Fint / 25.0)
  }
})

#' Calculate hourly FWI indices from hourly weather stream for a single station.
#'
#' @param    w                    hourly values weather stream
#' @param    ffmc_old             previous value FFMC (this or mcffmc_old should be NA)
#' @param    mcffmc_old           previous value mcffmc (this or ffmc_old should be NA)
#' @param    dmc_old              previous value for DMC
#' @param    dc_old               previous value for DC
#' @param    mcgfmc_matted_old    previous value for matted mcgfmc
#' @param    mcgfmc_standing_old  previous value for standing mcgfmc
#' @param    prec_cumulative      cumulative precipitation this rainfall
#' @param    canopy_drying        consecutive hours of no rain
#' @return                        hourly values FWI and weather stream
.stnHFWI <- function(
  w,
  ffmc_old,
  mcffmc_old,
  dmc_old,
  dc_old,
  mcgfmc_matted_old,
  mcgfmc_standing_old,
  prec_cumulative,
  canopy_drying
) {
  if (!CONTINUOUS_MULTIYEAR && length(na.omit(unique(w$yr))) != 1) {
    # only a warning for cases where data extends between years
    # (e.g. southern hemisphere)
    warning("_stnHFWI() function received more than one year")
  }
  if (!is_sequential_hours(w, print_gaps = FALSE)) {
    stop("Expected sequential hourly weather this station year")
  }
  if (length(na.omit(unique(w$id))) != 1) {
    stop("_stnHFWI() function only accepts a single station ID")
  }
  if (length(na.omit(unique(w$lat))) != 1) {
    stop("Expected a single latitude (lat) value each station year")
  }
  if (length(na.omit(unique(w$long))) != 1) {
    stop("Expected a single longitude (long) each station year")
  }
  if (length(na.omit(unique(w$timezone))) != 1) {
    stop("Expected a single UTC offset (timezone) each station year")
  }
  if (length(na.omit(unique(w$grass_fuel_load))) != 1) {
    stop("Expected a single grass_fuel_load value each station year")
  }
  r <- as.data.table(copy(w))
  if (is.na(mcffmc_old)) {
    if (is.na(ffmc_old)) {
      stop("Either ffmc_old OR mcffmc_old should be NA, not both")
    } else {
      mcffmc <- ffmc_to_mcffmc(ffmc_old)
    }
  } else {
    if (is.na(ffmc_old)) {
      mcffmc <- mcffmc_old
    } else {
      stop("One of ffmc_old OR mcffmc_old should be NA, not neither")
    }
  }
  mcgfmc_matted <- mcgfmc_matted_old
  mcgfmc_standing <- mcgfmc_standing_old
  mcdmc <- dmc_to_mcdmc(dmc_old)
  mcdc <- dc_to_mcdc(dc_old)
  # FIX: just use loop for now so it matches C code
  canopy <- list(rain_total_prev = prec_cumulative,
    drying_since_intercept = canopy_drying)
  # transition btwn matted and standing grassland fuel
  # does not account for fire seasons continuous across multiple years
  DATE_GRASS_STANDING <- make_date(r[1, yr], MON_STANDING, DAY_STANDING)
  if (DATE_GRASS_STANDING < r[1, date]) {  # use next year if date already passed
    DATE_GRASS_STANDING <- make_date(r[1, yr] + 1, MON_STANDING, DAY_STANDING)
  }
  results <- NULL
  N <- nrow(r)
  for (i in 1:N) {
    # update weather variables
    cur <- copy(r[i])
    canopy <- rain_since_intercept_reset(cur$prec, canopy)
    # calculate new FWI components
    mcffmc <- fine_fuel_moisture_code(
      mcffmc,
      cur$temp,
      cur$rh,
      cur$ws,
      cur$prec,
      canopy$rain_total_prev
    )
    cur$mcffmc <- mcffmc
    # convert to code for output, but keep using moisture % for precision
    cur$ffmc <- mcffmc_to_ffmc(mcffmc)
    # not ideal, but at least encapsulates the code for each index
    mcdmc <- duff_moisture_code(
      mcdmc,
      cur$hr,
      cur$temp,
      cur$rh,
      cur$prec,
      cur$sunrise,
      cur$sunset,
      canopy$rain_total_prev
    )
    cur$dmc <- mcdmc_to_dmc(mcdmc)
    mcdc <- drought_code(
      mcdc,
      cur$hr,
      cur$temp,
      cur$prec,
      cur$sunrise,
      cur$sunset,
      canopy$rain_total_prev
    )
    cur$dc <- mcdc_to_dc(mcdc)
    cur$isi <- initial_spread_index(cur$ws, cur$ffmc)
    cur$bui <- buildup_index(cur$dmc, cur$dc)
    cur$fwi <- fire_weather_index(cur$isi, cur$bui)
    cur$dsr <- daily_severity_rating(cur$fwi)
    # done using canopy, can update for next step
    canopy$rain_total_prev <- canopy$rain_total_prev + cur$prec
    # grass updates
    mcgfmc_matted <- hourly_grass_fuel_moisture(
      mcgfmc_matted,
      cur$temp,
      cur$rh,
      cur$ws,
      cur$prec,
      cur$solrad,
      cur$grass_fuel_load
    )
    #for standing grass we make a come very simplifying assumptions based on obs from the field (echo bay study):
    #standing not really affected by rain -- to introduce some effect we introduce just a simplification of the FFMC Rain absorption function
    #which averages 6% or so for rains  (<5mm...between 7% and 5%,    lower for larger rains)(NO intercept)
    #AND the solar radiation exposure is less, and the cooling from the wind is stronger.  SO we assume there is effectively no extra
    #heating of the grass from solar
    #working at the margin like this should make a nice bracket for moisture between the matted and standing that users can use
    #...reality will be in between the matt and stand
    mcgfmc_standing <- hourly_grass_fuel_moisture(
      mcgfmc_standing,
      cur$temp,
      cur$rh,
      cur$ws,
      cur$prec * 0.06,
      0.0,
      cur$grass_fuel_load
    )

    # check if matted to standing transition happened already
    if (GRASS_TRANSITION && cur$date < DATE_GRASS_STANDING) {
      standing <- FALSE
      mcgfmc <- mcgfmc_matted
    } else {
      standing <- TRUE
      mcgfmc <- mcgfmc_standing
    }

    cur$mcgfmc_matted <- mcgfmc_matted
    cur$mcgfmc_standing <- mcgfmc_standing
    cur$gfmc <- mcgfmc_to_gfmc(mcgfmc, cur$percent_cured, cur$ws)
    cur$gsi <- grass_spread_index(cur$ws, mcgfmc, cur$percent_cured, standing)
    cur$gfwi <- grass_fire_weather_index(cur$gsi, cur$grass_fuel_load)
    # save wetting variables for timestep-by-timestep runs
    cur$prec_cumulative <- canopy$rain_total_prev
    cur$canopy_drying <- canopy$drying_since_intercept
    # bind results for this row
    results <- rbind(results, cur)
  }
  return(results)
}

#' Calculate hourly FWI indices from hourly weather stream.
#'
#' @param    df_wx                hourly values weather stream
#' @param    timezone             UTC offset (default None for column provided in df_wx)
#' @param    ffmc_old             previous value for FFMC (startup 85, NA for mcffmc_old)
#' @param    mcffmc_old           previous value mcffmc (default NA for ffmc_old input)
#' @param    dmc_old              previous value for DMC (startup 6)
#' @param    dc_old               previous value for DC (startup 15)
#' @param    mcgfmc_matted_old    previous value for matted mcgfmc (startup FFMC = 85)
#' @param    mcgfmc_standing_old  previous value for standing mcgfmc (startup FFMC = 85)
#' @param    prec_cumulative      cumulative precipitation this rainfall (default 0)
#' @param    canopy_drying        consecutive hours of no rain (default 0)
#' @param    silent               suppresses informative print statements (default False)
#' @param    round_out            decimals to truncate output to, NA for none (default 4)
#' @return                        hourly values FWI and weather stream
hFWI <- function(
  df_wx,
  timezone = NA,
  ffmc_old = FFMC_DEFAULT,
  mcffmc_old = NA,
  dmc_old = DMC_DEFAULT,
  dc_old = DC_DEFAULT,
  mcgfmc_matted_old = ffmc_to_mcffmc(FFMC_DEFAULT),
  mcgfmc_standing_old = ffmc_to_mcffmc(FFMC_DEFAULT),
  prec_cumulative = 0.0,
  canopy_drying = 0,
  silent = FALSE,
  round_out = 4
) {
  if (!silent) {
    writeLines(paste0("\n########\nFWI2025 (", version(), ")\n"))
  }
  # check df_wx class for data.frame or data.table
  wasDT <- is.data.table(df_wx)
  if (wasDT) {
    wx <- copy(df_wx)
  } else if (is.data.frame(df_wx)) {
    wx <- copy(df_wx)
    setDT(wx)
  } else {
    stop("Input weather stream df_wx needs to be a data.frame or data.table!")
  }
  # make all column names lower case
  colnames(wx) <- tolower(colnames(wx))
  og_names <- names(wx)
  # check for required columns
  req_cols <- c("lat", "long", "yr", "mon", "day", "hr", "temp", "rh", "ws", "prec")
  for (col in req_cols) {
    if (!col %in% names(wx)) {
      stop(paste("Missing required input column:", col))
    }
  }
  # check timezone
  if (is.na(timezone) || timezone == "NA") {
    if (!"timezone" %in% names(wx)) {
      stop("Either provide a timezone column or specify argument in hFWI")
    }
  } else {
    wx[, timezone := as.numeric(..timezone)]
  }
  # check for optional columns that have a default
  hadStn <- "id" %in% og_names
  hadMinute <- "minute" %in% og_names
  if (!hadStn) {
    wx[, id := "STN"]
  }
  if (!hadMinute) {
    wx[, minute := 0]
  }
  # check for optional columns that can be calculated
  hadTimestamp <- "timestamp" %in% og_names
  hadDate <- "date" %in% og_names
  if (!hadTimestamp) {
    # as_datetime() defaults to UTC, only use timestamp to combine yr, mon, day, hr
    wx[, timestamp := make_datetime(yr, mon, day, hr, minute)]
  }
  if (!hadDate) {
    wx[, date := make_date(yr, mon, day)]
  }
  if (!"grass_fuel_load" %in% og_names) {
    wx[, grass_fuel_load := DEFAULT_GRASS_FUEL_LOAD]
  }
  if (!"percent_cured" %in% og_names) {
    wx[, percent_cured := Vectorize(seasonal_curing)(yr, mon, day)]
  }
  if (!"solrad" %in% og_names) {
    need_solrad <- TRUE
  } else {
    need_solrad <- FALSE
  }
  # check for unnecessary columns
  cols_extra_solar <- intersect(names(wx), c("sunrise", "sunset", "sunlight_hours"))
  if (0 < length(cols_extra_solar)) {
    warning(sprintf("Ignoring and recalculating columns: [%s]",
      paste0(cols_extra_solar, collapse = ", ")))
    wx <- wx[, -..cols_extra_solar]
  }
  # check for values outside valid ranges
  if (class(wx$timezone) == "character") {
    stop("UTC offset (timezone) should be a number, not class 'character'")
  }
  stopifnot(all(wx$rh >= 0 & wx$rh <= 100))
  stopifnot(all(wx$ws >= 0))
  stopifnot(all(wx$prec >= 0))
  stopifnot(all(wx$mon >= 1 & wx$mon <= 12))
  stopifnot(all(wx$day >= 1 & wx$day <= 31))
  stopifnot(wx$solrad >= 0)
  stopifnot(wx$grass_fuel_load > 0)
  stopifnot(wx$percent_cured >= 0 & wx$percent_cured <= 100)
  if (is.na(mcffmc_old)) {
    if (is.na(ffmc_old)) {
      stop("Either ffmc_old OR mcffmc_old should be NA, not both")
    } else {
      stopifnot(ffmc_old >= 0 & ffmc_old <= 101)
    }
  } else {
    if (is.na(ffmc_old)) {
      stopifnot(mcffmc_old >= 0 & mcffmc_old <= 250)
    } else {
      stop("One of ffmc_old OR mcffmc_old should be NA (omitted), not neither")
    }
  }
  stopifnot(dmc_old >= 0)
  stopifnot(dc_old >= 0)

  if (!silent) {
    writeLines("Startup values used:")
    if (is.na(ffmc_old)) {
      writeLines(paste("FFMC = NA and mcffmc =", format(mcffmc_old, nsmall = 1),
        "%"))
    } else if (is.na(mcffmc_old)) {
      writeLines(paste("FFMC =", format(ffmc_old, nsmall = 1), "and mcffmc = NA %"))
    }
    writeLines(paste("DMC =", format(dmc_old, nsmall = 1),
      "and DC =", format(dc_old, nsmall = 1)))
    writeLines(paste("mcgfmc matted =",
      format(mcgfmc_matted_old, digits = 6, nsmall = 1), "% and standing =",
      format(mcgfmc_standing_old, digits = 6, nsmall = 1), "%"))
    writeLines(paste("cumulative precipitation =",
      format(prec_cumulative, nsmall = 1), "mm and canopy drying =",
      canopy_drying, "\n"))
  }

  # loop over every station year if not continuous multiyear data
  results <- NULL
  for (stn in unique(wx$id)) {
    by_stn <- wx[id == stn]
    split <- unique(by_stn$yr)
    if (CONTINUOUS_MULTIYEAR) {
      split <- 1  # if continuous multiyear data, reduce loop over years to 1
    }
    for (y in split) {
      by_y <- by_stn[yr == y, ]
      if (CONTINUOUS_MULTIYEAR) {
        by_y <- copy(by_stn)
      }
      if (!silent && !CONTINUOUS_MULTIYEAR) {
        writeLines(paste0("Running ", stn, " for ", y))
      } else if (!silent && CONTINUOUS_MULTIYEAR) {
        writeLines(paste0("Running station ", stn))
      }
      w <- get_sunlight(by_y, get_solrad = need_solrad)
      r <- .stnHFWI(w, ffmc_old, mcffmc_old, dmc_old, dc_old,
        mcgfmc_matted_old, mcgfmc_standing_old,
        prec_cumulative, canopy_drying)
      results <- rbind(results, r)
    }
  }

  # remove optional variables that we added
  if (!hadStn) {
    results <- results[, -c("id")]
  }
  if (!hadMinute) {
    results <- results[, -c("minute")]
  }
  if (!hadDate) {
    results <- results[, -c("date")]
  }
  if (!hadTimestamp) {
    results <- results[, -c("timestamp")]
  }

  # format decimal places of output columns
  if (!(is.na(round_out) || round_out == "NA")) {
    outcols <- c("sunrise", "sunset", "sunlight_hours",
      "mcffmc", "ffmc", "dmc", "dc", "isi", "bui", "fwi", "dsr",
      "mcgfmc_matted", "mcgfmc_standing", "gfmc", "gsi", "gfwi",
      "prec_cumulative", "canopy_drying")
    if (!"solrad" %in% og_names) {
      outcols <- c('solrad', outcols)
    }
    if (!"percent_cured" %in% og_names) {
      outcols <- c('percent_cured', outcols)
    }
    if (!"grass_fuel_load" %in% og_names) {
      outcols <- c('grass_fuel_load', outcols)
    }
    set(results, j = outcols,
      value = round(results[, ..outcols], as.integer(round_out)))
  }

  if (!wasDT) {
    setDF(results)
  }

  if (!silent) {
    writeLines("########\n")
  }
  return(results)
}

# run hFWI by command line via Rscript
# required arguments: input csv, output csv
# optional arguments: timezone, ffmc_old, mcffmc_old, dmc_old, dc_old,
#                     mcgfmc_matted_old, mcgfmc_standing_old,
#                     prec_cumulative, canopy_drying, round_out, silent
if ("--args" %in% commandArgs() && sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 2) {
    stop("at least 2 arguments required: input csv and output csv")
  }
  input <- args[1]
  output <- args[2]
  # load optional arguments if provided, or set to default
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
  if (length(args) >= 10) prec_cumulative <- as.numeric(args[10])
  else prec_cumulative <- 0.0
  if (length(args) >= 11) canopy_drying <- as.numeric(args[11])
  else canopy_drying <- 0.0
  if (length(args) >= 12) silent <- as.logical(args[12])
  else silent <- FALSE
  if (length(args) >= 13) round_out <- args[13]
  else round_out <- 4
  if (length(args) >= 14) warning("Too many input arguments provided, some unused")

  df_in <- read.csv(input)
  if (!silent) {
    writeLines(paste("\nOpening input file >>> ", input))
  }
  df_out <- hFWI(df_in, timezone, ffmc_old, mcffmc_old, dmc_old, dc_old,
    mcgfmc_matted_old, mcgfmc_standing_old, prec_cumulative, canopy_drying,
    silent, round_out)
  write.csv(df_out, output, row.names = FALSE)
}
