# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.


# Compute hourly weather from daily minimum and maximum (minmax) values.


### Import packages ###########################################################

library(data.table)
library(lubridate)
source("util.r")


### Variable Definitions ######################################################

C_TEMP <- list(c_alpha = 0.0, c_beta = 2.75, c_gamma = -1.9)
C_RH <- list(c_alpha = 0.25, c_beta = 2.75, c_gamma = -2.0)
C_WS <- list(c_alpha = 1.0, c_beta = 1.5, c_gamma = -1.3)


### Functions #################################################################

#' Predict hourly values for a single weather variable
#' This is an internal function, directly use `minmax_to_hourly()` instead!!
#'
#' @param    df_minmax    Prepared daily minmax weather dataframe
#'                            id, lat, long, timezone, timestamp, date,
#'                            sunrise, sunset, noon, temp_min, temp_max,
#'                            rh_min, rh_max, ws_min, ws_max, prec, rh_opp_min,
#'                            rh_opp_max
#' @param    c_alpha      Time lag between sunrise and daily minimum
#' @param    c_beta       Time lag between solar noon and daily maximum
#' @param    c_gamma      Rate of exponential decay during nighttime
#' @param    var          Name of weather variable (to select columns)
#' @param    min_value    Minimum var value to floor predictions (default -Inf)
#' @param    max_value    Maximum var value to cap predictions (default Inf)
#' @param    verbose      Whether to output progress messages (default FALSE)
#' @param    intervals    Number of values to predict per hour (default 1)
#' @return                Hourly values weather stream
minmax_to_hourly_predict <- function(
    df_minmax,
    alpha,
    beta,
    gamma,
    var,
    min_value = -Inf,
    max_value = Inf,
    verbose = FALSE,
    intervals = 1
) {
    if (verbose) {
        writeLines(paste0("Predicting ", var, " changing at sunset"))
    }
    dt <- copy(df_minmax)
    # Use variables to store column names of variable being predicted.
    col_min <- paste0(var, "_min")
    col_max <- paste0(var, "_max")
    ### Find variables by day ###
    # Define values and times between daytime (sine) and nighttime (exp).
    dt[, `:=`(
        t_min = sunrise + alpha,
        t_max = noon + beta
    )]
    # Find values and times required from previous/next day.
    dt[, `:=`(
        var_min_tom = shift(get(col_min), -1, fill = dt[[nrow(dt), col_min]]),
        t_min_tom = shift(t_min, -1, fill = dt[nrow(dt), t_min]),
        ss_yest = shift(sunset, 1, fill = dt[1, sunset])
    )]
    ### Create times to predict at ###
    dt[, join := 1L]
    hours <- data.table(hr = 0:23, join = 1L)
    dt_t <- merge(dt, hours, by = "join", allow.cartesian = TRUE)
    minutes <- data.table(minute = seq(0, 59, by = ceiling(60 / intervals)),
                          join = 1L)
    dt_t <- merge(
        dt_t,
        minutes,
        by = "join",
        all = TRUE,
        allow.cartesian = TRUE
    )
    dt_t[, join := NULL]
    dt_t[, t := hr + minute/60]
    dt_t[, timestamp :=
        make_datetime(year(date), month(date), day(date), hr, minute)
    ]
    ### Assign parameters for times of daytime (sine) and nighttime (exp) ###
    dt_t[, is_day := t >= t_min & t <= sunset]
    dt_t[, `:=`(
        # Create pseudo-times where all nighttimes follow the previous date
        # (i.e. move date change to start of daytime instead of at midnight).
        pdate = ifelse(t <= t_min, date - days(1), date),
        pt = ifelse(t <= t_min, t + 24, t),
        # Find the time and value of the next minimum for every row.
        t_min1 = ifelse(t <= t_min, t_min, t_min_tom),
        # Next minimum value.
        var_min1 = ifelse(t <= t_min, get(col_min), var_min_tom),
        # Find the previous sunset for every row.
        ss0 = ifelse(t <= t_min, ss_yest, sunset)
    ), ]
    ### Calculate daytime (sine) values ###
    dt_day <- dt_t[is_day == TRUE, ]
    dt_day[, f := (pt-t_min) / (t_max-t_min)]
    dt_day[, (var) := get(col_min) + (get(col_max)-get(col_min))*sin((pi/2)*f)]
    ### Calculate sunset values for start of nighttime ###
    dt_day[, f_ss := (sunset-t_min) / (t_max-t_min)]
    dt_day[, var_ss :=
        get(col_min) + (get(col_max)-get(col_min))*sin((pi/2)*f_ss)
    ]
    dt_ss <- unique(dt_day[, c("pdate", "var_ss")])
    ### Calculate nighttime (exp) values ###
    dt_night <- dt_t[is_day == FALSE, ]
    # Merging on pseudo-date ensures sunset value is from previous sunset.
    dt_night <- merge(dt_night, dt_ss, by = "pdate")
    # FIX: g divides by zero when there is 24hr sunlight.
    dt_night[, g := (pt-ss0) / (24-ss0+t_min1)]
    dt_night[, (var) := var_min1 + (var_ss-var_min1)*exp(gamma*g)]
    ### Combine daytime and nighttime ###
    dt_hr <- rbind(dt_day, dt_night, fill = TRUE)
    dt_hr[, (var) := pmin(pmax(get(var), min_value), max_value)]
    return(dt_hr)
}

#' Predict hourly weather for the standard FWI variables: temp, rh, ws, prec
#' This is an internal function, directly use `minmax_to_hourly()` instead!!
#'
#' @param    df_minmax    Prepared daily minmax weather dataframe
#'                            id, lat, long, timezone, timestamp, date,
#'                            sunrise, sunset, noon, temp_min, temp_max,
#'                            rh_min, rh_max, ws_min, ws_max, prec, rh_opp_min,
#'                            rh_opp_max
#' @param    abg_temp     alpha, beta, gamma parameters for temperature
#' @param    abg_rh       alpha, beta, gamma parameters for rel. humidity
#' @param    abg_ws       alpha, beta, gamma parameters for wind speed
#' @param    prec_hr      Hour to put daily precipitation
#' @param    verbose      Whether to output progress messages
#' @param    intervals    Number of values to predict per hour
#' @return                Hourly values weather stream
minmax_to_hourly_vars <- function(
    df_minmax,
    abg_temp,
    abg_rh,
    abg_ws,
    prec_hr,
    verbose,
    intervals
) {
    ### Predict temp, rh, and ws ###
    if (verbose) {
        writeLines("Doing prediction")
    }
    dt_temp <- minmax_to_hourly_predict(
        df_minmax,
        abg_temp$c_alpha,
        abg_temp$c_beta,
        abg_temp$c_gamma,
        "temp",
        verbose = verbose,
        intervals = intervals
    )
    dt_rh <- minmax_to_hourly_predict(
        df_minmax,
        abg_rh$c_alpha,
        abg_rh$c_beta,
        abg_rh$c_gamma,
        "rh_opp",
        min_value = 0,
        max_value = 1,  # rh_opp rescaled between [0, 1].
        verbose = verbose,
        intervals = intervals
    )
    # Revert back to rh and turn into a percentage.
    dt_rh[, rh := 100 * (1-rh_opp)]
    dt_ws <- minmax_to_hourly_predict(
        df_minmax,
        abg_ws$c_alpha,
        abg_ws$c_beta,
        abg_ws$c_gamma,
        "ws",
        min_value = 0,
        verbose = verbose,
        intervals = intervals
    )
    ### Allocate daily precipitation all to one hour ###
    if (verbose) {
        writeLines("Allocating rain")
    }
    dt_prec <- df_minmax[, c("date", "prec")]
    if (prec_hr == "sunrise") {  # Place daily precipitation at sunrise.
        dt_prec[, hr := ceiling(df_minmax[, sunrise])]
        if (any(dt_prec[, hr < 0])) {
            warning("Daily prec at sunrise before 00:00 placed at 00:00")
            dt_prec[, hr := max(hr, 0)]
        }
        if (any(dt_prec[, hr > 23])) {
            warning("Daily prec at sunrise after 23:00 placed at 23:00")
            dt_prec[, hr := min(hr, 23)]
        }
    }
    else {  # Place daily precipitation at user specified hour.
        dt_prec[, hr := prec_hr]
    }
    dt_prec[, minute := 0]
    dt_prec[, timestamp :=
        make_datetime(year(date), month(date), day(date), hr, minute)
    ]
    ### Merge weather columns together ###
    if (verbose) {
        writeLines("Merging")
    }
    dt_hr <- dt_temp[, c("id", "lat", "long", "timezone", "timestamp",
                         "sunrise", "sunset", "temp")]
    dt_hr <- merge(dt_hr, dt_rh[, c("id", "timestamp", "rh")])
    dt_hr <- merge(dt_hr, dt_ws[, c("id", "timestamp", "ws")])
    dt_hr <- merge(dt_hr, dt_prec, by = c("timestamp"), all = TRUE)
    dt_hr[, prec := nafill(prec, fill = 0)]
    ### Build times created from prediction ###
    if (verbose) {
        writeLines("Assigning times")
    }
    dt_hr[, date := as_date(timestamp)]
    dt_hr[, yr := year(timestamp)]
    dt_hr[, mon := month(timestamp)]
    dt_hr[, day := day(timestamp)]
    dt_hr[, hr := hour(timestamp)]
    dt_hr[, minute := minute(timestamp)]
    if (verbose) {
        writeLines("Done prediction")
    }
    return(dt_hr)
}

#' Convert daily minmax weather stream to hourly weather for one station year
#' This is an internal function, directly use `minmax_to_hourly()` instead!!
#'
#' @param    df_minmax       Prepared daily minmax weather dataframe, columns:
#'                               id, lat, long, timezone, yr, mon, day,
#'                               temp_min, temp_max, rh_min, rh_max, ws_min,
#'                               ws_max, prec
#' @param    prec_hr         Hour to put daily precipitation
#' @param    skip_invalid    If station year data non-sequential, skip and warn
#'                               (default FALSE)
#' @param    verbose         Whether to output progress messages
#'                               (default FALSE)
#' @return                   Hourly values weather stream
minmax_to_hourly_stnyr <- function(
    df_minmax,
    prec_hr,
    skip_invalid = FALSE,
    verbose = FALSE
) {
    dt <- copy(df_minmax)
    ### Check location and time data ###
    if (length(na.omit(unique(dt$lat))) != 1) {
        stop("Expected a single 'lat' each station year")
    }
    if (length(na.omit(unique(dt$long))) != 1) {
        stop("Expected a single 'long' each station year")
    }
    if (length(na.omit(unique(dt$timezone))) != 1) {
        stop("Expected a single UTC offset each station year")
    }
    ### Prepare times ###
    # make_datetime() defaults to UTC.
    dt[, timestamp := make_datetime(yr, mon, day)]
    if (!is_sequential_days(dt, print_gaps = FALSE)) {
        msg <- paste(
            "Expected sequential daily weather at", dt$id[1], "for", dt$yr[1]
        )
        if (skip_invalid) {
            warning(msg)
            return(NULL)
        }
        else {
            stop(msg)
        }
    }
    # Store original starting and ending dates.
    date0 <- as_date(dt[1, timestamp])
    date1 <- as_date(dt[nrow(dt), timestamp])
    # Work with timestamp and date moving forward.
    dt[, c("yr", "mon", "day")] <- NULL
    # Add one day before and after with same values as first and last row.
    dt <- rbind(dt[1], dt, dt[nrow(dt)])
    dt[1, "timestamp"] <- dt[[1, "timestamp"]] - days(1)
    dt[nrow(dt), "timestamp"] <- dt[[nrow(dt), "timestamp"]] + days(1)
    # Find sunrises and sunsets.
    dt <- get_sunlight(dt, get_solrad = FALSE)
    dt[, noon := (sunset-sunrise)/2 + sunrise]
    # Invert and swap rh (opposite behaviour from temp and ws).
    dt[, rh_opp_min := 1 - rh_max/100]
    dt[, rh_opp_max := 1 - rh_min/100]
    dt[, date := as_date(timestamp)]
    ### Predict hourly weather from daily minmax ###
    # Weather variable alpha, beta, and gamma parameters defined/set at top.
    dt_hr <- minmax_to_hourly_vars(dt, C_TEMP, C_RH, C_WS, prec_hr, verbose, 1)
    ### Prepare output ###
    # Remove added days before and after original dates.
    dt_hr <- dt_hr[date >= date0 & date <= date1]
    outcols <- c("id", "lat", "long", "timezone", "yr", "mon", "day", "hr",
                 "minute", "temp", "rh", "ws", "prec", "sunrise", "sunset")
    dt_hr <- dt_hr[, ..outcols]
    if (all(dt_hr[, minute] == 0L)) {
        dt_hr[, minute := NULL]
    }
    return(dt_hr)
}


#' Convert daily minmax weather stream to hourly weather stream.
#' Uses diurnal variations method from Beck & Trevitt (1989)
#'
#' @param    df_minmax       Dataframe of daily minmax weather stream
#'                               [id], lat, long, [timezone], yr, mon, day,
#'                               temp_min, temp_max, rh_min, rh_max, ws_min,
#'                               ws_max, prec
#' @param    timezone        UTC offset [h], NA for column in df_minmax
#'                               (default NA)
#' @param    prec_hr         Hour to put daily precipitation
#'                               (default "sunrise")
#' @param    skip_invalid    If station year data non-sequential, skip and warn
#'                               (default FALSE)
#' @param    verbose         Whether to output progress messages
#'                               (default FALSE)
#' @param    silent          Suppress print statements (default FALSE)
#' @param    round_out       Number of decimal places to truncate outputs to,
#'                               or None for none (default 4)
#' @return                   Dataframe of hourly weather with new columns:
#'                               [id], lat, long, timezone, yr, mon, day, hr,
#'                               temp, rh, wind, prec, sunrise, sunset
minmax_to_hourly <- function(
    df_minmax,
    timezone = NA,
    prec_hr = "sunrise",
    skip_invalid = FALSE,
    verbose = FALSE,
    silent = FALSE,
    round_out = 4
) {
    if (silent) {
        verbose <- FALSE  # Silent overrides verbose.
    }
    else {
        writeLines(paste0(
            "\n########\nFWI2025: Make Hourly Inputs (", version(), ")\n"
        ))
    }
    # Accept df_minmax as data.frame or data.table.
    dt <- copy(df_minmax)
    wasDT <- is.data.table(df_minmax)
    if (is.data.frame(df_minmax)) {
        setDT(dt)
    }
    else if (!wasDT) {
        stop("Input weather stream needs to be a data.frame or data.table!")
    }
    ### Check for required and optional columns ###
    names(dt) <- tolower(names(dt))
    req_cols <- c("lat", "long", "yr", "mon", "day", "temp_min", "temp_max",
                  "rh_min", "rh_max", "ws_min", "ws_max", "prec")
    for (col in req_cols) {
        if (!col %in% names(dt)) {
            stop(paste("Missing required input column:", col))
        }
    }
    if ("id" %in% names(dt)) {
        had_id <- TRUE
    }
    else if (nrow(unique(dt[, c("yr", "lat", "long")])) == 1) {
        dt$id <- "stn"
        had_id <- FALSE
    }
    else {
        stop("Missing 'id' column with multiple years and locations in data")
    }
    if (is.na(timezone) || timezone == "NA") {
        if (!"timezone" %in% names(dt)) {
            stop(paste("Either provide a timezone column in input or",
                       "specify argument in minmax_to_hourly()"))
        }
    }
    else {
        dt[, timezone := as.numeric(..timezone)]
    }
    if (
        !(prec_hr == "sunrise" || (is.numeric(prec_hr) &&
        (as.integer(prec_hr) >= 0 && as.integer(prec_hr) <= 23)))
    ) {
        stop("prec_hr input needs to be 'sunrise' or an integer [0,23]")
    }
    ### Split by station ID and year ###
    dt_out <- NULL
    for (s in unique(dt$id)) {
        dt_stn <- dt[id == s, ]
        for (y in unique(dt_stn$yr)) {
            dt_sy <- dt_stn[yr == y, ]
            if (!silent) {
                writeLines(paste("Predicting hourly weather at", s, "for", y))
            }
            dt_hr <- minmax_to_hourly_stnyr(dt_sy,
                                            prec_hr,
                                            skip_invalid,
                                            verbose)
            dt_out <- rbind(dt_out, dt_hr)
        }
    }
    ### Prepare for output ###
    if (!had_id) {
        dt_out[, id := NULL]
    }
    if (!(is.na(round_out) || round_out == "NA")) {
        rcols <- c("temp", "rh", "ws")
        set(dt_out,
            j = rcols,
            value = round(dt_out[, ..rcols], as.integer(round_out))
        )
    }
    if (!wasDT) {
        setDF(dt_out)
    }
    if (!silent) {
        writeLines("########\n")
    }
    return(dt_out)
}


### Command line file execution ###############################################

# Run minmax_to_hourly by command line via Rscript.
# Required arguments: input csv, output csv
# Optional arguments: timezone, prec_hr, skip_invalid, verbose, silent,
#                         round_out
if ("--args" %in% commandArgs() && sys.nframe() == 0) {
    args <- commandArgs(trailingOnly = TRUE)
    if (length(args) < 2) {
        stop("At least 2 arguments required: input csv, output csv")
    }
    ### Load arguments ###
    input <- args[1]
    output <- args[2]
    if (length(args) >= 3) timezone <- as.numeric(args[3])
    else timezone <- NA
    if (length(args) >= 4) {
        prec_hr <- ifelse(args[4] == "sunrise", args[4], as.integer(args[4]))
    }
    else prec_hr <- "sunrise"
    if (length(args) >= 5) skip_invalid <- as.numeric(args[5])
    else skip_invalid <- FALSE
    if (length(args) >= 6) verbose <- as.logical(args[6])
    else verbose <- FALSE
    if (length(args) >= 7) silent <- as.logical(args[7])
    else silent <- FALSE
    if (length(args) >= 8) round_out <- args[8]
    else round_out <- 4
    if (length(args) >= 9) {
        warning("Too many input arguments provided, some unused")
    }
    ### Run minmax_to_hourly() ###
    df_in <- read.csv(input)
    df_out <- minmax_to_hourly(
        df_in,
        timezone,
        prec_hr,
        skip_invalid,
        verbose,
        silent,
        round_out
    )
    write.csv(df_out, output, row.names = FALSE)
}
