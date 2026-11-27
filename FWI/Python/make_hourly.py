# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at https://mozilla.org/MPL/2.0/.


# Compute hourly weather from daily minimum and maximum (minmax) values.


### Import packages ###########################################################

from math import exp, pi, sin, ceil
from warnings import warn
from datetime import datetime, timedelta, time
import argparse
import pandas as pd
import util


### Variable Definitions ######################################################

C_TEMP = {"c_alpha": 0.0, "c_beta": 2.75, "c_gamma": -1.9}
C_RH = {"c_alpha": 0.25, "c_beta": 2.75, "c_gamma": -2.0}
C_WS = {"c_alpha": 1.0, "c_beta": 1.5, "c_gamma": -1.3}


### Functions #################################################################

##
# Predict hourly values for a single weather variable
# This is an internal function, directly use `minmax_to_hourly()` instead!!
#
# @param    df_minmax    Prepared daily minmax weather dataframe, columns:
#                            id, lat, long, timezone, timestamp, date, sunrise,
#                            sunset, noon, temp_min, temp_max, rh_min, rh_max,
#                            ws_min, ws_max, prec, rh_opp_min, rh_opp_max
# @param    alpha        Time lag between sunrise and daily minimum
# @param    beta         Time lag between solar noon and daily maximum
# @param    gamma        Rate of exponential decay during nighttime
# @param    var          Name of weather variable (to select columns)
# @param    min_value    Minimum var value to floor predictions (default -inf)
# @param    max_value    Maximum var value to cap predictions (default inf)
# @param    verbose      Whether to output progress messages (default False)
# @param    intervals    Number of values to predict per hour (default 1)
# @return                Hourly values weather stream
def minmax_to_hourly_predict(
    df_minmax,
    alpha,
    beta,
    gamma,
    var,
    min_value = float("-inf"),
    max_value = float("inf"),
    verbose = False,
    intervals = 1
):
    if verbose:
        print(f"Predicting {var} changing at sunset")
    df = df_minmax.copy().reset_index(drop = True)
    # Use variables to store column names of variable being predicted.
    col_min = f"{var}_min"
    col_max = f"{var}_max"
    col_min_tom = f"{var}_min_tom"  # Minimum value tomorrow.
    col_min1 = f"{var}_min1"  # Next minimum value.
    col_ss = f"{var}_ss"  # Value at previous sunset.
    ### Find variables by day ###
    # Define time boundary between daytime (sine) and nighttime (exp).
    df["t_min"] = df["sunrise"] + alpha
    df["t_max"] = df["noon"] + beta
    # Find values and times required from previous/next day.
    df[col_min_tom] = df[col_min].shift(-1, fill_value = df[col_min].iat[-1])
    df["t_min_tom"] = df["t_min"].shift(-1, fill_value = df["t_min"].iat[-1])
    df["ss_yest"] = df["sunset"].shift(1, fill_value = df["sunset"].iat[0])
    ### Create times to predict at ###
    df_t = pd.merge(df, pd.DataFrame({"hr": range(24)}), "cross")
    minutes = list(range(0, 60, ceil(60 / intervals)))
    df_t = pd.merge(df_t, pd.DataFrame({"minute": minutes}), "cross")
    df_t["t"] = df_t.apply(lambda x: x["hr"] + x["minute"]/60, axis = 1)
    df_t["timestamp"] = df_t.apply(
        lambda x: datetime.combine(x["date"], time(x["hr"], x["minute"])),
        axis = 1
    )
    ### Assign parameters for times of daytime (sine) and nighttime (exp) ###
    df_t["is_day"] = df_t["t"].between(df_t["t_min"], df_t["sunset"])
    # Create pseudo-times where all nighttimes follow the previous date
    # (i.e. move date change to start of daytime instead of at midnight).
    mask = df_t["t"] <= df_t["t_min"]
    df_t["pdate"] = df_t["date"]
    df_t.loc[mask, "pdate"] -= timedelta(days = 1)
    df_t["pt"] = df_t["t"]
    df_t.loc[mask, "pt"] += 24
    # Find the time and value of the next minimum for every row.
    df_t["t_min1"] = df_t["t_min_tom"]
    df_t.loc[mask, "t_min1"] = df_t.loc[mask, "t_min"]
    df_t[col_min1] = df_t[col_min_tom]
    df_t.loc[mask, col_min1] = df_t.loc[mask, col_min]
    # Find the previous sunset for every row.
    df_t["ss0"] = df_t["sunset"]
    df_t.loc[mask, "ss0"] = df_t.loc[mask, "ss_yest"]
    ### Calculate daytime (sine) values ###
    df_day = df_t.loc[df_t["is_day"], :].copy()
    df_day["f"] = df_day.apply(
        lambda x: (x["pt"]-x["t_min"]) / (x["t_max"]-x["t_min"]), axis = 1
    )
    df_day[var] = df_day.apply(
        lambda x: x[col_min] + (x[col_max]-x[col_min])*sin((pi/2)*x["f"]),
        axis = 1
    )
    ### Calculate sunset values for start of nighttime ###
    df_day["f_ss"] = df_day.apply(
        lambda x: (x["sunset"]-x["t_min"]) / (x["t_max"]-x["t_min"]), axis = 1
    )
    df_day[col_ss] = df_day.apply(
        lambda x: x[col_min] + (x[col_max]-x[col_min])*sin((pi/2)*x["f_ss"]),
        axis = 1
    )
    df_ss = df_day[["pdate", col_ss]].drop_duplicates()
    ### Calculate nighttime (exp) values ###
    df_night = df_t.loc[df_t["is_day"] == False, :].copy()
    # Merging on pseudo-date ensures sunset value is from previous sunset.
    df_night = pd.merge(df_night, df_ss, on = "pdate")
    # FIX: g divides by zero when there is 24hr sunlight.
    df_night["g"] = df_night.apply(
        lambda x: (x["pt"]-x["ss0"]) / (24-x["ss0"]+x["t_min1"]),
        axis = 1
    )
    df_night[var] = df_night.apply(
        lambda x: x[col_min1] + (x[col_ss]-x[col_min1])*exp(gamma*x["g"]),
        axis = 1
    )
    ### Combine daytime and nighttime ###
    df_hr = pd.concat([df_day, df_night])
    df_hr[var] = df_hr[var].clip(min_value, max_value)
    return df_hr

##
# Predict hourly weather for the standard FWI variables: temp, rh, ws, prec
# This is an internal function, directly use `minmax_to_hourly()` instead!!
#
# @param    df_minmax    Prepared daily minmax weather dataframe, columns:
#                            id, lat, long, timezone, timestamp, date, sunrise,
#                            sunset, noon, temp_min, temp_max, rh_min, rh_max,
#                            ws_min, ws_max, prec, rh_opp_min, rh_opp_max
# @param    abg_temp     alpha, beta, gamma parameters for temperature
# @param    abg_rh       alpha, beta, gamma parameters for relative humidity
# @param    abg_ws       alpha, beta, gamma parameters for wind speed
# @param    prec_hr      Hour to put daily precipitation
# @param    verbose      Whether to output progress messages
# @param    intervals    Number of values to predict per hour
# @return                Hourly values weather stream
def minmax_to_hourly_vars(
    df_minmax,
    abg_temp,
    abg_rh,
    abg_ws,
    prec_hr,
    verbose,
    intervals
):
    ### Predict temp, rh, and ws ###
    if verbose:
        print("Doing prediction")
    df_temp = minmax_to_hourly_predict(
        df_minmax,
        abg_temp["c_alpha"],
        abg_temp["c_beta"],
        abg_temp["c_gamma"],
        "temp",
        verbose = verbose,
        intervals = intervals
    )
    df_rh = minmax_to_hourly_predict(
        df_minmax,
        abg_rh["c_alpha"],
        abg_rh["c_beta"],
        abg_rh["c_gamma"],
        "rh_opp",
        min_value = 0,
        max_value = 1,  # rh_opp rescaled between [0, 1].
        verbose = verbose,
        intervals = intervals
    )
    # Revert back to rh and turn into a percentage.
    df_rh["rh"] = df_rh["rh_opp"].apply(lambda rh_opp: 100 * (1-rh_opp))
    df_ws = minmax_to_hourly_predict(
        df_minmax,
        abg_ws["c_alpha"],
        abg_ws["c_beta"],
        abg_ws["c_gamma"],
        "ws",
        min_value = 0,
        verbose = verbose,
        intervals = intervals
    )
    ### Allocate daily precipitation all to one hour ###
    if verbose:
        print("Allocating rain")
    df_prec = df_minmax[["date", "prec"]].copy()
    if prec_hr == "sunrise":  # Place daily precipitation at sunrise.
        df_prec["hr"] = df_minmax["sunrise"].apply(lambda x: ceil(x))
        if (df_prec["hr"] < 0).any():
            warn("Daily precipitation at sunrise before 00:00 placed at 00:00")
            df_prec["hr"] = df_prec["hr"].apply(lambda x: max(x, 0))
        if (df_prec["hr"] > 23).any():
            warn("Daily precipitation at sunrise after 23:00 placed at 23:00")
            df_prec["hr"] = df_prec["hr"].apply(lambda x: min(x, 23))
    else:  # Place daily precipitation at user specified hour.
        df_prec["hr"] = prec_hr
    df_prec["minute"] = 0
    df_prec["timestamp"] = df_prec.apply(
        lambda x: datetime.combine(x["date"], time(x["hr"], x["minute"])),
        axis = 1
    )
    ### Merge weather columns together ###
    if verbose:
        print("Merging")
    df_hr = df_temp[["id", "lat", "long", "timezone", "timestamp",
                     "sunrise", "sunset", "temp"]].copy()
    df_hr = pd.merge(df_hr, df_rh[["id", "timestamp", "rh"]])
    df_hr = pd.merge(df_hr, df_ws[["id", "timestamp", "ws"]])
    df_hr = pd.merge(df_hr, df_prec, how = "outer")
    df_hr["prec"] = df_hr["prec"].fillna(0)
    ### Build times created from prediction ###
    if verbose:
        print("Assigning times")
    # Assign times columns after merge to preserve them as integer.
    df_hr["date"] = df_hr["timestamp"].apply(lambda ts: ts.date())
    df_hr["yr"] = df_hr["timestamp"].apply(lambda ts: ts.year)
    df_hr["mon"] = df_hr["timestamp"].apply(lambda ts: ts.month)
    df_hr["day"] = df_hr["timestamp"].apply(lambda ts: ts.day)
    df_hr["hr"] = df_hr["timestamp"].apply(lambda ts: ts.hour)
    df_hr["minute"] = df_hr["timestamp"].apply(lambda ts: ts.minute)
    df_hr = df_hr.sort_values("timestamp")
    if verbose:
        print("Done prediction")
    return df_hr

##
# Convert daily minmax weather stream to hourly weather for one station year
# This is an internal function, directly use `minmax_to_hourly()` instead!!
#
# @param    df_minmax       Prepared daily minmax weather dataframe, columns:
#                               id, lat, long, timezone, yr, mon, day,
#                               temp_min, temp_max, rh_min, rh_max, ws_min,
#                               ws_max, prec
# @param    prec_hr         Hour to put daily precipitation
# @param    skip_invalid    If station year data non-sequential, skip and warn
#                               (default False)
# @param    verbose         Whether to output progress messages (default False)
# @return                   Hourly values weather stream
def minmax_to_hourly_stnyr(
    df_minmax,
    prec_hr,
    skip_invalid = False,
    verbose = False
):
    df = df_minmax.copy().reset_index(drop = True)
    ### Check location and time data ###
    if len(df["lat"].unique()) != 1:
        raise RuntimeError('Expected a single "lat" each station year')
    if len(df["long"].unique()) != 1:
        raise RuntimeError('Expected a single "long" each station year')
    if len(df_minmax["timezone"].unique()) != 1:
        raise RuntimeError("Expected a single UTC offset each station year")
    ### Prepare times ###
    df["timestamp"] = df.apply(
        lambda x: datetime(x["yr"], x["mon"], x["day"]), axis = 1
    )
    if not (util.is_sequential_days(df, print_gaps = False)):
        msg = (f"Expected sequential daily weather at "
               f"{df.at[0, "id"]} for {df.at[0, "yr"]}")
        if skip_invalid:
            warn(msg + ", skipping station year.")
            return None
        else:
            raise RuntimeError(msg)
    # Store original starting and ending dates.
    date0 = df.iloc[0]["timestamp"].date()
    date1 = df.iloc[-1]["timestamp"].date()
    # Work with timestamp and date moving forward.
    df = df.drop(columns = ["yr", "mon", "day"])
    # Add one day before and after with same values as first and last row.
    df = pd.concat([df.iloc[[0]], df, df.iloc[[-1]]]).reset_index(drop = True)
    df.iloc[0, df.columns.get_indexer(["timestamp"])] -= timedelta(days = 1)
    df.iloc[-1, df.columns.get_indexer(["timestamp"])] += timedelta(days = 1)
    # Find sunrises and sunsets.
    df = util.sun_times(df).drop(columns = "sunlight_hours")
    df["noon"] = df.apply(
        lambda x: (x["sunset"]-x["sunrise"])/2 + x["sunrise"], axis = 1
    )
    # Invert and swap rh (opposite behaviour from temp and ws).
    df["rh_opp_min"] = 1 - df["rh_max"]/100
    df["rh_opp_max"] = 1 - df["rh_min"]/100
    df["date"] = df["timestamp"].apply(lambda ts: ts.date())
    ### Predict hourly weather from daily minmax ###
    # Weather variable alpha, beta, and gamma parameters defined/set at top.
    df_hr = minmax_to_hourly_vars(df, C_TEMP, C_RH, C_WS, prec_hr, verbose, 1)
    ### Prepare output ###
    # Remove added days before and after original dates.
    df_hr = df_hr.loc[(df_hr["date"] >= date0) & (df_hr["date"] <= date1)]
    outcols = ["id", "lat", "long", "timezone", "yr", "mon", "day", "hr",
               "minute", "temp", "rh", "ws", "prec", "sunrise", "sunset"]
    df_hr = df_hr[outcols].reset_index(drop = True)
    if (df_hr["minute"] == 0).all():
        df_hr = df_hr.drop(columns = "minute")
    return df_hr

##
# Convert daily minmax weather stream to hourly weather stream
# Uses diurnal variations method from Beck & Trevitt (1989)
#
# @param    df_minmax       Dataframe of daily minmax weather stream, columns:
#                               [id], lat, long, [timezone], yr, mon, day,
#                               temp_min, temp_max, rh_min, rh_max, ws_min,
#                               ws_max, prec
# @param    timezone        UTC offset (default None for column in df_minmax)
# @param    prec_hr         Hour to put daily precipitation (default "sunrise")
# @param    skip_invalid    If station year data non-sequential, skip and warn
#                               (default False)
# @param    verbose         Whether to output progress messages (default False)
# @param    silent          Suppress print statements (default False)
# @param    round_out       Number of decimal places to truncate outputs to,
#                               or None for none (default 4)
# @return                   Dataframe of hourly weather, columns:
#                               [id], lat, long, timezone, yr, mon, day, hr,
#                               temp, rh, wind, prec, sunrise, sunset
def minmax_to_hourly(
    df_minmax,
    timezone: float | None = None,
    prec_hr: int | str = "sunrise",
    skip_invalid = False,
    verbose = False,
    silent = False,
    round_out: int | None = 4
):
    if silent:
        verbose = False  # Silent overrides verbose.
    else:
        print(f"\n########\nFWI2025: Make Hourly Inputs ({util.version()})\n")
    df = df_minmax.copy()
    ### Check for required and optional columns ###
    df.columns = map(str.lower, df.columns)
    req_cols = ["lat", "long", "yr", "mon", "day", "temp_min", "temp_max",
                "rh_min", "rh_max", "ws_min", "ws_max", "prec"]
    for col in req_cols:
        if not col in df.columns:
            raise RuntimeError("Missing required input column: " + col)
    if "id" in df.columns:
        had_id = True
    elif (
        len(df["yr"].unique()) == 1 and
        len(df["lat"].unique()) == 1 and
        len(df["long"].unique()) == 1
    ):
        df["id"] = "stn"
        had_id = False
    else:
        raise RuntimeError('Missing "id" column with multiple years and '
                           'locations in data')
    if timezone is None:
        if not "timezone" in df.columns:
            raise RuntimeError("Either provide a timezone column or "
                               "specify argument in minmax_to_hourly()")
    else:
        df["timezone"] = float(timezone)
    if not (
        prec_hr == "sunrise" or
        (isinstance(prec_hr, int) and 0 <= prec_hr <= 23)
    ):
        raise TypeError('prec_hr needs to be "sunrise" or an integer [0,23]')
    ### Split by station ID and year ###
    df_out = pd.DataFrame()
    for sy, df_sy in df.groupby(["id", "yr"], sort = False):
        if not silent:
            print(f"Predicting hourly weather at {sy[0]} for {sy[1]}")
        df_hr = minmax_to_hourly_stnyr(df_sy, prec_hr, skip_invalid, verbose)
        if df_hr is None:
            continue
        df_out = pd.concat([df_out, df_hr])
    ### Prepare for output ###
    df_out = df_out.reset_index(drop = True)
    if not had_id:
        df_out = df_out.drop(columns = "id")
    if not (round_out is None or round_out == "None"):
        rcols = ["temp", "rh", "ws"]
        df_out[rcols] = df_out[rcols].map(round, ndigits = int(round_out))
    if not silent:
        print("########\n")
    return df_out


### Command line file execution ###############################################

# Run with option -h or --help to see usage.
if __name__ == "__main__":
    parser = argparse.ArgumentParser(prog = "make_hourly")
    ### Add arguments ###
    parser.add_argument(
        "input",
        help = ("Input csv data file with columns: "
                "[id], lat, long, [timezone], yr, mon, day, "
                "temp_min, temp_max, rh_min, rh_max, ws_min, ws_max, prec")
    )
    parser.add_argument(
        "output",
        help = ("Output csv file name and/or location with columns: "
                "[id], lat, long, timezone, yr, mon, day, hr, minute, "
                "temp, rh, ws, prec, sunrise, sunset")
    )
    parser.add_argument(
        "timezone",
        nargs = "?",
        default = None,
        help = "UTC offset (default None for column provided in input)"
    )
    parser.add_argument(
        "prec_hr",
        nargs = "?",
        default = "sunrise",
        help = "Hour when daily precipitation occurs (default 'sunrise')"
    )
    parser.add_argument(
        "skip_invalid",
        nargs = "?",
        default = False,
        help = "If station year data non-sequential, skip and raise warning"
    )
    parser.add_argument("-v", "--verbose", action = "store_true")
    parser.add_argument("-s", "--silent", action = "store_true")
    parser.add_argument(
        "-r",
        "--round_out",
        default = 4,
        nargs = "?",
        help = ("Number of decimal places to truncate outputs to, "
                "None for no rounding (default 4)")
    )
    ### Parse arguments and run minmax_to_hourly() ###
    args = parser.parse_args()
    df_in = pd.read_csv(args.input)
    df_out = minmax_to_hourly(
        df_in,
        args.timezone,
        args.prec_hr,
        args.skip_invalid,
        args.verbose,
        args.silent,
        args.round_out
    )
    df_out.to_csv(args.output, index = False)
