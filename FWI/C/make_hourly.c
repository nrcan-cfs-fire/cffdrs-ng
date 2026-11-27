/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/


/*
Compute hourly weather from daily minimum and maximum (minmax) values.
*/


/*** Import packages *********************************************************/

#include "make_hourly.h"
#include "util.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>


/*** Variable Definitions ****************************************************/

const double C_TEMP[3] = {0.0, 2.75, -1.9};
const double C_RH[3] = {0.25, 2.75, -2.0};
const double C_WS[3] = {1.0, 1.5, -1.3};


/*** Functions ***************************************************************/

double minmax_to_hourly_predict(
    double var_ss0,
    double sunset0,
    double var_min,
    double var_max,
    double sunrise,
    double sunset,
    double var_min2,
    double sunrise2,
    const double *abg,
    double min_value,
    double max_value,
    double *v_hr
) {
    double t_min, t_max, t_min2, f_ss, var_ss, g0, f, g;
    t_min = sunrise + abg[0];
    t_max = (sunset-sunrise)/2.0 + sunrise + abg[1];
    t_min2 = sunrise2 + abg[0];
    f_ss = (sunset-t_min) / (t_max-t_min);
    var_ss = var_min + (var_max-var_min)*sin((M_PI/2.0)*f_ss);
    for (int h = 0; h < 24; ++h) {
        if (h <= t_min) {  // Previous nighttime (exp).
            g0 = (24+h-sunset0) / (24+t_min-sunset0);
            v_hr[h] = var_min + (var_ss0-var_min)*exp(abg[2]*g0);
        }
        else if (h > t_min && h <= sunset) {  // Daytime (sine).
            f = (h-t_min) / (t_max-t_min);
            v_hr[h] = var_min + (var_max-var_min)*sin((M_PI/2.0)*f);
        }
        else {  // Nighttime (exp).
            g = (h-sunset) / (24+t_min2-sunset);
            v_hr[h] = var_min2 + (var_ss-var_min2)*exp(abg[2]*g);
        }
        v_hr[h] = fmax(fmin(v_hr[h], max_value), min_value);
    }
    return var_ss;
}


/*** Command line file execution *********************************************/

int main(int argc, char *argv[])
{
    /*** Parse arguments ***/
    if (argc < 4) {
        printf("\n########\nhelp/usage:\n"
               "%s input output timezone [prec_hr] [silent]\n\n",
               argv[0]);
        puts("argument descriptions:\n"
             "input       Input CSV data file, columns:\n"
             "                lat, long, yr, mon, day, temp_min, temp_max,\n"
             "                rh_min, rh_max, ws_min, ws_max, prec\n"
             "output      Output CSV file name and location\n"
             "timezone    UTC offset\n"
             "prec_hr     Hour when daily precipitation occurs "
                             "(default sunrise)\n"
             "silent      Suppresses informative print statements "
                             "(default false)\n"
             "########\n\n");
        exit(1);
    }
    // Headers for CSV files.
    static const char *header = "lat,long,yr,mon,day,temp_min,temp_max,rh_min,"
                                "rh_max,ws_min,ws_max,prec";
    // `timezone` not included in output since NG_FWI C version doesn't accept 
    // it as a column (must be a command line parameter).
    static const char *header_out = "lat,long,yr,mon,day,hr,temp,rh,ws,prec";
    /*** Load required argument ***/
    double timezone = atof(argv[3]);
    /*** Load optional argument if provided, or set to default ***/
    int prec_hr, err;
    char* prec_hr_default = "sunrise";
    bool silent;
    if (argc > 4) {
        if (strcmp(prec_hr_default, argv[4]) == 0) {
            prec_hr = -1;  // Use -1 as "sunrise".
        }
        else {
            prec_hr = atoi(argv[4]);
            if (argv[4][0] < '0' || argv[4][0] > '9' ||
                    prec_hr < 0 || prec_hr > 23) {
                puts("`prec_hr` needs to be 'sunrise' or an integer [0,23]");
                exit(1);
            }
        }
    }
    else {
        prec_hr = -1;  // Use -1 as "sunrise".
    }
    if (argc > 5) {
        if (strcmp(argv[5], "true") == 0) {
            silent = true;
        }
        else if (strcmp(argv[5], "false") == 0) {
            silent = false;
        }
        else {
            puts("\n`silent` can only be defined set as 'true' or 'false'");
            exit(1);
        }
    }
    else {
        silent = false;
    }
    if (argc > 6) {
        puts("Warning: too many arguments provided, some unused");
    }
    if (!silent) {
        printf("\n########\nFWI2025: Make Hourly Inputs (%s)\n\n", version());
    }
    /*** Open input and output files ***/
    FILE *inp = fopen(argv[1], "r");
    if (!silent) {
        printf("Opening input file >>> %s\n", argv[1]);
    }
    if (inp == NULL) {
        printf("\nError: Input file does not exist\n%s\n", argv[1]);
        exit(1);
    }
    check_header_match(inp, header);
    FILE *out = fopen(argv[2], "w");
    if (out == NULL) {
        printf("\nError: Output file can not be opened\n%s\n", argv[2]);
        exit(1);
    }
    if (!silent) {
        printf("Saving outputs to file >>> %s\n\n", argv[2]);
    }
    fprintf(out, "%s\n", header_out);
    /*** Start calculation ***/
    if (!silent) {
        puts("Predicting hourly weather");
    }
    // Suffixes: 0 for yesterday, none for today, 2 for tomorrow.
    struct wx_minmax wx, wx2;
    double t_sun[2];
    double sunset0, noon0, f0;
    double temp_ss0, rh_opp_ss0, ws_ss0, temp_ss, rh_opp_ss, ws_ss;
    double v_temp[24], v_rh_opp[24], v_ws[24], v_prec[24];
    err = read_row_minmax(inp, &wx);
    if (err <= 0) {
        puts("Error: Unable to read first row of indices");
        exit(1);
    }
    wx.timezone = timezone;
    // Initialize sunset values for day before first with values of first day.
    struct tm date0 = wx.date;
    date0.tm_mday--; // Decrease day by one (mktime handles month transitions).
    mktime(&date0);
    sun_times(wx.lat, wx.lon, wx.timezone, date0, t_sun);
    sunset0 = t_sun[1];
    noon0 = (t_sun[1]-t_sun[0])/2.0 + t_sun[0];
    f0 = (t_sun[1]-t_sun[0]-C_TEMP[0]) / (noon0+C_TEMP[1]-t_sun[0]-C_TEMP[0]);
    temp_ss0 = wx.temp_min + (wx.temp_max-wx.temp_min)*sin((M_PI/2.0)*f0);
    f0 = (t_sun[1]-t_sun[0]-C_RH[0]) / (noon0+C_RH[1]-t_sun[0]-C_RH[0]);
    rh_opp_ss0 = (wx.rh_opp_min
        + (wx.rh_opp_max-wx.rh_opp_min)*sin((M_PI/2.0)*f0));
    f0 = (t_sun[1]-t_sun[0]-C_WS[0]) / (noon0+C_WS[1]-t_sun[0]-C_WS[0]);
    ws_ss0 = wx.ws_min + (wx.ws_max-wx.ws_min)*sin((M_PI/2.0)*f0);
    // Initialize sunrise and sunset for the first day.
    sun_times(wx.lat, wx.lon, wx.timezone, wx.date, t_sun);
    wx.sunrise = t_sun[0];
    wx.sunset = t_sun[1];
    while (err > 0) {
        /*** Load the next row as tomorrow ***/
        err = read_row_minmax(inp, &wx2);
        wx2.timezone = timezone;
        if (err > 0) {
            // Check for sequential days.
            if (difftime(mktime(&wx2.date), mktime(&wx.date)) != 86400) {
                printf("Error: Data not sequential in days after %d-%d-%d\n",
                       wx.year, wx.mon, wx.day);
                exit(1);
            }
        }
        else {
            // At end, set values for day after last with values of last day.
            wx2.date.tm_mday++;
            mktime(&wx2.date);
        }
        // Calculate sunrise and sunset for tomorrow.
        sun_times(wx2.lat, wx2.lon, wx2.timezone, wx2.date, t_sun);
        wx2.sunrise = t_sun[0];
        wx2.sunset = t_sun[1];
        /*** Predict temp, rh, and ws ***/
        temp_ss = minmax_to_hourly_predict(
            temp_ss0,
            sunset0,
            wx.temp_min,
            wx.temp_max,
            wx.sunrise,
            wx.sunset,
            wx2.temp_min,
            wx2.sunrise,
            C_TEMP,
            -INFINITY,
            INFINITY,
            v_temp
        );
        rh_opp_ss = minmax_to_hourly_predict(
            rh_opp_ss0,
            sunset0,
            wx.rh_opp_min,
            wx.rh_opp_max,
            wx.sunrise,
            wx.sunset,
            wx2.rh_opp_min,
            wx2.sunrise,
            C_RH,
            0.0,
            1.0,  // rh_opp rescaled between [0, 1].
            v_rh_opp
        );
        ws_ss = minmax_to_hourly_predict(
            ws_ss0,
            sunset0,
            wx.ws_min,
            wx.ws_max,
            wx.sunrise,
            wx.sunset,
            wx2.ws_min,
            wx2.sunrise,
            C_WS,
            0.0,
            INFINITY,
            v_ws
        );
        /*** Allocate daily precipitation all to one hour ***/
        for (int h = 0; h < 24; ++h) {
            v_prec[h] = 0.0;
        }
        if (prec_hr == -1) {  // Place daily precipitation at sunrise.
            int hr_sr = (int) ceil(wx.sunrise);
            if (hr_sr < 0) {
                puts("Warning: Daily sunrise precipitation before 00:00 "
                     "placed at 00:00");
                hr_sr = 0;
            }
            if (hr_sr > 23) {
                puts("Warning: Daily sunrise precipitation after 23:00 "
                     "placed at 23:00");
                hr_sr = 23;
            }
            v_prec[hr_sr] = wx.prec;
        }
        else {  // Place daily precipitation at user specified hour.
            v_prec[prec_hr] = wx.prec;
        }
        /*** Write today's hourly predictions out ***/
        for (int h = 0; h < 24; ++h) {
            // Remember to revert rh_opp back to rh and turn into a percentage.
            save_csv(out,
                    "%.4f,%.4f,%d,%d,%d,%d,"
                    "%.4f,%.4f,%.4f,"
                    "%f\n",
                    wx.lat, wx.lon, wx.year, wx.mon, wx.day, h,
                    v_temp[h], 100.0 * (1.0-v_rh_opp[h]), v_ws[h],
                    v_prec[h]);
        }
        /*** Shift variables one day back ***/
        sunset0 = wx.sunset;
        temp_ss0 = temp_ss;
        rh_opp_ss0 = rh_opp_ss;
        ws_ss0 = ws_ss;
        wx = wx2;
    }
    /*** Close connections and return ***/
    fclose(inp);
    fclose(out);
    if (!silent) {
        puts("########\n");
    }
    return 0;
}
