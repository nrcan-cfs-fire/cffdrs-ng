/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/


/*
Summarize hourly FWI outputs into daily peak burn metrics.
*/


/*** Import packages *********************************************************/

#include "util.h"
#include "NG_FWI.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>


/*** Structures **************************************************************/

struct pseudo_date
{
    int year, yday;
};

struct daily_summaries
{
    // Hourly FWI outputs at peak burning for the day.
    double ffmc, dmc, dc, isi, bui, fwi, dsr, gfmc, gsi, gfwi, pmc, psi;
    // Smoothed outputs at peak burning for the day.
    double ws_smooth, isi_smooth, gsi_smooth;
    // Daily summaries outputs.
    int peak_hour, duration, year, month, day;
    char sunrise[6], sunset[6];
};

struct fwi_hr
{
    // Location. "long" is reserved in C, unlike in Python and R.
    double lat, lon;
    // Time. "timezone" is type double to allow for fractional UTC offsets.
    double timezone;
    int year, month, day, hour;
    // Extra FWI inputs required in daily summaries calculations.
    double ws, percent_cured, sunrise, sunset;
    // Hourly FWI outputs.
    double ffmc, dmc, dc, isi, bui, fwi, dsr;
    double mcgfmc_matted, mcgfmc_standing, gfmc, gsi, gfwi, pmc, psi;
    // Smoothed outputs.
    double smooth_ws, smooth_isi;
    // Track when struct_hr is new or has been placed into struct_day (used).
    bool flag;
};

struct fwi_day
{
    struct pseudo_date* p_day;
    struct fwi_hr* hour[24];
    // Number of fwi_hr structures filled in.
    int n_hrs;
};


/*** Functions ***************************************************************/

/**
 * Calculate a smoothed vector weighted by binomial coefficients
 * 
 * @param    source      Pointer to a double array of values
 * @param    n           Length of source array
 * @param    smoothed    Pointer to a new double array
 */
void smooth_binomial_5pt(double *source, int n, double *smoothed)
{
    int i, j;
    bool flag;
    // Calculate interior (cells with 2 neighbours either side) with binomial
    // coefficient weighting: [1, 4, 6, 4, 1].
    if (n >= 5) {
        for (i = 2; i <= n - 3; i++) {
            flag = true;
            for (j = i - 2; j <= i + 2; j++) {
                if (source[j] < -90.0) {
                    flag = false;
                    break;
                }
            }
            if (flag) {
                smoothed[i] = (source[i - 2]
                               +4.0*source[i - 1]
                               +6.0*source[i]
                               +4.0*source[i + 1]
                               +source[i + 2]) / 16.0;
            }
            else {
                smoothed[i] = source[i];
            }
        }
    }
    // Calculate inner edges (only 1 neighbour each side) weighted: [1, 2, 1].
    if (n >= 3) {
        flag = true;
        for (i = 0; i <= 2; i++) {
            if (source[i] < -90.0) {
                flag = false;
                break;
            }
        }
        if (flag) {
            smoothed[1] = (source[0]+2.0*source[1]+source[2]) / 4.0;
        }
        else {
            smoothed[1] = source[1];
        }
        if (n > 3) {
            flag = true;
            for (i = n - 3; i < n; i++) {
                if (source[i] < -90.0) {
                    flag = false;
                    break;
                }
            }
            if (flag) {
                smoothed[n - 2] = (source[n - 3]
                                   +2.0*source[n - 2]
                                   +source[n - 1]) / 4.0;
            }
            else {
                smoothed[n - 2] = source[n - 2];
            }
        }
    }
    // Copy start and end values of array.
    smoothed[0] = source[0];
    smoothed[n - 1] = source[n - 1];
}

/**
 * Calculate a pseudo date that changes at another hour past midnight
 * 
 * @param    yr          Year
 * @param    mon         Month number
 * @param    day         Day of month
 * @param    hr          Hour of day
 * @param    reset_hr    The new boundary hour instead of midnight (default 5)
 * @param    pd          Pointer to a pseudo_date structure
 */
void pseudo_date(
    int yr,
    int mon,
    int day,
    int hr,
    int reset_hr,
    struct pseudo_date *pd
) {
    int adjusted_jd;
    int adjusted_year;
    // Using julian function due to weird behaviour at 23:00 with
    // struct tm and mktime().
    if (hr < reset_hr) {
        adjusted_jd = julian(yr, mon, day) - 1;
    }
    else {
        adjusted_jd = julian(yr, mon, day);
    }
    // When ordinal day 1 (Jan 1) shifts to 0, bump it to end of previous year.
    if (adjusted_jd == 0) {
        adjusted_jd = julian(yr - 1, 12, 31);
        adjusted_year = yr - 1;
    }
    else {
        adjusted_year = yr;
    }
    // Fill in pseudo date structure.
    pd->yday = adjusted_jd;
    pd->year = adjusted_year;
}

/**
 * Load hourly data until pseudo-date changes
 * 
 * @param    inp            Input file pointer
 * @param    struct_day     fwi_day structure to load hourly data into
 * @param    struct_hr      fwi_hr structure to store next hour's data in
 * @param    reset_hour     The new boundary hour instead of midnight
 *                              (default 5)
 * @return                  Number of arguments read by fscanf()
 */
int read_row_daily_summaries(
    FILE *inp,
    struct fwi_day *struct_day,
    struct fwi_hr *struct_hr,
    int reset_hour
) {
    int err = 0;
    char comma[1];
    int i, year, month, day, hour, h;
    double _, ws, percent_cured, sunrise, sunset;
    double ffmc, dmc, dc, isi, bui, fwi, dsr;
    double mcgfmc_matted, mcgfmc_standing, gfmc, gsi, gfwi, pmc, psi;
    struct pseudo_date p_date;
    for (i = 0; true; i++) {
        if (struct_hr->flag) {
            // Don't read in another line when previous struct_hr has not been
            // placed into struct_day yet (when p_date just changed).
            err = fscanf(
                inp,
                "%lf%c%lf%c%lf%c"  // lat, long, timezone
                "%d%c%d%c%d%c%d%c"  // yr, mon, day, hr
                "%lf%c%lf%c%lf%c%lf%c"  // temp, rh, ws, prec
                "%lf%c%lf%c%lf%c"  // grass_fuel_load, percent_cured, solrad
                "%lf%c%lf%c%lf%c"  // sunrise, sunset, sunlight_hours
                "%lf%c%lf%c"  // prec_cumulative, canopy_drying
                "%lf%c%lf%c%lf%c%lf%c"  // mcffmc, ffmc, dmc, dc
                "%lf%c%lf%c%lf%c%lf%c"  // isi, bui, fwi, dsr
                "%lf%c%lf%c"  // mcgfmc_matted, mcgfmc_standing
                "%lf%c%lf%c%lf%c"  // gfmc, gsi, gfwi
                "%lf%c%lf",  // pmc, psi
                &_, comma, &_, comma, &_, comma,
                &year, comma, &month, comma, &day, comma, &hour, comma,
                &_, comma, &_, comma, &ws, comma, &_, comma,
                &_, comma, &percent_cured, comma, &_, comma,
                &sunrise, comma, &sunset, comma, &_, comma,
                &_, comma, &_, comma,
                &_, comma, &ffmc, comma, &dmc, comma, &dc, comma,
                &isi, comma, &bui, comma, &fwi, comma, &dsr, comma,
                &mcgfmc_matted, comma, &mcgfmc_standing, comma,
                &gfmc, comma, &gsi, comma, &gfwi, comma,
                &pmc, comma, &psi
            );
            if (err == EOF) {
                // Reached end of input file, exit.
                return err;
            }
            struct_hr->year = year;
            struct_hr->month = month;
            struct_hr->day = day;
            struct_hr->hour = hour;
            struct_hr->ws = ws;
            struct_hr->percent_cured = percent_cured;
            struct_hr->sunrise = sunrise;
            struct_hr->sunset = sunset;
            struct_hr->ffmc = ffmc;
            struct_hr->dmc = dmc;
            struct_hr->dc = dc;
            struct_hr->isi = isi;
            struct_hr->bui = bui;
            struct_hr->fwi = fwi;
            struct_hr->dsr = dsr;
            struct_hr->mcgfmc_matted = mcgfmc_matted;
            struct_hr->mcgfmc_standing = mcgfmc_standing;
            struct_hr->gfmc = gfmc;
            struct_hr->gsi = gsi;
            struct_hr->gfwi = gfwi;
            struct_hr->pmc = pmc;
            struct_hr->psi = psi;
        }
        // Calculate pseudo date from new hour or previously held hour.
        pseudo_date(
            struct_hr->year,
            struct_hr->month,
            struct_hr->day,
            struct_hr->hour,
            reset_hour,
            &p_date
        );
        if (struct_day->n_hrs == 0) {
            // Update p_date if struct_day is new.
            struct_day->p_day->yday = p_date.yday;
            struct_day->p_day->year = p_date.year;
        }
        if (p_date.yday == struct_day->p_day->yday &&
                p_date.year == struct_day->p_day->year) {
            // Copy struct_hr values to corresponding hour in struct_day.
            h = struct_day->n_hrs;
            struct_day->hour[h]->year = struct_hr->year;
            struct_day->hour[h]->month = struct_hr->month;
            struct_day->hour[h]->day = struct_hr->day;
            struct_day->hour[h]->hour = struct_hr->hour;
            struct_day->hour[h]->ws = struct_hr->ws;
            struct_day->hour[h]->percent_cured = struct_hr->percent_cured;
            struct_day->hour[h]->sunrise = struct_hr->sunrise;
            struct_day->hour[h]->sunset = struct_hr->sunset;
            struct_day->hour[h]->ffmc = struct_hr->ffmc;
            struct_day->hour[h]->dmc = struct_hr->dmc;
            struct_day->hour[h]->dc = struct_hr->dc;
            struct_day->hour[h]->isi = struct_hr->isi;
            struct_day->hour[h]->bui = struct_hr->bui;
            struct_day->hour[h]->fwi = struct_hr->fwi;
            struct_day->hour[h]->dsr = struct_hr->dsr;
            struct_day->hour[h]->mcgfmc_matted = struct_hr->mcgfmc_matted;
            struct_day->hour[h]->mcgfmc_standing = struct_hr->mcgfmc_standing;
            struct_day->hour[h]->gfmc = struct_hr->gfmc;
            struct_day->hour[h]->gfwi = struct_hr->gfwi;
            struct_day->hour[h]->gsi = struct_hr->gsi;
            struct_day->hour[h]->pmc = struct_hr->pmc;
            struct_day->hour[h]->psi = struct_hr->psi;
            struct_day->n_hrs++;
            // Flag when struct_hr has been placed into struct_day (used).
            struct_hr->flag = true;
        }
        else {
            // New pseudo-date, exit function but still hold updated struct_hr!
            struct_hr->flag = false;
            return err;
        }
    }
}

/**
 * Calculate daily summaries given hourly FWI indices from a pseudo date
 * 
 * @param    struct_day             Structure of FWI outputs for a pseudo-date
 * @param    DATE_GRASS_STANDING    Date of matted to standing transition
 * @param    bw_threshold           isi_smooth threshold for active burning
 *                                      (default 5)
 * @return                          Structure of peak FWI conditions
 */
struct daily_summaries generate_daily_summaries(
    struct fwi_day struct_day,
    struct tm *DATE_GRASS_STANDING,
    double bw_threshold
) {
    struct daily_summaries struct_ds;
    int i;
    /*** Copy date to output ***/
    struct_ds.year = struct_day.hour[0]->year;
    struct_ds.month = struct_day.hour[0]->month;
    struct_ds.day = struct_day.hour[0]->day;
    // Format sunrise and sunset as hh:mm instead of decimal hours.
    double sr, ss;
    sr = struct_day.hour[0]->sunrise;
    ss = struct_day.hour[0]->sunset;
    sprintf(struct_ds.sunrise, "%02d:%02d", (int)sr, (int)(60 * (sr-(int)sr)));
    sprintf(struct_ds.sunset, "%02d:%02d", (int)ss, (int)(60 * (ss-(int)ss)));
    /*** Find daily peak active burning hour ***/
    int peak_time = 0;
    double ffmc_max = 0;
    bool ab_flag = false;
    struct tm t_ab0 = {
        .tm_year = struct_day.hour[0]->year - 1900,
        .tm_mon = struct_day.hour[0]->month - 1,
        .tm_mday = struct_day.hour[0]->day,
        .tm_hour = struct_day.hour[0]->hour,
        .tm_isdst = -1
    };
    struct tm t_ab1 = t_ab0;
    double *ws_pt = (double*)malloc(sizeof(double) * struct_day.n_hrs);
    for (i = 0; i < struct_day.n_hrs; i++) {
        ws_pt[i] = struct_day.hour[i]->ws;
    }
    double *ws_smooth_pt = (double*)malloc(sizeof(double) * struct_day.n_hrs);
    smooth_binomial_5pt(ws_pt, struct_day.n_hrs, ws_smooth_pt);
    for (i = 0; i < struct_day.n_hrs; i++) {
        struct_day.hour[i]->smooth_ws = ws_smooth_pt[i];
        struct_day.hour[i]->smooth_isi = initial_spread_index(
            struct_day.hour[i]->ffmc,
            struct_day.hour[i]->smooth_ws
        );
        // Find first and last hours of active burning.
        if (struct_day.hour[i]->smooth_isi >= bw_threshold) {
            if (!ab_flag) {
                t_ab0.tm_year = struct_day.hour[i]->year - 1900;
                t_ab0.tm_mon = struct_day.hour[i]->month - 1;
                t_ab0.tm_mday = struct_day.hour[i]->day;
                t_ab0.tm_hour = struct_day.hour[i]->hour;
                ab_flag = true;
            }
            t_ab1.tm_year = struct_day.hour[i]->year - 1900;
            t_ab1.tm_mon = struct_day.hour[i]->month - 1;
            t_ab1.tm_mday = struct_day.hour[i]->day;
            t_ab1.tm_hour = struct_day.hour[i]->hour;
        }
        if (struct_day.hour[i]->ffmc > ffmc_max) {
            ffmc_max = struct_day.hour[i]->ffmc;
        }
        if (struct_day.hour[i]->smooth_isi >
                struct_day.hour[peak_time]->smooth_isi) {
            peak_time = i;
        }
    }
    if (ffmc_max < 85.0) {
        // 12 hours into pseudo date.
        peak_time =  12;
    }
    struct_ds.peak_hour = struct_day.hour[peak_time]->hour;
    if (ab_flag) {
        struct_ds.duration = (int)difftime(mktime(&t_ab1), mktime(&t_ab0))
                             /3600 + 1;
    }
    else {
        struct_ds.duration = 0;
    }
    /*** Add FWI components at peak burning hour ***/
    struct_ds.ffmc = struct_day.hour[peak_time]->ffmc;
    struct_ds.dmc = struct_day.hour[peak_time]->dmc;
    struct_ds.dc = struct_day.hour[peak_time]->dc;
    struct_ds.isi = struct_day.hour[peak_time]->isi;
    struct_ds.bui = struct_day.hour[peak_time]->bui;
    struct_ds.fwi = struct_day.hour[peak_time]->fwi;
    struct_ds.dsr = struct_day.hour[peak_time]->dsr;
    struct_ds.gfmc = struct_day.hour[peak_time]->gfmc;
    struct_ds.gsi = struct_day.hour[peak_time]->gsi;
    struct_ds.gfwi = struct_day.hour[peak_time]->gfwi;
    struct_ds.pmc = struct_day.hour[peak_time]->pmc;
    struct_ds.psi = struct_day.hour[peak_time]->psi;
    struct_ds.ws_smooth = struct_day.hour[peak_time]->smooth_ws;
    struct_ds.isi_smooth = struct_day.hour[peak_time]->smooth_isi;
    // Recalculate if grassland fuel matted or standing.
    bool standing;
    double mcgfmc;
    struct tm ts = {
        .tm_year = struct_day.hour[peak_time]->year - 1900,  // Since 1900.
        .tm_mon = struct_day.hour[peak_time]->month - 1,  // 0-indexed month.
        .tm_mday = struct_day.hour[peak_time]->day,
        .tm_hour = 0,
        .tm_isdst = -1
    };
    if (GRASS_TRANSITION &&
            difftime(mktime(&ts), mktime(DATE_GRASS_STANDING)) < 0) {
        standing = false;
        mcgfmc = struct_day.hour[peak_time]->mcgfmc_matted;
    }
    else {
        standing = true;
        mcgfmc = struct_day.hour[peak_time]->mcgfmc_standing;
    }
    struct_ds.gsi_smooth = grassland_spread_index(
        mcgfmc,
        struct_ds.ws_smooth,
        struct_day.hour[peak_time]->percent_cured,
        standing
    );
    // Deallocate memory.
    free(ws_pt);
    free(ws_smooth_pt);
    return struct_ds;
}


/*** Command line file execution *********************************************/

int main(int argc, char *argv[])
{
    if (argc < 3) {
        printf("\n########\nhelp/usage:\n"
               "%s input output [reset_hr] "
               "[bw_threshold] [silent]\n\n", argv[0]);
        puts("argument descriptions:\n"
             "input           Input CSV data file\n"
             "output          Output CSV file name and location\n"
             "reset_hr        Hour defining new day to summarize (default 5)\n"
             "bw_threshold    isi_smooth threshold for active burning "
                                 "(default 5)\n"
             "silent          Suppress print statements (default False)\n"
             "########\n\n");
        exit(1);
    }
    // Headers for CSV files.
    static const char *header_in = "lat,long,timezone,yr,mon,day,hr,temp,rh,"
                                   "ws,prec,grass_fuel_load,percent_cured,"
                                   "solrad,sunrise,sunset,sunlight_hours,"
                                   "prec_cumulative,canopy_drying,"
                                   "mcffmc,ffmc,dmc,dc,isi,bui,fwi,dsr,"
                                   "mcgfmc_matted,mcgfmc_standing,gfmc,gsi,"
                                   "gfwi,pmc,psi";
    static const char *header_out = "yr,mon,day,sunrise,sunset,peak_hr,"
                                    "duration,ffmc,dmc,dc,isi,bui,fwi,dsr,"
                                    "gfmc,gsi,gfwi,pmc,psi,ws_smooth,"
                                    "isi_smooth,gsi_smooth";
    /*** Load optional arguments if provided, or set to default ***/
    int reset_hr;
    double bw_threshold;
    bool silent;
    if (argc > 3) {
        reset_hr = atoi(argv[3]);
    }
    else {
        reset_hr = 5;
    }
    if (argc > 4) {
        bw_threshold = atof(argv[4]);
    }
    else {
        bw_threshold = 5.0;
    }
    if (argc > 5) {
        if (strcmp(argv[5], "true") == 0) {
            silent = true;
        }
        else if (strcmp(argv[5], "false") == 0) {
            silent = false;
        }
        else {
            puts("\n'silent' can only be [true], [false], or blank "
                 "(default false)");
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
        printf("\n########\nFWI2025: Daily Summaries (%s)\n\n", version());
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
    FILE *out = fopen(argv[2], "w");
    if (out == NULL) {
        printf("\nError: Output file can not be opened\n%s\n", argv[2]);
        exit(1);
    }
    if (!silent) {
        printf("Saving outputs to file >>> %s\n\n", argv[2]);
    }
    fprintf(out, "%s\n", header_out);
    if (!silent) {
        puts("Summarizing to daily");
    }
    /*** Initialize parameters ***/
    // Allocate storage in struct_day including all internal structures.
    struct fwi_day *struct_day = (struct fwi_day*)malloc(
        sizeof(struct fwi_day)
    );
    struct_day->p_day = (struct pseudo_date*)malloc(
        sizeof(struct pseudo_date)
    );
    for (int i = 0; i< 24; i++) {
        struct_day->hour[i] = (struct fwi_hr*)malloc(sizeof(struct fwi_hr));
    }
    struct_day->n_hrs = 0;
    struct fwi_hr *struct_hr;
    struct_hr = (struct fwi_hr*)malloc(sizeof(struct fwi_hr));
    // Flag for when struct_hr is new or has been placed into struct_day.
    struct_hr->flag = true;
    int err = 1;
    // Read CSV header and first row.
    check_header_match(inp, header_in);
    err = read_row_daily_summaries(inp, struct_day, struct_hr, reset_hr);
    // Use first year in data for matted to standing transition date and adjust
    // between Northern or Southern Hemisphere (S_HEMISPHERE = 0 or 1 resp.).
    struct tm DATE_GRASS_STANDING = {
        .tm_year = struct_day->hour[0]->year - 1900 + S_HEMISPHERE,
        .tm_mon = MON_STANDING - 1,
        .tm_mday = DAY_STANDING,
        .tm_isdst = -1
    };
    while (err > 0) {  // While there is a next row of data in input file.
        // Run summaries only when there are at least 12 hours in pseudo date.
        if (struct_day->n_hrs > 12) {
            struct daily_summaries struct_ds = generate_daily_summaries(
                *struct_day,
                &DATE_GRASS_STANDING,
                bw_threshold
            );
            fprintf(
                out,
                "%d,%d,%d,"
                "%s,%s,"
                "%d,%d,"
                "%.4f,%.4f,%.4f,"
                "%.4f,%.4f,%.4f,%.4f,"
                "%.4f,%.4f,%.4f,"
                "%.4f,%.4f,"
                "%.4f,%.4f,%.4f\n",
                struct_ds.year, struct_ds.month, struct_ds.day,
                struct_ds.sunrise, struct_ds.sunset,
                struct_ds.peak_hour, struct_ds.duration,
                struct_ds.ffmc, struct_ds.dmc, struct_ds.dc,
                struct_ds.isi, struct_ds.bui, struct_ds.fwi, struct_ds.dsr,
                struct_ds.gfmc, struct_ds.gsi, struct_ds.gfwi,
                struct_ds.pmc, struct_ds.psi,
                struct_ds.ws_smooth, struct_ds.isi_smooth, struct_ds.gsi_smooth
            );
        }
        /*** Prepare for and load in next day ***/
        struct_day->n_hrs = 0;
        err = read_row_daily_summaries(inp, struct_day, struct_hr, reset_hr);
    }
    // Calculate one more day after end of file is reached.
    if (struct_day->n_hrs > 12) {
        struct daily_summaries struct_ds = generate_daily_summaries(
            *struct_day,
            &DATE_GRASS_STANDING,
            bw_threshold
        );
        fprintf(
            out,
            "%d,%d,%d,"
            "%s,%s,"
            "%d,%d,"
            "%.4f,%.4f,%.4f,"
            "%.4f,%.4f,%.4f,%.4f,"
            "%.4f,%.4f,%.4f,"
            "%.4f,%.4f,"
            "%.4f,%.4f,%.4f\n",
            struct_ds.year, struct_ds.month, struct_ds.day,
            struct_ds.sunrise, struct_ds.sunset,
            struct_ds.peak_hour, struct_ds.duration,
            struct_ds.ffmc, struct_ds.dmc, struct_ds.dc,
            struct_ds.isi, struct_ds.bui, struct_ds.fwi, struct_ds.dsr,
            struct_ds.gfmc, struct_ds.gsi, struct_ds.gfwi,
            struct_ds.pmc, struct_ds.psi,
            struct_ds.ws_smooth, struct_ds.isi_smooth, struct_ds.gsi_smooth
        );
    }
    // Deallocate memory.
    free(struct_day->p_day);
    for (int i = 0; i < 24; i++) {
        free(struct_day->hour[i]);
    }
    free(struct_day);
    free(struct_hr);
    fclose(inp);
    fclose(out);
    if (!silent) {
        puts("########\n");
    }
    return 0;
}
