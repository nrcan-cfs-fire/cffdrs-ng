/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/

/*
Compute hourly FWI indices for an input hourly weather stream.
*/


/*** Import packages *********************************************************/

#include "util.h"
#include "NG_FWI.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>


/*** Command line file execution *********************************************/

int main(int argc, char *argv[])
{
    if (argc < 4) {
        printf("\n########\nhelp/usage:\n"
               "%s input output timezone "
               "[ffmc_old] [mcffmc_old] [dmc_old] [dc_old] "
               "[mcgfmc_matted_old] [mcgfmc_standing_old] "
               "[prec_cumulative] [canopy_drying] [silent]\n\n", argv[0]);
        puts("argument descriptions:\n"
             "input                  Input CSV data file, columns:\n"
                                        "lat, long, yr, mon, day, hr, temp, \n"
                                        "rh, ws, prec, [solrad], \n"
                                        "[percent_cured], [grass_fuel_load]\n"
             "output                 Output CSV file name and location\n"
             "timezone               UTC offset [h]\n"
             "ffmc_old               Previous FFMC value (default 85, n for \n"
                                        "mcffmc_old instead)\n"
             "mcffmc_old             Previous mcffmc value [%] (default n \n"
                                        "for input in ffmc_old instead)\n"
             "dmc_old                Previous DMC value (default 6)\n"
             "dc_old                 Previous DC value (default 15)\n"
             "mcgfmc_matted_old      Previous matted mcgfmc value [%] \n"
                                        "(default is mcffmc when FFMC = 85)\n"
             "mcgfmc_standing_old    Previous standing mcgfmc value [%] \n"
                                        "(default is mcffmc when FFMC = 85)\n"
             "pmc_old                Previous PMC value (default 10)\n"
             "prec_cumulative_old    Previous cumulative precipitation this \n"
                                        " rain event [mm] (default 0)\n"
             "canopy_drying_old      Previous canopy drying (default 0)\n"
             "silent                 Suppresses informative print \n"
                                        " statements (default false)\n"
             "########\n\n");
        exit(1);
    }
    // Headers for CSV files.
    // `grass_fuel_load`, `percent_cured`, and/or `solrad` are optional;
    static const char *header_req = "lat,long,yr,mon,day,hr,temp,rh,ws,prec";
    static const char *header_out = (
        "lat,long,timezone,yr,mon,day,hr,temp,rh,ws,prec,"
        "grass_fuel_load,percent_cured,solrad,sunrise,sunset,sunlight_hours,"
        "prec_cumulative,canopy_drying,mcffmc,ffmc,dmc,dc,isi,bui,fwi,dsr,"
        "mcgfmc_matted,mcgfmc_standing,gfmc,gsi,gfwi,pmc"
    );
    /*** Load required timezone argument ***/
    double utc_off = atof(argv[3]);
    /*** Load optional arguments if provided, or set to default ***/
    double ffmc_old, mcffmc_old, dmc_old, dc_old;
    double mcgfmc_matted_old, mcgfmc_standing_old, pmc_old;
    double prec_cumulative_old, canopy_drying_old;
    bool silent;
    if (argc > 4) {
        if (*argv[4] == 'n') ffmc_old = -1.0;
        else ffmc_old = atof(argv[4]);
    }
    else {
        ffmc_old = FFMC_DEFAULT;
    }
    if (argc > 5) {
        if (*argv[5] == 'n') mcffmc_old = -1.0;
        else mcffmc_old = atof(argv[5]);
    }
    else {
        mcffmc_old = -1.0;
    }
    if (argc > 6) dmc_old = atof(argv[6]);
    else dmc_old = DMC_DEFAULT;
    if (argc > 7) dc_old = atof(argv[7]);
    else dc_old = DC_DEFAULT;
    if (argc > 8) mcgfmc_matted_old = atof(argv[8]);
    else mcgfmc_matted_old = ffmc_to_mcffmc(85.0);
    if (argc > 9) mcgfmc_standing_old = atof(argv[9]);
    else mcgfmc_standing_old = ffmc_to_mcffmc(85.0);
    if (argc > 10) pmc_old = atof(argv[10]);
    else pmc_old = PMC_DEFAULT;
    if (argc > 11) prec_cumulative_old = atof(argv[11]);
    else prec_cumulative_old = 0.0;
    if (argc > 12) canopy_drying_old = atof(argv[12]);
    else canopy_drying_old = 0.0;
    if (argc > 13) {
        if (strcmp(argv[13], "true") == 0) {
            silent = true;
        }
        else if (strcmp(argv[13], "false") == 0) {
            silent = false;
        }
        else {
            puts("silent can only be true or false (default false)");
            exit(1);
        }
    }
    else {
        silent = false;
    }
    if (argc > 14) puts("Warning: too many arguments provided, some unused\n");
    if (!silent) {
        printf("\n########\nFWI2025 (%s)\n\n", version());
    }
    /*** Open input and output files ***/
    if (strcmp(argv[1], argv[2]) == 0) {
        puts("Input and Output files have to be different!");
        exit(1);
    }
    FILE *inp = fopen(argv[1], "r");
    if (inp == NULL) {
        printf("Input file %s does not exist\n", argv[1]);
        exit(1);
    }
    if (!silent) {
        printf("Opening input file >>> %s\n", argv[1]);
    }
    FILE *out = fopen(argv[2], "w");
    if (out == NULL) {
        printf("Output file %s can not be opened\n", argv[2]);
        exit(1);
    }
    if (!silent) {
        printf("Saving outputs to file >>> %s\n\n", argv[2]);
    }
    fprintf(out, "%s\n", header_out);
    /*** Check that input values are not outside valid ranges ***/
    // In C version, weather variables are checked as each row is read in.
    double mcffmc;
    if (mcffmc_old == -1.0) {
        if (ffmc_old == -1.0) {
            puts("Either ffmc_old OR mcffmc_old should be n, not both");
            exit(1);
        }
        else if (ffmc_old < 0.0 || ffmc_old > 101.0) {
            puts("ffmc_old must be between 0-101");
            exit(1);
        }
        else {
            mcffmc = ffmc_to_mcffmc(ffmc_old);
        }
    }
    else {
        if (ffmc_old == -1.0) {
            if (mcffmc_old < 0.0 || mcffmc_old > 250.0) {
                puts("mcffmc_old must be between 0-250%");
                exit(1);
            }
            else {
                mcffmc = mcffmc_old;
            }
        }
        else {
            puts("One of ffmc_old OR mcffmc_old should be n, not neither");
            exit(1);
        }
    }
    if (dmc_old < 0.0) {
        puts("dmc_old must be >= 0");
        exit(1);
    }
    if (dc_old < 0.0) {
        puts("dc_old must be >= 0");
        exit(1);
    }
    if (mcgfmc_matted_old < 0.0) {
        puts("mcgfmc_matted_old must be >= 0");
        exit(1);
    }
    if (mcgfmc_standing_old < 0.0) {
        puts("mcgfmc_standing_old must be >= 0");
        exit(1);
    }
    if (pmc_old < -10.0) {
        puts("pmc_old must be >= -10");
        exit(1);
    }
    if (prec_cumulative_old < 0.0) {
        puts("prec_cumulative must be >= 0");
        exit(1);
    }
    if (canopy_drying_old < 0.0) {
        puts("canopy_drying must be >= 0\n");
        exit(1);
    }
    /*** Print message with the startup values used ***/
    if (!silent) {
        puts("Startup values used:");
        if (ffmc_old < 0) {
            printf("FFMC = n and mcffmc = %.4f %%\n", mcffmc_old);
        }
        else if (mcffmc_old < 0) {
            printf("FFMC = %.4f and mcffmc = n %%\n", ffmc_old);
        }
        printf("DMC = %.4f and DC = %.4f\n", dmc_old, dc_old);
        printf("mcgfmc matted = %.4f %% and standing = %.4f %%\n",
               mcgfmc_matted_old, mcgfmc_standing_old);
        printf("PMC = %.4f\n", pmc_old);
        printf("cumulative precipitation = %.4f mm and canopy drying = %.1f\n",
               prec_cumulative_old, canopy_drying_old);
        puts("\nRunning FWI2025");
    }
    /*** Initialize parameters ***/
    // mcffmc initialized when checking that values are within ranges.
    double mcdmc, mcdc, mcgfmc_matted, mcgfmc_standing, pmc, prec_og;
    int err;
    struct wx_hr cur, old;
    cur.timezone = utc_off;
    struct optional_params need_flags = {false, false, false};
    mcdmc = dmc_to_mcdmc(dmc_old);
    mcdc = dc_to_mcdc(dc_old);
    mcgfmc_standing = mcgfmc_standing_old;
    mcgfmc_matted = mcgfmc_matted_old;
    pmc = pmc_old;
    double canopy[] = {prec_cumulative_old, canopy_drying_old};
    // Read CSV header and first row.
    check_header_FWI(inp, header_req, &need_flags);
    err = read_row_inputs(
        inp,
        &cur,
        &need_flags,
        DEFAULT_GRASS_FUEL_LOAD,
        MON_GREEN_UP,
        DAY_GREEN_UP
    );
    // Swap and save original precipitation before rounding.
    prec_og = cur.prec;
    cur.prec = round(10.0*cur.prec) / 10.0;
    old.day = -1;  // Ensure sun_times() calculation happens first loop. 
    // Use first year in data for matted to standing transition date and adjust
    // between Northern or Southern Hemisphere (S_HEMISPHERE = 0 or 1 resp.).
    // Does not account for fire seasons continuous across multiple years.
    struct tm DATE_GRASS_STANDING = {
        .tm_year = cur.year - 1900 + S_HEMISPHERE,
        .tm_mon = MON_STANDING - 1,
        .tm_mday = DAY_STANDING,
        .tm_isdst = -1
    };
    /*** Loop over every row in input file ***/
    double t_sun[2], prec_sum;
    double ffmc, dmc, dc, isi, bui, fwi, dsr, mcgfmc, gfmc, gsi, gfwi;
    double t_diff;
    bool standing;
    while (err > 0) {
        /*** Update sun times and canopy ***/
        if (cur.day != old.day || cur.mon != old.mon) {
            sun_times(
                cur.lat,
                cur.lon,
                cur.timezone,
                cur.timestamp,
                DRYING_DAY_ZA,
                t_sun
            );
            cur.sunrise = t_sun[0];
            cur.sunset = t_sun[1];
        }
        // canopy is a double array of: prec_sum0, canopy_drying.
        canopy_intercept(cur.prec, canopy);
        prec_sum = canopy[0] + cur.prec;
        /*** Calculate new pine components ***/
        mcffmc = fine_fuel_moisture_code(
            mcffmc,
            cur.temp,
            cur.rh,
            cur.ws,
            cur.prec,
            canopy[0],
            1.0
        );
        mcdmc = duff_moisture_code(
            mcdmc,
            (double) cur.hour,
            cur.temp,
            cur.rh,
            cur.prec,
            cur.sunrise,
            cur.sunset,
            canopy[0],
            1.0
        );
        mcdc = drought_code(
            mcdc,
            (double) cur.hour,
            cur.temp,
            cur.prec,
            cur.sunrise,
            cur.sunset,
            canopy[0],
            1.0
        );
        // Convert to codes for output, but loop over moisture contents.
        ffmc = mcffmc_to_ffmc(mcffmc);
        dmc = mcdmc_to_dmc(mcdmc);
        dc = mcdc_to_dc(mcdc);
        // Indices.
        isi = initial_spread_index(ffmc, cur.ws);
        bui = buildup_index(dmc, dc);
        fwi = fire_weather_index(isi, bui);
        dsr = daily_severity_rating(fwi);
        /*** Calculate new grassland components ***/
        mcgfmc_matted = grassland_fuel_moisture_code(
            mcgfmc_matted,
            cur.temp,
            cur.rh,
            cur.ws,
            cur.prec,
            cur.solrad,
            cur.grass_fuel_load,
            false,
            1.0
        );
        mcgfmc_standing = grassland_fuel_moisture_code(
            mcgfmc_standing,
            cur.temp,
            cur.rh,
            cur.ws,
            cur.prec,
            cur.solrad,
            cur.grass_fuel_load,
            true,
            1.0
        );
        // Check if matted to standing transition happened already.
        if (GRASS_TRANSITION && difftime(mktime(&cur.timestamp),
                                         mktime(&DATE_GRASS_STANDING)) < 0) {
            standing = false;
            mcgfmc = mcgfmc_matted;
        }
        else {
            standing = true;
            mcgfmc = mcgfmc_standing;
        }
        gfmc = mcgfmc_to_gfmc(mcgfmc, cur.ws, cur.percent_cured);
        gsi = grassland_spread_index(
            mcgfmc,
            cur.ws,
            cur.percent_cured,
            standing
        );
        gfwi = grassland_fire_weather_index(gsi, cur.grass_fuel_load);
        /*** Calculate new peatland components ***/
        pmc = peatland_moisture_code(
            pmc,
            cur.temp,
            cur.prec,
            cur.solrad,
            canopy[0]
        );
        // psi = peatland_spread_index(pmc, isi);
        /*** Write out ***/
        save_csv(
            out,
            "%f,%f,%f,"
            "%d,%d,%d,%d,"
            "%f,%f,%f,%f,"
            "%f,%f,"
            "%f,%.4f,%.4f,%.4f,"
            "%.4f,%.4f,"
            "%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,%.4f,"
            "%.4f,%.4f,%.4f,%.4f,%.4f,%.4f\n",
            cur.lat, cur.lon, cur.timezone,
            cur.year, cur.mon, cur.day, cur.hour,
            cur.temp, cur.rh, cur.ws, prec_og,
            cur.grass_fuel_load, cur.percent_cured,
            cur.solrad, cur.sunrise, cur.sunset, cur.sunset - cur.sunrise,
            prec_sum, canopy[1],
            mcffmc, ffmc, dmc, dc, isi, bui, fwi, dsr,
            mcgfmc_matted, mcgfmc_standing, gfmc, gsi, gfwi, pmc
        );
        /*** Prepare for and load in next row ***/
        canopy[0] = prec_sum;
        old = cur;
        err = read_row_inputs(
            inp,
            &cur,
            &need_flags,
            DEFAULT_GRASS_FUEL_LOAD,
            MON_GREEN_UP,
            DAY_GREEN_UP
        );
        // Swap and save original precipitation before rounding.
        prec_og = cur.prec;
        cur.prec = round(10.0*cur.prec) / 10.0;
        /*** Check if rows match location and are sequential by hour ***/
        if (err > 0) {
            if (old.lon != cur.lon || old.lat != cur.lat) {
                char ts0[26], ts1[26];
                asctime_s(ts0, sizeof ts0, &old.timestamp);
                asctime_s(ts1, sizeof ts1, &cur.timestamp);
                printf(
                    "lat and long inconsistent between %s and %s\n", ts0, ts1
                );
                exit(1);
            }
            t_diff = difftime(mktime(&cur.timestamp), mktime(&old.timestamp));
            if (t_diff != 3600.0) {
                char ts0[26], ts1[26];
                asctime_s(ts0, sizeof ts0, &old.timestamp);
                asctime_s(ts1, sizeof ts1, &cur.timestamp);
                printf(
                    "Rows must be sequential by hour but went from %s to %s\n",
                    ts0,
                    ts1
                );
                exit(1);
            }
        }
    }
    // Close file connections.
    fclose(inp);
    fclose(out);
    if (!silent) {
        puts("########\n");
    }
    return 0;
}
