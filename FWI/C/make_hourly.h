/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/


/*
Compute hourly weather from daily minimum and maximum (minmax) values.
*/


/*** Include guard and import libraries **************************************/

#ifndef _MAKE_HOURLY
#define _MAKE_HOURLY


/*** Forward declarations ****************************************************/

/**
 * Predict hourly values for a single weather variable
 *
 * @param    var_ss0      Yesterday's value at sunset
 * @param    sunset0      Yesterday's time of sunset
 * @param    var_min      Today's minimum variable value
 * @param    var_max      Today's maximum variable value
 * @param    sunrise      Today's time of sunrise
 * @param    sunset       Today's time of sunset
 * @param    var_min2     Tomorrow's minimum variable value
 * @param    sunrise2     Tomorrow's time of sunrise
 * @param    abg[3]       Alpha, beta, gamma constants to use
 * @param    min_value    Minimum variable value to floor predictions
 * @param    max_value    Maximum variable value to cap predictions
 * @param    v_hr[24]     Array of predicted hourly values for today to output
 * @return                Today's value at sunset
 */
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
);

#endif
