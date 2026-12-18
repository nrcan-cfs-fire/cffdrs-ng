/*
This Source Code Form is subject to the terms of the Mozilla Public
License, v. 2.0. If a copy of the MPL was not distributed with this
file, You can obtain one at https://mozilla.org/MPL/2.0/.
*/


/*
Functions to run hourly FWI, see NG_FWI_main.c for the main() script. These 
functions were separated from main() to allow for other scripts (and their
corresponding main() functions to use).
*/


/*** Import packages *********************************************************/

#include "NG_FWI.h"
#include <math.h>


/*** Functions ***************************************************************/

double prec_effective(double prec, double prec_sum0, double threshold,
                      double subtract, double rate)
{
    // In C, check against threshold + 0.01 due to this rough rounding method.
    if ((round(10.0*(prec+prec_sum0)) / 10.0) <= threshold + 0.01) {
        // Not enough rain to saturate canopy.
        return(0.0);
    }
    else if ((round(10.0*prec_sum0) / 10.0) > threshold + 0.01) {
        // Already saturated canopy previously.
        return(prec * rate);
    }
    else {
        // Canopy just saturated this timestep, apply intercept.
        return((prec_sum0+prec)*rate - subtract);
    }
}

double drying_units()
{
    // Possible factors might include: temp, rh, ws, rain, solrad.
    return(1.0);
}

void canopy_intercept(double prec, double *canopy)
{
    if ((round(10.0*prec) / 10.0 > 0.0) || canopy[0] == 0.0) {  // If raining.
        // prec is added to prec_sum0 in main() loop, not here.
        canopy[1] = 0.0;
    }
    else {
        canopy[1] += drying_units();
        if (canopy[1] >= CANOPY_DRYING_LIMIT) {  // If dry.
            canopy[0] = 0.0;
            canopy[1] = 0.0;
        }
    }
}

double ffmc_to_mcffmc(double ffmc)
{
    return((14875.0/101.0) * (101.0-ffmc) / (59.5+ffmc));
}

double mcffmc_to_ffmc(double mcffmc)
{
    return((59.5 * (250.0-mcffmc) / ((14875.0/101.0)+mcffmc)));
}

double dmc_to_mcdmc(double dmc)
{
    return(280.0/exp(dmc/43.43) + 20.0);
}

double mcdmc_to_dmc(double mcdmc)
{
    return(43.43 * log(280.0/(mcdmc-20.0)));
}

double dc_to_mcdc(double dc)
{
    return(400.0 * exp(-dc/400.0));
}

double mcdc_to_dc(double mcdc)
{
    return(400.0 * log(400.0/mcdc));
}

double fine_fuel_moisture_code(
    double mc0,
    double temp,
    double rh,
    double ws,
    double prec,
    double prec_sum0,
    double delta_t
) {
    double prec_ffmc, var0, mcr, e_1, e_w, e_d, eta, k0, k, mc;
    /*** Calculate effective precipitation ***/
    // Default FFMC: threshold = 0.5, subtract = 0.5, and rate = 1.
    prec_ffmc = prec_effective(prec, prec_sum0, PREC_MIN_FFMC, 0.5, 1);
    /*** Calculate wetting phase ***/
    if (prec_ffmc > 0.0) {
        var0 = (prec_ffmc * exp(-100.0/(251.0-mc0))
                * (1.0-exp(-6.93/prec_ffmc)));
        mcr = mc0 + 42.5*var0;
        if (mc0 > 150.0) {
            mcr += 1.5e-3 * pow(mc0-150.0, 2.0) * sqrt(prec_ffmc);
        }
        // Cap fine fuel moisture content at 250%.
        mcr = fmin(mcr, 250.0);
    }
    else {
        mcr = mc0;
    }
    /*** Calculate atmospheric phase (drying or wetting) ***/
    e_1 = 0.18 * (21.1-temp) * (1.0-exp(-0.115*rh));
    e_w = 0.618*pow(rh, 0.753) + 10.0*exp((rh-100.0)/10.0) + e_1;
    e_d = 0.942*pow(rh, 0.679) + 11.0*exp((rh-100.0)/10.0) + e_1;
    if (mcr < e_w) {  // Moisture content below equilibrium, wet by adsorption.
        eta = (100.0-rh) / 100.0;
        k0 = 0.424*(1.0-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1.0-pow(eta, 8.0));
        k = 0.1158 * exp(0.0365*temp) * k0;
        mc = e_w + (mcr-e_w)*pow(10.0, -delta_t*k);
    }
    else if (mcr <= e_d) {  // MC at equilibrium, no change after prec.
        mc = mcr;
    }
    else {  // MC above equilibrium, dry by evaporation.
        eta = rh / 100.0;
        k0 = 0.424*(1.0-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1.0-pow(eta, 8.0));
        k = 0.1158 * exp(0.0365*temp) * k0;
        mc = e_d + (mcr-e_d)*pow(10.0, -delta_t*k);
    }
    return(mc);
}

double duff_moisture_code(
    double mc0,
    double hr,
    double temp,
    double rh,
    double prec,
    double sr,
    double ss,
    double prec_sum0,
    double delta_t
) {
    double prec_dmc, dmc0, b, mcr, k, mc;
    /*** Calculate effective precipitation ***/
    // Default DMC: threshold = 1.5, subtract = 1.27, and rate = 0.92.
    prec_dmc = prec_effective(prec, prec_sum0, PREC_MIN_DMC, 1.27, 0.92);
    /*** Calculate wetting phase ***/
    dmc0 = mcdmc_to_dmc(mc0);
    if (dmc0 <= 33.0) {
        b = 100.0 / (0.3*dmc0+0.5);
    }
    else if (dmc0 <= 65.0) {
        b = -1.3*log(dmc0) + 14.0;
    }
    else {
        b = 6.2*log(dmc0) - 17.2;
    }
    mcr = mc0 + 1e3 * prec_dmc / (b * prec_dmc + 48.77);
    // Cap duff moisture content after wetting at 300%.
    mcr = fmin(mcr, 300.0);    
    /*** Calculate drying phase ***/
    // Since sunset can be > 24, check hr + 24 (ignoring change between days).
    if ((hr >= sr && hr <= ss) ||
            (hr < 6.0 && hr + 24.0 >= sr && hr + 24.0 <= ss)) {  // Daytime.
        if (temp <= 0.0) {
            k = 0.0;
        }
        else {
            k = DMC_DRY_RATE * (temp+DMC_OFFSET_TEMP) * (100.0-rh) / 43.43;
        }
        mc = (mcr-20.0)*exp(-delta_t*k) + 20.0;
    }
    else {  // Nighttime.
        mc = mcr;
    }
    return(mc);
}

double drought_code(
    double mc0,
    double hr,
    double temp,
    double prec,
    double sr,
    double ss,
    double prec_sum0,
    double delta_t
) {
    double prec_dc, mcr, pe, k, mc;
    /*** Calculate effective precipitation ***/
    // Default DC: threshold = 2.8, subtract = 1.27, and rate = 0.83.
    prec_dc = prec_effective(prec, prec_sum0, PREC_MIN_DC, 1.27, 0.83);
    /*** Calculate wetting phase ***/
    mcr = mc0 + 3.937*prec_dc/2.0;
    // Cap DC moisture content after wetting at 400%.
    mcr = fmin(mcr, 400.0);
    /*** Calculate drying phase ***/
    // Since sunset can be > 24, check hr + 24 (ignoring change between days).
    // If daytime.
    if ((hr >= sr && hr <= ss) ||
            (hr < 6.0 && hr + 24.0 >= sr && hr + 24.0 <= ss)) {  // Daytime.
        if (temp <= 0.0) {
            pe = 0.0;
        }
        else {
            pe = DC_DRY_RATE*(temp+DC_OFFSET_TEMP) + 3.0/16.0;
        }
        k = pe / 400.0;
        mc = mcr * exp(-delta_t*k);
    }
    else {  // Nighttime.
        mc = mcr;
    }
    return(mc);
}

double initial_spread_index(double ffmc, double ws)
{
    double mcffmc, f_w, f_f, isi;
    mcffmc = ffmc_to_mcffmc(ffmc);
    // Wind effect.
    if (ws < 40.0) {
        f_w = exp(0.05039 * ws);
    }
    else {
        f_w = 12.0 * (1.0-exp(-0.0818*(ws-28.0)));
    }
    // Fine fuel moisture effect.
    f_f = 91.9 * exp(-0.1386*mcffmc) * (1.0+pow(mcffmc, 5.31)/4.93e7);
    isi = 0.208 * f_w * f_f;
    return(isi);
}

double buildup_index(double dmc, double dc)
{
    double bui;
    if (dmc == 0.0 && dc == 0.0) {
        bui = 0.0;
    }
    else if (dmc <= (0.4 * dc)) {
        bui = 0.8 * dc * dmc / (dmc + 0.4 * dc);
    }
    else {
        bui = dmc - (1.0-0.8*dc/(dmc+0.4*dc))*(0.92+pow(0.0114*dmc, 1.7));
    }
    // Make sure BUI is nonnegative.
    bui = fmax(bui, 0);
    return(bui);
}

double fire_weather_index(double isi, double bui)
{
    double b, fwi;
    if (bui <= 80) {
        b = 0.1 * isi * (0.626*pow(bui, 0.809)+2.0);
    }
    else {
        b = 100.0 * isi / (108.64/exp(0.023*bui)+25.0);
    }
    if (b <= 1.0) {
        fwi = b;
    }
    else {
        fwi = exp(2.72 * pow(0.434*log(b), 0.647));
    }
    return(fwi);
}

double daily_severity_rating(double fwi)
{
    return(0.0272 * pow(fwi, 1.77));
}

double grassland_fuel_moisture_code(
    double mc0,
    double temp,
    double rh,
    double ws,
    double prec,
    double solrad,
    double gfl,
    bool standing,
    double delta_t
) {
    double mcr, temp_g, rh_g, e_1, e_w, e_d, eta, k0, k, mc;
    /*** Adjust prec and solrad if grassland fuels are standing ***/
    // From Echo Bay study, prec and solrad don't affect standing grass much.
    if (standing) {
        prec = 0.06 * prec;
        solrad = 0.0;
    }
    /*** Calculate wetting phase ***/
    // No canopy intercept for GFMC, i.e. threshold, subtract, rate = 0, 0, 1.
    if (prec <= 0.0) {
        mcr = mc0;
    }
    else {
        mcr = mc0 + 100.0*prec/gfl;
        // Cap grassland fuel moisture content after wetting at 250%.
        mcr = fmin(mcr, 250.0);
    }
    /*** Calculate atmospheric phase (drying or wetting) ***/
    // Grassland fuel temp relationship is from CEVW.
    temp_g = temp + 17.9*solrad*exp(-0.034*ws);
    if (temp_g <= temp) {
        rh_g = rh;
    }
    else {
        rh_g = rh * pow(10.0, 7.5*(temp/(temp+237.0)-temp_g/(temp_g+237.0)));
    }
    // Minimum relative humidity of grassland fuels is 2%.
    rh_g = fmax(rh_g, 2.0);
    e_1 = 0.27 * (26.7-temp_g) * (1.0-exp(-0.115*rh_g));
    e_w = 1.42*pow(rh_g, 0.512) + 12.0*exp((rh_g-100.0)/18.0) + e_1;
    e_d = 1.62*pow(rh_g, 0.532) + 13.7*exp((rh_g-100.0)/13.0) + e_1;
    if (mcr < e_w) {  // Moisture content below equilibrium, wet by adsorption.
        eta = (100.0-rh_g) / 100.0;
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8.0));
        k = 0.389633 * k0 * exp(0.0365*temp_g);
        mc = e_w + (mcr-e_w)*pow(10.0, -delta_t*k);
    }
    else if (mcr <= e_d) {  // MC at equilibrium, no change after prec.
        mc = mcr;
    }
    else {  // MC above equilibrium, dry by evaporation.
        eta = rh_g / 100.0;
        k0 = 0.424*(1-pow(eta, 1.7)) + 0.0694*sqrt(ws)*(1-pow(eta, 8.0));
        k = 0.389633 * k0 * exp(0.0365*temp_g);
        mc = e_d + (mcr-e_d)*pow(10.0, -delta_t*k);
    }
    return(mc);
}

double grassland_curing_factor(double cur)
{
    double f_cur;
    if (cur < 20.0) {
        f_cur = 0.0;
    }
    else {
        f_cur = 1.036 / (1.0+103.989*exp(-0.0996*(cur-20.0)));
    }
    return(f_cur);
}

double mcgfmc_to_gfmc(double mc, double ws, double cur)
{
    double ws_2m, c_mc, c_ws, intercept, p_sf0, p_sf1, mc_eff;
    // Estimate 2 m open wind speed as 75% of 10 m open wind speed.
    ws_2m = 0.75 * ws;
    // Calculate the probability of sustained flaming due to a small ember.
    c_mc = -0.11;
    c_ws = 0.075;
    intercept = 1.49;
    p_sf0 = 1.0 / (1.0+exp(-(c_mc*mc+c_ws*ws_2m+intercept)));
    // Adjust the probability of sustained flaming with the curing factor.
    p_sf1 = grassland_curing_factor(cur) * p_sf0;
    // Back-calculate an effective mc with the adjusted probability.
    mc_eff = -(1.0/c_mc) * (log((1.0-p_sf1)/p_sf1)+c_ws*ws_2m+intercept);
    // Cap effective grassland moisture content at 250%.
    mc_eff = fmin(mc_eff, 250.0);
    // Use the same FF scale as FFMC to convert effective mc to GFMC.
    return(mcffmc_to_ffmc(mc_eff));
}

double grassland_spread_index(
    double mcgfmc,
    double ws,
    double cur,
    bool standing
) {
    double f_w, f_f, ros;
    /*** Wind effect ***/
    if (standing) {
        // Standing grass wind effect from Cheney et al. (1998), also in CSIRO.
        if (ws < 5.0) {
            f_w = 16.67 * (0.269*ws+0.054);
        }
        else {
            f_w = 16.67 * (0.838*pow(ws-5.0, 0.844)+1.4);
        }
    }
    else {
        // Cut grass wind effect from Cheney et al. (1998), also in CSIRO.
        if (ws < 5.0) {
            f_w = 16.67 * (0.209*ws+0.054);
        }
        else {
            f_w = 16.67 * (0.715*pow(ws-5.0, 0.844)+1.1);
        }
    }
    /*** Fine fuel moisture effect ***/
    if (mcgfmc < 12.0) {
        f_f = exp(-0.108 * mcgfmc);
    }
    else if (mcgfmc < 20.0 && ws < 10.0) {
        f_f = -0.0342*mcgfmc + 0.6838;
    }
    else if (mcgfmc < 23.9 && ws >= 10) {
        f_f = -0.0228*mcgfmc + 0.547;
    }
    else {
        f_f = 0.0;
    }
    // Make sure fine fuel moisture effect is nonnegative.
    f_f = fmax(f_f, 0.0);
    // Calculate grassland rate of spread [m/min].
    ros = f_w * f_f * grassland_curing_factor(cur);
    return(1.11 * ros);
}

double grassland_fire_weather_index(double gsi, double gfl)
{
    double ros, f_int, gfwi;
    ros = gsi / 1.11;
    f_int = 300.0 * gfl * ros;
    if (f_int <= 100.0) {
        gfwi = f_int / 25.0;
    }
    else {
        gfwi = log(f_int/60.0) / 0.14;
    }
    return(gfwi);
}

double peatland_moisture_code(
    double pmc0,
    double temp,
    double prec,
    double solrad,
    double prec_sum0
) {
    double prec_pmc, l_vap, sy, f_pet, pet, aet, pmc;
    /*** Calculate effective precipitation ***/
    // Default PMC: threshold = 1, subtract = 0, and rate = 1.
    prec_pmc = prec_effective(prec, prec_sum0, 1.0, 0.0, 1.0);
    /*** Calculate evapotranspiration ***/
    l_vap = 1e3 * (2.501-2.37e-3*temp);
    sy = 0.8674 * exp(-0.054*pmc0);
    // Specific yield has a maximum of 1 and a minimum set at 0.1.
    sy = fmin(fmax(sy, 0.1), 1.0);
    if (temp <= 0.0) {
        aet = 0.0;
    }
    else {
        f_pet = 0.6135 * exp(17.052*temp/(240.97+temp)) * (
            17.502/(240.97+temp) - 17.502*temp/pow(240.97+temp, 2.0)
        );
        // Factor of 3.6 is to convert solar radiation from kW/m^2 to MJ/h/m^2.
        pet = 100.0 * (3.6*solrad) * f_pet / (l_vap*(f_pet+0.063));
        if (pmc0 <= 0.0) {
            aet = pet;
        }
        else {
            aet = pet * (1.0-0.85/(1.0+pow(exp(3.743)/pmc0, 3.45)));
        }
    }
    /*** Calculate updated PMC ***/
    // Factor of 0.1 is to convert precipitation from mm to cm.
    pmc = pmc0 + (aet-0.1*prec_pmc)/sy;
    // Make sure PMC is greater than or equal to -10.
    pmc = fmax(pmc, -10.0);
    return(pmc);
}

double peatland_spread_index(double pmc, double isi)
{
    double psi = pmc * isi / 14.0;
    // Make sure PSI is nonnegative.
    psi = fmax(psi, 0.0);
    return(psi);
}
