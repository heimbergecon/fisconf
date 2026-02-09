* Settings
clear
global PATH "/Users/philippheimberger/Desktop/Project ideas/Political economy of fiscal consolidation/R application/poleconfisc"

cd "$PATH"
global FIGUREDIR "$PATH/figures confidence effects"
global DATA      "$PATH/data"

* packages (install if needed)
// ssc install ivreg2
// ssc install grstyle
// ssc install xtscc
// ssc install ranktest

* graphstyle
grstyle clear
grstyle init
grstyle set grid
global grfont "P052"
graph set window fontface $grfont
global mblue   "0 114 189"
global mred    "217 83 25"
global morange "237 177 32"
global mdred   "162 20 47"
global mpurple "126 47 142"
global mgreen  "119 172 48"


// DATA ***********************************************************************
use "$DATA/data_poleconfisc_v21_usedvars.dta", clear

* transforms (keep if your dataset uses these variable names)
gen temp = 100*log_REALGDP
drop log_REALGDP
rename temp log_REALGDP

gen temp = 100*log_PRICES
drop log_PRICES
rename temp log_PRICES

encode ccode, gen(country_id)
sort country_id year
xtset country_id year, yearly


// LP-IV ***********************************************************************

* specs for local projection
local horizon = 5
local estdiff = 2     // cumulative (t-1 to t+i)

local CI1 = 0.10
local CI2 = 0.32
local z1 = abs(invnormal(`CI1'/2))
local z2 = abs(invnormal(`CI2'/2))

local shock diff_STRUCBAL
local Z     TOTAL

* response variables
local vars LOG_BUSINESSCONF LOG_CONSUMERCONF

* panel titles / y-axis labels
local varsnames `" "Business confidence" "Consumer confidence" "'
local labels   `" "%" "%" "'

* controls (one lag each): RGROWTH, RYIELD, PDEBT, OGAP, and the respective outcome
local cntrls_LOG_BUSINESSCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_BUSINESSCONF
local cntrls_LOG_CONSUMERCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_CONSUMERCONF

* options
global verb qui

* -----------------------------
* Require continuous share_tax
* -----------------------------
cap confirm variable share_tax
if _rc {
    di as err "ERROR: continuous share_tax not found in the dataset. Please create it first."
    exit 198
}

* (Optional) enforce bounds if your share_tax is meant to be in [0,1].
* Comment these out if your share_tax is already fine or scaled differently.
replace share_tax = 0 if share_tax < 0 & !missing(share_tax)
replace share_tax = 1 if share_tax > 1 & !missing(share_tax)

* -----------------------------
* Compute p10 and p90 of share_tax (once)
* -----------------------------
quietly summarize share_tax if !missing(share_tax), detail
scalar p10 = r(p10)
scalar p90 = r(p90)

di as txt "share_tax percentiles used for IRFs:"
di as txt "  p10 = " %9.4f p10
di as txt "  p90 = " %9.4f p90

* -----------------------------
* Cleanup old graphs (optional)
* -----------------------------
cap erase "$FIGUREDIR/pirf_het_LOG_BUSINESSCONF.gph"
cap erase "$FIGUREDIR/pirf_het_LOG_CONSUMERCONF.gph"
cap erase "$FIGUREDIR/iv_confidence_taxshare_p10_p90_2panel.jpg"

* -----------------------------
* Horizon storage dataset (robust)
* -----------------------------
tempfile irfstore
preserve
clear
set obs `= `horizon' + 1'
gen h = _n - 1
save `irfstore', replace
restore


local ivar = 1
foreach var in `vars' {

    local cntrls `cntrls_`var''

    * Ensure time is set (required for F./L. operators)
    sort country_id year
    xtset country_id year, yearly

    * Create a results dataset for this outcome
    preserve
    use `irfstore', clear

    gen double b_p10      = .
    gen double up90_p10   = .
    gen double lo90_p10   = .
    gen double up68_p10   = .
    gen double lo68_p10   = .

    gen double b_p90      = .
    gen double up90_p90   = .
    gen double lo90_p90   = .
    gen double up68_p90   = .
    gen double lo68_p90   = .

    tempfile thisirf
    save `thisirf', replace
    restore

    forvalues i = 0/`horizon' {

        * LP dependent variable: cumulative percent log-change t-1 to t+i
        cap drop d`i'_`var'
        gen double d`i'_`var' = 100*(F`i'.`var' - L.`var')

        * Endogenous interaction regressor
        cap drop shock_x
        gen double shock_x = `shock' * share_tax

        * Excluded instrument interaction
        cap drop Z_x
        gen double Z_x = `Z' * share_tax

        * 2SLS with two endogenous regressors, two instruments
        $verb ivreg2 d`i'_`var' ///
            (`shock' shock_x = `Z' Z_x) ///
            `cntrls' i.year i.country_id, dkraay(1)

        * Implied IRF at p10: b + p10*gamma (SE via lincom)
        lincom `shock' + (p10)*shock_x
        scalar b10  = r(estimate)
        scalar se10 = r(se)

        * Implied IRF at p90: b + p90*gamma (SE via lincom)
        lincom `shock' + (p90)*shock_x
        scalar b90  = r(estimate)
        scalar se90 = r(se)

        * Store into horizon dataset
        preserve
        use `thisirf', clear

        replace b_p10    = b10 if h==`i'
        replace up90_p10 = b10 + `z1'*se10 if h==`i'
        replace lo90_p10 = b10 - `z1'*se10 if h==`i'
        replace up68_p10 = b10 + `z2'*se10 if h==`i'
        replace lo68_p10 = b10 - `z2'*se10 if h==`i'

        replace b_p90    = b90 if h==`i'
        replace up90_p90 = b90 + `z1'*se90 if h==`i'
        replace lo90_p90 = b90 - `z1'*se90 if h==`i'
        replace up68_p90 = b90 + `z2'*se90 if h==`i'
        replace lo68_p90 = b90 - `z2'*se90 if h==`i'

        save `thisirf', replace
        restore
    }

    * Graph from the horizon dataset
    preserve
    use `thisirf', clear
    gen zero = 0

    local varname : word `ivar' of `varsnames'
    local labname : word `ivar' of `labels'

    tw ///
        (rarea up90_p10 lo90_p10 h, fcolor("$mgreen%15") lwidth(none) lpattern(solid)) ///
        (rarea up68_p10 lo68_p10 h, fcolor("$mgreen%40") lwidth(none) lpattern(solid)) ///
        (line  b_p10     h, lcolor("$mgreen") lpattern(solid) lwidth(thick)) ///
        (rarea up90_p90 lo90_p90 h, fcolor("$mblue%15")  lwidth(none) lpattern(solid)) ///
        (rarea up68_p90 lo68_p90 h, fcolor("$mblue%40")  lwidth(none) lpattern(solid)) ///
        (line  b_p90     h, lcolor("$mblue")  lpattern(dash) lwidth(thick)) ///
        (line  zero      h, lcolor("$mred")   lpattern(solid) lwidth(medthick)) ///
        if h<=`horizon', ///
        title("{bf:`varname'}", size(*1.6) col(black) margin(b=3)) ///
        xtitle("Years", size(*1.3)) ///
        ytitle("`labname'", margin(r=4) size(*1.3)) ///
        xlabel(0(1)`horizon', labsize(*1.2)) ///
        ylabel(, labsize(*1.2)) ///
        plotregion(fcolor(white)) ///
        graphregion(fcolor(white) lcolor(none)) ///
        legend(order(3 "spending-heavy" 6 "tax-heavy") ///
               pos(6) ring(0) col(1) region(lcolor(none) fcolor(none)) size(*1.15)) ///
        name("het_`var'", replace) ///
        saving("$FIGUREDIR/pirf_het_`var'.gph", replace)
    restore

    local ivar = `ivar' + 1
}

////////////////////////////////////////////////////////////////////////////////
// TWO-PANEL PLOT (p10 vs p90 in each panel)
////////////////////////////////////////////////////////////////////////////////

graph use "$FIGUREDIR/pirf_het_LOG_BUSINESSCONF.gph", name(g1, replace)
graph use "$FIGUREDIR/pirf_het_LOG_CONSUMERCONF.gph", name(g2, replace)

graph combine g1 g2, cols(2) ///
    ycommon ///
    imargin(t=3 b=3 l=0 r=2) ///
    ysize(5) xsize(10.5) ///
    iscale(1) ///
    plotregion(fcolor(white)) graphregion(fcolor(white) lcolor(none))

* High-resolution JPG export
graph export "$FIGUREDIR/iv_confidence_taxshare_p10_p90_2panel.jpg", ///
    as(jpg) quality(100) width(6000) replace


/
