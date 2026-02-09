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

* (keep these transforms if your dataset still uses these variable names)
gen temp = 100*log_REALGDP
drop log_REALGDP
rename temp log_REALGDP

gen temp = 100*log_PRICES
drop log_PRICES
rename temp log_PRICES

encode ccode, gen(country_id)
sort country_id year
xtset country_id year, yearly



// IVREG ***********************************************************************

* specs for local projection
local p = 0
local ps = 0
local horizon = 5
local estdiff = 2     // cumulative (t-1 to t+i)

local CI1 = 0.10
local CI2 = 0.32
local z1 = abs(invnormal(`CI1'/2))
local z2 = abs(invnormal(`CI2'/2))

local shock diff_STRUCBAL

* response variables
local vars LOG_BUSINESSCONF LOG_CONSUMERCONF

* panel titles / y-axis labels
local varsnames `" "Business confidence" "Consumer confidence" "'
local labels   `" "%" "%" "'

* controls
local cntrls_LOG_BUSINESSCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_BUSINESSCONF
local cntrls_LOG_CONSUMERCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_CONSUMERCONF

* options
global savefigs 1
global verb qui

* horizons index
cap drop t h
cap gen t = _n
cap gen h = t - 1

* (optional but helpful) remove old saved graphs so you don't accidentally reuse them
cap erase "$FIGUREDIR/pirf_ivonly_LOG_BUSINESSCONF.gph"
cap erase "$FIGUREDIR/pirf_ivonly_LOG_CONSUMERCONF.gph"

local ivar = 1
foreach var in `vars' {

    local cntrls `cntrls_`var''

    * preallocate storage for IRFs (IV + OLS)
    cap drop biv`var' up90biv`var' lo90biv`var' up68biv`var' lo68biv`var'
    cap drop bols`var' up90bols`var' lo90bols`var' up68bols`var' lo68bols`var'
    qui gen biv`var'      = .
    qui gen up90biv`var'  = .
    qui gen lo90biv`var'  = .
    qui gen up68biv`var'  = .
    qui gen lo68biv`var'  = .
    qui gen bols`var'     = .
    qui gen up90bols`var' = .
    qui gen lo90bols`var' = .
    qui gen up68bols`var' = .
    qui gen lo68bols`var' = .

    * create first-difference if needed
    if `estdiff' > 0 {
        cap drop d`var'
        gen d`var' = `var' - L.`var'
    }

    forvalues i = 0/`horizon' {

        local iname `i'

        * cumulative change from t-1 to t+i IN PERCENT LOG-CHANGE:
        cap drop d`iname'`var'
        gen d`iname'`var' = 100*(F`i'.`var' - L.`var')

        * =========================
        * OLS
        * =========================
        if `estdiff' == 0 {
            `verb' ivreg2 F(`i').`var' diff_STRUCBAL `cntrls' i.year i.country_id, dkraay(2)
        }
        else if `estdiff' == 1 {
            `verb' ivreg2 F(`i').d`var' diff_STRUCBAL `cntrls' i.year i.country_id, dkraay(2)
        }
        else if `estdiff' == 2 {
            `verb' ivreg2 d`iname'`var' diff_STRUCBAL `cntrls' i.year i.country_id, dkraay(1)
        }

        cap drop bols`var'h`iname' seols`var'h`iname'
        gen bols`var'h`iname'  = _b[`shock']
        gen seols`var'h`iname' = _se[`shock']

        qui replace bols`var'     = bols`var'h`iname' if h==`i'
        qui replace up90bols`var' = bols`var'h`iname' + `z1'*seols`var'h`iname' if h==`i'
        qui replace lo90bols`var' = bols`var'h`iname' - `z1'*seols`var'h`iname' if h==`i'
        qui replace up68bols`var' = bols`var'h`iname' + `z2'*seols`var'h`iname' if h==`i'
        qui replace lo68bols`var' = bols`var'h`iname' - `z2'*seols`var'h`iname' if h==`i'

        * =========================
        * IV (unchanged)
        * =========================
        if `estdiff' == 0 {
            `verb' ivreg2 F(`i').`var' (diff_STRUCBAL = TOTAL) `cntrls' i.year i.country_id, dkraay(2)
        }
        else if `estdiff' == 1 {
            `verb' ivreg2 F(`i').d`var' (diff_STRUCBAL = TOTAL) `cntrls' i.year i.country_id, dkraay(2)
        }
        else if `estdiff' == 2 {
            `verb' ivreg2 d`iname'`var' (diff_STRUCBAL = TOTAL) `cntrls' i.year i.country_id, dkraay(1)
        }

        cap drop biv`var'h`iname' seiv`var'h`iname'
        gen biv`var'h`iname'  = _b[`shock']
        gen seiv`var'h`iname' = _se[`shock']

        qui replace biv`var'     = biv`var'h`iname' if h==`i'
        qui replace up90biv`var' = biv`var'h`iname' + `z1'*seiv`var'h`iname' if h==`i'
        qui replace lo90biv`var' = biv`var'h`iname' - `z1'*seiv`var'h`iname' if h==`i'
        qui replace up68biv`var' = biv`var'h`iname' + `z2'*seiv`var'h`iname' if h==`i'
        qui replace lo68biv`var' = biv`var'h`iname' - `z2'*seiv`var'h`iname' if h==`i'
    }

    cap drop zero
    gen zero = 0

    local varname : word `ivar' of `varsnames'
    local labname : word `ivar' of `labels'

    tw ///
        (rarea up90biv`var'  lo90biv`var'  h, fcolor("$mblue%15")  lwidth(none) lpattern(solid)) ///
        (rarea up68biv`var'  lo68biv`var'  h, fcolor("$mblue%40")  lwidth(none) lpattern(solid)) ///
        (line  biv`var'      h, lcolor("$mblue")  lpattern(dash)  lwidth(thick)) ///
        (rarea up90bols`var' lo90bols`var' h, fcolor("$mgreen%15") lwidth(none) lpattern(solid)) ///
        (rarea up68bols`var' lo68bols`var' h, fcolor("$mgreen%40") lwidth(none) lpattern(solid)) ///
        (line  bols`var'     h, lcolor("$mgreen") lpattern(solid) lwidth(thick)) ///
        (line  zero          h, lcolor("$mred")   lpattern(solid) lwidth(medthick)) ///
        if h<=`horizon', ///
        title("{bf:`varname'}", size(*1.6) col(black) margin(b=3)) ///
        xtitle("Years", size(*1.3)) ///
        ytitle("`labname'", margin(r=4) size(*1.3)) ///
        xlabel(0(1)`horizon', labsize(*1.2)) ///
        ylabel(, labsize(*1.2)) ///
        plotregion(fcolor(white)) ///
        graphregion(fcolor(white) lcolor(none)) ///
        legend(order(3 "IV" 6 "OLS") pos(6) ring(0) col(1) ///
               region(lcolor(none) fcolor(none)) size(*1.15)) ///
        name("iv_`var'", replace) ///
        saving("$FIGUREDIR/pirf_ivonly_`var'.gph", replace)

    local ivar = `ivar' + 1
}

////////////////////////////////////////////////////////////////////////////////
// TWO-PANEL PLOT (IV + OLS in each panel)
////////////////////////////////////////////////////////////////////////////////

graph use "$FIGUREDIR/pirf_ivonly_LOG_BUSINESSCONF.gph", name(g1, replace)
graph use "$FIGUREDIR/pirf_ivonly_LOG_CONSUMERCONF.gph", name(g2, replace)

* Keep scheme consistent (optional; if you prefer your grstyle output, comment this out)
* set scheme s1color

graph combine g1 g2, cols(2) ///
    ycommon ///
    imargin(t=3 b=3 l=0 r=2) ///
    ysize(5) xsize(10.5) ///
    iscale(1) ///
    plotregion(fcolor(white)) graphregion(fcolor(white) lcolor(none))

* High-resolution JPG export
graph export "$FIGUREDIR/iv_confidence_2panel.jpg", ///
    as(jpg) quality(100) width(6000) replace
