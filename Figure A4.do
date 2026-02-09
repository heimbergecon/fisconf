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

global mblue   "0 114 189"   // Upper regime line (OGAP > p20)
global mdred   "162 20 47"   // Lower regime line (OGAP <= p20)
global mred    "217 83 25"   // zero line


//========================
// DATA
//========================
use "$DATA/data_poleconfisc_v21_usedvars.dta", clear

* keep these transforms if your dataset still uses these variable names
gen temp = 100*log_REALGDP
drop log_REALGDP
rename temp log_REALGDP

gen temp = 100*log_PRICES
drop log_PRICES
rename temp log_PRICES

encode ccode, gen(country_id)
sort country_id year
xtset country_id year, yearly


//========================
// Regime split: OGAP 20th percentile
//========================
cap drop lowreg pOGAP
_pctile OGAP, p(20)
gen pOGAP = r(r1)

gen byte lowreg = .
replace lowreg = 1 if OGAP <  pOGAP & !missing(OGAP)   // LOWER regime (below p20)
replace lowreg = 0 if OGAP >  pOGAP & !missing(OGAP)   // UPPER regime (above p20)
* (ties at exactly p20 are left missing; if you prefer include them in low regime:)
* replace lowreg = 1 if OGAP == pOGAP & !missing(OGAP)

label var lowreg "Lower regime (OGAP < p20)"

tab lowreg


//========================
// State-dependent endogenous regressors + instruments
//========================
capture drop diff_STRUCBAL_L diff_STRUCBAL_U
gen diff_STRUCBAL_L = lowreg * diff_STRUCBAL
gen diff_STRUCBAL_U = (1 - lowreg) * diff_STRUCBAL

capture drop TOTAL_L TOTAL_U
gen TOTAL_L = lowreg * TOTAL
gen TOTAL_U = (1 - lowreg) * TOTAL

* shock names for coefficient extraction
local shock_L diff_STRUCBAL_L
local shock_U diff_STRUCBAL_U


//========================
// IV local projections
//========================
local horizon = 4
local estdiff = 2

local CI1 = 0.10
local CI2 = 0.32
local z90 = abs(invnormal(`CI1'/2))
local z68 = abs(invnormal(`CI2'/2))

local vars     LOG_BUSINESSCONF LOG_CONSUMERCONF
local titles   `" "Business confidence" "Consumer confidence" "'
local ylabels  `" "%" "%" "'

global verb qui   /* set empty to see output */

cap drop t h
gen t = _n
gen h = t - 1


local ivar = 1
foreach y in `vars' {

    * controls (ONE lag each incl. lag of outcome)
    local cntrls L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).`y'

    * preallocate: LOWER (L) and UPPER (U)
    foreach R in L U {
        cap drop b`R'`y' se`R'`y' up90`R'`y' lo90`R'`y' up68`R'`y' lo68`R'`y'
        qui gen b`R'`y'     = .
        qui gen se`R'`y'    = .
        qui gen up90`R'`y'  = .
        qui gen lo90`R'`y'  = .
        qui gen up68`R'`y'  = .
        qui gen lo68`R'`y'  = .
    }

    forvalues i = 0/`horizon' {

        local iname `i'

        * cumulative change from t-1 to t+i IN PERCENT LOG-CHANGE
        cap drop d`iname'`y'
        gen d`iname'`y' = 100*(F`i'.`y' - L.`y')

        * estimate both regime effects in one go (as in your working code)
        if `estdiff' == 2 {
            `verb' ivreg2 d`iname'`y' ///
                (diff_STRUCBAL_L diff_STRUCBAL_U = TOTAL_L TOTAL_U) ///
                `cntrls' i.year i.country_id ///
                if lowreg < ., dkraay(1) partial(i.year i.country_id)
        }

        * store LOWER regime
        cap drop bL`y'h`iname' seL`y'h`iname'
        gen bL`y'h`iname'  = _b[`shock_L']
        gen seL`y'h`iname' = _se[`shock_L']

        qui replace bL`y'     = bL`y'h`iname' if h==`i'
        qui replace seL`y'    = seL`y'h`iname' if h==`i'
        qui replace up90L`y'  = bL`y'h`iname' + `z90'*seL`y'h`iname' if h==`i'
        qui replace lo90L`y'  = bL`y'h`iname' - `z90'*seL`y'h`iname' if h==`i'
        qui replace up68L`y'  = bL`y'h`iname' + `z68'*seL`y'h`iname' if h==`i'
        qui replace lo68L`y'  = bL`y'h`iname' - `z68'*seL`y'h`iname' if h==`i'

        * store UPPER regime
        cap drop bU`y'h`iname' seU`y'h`iname'
        gen bU`y'h`iname'  = _b[`shock_U']
        gen seU`y'h`iname' = _se[`shock_U']

        qui replace bU`y'     = bU`y'h`iname' if h==`i'
        qui replace seU`y'    = seU`y'h`iname' if h==`i'
        qui replace up90U`y'  = bU`y'h`iname' + `z90'*seU`y'h`iname' if h==`i'
        qui replace lo90U`y'  = bU`y'h`iname' - `z90'*seU`y'h`iname' if h==`i'
        qui replace up68U`y'  = bU`y'h`iname' + `z68'*seU`y'h`iname' if h==`i'
        qui replace lo68U`y'  = bU`y'h`iname' - `z68'*seU`y'h`iname' if h==`i'
    }

    * plot helpers
    cap drop zero
    gen zero = 0

    local ttl : word `ivar' of `titles'
    local ytl : word `ivar' of `ylabels'

    tw ///
        (rarea up90U`y' lo90U`y' h, fcolor("$mblue%15")  lwidth(none)) ///
        (rarea up68U`y' lo68U`y' h, fcolor("$mblue%40")  lwidth(none)) ///
        (line  bU`y'    h, lcolor("$mblue") lpattern(dash) lwidth(thick)) ///
        (rarea up90L`y' lo90L`y' h, fcolor("$mdred%15") lwidth(none)) ///
        (rarea up68L`y' lo68L`y' h, fcolor("$mdred%40") lwidth(none)) ///
        (line  bL`y'    h, lcolor("$mdred") lpattern(dash) lwidth(thick)) ///
        (line  zero     h, lcolor("$mred")  lpattern(solid) lwidth(medthick)) ///
        if h<=`horizon', ///
        title("{bf:`ttl'}", size(medsmall) col(black) margin(b=2)) ///
        xtitle("Years", size(medsmall)) ///
        ytitle("`ytl'", margin(r=3) size(medsmall)) ///
        xlabel(0(1)`horizon') ///
        plotregion(color(white)) ///
        graphregion(color(white)) ///
		legend(order(3 6) label(3 "Upper regime") label(6 "Lower regime") ///
       rows(2) ring(0) position(6) ///
       region(lcolor(none) fcolor(none))) ///
        name("sd_iv_`y'", replace) ///
        saving("$FIGUREDIR/irf_sd_iv_conf_`y'.gph", replace)

    graph export "$FIGUREDIR/irf_sd_iv_conf_`y'.pdf", fontface($grfont) replace

    local ivar = `ivar' + 1
}

*========================
* TWO-PANEL PLOT (1x2)
*========================
graph combine sd_iv_LOG_BUSINESSCONF sd_iv_LOG_CONSUMERCONF, ///
    cols(2) ///
	    ycommon ///
    imargin(2 2 2 2) ///
    graphregion(color(white)) ///
    name("sd_iv_2panel", replace)

graph export "$FIGUREDIR/irf_sd_iv_conf_2panel.png", width(4000) height(2000) replace
graph save   "$FIGUREDIR/irf_sd_iv_conf_2panel.gph", replace

* High-resolution JPG export
graph export "$FIGUREDIR/irf_sd_iv_conf_2panel.jpg", ///
    as(jpg) quality(100) width(6000) replace


********************************************************************************
* END
********************************************************************************
