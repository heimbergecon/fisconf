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

capture mkdir "$FIGUREDIR"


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
// IV ONLY + robustness 4-panel plots for each confidence outcome

* specs for local projection
local horizon = 5
local estdiff = 2     // cumulative (t-1 to t+i) in percent log-change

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

* baseline controls (one lag each): RGROWTH, RYIELD, PDEBT, OGAP, and the respective outcome
local cntrls_LOG_BUSINESSCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_BUSINESSCONF
local cntrls_LOG_CONSUMERCONF  L(1/1).RGROWTH L(1/1).RYIELD L(1/1).PDEBT L(1/1).OGAP L(1/1).LOG_CONSUMERCONF

* options
global verb qui

* Save a clean copy of the prepared dataset to reuse for each spec/variable
tempfile MASTER
save `MASTER', replace

* Robustness spec labels (for panel titles)
local s1 "Sample: 1980–2009"
local s2 "Controls: drop real GDP growth"
local s3 "Controls: add real effective exchange rate"
local s4 "Instrument: binary consolidation"

* Loop over outcomes
local ivar = 1
foreach var in `vars' {

    local varname : word `ivar' of `varsnames'
    local labname : word `ivar' of `labels'
    local basecntrls `cntrls_`var''

    * Run 4 robustness checks and save each panel as a .gph
    forvalues spec = 1/4 {

        use `MASTER', clear
        xtset country_id year, yearly

        * --- sample restriction (spec 1) ---
        if `spec' == 1 {
            keep if inrange(year, 1980, 2009)
        }

        * Re-declare panel settings after sample trims
        sort country_id year
        xtset country_id year, yearly

        * --- choose instrument ---
        local instr "TOTAL"
        if `spec' == 4 local instr "TOTAL_binary"

        * --- choose controls ---
        local cntrls "`basecntrls'"

        * spec 2: drop RGROWTH
        if `spec' == 2 {
            local cntrls : subinstr local cntrls "L(1/1).RGROWTH" "", all
        }

        * spec 3: add lagged REER
        if `spec' == 3 {
            local cntrls "`cntrls' L(1/1).REER"
        }

        * Clean up double spaces (cosmetic, but helps)
        local cntrls : list retokenize cntrls

        * Post results by horizon into a small dataset
        tempfile RES
        tempname H
        postfile `H' int h double b se using `RES', replace

        forvalues i = 0/`horizon' {

            * cumulative change from t-1 to t+i IN PERCENT LOG-CHANGE
            cap drop d`i'`var'
            gen d`i'`var' = 100*(F`i'.`var' - L.`var')

            * IV (dkraay bandwidth consistent with your original estdiff==2 setting)
            if `estdiff' == 2 {
                `verb' ivreg2 d`i'`var' (`shock' = `instr') `cntrls' i.year i.country_id, dkraay(1)
            }
            else if `estdiff' == 1 {
                cap drop d`var'
                gen d`var' = `var' - L.`var'
                `verb' ivreg2 F(`i').d`var' (`shock' = `instr') `cntrls' i.year i.country_id, dkraay(2)
            }
            else if `estdiff' == 0 {
                `verb' ivreg2 F(`i').`var' (`shock' = `instr') `cntrls' i.year i.country_id, dkraay(2)
            }

            post `H' (`i') (_b[`shock']) (_se[`shock'])
        }

        postclose `H'

        * Build CIs and graph this robustness spec
        use `RES', clear
        gen up90 = b + `z1'*se
        gen lo90 = b - `z1'*se
        gen up68 = b + `z2'*se
        gen lo68 = b - `z2'*se
        gen zero = 0

        local spectitle = "`s`spec''"

        tw ///
            (rarea up90 lo90 h, fcolor("$mblue%15")  lwidth(none) lpattern(solid)) ///
            (rarea up68 lo68 h, fcolor("$mblue%40")  lwidth(none) lpattern(solid)) ///
            (line  b    h,     lcolor("$mblue")      lpattern(dash) lwidth(thick)) ///
            (line  zero h,     lcolor("$mred")       lpattern(solid) lwidth(medthick)) ///
            if h<=`horizon', ///
            title("{bf:`spectitle'}", size(*1.35) col(black) margin(b=3)) ///
            xtitle("Years", size(*1.25)) ///
            ytitle("`labname'", margin(r=4) size(*1.25)) ///
            xlabel(0(1)`horizon', labsize(*1.15)) ///
            ylabel(, labsize(*1.15)) ///
            legend(off) ///
            plotregion(fcolor(white)) ///
            graphregion(fcolor(white) lcolor(none)) ///
            name("p`spec'_`var'", replace) ///
            saving("$FIGUREDIR/rob_iv_`var'_spec`spec'.gph", replace)

    } // end spec loop

    * ------------------------------------------------------------
    * Combine 4 panels into one figure per outcome (2x2)
    * (match political heterogeneity template)
    * ------------------------------------------------------------
    graph use "$FIGUREDIR/rob_iv_`var'_spec1.gph", name(g1, replace)
    graph use "$FIGUREDIR/rob_iv_`var'_spec2.gph", name(g2, replace)
    graph use "$FIGUREDIR/rob_iv_`var'_spec3.gph", name(g3, replace)
    graph use "$FIGUREDIR/rob_iv_`var'_spec4.gph", name(g4, replace)

    set scheme s1color
    graph combine g1 g2 g3 g4, row(2) ///
        ycommon ///
        imargin(t=3 b=3 l=0 r=2) ///
        ysize(6) xsize(10.5) ///
        iscale(1) ///
        plotregion(fcolor(white)) graphregion(fcolor(white) lcolor(none))

    * High-resolution export
    graph export "$FIGUREDIR/iv_robust_4panel_`var'.png", width(5000) replace
    graph export "$FIGUREDIR/iv_robust_4panel_`var'.jpg", as(jpg) quality(100) width(6000) replace

    local ivar = `ivar' + 1
}

di as text "Done. Two files created (PNG + JPG for each outcome):"
di as text "  $FIGUREDIR/iv_robust_4panel_LOG_BUSINESSCONF.png"
di as text "  $FIGUREDIR/iv_robust_4panel_LOG_BUSINESSCONF.jpg"
di as text "  $FIGUREDIR/iv_robust_4panel_LOG_CONSUMERCONF.png"
di as text "  $FIGUREDIR/iv_robust_4panel_LOG_CONSUMERCONF.jpg"
********************************************************************************
* END
********************************************************************************
