********************************************************************************
* Family Wealth and Labour-Force Participation in Italy
* Pezzoli, Trevisanello, Mortellaro - Labour Economics, University of Bologna
*
* analysis_final.do : replicates the main results of the report, Appendix
*                     Tables A7 and A10, and draws all the figures of the
*                     paper (sections 9-10): fig1a.pdf, fig1b.pdf,
*                     fig_corr.pdf, fig2a_south_gap.pdf, fig2b_youth_het.pdf,
*                     saved in this folder
*
* Data   : family_wealth_italy.dta (same folder as this do-file), built from
*          the Bank of Italy SHIW historical archive v12.2, waves 2004-2022.
*          sample == 1 : adults 25-64 not in education  (88,706 obs.)
*          sample == 2 : young people 18-34              (29,861 obs.)
* Needs  : Stata 14 or later; ivreg2 and ranktest
*          (ssc install ivreg2 ; ssc install ranktest)
* Run    : cd to this folder, then  do analysis_final.do
*
* Outcomes are rescaled to 0/100 at the start, so every coefficient below is
* in percentage points (pp) per EUR 100,000 of household net wealth.
* "Expected:" comments give the values reported in the paper.
********************************************************************************

clear all
set more off
version 14
capture log close
log using "analysis_final.log", replace text

use "family_wealth_italy.dta", clear

foreach v in participation employed self_employed student neet {
    replace `v' = 100*`v'
}

* Controls of the 2SLS models (Section 3)
global ctrl "i.eta female i.studio i.staciv ncomp n_kids14 n_old65 i.anno i.ireg"

* Samples
generate byte adult = sample == 1
generate byte youth = sample == 2 & live_parents == 1     // 22,136 obs.


********************************************************************************
* 1. DESCRIPTIVES  (Table 1, Figures 1-2, numbers in Sections 3 and 5)
********************************************************************************

generate unemployed = 100 - employed if participation == 100   // among participants

* Table 1, adults by macro-area (1 NW, 2 NE, 3 Centre, 4 South, 5 Islands)
tabstat participation employed unemployed urate inh_ever if adult, by(area5) statistics(mean) format(%6.1f)
tabstat w_real if adult, by(area5) statistics(median) format(%6.2f)
* Expected (Italy): participation 72.9, employed 63.4, unemployed 13.0,
*   unemployment rate 9.7, median wealth 2.08 (EUR 208k), heirs 26.7%
* Expected participation: NW 75.2, NE 77.7, Centre 75.5, South 67.7, Islands 67.9

* Table 1, young people living with their parents by macro-area
tabstat student neet if youth, by(area5) statistics(mean) format(%6.1f)
* Expected (Italy): student 37.2, NEET 26.2; South 34.5 / 38.1; Islands 32.8 / 39.5

* Share of young people living with parents (Expected: 74.1%)
summarize live_parents if sample == 2

* Figure 1: participation and NEET by macro-area
graph bar (mean) participation if adult, over(area5) name(fig1a, replace) ///
    title("(a) Participation, adults 25-64") ytitle("%")
graph bar (mean) neet if youth, over(area5) name(fig1b, replace) ///
    title("(b) NEET, 18-34 living with parents") ytitle("%")

* Figure 2: by quintile (adults) / quartile (young) of household net wealth
xtile wq5 = w_real if adult, nq(5)
xtile wq4 = w_real if youth, nq(4)
tabstat participation if adult, by(wq5) statistics(mean) format(%6.1f)
* Expected: 72.2  72.2  70.6  73.1  76.4
tabstat student neet w_win if youth, by(wq4) statistics(mean) format(%6.2f)
* Expected: Q1 student 27.3 NEET 39.9 wealth 0.22 | Q3 39.3 20.9 3.29 | Q4 48.3 13.5
graph bar (mean) participation if adult, over(wq5) name(fig2a, replace) ///
    title("(a) Participation by wealth quintile") ytitle("%")
graph bar (mean) student neet if youth, over(wq4) name(fig2b, replace) ///
    title("(b) Student and NEET by wealth quartile") ytitle("%")


********************************************************************************
* 2. CORRELATION VERSUS CAUSATION  (Section 4.1, Appendix Table A1)
********************************************************************************

regress participation w_win if adult, vce(cluster nquest)
* Expected: 0.41 (0.04)
regress participation w_win i.eta female i.studio i.anno if adult, vce(cluster nquest)
* Expected: 0.11 (0.03)
regress participation w_win inh_old5 $ctrl if adult, vce(cluster nquest)
* Expected: 0.08 (0.04)


********************************************************************************
* 3. H1 - ADULTS AND WOMEN  (Table 2, Panel A)
*    Endogenous: w_win. Instrument: inh_rec5. Control: inh_old5.
*    ivreg2 reports the first-stage F (Kleibergen-Paap) and the
*    weak-instrument-robust Anderson-Rubin test.
********************************************************************************

* (1) All adults
ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult, cluster(nquest) ffirst
* Expected: -0.12 (0.29), 95% CI [-0.69, 0.46], F = 214, mean 72.9
* First stage: a recent inheritance raises wealth by 2.27 (EUR 227k)

* (2) Women (female is dropped as collinear)
ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & female, cluster(nquest) ffirst
* Expected: -0.16 (0.45), F = 204

* (3) Women aged 25-49
ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & female & eta <= 49, cluster(nquest) ffirst
* Expected: -0.85 (0.56), p = 0.13, F = 133

* (4) Weekly hours of employed women
ivreg2 hours (w_win = inh_rec5) inh_old5 $ctrl if adult & female & employed == 100 & hours > 0, cluster(nquest) ffirst
* Expected: -0.29 hours (0.13), F = 133, mean 34.3
ivreg2 hours (w_win = inh_rec5) inh_old5 $ctrl if adult & female & employed == 100 & hours > 0 & inh_ever == 1, cluster(nquest) ffirst
* Expected (heirs only): -0.10 (0.24), F = 31

* (5) Participation, heirs only (identification from the timing of inheritance)
ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & inh_ever == 1, cluster(nquest) ffirst
* Expected: -0.03 (0.50), F = 56

* (6) Self-employment, all adults and heirs only
ivreg2 self_employed (w_win = inh_rec5) inh_old5 $ctrl if adult, cluster(nquest) ffirst
* Expected: 1.24 (0.31)
ivreg2 self_employed (w_win = inh_rec5) inh_old5 $ctrl if adult & inh_ever == 1, cluster(nquest) ffirst
* Expected: 0.81 (0.55)

* Policy calculation (Section 5.3): a 10% tax on the average recent
* inheritance removes EUR 22,700 (0.227). Effect on participation = -0.227*b:
* using the 95% CI of (1): between -0.10 and +0.16 pp.


********************************************************************************
* 4. H2 - LABOUR DEMAND AND THE SOUTH  (Table 3)
********************************************************************************

* Panel A: participation gap of the South and Islands, adults
regress participation south i.anno if adult, vce(cluster nquest)
* Expected: south -8.94 (0.46)
regress participation south w_win i.anno if adult, vce(cluster nquest)
* Expected: south -8.61 (0.47); wealth 0.19 (0.04)
regress participation south w_win i.eta female i.studio i.staciv ncomp n_kids14 n_old65 i.anno if adult, vce(cluster nquest)
* Expected: south -6.64 (0.40); wealth 0.09 (0.04); R2 0.35
regress participation south w_win i.eta female i.studio i.staciv ncomp n_kids14 n_old65 urate i.anno if adult, vce(cluster nquest)
* Expected: south -0.97 (0.84); wealth 0.07 (0.04); urate -0.65 (0.09)

* Panel B: NEET gap of the South and Islands, young people living with parents
regress neet south i.anno if youth & !missing(educ_ref), vce(cluster nquest)
* Expected: south 23.09 (0.83)
regress neet south w_win i.anno if youth & !missing(educ_ref), vce(cluster nquest)
* Expected: south 20.95 (0.85); wealth -0.87 (0.06)
regress neet south w_win i.eta female i.educ_ref i.anno if youth & !missing(educ_ref), vce(cluster nquest)
* Expected: south 19.59 (0.83); wealth -0.61 (0.06)
regress neet south w_win i.eta female i.educ_ref urate i.anno if youth & !missing(educ_ref), vce(cluster nquest)
* Expected: south -1.85 (1.76); wealth -0.54 (0.06); urate 2.41 (0.18)

* Does wealth raise unemployment among participants? (reservation wage)
ivreg2 unemployed (w_win = inh_rec5) inh_old5 $ctrl if adult, cluster(nquest) ffirst
* Expected: -0.11 (0.24), 95% CI [-0.58, 0.36]

* Does the effect of wealth vary with regional unemployment?
summarize urate if adult, meanonly
generate urc = urate - r(mean)
generate wxu = w_win*urc
generate ixu = inh_rec5*urc
generate oxu = inh_old5*urc
ivreg2 participation (w_win wxu = inh_rec5 ixu) inh_old5 oxu urc $ctrl if adult, cluster(nquest)
* Expected: interaction 0.06 (0.07), p = 0.35

* Regional regression: 20 regions x 9 waves
preserve
keep if adult
generate tert = 100*(studio >= 5)
collapse (mean) part = participation w = w_win tert urate, by(ireg anno)
regress part urate w tert i.anno, vce(cluster ireg)
* Expected: urate -0.73 (0.11); wealth -0.02 (0.31); tertiary 0.37 (0.10);
*           R2 0.76; N = 180
restore


********************************************************************************
* 5. H3 - YOUNG PEOPLE LIVING WITH THEIR PARENTS  (Table 2, Panel B)
********************************************************************************

foreach y in student neet employed {
    di as text _n "==== Outcome: `y' ===="
    * (1) Baseline
    ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl if youth, cluster(nquest) ffirst
    * (2) + parents' education
    ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl i.educ_ref i.educ_sp if youth & !missing(educ_ref, educ_sp), cluster(nquest) ffirst
    * (3) Heirs only + parents' education
    ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl i.educ_ref i.educ_sp if youth & inh_ever == 1 & !missing(educ_ref, educ_sp), cluster(nquest) ffirst
}
* Expected (b (se), F, Anderson-Rubin p):
*   student : (1)  1.80 (0.58) F 71 AR p 0.001 | (2) 0.49 (0.66) F 52 | (3)  2.99 (1.30) F 17 AR p 0.004
*   NEET    : (1) -1.25 (0.51) F 71 AR p 0.009 | (2) -0.89 (0.63) F 52 | (3) -1.95 (0.97) F 17 AR p 0.02
*   employed: (1) -0.55 (0.58)                 | (2) 0.40 (0.71)       | (3) -1.03 (1.11)
*   Means: student 37.2, NEET 26.2, employed 36.6; N = 22,136 (heirs 6,849)

* Policy calculation (Section 5.2): wealth gap between quartiles Q1 and Q3 of
* young people = 3.29 - 0.22 = 3.07 (EUR 307k); student gap 12.0 pp, NEET gap
* 19.0 pp. Share explained = b*3.07/gap: student 13% (0.49) to 76% (2.99);
* NEET 14% (0.89) to 32% (1.95).


********************************************************************************
* 6. H4 - LARGE INHERITANCES  (Table 4)
*    Reduced form: participation on classes of the recent inheritance,
*    relative to adults without a recent inheritance.
********************************************************************************

generate byte cb1 = inh_rec5 == 1 & inh_val_rec5 <  1.5                     // < EUR 150k
generate byte cb2 = inh_rec5 == 1 & inh_val_rec5 >= 1.5 & inh_val_rec5 < 5  // 150k-500k
generate byte cb3 = inh_rec5 == 1 & inh_val_rec5 >= 5 & !missing(inh_val_rec5) // >= 500k
generate other_w  = w_real - inh_val_rec5                                   // wealth other than the inheritance
generate byte big_rel = inh_rec5 == 1 & inh_val_rec5 >= other_w & !missing(inh_val_rec5, other_w)
generate byte cbcls = cb1 + 2*cb2 + 3*cb3
tabstat inh_val_rec5 if adult & inh_rec5 == 1, by(cbcls) statistics(n mean) format(%6.2f)
tabstat inh_val_rec5 if adult & big_rel == 1, statistics(n mean) format(%6.2f)
* Expected: n 2,097 / 1,728 / 375, mean EUR 71k / 262k / 898k;
*           big_rel n 1,747, mean EUR 295k

* (1) Absolute size
regress participation cb1 cb2 cb3 inh_old5 $ctrl if adult, vce(cluster nquest)
test cb1 = cb2 = cb3
* Expected: 0.70 (0.92), -0.91 (0.98), -2.67 (1.99); equality p = 0.22

* (2) Size relative to the household's other wealth
regress participation inh_rec5 big_rel inh_old5 $ctrl if adult, vce(cluster nquest)
* Expected: big_rel -3.82 (1.31), p = 0.004

* (3) + deciles of other wealth (big_rel heirs are poorer)
xtile ow_dec = other_w if adult, nq(10)
regress participation inh_rec5 big_rel inh_old5 i.ow_dec $ctrl if adult, vce(cluster nquest)
* Expected: big_rel -3.93 (1.33) (xtile groups ties together, so the last
*           decimal can differ slightly from the paper)

* (4) As (3), ages 25-49
regress participation inh_rec5 big_rel inh_old5 i.ow_dec $ctrl if adult & eta <= 49, vce(cluster nquest)
* Expected: big_rel -3.32 (1.49), p = 0.03

* (5) 2SLS with the three size classes as instruments: is the effect
*     per euro constant? (Hansen J overidentification test)
ivreg2 participation (w_win = cb1 cb2 cb3) inh_old5 $ctrl if adult, cluster(nquest)
* Expected: -0.26 (0.18); Hansen J = 1.26, p = 0.53

********************************************************************************
* 7. HETEROGENEITY BY AGE, FAMILY WEALTH AND AREA  (Appendix Table A10;
*    Figure 2, panel b)
*    Separate 2SLS in each group; equal effects tested in a pooled 2SLS in
*    which wealth, the instrument and earlier inheritances are interacted
*    with the group indicators.
********************************************************************************

capture program drop hettest
program define hettest
    * hettest y, by(groupvar) cond(sample condition)
    syntax varname, by(varname) cond(string)
    quietly levelsof `by' if `cond', local(levels)
    local endo ""
    local inst ""
    local exo  ""
    local first = 1
    foreach k of local levels {
        tempvar w`k' z`k' o`k' g`k'
        quietly generate double `w`k'' = w_win    * (`by' == `k')
        quietly generate double `z`k'' = inh_rec5 * (`by' == `k')
        quietly generate double `o`k'' = inh_old5 * (`by' == `k')
        quietly generate double `g`k'' = (`by' == `k')
        local endo "`endo' `w`k''"
        local inst "`inst' `z`k''"
        local exo  "`exo' `o`k''"
        if `first' == 0 local exo "`exo' `g`k''"
        local first = 0
    }
    quietly ivreg2 `varlist' (`endo' = `inst') `exo' $ctrl if `cond', cluster(nquest)
    local w1 : word 1 of `endo'
    local eq ""
    foreach w of local endo {
        if "`w'" != "`w1'" local eq "`eq' (_b[`w1'] = _b[`w'])"
    }
    display as text _n "Equal effects of wealth across groups of `by' (`varlist'):"
    test `eq'
end

* Groups
generate byte agegr_a = 1 + (eta >= 35) + (eta >= 45) + (eta >= 55) if adult   // 25-34 ... 55-64
generate byte agegr_y = 1 + (eta >= 22) + (eta >= 26) if youth                  // 18-21, 22-25, 26-34
generate byte area3   = cond(area5 <= 2, 1, cond(area5 == 3, 2, 3))             // North, Centre, South+Islands
xtile wt_a = other_w if adult, nq(3)        // thirds of wealth net of the recent inheritance
xtile wt_y = other_w if youth, nq(3)

* Panel A: adults, participation
forvalues k = 1/4 {
    quietly ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & agegr_a == `k', cluster(nquest)
    display as text "Adults, age group `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
}
hettest participation, by(agegr_a) cond(adult)
* Expected: -1.54 (0.52), 0.09 (0.54), 0.33 (0.49), -0.31 (0.59); equal effects p = 0.001

ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & eta <= 34 & female & n_kids14 > 0, cluster(nquest)
* Expected (mothers of children under 14, aged 25-34): -6.82 (2.68)
ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & eta <= 34 & inh_ever == 1, cluster(nquest)
* Expected (aged 25-34, heirs only): -0.63 (0.63)

forvalues k = 1/3 {
    quietly ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & wt_a == `k', cluster(nquest)
    display as text "Adults, wealth third `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
}
hettest participation, by(wt_a) cond(adult)
* Expected: -0.93 (0.55), 0.36 (0.85), 0.08 (0.34); p = 0.10

forvalues k = 1/3 {
    quietly ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl if adult & area3 == `k', cluster(nquest)
    display as text "Adults, area `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
}
hettest participation, by(area3) cond(adult)
* Expected: North 0.15 (0.35), Centre -0.88 (0.67), South 0.48 (0.80); p = 0.29

* Panel B: young people living with their parents, student and NEET.
* The estimates are also stored for Figure 2(b).
tempname pf
tempfile het
postfile `pf' str8 outcome byte pos double(b se) using `het', replace
foreach y in student neet {
    forvalues k = 1/3 {
        quietly ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl if youth & agegr_y == `k', cluster(nquest)
        display as text "`y', age group `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
        post `pf' ("`y'") (12 - `k') (_b[w_win]) (_se[w_win])
    }
    forvalues k = 1/3 {
        quietly ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl if youth & wt_y == `k', cluster(nquest)
        display as text "`y', wealth third `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
        post `pf' ("`y'") (8 - `k') (_b[w_win]) (_se[w_win])
    }
    forvalues k = 1/3 {
        quietly ivreg2 `y' (w_win = inh_rec5) inh_old5 $ctrl if youth & area3 == `k', cluster(nquest)
        display as text "`y', area `k': " as result %6.2f _b[w_win] " (" %4.2f _se[w_win] ")"
        post `pf' ("`y'") (4 - `k') (_b[w_win]) (_se[w_win])
    }
    hettest `y', by(agegr_y) cond(youth)
    hettest `y', by(wt_y)    cond(youth)
    hettest `y', by(area3)   cond(youth)
}
postclose `pf'
* Expected, student: age 2.33 (0.85), 2.23 (1.00), 0.39 (0.84), p = 0.001;
*   wealth -0.11 (1.41), 4.63 (1.55), 1.56 (0.69), p = 0.13;
*   area 0.65 (0.60), 3.29 (1.52), 3.17 (1.48), p = 0.10
* Expected, NEET: age -1.78 (0.65), -1.38 (0.83), -0.43 (1.01), p = 0.61;
*   wealth -2.65 (1.43), -2.63 (1.50), -0.30 (0.48), p = 0.018;
*   area -0.38 (0.47), -1.25 (1.14), -4.04 (1.72), p = 0.049
* (xtile groups ties together, so wealth thirds can differ in the last decimal)


********************************************************************************
* 8. GAPS BETWEEN THE SOUTH AND THE NORTH: GELBACH (2016) DECOMPOSITION
*    (Appendix Table A7; Figure 2, panel a)
*    Sample: North and South+Islands (Centre excluded). Contribution of a
*    group of controls = sum over its variables of (coefficient in the full
*    model) x (coefficient on South when the variable is regressed on South
*    and year effects).
********************************************************************************

capture program drop gelbach
program define gelbach, rclass
    syntax varname [if], groups(string)
    marksample touse
    quietly regress `varlist' south i.anno if `touse'
    return scalar gap = _b[south]
    local allv ""
    foreach g of local groups {
        local allv "`allv' ${G_`g'}"
    }
    quietly regress `varlist' south i.anno `allv' if `touse'
    return scalar unexpl = _b[south]
    tempvar s
    quietly generate byte `s' = e(sample)
    tempname B
    matrix `B' = e(b)
    foreach g of local groups {
        local tot = 0
        foreach x of varlist ${G_`g'} {
            local c = colnumb(`B', "`x'")
            if `c' < . {
                local bx = `B'[1, `c']
                quietly regress `x' south i.anno if `s'
                local tot = `tot' + `bx'*_b[south]
            }
        }
        return scalar `g' = `tot'
        display as text "  `g': " as result %6.2f `tot'
    }
end

preserve
keep if adult & area5 != 3
quietly tab eta,    generate(age_)
quietly tab studio, generate(ed_)
quietly tab staciv, generate(ms_)
global G_demo   "age_* female ms_* ncomp n_kids14 n_old65"
global G_educ   "ed_*"
global G_wealth "w_win"
global G_unemp  "urate"
gelbach participation, groups(unemp educ wealth demo)
local A_gap = r(gap)
local A_un  = r(unemp)
local A_ed  = r(educ)
local A_w   = r(wealth)
local A_dm  = r(demo)
local A_res = r(unexpl)
display "Adults: gap " %6.2f `A_gap' ", unexplained " %6.2f `A_res'
* Expected: gap -9.19; unemployment -6.15; education -2.38; wealth -0.13;
*           demographics and household 0.05; unexplained -0.58
restore

preserve
keep if youth & area5 != 3
generate pe_ref = cond(missing(educ_ref), 0, educ_ref)
generate pe_sp  = cond(missing(educ_sp),  0, educ_sp)
quietly tab eta,    generate(age_)
quietly tab pe_ref, generate(per_)
quietly tab pe_sp,  generate(pes_)
global G_demo   "age_* female ncomp n_kids14 n_old65"
global G_educ   "per_* pes_*"
global G_wealth "w_win"
global G_unemp  "urate"
gelbach neet, groups(unemp educ wealth demo)
local Y_gap = r(gap)
local Y_un  = r(unemp)
local Y_ed  = r(educ)
local Y_w   = r(wealth)
local Y_dm  = r(demo)
local Y_res = r(unexpl)
display "Young people: gap " %6.2f `Y_gap' ", unexplained " %6.2f `Y_res'
* Expected: gap 24.85; unemployment 20.69; parents' education 2.03;
*           wealth 1.15; demographics and household 1.18; unexplained -0.20
restore


********************************************************************************
* 9. FIGURE 2 FOR THE PAPER  (exported as PDF to this folder)
*    fig2a_south_gap.pdf : panel (a), decomposition of the South-North gaps
*    fig2b_youth_het.pdf : panel (b), effects of family wealth on young people
********************************************************************************

* Panel (a)
preserve
clear
set obs 12
generate byte panel = cond(_n <= 6, 1, 2)
generate byte comp  = mod(_n - 1, 6) + 1
generate double val = .
local c = 0
foreach v in gap un ed w dm res {
    local ++c
    replace val = `A_`v'' if panel == 1 & comp == `c'
    replace val = `Y_`v'' if panel == 2 & comp == `c'
}
label define comp 1 "Total gap" 2 "Unemployment" 3 "Education" ///
    4 "Wealth" 5 "Demographics" 6 "Unexplained"
label values comp comp
label define panel 1 "Participation, adults 25-64" 2 "NEET, aged 18-34 with parents"
label values panel panel
graph hbar (asis) val, over(panel) over(comp, label(labsize(medlarge))) asyvars ///
    bar(1, color(navy)) bar(2, color(maroon)) ///
    blabel(bar, format(%4.1f) size(medium)) ///
    legend(order(1 "Participation, adults 25-64" 2 "NEET, aged 18-34") ///
           rows(2) position(6) size(medium) region(lcolor(none))) ///
    ytitle("Percentage points", size(medlarge)) ylabel(-10(10)30, labsize(medlarge)) yscale(range(-15 30)) ///
    yline(0, lcolor(gs8)) graphregion(color(white)) plotregion(color(white)) ///
    xsize(4) ysize(4)
graph export "fig2a_south_gap.pdf", replace
restore

* Panel (b)
preserve
use `het', clear
generate lo = b - 1.96*se
generate hi = b + 1.96*se
generate ypos = pos + cond(outcome == "student", 0.18, -0.18)
twoway (rcap lo hi ypos if outcome == "student", horizontal lcolor(navy) lwidth(medthick)) ///
       (scatter ypos b if outcome == "student", mcolor(navy) msymbol(O) msize(medlarge)) ///
       (rcap lo hi ypos if outcome == "neet", horizontal lcolor(maroon) lwidth(medthick)) ///
       (scatter ypos b if outcome == "neet", mcolor(maroon) msymbol(D) msize(medlarge)), ///
    xline(0, lpattern(dash) lcolor(gs8)) yline(4 8, lcolor(gs13)) ///
    ylabel(11 "Age 18-21" 10 "Age 22-25" 9 "Age 26-34" ///
           7 "Bottom third of wealth" 6 "Middle third" 5 "Top third" ///
           3 "North" 2 "Centre" 1 "South and Islands", ///
           angle(0) noticks labsize(medlarge) nogrid) ///
    yscale(range(0.5 11.5)) ytitle("") ///
    xtitle("pp per EUR 100,000", size(medlarge)) xlabel(, labsize(medlarge)) ///
    legend(order(2 "Student" 4 "NEET") rows(1) position(6) size(medlarge) region(lcolor(none))) ///
    graphregion(color(white)) plotregion(color(white)) xsize(4) ysize(4)
graph export "fig2b_youth_het.pdf", replace
restore


********************************************************************************
* 10. FIGURE 1 AND APPENDIX FIGURE A1  (exported as PDF to this folder with
*     the file names used in the paper: fig1a.pdf, fig1b.pdf, fig_corr.pdf)
********************************************************************************

* Helper: draws one panel of Figure 1 from a matrix with columns k b se n
capture program drop fig1panel
program define fig1panel
    syntax, matrix(name) labels(string asis) xtitle(string) title(string) ///
        file(string) [noylabels]
    preserve
    clear
    quietly svmat `matrix', names(col)
    quietly generate lo = b - 1.96*se
    quietly generate hi = b + 1.96*se
    local K = _N
    local xl ""
    forvalues k = 1/`K' {
        local nk : display %9.0fc n[`k']
        local nk = strtrim("`nk'")
        local lab : word `k' of `labels'
        local xl `"`xl' `k' `" "`lab'" "n=`nk'" "'"'
    }
    if "`ylabels'" == "noylabels" {
        local yl `"ylabel(-15(5)5, nolabels angle(0) grid glcolor(gs14)) ytitle("")"'
    }
    else {
        local yl `"ylabel(-15(5)5, angle(0) labsize(medlarge) grid glcolor(gs14)) ytitle("Participation vs non-heirs (pp)", size(medlarge))"'
    }
    twoway (rcap lo hi k, lcolor(navy) lwidth(medthick)) (scatter b k, mcolor(navy) msymbol(O) msize(large)), ///
        yline(0, lcolor(gs8)) `yl' yscale(range(-15 5)) ///
        xlabel(`xl', labsize(medium) noticks) xscale(range(0.5 `=`K'+0.5')) ///
        xtitle("`xtitle'", size(medlarge)) ///
        title("`title'", size(large) position(11) justification(left)) ///
        legend(off) graphregion(color(white)) plotregion(color(white)) ///
        xsize(`=cond("`ylabels'"=="noylabels", 3.4, 4.3)') ysize(3.4)
    graph export "`file'", replace
    restore
end

* ---- Figure 1(a): participation by value of the recent inheritance
preserve
keep if adult
generate byte vb1 = inh_rec5 == 1 & inh_val_rec5 <  1
generate byte vb2 = inh_rec5 == 1 & inh_val_rec5 >= 1   & inh_val_rec5 < 2.5
generate byte vb3 = inh_rec5 == 1 & inh_val_rec5 >= 2.5 & inh_val_rec5 < 5
generate byte vb4 = inh_rec5 == 1 & inh_val_rec5 >= 5   & inh_val_rec5 < 10
generate byte vb5 = inh_rec5 == 1 & inh_val_rec5 >= 10
regress participation vb1-vb5 inh_old5 $ctrl, vce(cluster nquest)
matrix F1A = J(5, 4, .)
matrix colnames F1A = k b se n
forvalues k = 1/5 {
    matrix F1A[`k', 1] = `k'
    matrix F1A[`k', 2] = _b[vb`k']
    matrix F1A[`k', 3] = _se[vb`k']
    quietly count if vb`k'
    matrix F1A[`k', 4] = r(N)
}
* Expected: 1.54 (1.09), -1.37 (1.04), -0.29 (1.44), -1.91 (2.15), -4.96 (4.40);
*           adults 1,476 / 1,571 / 778 / 281 / 94

* ---- Figure 1(b): value of the inheritance in years of predicted household income
generate lny = ln(y_hh) if y_hh > 0
quietly regress lny $ctrl inh_old5
predict double lny_hat, xb
generate double rel_pred = inh_val_rec5*1e5/exp(lny_hat)
generate byte rb1 = inh_rec5 == 1 & rel_pred <  2
generate byte rb2 = inh_rec5 == 1 & rel_pred >= 2 & rel_pred < 5
generate byte rb3 = inh_rec5 == 1 & rel_pred >= 5 & rel_pred < 10
generate byte rb4 = inh_rec5 == 1 & rel_pred >= 10 & !missing(rel_pred)
regress participation rb1-rb4 inh_old5 $ctrl, vce(cluster nquest)
matrix F1B = J(4, 4, .)
matrix colnames F1B = k b se n
forvalues k = 1/4 {
    matrix F1B[`k', 1] = `k'
    matrix F1B[`k', 2] = _b[rb`k']
    matrix F1B[`k', 3] = _se[rb`k']
    quietly count if rb`k'
    matrix F1B[`k', 4] = r(N)
}
* Expected: 1.84 (1.14), -0.26 (1.14), 0.15 (1.21), -4.80 (1.65);
*           adults 1,253 / 1,258 / 1,026 / 663
restore

fig1panel, matrix(F1A) labels(<100k 100-250k 250-500k 500k-1m >=1m) ///
    xtitle("Value of the inheritance (2022 EUR)") ///
    title("(a) By value of the inheritance") file("fig1a.pdf")
fig1panel, matrix(F1B) labels(<2 2-5 5-10 >=10) ///
    xtitle("Years of predicted household income") ///
    title("(b) Relative to household income") file("fig1b.pdf") noylabels

* ---- Appendix Figure A1, panel (a): participation by ventile of wealth
preserve
keep if adult
quietly regress participation $ctrl
predict double res, residuals
quietly summarize participation
generate double part_adj = res + r(mean)
xtile ventile = w_win, nq(20)
collapse (mean) part_raw = participation part_adj, by(ventile)
list, clean noobs
* Expected: raw 72.0 in ventile 1, about 70 in the middle, 79.9 in ventile 20;
*           adjusted between about 72 and 74
twoway (connected part_raw ventile, lcolor(gs10) mcolor(gs10) msymbol(Oh) lwidth(medthick)) ///
       (connected part_adj ventile, lcolor(black) mcolor(black) msymbol(S) lwidth(medthick)), ///
    legend(order(1 "Raw" 2 "Adjusted for controls") cols(1) position(11) ring(0) ///
           size(medlarge) region(lcolor(none))) ///
    xlabel(1 5 10 15 20, labsize(medlarge)) ylabel(, angle(0) labsize(medlarge) grid glcolor(gs14)) ///
    xtitle("Ventile of household net wealth", size(medlarge)) ///
    ytitle("Participation rate (%)", size(medlarge)) ///
    title("(a) Participation by wealth", size(large) position(11) justification(left)) ///
    graphregion(color(white)) plotregion(color(white)) name(corra, replace) nodraw
restore

* ---- Appendix Figure A1, panel (b): from correlation to causal effect
preserve
keep if adult
tempname pc
tempfile coefs
postfile `pc' byte pos double(b se) using `coefs', replace
quietly regress participation w_win, vce(cluster nquest)
post `pc' (7) (_b[w_win]) (_se[w_win])
scalar b0 = _b[w_win]
scalar r0 = e(r2)
quietly regress participation w_win i.eta female, vce(cluster nquest)
post `pc' (6) (_b[w_win]) (_se[w_win])
quietly regress participation w_win i.eta female i.studio, vce(cluster nquest)
post `pc' (5) (_b[w_win]) (_se[w_win])
quietly regress participation w_win i.eta female i.studio i.staciv ncomp n_kids14 n_old65, vce(cluster nquest)
post `pc' (4) (_b[w_win]) (_se[w_win])
quietly regress participation w_win $ctrl, vce(cluster nquest)
post `pc' (3) (_b[w_win]) (_se[w_win])
scalar bt = _b[w_win]
scalar rt = e(r2)
* Oster (2019) bias-adjusted coefficient, Rmax = 1.3 x R2
scalar rmax  = min(1, 1.3*scalar(rt))
scalar bstar = scalar(bt) - (scalar(b0) - scalar(bt))*(scalar(rmax) - scalar(rt))/(scalar(rt) - scalar(r0))
display "Oster bias-adjusted coefficient: " %6.2f scalar(bstar)
post `pc' (2) (scalar(bstar)) (.)
quietly ivreg2 participation (w_win = inh_rec5) inh_old5 $ctrl, cluster(nquest)
post `pc' (1) (_b[w_win]) (_se[w_win])
postclose `pc'
* Expected (pp): 0.41, 0.82, 0.10, 0.19, 0.07; Oster -0.04; 2SLS -0.12 (0.29)
use `coefs', clear
generate lo = b - 1.96*se
generate hi = b + 1.96*se
twoway (rcap lo hi pos if pos >= 3, horizontal lcolor(black) lwidth(medthick)) ///
       (scatter pos b if pos >= 3, mcolor(black) msymbol(S) msize(medlarge)) ///
       (scatter pos b if pos == 2, mcolor(black) msymbol(Dh) msize(medlarge)) ///
       (rcap lo hi pos if pos == 1, horizontal lcolor(orange) lwidth(medthick)) ///
       (scatter pos b if pos == 1, mcolor(orange) msymbol(O) msize(medlarge)), ///
    xline(0, lpattern(dash) lcolor(gs8)) yline(1.5, lcolor(gs13)) ///
    ylabel(7 "No controls" 6 "+ age, sex" 5 "+ education" ///
           4 "+ marital status, household" 3 "+ region, year" ///
           2 "Oster bias-adjusted" 1 "2SLS (inheritance IV)", ///
           angle(0) labsize(medium) noticks nogrid) ///
    yscale(range(0.5 7.5)) ytitle("") xlabel(, labsize(medlarge)) ///
    xtitle("Effect of EUR 100,000 (pp)", size(medlarge)) ///
    title("(b) Correlation vs causal effect", size(large) position(11) justification(left)) ///
    legend(off) graphregion(color(white)) plotregion(color(white)) name(corrb, replace) nodraw
restore
graph combine corra corrb, cols(2) iscale(0.85) graphregion(color(white)) xsize(10) ysize(4.2)
graph export "fig_corr.pdf", replace


log close
