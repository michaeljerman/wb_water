use "C:\Users\Cheng\Google Drive\CLDS\regression\water_moniir.dta"

foreach var of varlist ph-nh3_n{
bysort unique_code year: egen mean_`var'=mean(`var')

}

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\monitor_rawvalue.dta", replace

keep unique_code year mean_ph mean_do mean_cod mean_nh3_n

duplicates drop unique_code year, force

merge m:1 unique_code using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\wushui_city_monitors.dta"

preserve
keep if _merge==1
duplicates drop unique_code, force
tab unique_code
restore

replace _merge=0 if _merge==3 // monitors in cities
rename _merge monitor_cities
gen monitor_cities2=monitor_cities
drop monitor_cities
rename monitor_cities2 monitor_cities

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\datastep1.dta"

// clean wushui data
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\wushuiall.dta", clear

keep if year>=2006

// had an opening or not
gen T=1

label var T "waste water treatment opened"

keep FID capacity daily_process Province year T

rename FID city_fid

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\annualopen.dta", replace

duplicates drop city_fid year, force

merge 1:m city_fid year using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\datastep1.dta", force

drop if year>2012

preserve
duplicates drop city_fid, force
tab city_fid // 323 cities in total
restore

preserve
keep if _merge==1   // 250 cities with wastewater treatment plants but no monitors near it
duplicates drop city_fid, force
tab city_fid
restore

set more off
preserve 
keep if _merge==2 // 76 cities with monitors but no wastewater treatment plants in some years from 2006 to 2012
duplicates drop city_fid, force
tab city_fid
restore

set more off
preserve 
keep if _merge==3 // 79 cities with monitors and with wastewater treatment plants in some years from 2006 to 2012
duplicates drop city_fid, force
tab city_fid
restore

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\mergeddata.dta"

preserve
duplicates drop city_fid, force // 321 cities has wastewatertreatment
tab city_fid
restore

drop if _merge==1 // drop cities without monitors

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1.dta"

//nearby impact
replace T=0 if T==.

preserve
duplicates drop unique_code, force // 133 monitors in the study
tab unique_code
restore

xtset unique_code year

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_result.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_result2.doc"
}

//downstream 
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\reg1_downstream.dta", clear

gen Tdown=T*down

*downstream only
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year if down==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_result1.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year if down==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_result1.doc"
}


*downstream + nondown
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_result1.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_result1.doc"
}

// pollution level
gen ph_p=.
replace ph_p=1 if mean_ph>9
replace ph_p=0 if ph_p==.

gen do_p=.
replace do_p=1 if mean_do<5
replace do_p=0 if do_p==.

gen cod_p=.
replace cod_p=1 if mean_cod>6
replace cod_p=0 if cod_p==.


gen nh_p=.
replace nh_p=1 if mean_nh3_n>1
replace nh_p=0 if nh_p==.

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_pollution_revised.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(city_fid) // not feasiable: monitors not located in any cities does not have city fid
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_pollution.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_pollution.doc"
}




//downstream
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\reg1_downstream.dta", clear

gen Tdown=T*down

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year if down==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_pollution_revised.doc"
}

//downstream+nondownstream
foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_pollution_revised.doc"
}

// heavily polluted
gen ph_hp=.
replace ph_hp=1 if mean_ph>9
replace ph_hp=0 if ph_hp==. // drop ph results since only one standard >9

gen do_hp=.
replace do_hp=1 if mean_do<3
replace do_hp=0 if do_hp==.

gen cod_hp=.
replace cod_hp=1 if mean_cod>10
replace cod_hp=0 if cod_hp==.


gen nh_hp=.
replace nh_hp=1 if mean_nh3_n>15
replace nh_hp=0 if nh_hp==.

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_hpollution.doc"
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_hpollution.doc"
}


foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1_pollution.doc"
}


save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1.dta", replace


//downstream
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\reg1_downstream.dta", clear

gen Tdown=T*down

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year if down==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_hpollution.doc"
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_hpollution.doc"
}



***********************************
********The 21 cities**************
***********************************
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg_citiesstreams.dta", clear

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_hpollution.doc"
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_hpollution.doc"
}

******************
***downstream*****
****21 cities*****
******************
// heavily polluted
gen ph_hp=.
replace ph_hp=1 if mean_ph>9
replace ph_hp=0 if ph_hp==. // drop ph results since only one standard >9

gen do_hp=.
replace do_hp=1 if mean_do<3
replace do_hp=0 if do_hp==.

gen cod_hp=.
replace cod_hp=1 if mean_cod>10
replace cod_hp=0 if cod_hp==.


gen nh_hp=.
replace nh_hp=1 if mean_nh3_n>15
replace nh_hp=0 if nh_hp==.


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_down_hpollution.doc", ///
ctitle(all monitors) addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_down_hpollution.doc", ///
ctitle(all monitors) addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) cluster(Province)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES, Cluster, province)
}

//downstream
gen Tdown=T*downstream

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES)
}

*Levels
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\level_result.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\level_result.doc"
}

*Levels downstream
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\level_downstream_result.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\level_downstream_result.doc"
}


*pollution level
gen ph_p=.
replace ph_p=1 if mean_ph>9
replace ph_p=0 if ph_p==.

gen do_p=.
replace do_p=1 if mean_do<5
replace do_p=0 if do_p==.

gen cod_p=.
replace cod_p=1 if mean_cod>6
replace cod_p=0 if cod_p==.


gen nh_p=.
replace nh_p=1 if mean_nh3_n>1
replace nh_p=0 if nh_p==.

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\pollution_down.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code) // not feasiable: monitors not located in any cities does not have city fid
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\pollution_down.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\results\pollution_down.doc"
}

*******************************
******Use New Dataset**********
*******************************
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\cities_streams_reg.dta", clear

// heavily polluted
gen ph_hp=.
replace ph_hp=1 if mean_ph>9
replace ph_hp=0 if ph_hp==. // drop ph results since only one standard >9

gen do_hp=.
replace do_hp=1 if mean_do<3
replace do_hp=0 if do_hp==.

gen cod_hp=.
replace cod_hp=1 if mean_cod>10
replace cod_hp=0 if cod_hp==.


gen nh_hp=.
replace nh_hp=1 if mean_nh3_n>15
replace nh_hp=0 if nh_hp==.


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) cluster(Province)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES, Cluster, province)
}

//downstream
gen Tdown=T*downstream

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES)
}

*Levels downstream
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\level_downstream_result.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\level_downstream_result.doc"
}

*pollution level
gen ph_p=.
replace ph_p=1 if mean_ph>9
replace ph_p=0 if ph_p==.

gen do_p=.
replace do_p=1 if mean_do<5
replace do_p=0 if do_p==.

gen cod_p=.
replace cod_p=1 if mean_cod>6
replace cod_p=0 if cod_p==.


gen nh_p=.
replace nh_p=1 if mean_nh3_n>1
replace nh_p=0 if nh_p==.

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\pollution_down.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code) // not feasiable: monitors not located in any cities does not have city fid
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\pollution_down.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_inreg1\reg\results\pollution_down.doc"
}

***************************************
****use previous data*******************
***************************************
 use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\reg1.dta", clear
 
 //merge with accumulation
 drop _merge
 merge m:1 city_fid using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\city_acc.dta", force
 
 keep if _merge==3
 
 drop _merge
 
 *monitor acc
 merge m:1 unique_code using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\monitor_acctomerge.dta", force
 
 keep if _merge==3
 drop _merge

 
 foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(city_fid) cluster(Province)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_down_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES, Cluster, province)
}


//downstream
gen acc_dif=city_mean-monitor_mean
gen downstream=.
replace downstream=1 if acc_dif<0 & acc_dif!=.
replace downstream=0 if acc_dif>0 & acc_dif!=.
gen Tdown=T*downstream

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES) replace
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown i.year, absorb(city_fid) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES, Cluster, City)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T Tdown downstream i.year, absorb(city_fid) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_downstream_hpollution.doc", ///
addtext(Year FE, YES, City FE, YES, Cluster, City)
}

*downstream only
foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year if downstream==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg1_downstreamonly_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}


*Levels downstream
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\level_downstream_result.doc"
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\level_downstream_result.doc"
}

*pollution level
foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code) // not feasiable: monitors not located in any cities does not have city fid
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\pollution_down.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T Tdown i.year, absorb(unique_code) cluster(unique_code) // not feasiable: monitors not located in any cities does not have city fid
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\pollution_down.doc"
}

save "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\results_downstream\reg_data.dta"


**************************
*Downstream Only**********
**************************
use "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\reg_alldown_pulltionmerged.dta", clear


gen Tdown=T*alldown

*downstream only
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown.doc", ///
addtext(Monitor FE, YES, Year FE, YES, Cluster, Monitor)
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown.doc", ///
addtext(Monitor FE, YES, Year FE, YES, Cluster, City)
}

// measure by distance
gen T_clsoe=T*dist_close

*downstream only
foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T  T_close  i.year if alldown==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_close.doc", ///
addtext(Monitor FE, YES, Year FE, YES, Cluster, Monitor)
}

foreach var of varlist mean_ph-mean_nh3_n{
eststo reg_`var': areg `var' T T_close i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_close.doc", ///
addtext(Monitor FE, YES, Year FE, YES, Cluster, City)
}


// lightly polluted
*pollution level
gen ph_p=.
replace ph_p=1 if mean_ph>9
replace ph_p=0 if ph_p==.

gen do_p=.
replace do_p=1 if mean_do<5
replace do_p=0 if do_p==.

gen cod_p=.
replace cod_p=1 if mean_cod>6
replace cod_p=0 if cod_p==.


gen nh_p=.
replace nh_p=1 if mean_nh3_n>1
replace nh_p=0 if nh_p==.

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year  if alldown==1, absorb(unique_code) cluster(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T T_close i.year if alldown==1, absorb(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T T_close i.year  if alldown==1, absorb(unique_code) cluster(unique_code) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly.doc"
}


foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly2.doc"
}

foreach var of varlist ph_p-nh_p{
eststo reg_`var': areg `var' T T_close i.year  if alldown==1, absorb(unique_code) cluster(city_fid) 
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\pollution_alldown_lightly2.doc"
}
//heavily polluted

gen do_hp=.
replace do_hp=1 if mean_do<3
replace do_hp=0 if do_hp==.

gen cod_hp=.
replace cod_hp=1 if mean_cod>10
replace cod_hp=0 if cod_hp==.


gen nh_hp=.
replace nh_hp=1 if mean_nh3_n>15
replace nh_hp=0 if nh_hp==.


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_close i.year if alldown==1, absorb(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_close i.year if alldown==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution2.doc", ///
addtext(Year FE, YES, Monitor FE, YES, cluster, city)
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_close i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, city)
}

//closest
gen closest=.
replace closest=1 if dist_to_station_min<=51829.38 // 5 percent
replace closest=0 if closest==.

gen T_closest=T*closest


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_closest i.year if alldown==1, absorb(unique_code) cluster(unique_code)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution2.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, Monitor)
}



foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_closest i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "C:\Users\Cheng\Google Drive\CLDS\watewater treatment\regression\jasondata\result\reg1_alldown_hpollution2.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, city)
}
