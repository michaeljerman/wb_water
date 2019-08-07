global path "..."

//construct a panel data of cities with wastewater treatmet plants and water pollution values
use "$path\water_moniir.dta"

foreach var of varlist ph-nh3_n{
bysort unique_code year: egen mean_`var'=mean(`var')

}

save "$path\monitor_rawvalue.dta", replace

keep unique_code year mean_ph mean_do mean_cod mean_nh3_n

duplicates drop unique_code year, force

merge m:1 unique_code using "$path\wushui_city_monitors.dta"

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

save "$path\datastep1.dta"

// clean wushui data
use "$path\wushuiall.dta", clear

keep if year>=2006

// had an opening or not
gen T=1

label var T "waste water treatment opened"

keep FID capacity daily_process Province year T

rename FID city_fid

save "$path\annualopen.dta", replace

duplicates drop city_fid year, force

merge 1:m city_fid year using "$path\datastep1.dta", force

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

save "$path\mergeddata.dta"

preserve
duplicates drop city_fid, force // 321 cities has wastewatertreatment
tab city_fid
restore

drop if _merge==1 // drop cities without monitors

save "$path\reg1.dta"
