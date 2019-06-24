global path "..."


//Impact on water pollution downstream
use "$path\reg_alldown_pulltionmerged.dta", clear

*gen Tdown=T*alldown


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


//closest
*gen closest=.
*replace closest=1 if dist_to_station_min<=51829.38 // 5 percent
*replace closest=0 if closest==.
*gen T_closest=T*closest


foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T T_closest i.year if alldown==1, absorb(unique_code) cluster(city_fid)
outreg2 using "$path\reg1_alldown_hpollution.doc", ///
addtext(Year FE, YES, Monitor FE, YES, Cluster, city)
}
