global path "..."


//nearby impact
use "$path\reg1.dta", clear

xtset unique_code year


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
outreg2 using "$path\reg1_hpollution.doc"
}

foreach var of varlist do_hp-nh_hp{
eststo reg_`var': areg `var' T i.year, absorb(unique_code) cluster(unique_code)
outreg2 using "$path\reg1_hpollution.doc"
}
