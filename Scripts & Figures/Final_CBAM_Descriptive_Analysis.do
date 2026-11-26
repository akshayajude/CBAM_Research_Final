
clear all
set more off
version 16.0


cd "C:\Users\aksha\Downloads\Akshaya\Professional\CBAM_Research_Final"

capture mkdir "Clean_data"
capture mkdir "Scripts & Figures"
log using "Scripts & Figures\final_analysis.log", text replace


local firstyear 2018
local lastyear  2024
local prelast   2020
local proposal  2021



*Y02P10 AND at least one of C21B/C21C/C21D

import excel "Raw_data\Treated_Patent_SteelSpecific_Diagnostic.xlsx", firstrow clear
rename priority_year year
rename publication_count green_steel_publications
rename family_count green_steel_families
keep country_code year green_steel_publications green_steel_families

destring year, replace force
replace country_code = upper(strtrim(country_code))
keep if inlist(country_code,"CN","IN","ID","KR","TR")


gen str20 export_country = ""
replace export_country = "China"          if country_code=="CN"
replace export_country = "India"          if country_code=="IN"
replace export_country = "Indonesia"      if country_code=="ID"
replace export_country = "Rep. of Korea"  if country_code=="KR"
replace export_country = "Türkiye"        if country_code=="TR"
drop country_code
isid export_country year
save "Clean_data\patent_green_steel.dta", replace

*IMPORT ALL C21B/C21C/C21D PATENTS, REGARDLESS OF Y02P10

import excel "Raw_data\All_Patent_Steel_Diagnostic.xlsx", firstrow clear
rename priority_year year
rename publication_count all_steel_publications
rename family_count all_steel_families
keep country_code year all_steel_publications all_steel_families
destring year, replace force
replace country_code = upper(strtrim(country_code))
keep if inlist(country_code,"CN","IN","ID","KR","TR")
gen str20 export_country = ""
replace export_country = "China"          if country_code=="CN"
replace export_country = "India"          if country_code=="IN"
replace export_country = "Indonesia"      if country_code=="ID"
replace export_country = "Rep. of Korea"  if country_code=="KR"
replace export_country = "Türkiye"        if country_code=="TR"
drop country_code
isid export_country year
save "Clean_data\patent_all_steel.dta", replace

*IMPORT C21 PATENTS EXCLUDING Y02P10 (ALTERNATIVE DIAGNOSTIC)

import excel "Raw_data\Control_Patent_Steel_Diagnostic.xlsx", firstrow clear
rename priority_year year
rename publication_count other_steel_publications
rename family_count other_steel_families
keep country_code year other_steel_publications other_steel_families
destring year, replace force
replace country_code = upper(strtrim(country_code))
keep if inlist(country_code,"CN","IN","ID","KR","TR")
gen str20 export_country = ""
replace export_country = "China"          if country_code=="CN"
replace export_country = "India"          if country_code=="IN"
replace export_country = "Indonesia"      if country_code=="ID"
replace export_country = "Rep. of Korea"  if country_code=="KR"
replace export_country = "Türkiye"        if country_code=="TR"
drop country_code
isid export_country year
save "Clean_data\patent_other_steel.dta", replace



*MUTUALLY EXCLUSIVE FAMILY COUNTS

import excel "Raw_data\Patent_Family_Counts_Corrected.xlsx", firstrow clear

rename priority_year year
rename green_steel_families green_families_new
rename other_steel_families other_families_new
rename all_steel_families all_families_new

keep if inrange(year, 2018, 2024)
replace country_code = upper(strtrim(country_code))

gen str20 export_country = ""
replace export_country = "China"         if country_code == "CN"
replace export_country = "India"         if country_code == "IN"
replace export_country = "Indonesia"     if country_code == "ID"
replace export_country = "Rep. of Korea" if country_code == "KR"
replace export_country = "Türkiye"       if country_code == "TR"

drop country_code
isid export_country year

assert green_families_new + other_families_new == all_families_new

save "Clean_data\patent_families_corrected.dta", replace


*MERGE PATENT MEASURES INTO ONE COUNTRY YEAR PANEL

use "Clean_data\patent_green_steel.dta", clear
merge 1:1 export_country year using "Clean_data\patent_all_steel.dta"
tab _merge
* Do not silently treat unmatched rows as zero. Investigate if this assertion fails.
assert _merge==3
drop _merge

merge 1:1 export_country year using "Clean_data\patent_other_steel.dta"
tab _merge
assert _merge==3
drop _merge



keep if inrange(year, 2018, 2024)

merge 1:1 export_country year using ///
    "Clean_data\patent_families_corrected.dta"

tab _merge
assert _merge == 3
drop _merge


replace green_steel_families = green_families_new
replace other_steel_families = other_families_new
replace all_steel_families = all_families_new

drop green_families_new other_families_new all_families_new


assert green_steel_families + other_steel_families == ///
    all_steel_families



* Count check.The narrow green subset should not exceed all C21 patents.
assert green_steel_publications <= all_steel_publications ///
    if !missing(green_steel_publications,all_steel_publications)
assert green_steel_families <= all_steel_families ///
    if !missing(green_steel_families,all_steel_families)

* Shares are undefined when the all steel denominator is zero or missing.
gen double green_steel_publication_share = ///
    100*green_steel_publications/all_steel_publications ///
    if all_steel_publications>0 & !missing(all_steel_publications)
gen double green_steel_family_share = ///
    100*green_steel_families/all_steel_families ///
    if all_steel_families>0 & !missing(all_steel_families)
label var green_steel_publications "Publications: Y02P10 intersect C21B/C21C/C21D"
label var green_steel_families "Patent families: Y02P10 intersect C21B/C21C/C21D"
label var all_steel_publications "Publications: all C21B/C21C/C21D"
label var all_steel_families "Patent families: all C21B/C21C/C21D"
label var green_steel_publication_share "Green-steel publications as % of all C21 publications"
label var green_steel_family_share "Green-steel families as % of all C21 families"
format green_steel_publication_share green_steel_family_share %8.2f
sort export_country year
save "Clean_data\patent_country_year_master.dta", replace


*PATENT DATA CHECKS AND DESCRIPTIVE TABLES

use "Clean_data\patent_country_year_master.dta", clear
summarize green_steel_publications green_steel_families ///
    all_steel_publications all_steel_families ///
    green_steel_publication_share green_steel_family_share
tab year
tab export_country
list export_country year green_steel_publications green_steel_families ///
    all_steel_publications all_steel_families, sepby(export_country) noobs

*Annual totals across the five economies
preserve
collapse (sum) green_steel_publications green_steel_families ///
    all_steel_publications all_steel_families, by(year)
gen double pooled_publication_share = ///
    100*green_steel_publications/all_steel_publications if all_steel_publications>0
gen double pooled_family_share = ///
    100*green_steel_families/all_steel_families if all_steel_families>0
format pooled_publication_share pooled_family_share %8.2f
list, noobs sep(0)
export excel using "Clean_data\annual_patent_totals.xlsx", firstrow(variables) replace
restore

*Indexed annual totals for the alternative classification series (2018 = 100).
preserve
collapse (sum) green_steel_publications all_steel_publications ///
    other_steel_publications, by(year)
quietly summarize green_steel_publications if year==2018, meanonly
scalar base_green = r(mean)
quietly summarize all_steel_publications if year==2018, meanonly
scalar base_all = r(mean)
quietly summarize other_steel_publications if year==2018, meanonly
scalar base_other = r(mean)
if base_green>0 & base_all>0 & base_other>0 {
    gen double idx_green = 100*green_steel_publications/base_green
    gen double idx_allsteel = 100*all_steel_publications/base_all
    gen double idx_othersteel = 100*other_steel_publications/base_other
    twoway (connected idx_green year, sort) (connected idx_allsteel year, sort) (connected idx_othersteel year, sort), xline(2021, lpattern(dash)) xlabel(2018(1)2024)xtitle("Priority year") ytitle("Publications index (2018 = 100)") title("Patent trends under alternative steel classifications") legend(order(1 "Green-steel subset" 2 "All C21 steel" 3 "C21 excluding Y02P10"))
    graph export "Scripts & Figures\Stata _Figures\patent_classification_trends.png", replace
}
restore

*Country by country green steel patent publication trends
twoway (connected green_steel_publications year if export_country=="China", sort) (connected green_steel_publications year if export_country=="India", sort) (connected green_steel_publications year if export_country=="Indonesia", sort) (connected green_steel_publications year if export_country=="Rep. of Korea", sort) (connected green_steel_publications year if export_country=="Türkiye", sort), xline(2021, lpattern(dash)) xlabel(2018(1)2024) xtitle("Year") ytitle("Patent publications") title("Green-steel patent publications by exporter") legend(order(1 "China" 2 "India" 3 "Indonesia" 4 "South Korea" 5 "Türkiye") rows(2))
graph export "Scripts & Figures\Stata _Figures\green_steel_publications_by_country.png", replace

* Country-by-country patent-family trends
twoway (connected green_steel_families year if export_country=="China", sort) (connected green_steel_families year if export_country=="India", sort) (connected green_steel_families year if export_country=="Indonesia", sort) (connected green_steel_families year if export_country=="Rep. of Korea", sort) (connected green_steel_families year if export_country=="Türkiye", sort), xline(2021, lpattern(dash)) xlabel(2018(1)2024) xtitle("Year") ytitle("Patent families") title("Green-steel patent families by exporter") legend(order(1 "China" 2 "India" 3 "Indonesia" 4 "South Korea" 5 "Türkiye") rows(2))
graph export "Scripts & Figures\Stata _Figures\green_steel_families_by_country.png", replace

* Publication shares: do not replace missing shares with zero.
twoway (connected green_steel_publication_share year if export_country=="China", sort) (connected green_steel_publication_share year if export_country=="India", sort) (connected green_steel_publication_share year if export_country=="Indonesia", sort) (connected green_steel_publication_share year if export_country=="Rep. of Korea", sort) (connected green_steel_publication_share year if export_country=="Türkiye", sort), xline(2021, lpattern(dash)) xlabel(2018(1)2024) xtitle("Year") ytitle("Green-steel publications (% of all C21 publications)") title("Green-steel share of steel-related patent publications") legend(order(1 "China" 2 "India" 3 "Indonesia" 4 "South Korea" 5 "Türkiye") rows(2))
graph export "Scripts & Figures\Stata _Figures\green_steel_publication_shares.png", replace

* Descriptive pre/post summary; proposal year 2021 is included in post period.
preserve
keep export_country year green_steel_publications green_steel_families ///
    green_steel_publication_share green_steel_family_share
collapse (mean) mean_publications=green_steel_publications ///
    mean_families=green_steel_families ///
    mean_publication_share=green_steel_publication_share ///
    mean_family_share=green_steel_family_share, by(export_country year)
gen byte post = year>=2021
collapse (mean) mean_publications=mean_publications ///
    mean_families=mean_families ///
    mean_publication_share=mean_publication_share ///
    mean_family_share=mean_family_share, by(export_country post)
reshape wide mean_publications mean_families mean_publication_share mean_family_share, ///
    i(export_country) j(post)
rename mean_publications0 mean_publications_pre
rename mean_publications1 mean_publications_post
rename mean_families0 mean_families_pre
rename mean_families1 mean_families_post
rename mean_publication_share0 share_pre
rename mean_publication_share1 share_post
rename mean_family_share0 family_share_pre
rename mean_family_share1 family_share_post
gen change_publications = mean_publications_post-mean_publications_pre
gen change_publication_share_pp = share_post-share_pre
gen change_family_share_pp = family_share_post-family_share_pre
format share_pre share_post family_share_pre family_share_post ///
    change_publication_share_pp change_family_share_pp %8.2f
list, noobs clean
export excel using "Clean_data\country_pre_post_descriptives.xlsx", firstrow(variables) replace
restore


*IMPORT AND AGGREGATE STEEL EXPORTS TO THE FIVE SELECTED EU DESTINATIONS

import excel "Raw_data\Treated_Trade.xlsx", sheet("Sheet1") firstrow clear
keep period reporterDesc partnerDesc primaryValue
rename period year
rename reporterDesc export_country
rename partnerDesc import_country
rename primaryValue steel_eu_trade
destring year, replace force
replace export_country = strtrim(export_country)
replace import_country = strtrim(import_country)

*Standardise country names 
replace export_country = "China" if inlist(upper(export_country),"CHN","CN")
replace export_country = "India" if inlist(upper(export_country),"IND","IN")
replace export_country = "Indonesia" if inlist(upper(export_country),"IDN","ID")
replace export_country = "Rep. of Korea" if inlist(upper(export_country),"KOR","KR","SOUTH KOREA","REPUBLIC OF KOREA")
replace export_country = "Türkiye" if inlist(upper(export_country),"TUR","TURKEY","TR","TÜRKIYE")
keep if inlist(export_country,"China","India","Indonesia","Rep. of Korea","Türkiye")
keep if inrange(year,2018,2024)
collapse (sum) steel_eu_trade, by(export_country year)
isid export_country year
save "Clean_data\steel_trade_to_selected_eu.dta", replace

*WORLD STEEL EXPORTS AND PRE-PROPOSAL EU EXPOSURE

import excel "Raw_data\World_Trade.xlsx", firstrow clear
keep reporterDesc period cmdCode primaryValue
rename reporterDesc export_country
rename period year
rename primaryValue world_steel_exports
destring year, replace force
replace export_country = strtrim(export_country)
replace export_country = "China" if inlist(upper(export_country),"CHN","CN")
replace export_country = "India" if inlist(upper(export_country),"IND","IN")
replace export_country = "Indonesia" if inlist(upper(export_country),"IDN","ID")
replace export_country = "Rep. of Korea" if inlist(upper(export_country),"KOR","KR","SOUTH KOREA","REPUBLIC OF KOREA")
replace export_country = "Türkiye" if inlist(upper(export_country),"TUR","TURKEY","TR","TÜRKIYE")
keep if inlist(export_country,"China","India","Indonesia","Rep. of Korea","Türkiye")
keep if inrange(year,2018,2024)


collapse (sum) world_steel_exports, by(export_country year)
isid export_country year
save "Clean_data\world_steel_trade.dta", replace

use "Clean_data\steel_trade_to_selected_eu.dta", clear
merge 1:1 export_country year using "Clean_data\world_steel_trade.dta"
tab _merge
assert _merge==3
drop _merge
gen double annual_eu_exposure_pct = 100*steel_eu_trade/world_steel_exports ///
    if world_steel_exports>0 & !missing(world_steel_exports)

*Baseline exposure = ratio of summed 2018-2020 exports to selected EU destinations
*to summed 2018-2020 worldwide steel exports (not an average of annual ratios).
by export_country: egen double pre_eu_trade = total(cond(inrange(year, 2018, 2020), steel_eu_trade, 0))
by export_country: egen double pre_world_trade = total(cond(inrange(year, 2018, 2020), world_steel_exports, 0))
gen double pre_eu_exposure = 100*pre_eu_trade/pre_world_trade ///
    if pre_world_trade>0 & !missing(pre_world_trade)
format pre_eu_exposure %8.2f
save "Clean_data\trade_exposure_country_year.dta", replace

preserve
keep export_country pre_eu_trade pre_world_trade pre_eu_exposure
duplicates drop
isid export_country
list, noobs clean
export excel using "Clean_data\baseline_eu_exposure.xlsx", firstrow(variables) replace
restore

*Trade trend, selected-EU steel exports indexed to 2018 = 100.
preserve
collapse (sum) steel_eu_trade, by(year)
quietly summarize steel_eu_trade if year==2018, meanonly
if r(mean)>0 {
    gen double steel_eu_index = 100*steel_eu_trade/r(mean)
    twoway (connected steel_eu_index year, sort), xline(2021, lpattern(dash)) xlabel(2018(1)2024) xtitle("Year") ytitle("Trade index (2018 = 100)") title("Steel exports to selected EU destinations")
    graph export "Scripts & Figures\Stata _Figures\selected_eu_steel_trade_index.png", replace
}
restore


*COMBINE PATENTS WITH BASELINE EXPOSURE AND TRADE CONTEXT

use "Clean_data\patent_country_year_master.dta", clear
merge 1:1 export_country year using "Clean_data\trade_exposure_country_year.dta"
tab _merge
assert _merge==3
drop _merge
isid export_country year
sort export_country year
save "Clean_data\final_country_year_panel.dta", replace

*Export the final panel for transparent review 
export excel using "Clean_data\final_country_year_panel.xlsx", firstrow(variables) replace

*Country level exposure vs avg green steel patenting
preserve
collapse (mean) avg_green_steel_publications=green_steel_publications ///
    avg_green_steel_families=green_steel_families ///
    avg_green_steel_share=green_steel_publication_share ///
    (firstnm) pre_eu_exposure, by(export_country)
list export_country pre_eu_exposure avg_green_steel_publications ///
    avg_green_steel_families avg_green_steel_share, noobs clean
export excel using "Clean_data\exposure_patenting_descriptive.xlsx", firstrow(variables) replace
restore

*descriptive scatter
preserve
collapse (mean) avg_green_steel_publications=green_steel_publications ///
    (firstnm) pre_eu_exposure, by(export_country)
twoway (scatter avg_green_steel_publications pre_eu_exposure, ///
    mlabel(export_country)), ///
    xtitle("Pre-proposal exports to selected EU destinations (% of world steel exports)") ///
    ytitle("Mean annual green-steel patent publications") ///
    title("Baseline EU exposure and green-steel patenting") ///
    note("Descriptive comparison across five economies; not a causal estimate")
graph export "Scripts & Figures\Stata _Figures\exposure_patenting_scatter.png", replace
restore


*EXPLORATORY POISSON MODELS

use "Clean_data\final_country_year_panel.dta", clear
keep if inrange(year,2018,2024)
encode export_country, gen(country_id)
gen byte post_proposal = year>=2021
gen double exposure_post = pre_eu_exposure*post_proposal


poisson green_steel_publications exposure_post i.country_id i.year, vce(robust)
estimates store poisson_publications
predict double predicted_green_publications, n
export excel export_country year green_steel_publications ///
    predicted_green_publications pre_eu_exposure exposure_post ///
    using "Clean_data\exploratory_poisson_predictions.xlsx", firstrow(variables) replace

poisson green_steel_families exposure_post i.country_id i.year, vce(robust)
estimates store poisson_families

log close

