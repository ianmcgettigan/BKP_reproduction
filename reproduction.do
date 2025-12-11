**********************************************
**********************************************
*** BKP (2015) REPRODUCTION OF KEY FIGURES ***
***        ALE EMPIRICAL PROJECT		   ***
**********************************************
**********************************************
//read data
cd "" // change to the directory where .dta file lives
use "ex_9_census_acs.dta", clear

egen max_income = max(incwage), by (stateicp year) //used when later adjusting for top-coding

//Question 2
//a) only keeping heads and spouses (encoded as 1 and 2 respectively)
keep if relate == 1 | relate == 2

//b) dropping negative income values
drop if incwage < 0 | incbus < 0 | incbus00 < 0 | incfarm < 0 | incss < 0 | incwelfr < 0 | incinvst < 0 | incretir < 0 | incsupp < 0 | incother < 0

//c) keeping only people aged 18-65
drop if age < 18 | age > 65

//d) dropping those with imputed income componenets

drop if qincbus == 4| qincfarm == 4 | qincinvs ==4 | qincothe == 4 | qincreti == 4 | qincss == 4 | qincwage == 4 | qincwelf == 4 | qincsupp == 4

//e) keeping only complete couples
gen head_ind = (relate == 1)
gen spouse_ind = (relate == 2)

egen count_head = total(head_ind), by(household_id)
egen count_spouse = total(spouse_ind), by(household_id)

keep if count_head == 1 & count_spouse == 1

//f) adjusting for top-coding

//dropping couples that have two top-coded incomes

gen tincwage = (incwage > 140000 & year == 1990 | incwage > 175000 & year == 2000 | incwage == max_income & year == 2011)
gen tincbus = (incbus > 90000 & year == 1990)
gen tincfarm = (incfarm > 50000 & year == 1990)

egen count_tincwage = total(tincwage), by(household_id)
egen count_tincbus = total(tincbus), by(household_id)
egen count_tincfarm = total(tincfarm), by(household_id)

drop if count_tincwage == 2 | count_tincbus == 2 | count_tincfarm == 2

//replacing remaining top-coded incomes by 1.5x adjustment
replace incwage = 1.5*incwage if tincwage == 1
replace incbus = 1.5*incbus if tincbus == 1
replace incfarm = 1.5*incfarm if tincfarm == 1


//g) computing total personal income
generate inctotal = incwage + incbus + incfarm + incss + incwelfr + incinvst + incretir + incother
replace inctotal = incwage + incbus00 + incss + incwelfr + incsupp + incinvst + incretir + incother if year == 2000 | year == 2011

//h) keeping only heterosexual couples
egen count_male = sum(sex == 1), by (household_id)
egen count_female = sum(sex == 2), by (household_id)
keep if count_male == 1 & count_female == 1

//i) computing relative income
egen household_income = sum(inctotal), by (household_id)
gen income_share = inctotal/household_income

// summary table
gen female = (sex == 2)
gen non_white = (race != 1)
gen college = (educ > 6)


asdoc tabstat obs_id, stat(count) by(year) save(tab2.doc) replace
asdoc tabstat age female non_white college inctotal, stat (mean) by(year) save(tab2.doc) append

//Question 3
preserve
keep if sex == 2 & inctotal > 0
histogram income_share
graph export "histogramALE.png", replace
restore

//Question 4
//a
set seed 100
//b creating dummy variable
generate target_woman = (inctotal > 0 & income_share >= 0.49 & income_share <= 0.51)
//c 

//random number for target women
generate rn = 0
replace rn = runiform(0,1) if target_woman == 1

//randomly selecting women
generate flag_noise = (rn <= 0.4 & target_woman == 1)

//adding noise
generate income_noise = exp(rnormal(0,1.14)) if flag_noise == 1
replace income_noise = 1 if missing(flag_noise) | flag_noise == 0
generate noise_inctot = inctotal * income_noise

egen noise_household_income = sum(noise_inctot), by (household_id)
gen noise_income_share = noise_inctot / noise_household_income

preserve
keep if sex == 2 & noise_inctot > 0
histogram noise_income_share
graph export "histogramALE2.png", replace
restore




** Part II: RDD **

 **# Question 5.



preserve

	* drop wives with zero income
	keep if noise_income_share>0&sex==2

	* generate right-inclusive bins, (0.0.05], (0.05, 0.10], etc.
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.05
	forval i=1/21 { // for each of the 20 bins of width 0.05...
		quietly replace share = ///
		`i'*0.05 if noise_income_share>`i'*0.05&noise_income_share<=(`i'+1)*0.05
	} 
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) college non_white , by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples // share of couples that belong to	
											 // each income share bin
	* graphing the data. Using for loop to create graph for each census year.
	foreach y in 1990 2000 2011 {
	twoway (scatter share_couples share) ///
		   (lowess share_couples share if share<0.5, ///
		   lcolor(black) lpattern(dash)) ///
		   (lowess share_couples share if share>=0.5, ///
		   lcolor(black) lpattern(dash)) if year==`y', ///
		   legend(off) xline(0.5) ///
		   xtitle("Share of household income earned by wife") ///
		   ytitle("Fraction") ///
		   title("Census `y'")
	graph export "figure_3_year_`y'.png", replace
	}
restore

**# Question 6.

preserve

	* same general setup as in question 5 
	keep if noise_income_share>0&sex==2
	
	* different size bins
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.025 //0.025
	forval i=1/39 {
		quietly replace share = ///
		`i'*0.025 if noise_income_share>`i'*0.025&noise_income_share<=(`i'+1)*0.025
	}
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) income_share=noise_income_share, by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples
	
	* estimate RD regression running variable = income_share 
	gen D=share>=0.5 // discontinuity at 50\% women is highest earner
	gen square_term=income_share*income_share // square term of running var 
	gen cubic_term=income_share*income_share*income_share // cubic term
	
	* allow for different functional form using 
	* (income_share - 0.50)*D and for square and cubic terms
	gen lin1 = (income_share-0.50)*D
	gen square1 = (income_share-0.50)*(income_share-0.50)*D
	gen cubic1 = (income_share-0.50)*(income_share-0.50)*(income_share-0.50)*D
	
	reg share_couples D c.income_share c.square_term c.cubic_term lin1 square1 cubic1, vce(r)
outreg2 using q6ALE.doc, replace

	
restore


//QUESTION 7 TESTS


egen household_education = sum(educ), by (household_id)
gen educ_share = educ/household_education

//Testing to see if discontinuity in relative education at 50% relative income

preserve

gen wife_educ_more = (educ_share > 0.5)
	* same general setup as in question 5 
	keep if noise_income_share>0&sex==2
	
	* different size bins
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.025 //0.025
	forval i=1/39 {
		quietly replace share = ///
		`i'*0.025 if noise_income_share>`i'*0.025&noise_income_share<=(`i'+1)*0.025
	}
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) income_share=noise_income_share (mean) educ_share = educ_share (mean) wife_educ_more = wife_educ_more (mean) educ = educ, by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples
	
	
	
	foreach y in 1990 2000 2011 {
	twoway (scatter wife_educ_more share) ///
		   (lowess wife_educ_more share if share<0.5, ///
		   lcolor(black) lpattern(dash)) ///
		   (lowess wife_educ_more share if share>=0.5, ///
		   lcolor(black) lpattern(dash)) if year==`y', ///
		   legend(off) xline(0.5) ///
		   xtitle("Share of household income earned by wife") ///
		   ytitle("Share of couples with a more-educated wife") ///
		   title("Census `y'")
	graph export "Q7Test_figure_3_year_`y'.png", replace
	}

	
	
	* estimate RD regression running variable = income_share 
	gen D=share>=0.5 // discontinuity at 50\% women is highest earner
	gen square_term=income_share*income_share // square term of running var 
	gen cubic_term=income_share*income_share*income_share // cubic term
	
	* allow for different functional form using 
	* (income_share - 0.50)*D and for square and cubic terms
	gen lin1 = (income_share-0.50)*D
	gen square1 = (income_share-0.50)*(income_share-0.50)*D
	gen cubic1 = (income_share-0.50)*(income_share-0.50)*(income_share-0.50)*D
	
	reg wife_educ_more D c.income_share c.square_term c.cubic_term lin1 square1 cubic1, vce(r)
	outreg2 using Q7ALE1.doc, replace
restore



//Robustness tests
//a) restricting sample
preserve
keep if noise_income_share>0&sex==2*educ_share<0.5
	
	* different size bins
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.025 //0.025
	forval i=1/39 {
		quietly replace share = ///
		`i'*0.025 if noise_income_share>`i'*0.025&noise_income_share<=(`i'+1)*0.025
	}
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) income_share=noise_income_share, by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples
	
	* estimate RD regression running variable = income_share 
	gen D=share>=0.5 // discontinuity at 50\% women is highest earner
	gen square_term=income_share*income_share // square term of running var 
	gen cubic_term=income_share*income_share*income_share // cubic term
	
	* allow for different functional form using 
	* (income_share - 0.50)*D and for square and cubic terms
	gen lin1 = (income_share-0.50)*D
	gen square1 = (income_share-0.50)*(income_share-0.50)*D
	gen cubic1 = (income_share-0.50)*(income_share-0.50)*(income_share-0.50)*D
	
	reg share_couples D c.income_share c.square_term c.cubic_term lin1 square1 cubic1, vce(r)
	outreg2 using Q7ALE2.doc, replace ctitle("Less-Educated Wives")
	
	restore
	
	preserve
keep if noise_income_share>0&sex==2*educ_share>0.5
	
	* different size bins
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.025 //0.025
	forval i=1/39 {
		quietly replace share = ///
		`i'*0.025 if noise_income_share>`i'*0.025&noise_income_share<=(`i'+1)*0.025
	}
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) income_share=noise_income_share, by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples
	
	* estimate RD regression running variable = income_share 
	gen D=share>=0.5 // discontinuity at 50\% women is highest earner
	gen square_term=income_share*income_share // square term of running var 
	gen cubic_term=income_share*income_share*income_share // cubic term
	
	* allow for different functional form using 
	* (income_share - 0.50)*D and for square and cubic terms
	gen lin1 = (income_share-0.50)*D
	gen square1 = (income_share-0.50)*(income_share-0.50)*D
	gen cubic1 = (income_share-0.50)*(income_share-0.50)*(income_share-0.50)*D
	
	reg share_couples D c.income_share c.square_term c.cubic_term lin1 square1 cubic1, vce(r)
	outreg2 using Q7ALE2.doc, append ctitle ("More-Educated Wives")
	
	restore
	
	
//b) controlling for wife earning more

preserve

gen wife_educ_more = educ_share >= 0.5

	* same general setup as in question 5 
	keep if noise_income_share>0&sex==2
	
	* different size bins
	gen share=.
	replace share=0 if noise_income_share>0&noise_income_share<=0.025 //0.025
	forval i=1/39 {
		quietly replace share = ///
		`i'*0.025 if noise_income_share>`i'*0.025&noise_income_share<=(`i'+1)*0.025
	}
	
	* collapse data at bin–year level and compute count of couples in each cell
	collapse (count) num_couples = age (mean) income_share=noise_income_share (mean) educ_share = educ_share (mean) wife_educ_more = wife_educ_more (mean) educ = educ, by(share year)
	egen total_couples= sum(num_couples), by(year)
	gen share_couples=num_couples/total_couples
	
	* estimate RD regression running variable = income_share 
	gen D=share>=0.5 // discontinuity at 50\% women is highest earner
	gen square_term=income_share*income_share // square term of running var 
	gen cubic_term=income_share*income_share*income_share // cubic term
	
	* allow for different functional form using 
	* (income_share - 0.50)*D and for square and cubic terms
	gen lin1 = (income_share-0.50)*D
	gen square1 = (income_share-0.50)*(income_share-0.50)*D
	gen cubic1 = (income_share-0.50)*(income_share-0.50)*(income_share-0.50)*D
	
 reg share_couples D c.income_share c.square_term c.cubic_term lin1 square1 cubic1 wife_educ_more, vce(r)
 outreg2 using Q7ALE2.doc, append ctitle ("Full Sample with Education Control")
	
restore




