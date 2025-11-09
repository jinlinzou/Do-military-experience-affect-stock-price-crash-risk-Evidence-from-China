
global var1  Lev Mbratio  Tang Itang Yturnover Sigma Ret Size Age roe 
 *==========================================================================
*                     Descriptive statistics
*==========================================================================
sum2docx NCSKEW DUVOL Army $var1 using Descriptive.docx,replace stats(N mean(%9.2f) sd min(%9.2f) median(%9.2f) max(%9.2f)) title(Decriptive statistics)	

 *==========================================================================
*                    Baseline regression 
*==========================================================================
reghdfe NCSKEW Army ,absorb(Industry id)  vce(cluster id) 
est store a1
reghdfe NCSKEW Army $var1 ,absorb(Industry id) vce(cluster id) 
est store a2
reghdfe DUVOL Army ,absorb(Industry id)  vce(cluster id) 
est store a3
reghdfe DUVOL Army $var1 ,absorb(Industry id) vce(cluster id) 
est store a4
outreg2 [a1 a2 a3 a4] using Base.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)

reghdfe NCSKEW Army1 ,absorb(Industry id)  vce(cluster id) 
est store b1
reghdfe NCSKEW Army2 ,absorb(Industry id)  vce(cluster id) 
est store b2
reghdfe NCSKEW Army1 $var1 ,absorb(Industry id) vce(cluster id) 
est store b3
reghdfe NCSKEW Army2 $var1 ,absorb(Industry id) vce(cluster id) 
est store b4
outreg2 [b1 b2 b3 b4] using Base1.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)


reghdfe DUVOL Army1 ,absorb(Industry id)  vce(cluster id) 
est store b1
reghdfe DUVOL Army2 ,absorb(Industry id)  vce(cluster id) 
est store b2
reghdfe DUVOL Army1 $var1 ,absorb(Industry id) vce(cluster id) 
est store b3
reghdfe DUVOL Army2 $var1 ,absorb(Industry id) vce(cluster id) 
est store b4
outreg2 [b1 b2 b3 b4] using Base2.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)


***Bartik***
bysort city Industry: egen Army_jz = mean(Army)  

reghdfe   Army   Army_jz $var1, a(id year) vce(cluster id)
est store a1
ivreghdfe NCSKEW  $var1 ( Army = Army_jz ), absorb(id year) vce(cluster id) first savefirst savefprefix(f)
est store a2
 outreg2 [a1 a2] using iv1.rtf,replace  bdec(4) tstat tdec(4) r2 addtext(Firm FE,YES,Year FE,YES)
 
reghdfe   Army   Army_jz $var1, a(id year) vce(cluster id)
est store a1
ivreghdfe DUVOL  $var1 ( Army = Army_jz ), absorb(id year) vce(cluster id) first savefirst savefprefix(f)
est store a2
 outreg2 [a1 a2] using iv3.rtf,replace  bdec(4) tstat tdec(4) r2 addtext(Firm FE,YES,Year FE,YES)
 

 

 *==========================================================================
*                    mechanism analysis
*==========================================================================
*IC*
reghdfe IC Army $var1 ,absorb(Industry id) vce(cluster id)
est store d1
*FC*
reghdfe FC Army $var1 ,absorb(Industry id) vce(cluster id)
est store d2
*Rep1*
reghdfe Rep1 Army $var1 ,absorb(Industry id) vce(cluster id)
est store d3
outreg2 [d1 d2 d3] using mechanism analysis.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)  drop(i.year) noni


 *==========================================================================
*                      Heterogeneity analysis
*==========================================================================
*GKJ Heterogeneity*
reghdfe NCSKEW Army  $var1 if GKJ==1 ,absorb(Industry id) vce(cluster id)
est store d1
reghdfe NCSKEW Army  $var1 if GKJ==0 ,absorb(Industry id) vce(cluster id)
est store d2
reghdfe DUVOL Army  $var1 if GKJ==1 ,absorb(Industry id) vce(cluster id)
est store d3
reghdfe DUVOL Army  $var1 if GKJ==0 ,absorb(Industry id) vce(cluster id)
est store d4
outreg2 [d1 d2 d3 d4] using GKJ.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)  drop(i.year) noni 

*TobinQ* 
reghdfe NCSKEW Army  $var1 if highQ==1 ,absorb(Industry id) vce(cluster id)
est store d1
reghdfe NCSKEW Army  $var1 if highQ==0 ,absorb(Industry id) vce(cluster id)
est store d2
reghdfe DUVOL Army  $var1 if highQ==1 ,absorb(Industry id) vce(cluster id)
est store d3
reghdfe DUVOL Army  $var1 if highQ==0 ,absorb(Industry id) vce(cluster id)
est store d4
outreg2 [d1 d2 d3 d4] using TobinQ.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)  drop(i.year) noni 

*Law*
* market
summarize Law, meanonly          // r(mean) 
generate byte highLaw = Law > r(mean)

reghdfe NCSKEW Army  $var1 if highLaw ==1 ,absorb(Industry id) vce(cluster id)
est store d1
reghdfe NCSKEW Army  $var1 if highLaw ==0 ,absorb(Industry id) vce(cluster id)
est store d2
reghdfe DUVOL Army  $var1 if highLaw ==1 ,absorb(Industry id) vce(cluster id)
est store d3
reghdfe DUVOL Army  $var1 if highLaw ==0 ,absorb(Industry id) vce(cluster id)
est store d4
outreg2 [d1 d2 d3 d4] using market.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)  drop(i.year) noni 


 *==========================================================================
*                    Robustness Test
*==========================================================================

*Additional controls*
reghdfe NCSKEW Army Lev Mbratio  Tang Itang Yturnover Sigma Ret Size Age  roe Top1 Divi ,absorb(Industry id) vce(cluster id) 
est store m3
reghdfe DUVOL Army Lev Mbratio  Tang Itang Yturnover Sigma Ret Size Age  roe Top1 Divi ,absorb(Industry id) vce(cluster id) 
est store m4
outreg2 [m1 m2 m3 m4] using Additional controls.doc,replace tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)  drop(i.year) noni 



*=================================================
*                  PSM
*=================================================

//PSM//
xtset id year

set seed 1001

bysort year (Army): egen rank = rank(Army)   
bysort year: egen total = count(Army)
gen quartile = ceil(rank / (total/4))                

gen Armytreat = (quartile == 1)

gen tmp = runiform()

sort tmp
* 1:4
psmatch2 Armytreat $var1, neighbor(4) common caliper(0.05) ties ate gen(_weight)
xtreg NCSKEW Army $var1 i.year if _weight!=., fe cluster(id)
est store c1
* 1:4
psmatch2 Armytreat $var1, out(DUVOL) ate neighbor(4) common caliper(0.05) ties
xtreg DUVOL Army $var1 i.year if _weight!=., fe cluster(id)
est store c2
outreg2 [c1 c2]  using "PSM-DID.doc", replace drop(i.year) tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)


* 
xtset id year
set seed 1001

* 
bysort year: egen rnk = rank(Army)        
bysort year: gen  total = _N

gen quartile = ceil(rnk / (total/4))
replace quartile = 4 if quartile>4        
gen Armytreat = (quartile==1)

* 
psmatch2 Armytreat $var1, neighbor(4) common caliper(0.05) ties out(NCSKEW)
xtreg NCSKEW Army $var1 i.year, fe cluster(id)
est store c1

psmatch2 Armytreat $var1, neighbor(4) common caliper(0.05) ties out(DUVOL)
xtreg DUVOL Army $var1 i.year, fe cluster(id)
est store c2

* 
outreg2 [c1 c2]  using "PSM-DID.doc", replace drop(i.year) tstat bdec(3) tdec(3) addtext(Industry FE,Yes,Firm FE,Yes)

