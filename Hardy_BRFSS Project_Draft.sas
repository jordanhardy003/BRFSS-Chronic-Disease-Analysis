/*BRFSS Project - Jordan Hardy*/


****************************************************
*omit any proc freq options not needed (norow, etc)*
*round pct to whole num								*
*descriptive stat num rounded to 2 dec				*
******************************************************;




libname BRFSS 'C:\Users\jorda\Downloads\Applications of Microcomputers to Data Analysis\BRFSS Data';

proc contents data = brfss.sasdata; /*check variable types*/
run;

Proc format;
value raceethfmt /*format race/ethnicity into 4 categ.*/
		1 = 'White and Non-Hispanic'
		2 = 'Black and Non-Hispanic'
		3, 4 = 'Other and Non-Hispanic'
		5 = 'Hispanic';
value diabeteynfmt /*format new binary diabetes variable for ok vs tx comparison*/
		1 = 'Yes'
		0 = 'No';
value statefmt
		40 = 'Oklahoma'
		48 = 'Texas';	
run;


/*recode variables with dont know, not sure, no response to missing value*/
data brfssoktx;
set brfss.sasdata;
if _ageg5yr = 14 then _ageg5yr = .;
if _racegr3 = 9 then _racegr3 = .;
if income3 = 77 or income3 = 99 then income3 = .;
if _rfbing6 = 9 then _rfbing6 = .;
if diabete4 in (7,9) then diabete4 = .; /*recode selected health condition*/
if exerany2 in (7,9) then exerany2 = .; /*recode selected health behavior*/
run;

data brfssoktx;
set brfssoktx;
if _bmi5cat = 9 then _bmi5cat = .; /*recode BMI category missing values*/
run;


/*create new age group variable (4 categ.)*/
data brfssoktx;
set brfssoktx;
length agegrp $12; /*extend variable length so '70 and older' shows full title*/
if _ageg5yr in (1, 2) then agegrp = '18 - 29';
else if _ageg5yr in (3, 4, 5, 6) then agegrp = '30 - 49';
else if _ageg5yr in (7, 8, 9, 10) then agegrp = '50 - 69';
else if _ageg5yr in (11, 12, 13) then agegrp = '70 and older';
run;


/*create new variable to split income into 3 categ.*/
data brfssoktx;
set brfssoktx;
length incgrp $19;
if income3 in (1, 2, 3, 4) then incgrp = '<$25,000';
else if income3 in (5, 6) then incgrp = '$25,000 to <$50,000';
else if income3 in (7, 8, 9, 10, 11) then incgrp = '$50,000 and greater';
run;


/*calculate BMI and round to 2 dec - _BMI5 has implied 2 dec*/
data brfssoktx;
set brfssoktx;
if _bmi5 = 99999 then _bmi5 = .;
_bmi5 = round(_bmi5/100, 0.01);
format _bmi5 6.2;
run;




/*Comparison between states*/

/*compare catergorical variables for OK vs TX*/
proc freq data = brfssoktx;
table _state*(agegrp sexvar incgrp _racegr3 _bmi5cat _rfbing6 diabete4 exerany2)/chisq nocol nopercent;
run;


/*remember ok state code: 40 and tx state code: 48*/


/*Comparison 1: Does the distribution of age groups differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*agegrp/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Age Group';
response = left(vvalue(agegrp));
if agegrp = ' ' then sort = 99;
drop agegrp;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 1 results to dataset for combined table*/
run;


/*Comparison 2: Does the distribution of the sex of respondents differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*sexvar/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Sex';
response = left(vvalue(sexvar));
if sexvar = ' ' then sort = 99;
drop sexvar;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 2 results to dataset for combined table*/
run;


/*Comparison 3: Does the distribution of income differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*incgrp/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Income Group';
response = left(vvalue(incgrp));
if incgrp = ' ' then sort = 99;
drop incgrp;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 3 results to dataset for combined table*/
run;


/*Comparison 4: Does the distibution of race and ethnicity of respondents differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*_racegr3/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt. _racegr3 raceethfmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Race and Ethnicity';
response = left(vvalue(_racegr3));
if _racegr3 = ' ' then sort = 99;
drop _racegr3;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 4 results to dataset for combined table*/
run;


/*Comparison 5: Does the distribution of BMI categories differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*_bmi5cat/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'BMI Category';
response = left(vvalue(_bmi5cat));
if _bmi5cat = ' ' then sort = 99;
drop _bmi5cat;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 5 results to dataset for combined table*/
run;


/*Comparison 6: Does the percentage of binge drinkers differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*_rfbing6/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Binge Drinking';
response = left(vvalue(_rfbing6));
if _rfbing6 = ' ' then sort = 99;
drop _rfbing6;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 6 results to dataset for combined table*/
run;


/*Comparison 7: Does the distribution of physical activity differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*exerany2/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Physical Activity';
response = left(vvalue(exerany2));
if ecerany2 = ' ' then sort = 99;
drop exerany2;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 7 results to dataset for combined table*/
run;


/*create binary diabetes variable*/
data brfssoktx;
set brfssoktx;
if diabete4 = 1 then diabeteyn = 1;
else if diabete4 = 3 then diabeteyn = 0;
run;

/*Comparison 8: Does the percentage of individuals with diabetes differ between OK and TX?*/
proc freq data = brfssoktx;
tables _state*diabeteyn/chisq nocol nopercent sparse outpct out = freqs missing;
output out = chis chisq;
format _state statefmt. diabeteyn diabeteynfmt.;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor = 'Diabetes';
response = left(vvalue(diabeteyn));
if diabeteyn = ' ' then sort = 99;
drop diabeteyn;
run;

proc sort data = freqs; /*sort data for combined table*/
by sort;
run;

data freqs; /*add chisq p value to table dataset*/
merge freqs
chis (keep = p_pchi);
run;

proc append data = freqs base = factors_bystate force; /*add comparison 8 results to dataset for combined table*/
run;


/*Comparison 9: Does the mean BMI differ between OK and TX?*/
proc means data = brfssoktx mean median p25 p75 std min max maxdec = 2 nway;
class _state;
var _bmi5;
output out = stats
mean = mean
median = median
p25 = p25
p75 = p75
std = std;
run;

proc ttest data = brfssoktx; /*test diff in mean bmi between states*/
class _state;
var _bmi5;
ods output ttests = ttest;
run;

data stats; /*combine means and ttest data*/
length factor $100;
merge stats
ttest (where = (variances = 'Unequal'));
factor = 'BMI (kg/m2)';
run;




/*create combined data table (categorical var)*/
proc sort data = factors_bystate; /*sort categorical reuslts*/
by sort;
run;

ods rtf file = 'C:\Users\jorda\Downloads\Applications of Microcomputers to Data Analysis\BRFSS Data\Categorical Factors among Class with p value.rtf' /*create rtf file to save in brfss folder*/
bodytitle style = analysis;
title 'Summary of demographic, clinical, and behavioral characteristics for respondents to the 2024 Behavioral Risk Factor Surveillance System (BRFSS) Survey from Oklahoma and Texas';
proc report data = factors_bystate missing;
column factor response _state, (count pct_row) p_pchi;
define factor / group ' ' order = data; /*group responses by characteristic*/
define response / group ' ' order = data;
define _state / across ' ' format = statefmt.; /*separate by state*/
define count / analysis 'Count';
define pct_row / analysis 'Percent' format = 5.0;
define p_pchi / analysis 'P Value' format = pvalue6.4;
run;
ods rtf close;


/*create data table (continuous var)*/
ods rtf file = 'C:\Users\jorda\Downloads\Applications of Microcomputers to Data Analysis\BRFSS Data\Continuous Factors among Class with p value.rtf' /*create rtf file to save in brfss folder*/
bodytitle style = analysis;
title 'Summary of demographic, clinical, and behavioral characteristics for respondents to the 2024 Behavioral Risk Factor Surveillance System (BRFSS) Survey from Oklahoma and Texas';
proc report data = stats; /*create combined table*/
column factor _state, (mean median p25 p75 std) probt; /*organize columns by state*/
define factor / group 'Factor';
define _state / across ' ' format = statefmt.;
define median / analysis 'Median' format = 6.2;
define p25 / analysis 'P25' format = 6.2;
define p75 / analysis 'P75' format = 6.2;
define mean / analysis 'Mean' format = 6.2;
define std / analysis 'STD' format = 6.2;
define probt / analysis 'P Value' format = pvalue6.4;
run;
ods rtf close;




/*prevalence of diabetes in OK*/


/*prevalence of diabetes in TX*/



















