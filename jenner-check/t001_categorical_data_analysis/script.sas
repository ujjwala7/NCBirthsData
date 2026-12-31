DATA ncbirths;
infile datalines dlm='|' firstobs=2;
length mature $11 premie $9 marital $11
     lowbirthweight $11 gender $11 habit $11 whitemom $11;
INPUT fage mage mature$ weeks premie$ visits marital$ gained weight lowbirthweight$
gender$ habit$ whitemom$;
if premie= 'full term' then premie=0;
else premie=1;if premie= 0 then n_premie=0;
else if premie= 1 then n_premie=1;if lowbirthweight= 'not low' then lowbirthweight=0;
else if lowbirthweight='low' then lowbirthweight=1;if lowbirthweight= 0 then n_lbw=0;
else if lowbirthweight=1 then n_lbw=1;p_or_lbw = n_premie + n_lbw;
datalines;
fage|mage|mature|weeks|premie|visits|marital|gained|weight|lowbirthweight|gender|habit|whitemom
27|25|younger mom|38|full term|6|not married|42|2.7|not low|male|nonsmoker|white
23|17|younger mom|29|premie|16|married|41|2.57|not low|male|nonsmoker|white
30|33|younger mom|31|premie|7|not married|31|1.95|low|male|nonsmoker|not white
30|32|younger mom|37|full term|9|not married|11|3.74|not low|male|nonsmoker|white
38|30|younger mom|40|full term|17|not married|24|3.23|not low|male|nonsmoker|white
21|17|younger mom|33|premie|12|married|12|4.13|not low|female|nonsmoker|not white
26|19|younger mom|28|premie|5|not married|26|4.88|not low|female|smoker|not white
18|17|younger mom|35|premie|5|married|49|4.03|not low|female|smoker|not white
43|37|mature mom|28|premie|14|married|44|4.81|not low|male|smoker|white
30|21|younger mom|39|full term|15|not married|10|3.1|not low|male|smoker|not white
30|32|younger mom|41|full term|11|not married|27|3.46|not low|female|nonsmoker|white
30|17|younger mom|31|premie|3|not married|42|3.91|not low|male|smoker|not white
17|15|younger mom|36|premie|13|married|49|2.98|not low|male|smoker|not white
33|27|younger mom|29|premie|15|married|17|3.34|not low|male|nonsmoker|not white
21|20|younger mom|37|full term|3|married|39|2.71|not low|male|smoker|white
20|17|younger mom|30|premie|14|not married|35|3.83|not low|male|nonsmoker|not white
36|29|younger mom|32|premie|6|not married|21|2.07|low|female|nonsmoker|white
29|21|younger mom|30|premie|3|not married|46|4.01|not low|male|smoker|not white
30|20|younger mom|36|premie|13|married|44|3.53|not low|male|nonsmoker|not white
30|38|mature mom|36|premie|3|married|22|3.38|not low|female|smoker|white
42|37|mature mom|40|full term|14|not married|10|4.47|not low|male|nonsmoker|white
33|30|younger mom|31|premie|3|not married|46|3.34|not low|female|nonsmoker|white
30|27|younger mom|30|premie|13|married|30|3.19|not low|female|smoker|white
30|38|mature mom|30|premie|17|married|44|1.89|low|female|smoker|white
30|32|younger mom|28|premie|6|married|32|1.85|low|male|nonsmoker|white
26|23|younger mom|36|premie|13|not married|39|2.57|not low|female|nonsmoker|white
43|38|mature mom|38|full term|16|married|39|3.77|not low|male|nonsmoker|not white
30|39|mature mom|40|full term|8|married|35|4.2|not low|male|nonsmoker|not white
44|36|mature mom|40|full term|4|married|17|4.15|not low|female|nonsmoker|white
30|31|younger mom|40|full term|5|not married|25|4.39|not low|male|smoker|not white
39|31|younger mom|36|premie|11|married|33|4.81|not low|male|smoker|white
34|27|younger mom|29|premie|16|married|18|3.95|not low|female|nonsmoker|white
30|37|mature mom|32|premie|17|married|11|4.63|not low|female|smoker|white
30|36|mature mom|39|full term|15|not married|31|3.46|not low|male|smoker|not white
30|17|younger mom|33|premie|17|married|29|3.57|not low|female|smoker|white
30|18|younger mom|29|premie|4|married|22|2.65|not low|male|smoker|not white
29|27|younger mom|39|full term|11|married|49|3.25|not low|male|smoker|white
30|23|younger mom|40|full term|10|married|21|3.12|not low|male|smoker|white
33|25|younger mom|32|premie|4|married|12|3.79|not low|male|smoker|white
23|20|younger mom|38|full term|9|not married|33|3.21|not low|male|smoker|not white
40|40|mature mom|28|premie|9|not married|20|1.85|low|female|nonsmoker|not white
43|36|mature mom|36|premie|9|married|26|2.78|not low|male|nonsmoker|not white
30|26|younger mom|28|premie|11|not married|15|2.03|low|male|nonsmoker|not white
50|42|mature mom|37|full term|12|married|34|3.08|not low|male|nonsmoker|not white
29|29|younger mom|33|premie|13|married|7|4.88|not low|female|nonsmoker|not white
20|20|younger mom|34|premie|11|married|20|2.07|low|male|nonsmoker|not white
30|41|mature mom|34|premie|15|married|24|3.68|not low|female|nonsmoker|white
30|33|younger mom|38|full term|15|not married|36|4.39|not low|male|smoker|white
24|16|younger mom|39|full term|7|married|48|4.0|not low|male|nonsmoker|white
18|16|younger mom|29|premie|17|married|45|3.01|not low|male|nonsmoker|not white
23|23|younger mom|40|full term|5|married|35|2.74|not low|female|nonsmoker|not white
30|22|younger mom|39|full term|17|not married|29|3.9|not low|male|smoker|not white
30|39|mature mom|29|premie|13|not married|46|3.72|not low|female|nonsmoker|white
30|30|younger mom|32|premie|6|married|48|4.91|not low|female|smoker|not white
36|29|younger mom|40|full term|9|not married|10|2.84|not low|female|nonsmoker|not white
30|29|younger mom|32|premie|9|married|42|3.04|not low|male|nonsmoker|not white
28|26|younger mom|29|premie|10|not married|36|4.05|not low|female|nonsmoker|white
22|15|younger mom|34|premie|7|not married|27|2.77|not low|female|smoker|white
30|41|mature mom|33|premie|15|married|17|4.2|not low|male|smoker|not white
27|26|younger mom|34|premie|5|not married|32|5.0|not low|female|nonsmoker|not white
;
run;data ncbirths;
   set ncbirths;
   array char_vars{*} $ _character_;
   do i = 1 to dim(char_vars);
      if char_vars{i} = 'NA' then
      char_vars{i}=' ';
   end;
   drop i;
run;* There are premie babies that are not LBW ;
data premie_not_LBW;
set ncbirths;
where premie ne lowbirthweight;
run;* EDA;
PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Marital Status";
	vbar marital/ group=p_or_lbw groupdisplay=cluster;
RUN;PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Infant's Gender";
	vbar gender/ group=p_or_lbw groupdisplay=cluster;
RUN;PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Mom's Race";
	vbar whitemom/ group=p_or_lbw groupdisplay=cluster;
RUN;PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Smoking Habit";
	vbar habit/ group=p_or_lbw groupdisplay=cluster;
RUN;PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Mother's Age";
	vbox mage/ group=p_or_lbw groupdisplay=cluster;
RUN;PROC SGPlot DATA=ncbirths;
	TITLE "Premie or LBW: Number of Hospital Visits";
	vbox visits/ group=p_or_lbw groupdisplay=cluster;
RUN;* Cumulative Logit ;* Main Effects;* Simplest model with highest Chi-Sq score under best subset selection;
title "Cumulative logit: Best Model";
proc logistic data=ncbirths;
class p_or_lbw marital whitemom/param=ref;
model p_or_lbw = mage visits marital whitemom
/link=clogit aggregate scale=none lackfit;
output out=prb predprobs=I;
run;title "Main Effects Stepwise Selection";
proc logistic data=ncbirths;
class p_or_lbw marital habit whitemom gender/param=ref;
model p_or_lbw = mage visits marital gender habit whitemom
/link=clogit aggregate scale=none selection= stepwise lackfit;
output out=prb predprobs=I;
run;* Interaction effects - Do not seem to improve AIC;
title "Interaction effects: cumulative logit";
proc logistic data=ncbirths;
class p_or_lbw marital habit whitemom gender/param=ref;
effect V = collection(marital habit whitemom gender);
effect W = collection(mage visits);
model p_or_lbw = V | W
/link=clogit aggregate scale=none selection=backward lackfit;
output out=prb predprobs=I;
run;
