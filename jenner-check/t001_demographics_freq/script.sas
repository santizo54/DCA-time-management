/* Stand-in for the survey sheets that DCA_LL.sas imports from Excel:
   a few inline rows with the same columns as LL_res (Age, Gender, Residence, Ethnicity, WHPW, q1-q9) */
data LL_res;
	length Gender $6 Residence $30 Ethnicity $12;
	input Subj Age Gender $ Residence & $30. Ethnicity $ WHPW q1-q9;
	datalines;
1 20 Female On-Campus  Hispanic 10 1 2 1 2 1 2 1 2 1
2 22 Male Off-Campus, With Family  Asian 20 2 1 2 1 2 1 2 1 2
3 19 Female Off-Campus, Independently  White 15 1 1 2 2 1 1 2 2 1
4 21 Male On-Campus  Hispanic 30 2 2 1 1 2 2 1 1 2
5 23 Female Off-Campus, With Family  Asian 5 1 2 2 1 1 2 2 1 1
6 20 Male Off-Campus, Independently  White 25 2 1 1 2 2 1 1 2 2
7 21 Female On-Campus  White 12 1 1 1 2 2 2 1 1 2
8 24 Male Off-Campus, With Family  Hispanic 18 2 2 2 1 1 1 2 2 1
;
run;

/* ---- from DCA_LL.sas, lines 71-74 ---- */
title "Frequency table of Demographics";
proc freq data = LL_res;
	tables Age Gender Residence Ethnicity WHPW;
run;

/* ---- from DCA_LL.sas: the per-group subsets (lines 141-146, 172-177, 203-208, 234-239, 265-270) ---- */
proc sql;
	create table LL_female as
	select *
	from LL_res
	where Gender='Female';
quit;

proc sql;
	create table LL_male as
	select *
	from LL_res
	where Gender='Male';
quit;

proc sql;
	create table LL_onC as
	select *
	from LL_res
	where Residence='On-Campus';
quit;

proc sql;
	create table LL_offF as
	select *
	from LL_res
	where Residence='Off-Campus, With Family';
quit;

proc sql;
	create table LL_offI as
	select *
	from LL_res
	where Residence='Off-Campus, Independently';
quit;
