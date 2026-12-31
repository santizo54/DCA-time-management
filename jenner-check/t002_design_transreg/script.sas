/* ---- from DCA_LL.sas, lines 76-98: the choice design ---- */
data LL_des;
input Set Ratio Leisure Labor;
cards;
1 1 2 1
1 3 4 2
2 3 2 3
2 1 1 2
3 2 1 3
3 1 3 2
4 3 4 1
4 2 1 2
5 1 2 2
5 2 3 1
6 3 1 1
6 2 3 1
7 3 3 2
7 1 4 3
8 2 4 2
8 3 1 3
9 2 2 1
9 1 3 3
;
run;

/* ---- from DCA_LL.sas, lines 101-113: labels for the design levels ---- */
proc format;
	value Ratio	1 = '75% / 25%'
				2 = '50% / 50%'
				3 = '25% / 75%';
	value Leisure	1 = 'Social Media and TV'
					2 = 'Gaming'
					3 = 'Art'
					4 = 'Outdoor Activities';
	value Labor	1 = 'School'
				2 = 'School AND work'
				3 = 'Work';
run;

/* Stand-in for the dataset that %mktmerge builds in DCA_LL.sas (design rows merged with each
   respondent's answers): 4 respondents x 9 choice sets x 2 alternatives, c=1 on the chosen row */
data LL_res2;
	length Gender $6;
	set LL_des;
	by Set notsorted;
	retain Alt 0;
	if first.Set then Alt = 0;
	Alt + 1;
	do Subj = 1 to 4;
		if mod(Subj, 2) = 1 then Gender = 'Female'; else Gender = 'Male';
		if Alt = 1 + mod(Subj + Set, 2) then c = 1; else c = 2;
		output;
	end;
	drop Alt;
run;

/* ---- from DCA_LL.sas, lines 120-124 ---- */
proc transreg design=5000 data=LL_res2 nozeroconstant norestoremissing;
	model class(Ratio Leisure Labor/ zero=none order=formatted) /lprefix=0;output
	out=LL_coded(drop=_type_ _name_ intercept);
	id subj gender set c;
run;
