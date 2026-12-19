%let Type = css;
%let Type = ins;

/* creating vintage3 */
data vin;
	set inlib.Transactions;
		/* intck provides intervals between dates */
        /* calculate the difference between the current period and the initial one*/
		seniority=intck('month',input(fin_period,yymmn6.),input(period,yymmn6.)); 
		/* find those accounts, that have missed more than 3 installments*/
		vin3=(due_installments>=3);
	output;
		/* clarify what b and c means */
		if status in ('B','C') and period<='200812' then do;
			/* calculate the difference between the current period and the last possible one  */
			n_steps=intck('month',input(period,yymmn6.),input('200812',yymmn6.));
				do i=1 to n_steps;
					period=put(intnx('month',input(period,yymmn6.),1,'end'),yymmn6.);
					seniority=intck('month',input(fin_period,yymmn6.),input(period,yymmn6.));
					output;
				end;
		end;
	/*select only installments*/
	where product="&Type";
	/* drop these variables because they were just used for a loop */
	drop n_steps i; 
run;

/* presort */
proc sort data=vin;
	by cid aid;
run;

/* obtaining max vin3 per application. Meaning that customer has at least 1 occurence of vin3 */
proc means data=vin noprint;
	by cid aid;
	var vin3;
	output out=vin3_dict(drop= _FREQ_ _TYPE_) max()=vin3;
run;
