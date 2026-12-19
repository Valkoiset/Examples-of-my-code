/* cap input rows for the captured run */
options obs=100;
/* sample Transactions table standing in for the course data library */
libname inlib '.';
data inlib.Transactions;
	length cid aid 8 product $3 fin_period period $6 status $1;
	input cid aid product $ fin_period $ period $ status $ due_installments;
	datalines;
1 11 ins 200801 200801 A 0
1 11 ins 200801 200802 A 1
1 11 ins 200801 200803 A 2
1 11 ins 200801 200804 B 3
2 21 ins 200802 200802 A 0
2 21 ins 200802 200803 A 0
2 21 ins 200802 200804 C 3
3 31 css 200803 200803 A 0
3 31 css 200803 200804 A 1
4 41 ins 200805 200805 A 0
4 41 ins 200805 200806 A 0
4 41 ins 200805 200807 B 4
;
run;
