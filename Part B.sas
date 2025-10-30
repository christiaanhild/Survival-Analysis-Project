proc import DATAFILE="/home/u64301567/Survival Analysis/data/modified_data.csv" 
	OUT=std 
	DBMS=CSV 
	REPLACE; 
	GETNAMES=YES; 
run;

/* Question 3 */
/* C: Not Frequently */
data std1;
set std;
if condom=1;
proc lifetest data=std1;
time time*cens(0);
strata type;
run;

/* C: Always */
data std1;
set std;
if condom=2;
proc lifetest data=std1;
time time*cens(0);
strata type;
run;


/* Question 5 */
/* (a) */
proc phreg data=std;
	model time*cens(0) = Z_chlamydia Z_both Z_condom Z_condom_chlamydia Z_condom_both / RL alpha=0.05 covb ties=breslow;
	test1: test Z_condom_chlamydia=Z_condom_both=0;
run;

proc phreg data=std;
	model time*cens(0) = Z_chlamydia Z_both Z_condom / RL alpha=0.05 ties=breslow;
run;