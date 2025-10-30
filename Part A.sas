proc import DATAFILE="/home/u64301567/Survival Analysis/data/modified_data.csv" 
	OUT=std 
	DBMS=CSV 
	REPLACE; 
	GETNAMES=YES; 
run;



/* Question 4 */
proc lifetest data=std;
	time time*cens(0);
	strata type;
run;


/* Question 5 */
/* (a) */
proc phreg data=std;
	model time*cens(0) = Z1 Z2 / RL alpha=0.05 covb ties=breslow;
run;
	
/* (b) */
proc phreg data=std;
	model time*cens(0) = Z1 Z2 X1 X2;
		X1 = Z1*log(time);
		X2 = Z2*log(time);
	test1: test X1=X2=0 / print;
run;