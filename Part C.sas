proc import DATAFILE="/home/u64301567/Survival Analysis/data/modified_data.csv" 
	OUT=std 
	DBMS=CSV 
	REPLACE; 
	GETNAMES=YES; 
run;

/* Question 1 */
proc lifereg data=std covout;
        model time*cens(0)= Z_chlamydia Z_both Z_condom /dist=exponential covb ;
run;
proc lifereg data=std covout;
        model time*cens(0)= Z_chlamydia Z_both Z_condom /dist=weibull covb ;
run;
proc lifereg data=std covout;
        model time*cens(0)= Z_chlamydia Z_both Z_condom /dist=llogistic covb ;
run;
proc lifereg data=std covout;
        model time*cens(0)= Z_chlamydia Z_both Z_condom /dist=lnormal covb ;
run;
proc lifereg data=std covout;
        model time*cens(0)= Z_chlamydia Z_both Z_condom /dist=gamma covb ;
run;