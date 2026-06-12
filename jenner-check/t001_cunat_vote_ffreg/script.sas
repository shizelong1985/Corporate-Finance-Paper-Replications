/* Cunat et al. (JF 2012) - Shareholder Vote Regression Analysis
   Adapted from: Cunat et al (JF 2012) 2020-11-05.sas
   Local data substituted for WRDS CRSP + ISS voting data.
   Analysis: vote-for ratio computation, FF-3+MOM factor regression,
   abnormal return (alpha) estimation, and vote-window dummies.      */

options obs=100;

/* --- Sample ISS voting + CRSP return data (mock of merged dataset) --- */
data data3;
  infile datalines dsd missover;
  input ticker $ meetingdate :date9. voteresult $ votedfor votedagainst
        voterequirement ret rf MKTRF SMB HML UMD;
  for = votedfor / sum(votedfor, votedagainst);
  if voteresult='Pass' then pass=1; else pass=0;
  date_2month = intnx("month", meetingdate, -2);
  date200     = intnx("day",   date_2month,  200);
  ExRet = sum(ret, -rf);
  format meetingdate date_2month date200 date9.;
datalines;
AAPL,15MAR2010,Pass,6500,3500,0.5,0.042,-0.002,0.038,0.012,-0.005,0.015
AAPL,15MAR2010,Pass,6500,3500,0.5,0.031,-0.002,0.025,0.008,-0.003,0.012
AAPL,15MAR2010,Pass,6500,3500,0.5,0.018,-0.001,0.015,0.005,-0.002,0.009
MSFT,20APR2010,Pass,7200,2800,0.5,0.028,-0.001,0.022,0.007,-0.004,0.011
MSFT,20APR2010,Pass,7200,2800,0.5,0.035,-0.001,0.029,0.009,-0.005,0.014
MSFT,20APR2010,Pass,7200,2800,0.5,0.021,-0.002,0.017,0.006,-0.002,0.008
IBM,10MAY2010,Fail,4800,5200,0.5,0.015,-0.001,0.012,0.004,-0.001,0.007
IBM,10MAY2010,Fail,4800,5200,0.5,0.022,-0.001,0.018,0.005,-0.003,0.010
IBM,10MAY2010,Fail,4800,5200,0.5,0.009,-0.001,0.007,0.002,-0.001,0.005
GE,05JUN2010,Pass,5100,4900,0.5,0.033,-0.002,0.027,0.010,-0.004,0.013
GE,05JUN2010,Pass,5100,4900,0.5,0.044,-0.002,0.038,0.013,-0.006,0.017
GE,05JUN2010,Pass,5100,4900,0.5,0.019,-0.001,0.015,0.005,-0.002,0.008
WMT,15JUL2010,Fail,4950,5050,0.5,0.011,-0.001,0.009,0.003,-0.001,0.005
WMT,15JUL2010,Fail,4950,5050,0.5,0.025,-0.001,0.020,0.007,-0.002,0.009
WMT,15JUL2010,Fail,4950,5050,0.5,0.038,-0.002,0.032,0.011,-0.005,0.014
;
run;

/* Step 2.1 - FF-3+MOM regression coefficients per firm per meeting date */
proc sort data=data3; by ticker meetingdate; run;

proc reg data=data3 noprint tableout outest=Coeff;
  by ticker meetingdate;
  model ExRet = MKTRF SMB HML UMD;
quit;

data Coeff;
  set Coeff;
  where _Type_ in ('PARMS');
  keep ticker meetingdate _Type_ MKTRF SMB HML UMD;
  if missing(ticker)=0;
  if _Type_='PARMS';
  rename mktrf=beta1;
  rename smb=beta2;
  rename hml=beta3;
  rename umd=beta4;
run;

/* Step 2.2 - Merge coefficients, estimate expected and abnormal returns */
data data4;
  set data3;
  if meetingdate=meetingdate; /* keep all obs for demo */
run;

proc sql;
  create table data5 as
  select distinct a.*, b.beta1, b.beta2, b.beta3, b.beta4
  from data4 as a left join Coeff as b
  on a.ticker=b.ticker and a.meetingdate=b.meetingdate;
quit;

data data5;
  set data5;
  expected_ret = sum(MKTRF*beta1, SMB*beta2, HML*beta3, UMD*beta4);
  alpha1 = sum(ret, -expected_ret);
  year   = year(meetingdate);
  /* Vote-window dummies (5%, 10%, 2%, 1% bands around 50%) */
  if for>=0.45 and for<=0.55 then five=1; else five=0;
  if for>=0.40 and for<=0.60 then ten=1;  else ten=0;
  if for>=0.48 and for<=0.52 then two=1;  else two=0;
  if for>=0.49 and for<=0.51 then one=1;  else one=0;
run;

/* Summary: average alpha by pass/fail status */
proc means data=data5 n mean std min max;
  class pass;
  var for alpha1 expected_ret;
  title 'Vote-for ratio and abnormal return by pass/fail status';
run;

proc print data=data5(obs=10);
  var ticker meetingdate voteresult for pass five alpha1;
  title 'Sample observations: Cunat et al. vote-level data';
run;
