/* Institutional and Legal Context (Hedge Fund Activism) - Book Equity Computation
   Adapted from: Institutional and Legal Context in Natural Experiments- 2020-10-23.sas
   (Lemmon/Titman/Fama-French book equity variants used throughout the paper)
   Mock Compustat annual data substituted for WRDS compa.funda.
   Demonstrates three book-equity definitions and Tobin's Q, Leverage, ROA,
   and other firm-characteristic variables used in the paper's Table 1. */

options obs=100;

/* Mock Compustat Annual Data: variables from comp.funda used in the hedge fund paper */
data comp_extract;
  infile datalines dsd missover;
  input gvkey $ datadate :yymmdd10. fyear fyr sich
        SEQ CEQ PSTK AT LT PSTKRV PSTKL TXDITC DCVT MIB
        dlc dltt prcc_f csho ceq capx oibdp ppent xrd;

  /* === Book Equity (BE) — three standard definitions === */

  /* Daniel and Titman (JF, 2006) method */
  if missing(SEQ)=0  then she = SEQ;
  else if missing(CEQ)=0 and missing(PSTK)=0 then she = CEQ + PSTK;
  else if missing(AT)=0 and missing(LT)=0    then she = AT - LT;
  else she = .;

  if      missing(PSTKRV)=0 then BE0 = she - PSTKRV;
  else if missing(PSTKL)=0  then BE0 = she - PSTKL;
  else if missing(PSTK)=0   then BE0 = she - PSTK;
  else BE0 = .;

  /* Kayhan and Titman (2003) */
  if AT>0 and LT>0 then BE1 = AT - (LT + PSTKL) + TXDITC + DCVT;
  else BE1 = .;

  /* Fama and French (JF, 2008) */
  if missing(AT)=0 and missing(LT)=0 and missing(TXDITC)=0
     then BE_FF_Temp = (AT - LT) + TXDITC;
  else if missing(AT)=0 and missing(LT)=0
     then BE_FF_Temp = (AT - LT);
  else BE_FF_Temp = .;

  if      missing(PSTKL)=0  then BE_FF = BE_FF_Temp - PSTKL;
  else if missing(PSTKRV)=0 then BE_FF = BE_FF_Temp - PSTKRV;
  else if missing(PSTK)=0   then BE_FF = BE_FF_Temp - PSTK;
  else BE_FF = .;
  drop BE_FF_Temp;

  /* Calendar year from fiscal year-end month */
  if (1<=fyr<=5) then date_fyend = intnx('month', mdy(fyr,1,fyear+1), 0, 'end');
  else if (6<=fyr<=12) then date_fyend = intnx('month', mdy(fyr,1,fyear), 0, 'end');
  calyear = year(date_fyend);
  format datadate date_fyend date9.;

  /* === Table 1 firm characteristics === */
  TobinQ         = sum(at, -ceq, prcc_f*csho) / at;
  Lnsize         = log(at);
  Leverage       = sum(dltt, dlc) / at;
  CAPX_ratio     = capx / at;
  Intangibility  = 1 - (ppent / at);
  ROA            = oibdp / at;
  Lnmarketvalue  = log(abs(prcc_f) * csho);
  RD             = xrd / at;

  /* Exclude financial firms */
  if sich>5999 and sich<7000 then delete;
  if at<=0 then delete;

  keep gvkey datadate date_fyend calyear fyear fyr sich
       AT BE0 BE1 BE_FF TobinQ Lnsize Leverage CAPX_ratio
       Intangibility ROA Lnmarketvalue RD;
datalines;
100001,2000-12-31,2000,12,2911,450.0,200.0,50.0,500.0,280.0,48.0,45.0,12.0,0.0,5.0,20.0,80.0,45.0,10.0,150.0,60.0,20.0,15.0
100001,2001-12-31,2001,12,2911,480.0,215.0,55.0,540.0,295.0,52.0,48.0,14.0,0.0,5.0,22.0,90.0,48.0,10.5,160.0,65.0,22.0,18.0
100002,2000-12-31,2000,12,3711,1100.0,550.0,80.0,1250.0,620.0,75.0,72.0,40.0,5.0,15.0,50.0,300.0,22.0,40.0,400.0,140.0,5.0,.
100002,2001-12-31,2001,12,3711,1200.0,600.0,90.0,1380.0,680.0,85.0,80.0,45.0,6.0,16.0,55.0,330.0,25.0,42.0,440.0,160.0,8.0,.
100003,2000-12-31,2000,12,5411,700.0,320.0,25.0,790.0,440.0,22.0,20.0,18.0,0.0,10.0,30.0,150.0,18.0,50.0,200.0,90.0,2.0,.
100003,2001-12-31,2001,12,5411,760.0,340.0,27.0,855.0,475.0,24.0,22.0,20.0,0.0,11.0,32.0,160.0,19.0,52.0,215.0,95.0,3.0,.
100004,2000-12-31,2000,12,7372,280.0,140.0,8.0,310.0,160.0,7.0,6.0,10.0,2.0,2.0,10.0,40.0,60.0,8.0,50.0,40.0,25.0,.
100004,2001-12-31,2001,12,7372,320.0,160.0,9.0,360.0,180.0,8.0,7.0,12.0,2.0,2.0,12.0,50.0,65.0,8.5,60.0,48.0,30.0,.
100005,2000-12-31,2000,12,2836,560.0,260.0,18.0,620.0,340.0,16.0,15.0,22.0,0.0,3.0,25.0,120.0,35.0,20.0,180.0,80.0,40.0,.
100005,2001-12-31,2001,12,2836,610.0,285.0,20.0,680.0,370.0,18.0,17.0,25.0,0.0,3.0,27.0,130.0,38.0,21.0,195.0,88.0,45.0,.
;
run;

/* Summary statistics — Table 1 style */
proc means data=comp_extract n mean median std min max;
  var TobinQ Leverage ROA CAPX_ratio Intangibility RD;
  title 'Hedge Fund Activism Paper — Firm Characteristics (Table 1 style)';
run;

/* Compare three book-equity measures */
proc means data=comp_extract n mean median;
  var BE0 BE1 BE_FF;
  title 'Book Equity: three definitions (Daniel-Titman, Kayhan-Titman, Fama-French)';
run;

/* Time series: average leverage by year */
proc means data=comp_extract mean;
  class calyear;
  var Leverage TobinQ ROA;
  title 'Mean leverage, Tobin-Q, and ROA by fiscal year';
run;
