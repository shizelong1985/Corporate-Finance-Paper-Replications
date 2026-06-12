/* Lemmon et al. (JF 2008) - Capital Structure Variables + Winsorization + GLM
   Adapted from: Lemmon et al. (JF 2008) 2020-09-11.sas
   Mock Compustat-style annual firm data substituted for WRDS compa.funda.
   Demonstrates: leverage ratio construction, winsorize macro, and
   variance decomposition via PROC GLM (firm/year/industry fixed effects). */

options obs=100;

/* --- Mock Compustat Annual Data (Compustat funda-style variables) --- */
data comp_extract;
  infile datalines dsd missover;
  input gvkey fyear fyr sich at dlc dltt prcc_f csho ceq ppent oibdp sale xrd intan;
  /* Compute leverage ratios, size, profitability, tangibility */
  if missing(at)=0 and at>0;
  /* Book leverage = (short-term + long-term debt) / assets */
  Book_Leverage = sum(dltt, dlc) / at;
  /* Market leverage uses market equity = price * shares */
  Mkt_equity    = prcc_f * csho;
  Mkt_Leverage  = sum(dltt, dlc) / (at - ceq + Mkt_equity);
  /* Tobin's Q proxy */
  Mkt_book      = (at - ceq + Mkt_equity) / at;
  /* Log firm size */
  Log_sales     = log(sale);
  /* Profitability = operating income / assets */
  Profitability = oibdp / at;
  /* Tangibility = PP&E / assets */
  Tangibility   = ppent / at;
  /* Intangibles ratio */
  intangible_assets = intan / at;
  /* 38-industry Fama-French classification (simplified) */
  if      1<=sich<=999  then ff38=1;
  else if 1000<=sich<=1499 then ff38=2;
  else if 1500<=sich<=1999 then ff38=3;
  else if 2000<=sich<=3999 then ff38=4;
  else if 4000<=sich<=4999 then ff38=5;
  else if 5000<=sich<=5999 then ff38=6;
  else                          ff38=7;
  if Book_Leverage>1 or Book_Leverage<0 then delete;
  if Mkt_Leverage>1  or Mkt_Leverage<0  then delete;
datalines;
1001,2000,12,2911,500.0,20.0,80.0,45.0,10.0,200.0,150.0,60.0,400.0,15.0,30.0
1001,2001,12,2911,550.0,22.0,90.0,48.0,10.5,210.0,160.0,65.0,420.0,18.0,32.0
1001,2002,12,2911,480.0,18.0,75.0,40.0,10.0,190.0,140.0,55.0,380.0,12.0,28.0
1002,2000,12,3711,1200.0,50.0,300.0,22.0,40.0,600.0,400.0,140.0,900.0,5.0,80.0
1002,2001,12,3711,1350.0,55.0,330.0,25.0,42.0,650.0,440.0,160.0,950.0,8.0,85.0
1002,2002,12,3711,1100.0,45.0,270.0,20.0,38.0,560.0,370.0,125.0,850.0,4.0,75.0
1003,2000,12,5411,800.0,30.0,150.0,18.0,50.0,350.0,200.0,90.0,700.0,2.0,45.0
1003,2001,12,5411,850.0,32.0,160.0,19.0,52.0,370.0,215.0,95.0,730.0,3.0,48.0
1003,2002,12,5411,780.0,28.0,145.0,17.0,48.0,340.0,195.0,88.0,680.0,2.0,43.0
1004,2000,12,7372,300.0,10.0,40.0,60.0,8.0,120.0,50.0,40.0,250.0,25.0,15.0
1004,2001,12,7372,350.0,12.0,50.0,65.0,8.5,140.0,60.0,48.0,280.0,30.0,18.0
1004,2002,12,7372,280.0,9.0,35.0,55.0,7.5,110.0,45.0,36.0,230.0,22.0,13.0
1005,2000,12,2836,600.0,25.0,120.0,35.0,20.0,280.0,180.0,80.0,500.0,40.0,60.0
1005,2001,12,2836,650.0,27.0,130.0,38.0,21.0,300.0,195.0,88.0,530.0,45.0,65.0
1005,2002,12,2836,580.0,23.0,110.0,32.0,19.0,265.0,170.0,75.0,480.0,38.0,57.0
;
run;

/* --- Winsorize macro (verbatim from Lemmon et al. script) --- */
%macro winsor(dsetin=, dsetout=, byvar=none, vars=, type=winsor, pctl=1 99);

%if &dsetout = %then %let dsetout = &dsetin;

%let varL=;
%let varH=;
%let xn=1;

%do %until ( %scan(&vars,&xn)= );
    %let token = %scan(&vars,&xn);
    %let varL = &varL &token.L;
    %let varH = &varH &token.H;
    %let xn=%EVAL(&xn + 1);
%end;

%let xn=%eval(&xn-1);

data xtemp;
    set &dsetin;
    run;

%if &byvar = none %then %do;

    data xtemp;
        set xtemp;
        xbyvar = 1;
        run;

    proc univariate data=xtemp noprint;
        by xbyvar;
        var &vars;
        output out=_winsor   pctlpts=&pctl
        pctlpre=&varL &varH;
        run;

    data &dsetout;
        if _n_=1 then set _winsor;
        set xtemp;

        array wlo  {&xn} &varL;
        array whi  {&xn} &varH;
        array wval {&xn};
        array val  {&xn} &vars;

        do xxi = 1 to &xn;
            wval(xxi) = val(xxi);
            %if &type = winsor %then %do;
                if val(xxi) < wlo(xxi) then wval(xxi) = wlo(xxi);
                if val(xxi) > whi(xxi) then wval(xxi) = whi(xxi);
            %end;
            %if &type = trim %then %do;
                if val(xxi) < wlo(xxi) then wval(xxi) = .;
                if val(xxi) > whi(xxi) then wval(xxi) = .;
            %end;
        end;

        drop xbyvar xxi &varL &varH;
        run;

%end;

%mend winsor;

/* Apply winsorize macro to financial variables */
%winsor(dsetin=comp_extract, dsetout=comp_extract_w, byvar=none,
        vars=Log_sales Mkt_book Profitability Tangibility,
        type=winsor, pctl=1 99);

/* Summary statistics */
proc means data=comp_extract_w n mean median std min max;
  var Book_Leverage Mkt_Leverage Mkt_book Profitability Tangibility Log_sales;
  title 'Lemmon et al. (JF 2008) - Capital Structure Summary Statistics';
run;

/* Variance decomposition: firm + year fixed effects (Lemmon et al. Table 2 approach) */
proc glm data=comp_extract_w;
  class gvkey fyear;
  model Book_Leverage = gvkey fyear / ss3 noint;
  title 'Book Leverage: firm (gvkey) and year (fyear) fixed effects';
run;
quit;

proc glm data=comp_extract_w;
  class gvkey fyear;
  model Mkt_Leverage = gvkey fyear / ss3 noint;
  title 'Market Leverage: firm and year fixed effects';
run;
quit;

/* Cross-sectional median by industry */
proc means data=comp_extract_w n median;
  class ff38;
  var book_leverage mkt_leverage tangibility;
  title 'Leverage medians by Fama-French industry group';
run;
