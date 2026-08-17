/* Adapted from EDA_Program3.sas (anaclarat/SAS_Macro) */
/* BIVAR_CONT_CONT macro: continuous vs continuous correlation analysis */

DATA CORR;
INPUT TEXT $160.;
DATALINES;
Null hypothesis: there is no association between variables.
1.Normal distribution for both variables for pearson
2.homoscedasticity assumes that data is equally distributed about the regression line.
3.Linear: 
Linear: pearson
Monotonically related (not normal): spearman kendall hoeffding 
;
RUN;

%MACRO BIVAR_CONT_CONT(DATA,VAR1,VAR2);

TITLE "BIVARIATE ANALYSIS OF &VAR1 AND &VAR2 FOR &DATA";

proc report data= CORR nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;TITLE2;

TITLE "CORRELATION OF &VAR1 AND &VAR2 FOR &DATA";
PROC CORR DATA = &DATA  PEARSON SPEARMAN  PLOTS= (SCATTER MATRIX(HISTOGRAM));
 VAR &VAR1 &VAR2;
RUN;

%MEND BIVAR_CONT_CONT;

DATA TEST;
SET SASHELP.CARS;RUN;

%BIVAR_CONT_CONT(TEST,MPG_Highway,Weight)
