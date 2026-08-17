/* Adapted from EDA_Program3.sas (anaclarat/SAS_Macro) */
/* BIVAR_CAT_CAT macro: categorical vs categorical bivariate analysis */

DATA CHI;
INPUT TEXT $140.;
DATALINES;
Chi - square (Road Map and Assumptions):
If condition of chi-square are satisfied and p-value is less than significant level (5%) reject null hypothesis: 
There is a relationship between variables at the defined significant level.

Null hypothesis: Variables are independents.

1. N, the total frequency, should be reasonably large (greater than 50)
2. The sample observations should be independent. No individual item should be included twice or more in the sample
3. No expected frequencies should be small. Preferably each expected frequency should be larger than 10 but in any case not less than 5.
;
RUN;

%MACRO BIVAR_CAT_CAT(DATA,VAR1,VAR2,ALPHA=);
%IF %SUPERQ(ALPHA) NE %STR() %THEN %LET ALPHA= &ALPHA; %ELSE %LET ALPHA = 0.05;

TITLE J=L "BIVARIATE ANALYSIS OF &VAR1 AND &VAR2 FOR &DATA"; *J=L JUSTIFY LEFT;

proc report data= CHI nowindows noheader nocenter
  style(column) = { background = NONE };
RUN;


PROC SORT DATA=&DATA;
BY &VAR1 &VAR2;
PROC FREQ DATA = &DATA /*ORDER = FREQ*/;
TABLES &VAR1*&VAR2 / PLOTS = (FREQPLOT MOSAICPLOT) CHISQ ALPHA= &ALPHA;
RUN;
TITLE;
TITLE2;
FOOTNOTE1;
%MEND BIVAR_CAT_CAT;

DATA TEST;
SET SASHELP.CARS;RUN;

%BIVAR_CAT_CAT(TEST,TYPE,ORIGIN,ALPHA=0.01)
