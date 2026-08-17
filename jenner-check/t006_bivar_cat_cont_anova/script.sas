/* Adapted from EDA_Program3.sas (anaclarat/SAS_Macro) */
/* BIVAR_CAT_CONT macro (full, unmodified %IF/%ELSE branching), called with a
   5-level CLASS variable to naturally exercise the ANOVA (>2-level) branch */

DATA TEST_ANOVA;
INPUT @1 TEXT $CHAR125.;
INFILE DATALINES TRUNCOVER;
DATALINES;
One-way ANOVA Assumptions 
In order to run a one-way ANOVA the following assumptions must be met:
                                                                                                                         
1.The response of interest is continuous and normally distributed for each treatment group:
	Normality test: PROC UNIVARIATE NORMAL and QQPlot for each group.
2.Treatment groups are independent of one another. Experimental units only receive one treatment,and they do not overlap.
3.There are no major outliers.
4.A check for unequal variances will help determine which version of a one-way ANOVA is most appropriate 
(Levene's test, Null hypothesis: variances are equal between groups):
     A .If variances are equal, then the assumptions of a standard one-way ANOVA are met.
     B. If variances are unequal, then a Welch's one-way ANOVA is appropriate.
;

DATA TESTT;
INPUT @1 TEXT $CHAR125.;
INFILE DATALINES TRUNCOVER;
DATALINES;
Null hypothesis: There is no difference in means
Assumptions:
1.Sample distribution must be normal:
e.g:Shapiro (null hypothesis: sample has a normal distribution)
CLT :
    a.If it looks normal and each group have more than 30 observations 
    b.If moderately skewed, each group must have more than 100 observations 
2.Groups are independent of one another. 
3.There are no major outliers.
4.A check for unequal variances will help determine which version of an independent samples t-test is most appropriate: 
(e.g:Levene's test, null hypothesis: equal variances) 
    a.If variances are equal, then a pooled t-test is appropriate
    b.If variances are unequal, then a Satterthwaite (also known as Welch's) t-test is appropriate
;
RUN;

DATA LEVENE;
INPUT @1 TEXT $CHAR125. ;
INFILE DATALINES TRUNCOVER;
DATALINES;
Null hypothesis: equal variances 
   a.If variances are equal, then a pooled t-test is appropriate
   b.If variances are unequal, then a Satterthwaite (also known as Welch's) t-test is appropriate
;
RUN;

DATA SHAPIRO;
INPUT @1 TEXT $CHAR140.;
INFILE DATALINES TRUNCOVER;
DATALINES;
Null hypothesis: sample has a normal distribution
CLT :
    a.If it looks normal and each group have more than 30 observations 
    b.If moderately skewed, each group must have more than 100 observations
	*rule of thumb: If skewness is between -1 and -0.5 or between 0.5 and 1, the distribution is moderately skewed.
	*if the sample size is over 2000, the Kolmgorov test should be used. If the sample size is less than 2000, the Shapiro test is better.
;
RUN;

DATA TESTT1;
INPUT TEXT $160.;
DATALINES;
 "Null hypothesis: There is no difference in means"
;
RUN;

%MACRO BIVAR_CAT_CONT(DATA ,CLASS , VAR, ALPHA= );

%IF %SUPERQ(ALPHA) NE %STR() %THEN %LET ALPHA= &ALPHA; %ELSE %LET ALPHA = 0.05;

TITLE "BIVARIATE ANALYSIS OF &CLASS. AND &VAR. FOR &DATA";

PROC SORT DATA = &DATA;
BY &CLASS; RUN;

%LET N = %SYSFUNC(COUNTW(&VAR));
%DO I = 1 %TO &N;
	%LET X = %SCAN(&VAR,&I);
	PROC MEANS DATA = &DATA. N NMISS MIN Q1 MEDIAN MEAN Q3 MAX QRANGE CV CLM MAXDEC=2 ALPHA = &ALPHA ;
	TITLE2 " RELATION BETWEEN &X. AND &CLASS.";
	CLASS &CLASS. ;
	VAR &X.;
	OUTPUT OUT= OUT_&CLASS._&X. MIN =   MEAN=  STD = MAX = /AUTONAME ;
	RUN;
%END;

TITLE;TITLE2; RUN;

PROC SGPLOT DATA=&DATA;
VBOX &VAR/ GROUP = &CLASS DATASKIN=pressed;
 	STYLEATTRS 
	BACKCOLOR=snow 
    WALLCOLOR=WhiteSmoke
	AXISEXTENT= DATA ;
RUN;

PROC SGPLOT DATA=&DATA;
HISTOGRAM &VAR /DATASKIN=PRESSED 
				FILLATTRS=(COLOR=Plum);
RUN;

PROC SQL NOPRINT;
SELECT COUNT(DISTINCT &CLASS.) INTO: LEVELS
FROM &DATA.
QUIT;

*CONDUCT T-TEST IF CAT HAS 2 LEVELS; 
%IF &LEVELS. EQ 2 %THEN %DO;
TITLE "T-test - Road map:";
PROC REPORT DATA = TESTT NOWINDOWS NOHEADER NOCENTER
  STYLE(COLUMN) = { BACKGROUND= NONE }; RUN;
TITLE1;

TITLE "THIS IS FOR NORMALITY CHECK OF &VAR. AND &CLASS";

proc report data= SHAPIRO nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;TITLE2;

PROC UNIVARIATE DATA=&DATA NORMAL ALPHA=&ALPHA;
VAR &VAR;
QQPLOT / NORMAL(MU=EST SIGMA=EST) SQUARE ;
BY &CLASS;
RUN;

TITLE "THIS IS FOR VARIANCE CHECK OF &VAR. AND &CLASS";
TITLE2 "Levene's test";

proc report data= LEVENE nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;TITLE2;

PROC GLM data=&DATA ALPHA=&ALPHA;
CLASS &CLASS;
MODEL &VAR = &CLASS;
MEANS &CLASS / hovtest=levene(type=abs) WELCH ALPHA=&ALPHA;
RUN;
QUIT;

TITLE "THIS IS FOR TTEST OF &VAR. AND &CLASS";
TITLE2 "Levene's test";
proc report data= TESTT1 nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;

PROC TTEST DATA = &DATA;
VAR &VAR;
CLASS &CLASS;
RUN;
%END;

%ELSE %DO;*CONDUCT ANOVA IF CAT HAS MORE THAN 2 LEVELS;
TITLE "Anova - Roadmap";
PROC REPORT DATA = TEST_ANOVA NOWINDOWS NOHEADER NOCENTER
  STYLE(COLUMN) = { BACKGROUND= NONE }; RUN;
TITLE1;

TITLE "THIS IS FOR NORMALITY CHECK OF &VAR. AND &CLASS";

proc report data= SHAPIRO nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;TITLE2;

PROC UNIVARIATE DATA=&DATA NORMAL ALPHA=&ALPHA;
VAR &VAR;
QQPLOT / NORMAL(MU=EST SIGMA=EST) SQUARE ;
BY &CLASS;
RUN;

TITLE "THIS IS FOR ANOVA AND VARIANCE CHECK OF &VAR. AND &CLASS";
TITLE2 "Levene's test";

proc report data= LEVENE nowindows noheader nocenter
  style(column) = { background = NONE }; RUN;
TITLE1;TITLE2;

PROC GLM data=&DATA ALPHA=&ALPHA;
CLASS &CLASS;
MODEL &VAR = &CLASS;
MEANS &CLASS / hovtest=levene(type=abs) WELCH ALPHA=&ALPHA;
LSMEANS &CLASS /PDIFF ADJUST=TUKEY PLOT = MEANPLOT(CONNECT CL) LINES ALPHA=&ALPHA;
RUN;
QUIT;
%END;

%MEND BIVAR_CAT_CONT;

DATA TEST;
SET SASHELP.CARS;RUN;

%BIVAR_CAT_CONT(TEST,TYPE,INVOICE) *ANOVA;
