/* Adapted from "Practicum Project.sas" (Gdub1995/SAS-Epidemiology-Projects).
 * Original ANOVA workflow (lines 183-219) log-transforms length of stay to
 * address non-normality found by PROC UNIVARIATE, checks homogeneity of
 * variance with PROC GLM's Levene test, then compares group means with
 * PROC ANOVA + Tukey:
 *
 *   data practpro.combined3a;
 *       set practpro.combined2a;
 *       logLOSHours = log('LOS Hours'n);
 *   run;
 *
 *   proc anova data=practpro.combined3a;
 *       class 'Admission Type'n;
 *       model logLOSHours = 'Admission Type'n;
 *   run;
 *
 *   proc glm data=practpro.combined3a;
 *       class 'Admission Type'n;
 *       model logLOSHours = 'Admission Type'n;
 *       means 'Admission Type'n / hovtest=levene;
 *   run;
 *
 *   proc anova data=practpro.combined3a;
 *       class 'Admission Type'n;
 *       model logLOSHours = 'Admission Type'n;
 *      means 'Admission Type'n / tukey;
 *   run;
 *
 * Substitution applied here: practpro.combined2a is an external libname
 * table with no definition in the repo. This bundle builds a small mock
 * work.combined2a table with 'Admission Type'n and 'LOS Hours'n (the two
 * columns this section reads) and runs the identical log-transform,
 * PROC ANOVA, and PROC GLM/Levene/Tukey calls unmodified.
 */

data work.combined2a;
  length 'Admission Type'n $10;
  infile datalines dlm='|';
  input 'Admission Type'n $ 'LOS Hours'n;
  datalines;
ED|48.5
ED|72.0
ED|36.2
ED|60.1
ED|54.8
ED|41.3
Elective|18.4
Elective|20.0
Elective|15.7
Elective|24.3
Elective|22.1
Elective|19.6
;
run;

data work.combined3a;
    set work.combined2a;
    logLOSHours = log('LOS Hours'n);
run;

proc anova data=work.combined3a;
    class 'Admission Type'n;
    model logLOSHours = 'Admission Type'n;
run;

proc glm data=work.combined3a;
    class 'Admission Type'n;
    model logLOSHours = 'Admission Type'n;
    means 'Admission Type'n / hovtest=levene;
run;

proc anova data=work.combined3a;
    class 'Admission Type'n;
    model logLOSHours = 'Admission Type'n;
   means 'Admission Type'n / tukey;
run;
