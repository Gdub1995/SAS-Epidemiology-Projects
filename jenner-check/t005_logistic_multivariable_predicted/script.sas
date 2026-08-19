/* Adapted from "Practicum Project.sas" (Gdub1995/SAS-Epidemiology-Projects).
 * Original multivariable confounder-adjustment step (lines 245-251) fits a
 * PROC LOGISTIC model across several categorical confounders and captures
 * predicted probabilities with OUTPUT OUT=... P=:
 *
 *   proc logistic data=practpro.combined3ab;
 *      class hyperlipidemia arthritis 'PCP at Time of Procedure'n sex race insurance
 *            diabetes hypertension 'ASA Class'n / param=ref ref=first missing;
 *      model 'Admission Type'n (event='ED') = hyperlipidemia arthritis 'PCP at Time of Procedure'n
 *                                         age sex race insurance diabetes hypertension 'ASA Class'n;
 *      output out=results p=predicted;
 *   run;
 *
 * Substitution applied here: practpro.combined3ab is an external libname
 * table with no definition anywhere in the repo. This bundle builds a
 * small mock work.combined3ab table with the columns this model reads
 * (Hyperlipidemia, Arthritis, 'PCP at Time of Procedure'n, Age, Sex,
 * Race, Insurance, Diabetes, Hypertension, 'ASA Class'n, and the
 * 'Admission Type'n outcome) and runs the identical CLASS/MODEL/OUTPUT
 * statements unmodified, including the REF=FIRST MISSING option.
 */

data work.combined3ab;
  length 'Admission Type'n $10 Hyperlipidemia $10 Arthritis $10
         'PCP at Time of Procedure'n $10 Sex $2 Race $30 Insurance $10
         Diabetes $10 Hypertension $10 'ASA Class'n $30;
  infile datalines dlm='|';
  input 'Admission Type'n $ Hyperlipidemia $ Arthritis $ 'PCP at Time of Procedure'n $
        Age Sex $ Race $ Insurance $ Diabetes $ Hypertension $ 'ASA Class'n $;
  datalines;
ED|Yes|No|No|54|F|White|Yes|No|Yes|3 - Severe Systemic Disease
ED|Yes|Yes|No|68|M|Black or African American|Yes|Yes|Yes|4 - Incapacitating Disease
ED|No|No|No|45|F|White|No|No|No|2 - Mild Systemic Disease
ED|Yes|Yes|No|70|M|White|Yes|Yes|Yes|4 - Incapacitating Disease
ED|No|Yes|No|61|F|Black or African American|Yes|No|No|3 - Severe Systemic Disease
Elective|No|No|Yes|58|M|White|Yes|No|No|2 - Mild Systemic Disease
Elective|No|No|Yes|66|F|White|No|Yes|No|1 - Healthy
Elective|Yes|No|Yes|39|M|Black or African American|Yes|No|Yes|2 - Mild Systemic Disease
Elective|No|Yes|Yes|72|F|White|Yes|Yes|Yes|1 - Healthy
Elective|No|No|Yes|63|M|White|Yes|No|No|2 - Mild Systemic Disease
;
run;

proc logistic data=work.combined3ab;
   class hyperlipidemia arthritis 'PCP at Time of Procedure'n sex race insurance
         diabetes hypertension 'ASA Class'n / param=ref ref=first missing;
   model 'Admission Type'n (event='ED') = hyperlipidemia arthritis 'PCP at Time of Procedure'n
                                      age sex race insurance diabetes hypertension 'ASA Class'n;
   output out=results p=predicted;
run;

proc print data=results;
   var 'Admission Type'n predicted;
run;
