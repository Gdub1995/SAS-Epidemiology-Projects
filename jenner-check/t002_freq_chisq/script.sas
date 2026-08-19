/* Adapted from "Practicum Project.sas" (Gdub1995/SAS-Epidemiology-Projects).
 * Original recode + cross-tab step (lines 25-56, 91-133) derives an
 * "Admission Type" (ED vs Elective) outcome, recodes several intake
 * variables, then runs PROC FREQ chi-square tests, including a WHERE
 * subset on ASA Class:
 *
 *   data practpro.combined2a;
 *   length 'Admission Type'n $10;
 *   set practpro.combined2;
 *   if index(A, 'DCED') > 0 then 'Admission Type'n='ED';
 *   else 'Admission Type'n= 'Elective';
 *   ...
 *   run;
 *   proc freq data= practpro.combined2a;
 *   tables 'Admission Type'n *(...);
 *   run;
 *   proc freq data=practpro.combined2a;
 *       tables 'ASA Class'n * 'Admission Type'n / chisq nocol nopercent norow;
 *   run;
 *
 * Substitution applied here: practpro.combined2a is built from
 * practpro.combined2, an external libname table not present in the repo.
 * This bundle defines a small work.combined2 mock table with the same
 * columns the recode step reads/writes (A, Race, 'BMI Group Name'n,
 * Diabetes, Insurance, 'PCP at Time of Procedure'n, 'Marital Status'n,
 * 'ASA Class'n, 'Discharge Disposition'n) and runs the identical recode
 * logic and PROC FREQ chi-square calls against it, including the
 * author's ASA-Class-4 WHERE subset.
 */

data work.combined2;
  length A $20 Race $30 'BMI Group Name'n $20 Diabetes $10 Insurance $10
         'PCP at Time of Procedure'n $25 'Marital Status'n $10
         'ASA Class'n $30 'Discharge Disposition'n $30;
  infile datalines dlm='|';
  input A $ Race $ 'BMI Group Name'n $ Diabetes $ Insurance $
        'PCP at Time of Procedure'n $ 'Marital Status'n $
        'ASA Class'n $ 'Discharge Disposition'n $;
  datalines;
DCED|White|Overweight|yes|yes|Unknown|M|1 - Healthy|Home (Self Care)
DCED|Black or African American|Obesity|no|yes|Yes|M|3 - Severe Systemic Disease|Other Skilled Nursing Facility
DCELEC|White|Normal Weight|yes|yes|Yes|Unknown|2 - Mild Systemic Disease|Home (Self Care)
DCELEC|Pacific Islander|-|no|no|Uknown|M|4 - Incapacitating Disease|Home Health Service
AAELEC|White/Pacific Islander|Overweight|yes|yes|Yes|M|2 - Mild Systemic Disease|Home (Self Care)
AAELEC|Unknown|Underweight|no|yes|Unknown|Unknown|4 - Incapacitating Disease|Other Rehab Facility
DCED|Black or African American/Other|Obesity|yes|no|Uknow|M|3 - Severe Systemic Disease|Home (Self Care)
DCELEC|White|Normal Weight|no|yes|Yes|M|1 - Healthy|Home (Self Care)
;
run;

data work.combined2a;
length 'Admission Type'n $10;
set work.combined2;
if index(A, 'DCED') > 0 then 'Admission Type'n='ED';
else 'Admission Type'n= 'Elective';
if race= "Pacific Islander" then race="Other";
if race= "White/Pacific Islander" then race= "White";
if race= "Unknown" then race= .;
if race= "Black or African American/Other" then race= "Black or African American";
if 'BMI Group Name'n= '-' then 'BMI Group Name'n= .;
if 'BMI Group Name'n= 'Uknown' then 'BMI Group Name'n= .;
if Diabetes='yes' then Diabetes='Yes';
if Insurance= 'yes' then Insurance='Yes';
if "PCP at Time of Procedure"n= "Unknown" then 'PCP at Time of Procedure'n= .;
if "PCP at Time of Procedure"n= "Uknown" then 'PCP at Time of Procedure'n= .;
if "PCP at Time of Procedure"n= "Unknow" then 'PCP at Time of Procedure'n= .;
if 'Marital Status'n='M' then 'Marital Status'n= 'Yes';
if 'Marital Status'n='Unknown' then 'Marital Status'n= .;
run;

proc freq data= work.combined2a;
tables 'Admission Type'n *(Race 'Marital Status'n 'BMI Group Name'n 'ASA Class'n Diabetes Insurance 'PCP at Time of Procedure'n 'Discharge Disposition'n);
run;

proc freq data=work.combined2a;
    tables 'ASA Class'n * 'Admission Type'n / chisq nocol nopercent norow;
run;

proc freq data=work.combined2a;
    tables 'Admission Type'n / chisq fisher;
    where 'ASA Class'n = "4 - Incapacitating Disease";
run;
