/* Adapted from "Practicum Project.sas" (Gdub1995/SAS-Epidemiology-Projects).
 * Original PROC MEANS + PROC LOGISTIC step (lines 47-53, 75-89) summarizes
 * length-of-stay by admission type, then fits a reference-coded logistic
 * model with ODDSRATIO statements:
 *
 *   proc means data=practpro.combined2a;
 *   class 'Admission Type'n;
 *   var 'LOS Hours'n age;
 *   run;
 *
 *   PROC LOGISTIC DATA= practpro.combined2a;
 *   CLASS 'BMI Group Name'n(ref='Normal Weight') 'PCP at Time of Procedure'n(ref='No')
 *         Hyperlipidemia(ref='No') Arthritis(ref='No') / PARAM=REF;
 *   MODEL 'Admission Type'n(event='ED') = 'BMI Group Name'n 'PCP at Time of Procedure'n
 *         Hyperlipidemia Arthritis / SELECTION=STEPWISE INCLUDE=1;
 *   ODDSRATIO 'BMI Group Name'n;
 *   ...
 *   RUN;
 *
 * Substitution applied here: practpro.combined2a is an external libname
 * table with no definition in the repo. This bundle builds a small mock
 * work.combined2a table carrying the columns this section reads
 * ('Admission Type'n, 'LOS Hours'n, Age, 'BMI Group Name'n,
 * 'PCP at Time of Procedure'n, Hyperlipidemia, Arthritis) and runs the
 * identical PROC MEANS / PROC LOGISTIC + ODDSRATIO calls unmodified.
 */

data work.combined2a;
  length 'Admission Type'n $10 'BMI Group Name'n $20
         'PCP at Time of Procedure'n $10 Hyperlipidemia $10 Arthritis $10;
  infile datalines dlm='|';
  input 'Admission Type'n $ 'LOS Hours'n Age 'BMI Group Name'n $
        'PCP at Time of Procedure'n $ Hyperlipidemia $ Arthritis $;
  datalines;
ED|48.5|54|Overweight|No|Yes|No
ED|72.0|68|Obesity|No|Yes|Yes
ED|36.2|45|Normal Weight|No|Yes|No
ED|60.1|70|Obesity|No|Yes|Yes
ED|41.0|61|Overweight|No|Yes|No
Elective|18.4|58|Normal Weight|Yes|No|No
Elective|20.0|66|Overweight|Yes|No|Yes
Elective|15.7|39|Underweight|Yes|No|No
Elective|24.3|72|Obesity|Yes|No|Yes
Elective|22.1|63|Normal Weight|Yes|No|No
;
run;

proc means data=work.combined2a;
class 'Admission Type'n;
var 'LOS Hours'n age;
run;

PROC LOGISTIC DATA= work.combined2a;
CLASS 'BMI Group Name'n(ref='Normal Weight') 'PCP at Time of Procedure'n(ref='No') Hyperlipidemia(ref='No') Arthritis(ref='No') / PARAM=REF;
MODEL 'Admission Type'n(event='ED') = 'BMI Group Name'n 'PCP at Time of Procedure'n Hyperlipidemia Arthritis / SELECTION=STEPWISE INCLUDE=1;
ODDSRATIO 'BMI Group Name'n;
ODDSRATIO 'PCP at Time of Procedure'n;
ODDSRATIO Hyperlipidemia;
ODDSRATIO Arthritis;
RUN;
