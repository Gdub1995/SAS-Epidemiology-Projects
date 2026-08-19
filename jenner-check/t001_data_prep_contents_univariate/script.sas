/* Adapted from "Practicum Project.sas" (Gdub1995/SAS-Epidemiology-Projects).
 * Original opening steps stack three source tables (practpro.dced,
 * practpro.dcelec, practpro.aaelec) that live in the author's local SAS
 * library, then drop a stray-named column before profiling the combined
 * table with PROC CONTENTS and PROC UNIVARIATE:
 *
 *   data practpro.combined1;
 *   length A $20 Ethnicity $30 PCP $20 PCP at Time of Procedure $25;
 *   set practpro.dced practpro.dcelec practpro.aaelec;
 *   run;
 *
 *   data practpro.combined2;
 *   set practpro.combined1;
 *   drop at Time of Procedure;
 *   run;
 *
 *   proc contents data=practpro.combined2;
 *   run;
 *   proc univariate data=practpro.combined2;
 *   run;
 *
 * Substitution applied here: the three practpro.* source tables are
 * external libname references with no definition anywhere in the repo
 * (they resolve to the author's local SAS session), so this bundle
 * defines work.dced / work.dcelec / work.aaelec as small mock tables with
 * the same column shape (source-encounter records feeding the combined
 * cohort table) and points the same LENGTH/SET/DROP/CONTENTS/UNIVARIATE
 * chain at them. The stray-named DROP is the author's own typo (a bare
 * unquoted "at Time of Procedure" token list rather than a name literal)
 * and is reproduced unmodified because it is what their code does.
 */

data work.dced;
  length A $20 Ethnicity $30 PCP $20 'PCP at Time of Procedure'n $25;
  input A $ Ethnicity $ PCP $ Age LOSHours;
  datalines;
DCED Hispanic Yes 54 36.5
DCED NonHispanic No 61 48.2
DCED Hispanic No 45 22.0
DCED NonHispanic Yes 70 60.1
;
run;

data work.dcelec;
  length A $20 Ethnicity $30 PCP $20 'PCP at Time of Procedure'n $25;
  input A $ Ethnicity $ PCP $ Age LOSHours;
  datalines;
DCELEC Hispanic Yes 58 18.4
DCELEC NonHispanic Yes 66 20.0
DCELEC Hispanic No 39 15.7
DCELEC NonHispanic No 72 24.3
;
run;

data work.aaelec;
  length A $20 Ethnicity $30 PCP $20 'PCP at Time of Procedure'n $25;
  input A $ Ethnicity $ PCP $ Age LOSHours;
  datalines;
AAELEC Hispanic No 50 19.2
AAELEC NonHispanic Yes 63 21.6
AAELEC Hispanic Yes 47 17.9
AAELEC NonHispanic No 68 26.0
;
run;

data work.combined1;
length A $20 Ethnicity $30 PCP $20 'PCP at Time of Procedure'n $25;
set work.dced work.dcelec work.aaelec;
run;

data work.combined2;
set work.combined1;
drop at Time of Procedure;
run;

proc contents data=work.combined2;
run;
proc univariate data=work.combined2;
  var Age LOSHours;
run;
