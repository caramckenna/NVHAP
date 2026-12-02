options obs=100; /* cap input rows for the captured run */
options dlcreatedir;

/* libnames used by the macro: tmp = scratch, derived = inputs/outputs */
libname tmp "./tmp";
libname derived "./derived";

/* mock derived.nvhap_def2 (normally produced by nvhap_def2): one row per def1/def2 event */
data derived.nvhap_def2;
  infile datalines dlm='|' dsd truncover;
  length siteid $4 patepid $8 patid $6;
  input siteid $ patepid $ patid $ epid def1ID def1_start def1_startDT def2_start def2_startDT enc_death con_abxdays;
  format def1_startDT def2_startDT date9.;
  datalines;
S1|P001-1|P001|1|1|3|21917|3|21917|0|4
S1|P002-1|P002|1|1|3|21950|3|21950|0|4
S1|P003-1|P003|1|1|4|21980|4|21980|0|4
S1|P004-1|P004|1|1|3|22010|3|22010|1|2
S1|P005-1|P005|1|1|5|22040|5|22040|0|4
;
run;

/* mock derived.population_daily: one row per patient-day (only the columns this macro reads) */
data derived.population_daily;
  infile datalines dlm='|' dsd truncover;
  length patepid $8;
  input patepid $ day date max_temp max_wbc min_wbc chest_imaging pul_specimen;
  format date date9.;
  datalines;
P001-1|3|21917|101.2|9|5|1|0
P001-1|4|21918|99.0|8|5|0|0
P002-1|3|21950|98.6|13.5|6|0|0
P002-1|4|21951|98.7|9|6|1|1
P003-1|4|21980|98.9|8|6|1|0
P003-1|5|21981|99.1|8|5|0|0
P004-1|3|22010|102.0|7|3.5|1|1
P004-1|4|22011|100.0|7|5|0|0
P005-1|5|22040|97.9|9|6|0|0
P005-1|6|22041|98.0|9|6|0|0
;
run;
