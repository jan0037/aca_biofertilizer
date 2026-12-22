ods graphics on;  /* Enable ODS Graphics */

options validvarname=v7;  /* Spaces in column names become underscores */

/* Folder with both CSV files */
%let folder = /home/u63822021/PCA Field Experiment;

/* Step 1: Import the harvest and soil/PLFA data */
proc import datafile="&folder/HARVEST DH44 Data.csv"
    out=harvest
    dbms=csv
    replace;
    getnames=yes;
    guessingrows=max;
run;

proc import datafile="&folder/SOIL DATA.csv"
    out=soil
    dbms=csv
    replace;
    getnames=yes;
    guessingrows=max;
run;

/* Beasley and Notasulga are the same site */
data harvest;
    set harvest;
    if upcase(strip(Location)) = 'BEASLEY' then Location = 'Notasulga';
run;

/* Location names that do not match between the two files (should be none) */
title "Location names that do not match";
proc sql;
    select distinct h.Location as Harvest_name, s.Location as Soil_name
    from harvest as h
    full join soil as s
    on upcase(compress(h.Location, , 'kad')) = upcase(compress(s.Location, , 'kad'))
    where missing(h.Location) or missing(s.Location);
quit;
title;

/* Merge by location: one soil/PLFA sample per location */
proc sql;
    create table harvestpca (drop=soil_loc) as
    select h.*, s.*
    from harvest (rename=(Height=Height_cm)) as h
    left join soil (rename=(Location=soil_loc Age=Stand_age)) as s
    on upcase(compress(h.Location, , 'kad')) = upcase(compress(s.soil_loc, , 'kad'));
quit;

/* Create a format to rename locations */
proc format;
    value $locname
        'Notasulga'  = 'N'
        'EV Gate'        = 'EV1'
        'EV Pond'    = 'EV2'
        'Loachapoka' = 'Loa'
        'Sandhill' = 'San';
run;

proc sort data= harvestpca;
by Location ;
run;

proc means data=harvestpca mean noprint;
by Location ;
format Location $locname.;  /* Apply the format here */
id cultivar Previous_crop Soil_group;
var  Height_cm DryMass OM Stand_age TotLMicroBioM 
	Actinomycetes AM Sapro FunBacR PredPreyR GPGNR SatUnsatR
   MunsatPunsatR Pre16Cy17R Pre18Cy19R FGDI
   pH P K Mg Ca;
   output out = harvestMEANS mean = ;  /* Keep the original variable names */
run;

/* Step 2: Run PRINQUAL with proper syntax */
data harvestMEANS;
set harvestmeans;
drop _TYPE_ _FREQ_;
run;

/*More variation explained with this one*/
proc prinqual data=harvestMEANS
    out=transformed
    n=2
    mdpref
    replace;
   format Location $locname.;  /* Apply the format here too */
   transform spline (pH P)  /* Non-linear variables */
              log(K Mg Ca TotLMicroBioM Actinomycetes Stand_age)  /* Skewed variables */
              linear(OM PredPreyR GPGNR SatUnsatR Pre16Cy17R FGDI FunBacR)  /* Symmetric variables */
              opscore (cultivar Previous_crop Soil_group)  /* Ordinal/categorical */
              monotone (AM Sapro MunsatPunsatR Pre18Cy19R);  /* Monotonically related variables */
   id Location ;
run;