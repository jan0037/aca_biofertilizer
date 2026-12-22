# ACA manuscript files

Data and code for a field study of the biofertilizer DH44 in bermudagrass pastures at seven locations. Folders are named for the figure or table they go with.

PLFA Results Ward Lab is the original file from the commercial lab with the PLFA values for each location.

## Figure 1 SAS PRINQUAL

Makes Figure 1 (PCA) and Supplementary Table 1.

- Script: ACA PRINQUAL Manuscript.sas
- Data: HARVEST DH44 Data.csv and SOIL DATA.csv
- Output: Supplementary_Table_1.csv

Before running, change the folder path at the top of the script to where the two data files are saved.

## Figures 2 and 3

Regressions of PLFA variables against stand age and distance from the field edge.

- Script: Figure 1 and 2 Factor Age Distance.R
- Data: SOIL DATA.csv (in the Table 1 folder) and Distance Analysis.csv
- Output: three Excel files and the Significant_Plots folder

The script asks for SOIL DATA.csv first, then Distance Analysis.csv.

## Table 1 Soil Data

SOIL DATA.csv has the site characteristics, soil tests, and PLFA values used for Table 1.

## Table 2 Weather Data

2024 ACA Project Weather.xlsx has the weather data used for Table 2.

## Table 3 Responsive Sites

Treatment effects at the responsive locations and by month.

- Script: Table 3 Resp Sites and Month ACA Auto.R
- Data: HARVEST DH44 Data.csv (in the Figure 1 folder)
- Output: Harvest Resp Locations and Month NLME.xlsx

## Table 4 Effect Size; All Sites and Month

The top half of Table 4 is the effect size plot. The bottom half is the table of treatment effects by location.

Plot:

- Script: Table 4 Effect Size Plot.R
- Data: height_effect_size_pvalues.csv and effect_sizes_DM.csv

The script asks for the height file first, then the dry mass file.

Table:

- Script: Table 4 All Sites ACA Auto.R
- Data: HARVEST DH44 Data.csv (in the Figure 1 folder)
- Output: Harvest All Location NLME.xlsx

## Location names

- EV1 is EVG in the data files
- EV2 is EV Pond
- N is Notasulga (Beasley in the harvest file)
- Loa is Loachapoka
- Qua is Quarry
- San is Sandhill

## Software

SAS 9.4 for the PCA. R 4.5.1 for everything else, with the packages nlme, emmeans, multcomp, multcompView, openxlsx, dplyr, tidyr, and ggplot2.
