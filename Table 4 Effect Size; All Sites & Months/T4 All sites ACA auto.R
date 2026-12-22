############################
## PACKAGES
############################
library(nlme)
library(openxlsx)
library(emmeans)
library(multcomp)
library(dplyr)
library(tidyr)

############################
## LOAD DATA
############################
Harvest <- read.csv(file.choose(), na.strings = c("NA", ""))   # blank cells count as missing
head(Harvest)

Harvest$Treatment    <- as.factor(Harvest$Treatment)
Harvest$HarvestMonth <- as.factor(Harvest$HarvestMonth)
Harvest$Location     <- as.factor(Harvest$Location)

Harvest$Treatment <- relevel(Harvest$Treatment, ref = "Untreated")

############################
## RESPONSES AND LOCATIONS
############################
responses <- c("Height","GreenMass","DryMass")
locations <- unique(na.omit(Harvest$Location))   # skip rows with no location

############################
## CREATE WORKBOOK
############################
wb <- createWorkbook()

############################
## MASTER FUNCTION
## loc = a location name -> that location only
## loc = "Overall"       -> all locations combined
############################
run_nlme_loc <- function(data, response, loc, wb) {
  
  sheet_name <- paste0(response, "_", gsub(" ", "", loc))
  addWorksheet(wb, sheet_name)
  
  # Subset to single location, or keep all locations for the overall sheet
  if (loc == "Overall") {
    data_sub <- data
    rand     <- ~1 | Location/HarvestMonth/Plot
  } else {
    data_sub <- data[data$Location == loc, ]
    rand     <- ~1 | HarvestMonth/Plot
  }
  
  if(nrow(data_sub) < 2) {
    writeData(wb, sheet_name, "Not enough data for this subset", startRow = 1, startCol = 1)
    return()
  }
  
  form <- as.formula(paste(response, "~ Treatment"))
  row_cursor <- 1
  
  #### BASE MODEL ####
  mod <- tryCatch(
    lme(form, data = data_sub, random = rand,
        na.action = na.omit),   # ignore rows with missing values
    error = function(e) e
  )
  
  if (inherits(mod, "error")) {
    writeData(wb, sheet_name, paste("MODEL FAILED:", mod$message), startRow = row_cursor, startCol = 1)
    return()
  }
  
  #### MODEL SUMMARY ####
  summary_tab <- as.data.frame(summary(mod)$tTable)
  summary_tab$Effect <- rownames(summary_tab)
  summary_tab <- summary_tab[, c("Effect","Value","Std.Error","DF","t-value","p-value")]
  
  writeData(wb, sheet_name, "MODEL SUMMARY", startRow = row_cursor, startCol = 1)
  writeData(wb, sheet_name, summary_tab, startRow = row_cursor + 2, startCol = 1)
  row_cursor <- row_cursor + nrow(summary_tab) + 5
  
  #### ANOVA ####
  anova_tab <- as.data.frame(anova(mod))
  anova_tab$Effect <- rownames(anova_tab)
  anova_tab <- anova_tab[, c("Effect","numDF","denDF","F-value","p-value")]
  
  writeData(wb, sheet_name, "ANOVA", startRow = row_cursor, startCol = 1)
  writeData(wb, sheet_name, anova_tab, startRow = row_cursor + 2, startCol = 1)
  row_cursor <- row_cursor + nrow(anova_tab) + 5
  
  #### CONFIDENCE INTERVALS FOR EACH TREATMENT (90% & 95%) ####
  emm_base <- emmeans(mod, ~ Treatment)
  ci90 <- as.data.frame(confint(emm_base, level = 0.90))
  ci95 <- as.data.frame(confint(emm_base, level = 0.95))
  ci_out <- data.frame(
    Treatment = ci95$Treatment,
    Mean      = ci95$emmean,
    SE        = ci95$SE,
    df        = ci95$df,
    Lower_90  = ci90$lower.CL,
    Upper_90  = ci90$upper.CL,
    Lower_95  = ci95$lower.CL,
    Upper_95  = ci95$upper.CL
  )
  
  writeData(wb, sheet_name, "TREATMENT MEANS WITH CONFIDENCE INTERVALS (90% AND 95%)", startRow = row_cursor, startCol = 1)
  writeData(wb, sheet_name, ci_out, startRow = row_cursor + 2, startCol = 1)
  row_cursor <- row_cursor + nrow(ci_out) + 5
  
  #### LETTER GROUPINGS AND PAIRS (LEVELS 0.90 & 0.95) ####
  for(level in c(0.90, 0.95)) {
    emm <- emmeans(mod, ~ Treatment, level = level)
    cld_tab <- cld(emm, adjust = "none", Letters = letters, alpha = 1 - level)
    cld_tab <- as.data.frame(cld_tab)
    cld_tab <- cld_tab[order(cld_tab$emmean), ]
    
    pw <- as.data.frame(pairs(emm, adjust = "none"))
    
    writeData(wb, sheet_name, paste0("LETTER GROUPINGS (LEVEL ", level, ")"), startRow = row_cursor, startCol = 1)
    writeData(wb, sheet_name, cld_tab, startRow = row_cursor + 2, startCol = 1)
    row_cursor <- row_cursor + nrow(cld_tab) + 3
    
    writeData(wb, sheet_name, paste0("PAIRWISE COMPARISONS (LEVEL ", level, ")"), startRow = row_cursor, startCol = 1)
    writeData(wb, sheet_name, pw, startRow = row_cursor + 2, startCol = 1)
    row_cursor <- row_cursor + nrow(pw) + 5
  }
  
  #### ORTHOGONAL MATRIX WITH CONFIDENCE INTERVALS (90% & 95%) ####
  # Each cell: difference (row - column), significance, [lower, upper]
  # Unadjusted, to match the letter groupings and pairwise comparisons
  pw_all <- pairs(emmeans(mod, ~ Treatment), adjust = "none")
  for(level in c(0.90, 0.95)) {
    pw_df <- as.data.frame(summary(pw_all, infer = c(TRUE, TRUE), level = level))
    pw_df <- separate(pw_df, contrast, into = c("Trt1","Trt2"), sep = " - ")
    ortho <- pw_df %>%
      mutate(sig = case_when(
        p.value < 0.01 ~ "**",
        p.value < 0.05 ~ "*",
        p.value < 0.15 ~ "'",
        TRUE ~ ""
      ),
      label = sprintf("%+.2f%s [%.2f, %.2f]", estimate, sig, lower.CL, upper.CL)) %>%
      select(Trt1, Trt2, label) %>%
      pivot_wider(names_from = Trt2, values_from = label)
    
    writeData(wb, sheet_name, paste0("ORTHOGONAL MATRIX WITH ", level * 100, "% CONFIDENCE INTERVALS"), startRow = row_cursor, startCol = 1)
    writeData(wb, sheet_name, ortho, startRow = row_cursor + 2, startCol = 1)
    row_cursor <- row_cursor + nrow(ortho) + 5
  }
}

############################
## RUN ALL RESPONSES × LOCATIONS
############################
for(resp in responses) {
  for(loc in locations) {
    run_nlme_loc(Harvest, resp, loc, wb)
  }
}

############################
## RUN OVERALL (ALL LOCATIONS COMBINED)
## Sheets: Height_Overall, GreenMass_Overall, DryMass_Overall
############################
for(resp in responses) {
  run_nlme_loc(Harvest, resp, "Overall", wb)
}

############################
## SAVE EXCEL FILE
############################
saveWorkbook(wb, "Harvest_All_Location_NLME.xlsx", overwrite = TRUE)
