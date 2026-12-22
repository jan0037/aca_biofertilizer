# Load required packages
library(ggplot2)
library(dplyr)
library(openxlsx)   # For Excel output

#### RK FIELD ####
age.sites = read.csv(file.choose())
head(age.sites)

# -------------------------------
# MANUAL INPUTS
# -------------------------------

# Predictor(s) to test
factors_to_test <- c("Age")

# Response variables
response_vars <- c(
  "TotLMicroBioM",
  "TotBac",
  "TotBacPerTotBioM",
  "Gpos",
  "GPosPerTotBioM",
  "Actinomycetes",
  "ActinomycetesPerTotBioM",
  "Gneg",
  "GNegPerTotBioM",
  "TotFun",
  "AM",
  "SaproPerTotBioM",
  "Sapro",
  "ProtPerToBioM",
  "Prot",
  "UndiffPeroTotalBioM",
  "Undiff",
  "FunBacR",
  "PredPreyR",
  "GPGNR",
  "SatUnsatR",
  "MunsatPunsatR",
  "Pre16Cy17R",
  "Pre18Cy19R",
  "FGDI"
)

# Significance threshold
sig_threshold <- 0.15

# Always gets its own sheet, even if not significant
own_sheet <- c("TotLMicroBioM")

# -------------------------------
# SETUP EXCEL WORKBOOK & PLOTS
# -------------------------------

wb <- createWorkbook()

# Sheet for non-significant results
addWorksheet(wb, "Non_significant")
non_sig_row <- 1

# Folder for significant plots
dir.create("Significant_Plots", showWarnings = FALSE)

# -------------------------------
# LOOP OVER RESPONSE VARIABLES
# -------------------------------

for (response_var in response_vars) {
  
  cat("\n--- Analyzing response:", response_var, "---\n")
  
  for (x_var in factors_to_test) {
    
    cat("  Predictor:", x_var, "\n")
    
    # Build formula
    formula_lm <- reformulate(x_var, response = response_var)
    
    # Fit linear model
    mod <- lm(formula_lm, data = age.sites)
    
    # ANOVA table
    an <- anova(mod)
    
    # Overall model p-value (predictor row)
    p_val <- summary(mod)$coefficients[2, 4]
    
    # Extract LM and ANOVA tables
    lm_out <- as.data.frame(summary(mod)$coefficients)
    an_out <- as.data.frame(an)
    
    # -------------------------
    # SIGNIFICANT
    # -------------------------
    if (!is.na(p_val) && (p_val < sig_threshold || response_var %in% own_sheet)) {
      
      sheet_name <- paste0(response_var, "_", x_var)
      addWorksheet(wb, sheet_name)
      
      # Write LM
      writeData(wb, sheet_name, paste("Linear Model:", response_var, "~", x_var), startRow = 1)
      writeData(wb, sheet_name, lm_out, startRow = 3, rowNames = TRUE)
      
      # Write ANOVA
      writeData(wb, sheet_name, "ANOVA", startRow = nrow(lm_out) + 6)
      writeData(wb, sheet_name, an_out, startRow = nrow(lm_out) + 8, rowNames = TRUE)
      
      # Scatter plot
      p <- ggplot(age.sites, aes(x = .data[[x_var]], y = .data[[response_var]])) +
        geom_point(alpha = 0.7, size = 3) +
        geom_smooth(method = "lm", se = TRUE, color = "blue") +
        theme_bw() +
        labs(
          title = paste(response_var, "vs", x_var),
          subtitle = paste("p =", signif(p_val, 3))
        )
      
      # Save plot (NS = not significant)
      ns <- if (p_val < sig_threshold) "" else "_NS"
      plot_file <- paste0("Significant_Plots/", response_var, "_", x_var, ns, ".png")
      ggsave(plot_file, p, width = 6, height = 5, dpi = 300)
      
      # Insert plot into Excel
      insertImage(
        wb, sheet_name, plot_file,
        startRow = nrow(lm_out) + nrow(an_out) + 12,
        startCol = 1, width = 6, height = 5
      )
      
    } else {
      
      # -------------------------
      # NON-SIGNIFICANT
      # -------------------------
      writeData(wb, "Non_significant", paste("Response:", response_var, "| Factor:", x_var),
                startRow = non_sig_row)
      writeData(wb, "Non_significant", lm_out, startRow = non_sig_row + 2, rowNames = TRUE)
      writeData(wb, "Non_significant", an_out, startRow = non_sig_row + nrow(lm_out) + 5, rowNames = TRUE)
      
      non_sig_row <- non_sig_row + nrow(lm_out) + nrow(an_out) + 10
    }
    
  } # end predictor loop
} # end response loop

# Save workbook
saveWorkbook(wb, "PLFA_vs_Age_All_Locations.xlsx", overwrite = TRUE)
cat("\nFinished! Results saved to PLFA_vs_Age_All_Locations.xlsx\n")

# ---------DISTANCE---------------------

age.sites <- read.csv(file.choose())  # distance data

# Predictor(s) to test
factors_to_test <- c("Distance_m")

# Response variables
response_vars <- c(
  "TotLMicroBioM",
  "TotBac",
  "TotBacPerTotBioM",
  "Gpos",
  "GPosPerTotBioM",
  "Actinomycetes",
  "ActinomycetesPerTotBioM",
  "Gneg",
  "GNegPerTotBioM",
  "TotFun",
  "AM",
  "SaproPerTotBioM",
  "Sapro",
  "ProtPerToBioM",
  "Prot",
  "UndiffPeroTotalBioM",
  "Undiff",
  "FunBacR",
  "PredPreyR",
  "GPGNR",
  "SatUnsatR",
  "MunsatPunsatR",
  "Pre16Cy17R",
  "Pre18Cy19R",
  "FGDI"
)

# Significance threshold
sig_threshold <- 0.15

# Always gets its own sheet, even if not significant
own_sheet <- c("TotLMicroBioM")

# -------------------------------
# SETUP EXCEL WORKBOOK & PLOTS
# -------------------------------

wb <- createWorkbook()

# Sheet for non-significant results
addWorksheet(wb, "Non_significant")
non_sig_row <- 1

# Folder for significant plots
dir.create("Significant_Plots", showWarnings = FALSE)

# -------------------------------
# LOOP OVER RESPONSE VARIABLES
# -------------------------------

for (response_var in response_vars) {
  
  cat("\n--- Analyzing response:", response_var, "---\n")
  
  for (x_var in factors_to_test) {
    
    cat("  Predictor:", x_var, "\n")
    
    # Build formula
    formula_lm <- reformulate(x_var, response = response_var)
    
    # Fit linear model
    mod <- lm(formula_lm, data = age.sites)
    
    # ANOVA table
    an <- anova(mod)
    
    # Overall model p-value (predictor row)
    p_val <- summary(mod)$coefficients[2, 4]
    
    # Extract LM and ANOVA tables
    lm_out <- as.data.frame(summary(mod)$coefficients)
    an_out <- as.data.frame(an)
    
    # -------------------------
    # SIGNIFICANT
    # -------------------------
    if (!is.na(p_val) && (p_val < sig_threshold || response_var %in% own_sheet)) {
      
      sheet_name <- substr(paste0(response_var, "_", x_var), 1, 31)   # Excel tab limit
      addWorksheet(wb, sheet_name)
      
      # Write LM
      writeData(wb, sheet_name, paste("Linear Model:", response_var, "~", x_var), startRow = 1)
      writeData(wb, sheet_name, lm_out, startRow = 3, rowNames = TRUE)
      
      # Write ANOVA
      writeData(wb, sheet_name, "ANOVA", startRow = nrow(lm_out) + 6)
      writeData(wb, sheet_name, an_out, startRow = nrow(lm_out) + 8, rowNames = TRUE)
      
      # Scatter plot
      p <- ggplot(age.sites, aes(x = .data[[x_var]], y = .data[[response_var]])) +
        geom_point(alpha = 0.7, size = 3) +
        geom_smooth(method = "lm", se = TRUE, color = "blue") +
        theme_bw() +
        labs(
          title = paste(response_var, "vs", x_var),
          subtitle = paste("p =", signif(p_val, 3))
        )
      
      # Save plot (NS = not significant)
      ns <- if (p_val < sig_threshold) "" else "_NS"
      plot_file <- paste0("Significant_Plots/", response_var, "_", x_var, ns, ".png")
      ggsave(plot_file, p, width = 6, height = 5, dpi = 300)
      
      # Insert plot into Excel
      insertImage(
        wb, sheet_name, plot_file,
        startRow = nrow(lm_out) + nrow(an_out) + 12,
        startCol = 1, width = 6, height = 5
      )
      
    } else {
      
      # -------------------------
      # NON-SIGNIFICANT
      # -------------------------
      writeData(wb, "Non_significant", paste("Response:", response_var, "| Factor:", x_var),
                startRow = non_sig_row)
      writeData(wb, "Non_significant", lm_out, startRow = non_sig_row + 2, rowNames = TRUE)
      writeData(wb, "Non_significant", an_out, startRow = non_sig_row + nrow(lm_out) + 5, rowNames = TRUE)
      
      non_sig_row <- non_sig_row + nrow(lm_out) + nrow(an_out) + 10
    }
    
  } # end predictor loop
} # end response loop

# Save workbook
saveWorkbook(wb, "PLFA_vs_Distance_All_Locations.xlsx", overwrite = TRUE)
cat("\nFinished! Results saved to PLFA_vs_Distance_All_Locations.xlsx\n")

######Dist By Location#####
# Predictor(s) to test
factors_to_test <- c("Distance_m")

# Response variables
response_vars <- c(
  "TotLMicroBioM",
  "TotBac",
  "TotBacPerTotBioM",
  "Gpos",
  "GPosPerTotBioM",
  "Actinomycetes",
  "ActinomycetesPerTotBioM",
  "Gneg",
  "GNegPerTotBioM",
  "TotFun",
  "AM",
  "SaproPerTotBioM",
  "Sapro",
  "ProtPerToBioM",
  "Prot",
  "UndiffPeroTotalBioM",
  "Undiff",
  "FunBacR",
  "PredPreyR",
  "GPGNR",
  "SatUnsatR",
  "MunsatPunsatR",
  "Pre16Cy17R",
  "Pre18Cy19R",
  "FGDI"
)

# Significance threshold
sig_threshold <- 0.15

# Always gets its own sheet, even if not significant
own_sheet <- c("TotLMicroBioM")

# -------------------------------
# SETUP EXCEL WORKBOOK & PLOTS
# -------------------------------

wb <- createWorkbook()

# Sheet for non-significant results
addWorksheet(wb, "Non_significant")
non_sig_row <- 1

# Folder for significant plots
dir.create("Significant_Plots", showWarnings = FALSE)

# -------------------------------
# LOOP OVER RESPONSE VARIABLES
# -------------------------------

for (response_var in response_vars) {
  
  cat("\n--- Analyzing response:", response_var, "---\n")
  
  for (x_var in factors_to_test) {
    
    cat("  Predictor:", x_var, "\n")
    
    # Build formula
    formula_lm <- reformulate(x_var, response = response_var)
    
    # Fit linear model
    mod <- lm(formula_lm, data = age.sites)
    
    # ANOVA table
    an <- anova(mod)
    
    # Overall model p-value (predictor row)
    p_val <- summary(mod)$coefficients[2, 4]
    
    # Extract LM and ANOVA tables
    lm_out <- as.data.frame(summary(mod)$coefficients)
    an_out <- as.data.frame(an)
    
    # -------------------------
    # SIGNIFICANT
    # -------------------------
    if (!is.na(p_val) && (p_val < sig_threshold || response_var %in% own_sheet)) {
      
      sheet_name <- substr(paste0(response_var, "_", x_var), 1, 31)   # Excel tab limit
      addWorksheet(wb, sheet_name)
      
      # Write LM
      writeData(wb, sheet_name, paste("Linear Model:", response_var, "~", x_var), startRow = 1)
      writeData(wb, sheet_name, lm_out, startRow = 3, rowNames = TRUE)
      
      # Write ANOVA
      writeData(wb, sheet_name, "ANOVA", startRow = nrow(lm_out) + 6)
      writeData(wb, sheet_name, an_out, startRow = nrow(lm_out) + 8, rowNames = TRUE)
      
      # Scatter plot with points & regression lines by Location
      p <- ggplot(age.sites, aes(x = .data[[x_var]], y = .data[[response_var]], color = Location, shape = Location)) +
        geom_point(alpha = 0.7, size = 3) +
        geom_smooth(method = "lm", se = TRUE, aes(group = Location), linewidth = 1) +
        theme_bw() +
        labs(
          title = paste(response_var, "vs", x_var, "by Location"),
          subtitle = paste("p =", signif(p_val, 3)),
          color = "Location",
          shape = "Location"
        )
      
      # Save plot (NS = not significant)
      ns <- if (p_val < sig_threshold) "" else "_NS"
      plot_file <- paste0("Significant_Plots/", response_var, "_", x_var, "_by_Location", ns, ".png")
      ggsave(plot_file, p, width = 6, height = 5, dpi = 300)
      
      # Insert plot into Excel
      insertImage(
        wb, sheet_name, plot_file,
        startRow = nrow(lm_out) + nrow(an_out) + 12,
        startCol = 1, width = 6, height = 5
      )
      
    } else {
      
      # -------------------------
      # NON-SIGNIFICANT
      # -------------------------
      writeData(wb, "Non_significant", paste("Response:", response_var, "| Factor:", x_var),
                startRow = non_sig_row)
      writeData(wb, "Non_significant", lm_out, startRow = non_sig_row + 2, rowNames = TRUE)
      writeData(wb, "Non_significant", an_out, startRow = non_sig_row + nrow(lm_out) + 5, rowNames = TRUE)
      
      non_sig_row <- non_sig_row + nrow(lm_out) + nrow(an_out) + 10
    }
    
  } # end predictor loop
} # end response loop

# Save workbook
saveWorkbook(wb, "PLFA_vs_Distance_Lines_by_Location.xlsx", overwrite = TRUE)
