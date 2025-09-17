#Input : complete df, Label_graph_dri
#Output : for loop cramer's v and residual workflow for every positive
#chi-square paired tested
#Load library
library(here)
library(readxl)
library(tidyverse)
library(openxlsx)
#Load Input
complete_df <- read_excel(here::here("03_Df_output", "complete_df.xlsx"))
Crosssigni <- read_excel(here::here("02_Input", "Crosssigni.xlsx"))
#Load function
cat_assoc <- function(df, var1, var2) {
  library(vcd)
  library(corrplot)
  
  # 1. Create contingency table
  tab <- table(df[[var1]], df[[var2]])
  tab <- tab[rowSums(tab) >= 5, , drop = FALSE]
  tab <- tab[, colSums(tab) >= 5, drop = FALSE] 
  print(tab)
  
  # 2. Run chi-squared, fallback to Fisher if needed
  chi <- suppressWarnings(chisq.test(tab))  # suppress warning about low expected counts
  if(any(chi$expected < 5)) {
    test <- fisher.test(tab)
    cat("\nUsing Fisher's Exact Test (some expected counts < 5)\n")
  } else {
    test <- chi
    cat("\nUsing Chi-squared Test\n")
  }
  print(test)
  
  # 3. Association strength (Cramér’s V)
  assoc <- assocstats(tab)
  cat("\nCramér’s V:", assoc$cramer, "\n\n")
  
  # 4. Standardized residuals
  if(exists("chi") && !is.null(chi$residuals)) {
    resid <- chi$residuals
    cat("Standardized residuals (cells > |2| are interesting):\n")
    print(round(resid, 2))
    
    # Heatmap of residuals
    corrplot(resid, is.cor = FALSE, method = "color", 
             addCoef.col = "black", tl.col = "black", 
             tl.srt = 45, cl.pos = "b", number.cex = 0.8)
  }
}
#Coding complete_df
excel_path <- here::here("02_Input", "Label_graph_dri.xlsx")  # Replace with your actual file path

# Get sheet names
sheet_names <- excel_sheets(excel_path)

# Read all sheets into a named list
survey_labels <- map(setNames(sheet_names, sheet_names), 
                     ~read_excel(excel_path, sheet = .x))

common_vars <- intersect(names(complete_df), names(survey_labels))

complete_coded <- complete_df
for (var in common_vars) {
  # Get the code-to-label mapping for the current variable
  code_mapping <- survey_labels[[var]] %>%
    select(Code, French)  # Note: Now Code is first (the key for joining)
  
  # Join to replace codes with French labels
  complete_coded <- complete_coded %>%
    left_join(code_mapping, by = setNames("Code", var)) %>%  # Match codes to labels
    mutate(!!var := French) %>%  # Overwrite code column with labels
    select(-French)  # Drop the temporary French label column
}




# Run chi-squared for each pair
vars <- intersect(names(complete_coded), Crosssigni$Code)
complete_analysis <- complete_coded[, vars]
pairs <- combn(names(complete_analysis), 2, simplify = FALSE)
results <- map_dfr(pairs, \(v) {
  x <- complete_coded[[v[1]]]
  y <- complete_coded[[v[2]]]
  tbl <- table(x, y)
  test <- suppressWarnings(chisq.test(tbl))
  tibble(
    var1 = v[1],
    var2 = v[2],
    p_value = test$p.value,
    statistic = test$statistic
  )
})


results <- results %>% arrange(p_value)
significant_results <- subset(results, p_value < 0.05)



#Cramer's v and residual workflow for loop

for(i in 1:nrow(significant_results)) {
  
  variable_1 <- significant_results$var1[i]
  variable_2 <- significant_results$var2[i]
  
  # Print a header for each pair
  cat("\n\n")
  cat("============================================================\n")
  cat("Analysis for Pair:", i, "of", nrow(significant_results), "\n")
  cat("Variable 1:", variable_1, "\n")
  cat("Variable 2:", variable_2, "\n")
  cat("============================================================\n")
  
  # Use tryCatch to run the function and handle any errors
  tryCatch({
    # Attempt to run the function for this pair
    cat_assoc(df = complete_coded, var1 = variable_1, var2 = variable_2)
    
  }, error = function(e) {
    # This block runs only if an error occurs
    cat("*** ERROR for this pair: ", e$message, "***\n")
    cat("Skipping to the next pair.\n")
  }, warning = function(w) {
    # This block runs only if a warning occurs (optional)
    cat("*** WARNING: ", w$message, "***\n")
  })
  
  # Add a pause between plots (optional)
  if(i < nrow(significant_results)) {
    readline(prompt = "Press [Enter] to see the next analysis...")
  }
}

#Individual cat_assoc
cat_assoc(complete_coded, "H3", "P8")