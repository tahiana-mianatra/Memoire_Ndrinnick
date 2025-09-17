#Input : Labeled_df (with or without mc question), metadata = Label_graph_dri
#Output : Piechart for all selected variables on common_var3
#Load library
library(here)
library(readxl)
library(tidyverse)
library(openxlsx)
#Load Input
survey <-read_excel(here::here("03_Df_output", "complete_df.xlsx"))
metadata <- read_excel(here::here("02_Input", "Label_graph_dri.xlsx"), sheet = "Legend_graph")

excel_path <- here::here("02_Input", "Label_graph_dri.xlsx") # Replace with your actual file path

# Get sheet names
sheet_names <- excel_sheets(excel_path)

# Read all sheets into a named list
survey_labels <- map(setNames(sheet_names, sheet_names), 
                     ~read_excel(excel_path, sheet = .x))
common_vars <- intersect(names(survey), names(survey_labels))
complete_coded <- survey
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

common_vars2 <- intersect(names(survey), metadata$Variable)


#Coding one_survey 
for (var in common_vars2) {
  # Get the code-to-label mapping for the current variable
  code_mapping <- survey_labels[[var]] %>%
    select(Code, French)  # Note: Now Code is first (the key for joining)

#Visu
#Loop ggplot
setwd(here::here("04_Graphic_output", "Univariable_pie_chart"))
common_vars3 <- intersect(names(survey), metadata$Variable)
walk(common_vars3, ~ {
  # Get metadata for the current variable
  var_meta <- metadata %>% filter(Variable == .x)
  
  # Skip if variable not found in metadata
  if (nrow(var_meta) == 0) {
    warning("Skipping ", .x, ": no metadata found.")
    return()
  }

  # Calculate percentages
  var_percentages <- complete_coded %>%
    count(!!sym(.x)) %>%  # Convert string to column name
    mutate(percentage = n / sum(n) * 100)
  
  # Generate plot
  p <- ggplot(var_percentages, aes(x = 1, y = percentage, fill = !!sym(.x))) +
    geom_bar(stat = "identity", width = 1) +
    coord_polar("y") +
    geom_text(
      aes(label = sprintf("%.1f%%", percentage)),
      position = position_stack(vjust = 0.5),
      color = "white",
      size = 4
    ) +
    labs(
      fill = var_meta$Legende,  # Dynamic legend from metadata
      title = var_meta$Titre    # Dynamic title from metadata
    ) +
    theme_void() +
    theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
  
  # Save plot
  ggsave(
    filename = paste0(.x, ".png"),  # e.g., "P1.png"
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
})}
