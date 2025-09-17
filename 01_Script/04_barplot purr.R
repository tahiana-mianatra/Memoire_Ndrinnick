#Input : Labeled_df (with or without mc question), metadata = Label_graph_dri
#Output : Barplot for all selected variables on common_var3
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

common_vars2 <- intersect(names(complete_coded), metadata$Variable)


setwd(here::here("04_Graphic_output", "Univariable_barplot"))
common_vars3 <- intersect(names(survey), metadata$Variable)
walk(common_vars3, ~ {
  # Get metadata for the current variable
  var_meta <- metadata %>% filter(Variable == .x)
  
  if (nrow(var_meta) == 0) {
    warning("Skipping ", .x, ": no metadata found.")
    return()
  }
  
  # Calculate percentages
  var_percentages <- complete_coded %>%
    count(!!sym(.x)) %>%
    mutate(percentage = n / sum(n) * 100)
  
  # Generate plot with fixed 100% scale
  p <- ggplot(var_percentages, aes(x = reorder(!!sym(.x), percentage), 
                                   y = percentage )) +
    geom_bar(stat = "identity", fill = "steelblue") +
    coord_flip() +
    geom_text(
      data = var_percentages %>% 
        mutate(
          text_color = ifelse(percentage < 5, "red", "white"),
          text_hjust = ifelse(percentage < 5, -0.1, 1.1),
          text_size = ifelse(percentage < 5, 4.5, 4)  # Larger for small %
        ),
      aes(
        label = sprintf("%.1f%%", percentage),
        color = text_color,
        hjust = text_hjust
      ),
      size = 4,  # Fallback size
      show.legend = FALSE
    ) +
    scale_color_identity() + # Ensures color values are used as-is
    scale_y_continuous(limits = c(0, 100),  # Force 0-100% scale
                       breaks = NULL,
                       expand = c(0, 0)
    ) +
    labs(
      x = "",
      y = "",
      title = var_meta$Titre
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      panel.grid = element_blank(),
      axis.text.x = element_blank(),
      axis.text.y = element_text(face = "bold", colour = "black"), # Fixed: Added closing parenthesis
      legend.position = "none" # Fixed: This line must end with a comma if you add more theme elements later
    )
  
  ggsave(
    filename = paste0(.x, ".png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
}) # <-- The function ends here. The extra '}' you had is removed.
