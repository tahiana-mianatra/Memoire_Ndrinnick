#Input : complete df, Label_graph_dri
#Output : Cross variable barplot function that we can customize
#Load library
library(here)
library(readxl)
library(tidyverse)
library(openxlsx)
#Load Input
complete_df <- read_excel(here::here("03_Df_output", "complete_df.xlsx"))
metadata <- read_excel(here::here("02_Input", "Label_graph_dri.xlsx"), sheet = "Legend_graph")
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

#Cross Budget Profile
#Significant result : Style of traveling & Prefered_length_of_stay xDiscover Madagascar
setwd(here::here("04_Graphic_output", "Bivariable_barplot"))
complete_coded <- complete_coded %>%
mutate(P8 = factor(P8,
                   levels = c("Recommandation d’un proche", "Agence de voyage", "Internet", "Médias", "Travail", "Famille sur place", "Mission chrétienne", "Désire de visiter", "Racine malagasy"),
                   ordered = TRUE))
complete_coded <- complete_coded %>%
  mutate(P5 = factor(P5,
                     levels = c("Seul", "En couple", "En famille", "En groupe d’amis"),
                     ordered = TRUE))
complete_coded <- complete_coded %>%
  mutate(H3 = factor(H3,
                     levels = c("Moins d’une semaine", "1 à 2 semaines", "Plus de 2 semaines"),
                     ordered = TRUE))
common_vars3 <- c("P5", "H3")
walk(common_vars3, ~ {
  # Get metadata for the current variable
  var_meta <- metadata %>% filter(Variable == .x)
  
  df_plot <- complete_coded %>%
    count(!!sym(.x), P8) %>%
    group_by(!!sym(.x)) %>%
    mutate(prop = n / sum(n),
           label = scales::percent(prop, accuracy = 1))
  
  p <- ggplot(df_plot, aes(x = !!sym(.x), y = prop, fill = P8)) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label),
              position = position_stack(vjust = 0.5),
              color = "white", size = 3) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(
      values = c(
        "Recommandation d’un proche"    = "#1b9e77",
        "Agence de voyage"  = "#d95f02",
        "Internet"  = "#7570b3",
        "Médias" = "#e7298a",
        "Travail"    = "#66a61e",
        "Mission chrétienne" = "#440E03",
        "Désire de visiter" = "#2749F5",
        "Racine malagasy" = "#E6AB02")
      )+
    labs(
      x = var_meta$Titre,
      y = "Part de répondant",
      fill = "Decouverte Madagascar"
    ) +
    theme_minimal()
  
  ggsave(
    filename = paste0(.x, "xP8.png"),
    plot = p,
    width = 10,
    height = 6,
    dpi = 600
  )
})

