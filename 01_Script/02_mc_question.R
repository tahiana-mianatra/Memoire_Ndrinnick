#Input: Survey from google form: one in english and one in french
#Output : Binary df for each modality of answer for every mc question
#Output 2 : Barplot for univariable analysis for mc_question
#Load library
library(here)
library(readxl)
library(tidyverse)
library(openxlsx)
#Load Input
survey_eng <- readr::read_csv(here::here("02_Input", "survey_eng.csv"))
survey_fr <- readr::read_csv(here::here("02_Input", "survey_fr.csv"))
survey_mc_less <- read_excel(here::here("03_Df_output", "without_mc_df.xlsx"))
#Dealing with mc question
excel_path <- here::here("02_Input", "Map_to_code.xlsx") # Replace with your actual file path

# Get sheet names
sheet_names <- excel_sheets(excel_path)

# Read all sheets into a named list
survey_labels <- map(setNames(sheet_names, sheet_names), 
                     ~read_excel(excel_path, sheet = .x))

# If you need to convert from tibble to dataframe (not always necessary)
survey_labels <- map(survey_labels, as.data.frame)




#Change both header into code
survey_fr <- survey_fr %>%
  rename_with(~ survey_labels$Quest$Code, 
              .cols = names(survey_fr))
survey_eng <- survey_eng %>%
  rename_with(~ survey_labels$Quest$Code, 
              .cols = names(survey_eng))
#Create id
survey_eng <- survey_eng %>%
  mutate(id = paste("E", 1:n(), sep="")) %>%
  relocate(id, .before = P1)
survey_fr <- survey_fr %>%
  mutate(id = paste("F", 1:n(), sep="")) %>%
  relocate(id, .before = P1)
#Remove all of the Multiple choice question &  TT
survey_eng <- survey_eng %>%
  select(id, P6, A2, A3)
survey_fr <- survey_fr %>%
  select(id, P6, A2, A3)



# 1. Find maximum number of splits needed
max_splits <- survey_fr %>%
  select(-id) %>%
  mutate(across(everything(), ~str_count(., ";") + 1)) %>%
  summarise(across(everything(), max, na.rm = TRUE)) %>%
  max()

# 2. Split each variable separately with proper names
split_var <- function(data, var, n_splits) {
  data %>%
    select(id, all_of(var)) %>%
    separate(
      col = all_of(var),
      into = paste0(var, "_", 1:n_splits),
      sep = ";",
      fill = "right"
    ) %>%
    mutate(across(starts_with(var), trimws)) %>%
    mutate(across(starts_with(var), ~na_if(., "")))
}

# 3. Apply to all variables and join
survey_fr_split <- reduce(
  map(c("P6", "A2", "A3"), ~split_var(survey_fr, .x, max_splits)),
  left_join,
  by = "id"
)
#Same for english
max_splits <- survey_eng %>%
  select(-id) %>%
  mutate(across(everything(), ~str_count(., ";") + 1)) %>%
  summarise(across(everything(), max, na.rm = TRUE)) %>%
  max()

# 2. Split each variable separately with proper names
split_var <- function(data, var, n_splits) {
  data %>%
    select(id, all_of(var)) %>%
    separate(
      col = all_of(var),
      into = paste0(var, "_", 1:n_splits),
      sep = ";",
      fill = "right"
    ) %>%
    mutate(across(starts_with(var), trimws)) %>%
    mutate(across(starts_with(var), ~na_if(., "")))
}

# 3. Apply to all variables and join
survey_eng_split <- reduce(
  map(c("P6", "A2", "A3"), ~split_var(survey_eng, .x, max_splits)),
  left_join,
  by = "id"
)

#Coding all variables
# Get list of variables that exist in both Survey_eng and survey_labels
common_vars <- intersect(names(survey_eng), names(survey_labels))
#English
for (var in common_vars) {
  # Find all columns that start with this variable name followed by underscore
  var_columns <- grep(paste0("^", var, "_\\d+$"), names(survey_eng_split), value = TRUE)
  
  if (length(var_columns) > 0) {
    # Get the code mapping for this variable
    code_mapping <- survey_labels[[var]] %>%
      select(English, Code)
    
    # Process each column that matches the pattern
    for (col_name in var_columns) {
      survey_eng_split <- survey_eng_split %>%
        left_join(code_mapping, by = setNames("English", col_name)) %>%
        mutate(!!col_name := Code) %>%  # Replace with coded values
        select(-Code)  # Remove the temporary Code column
    }
  }
}
#French
for (var in common_vars) {
  # Find all columns that start with this variable name followed by underscore
  var_columns <- grep(paste0("^", var, "_\\d+$"), names(survey_fr_split), value = TRUE)
  
  if (length(var_columns) > 0) {
    # Get the code mapping for this variable
    code_mapping <- survey_labels[[var]] %>%
      select(French, Code)
    
    # Process each column that matches the pattern
    for (col_name in var_columns) {
      survey_fr_split <- survey_fr_split %>%
        left_join(code_mapping, by = setNames("French", col_name)) %>%
        mutate(!!col_name := Code) %>%  # Replace with coded values
        select(-Code)  # Remove the temporary Code column
    }
  }
}


#Binding the two dataframe (not the same structure so need to be flexible)
survey_split <- bind_rows(survey_eng_split, survey_fr_split)

#Converting into binary

patterns <- list(
  P6 = 6,   # P6 variables have values 1-6
  A2 = 10,   # Q7 variables have values 1-10
  A3 = 6    # R3 variables have values 1-6
)
id_and_other_vars <- survey_split %>% 
  select(id, where(~!any(str_detect(names(survey_split), 
                                    paste0("^", names(patterns), "_", collapse = "|")))))
         
  # Process each pattern separately and then join back
 process_pattern <- function(data, pattern, max_val) {
     data %>%
     select(id, starts_with(pattern)) %>%
     pivot_longer(cols = -id,
                          names_to = "question",
                          values_to = "response",
                          values_drop_na = TRUE) %>%
             mutate(response = as.integer(response)) %>%
             distinct(id, response) %>%  # Remove duplicates
             mutate(value = 1) %>%
             complete(id, response = 1:max_val, fill = list(value = 0)) %>%
             pivot_wider(names_from = response,
                         names_prefix = paste0(pattern, "_"),
                         values_from = value) %>%
             group_by(id) %>%
             summarise(across(starts_with(pattern), max), .groups = "drop")
         }
         
# Process all patterns and join with original non-pattern variables
pattern_results <- map2(names(patterns), patterns, ~process_pattern(survey_split, .x, .y))
         
split_final <- reduce(pattern_results, full_join, by = "id") %>%
           left_join(id_and_other_vars, by = "id")

complete_df <- survey_mc_less %>%
  left_join(split_final, by = "id")

write.xlsx(survey, here::here("03_Df_output","complete_df.xlsx"))

#Part 2 getting simple analysis graphics

#Simple analysis of each variables
split_final$num_languages <- rowSums(split_final[, c("P6_1", "P6_2", "P6_3", "P6_4", "P6_5", "P6_6")])
average_languages <- mean(split_final$num_languages, na.rm = TRUE)
print(paste("Average number of languages spoken:", round(average_languages, 2)))

# Calculate the proportion for each language option
n_respondents <- nrow(split_final) # Total number of people  

language_props <- split_final %>%
  select(starts_with("P6_")) %>% # Select all P6 columns
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE) / n_respondents)) %>%
  pivot_longer(cols = everything(), names_to = "Language_Option", values_to = "Proportion")

# First, let's make the data for the plot more readable.
# Assuming you know what each P6_1, P6_2, etc., represents, you can create a lookup vector.
language_names <- c(
  P6_1 = "Français",
  P6_2 = "Anglais",
  P6_3 = "Allemand",
  P6_4 = "Italien",
  P6_5 = "Espagnol",
  P6_6 = "Malagasy"
)

# Now create the plot data, converting proportions to percentages
plot_data <- language_props %>%
  mutate(
    Language = factor(Language_Option, levels = Language_Option[order(Proportion)]),
    Language = recode(Language, !!!language_names), # Apply the name mapping
    Percentage = Proportion * 100
  )

p <- ggplot(plot_data, aes(x = reorder(Language, Percentage), y = Percentage, fill = Language)) +
  geom_col(show.legend = FALSE) + # Use columns (bars)
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), # Add label
            hjust = -0.1, # Nudge text to the right end of the bar
            color = "black",
            size = 5,
            fontface = "bold") +
  coord_flip() + # Flip coordinates to make bars horizontal
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.05)))+
  labs(
    title = "Proportion des répondants parlant chaque langue",
    x = NULL,  # Remove x-axis label as it's obvious
    y = "Pourcentage des répondants (%)"
  ) +
  theme_minimal() + # Use a clean theme
  theme(plot.title = element_text(hjust = 0.5),# Center the title
        panel.grid = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(face = "bold", colour = "black"))
print(p)
ggsave(here::here("04_Graphic_output","Mc_question", "Graphilanguage.png"),plot = p, width = 10, height = 6, dpi = 600)

#A2
split_final$num_important <- rowSums(split_final[, c("A2_1", "A2_2", "A2_3", "A2_4", "A2_5", "A2_6", "A2_7", "A2_8", "A2_9", "A2_10")])
average_important <- mean(split_final$num_important, na.rm = TRUE)
print(paste("Average number of important criteria:", round(average_important, 2)))

#Now compute data for ggplot
important_props <- split_final %>%
  select(starts_with("A2_")) %>% # Select all A2 columns
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE) / n_respondents)) %>%
  pivot_longer(cols = everything(), names_to = "Important_Option", values_to = "Proportion")

important_names <- c(
  A2_1 = "Prix abordable",
  A2_2 = "Chauffeur professionnel",
  A2_3 = "Véhicule récent et propre",
  A2_4 = "Sécurité / assurance",
  A2_5 = "Chauffeur parlant votre langue",
  A2_6 = "Service client réactif",
  A2_7 = "Réservation en ligne facile",
  A2_8 = "Paiement électronique",
  A2_9 = "Service flexible (annulation/modification facile)",
  A2_10 = "Confort, conseil, flexibilité pour les itinéraires, horaires, etc"
)

plot_data <-important_props %>%
  mutate(
   Important = factor(Important_Option, levels = Important_Option[order(Proportion)]),
    Important = recode(Important, !!!important_names), # Apply the name mapping
    Percentage = Proportion * 100
  )

#ggplot
g <- ggplot(plot_data, aes(x = reorder(Important, Percentage), y = Percentage)) +
  geom_col(show.legend = FALSE, fill = "steelblue") + # Use columns (bars)
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), # Add label
            hjust = -0.1, # Nudge text to the right end of the bar
            color = "black",
            size = 5,
            fontface = "bold") +
  coord_flip() + # Flip coordinates to make bars horizontal
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.05)))+
  labs(
    title = "Les critères les plus importants",
    x = NULL,  # Remove x-axis label as it's obvious
    y = "Pourcentage des répondants (%)"
  ) +
  theme_minimal() + # Use a clean theme
  theme(plot.title = element_text(hjust = 0.5),# Center the title
        panel.grid = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(face = "bold", colour = "black"))
print(g)
ggsave(here::here("04_Graphic_output","Mc_question","criteria.png"),plot = g, width = 10, height = 6, dpi = 600)

#A3
split_final$num_package <- rowSums(split_final[, c("A3_1", "A3_2", "A3_3", "A3_4", "A3_5", "A3_6")])
average_package <- mean(split_final$num_package, na.rm = TRUE)
print(paste("Average number of important criteria:", round(average_package, 2)))

#Now compute data for ggplot
package_props <- split_final %>%
  select(starts_with("A3_")) %>% # Select all A3 columns
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE) / n_respondents)) %>%
  pivot_longer(cols = everything(), names_to = "Package_Option", values_to = "Proportion")

Package_names <- c(
  A3_1 = "Location + Guide touristique",
  A3_2 = "Location + Hébergement",
  A3_3 = "Location + Circuit complet",
  A3_4 = "Location + Transfert aéroport",
  A3_5 = "Non",
  A3_6 = "Peut-être"
)

plot_data <-package_props %>%
  mutate(
    Package = factor(Package_Option, levels = Package_Option[order(Proportion)]),
    Package = recode(Package, !!!Package_names), # Apply the name mapping
    Percentage = Proportion * 100
  )

#ggplot
k <- ggplot(plot_data, aes(x = reorder(Package, Percentage), y = Percentage)) +
  geom_col(show.legend = FALSE, fill = "steelblue") + # Use columns (bars)
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), # Add label
            hjust = -0.1, # Nudge text to the right end of the bar
            color = "black",
            size = 5,
            fontface = "bold") +
  coord_flip() + # Flip coordinates to make bars horizontal
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.05)))+
  labs(
    title = "Les packages souhaités",
    x = NULL,  # Remove x-axis label as it's obvious
    y = "Pourcentage des répondants (%)"
  ) +
  theme_minimal() + # Use a clean theme
  theme(plot.title = element_text(hjust = 0.5),# Center the title
        panel.grid = element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_text(face = "bold", colour = "black"))
print(k)
ggsave(here::here("04_Graphic_output","Mc_question","package.png"),plot = k, width = 10, height = 6, dpi = 600)
