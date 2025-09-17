#Input: Survey from google form: one in english and one in french
#Output: A coded_survey that merge the two without mc_question
#Output 2 : Accessory, combined with mc_question: we got the complete_df
# Load necessary packages
library(here)
library(tidyverse)
library(openxlsx)
library(readxl)
#Load Input
survey_eng <- readr::read_csv(here::here("02_Input", "survey_eng.csv"))
survey_fr <- readr::read_csv(here::here("02_Input", "survey_fr.csv"))


# Read all sheets into a list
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

#Changing english to code
# Create a copy of the original data
survey_eng_coded <- survey_eng
survey_fr_coded <- survey_fr
# Get list of variables that exist in both Survey_eng and survey_labels
common_vars <- intersect(names(survey_eng), names(survey_labels))

for (var in common_vars) {
  code_mapping <- survey_labels[[var]] %>%
    select (English, Code)
  
  survey_eng_coded <- survey_eng_coded %>%
    left_join(code_mapping, by = setNames("English", var)) %>%
    select(-all_of(var)) %>%  # Remove the original text column
    rename(!!var := Code)  # Rename Code column to original variable name
}

for (var in common_vars) {
  code_mapping <- survey_labels[[var]] %>%
    select (French, Code)
  
  survey_fr_coded <- survey_fr_coded %>%
    left_join(code_mapping, by = setNames("French", var)) %>%
    select(-all_of(var)) %>%  # Remove the original text column
    rename(!!var := Code)  # Rename Code column to original variable name
}

#Create id
survey_eng_coded <- survey_eng_coded %>%
  mutate(id = paste("E", 1:n(), sep="")) %>%
  relocate(id, .before = P1)
survey_fr_coded <- survey_fr_coded %>%
  mutate(id = paste("F", 1:n(), sep="")) %>%
  relocate(id, .before = P1)
#Remove all of the Multiple choice question &  TT
survey_eng_coded <- survey_eng_coded %>%
  select(-TT, -P6, -A2, -A3)
survey_fr_coded <- survey_fr_coded %>%
  select(-TT, -P6, -A2, -A3)




#Combine the two data
one_survey <- rbind(survey_eng_coded, survey_fr_coded)
survey <- one_survey
write.xlsx(survey, here::here("03_Df_output","without_mc_df.xlsx"))

#Combine with mc_question
#Input: + mc_question
complete_df <- survey %>%
  left_join(unique_value, by = "id")

