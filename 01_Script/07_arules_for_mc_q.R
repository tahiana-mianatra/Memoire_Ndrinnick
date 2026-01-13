library(dplyr)
#Not yet working well but was design to prevent a confusion between same answer from
#different variables
questions <- c("P6", "A2", "A3")

df_prefixed_fr <- survey_fr %>%
  mutate(across(
    all_of(questions),
    ~ ifelse(
      is.na(.),
      NA,
      paste0(cur_column(), "_", .)
    )
  ))

df_prefixed_eng <- survey_eng %>%
  mutate(across(
    all_of(questions),
    ~ ifelse(
      is.na(.),
      NA,
      paste0(cur_column(), "_", .)
    )
  ))

library(arules)

trans_eng <- read.transactions(
  here::here("03_Df_output", "t_lang_eng.csv"),
  sep = ";",
  rm.duplicates = TRUE
)

df_simple <- as(as(trans_eng, "matrix"), "data.frame")


# Convert transactions to a binary matrix (TRUE/FALSE for item presence)
binary_matrix <- as(trans_eng, "matrix")

# Convert the matrix to a proper data frame
# This creates columns with logical (TRUE/FALSE) values
df_binary <- as.data.frame(as.matrix(binary_matrix))

# Convert TRUE/FALSE to 1/0 if needed for other software
df_binary_numeric <- as.data.frame(apply(df_binary, 2, as.integer))

# View the structure
head(df_binary, 3)
dim(df_binary)