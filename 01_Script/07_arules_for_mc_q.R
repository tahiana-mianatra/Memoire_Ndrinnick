library(tidyverse)
library(arules)
library(here)
#Not yet working well but was design to prevent a confusion between same answer from
#different variables

##I will add the cleaning process
# Read as raw text
csv_path <- here::here("03_Df_output", "t_lang_eng.csv")
raw_text <- readLines(csv_path)

# Remove all quotes
clean_text <- gsub('"', '', raw_text)

# Save cleaned version
clean_path <- here::here("03_Df_output", "t_lang_eng_clean.csv")
writeLines(clean_text, clean_path)

# Now read with read.transactions
trans_eng <- read.transactions(
  clean_path,
  skip = 1,
  format = "basket",
  sep = ";",
  rm.duplicates = TRUE
)
summary(trans_eng)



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