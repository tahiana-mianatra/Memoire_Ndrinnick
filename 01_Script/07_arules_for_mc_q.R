library(tidyverse)
library(arules)
library(here)
library(readxl)
#Not yet working well but was design to prevent a confusion between same answer from
#different variables
#(note, usual read.csv() won’t do, as it expects equal number of data points per row.)

#We start with the multiple choice dataframe
mc_eng <-read_excel(here::here("03_Df_output", "mc_q_eng.xlsx"))
# 1. Extract and clean the P6 column
p6_items <- mc_eng$P6

# Remove any existing quotes and trim whitespace
p6_items <- gsub('"', '', p6_items)
p6_items <- trimws(p6_items)

# Remove empty/NA values (keeps row alignment)
p6_items[is.na(p6_items) | p6_items == ""] <- "" # Or use NA if you prefer

# 2. Create the clean file path
clean_path <- here::here("03_Df_output", "p6_clean.csv")

# 3. Write the clean file WITHOUT headers, quotes, or row names
writeLines(p6_items, con = clean_path)

# 4. Verify the file was written correctly
cat("File written to:", clean_path, "\n")
cat("First 5 lines of clean file:\n")
print(readLines(clean_path, n = 5))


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

#Now we  have to learn how do keep id during read.transaction
#Actually no designed command to do that

if (nrow(df_binary_numeric) == nrow(mc_eng)) {
  # 5. Attach IDs as transaction metadata
  mc_P6_with_id <- data.frame(id = mc_eng$id, df_binary_numeric)
  print("IDs successfully attached!")
} else {
  stop(paste("Row mismatch!", nrow(df_binary_numeric), 
             "IDs:", nrow(mc_eng)))
}
