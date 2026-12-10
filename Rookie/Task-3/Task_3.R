
# ============================================================
# NEXTLEVR INTERNSHIP: DATA CLEANING PROJECT
# Dataset: Superstore
# ============================================================


# 1. LOAD PACKAGES

library(tidyverse)
library(lubridate)
library(openxlsx)


# 2. IMPORT DATASET

superstore_data <- read.csv(
  file.choose(),
  stringsAsFactors = FALSE
)


# 3. INITIAL DATA INSPECTION

# View the dataset
View(superstore_data)

# Check the number of rows and columns
dim(superstore_data)

# Inspect column names and data types
str(superstore_data)

# Preview the first few records
head(superstore_data)

# Check for missing values in each column
colSums(is.na(superstore_data))

# Count exact duplicate rows
sum(duplicated(superstore_data))


# 4. CREATE A DATA CLEANING LOG

cleaning_log <- data.frame(
  Step = character(),
  Action = character(),
  Records_Affected = integer(),
  Explanation = character()
)


# 5. STANDARDISE DATE FORMATS

# Convert Order.Date and Ship.Date into Date format

superstore_data$Order.Date <- dmy(
  superstore_data$Order.Date
)

superstore_data$Ship.Date <- dmy(
  superstore_data$Ship.Date
)

# Verify date conversion
str(superstore_data$Order.Date)
str(superstore_data$Ship.Date)

# Check whether any dates failed to convert
sum(is.na(superstore_data$Order.Date))
sum(is.na(superstore_data$Ship.Date))

# Check for shipping dates before order dates
sum(
  superstore_data$Ship.Date <
    superstore_data$Order.Date,
  na.rm = TRUE
)

# Record date standardisation in the cleaning log

cleaning_log <- rbind(
  cleaning_log,
  data.frame(
    Step = "Date Standardisation",
    Action = "Converted Order.Date and Ship.Date",
    Records_Affected = nrow(superstore_data),
    Explanation = "Converted character date values into standard Date format using dmy()."
  )
)


# 6. INVESTIGATE POSSIBLE DUPLICATES

# Check for repeated Order.ID and Product.ID combinations

duplicate_orders <- superstore_data %>%
  count(Order.ID, Product.ID) %>%
  filter(n > 1)

# Identify the corresponding records

possible_duplicates <- superstore_data %>%
  semi_join(
    duplicate_orders,
    by = c("Order.ID", "Product.ID")
  ) %>%
  arrange(Order.ID, Product.ID)

# Display possible duplicate records

options(na.print = "NA")

View(possible_duplicates)

# Summarise repeated order-product combinations

possible_duplicates %>%
  group_by(Order.ID, Product.ID) %>%
  summarise(
    Number_of_Rows = n(),
    Different_Sales_Values = n_distinct(Sales),
    Total_Sales = sum(Sales),
    .groups = "drop"
  )


# 7. CHECK FOR MISSING POSTAL CODES

# Identify records with missing postal codes

missing_postal_codes <- superstore_data %>%
  filter(is.na(Postal.Code))

# Count missing postal codes

nrow(missing_postal_codes)

# Inspect the affected records

View(missing_postal_codes)

# Check whether postal codes can be identified
# from the available Burlington, Vermont records

superstore_data %>%
  filter(
    City == "Burlington",
    State == "Vermont"
  ) %>%
  count(Postal.Code)

# Record missing-value assessment in the cleaning log

cleaning_log <- rbind(
  cleaning_log,
  data.frame(
    Step = "Missing Value Assessment",
    Action = "Identified missing postal codes",
    Records_Affected = 11,
    Explanation = "11 postal codes were missing for Burlington, Vermont. Values were retained as NA because no reliable replacement was available."
  )
)


# 8. CHECK CATEGORICAL DATA FOR SPELLING AND CONSISTENCY

categorical_cols <- c(
  "Ship.Mode",
  "Segment",
  "Country",
  "City",
  "State",
  "Region",
  "Category",
  "Sub.Category"
)

# Display unique values in each categorical column

lapply(
  superstore_data[categorical_cols],
  function(x) sort(unique(x))
)


# 9. CHECK FOR EXTRA SPACES IN CATEGORICAL COLUMNS

# Identify values that contain leading or trailing spaces

whitespace_check <- lapply(
  superstore_data[categorical_cols],
  function(x) {
    unique(x[!is.na(x) & x != trimws(x)])
  }
)

whitespace_check


# 10. CHECK THE CLEANED DATASET

# Check dimensions
dim(superstore_data)

# Check data types
str(superstore_data)

# Check missing values
colSums(is.na(superstore_data))

# Check exact duplicate rows
sum(duplicated(superstore_data))


# 11. VIEW THE CLEANING LOG

View(cleaning_log)

print(cleaning_log)


# 12. RECORD DUPLICATE ASSESSMENT

cleaning_log <- rbind(
  cleaning_log,
  data.frame(
    Step = "Duplicate Assessment",
    Action = "Investigated exact and potential duplicate records",
    Records_Affected = 0,
    Explanation = "No exact duplicate rows were identified. Eight repeated Order.ID and Product.ID combinations were investigated and retained because repeated combinations alone do not establish duplicate transactions."
  )
)


# 13. RECORD CATEGORICAL DATA ASSESSMENT

cleaning_log <- rbind(
  cleaning_log,
  data.frame(
    Step = "Categorical Data Assessment",
    Action = "Checked spelling, capitalisation and whitespace",
    Records_Affected = 0,
    Explanation = "No spelling, capitalisation or leading/trailing whitespace inconsistencies were identified in the inspected categorical columns."
  )
)


# 14. FINAL DATA QUALITY CHECK

# Check dataset dimensions
dim(superstore_data)

# Check missing values
colSums(is.na(superstore_data))

# Check exact duplicate rows
sum(duplicated(superstore_data))

# Check date formats
str(superstore_data$Order.Date)
str(superstore_data$Ship.Date)

# Display completed cleaning log
print(cleaning_log)

# Open cleaning log
View(cleaning_log)


# 15. EXPORT CLEANED DATASET AND CLEANING LOG

# Create Excel workbook with two sheets

write.xlsx(
  list(
    Cleaned_Data = superstore_data,
    Cleaning_Log = cleaning_log
  ),
  file = "NextLevr_Cleaned_Superstore.xlsx",
  overwrite = TRUE
)

# Confirm that the file was created

file.exists("NextLevr_Cleaned_Superstore.xlsx")
