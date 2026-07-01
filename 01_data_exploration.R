# 1. Load Tidyverse data science tools
library(tidyverse)
library(gtsummary)

# 2. Import clinical data for CKD
raw_data <- read_csv("Training_CKD_dataset.csv")

# 3. Count missing values to avoid bias across all columns
raw_data %>% 
  summarise(across(everything(), ~ sum(is.na(.))))

# 4. Data Cleaning: Transform variables for a simplified analysis
# Note: 1 = Male, 0 = Female based on higher baseline biological creatinine levels found in our data exploration
clean_data <- raw_data %>%
  mutate(
    # Simplify the Target variable: if it contains "Healthy", call it "Healthy", otherwise "CKD"
    Target = if_else(str_detect(Target, "Healthy"), "Healthy", "CKD"),
    
    # Recode gender based on creatinine physiological levels
    Gender = if_else(Gender == 1, "Male", "Female")
  )

# 5. Generate a pristine Table 1 stratified by simplified health status
clean_data %>% 
  select(Target, Age, Gender, BMI, Diabetes, Hypertension) %>% 
  tbl_summary(by = Target)