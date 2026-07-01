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

# 6. Plot age distribution stratified by kidney health status
ggplot(data = clean_data, aes(x = Age, fill = Target)) +
  geom_density(alpha = 0.5) +
  labs(
    title = "Age Distribution by Kidney Health Status",
    x = "Age (Years)",
    y = "Density",
    fill = "Health Status"
  ) +
  theme_minimal()

# 7. Boxplot to compare Blood Pressure across health statuses
ggplot(data = clean_data, aes(x = Target, y = Systolic_BP, fill = Target)) +
  geom_boxplot(alpha = 0.7) +
  labs(
    title = "Systolic Blood Pressure by Kidney Health Status",
    x = "Health Status",
    y = "Systolic Blood Pressure (mmHg)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
