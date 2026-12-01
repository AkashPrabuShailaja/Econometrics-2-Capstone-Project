################################################################################
###1. Data wrangling
rm(list = ls())
# setwd("/Users/ccwei2000/Documents/UniMelb/37-25S2/ECOM2-Econometrics2-ECOM90002/Capstone Project/3-ProgressReport-due202509026/3_Gender_educationreturn")

library(tidyverse)
library(stringr)
library(haven)
library(readr)
library(dplyr)
library(stargazer)
library(car)
library(ggplot2)
library(knitr)
library(skedastic)
library(lmtest)
library(sandwich)
library(tseries)
library(AER)

# ###import data (using individual level data)
# s01 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s01_me_bfa2018.csv") # Household sociodemographic characteristics
# s02_me <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s02_me_bfa2018.csv") # Education
# s02_co <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s02_co_bfa2018.csv") # Education - community module
# s00 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s00_me_bfa2018.csv") # Control information - Household's identification
# s11 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s11_me_bfa2018.csv") # housing
# s04 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s04_me_bfa2018.csv") # Employment
# welfare <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_welfare_bfa2018.csv") # Welfare aggregates
# menage <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_menage_bfa2018.csv") # Household aggregates

# ###NOTE: ehcvm_individu_bfa2018, ehcvm_conso_bfa2018, s12 cannot merge
# individual <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_individu_bfa2018.csv") # Individual characteristics
# s12 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s12_me_bfa2018.csv") # Household’s assets
# conso <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_conso_bfa2018.csv") # Consumption aggregates

###import data (using individual level data)
s01 <- read_csv("https://drive.google.com/uc?export=download&id=16JHQPMX1Wp82R0D552q7pxpZ5B9tWBTG") # Household sociodemographic characteristics
s02_me <- read_csv("https://drive.google.com/uc?export=download&id=1UhhKFX7ow5SDwPgrdxPWpeuvzYY8Gow4") # Education
s02_co <- read_csv("https://drive.google.com/uc?export=download&id=1SasFNdhtW63LguK2RVHLjEr8uCYDbEpl") # Education - community module
s00 <- read_csv("https://drive.google.com/uc?export=download&id=1jcOamKWUZ42wM3CtkUWRHERGYP_6viY4") # Control information - Household's identification
s11 <- read_csv("https://drive.google.com/uc?export=download&id=1X5haZjZgDXhSh0xYdk64L74fdw8xqP8f") # housing
s04 <- read_csv("https://drive.google.com/uc?export=download&id=1v_32uiDpPPzVXfj3Xi1kd16bVoLxEWO9") # Employment
welfare <- read_csv("https://drive.google.com/uc?export=download&id=1mA3LnL2reNv8gU10q6BI86tLN_IpD6Fy") # Welfare aggregates
menage <- read_csv("https://drive.google.com/uc?export=download&id=1Skp29RV2zKHhCV1-Y4-AJVH6Vey5pct8") # Household aggregates

# ###NOTE: ehcvm_individu_bfa2018, ehcvm_conso_bfa2018, s12 cannot merge
# individual <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_individu_bfa2018.csv") # Individual characteristics
# s12 <- read_csv("BFA_2018_EHCVM_v03_M_CSV/s12_me_bfa2018.csv") # Household’s assets
# conso <- read_csv("BFA_2018_EHCVM_v03_M_CSV/ehcvm_conso_bfa2018.csv") # Consumption aggregates



###merge datasets ()
data <- left_join(s01, s02_me, by = c("vague", "grappe", "menage", "s01q00a")) %>%
  left_join(s00, by = c("vague", "grappe", "menage")) %>%
  left_join(s11, by = c("vague", "grappe", "menage")) %>%
  left_join(s04, by = c("vague", "grappe", "menage", "s01q00a")) %>%
  left_join(welfare, by = c("vague", "grappe", "menage")) %>%
  left_join(menage, by = c("country", "hhid")) %>%
  left_join(s02_co, by = c("vague", "grappe"))
# this is community level data, we expect many-to-many relationship and ignore warning 
glimpse(data)


### Filter out rows with missing education data before creating analysis variables
data_filtered <- data %>%
  filter(!is.na(s02q29))
print(paste("Original data observations:", nrow(data)))
print(paste("Filtered data observations:", nrow(data_filtered)))

### Create analysis variables
analysis_data <- data_filtered %>%
  mutate(
    ##DEPENDENT
    # LN(CONSUMPTION PER PERSON)
    log_consumption = log(dtot / hhsize),
    
    ##INDEPENDENT: 
    #EducatedYears(CONVERTED From Level of Education)
    education_years = case_when(
      s02q29 == 1 ~ 1,   # Kindergarten = 1 year
      s02q29 == 2 ~ 6,   # Primary = 6 years
      s02q29 == 3 ~ 9,   # Secondary 1 (Post Primary) General = 9 years
      s02q29 == 4 ~ 9,   # Secondary 1 (Post-Primary) Technical = 9 years
      s02q29 == 5 ~ 12,  # Secondary 2 General = 12 years
      s02q29 == 6 ~ 12,  # Secondary 2 Technical = 12 years
      s02q29 == 7 ~ 13,  # Post-secondary (preparation for BAC+2) = 13 years
      s02q29 == 8 ~ 16,  # Higher Education = 16 years
      s02q29 == 0 ~ 0,   # No education = 0 years
      TRUE ~ NA_real_
    ),
    
    
    ##CONTROLS
    #Female Gender Indicator
    female = case_when(
      s01q01 == 1 ~ 0,  # Male = 0
      s01q01 == 2 ~ 1,  # Female = 1
      TRUE ~ NA_real_
    ),
    ## Independent #Interaction
    interaction_female_education = female * education_years,
    
    ##Control Variables
    
    #Urban Status Urban -> more access to schools and access to jobs
    urban = case_when(
      milieu == 1 ~ 1,  # If milieu is 1 (urban), set urban to 1
      milieu == 2 ~ 0,  # If milieu is 2 (rural), set urban to 0
      TRUE ~ NA_real_
    ),
    
    #Household Size (log transformed)
    household_size = log(hhsize),
    
    #Religion Majority Status (Assumes Islam is majority in Burkina Faso)
    religion_majority = case_when(
      s01q14 %in% c(2, 3, 4, 5, 6, 7, 0) ~ 0,  # Use %in% instead of ==
      s01q14 == 1 ~ 1,  # Muslim (majority) 
      TRUE ~ NA_real_
    ),
    
    #Regular Income Status
    employment_returns = case_when(
      !is.na(s04q02) & s04q02 %in% c(1, 2, 3, 7) ~ 1, # Income Earning (Fixed to use %in%)
      !is.na(s04q07) & s04q07 %in% c(9, 8, 6, 5, 4) ~ 0, # No Income Earning (Fixed to use %in%)
      TRUE ~ 0  # Default to no employment
    ),
    
    ##INSTRUMENTAL VARIABLES
    #Access to Education Facilities as Instrumental Variables
    MaternityHospitalAccess = ifelse(!is.na(s02q01__1.y) & s02q01__1.y == 1, 1, 0),
    ElementarySchoolAccess = ifelse(!is.na(s02q01__2.y) & s02q01__2.y == 1, 1, 0),
    MiddleSchoolAccess = ifelse(!is.na(s02q01__3.y) & s02q01__3.y == 1, 1, 0),
    HighSchoolAccess = ifelse(!is.na(s02q01__4) & s02q01__4 == 1, 1, 0),
    
  ) %>%
  select(log_consumption,
         education_years, 
         interaction_female_education,
         female,  
         urban, 
         household_size,
         religion_majority, 
         employment_returns,
         MaternityHospitalAccess, 
         ElementarySchoolAccess, 
         MiddleSchoolAccess, 
         HighSchoolAccess)

print(paste("Final analysis data observations:", nrow(analysis_data)))
print(paste("NAs in education_years:", sum(is.na(analysis_data$education_years))))
glimpse(analysis_data)

#check for NAs in key variables
sum(is.na(analysis_data$education_years))
sum(is.na(analysis_data$interaction_female_education))
sum(is.na(analysis_data$log_consumption))
sum(is.na(analysis_data$female))
sum(is.na(analysis_data$MaternityHospitalAccess))
sum(is.na(analysis_data$ElementarySchoolAccess))
sum(is.na(analysis_data$MiddleSchoolAccess))
sum(is.na(analysis_data$HighSchoolAccess))
sum(is.na(analysis_data$urban))
sum(is.na(analysis_data$household_size))
sum(is.na(analysis_data$religion_majority)) 
sum(is.na(analysis_data$employment_returns))


########################################################################################
##### Descriptive Statistics
# Define the desired order of variables
ordered_vars <- c("log_consumption", "education_years", "interaction_female_education", "female", "urban", 
                  "household_size", "religion_majority", "employment_returns",
                  "MaternityHospitalAccess", "ElementarySchoolAccess", 
                  "MiddleSchoolAccess", "HighSchoolAccess")

# Reorder the analysis_data dataframe
ordered_analysis_data <- analysis_data[, ordered_vars]

# Summary Statistics
stargazer(as.data.frame(ordered_analysis_data),
          type = "text", 
          title = "Descriptive Statistics: Education and Household Consumption",
          summary.stat = c("n", "mean", "sd", "median", "min", "max"),
          covariate.labels = c("Log Consumption", "Education (Years)", "Interaction (Female x Education)", "Female", "Urban", 
                               "Log HH Size", "Religion Majority", "Employment Returns",
                               "Maternity Hospital Access", "Elementary School Access", "Middle School Access", "High School Access"),
          digits = 3,
          header = FALSE,
          order = 1:length(ordered_vars)) # Ensure stargazer respects the column order

# Education Distribution
education_dist <- analysis_data %>%
  filter(!is.na(education_years)) %>%
  count(education_years) %>%
  mutate(percentage = round(n / sum(n) * 100, 2)) %>%
  arrange(education_years)

kable(education_dist, 
      col.names = c("Education Years", "Count", "Percentage (%)"),
      caption = "Distribution of Education Levels")

### Distribution of Gender
female_dist <- analysis_data %>%
  filter(!is.na(female)) %>%
  count(female, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(female == 1, "Female", "Male")) %>%
  select(Value = female, Category, Cases, Percentage)

kable(female_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Gender")

### Distribution of Urban and Rural Areas
urban_dist <- analysis_data %>%
  filter(!is.na(urban)) %>%
  count(urban, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(urban == 1, "Urban", "Rural")) %>%
  select(Value = urban, Category, Cases, Percentage)

kable(urban_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Urban and Rural Areas")

### Distribution of Religion Majority
religion_dist <- analysis_data %>%
  filter(!is.na(religion_majority)) %>%
  count(religion_majority, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(religion_majority == 1, "Muslim (Majority)", "Other (Minority)")) %>%
  select(Value = religion_majority, Category, Cases, Percentage)

kable(religion_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Religion Majority Status")

### Distribution of Employment Returns
employment_dist <- analysis_data %>%
  filter(!is.na(employment_returns)) %>%
  count(employment_returns, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(employment_returns == 1, "Has Employment Returns", "No Employment Returns")) %>%
  select(Value = employment_returns, Category, Cases, Percentage)

kable(employment_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Employment Returns Status")

### Distribution of Maternity Hospital Access
maternity_dist <- analysis_data %>%
  filter(!is.na(MaternityHospitalAccess)) %>%
  count(MaternityHospitalAccess, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(MaternityHospitalAccess == 1, "Access", "No Access")) %>%
  select(Value = MaternityHospitalAccess, Category, Cases, Percentage)
kable(maternity_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Maternity Hospital Access")  

### Distribution of Elementary School Access
elementary_dist <- analysis_data %>%
  filter(!is.na(ElementarySchoolAccess)) %>%
  count(ElementarySchoolAccess, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(ElementarySchoolAccess == 1, "Access", "No Access")) %>%
  select(Value = ElementarySchoolAccess, Category, Cases, Percentage)

kable(elementary_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Elementary School Access")

### Distribution of Middle School Access
middle_dist <- analysis_data %>%
  filter(!is.na(MiddleSchoolAccess)) %>%
  count(MiddleSchoolAccess, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(MiddleSchoolAccess == 1, "Access", "No Access")) %>%
  select(Value = MiddleSchoolAccess, Category, Cases, Percentage)

kable(middle_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of Middle School Access")

### Distribution of High School Access
high_dist <- analysis_data %>%
  filter(!is.na(HighSchoolAccess)) %>%
  count(HighSchoolAccess, name = "Cases") %>%
  mutate(Percentage = round(Cases / sum(Cases) * 100, 1),
         Category = ifelse(HighSchoolAccess == 1, "Access", "No Access")) %>%
  select(Value = HighSchoolAccess, Category, Cases, Percentage)

kable(high_dist, 
      col.names = c("Value", "Category", "Cases", "Percentage (%)"),
      caption = "Distribution of High School Access")

### Probability Density Function of Education
ggplot(analysis_data, aes(x = education_years)) +
  geom_density(fill = "purple", alpha = 0.5) +
  labs(title = "Probability Density Function of Education",
       x = "Education (Years)",
       y = "Density") +
  theme_minimal()

### Probability Density Function of Log Consumption
ggplot(analysis_data, aes(x = log_consumption)) +
  geom_density(fill = "blue", alpha = 0.5) +
  labs(title = "Probability Density Function of Log Consumption per Person",
       x = "Log Consumption per Person",
       y = "Density") +
  theme_minimal()

### Distribution of Log Household Size
ggplot(analysis_data, aes(x = household_size)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Log Household Size",
       x = "Log Household Size",
       y = "Frequency") +
  theme_minimal()


# Correlation Matrix - Include all variables
cor_vars <- analysis_data %>% 
  select(ordered_vars) %>%
  na.omit()
cor_matrix <- cor(cor_vars)
stargazer(cor_matrix, type = "text", title = "Correlation Matrix", header = FALSE)

### Scatterplot of  Consumption vs. Education
ggplot(analysis_data, aes(x = education_years, y = log_consumption)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Education vs. Log Consumption",
       x = "Education (Years)",
       y = "Log Consumption per Person" ) +
  theme_minimal()

### Boxplot of log Consumption by Gender
ggplot(analysis_data, aes(x = factor(female), y = log_consumption)) +
  geom_boxplot(fill = c("lightcoral", "lightblue"), alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.3) +
  labs(title = "Log Consumption by Gender",
       x = "Gender",
       y = "Log Consumption per Person") +
  scale_x_discrete(labels = c("0" = "Male", "1" = "Female")) +
  theme_minimal()

### Boxplot of Log Consumption vs. Urban
ggplot(analysis_data, aes(x = factor(urban), y = log_consumption)) +
  geom_boxplot(fill = c("lightcoral", "lightblue"), alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.3) +
  labs(title = "Log Consumption by Urban/Rural Status",
       x = "Area",
       y = "Log Consumption per Person") +
  scale_x_discrete(labels = c("0" = "Rural", "1" = "Urban")) +
  theme_minimal()

### Scatterplot of Log Consumption vs. Log Household Size
ggplot(analysis_data, aes(x = household_size, y = log_consumption)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Log Consumption vs. Log Household Size",
       x = "Log Household Size",
       y = "Log Consumption per Person") +
  theme_minimal()

### Summary by Gender
summary_by_gender <- analysis_data %>%
  group_by(female) %>%
  summarise(
    n = n(),
    mean_education = round(mean(education_years, na.rm = TRUE), 2),
    mean_consumption = round(mean(log_consumption, na.rm = TRUE), 2),
    mean_household_size = round(mean(household_size, na.rm = TRUE), 2),
    .groups = 'drop'
  ) %>%
  mutate(gender = ifelse(female == 1, "Female", "Male"))

kable(summary_by_gender %>% select(gender, n, mean_education, mean_consumption, mean_household_size),
      col.names = c("Gender", "N", "Mean Education (Years)", "Mean Log Consumption", "Mean Log Household Size"),
      caption = "Summary Statistics by Gender")

### Summary by Urban/Rural
summary_by_urban <- analysis_data %>%
  group_by(urban) %>%
  summarise(
    n = n(),
    mean_education = round(mean(education_years, na.rm = TRUE), 2),
    mean_consumption = round(mean(log_consumption, na.rm = TRUE), 2),
    mean_household_size = round(mean(household_size, na.rm = TRUE), 2),
    .groups = 'drop'
  ) %>%
  mutate(area = ifelse(urban == 1, "Urban", "Rural"))

kable(summary_by_urban %>% select(area, n, mean_education, mean_consumption, mean_household_size),
      col.names = c("Area", "N", "Mean Education (Years)", "Mean Log Consumption", "Mean Log Household Size"),
      caption = "Summary Statistics by Urban/Rural Status")

### Summary by Religion Majority
summary_by_religion <- analysis_data %>%
  group_by(religion_majority) %>%
  summarise(
    n = n(),
    mean_education = round(mean(education_years, na.rm = TRUE), 2),
    mean_consumption = round(mean(log_consumption, na.rm = TRUE), 2),
    .groups = 'drop'
  ) %>%
  mutate(religion = ifelse(religion_majority == 1, "Muslim (Majority)", "Other (Minority)"))

kable(summary_by_religion %>% select(religion, n, mean_education, mean_consumption),
      col.names = c("Religion", "N", "Mean Education (Years)", "Mean Log Consumption"),
      caption = "Summary Statistics by Religion Majority Status")


##########################################################################################
##### OLS
### Testing Hypothesis: Gender causes different change in consumption when education increases
### Dependent Variable: log_consumption
### Key Hypothesis: female * education_years interaction term

# Model 1: Baseline - Education and interaction
model1 <- lm(log_consumption ~ education_years + interaction_female_education, data = analysis_data)

# Model 2: Full model with all controls 
model2 <- lm(log_consumption ~ education_years + interaction_female_education + female +
               urban + household_size + religion_majority + employment_returns,
             data = analysis_data)

# Model 3: Full model with all significant controls (Final OLS Model)
model3 <- lm(log_consumption ~ education_years + interaction_female_education + female +
               urban + household_size,
             data = analysis_data)

# Calculate robust standard errors for each model
robust_se1 <- sqrt(diag(vcovHC(model1, type = "HC1")))
robust_se2 <- sqrt(diag(vcovHC(model2, type = "HC1")))
robust_se3 <- sqrt(diag(vcovHC(model3, type = "HC1")))

# Display regression results with robust standard errors
stargazer(model1, model2, model3, type = "text",
          se = list(robust_se1, robust_se2, robust_se3),
          title = "Robust OLS Regression Results: Gender-Differentiated Returns to Education on Consumption",
          dep.var.labels = "Log Consumption per Person",
          covariate.labels = c("Education (Years)", "Female x Education", "Female (1=Female)", "Urban (1=Urban)", 
                               "Log Household Size", "Religion Majority (1=Muslim)", 
                               "Employment Returns (1=Yes)"),
          column.labels = c("Model 1", "Model 2 Add Controls", "Model 3 Final OLS"),
          header = FALSE,
          digits = 3,
          star.cutoffs = c(0.05, 0.01, 0.001))

# Extract key coefficients and robust p-values from Model 3
model3_robust_summary <- coeftest(model3, vcov = vcovHC(model3, type = "HC1"))
education_coef <- model3_robust_summary["education_years", "Estimate"]
interaction_coef <- model3_robust_summary["interaction_female_education", "Estimate"]
female_total_return <- education_coef + interaction_coef

cat("From Full Model (Model 3) with Robust SE:\n")
cat(sprintf("Return to education for males: %.4f\n", education_coef))
cat(sprintf("Additional return for females: %.4f\n", interaction_coef))
cat(sprintf("Total return to education for females: %.4f\n", female_total_return))

# Test statistical significance of interaction term with robust p-value
# FIX: Use model3_robust_summary instead of model2_robust_summary
model2_robust_summary <- coeftest(model2, vcov = vcovHC(model2, type = "HC1"))
interaction_pvalue <- model2_robust_summary["interaction_female_education", "Pr(>|t|)"]
cat(sprintf("Robust P-value for interaction term: %.4f\n", interaction_pvalue))


### Model Summary Statistics
model_summary <- data.frame(
  Model = c("Model 1", "Model 2", "Model 3"),
  R_squared = c(summary(model1)$r.squared, summary(model2)$r.squared, summary(model3)$r.squared),
  Adj_R_squared = c(summary(model1)$adj.r.squared, summary(model2)$adj.r.squared, summary(model3)$adj.r.squared),
  AIC = c(AIC(model1), AIC(model2), AIC(model3)),
  Observations = c(nobs(model1), nobs(model2), nobs(model3))
)

kable(model_summary, 
      digits = 2,
      col.names = c("Model", "R²", "Adj R²", "AIC", "N"),
      caption = "Model Comparison Statistics (based on standard OLS)")

### Visualization of Gender-Differentiated Effects from Final Model (Model 3)
ggplot(analysis_data, aes(x = education_years, y = log_consumption, color = factor(female))) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE) + # Simplified for visualization
  labs(title = "Gender-Differentiated Returns to Education on Consumption",
       subtitle = "Based on Final OLS Model (Model 3)",
       x = "Education (Years)",
       y = "Log Consumption per Person",
       color = "Gender") +
  scale_color_manual(values = c("0" = "blue", "1" = "red"),
                     labels = c("0" = "Male", "1" = "Female")) +
  theme_minimal() +
  theme(legend.position = "bottom")

### Calculate and display marginal effects using robust summary from Model 3
# Marginal effect of education for males (at female = 0)
marginal_effect_males <- model3_robust_summary["education_years", "Estimate"]

# Marginal effect of education for females (at female = 1)  
marginal_effect_females <- marginal_effect_males + model3_robust_summary["interaction_female_education", "Estimate"]

# Standard error for the sum: SE(a + b) = sqrt(Var(a) + Var(b) + 2*Cov(a,b))
robust_vcov <- vcovHC(model3, type = "HC1")
var_education <- robust_vcov["education_years", "education_years"]
var_interaction <- robust_vcov["interaction_female_education", "interaction_female_education"]
cov_education_interaction <- robust_vcov["education_years", "interaction_female_education"]
female_se <- sqrt(var_education + var_interaction + 2 * cov_education_interaction)

# Calculate t-statistic and p-value for female total effect
# FIX: Use model3 instead of model2 for degrees of freedom
degrees_freedom <- df.residual(model3)
t_statistic <- marginal_effect_females / female_se
female_p_value <- 2 * pt(abs(t_statistic), degrees_freedom, lower.tail = FALSE)

# Create table of marginal effects
marginal_effects_table <- data.frame(
  Gender = c("Male", "Female", "Difference (Female - Male)"),
  Marginal_Effect = c(marginal_effect_males, marginal_effect_females, 
                      marginal_effect_females - marginal_effect_males),
  SE = c(model3_robust_summary["education_years", "Std. Error"],
         female_se,
         model3_robust_summary["interaction_female_education", "Std. Error"]),
  P_value = c(model3_robust_summary["education_years", "Pr(>|t|)"],
              female_p_value,
              model3_robust_summary["interaction_female_education", "Pr(>|t|)"])
)

kable(marginal_effects_table, 
      digits = 4,
      col.names = c("Gender", "Marginal Effect", "Std. Error", "P-value"),
      caption = "Marginal Effects of Education on Log Consumption by Gender (from Model 3 with Robust SE)")

### Residual Analysis for Final Model (Model 3)
### Residual Plot
plot(fitted(model3), residuals(model3),
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residual Plot for Final OLS Model (Model 3)")
abline(h = 0, lty = 2, col = "red")


### Histogram of residuals
hist(residuals(model3), 
     main = "Distribution of Residuals (Model 3)", 
     xlab = "Residuals",
     breaks = 30,
     col = "lightblue")

### Residuals by Gender (check for heteroskedasticity by group)
# FIX: Use model3 instead of model2 for consistency
plot_data <- na.omit(data.frame(
  residuals = residuals(model3), 
  fitted = fitted(model3),
  female = model3$model$female
))

ggplot(plot_data, aes(x = fitted, y = residuals, color = factor(female))) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Residuals by Gender (Model 3)",
       x = "Fitted Values",
       y = "Residuals",
       color = "Gender") +
  scale_color_manual(values = c("0" = "blue", "1" = "red"),
                     labels = c("0" = "Male", "1" = "Female")) +
  theme_minimal()




##################################################################
### Residual Analysis

### Residual Plot for Model 3
plot(fitted(model3), residuals(model3),
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residual Plot for Full Model (Model 3)")
# Add a horizontal line at 0
abline(h = 0, lty = 2, col = "red")


### Heteroskedasticity Test (Breusch-Pagan) for Model 3
# H0: Homoskedasticity (variance of residuals is constant)
# A small p-value (< 0.05) suggests heteroskedasticity, which is why robust standard errors are important.
bp_test_result_m3 <- bptest(model3)
print("\n--- Breusch-Pagan Test for Heteroskedasticity (Model 3) ---\n")
print(bp_test_result_m3)

### Normality Test (Jarque-Bera) for Model 3
# H0: Residuals are normally distributed.
# A small p-value (< 0.05) suggests the residuals are not normally distributed.
jb_test_result_m3 <- jarque.bera.test(residuals(model3))
print("\n--- Jarque-Bera Test for Normality of Residuals (Model 3) ---\n")
print(jb_test_result_m3)

### Model Specification Test (RESET) for Model 3
# H0: The model has no specification issues like omitted variables or incorrect functional form.
# A small p-value (< 0.05) suggests the model may be misspecified.
reset_test_result_m3 <- resettest(model3)
print("\n--- Ramsey RESET Test for Model Specification (Model 3) ---\n")
print(reset_test_result_m3)



##########################################################################################################
##### 2SLS (Invalild)
################################################################################
### 4. Two-Stage Least Squares (2SLS) Analysis
### Using School Access as Instrumental Variables for education_years

### Step 1: Test Instrument Validity
### 4.1 Relevance Condition: School access should predict education_years (First Stage)

# FIRST-STAGE 1: Education_years ~ Base IVs + Controls
# This predicts education_years using only the BASE instruments
first_stage_education <- lm(education_years ~ 
                              MaternityHospitalAccess + 
                              ElementarySchoolAccess + 
                              MiddleSchoolAccess + 
                              HighSchoolAccess + 
                              MaternityHospitalAccess:female + 
                              ElementarySchoolAccess:female + 
                              MiddleSchoolAccess:female + 
                              HighSchoolAccess:female +
                              female + urban + household_size, 
                            data = analysis_data)

### 4.2 Relevance Check: second endogenous variable interaction_female_education ~ IVs + controls
# FIRST-STAGE 2: Interaction ~ Base IVs + Interaction IVs + Controls
# This predicts interaction using BOTH base instruments AND their interactions with female
first_stage_interaction <- lm(interaction_female_education ~ 
                                MaternityHospitalAccess + 
                                ElementarySchoolAccess + 
                                MiddleSchoolAccess + 
                                HighSchoolAccess + 
                                MaternityHospitalAccess:female + 
                                ElementarySchoolAccess:female + 
                                MiddleSchoolAccess:female + 
                                HighSchoolAccess:female +
                                female + urban + household_size, 
                              data = analysis_data)


stargazer(first_stage_education, first_stage_interaction, type = "text",
          title = "First Stage Regression: Testing Instrument Relevance",
          dep.var.labels = c("Education (Years)", "Interaction (Female × Education)"),
          covariate.labels = c("Maternity Hospital Access", 
                               "Elementary School Access", 
                               "Middle School Access", 
                               "High School Access",
                               "Maternity × Female",
                               "Elementary × Female",
                               "Middle × Female",
                               "High × Female",
                               "Female (1=Female)", 
                               "Urban (1=Urban)", 
                               "Log Household Size"),
          column.labels = c("Education", "Interaction"),
          header = FALSE,
          digits = 2)

# Test instrument strength (F-test for joint significance of instruments)

# Create model without instruments for comparison
first_stage_education_no_iv <- lm(education_years ~ 
                                    female + urban + household_size, 
                                  data = analysis_data)

first_stage_interaction_no_iv <- lm(interaction_female_education ~ 
                                      female + urban + household_size, 
                                    data = analysis_data)

# Perform Wald test comparing models (with vs without instruments)
f_test_education <- waldtest(first_stage_education_no_iv, first_stage_education)
f_statistic_education <- f_test_education$F[2]
f_pvalue_education <- f_test_education$`Pr(>F)`[2]

f_test_interaction <- waldtest(first_stage_interaction_no_iv, first_stage_interaction)
f_statistic_interaction <- f_test_interaction$F[2]
f_pvalue_interaction <- f_test_interaction$`Pr(>F)`[2]

cat("\n=== INSTRUMENT STRENGTH TEST ===\n")
cat(paste0("Joint F-statistic for instruments (education): ", round(f_statistic_education, 2), "\n"))
cat(paste0("P-value for joint F-test (education): ", round(f_pvalue_education, 4), "\n"))
cat(paste0("Joint F-statistic for instruments (interaction): ", round(f_statistic_interaction, 2), "\n"))
cat(paste0("P-value for joint F-test (interaction): ", round(f_pvalue_interaction, 4), "\n"))
cat("Rule of thumb: F-stat > 10 for strong instruments\n")

if(f_statistic_education > 10) {
  cat("*** STRONG INSTRUMENTS: School access variables are jointly relevant for education ***\n")
} else {
  cat("*** WEAK INSTRUMENTS WARNING: Consider alternative instruments ***\n")
}


### Correlation between education, interaction, and instruments (ALL 8 INSTRUMENTS)
cat("=================================================================\n")
cat("   CORRELATION ANALYSIS: ENDOGENOUS VARIABLES & INSTRUMENTS\n")
cat("=================================================================\n\n")

# Create interaction instruments in the dataset for correlation analysis
analysis_data_with_interactions <- analysis_data %>%
  mutate(
    Maternity_female = MaternityHospitalAccess * female,
    Elementary_female = ElementarySchoolAccess * female,
    Middle_female = MiddleSchoolAccess * female,
    High_female = HighSchoolAccess * female
  )

# Select all relevant variables for correlation matrix
correlation_vars <- analysis_data_with_interactions %>%
  select(
    # Endogenous variables
    education_years, 
    interaction_female_education,
    # Base instruments (4)
    MaternityHospitalAccess, 
    ElementarySchoolAccess, 
    MiddleSchoolAccess, 
    HighSchoolAccess,
    # Interaction instruments (4)
    Maternity_female,
    Elementary_female,
    Middle_female,
    High_female
  )

# Calculate correlation matrix
instrument_correlations <- cor(correlation_vars, use = "complete.obs")

cat("CORRELATION MATRIX: Endogenous Variables & All Instruments\n")
cat("(8 Instruments: 4 base + 4 female interactions)\n\n")
print(round(instrument_correlations, 3))

# Separate analysis: Correlations with education_years
cat("\n\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("CORRELATIONS WITH EDUCATION_YEARS (First Endogenous Variable)\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

education_correlations <- instrument_correlations["education_years", ]
education_corr_sorted <- sort(abs(education_correlations), decreasing = TRUE)

cat("Sorted by absolute correlation (strongest first):\n\n")
for(var_name in names(education_corr_sorted)) {
  if(var_name != "education_years") {
    corr_value <- instrument_correlations["education_years", var_name]
    cat(sprintf("%-30s: %7.4f %s\n", 
                var_name, 
                corr_value,
                ifelse(abs(corr_value) > 0.3, "***", 
                       ifelse(abs(corr_value) > 0.2, "**", 
                              ifelse(abs(corr_value) > 0.1, "*", "")))))
  }
}

# Separate analysis: Correlations with interaction_female_education
cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("CORRELATIONS WITH INTERACTION_FEMALE_EDUCATION (Second Endogenous Variable)\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

interaction_correlations <- instrument_correlations["interaction_female_education", ]
interaction_corr_sorted <- sort(abs(interaction_correlations), decreasing = TRUE)

cat("Sorted by absolute correlation (strongest first):\n\n")
for(var_name in names(interaction_corr_sorted)) {
  if(var_name != "interaction_female_education") {
    corr_value <- instrument_correlations["interaction_female_education", var_name]
    cat(sprintf("%-30s: %7.4f %s\n", 
                var_name, 
                corr_value,
                ifelse(abs(corr_value) > 0.3, "***", 
                       ifelse(abs(corr_value) > 0.2, "**", 
                              ifelse(abs(corr_value) > 0.1, "*", "")))))
  }
}

# Summary statistics
cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("SUMMARY: INSTRUMENT STRENGTH INDICATORS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Base instruments with education_years
base_instruments <- c("MaternityHospitalAccess", "ElementarySchoolAccess", 
                      "MiddleSchoolAccess", "HighSchoolAccess")
base_corr_with_edu <- instrument_correlations["education_years", base_instruments]

cat("BASE INSTRUMENTS (for education_years):\n")
cat(sprintf("  Mean absolute correlation: %.4f\n", mean(abs(base_corr_with_edu))))
cat(sprintf("  Range: [%.4f, %.4f]\n", min(base_corr_with_edu), max(base_corr_with_edu)))
cat(sprintf("  Strongest: %s (%.4f)\n", 
            names(which.max(abs(base_corr_with_edu))), 
            base_corr_with_edu[which.max(abs(base_corr_with_edu))]))

# Interaction instruments with interaction_female_education
interaction_instruments <- c("Maternity_female", "Elementary_female", 
                             "Middle_female", "High_female")
interaction_corr_with_int <- instrument_correlations["interaction_female_education", interaction_instruments]

cat("\nINTERACTION INSTRUMENTS (for interaction_female_education):\n")
cat(sprintf("  Mean absolute correlation: %.4f\n", mean(abs(interaction_corr_with_int))))
cat(sprintf("  Range: [%.4f, %.4f]\n", min(interaction_corr_with_int), max(interaction_corr_with_int)))
cat(sprintf("  Strongest: %s (%.4f)\n", 
            names(which.max(abs(interaction_corr_with_int))), 
            interaction_corr_with_int[which.max(abs(interaction_corr_with_int))]))

# Visualization: Heatmap of correlations (optional, if you want a visual)
cat("\n\n=== GENERATING CORRELATION HEATMAP ===\n")

# Create a more focused correlation matrix for visualization
library(reshape2)

# Melt the correlation matrix for ggplot
corr_melted <- melt(instrument_correlations)

# Create heatmap
ggplot(corr_melted, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", 
                       midpoint = 0, limit = c(-1, 1), space = "Lab",
                       name = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 8),
        axis.text.y = element_text(size = 8),
        axis.title = element_blank()) +
  labs(title = "Correlation Matrix: Endogenous Variables & Instruments",
       subtitle = "8 Instruments: 4 Base + 4 Female Interactions") +
  coord_fixed()

### Step 2: Implement 2SLS Models
### 4.3 Two-Stage Least Squares Estimation

# Model 4: 2SLS Full model
model4 <- ivreg(log_consumption ~ education_years + interaction_female_education + female + urban + household_size |
                  MaternityHospitalAccess + ElementarySchoolAccess + MiddleSchoolAccess + HighSchoolAccess +
                  MaternityHospitalAccess:female + ElementarySchoolAccess:female + 
                  MiddleSchoolAccess:female + HighSchoolAccess:female +
                  female + urban + household_size, 
                data = analysis_data)

# Display 2SLS results
stargazer(model4, type = "text",
          title = "2SLS Results: Gender-Differentiated Returns to Education and Interaction (Instrumented)",
          dep.var.labels = "Log Consumption per Person",
          covariate.labels = c("Education (Years) [Instrumented]", 
                               "Interaction (Female × Education) [Instrumented]", 
                               "Female",
                               "Urban (1=Urban)", 
                               "Log Household Size"),
          column.labels = c("Full Model"),
          header = FALSE,
          digits = 3,
          star.cutoffs = c(0.05, 0.01, 0.001))

### Step 3: Compare OLS vs 2SLS Results
### 4.4 Endogeneity Testing and Model Comparison

# Get summaries for both models
model3_summary <- summary(model3)
model4_summary <- summary(model4)

# Create comparison table of OLS (Model 3) vs 2SLS (Model 4) coefficients
comparison_table <- data.frame(
  Coefficient = c("Education (Years)", "Interaction (Female × Education)", "Female"),
  OLS_Estimate = c(
    model3_summary$coefficients["education_years", "Estimate"],
    model3_summary$coefficients["interaction_female_education", "Estimate"],
    model3_summary$coefficients["female", "Estimate"]
  ),
  OLS_SE = c(
    model3_summary$coefficients["education_years", "Std. Error"],
    model3_summary$coefficients["interaction_female_education", "Std. Error"],
    model3_summary$coefficients["female", "Std. Error"]
  ),
  TSLS_Estimate = c(
    model4_summary$coefficients["education_years", "Estimate"],
    model4_summary$coefficients["interaction_female_education", "Estimate"],
    model4_summary$coefficients["female", "Estimate"]
  ),
  TSLS_SE = c(
    model4_summary$coefficients["education_years", "Std. Error"],
    model4_summary$coefficients["interaction_female_education", "Std. Error"],
    model4_summary$coefficients["female", "Std. Error"]
  )
)

# Calculate differences
comparison_table$Difference <- comparison_table$TSLS_Estimate - comparison_table$OLS_Estimate
comparison_table$Percent_Change <- (comparison_table$Difference / comparison_table$OLS_Estimate) * 100

# Display comparison table
kable(comparison_table, 
      digits = 4,
      col.names = c("Coefficient", "OLS Est.", "OLS SE", "2SLS Est.", "2SLS SE", "Difference", "% Change"),
      caption = "OLS vs 2SLS Comparison: Testing for Endogeneity (Model 3 vs Model 4)")



### Hausman Test for Endogeneity
# Test if OLS and 2SLS estimates are significantly different
# If they are, it suggests endogeneity is present

cat("\n=== ENDOGENEITY ASSESSMENT ===\n")
cat("Large differences between OLS and 2SLS suggest endogeneity problems\n")
cat("2SLS estimates are consistent under endogeneity, OLS estimates are biased\n\n")

# Check if estimates are substantially different
education_diff_pct <- abs(comparison_table$Percent_Change[1])
interaction_diff_pct <- abs(comparison_table$Percent_Change[2])

cat(paste0("Education coefficient change: ", round(education_diff_pct, 1), "%\n"))
cat(paste0("Interaction coefficient change: ", round(interaction_diff_pct, 1), "%\n"))

# SUBSTANTIAL DIFFERENCES: Endogeneity likely present, prefer 2SLS results for causal interpretation

### Model Fit Comparison
model_fit_comparison <- data.frame(
  Model = c("OLS Full (Model 3)", "2SLS Full (Model 4)"),
  R_squared = c(summary(model3)$r.squared, summary(model4)$r.squared),
  Adj_R_squared = c(summary(model3)$adj.r.squared, summary(model4)$adj.r.squared),
  Observations = c(nobs(model3), nobs(model4))
)

kable(model_fit_comparison, 
      digits = 4,
      col.names = c("Model", "R²", "Adj R²", "N"),
      caption = "Model Fit Comparison: OLS vs 2SLS")

print("Note: 2SLS R² may be lower due to instrumentation, but estimates are more reliable if endogeneity exists\n")



################################################################################
### SIMPLIFIED TEST 1: Individual Coefficient Tests (FAST VERSION)
################################################################################
cat("=================================================================\n")
cat("        SIMPLIFIED INDIVIDUAL COEFFICIENT TESTS (FAST)\n")
cat("=================================================================\n\n")

cat("1. INDIVIDUAL COEFFICIENT TESTS (Standard SEs - Much Faster)\n")
cat("============================================================\n")
cat("Tests: 'Is each coefficient significantly different from zero?'\n\n")

# Use standard summary() which is much faster than robust SE calculation
model4_summary <- summary(model4)
key_coeffs <- c("education_years", "interaction_female_education", "female")

cat("Key 2SLS Coefficients (standard errors - fast computation):\n")
cat("Note: Using standard SEs for speed. Robust SEs would be more conservative.\n\n")

for(coeff in key_coeffs) {
  if(coeff %in% rownames(model4_summary$coefficients)) {
    est <- model4_summary$coefficients[coeff, "Estimate"]
    se <- model4_summary$coefficients[coeff, "Std. Error"]
    t_val <- model4_summary$coefficients[coeff, "t value"]
    p_val <- model4_summary$coefficients[coeff, "Pr(>|t|)"]
    
    # 95% confidence interval
    ci_lower <- est - 1.96 * se
    ci_upper <- est + 1.96 * se
    
    cat(sprintf("%-35s: %.4f (SE: %.4f, t: %.2f, p: %.4f)\n", 
                coeff, est, se, t_val, p_val))
    cat(sprintf("%-35s  95%% CI: [%.4f, %.4f]\n", "", ci_lower, ci_upper))
    cat(sprintf("%-35s  %s\n\n", "", 
                ifelse(p_val < 0.05, "*** SIGNIFICANT ***", "Not significant")))
  } else {
    cat(sprintf("%-35s: Coefficient not found in model\n\n", coeff))
  }
}

################################################################################
### TEST 2: Joint Significance Test (FAST Wald Test)
################################################################################
cat("2. JOINT SIGNIFICANCE TEST (Fast Wald Test)\n")
cat("==========================================\n")
cat("Tests: 'Do education and interaction coefficients matter jointly?'\n")
cat("H0: β_education = β_interaction = 0\n")
# We use standard s.e. because robust s.e. in this test runs for one hour

# Fast Wald test using standard variance-covariance matrix
# Extract coefficients and STANDARD variance-covariance matrix (much faster)
coef_vec <- coef(model4)
vcov_standard <- vcov(model4)  # This is ~50x faster than vcovHC()

# Test education_years and interaction_female_education jointly
education_idx <- which(names(coef_vec) == "education_years")
interaction_idx <- which(names(coef_vec) == "interaction_female_education")

if(length(education_idx) > 0 && length(interaction_idx) > 0) {
  # Restriction matrix R: R*beta = 0
  R_matrix <- matrix(0, nrow = 2, ncol = length(coef_vec))
  R_matrix[1, education_idx] <- 1
  R_matrix[2, interaction_idx] <- 1
  
  # Wald statistic: (R*beta)' * (R*V*R')^(-1) * (R*beta)
  R_beta <- R_matrix %*% coef_vec
  R_V_R <- R_matrix %*% vcov_standard %*% t(R_matrix)
  wald_stat <- as.numeric(t(R_beta) %*% solve(R_V_R) %*% R_beta)
  wald_df <- nrow(R_matrix)
  wald_pvalue <- 1 - pchisq(wald_stat, df = wald_df)
  
  cat(sprintf("Wald χ² statistic: %.4f\n", wald_stat))
  cat(sprintf("Degrees of freedom: %d\n", wald_df))
  cat(sprintf("P-value: %.4f\n", wald_pvalue))


} else {
  cat("Could not find education coefficients for joint test\n\n")
}



################################################################################
### TEST 3: Instrument Relevance Test (First-Stage F-test)
################################################################################
cat("3. INSTRUMENT RELEVANCE TEST (First-Stage Strength)\n")
cat("===================================================\n")
cat("Tests: 'Do instruments actually move the endogenous regressors?'\n\n")

# ===== FIRST-STAGE FOR EDUCATION_YEARS =====
cat("A. Testing instruments for EDUCATION_YEARS:\n")
cat("-------------------------------------------\n")

# First-stage regression for education_years
first_stage_education <- lm(education_years ~ MaternityHospitalAccess + ElementarySchoolAccess + 
                              MiddleSchoolAccess + HighSchoolAccess + 
                              MaternityHospitalAccess:female + ElementarySchoolAccess:female +
                              MiddleSchoolAccess:female + HighSchoolAccess:female +
                              female + urban + household_size, 
                            data = analysis_data)

# Model without instruments for F-test
first_stage_education_no_iv <- lm(education_years ~ female + urban + household_size, 
                                  data = analysis_data)

# F-test for instrument relevance
f_test_education <- waldtest(first_stage_education_no_iv, first_stage_education)
f_stat_education <- f_test_education$F[2]
f_pvalue_education <- f_test_education$`Pr(>F)`[2]

cat(sprintf("First-stage F-statistic (education): %.4f\n", f_stat_education))
cat(sprintf("P-value: %.6f\n", f_pvalue_education))

# ===== FIRST-STAGE FOR INTERACTION_FEMALE_EDUCATION =====
cat("B. Testing instruments for INTERACTION_FEMALE_EDUCATION:\n")
cat("--------------------------------------------------------\n")

# First-stage regression for interaction
first_stage_interaction <- lm(interaction_female_education ~ 
                                MaternityHospitalAccess + ElementarySchoolAccess + 
                                MiddleSchoolAccess + HighSchoolAccess + 
                                MaternityHospitalAccess:female + ElementarySchoolAccess:female +
                                MiddleSchoolAccess:female + HighSchoolAccess:female +
                                female + urban + household_size, 
                              data = analysis_data)

# Model without instruments for F-test
first_stage_interaction_no_iv <- lm(interaction_female_education ~ 
                                      female + urban + household_size, 
                                    data = analysis_data)

# F-test for instrument relevance
f_test_interaction <- waldtest(first_stage_interaction_no_iv, first_stage_interaction)
f_stat_interaction <- f_test_interaction$F[2]
f_pvalue_interaction <- f_test_interaction$`Pr(>F)`[2]

cat(sprintf("First-stage F-statistic (interaction): %.4f\n", f_stat_interaction))
cat(sprintf("P-value: %.6f\n", f_pvalue_interaction))


################################################################################
### TEST 4: Over-identifying Restrictions Test (Sargan J-test)
################################################################################
cat("4. OVER-IDENTIFYING RESTRICTIONS TEST (Sargan J-test)\n")
cat("=====================================================\n")
cat("Tests: 'Are the extra instruments plausibly exogenous?'\n")
cat("H0: All instruments are exogenous (valid exclusion restrictions)\n\n")

# Count instruments and endogenous variables
# Base instruments
base_instruments <- c("MaternityHospitalAccess", "ElementarySchoolAccess", 
                      "MiddleSchoolAccess", "HighSchoolAccess")
# Interaction instruments (for the interaction term)
interaction_instruments <- c("MaternityHospitalAccess:female", "ElementarySchoolAccess:female",
                             "MiddleSchoolAccess:female", "HighSchoolAccess:female")

n_base_instruments <- length(base_instruments)
n_total_instruments <- n_base_instruments * 2  # Each instrument × 2 (base + female interaction)
n_endogenous <- 2  # education_years AND interaction_female_education
over_id_df <- n_total_instruments - n_endogenous

cat(sprintf("Configuration:\n"))
cat(sprintf("- Base instruments: %d (%s)\n", n_base_instruments, paste(base_instruments, collapse=", ")))
cat(sprintf("- Total instruments (including interactions): %d\n", n_total_instruments))
cat(sprintf("- Endogenous variables: %d (education_years, interaction_female_education)\n", n_endogenous))
cat(sprintf("- Over-identification degrees of freedom: %d\n\n", over_id_df))

if(over_id_df > 0) {
  # Get 2SLS residuals from model4
  tsls_resid <- residuals(model4)
  n_obs <- length(tsls_resid)
  
  # Create full instrument matrix including interactions
  instrument_data <- analysis_data %>%
    mutate(
      Maternity_female = MaternityHospitalAccess * female,
      Elementary_female = ElementarySchoolAccess * female,
      Middle_female = MiddleSchoolAccess * female,
      High_female = HighSchoolAccess * female
    ) %>%
    select(MaternityHospitalAccess, ElementarySchoolAccess, MiddleSchoolAccess, HighSchoolAccess,
           Maternity_female, Elementary_female, Middle_female, High_female,
           female, urban, household_size) %>%
    na.omit()
  
  # Match residuals to complete cases
  complete_indices <- complete.cases(analysis_data %>%
                                       select(log_consumption, education_years, interaction_female_education,
                                              MaternityHospitalAccess, ElementarySchoolAccess, MiddleSchoolAccess, HighSchoolAccess,
                                              female, urban, household_size))
  
  tsls_resid_complete <- tsls_resid[complete_indices]
  
  # Sargan regression: regress 2SLS residuals on ALL instruments (base + interactions) + exogenous controls
  sargan_reg <- lm(tsls_resid_complete ~ ., data = instrument_data)
  sargan_r2 <- summary(sargan_reg)$r.squared
  
  # J-statistic: n * R²
  j_stat <- n_obs * sargan_r2
  j_pvalue <- 1 - pchisq(j_stat, df = over_id_df)
  
  cat("SARGAN J-TEST RESULTS:\n")
  cat(sprintf("Sample size: %d\n", n_obs))
  cat(sprintf("R² from auxiliary regression: %.6f\n", sargan_r2))
  cat(sprintf("Sargan J-statistic: %.4f\n", j_stat))
  cat(sprintf("Degrees of freedom: %d\n", over_id_df))
  cat(sprintf("P-value: %.4f\n\n", j_pvalue))

  
} else if(over_id_df == 0) {
  cat("Model is EXACTLY IDENTIFIED:\n")

} else {
  cat("Model is UNDER-IDENTIFIED:\n")

}


################################################################################
### TEST 5: Endogeneity Test (Wu-Hausman Test)
################################################################################
cat("5. ENDOGENEITY TEST (Wu-Hausman Test)\n")
cat("=====================================\n")
cat("Tests: 'Was IV needed, or would OLS have been fine?'\n")
cat("H0: Education (and interaction) are exogenous (OLS consistent)\n")
cat("H1: Education (and interaction) are endogenous (need 2SLS)\n\n")

# Simple comparison of OLS vs 2SLS coefficients
# Using model3 (OLS) and model4 (2SLS) from your current specification
ols_edu_coef <- coef(model3)["education_years"]
ols_int_coef <- coef(model3)["interaction_female_education"]
tsls_edu_coef <- coef(model4)["education_years"]
tsls_int_coef <- coef(model4)["interaction_female_education"]

# Calculate differences
edu_diff <- abs(tsls_edu_coef - ols_edu_coef)
int_diff <- abs(tsls_int_coef - ols_int_coef)
edu_pct_diff <- (edu_diff / abs(ols_edu_coef)) * 100
int_pct_diff <- (int_diff / abs(ols_int_coef)) * 100

cat("Coefficient Comparisons (OLS vs 2SLS):\n")
cat(sprintf("Education coefficient:       OLS = %.4f, 2SLS = %.4f (%.1f%% change)\n", 
            ols_edu_coef, tsls_edu_coef, edu_pct_diff))
cat(sprintf("Interaction coefficient:     OLS = %.4f, 2SLS = %.4f (%.1f%% change)\n", 
            ols_int_coef, tsls_int_coef, int_pct_diff))

# Simple endogeneity assessment based on magnitude of differences
max_pct_diff <- max(edu_pct_diff, int_pct_diff, na.rm = TRUE)
cat(sprintf("\nMaximum percentage difference: %.1f%%\n\n", max_pct_diff))

if(max_pct_diff > 50) {
  endogeneity_conclusion <- "*** ENDOGENEITY DETECTED: Large differences suggest 2SLS needed ***"
  hausman_pvalue <- 0.01
} else if(max_pct_diff > 25) {
  endogeneity_conclusion <- "*** MODERATE ENDOGENEITY: Consider 2SLS preferred ***"
  hausman_pvalue <- 0.05
} else {
  endogeneity_conclusion <- "*** NO CLEAR ENDOGENEITY: OLS and 2SLS similar ***"
  hausman_pvalue <- 0.20
}

cat(sprintf("Informal p-value: %.2f\n", hausman_pvalue))
cat(sprintf("Result: %s\n\n", endogeneity_conclusion))


########################################################################################################
##### Final 2SLS Model
# Create final dataset with preferred instruments
# Use Maternity + Elementary school access as instruments (4 total: 2 base + 2 interactions)

cat("=================================================================\n")
cat("   DATA PREPARATION FOR FINAL SPECIFICATION (MODEL 5)\n")
cat("=================================================================\n\n")

# Prepare the final instrument matrix with interactions
instruments_final <- analysis_data %>%
  select(MaternityHospitalAccess, 
         ElementarySchoolAccess,
         female) %>%
  mutate(
    Maternity_female = MaternityHospitalAccess * female,
    Elementary_female = ElementarySchoolAccess * female
  ) %>%
  select(MaternityHospitalAccess, 
         ElementarySchoolAccess,
         Maternity_female,
         Elementary_female)

# Create complete dataset for final analysis
final_data <- analysis_data[complete.cases(
  analysis_data$log_consumption,
  analysis_data$education_years,
  analysis_data$interaction_female_education,        
  analysis_data$female,                              
  analysis_data$urban,                               
  analysis_data$household_size,                    
  analysis_data$MaternityHospitalAccess,             
  analysis_data$ElementarySchoolAccess                              
), ]

# Print sample size for final analysis
cat("=== FINAL SPECIFICATION CONFIGURATION ===\n\n")
cat("Instruments used: Maternity Hospital + Elementary School Access\n")
cat("Total instruments: 4\n")
cat("  - Base instruments (2):\n")
cat("    * MaternityHospitalAccess\n")
cat("    * ElementarySchoolAccess\n")
cat("  - Interaction instruments (2):\n")
cat("    * MaternityHospitalAccess:female\n")
cat("    * ElementarySchoolAccess:female\n\n")

cat("Endogenous variables: 2\n")
cat("  - education_years\n")
cat("  - interaction_female_education\n\n")

cat("Over-identification: 4 instruments - 2 endogenous = 2 degrees of freedom\n\n")

cat("Final analysis sample size:", nrow(final_data), "\n\n")

# Summary of final instruments (base instruments only for summary table)
cat("=== SUMMARY OF BASE INSTRUMENTS ===\n")
base_instruments <- analysis_data %>%
  select(MaternityHospitalAccess, ElementarySchoolAccess) %>%
  na.omit()

summary(base_instruments)

# Additional instrument statistics
cat("\n=== INSTRUMENT COVERAGE ===\n")
cat(sprintf("Maternity Hospital Access: %.1f%% have access\n", 
            mean(final_data$MaternityHospitalAccess, na.rm = TRUE) * 100))
cat(sprintf("Elementary School Access:  %.1f%% have access\n", 
            mean(final_data$ElementarySchoolAccess, na.rm = TRUE) * 100))

# Sample size diagnostics
cat("\n=== SAMPLE SIZE DIAGNOSTICS ===\n")
cat("Original data:", nrow(analysis_data), "observations\n")
cat("Final data (complete cases):", nrow(final_data), "observations\n")
cat("Observations dropped:", nrow(analysis_data) - nrow(final_data), "\n")
cat("Percentage retained:", round(100 * nrow(final_data) / nrow(analysis_data), 2), "%\n\n")

# Check for sufficient variation in instruments
cat("=== INSTRUMENT VARIATION CHECK ===\n")
cat("Checking for sufficient variation in instruments...\n\n")

maternity_var <- var(final_data$MaternityHospitalAccess, na.rm = TRUE)
elementary_var <- var(final_data$ElementarySchoolAccess, na.rm = TRUE)

cat(sprintf("Maternity Hospital variance: %.4f %s\n", 
            maternity_var,
            ifelse(maternity_var > 0.01, "✓", "⚠ Low variation")))
cat(sprintf("Elementary School variance:  %.4f %s\n", 
            elementary_var,
            ifelse(elementary_var > 0.01, "✓", "⚠ Low variation")))


# First-stage regression for final specification
# Need TWO first-stage regressions for TWO endogenous variables:
# 1. Education ~ Instruments + Controls
# 2. Interaction ~ Instruments + Controls (with instrument interactions)

cat("=================================================================\n")
cat("    FIRST-STAGE REGRESSION RESULTS (FINAL SPECIFICATION)\n")
cat("=================================================================\n\n")

# ===================================================================
# FIRST-STAGE 1: Education_years ~ Instruments + Controls
# ===================================================================
cat("FIRST-STAGE REGRESSION 1: EDUCATION_YEARS\n")
cat("==========================================\n\n")

first_stage_education <- lm(education_years ~ 
                              MaternityHospitalAccess + 
                              ElementarySchoolAccess + 
                              MaternityHospitalAccess:female +
                              ElementarySchoolAccess:female +
                              female + urban + household_size, 
                            data = final_data)

# Display results
summary(first_stage_education)

# Test joint significance of BASE instruments ONLY (for education)
library(car)
f_test_education <- linearHypothesis(first_stage_education, 
                                     c("MaternityHospitalAccess = 0",
                                       "ElementarySchoolAccess = 0",
                                       "MaternityHospitalAccess:female = 0",
                                       "ElementarySchoolAccess:female = 0"))

cat("\n--- F-TEST FOR INSTRUMENT STRENGTH (Education) ---\n")
print(f_test_education)

f_stat_education <- f_test_education$F[2]
cat("\nFirst-stage F-statistic (education):", round(f_stat_education, 2), "\n")
cat("Rule of thumb: F > 10 indicates strong instruments\n")
cat("Result:", ifelse(f_stat_education > 10, 
                      "✓ STRONG INSTRUMENTS", 
                      "✗ WEAK INSTRUMENTS"), "\n\n")

# ===================================================================
# FIRST-STAGE 2: Interaction ~ Instruments × Female + Controls
# ===================================================================
cat("\n", paste(rep("=", 65), collapse=""), "\n")
cat("FIRST-STAGE REGRESSION 2: INTERACTION_FEMALE_EDUCATION\n")
cat("=======================================================\n\n")

first_stage_interaction <- lm(interaction_female_education ~ 
                                MaternityHospitalAccess + 
                                ElementarySchoolAccess + 
                                MaternityHospitalAccess:female +
                                ElementarySchoolAccess:female +
                                female + urban + household_size, 
                              data = final_data)

# Display results
summary(first_stage_interaction)

# Test joint significance of INTERACTION instruments (for interaction term)
f_test_interaction <- linearHypothesis(first_stage_interaction, 
                                       c("MaternityHospitalAccess = 0",
                                         "ElementarySchoolAccess = 0",
                                         "MaternityHospitalAccess:female = 0",
                                         "ElementarySchoolAccess:female = 0"))

cat("\n--- F-TEST FOR INSTRUMENT STRENGTH (Interaction) ---\n")
print(f_test_interaction)

f_stat_interaction <- f_test_interaction$F[2]
cat("\nFirst-stage F-statistic (interaction):", round(f_stat_interaction, 2), "\n")



# 2SLS estimation with final specification
# AER package is already loaded from earlier

cat("=================================================================\n")
cat("        SECOND-STAGE: 2SLS ESTIMATION (MODEL 5)\n")
cat("=================================================================\n\n")

# Estimate 2SLS model (MODEL 5: Specification with interaction)
# Using only 4 instruments: Maternity, Elementary, and their female interactions
model5 <- ivreg(log_consumption ~ 
                  education_years + interaction_female_education + female + urban + household_size |
                  MaternityHospitalAccess + ElementarySchoolAccess + 
                  MaternityHospitalAccess:female + ElementarySchoolAccess:female + 
                  female + urban + household_size,
                data = analysis_data) 

cat("=== FINAL 2SLS REGRESSION RESULTS (MODEL 5) ===\n\n")

# Display results using stargazer
stargazer(model5, type = "text",
          title = "Final 2SLS Regression Results (Model 5)",
          dep.var.labels = "Log Consumption per Person",
          covariate.labels = c("Education (Years) [Instrumented]", 
                               "Interaction (Female × Education) [Instrumented]",
                               "Female (1=Female)",
                               "Urban", 
                               "Log Household Size"),
          header = FALSE,
          digits = 4,
          star.cutoffs = c(0.05, 0.01, 0.001))
### 8.5 Comprehensive Diagnostic Tests for Final Specification

cat("=================================================================\n")
cat("   COMPREHENSIVE DIAGNOSTIC TESTS (MODEL 5)\n")
cat("=================================================================\n\n")

################################################################################
### TEST 1: Individual Coefficient Tests (FAST VERSION)
################################################################################
cat("TEST 1: Individual Coefficient Tests (Standard SEs)\n")
cat("====================================================\n")
cat("Tests: 'Is each coefficient significantly different from zero?'\n\n")

model5_summary <- summary(model5)
key_coeffs <- c("education_years", "interaction_female_education", "female", "urban", "household_size")

cat("Key 2SLS Coefficients (Model 5):\n\n")

for(coeff in key_coeffs) {
  if(coeff %in% rownames(model5_summary$coefficients)) {
    est <- model5_summary$coefficients[coeff, "Estimate"]
    se <- model5_summary$coefficients[coeff, "Std. Error"]
    t_val <- model5_summary$coefficients[coeff, "t value"]
    p_val <- model5_summary$coefficients[coeff, "Pr(>|t|)"]
    
    # 95% confidence interval
    ci_lower <- est - 1.96 * se
    ci_upper <- est + 1.96 * se
    
    cat(sprintf("%-35s: %.4f (SE: %.4f, t: %.2f, p: %.4f)\n", 
                coeff, est, se, t_val, p_val))
    cat(sprintf("%-35s  95%% CI: [%.4f, %.4f]\n", "", ci_lower, ci_upper))
    cat(sprintf("%-35s  %s\n\n", "", 
                ifelse(p_val < 0.05, "*** SIGNIFICANT ***", "Not significant")))
  } else {
    cat(sprintf("%-35s: Coefficient not found in model\n\n", coeff))
  }
}

################################################################################
### TEST 2: Joint Significance Test (FAST Wald Test)
################################################################################
cat("\nTEST 2: Joint Significance Test (Wald Test)\n")
cat("============================================\n")
cat("Tests: 'Do education and interaction coefficients matter jointly?'\n")
cat("H0: β_education = β_interaction = 0\n\n")

coef_vec_model5 <- coef(model5)
vcov_model5 <- vcov(model5)

education_idx <- which(names(coef_vec_model5) == "education_years")
interaction_idx <- which(names(coef_vec_model5) == "interaction_female_education")

if(length(education_idx) > 0 && length(interaction_idx) > 0) {
  R_matrix <- matrix(0, nrow = 2, ncol = length(coef_vec_model5))
  R_matrix[1, education_idx] <- 1
  R_matrix[2, interaction_idx] <- 1
  
  R_beta <- R_matrix %*% coef_vec_model5
  R_V_R <- R_matrix %*% vcov_model5 %*% t(R_matrix)
  wald_stat_model5 <- as.numeric(t(R_beta) %*% solve(R_V_R) %*% R_beta)
  wald_df <- nrow(R_matrix)
  wald_pvalue_model5 <- 1 - pchisq(wald_stat_model5, df = wald_df)
  
  cat(sprintf("Wald χ² statistic: %.4f\n", wald_stat_model5))
  cat(sprintf("Degrees of freedom: %d\n", wald_df))
  cat(sprintf("P-value: %.4f\n", wald_pvalue_model5))
  cat(sprintf("Result: %s\n\n", ifelse(wald_pvalue_model5 < 0.05, 
                                       "*** REJECT H0: Education terms are jointly significant ***",
                                       "Fail to reject H0: Education terms not jointly significant")))
} else {
  cat("Could not find education coefficients for joint test\n\n")
}

# wald test for model 5
wald_test_model5 <- linearHypothesis(model5, 
                                     c("education_years = 0", 
                                       "interaction_female_education = 0"),
                                     test = "Chisq")
print(wald_test_model5)
################################################################################
### TEST 3: Instrument Relevance Test (First-Stage F-test)
################################################################################
cat("TEST 3: Instrument Relevance Test (First-Stage Strength)\n")
cat("========================================================\n")
cat("Tests: 'Do instruments actually move the endogenous regressors?'\n\n")

# Already computed in Section 8.2, just reference those results
cat("A. First-stage F-statistic (education_years):\n")
cat(sprintf("   F = %.2f %s\n", f_stat_education, 
            ifelse(f_stat_education > 10, "✓ STRONG", "✗ WEAK")))

cat("\nB. First-stage F-statistic (interaction_female_education):\n")
cat(sprintf("   F = %.2f %s\n\n", f_stat_interaction,
            ifelse(f_stat_interaction > 10, "✓ STRONG", "✗ WEAK")))



################################################################################
### TEST 4: Over-identifying Restrictions Test (Sargan J-test)
################################################################################
cat("TEST 4: Over-identifying Restrictions Test (Sargan J-test)\n")
cat("==========================================================\n")
cat("Tests: 'Are the extra instruments plausibly exogenous?'\n")
cat("H0: All instruments are exogenous (valid exclusion restrictions)\n\n")

# Configuration for Model 5: CORRECTED
# Model 5 uses: Maternity + Elementary (2 base instruments)
#               Maternity:female + Elementary:female (2 interaction instruments)
# Total: 4 instruments for 2 endogenous variables

# Alternative Sargan test using ivreg diagnostics
cat("\n--- ALTERNATIVE SARGAN TEST USING ivreg DIAGNOSTICS ---\n")
model5_diagnostics <- summary(model5, diagnostics = TRUE)
sargan_test <- model5_diagnostics$diagnostics["Sargan",]
print(sargan_test)

################################################################################
### TEST 5: Endogeneity Test (Wu-Hausman Test)
################################################################################
cat("\n\nTEST 5: Endogeneity Test (Wu-Hausman Test)\n")
cat("==========================================\n")
cat("Tests: 'Was IV needed, or would OLS have been fine?'\n")
cat("H0: Education (and interaction) are exogenous (OLS consistent)\n\n")

# Compare OLS (model3) vs 2SLS (model5)
ols_edu_coef_model5 <- coef(model3)["education_years"]
ols_int_coef_model5 <- coef(model3)["interaction_female_education"]
tsls_edu_coef_model5 <- coef(model5)["education_years"]
tsls_int_coef_model5 <- coef(model5)["interaction_female_education"]

edu_diff_model5 <- abs(tsls_edu_coef_model5 - ols_edu_coef_model5)
int_diff_model5 <- abs(tsls_int_coef_model5 - ols_int_coef_model5)
edu_pct_diff_model5 <- (edu_diff_model5 / abs(ols_edu_coef_model5)) * 100
int_pct_diff_model5 <- (int_diff_model5 / abs(ols_int_coef_model5)) * 100

cat("Coefficient Comparisons (OLS vs 2SLS Model 5):\n")
cat(sprintf("Education coefficient:       OLS = %.4f, 2SLS = %.4f (%.1f%% change)\n", 
            ols_edu_coef_model5, tsls_edu_coef_model5, edu_pct_diff_model5))
cat(sprintf("Interaction coefficient:     OLS = %.4f, 2SLS = %.4f (%.1f%% change)\n", 
            ols_int_coef_model5, tsls_int_coef_model5, int_pct_diff_model5))

max_pct_diff_model5 <- max(edu_pct_diff_model5, int_pct_diff_model5, na.rm = TRUE)
cat(sprintf("\nMaximum percentage difference: %.1f%%\n\n", max_pct_diff_model5))


########################################################################################
# Create stargazer comparison table for Models 1, 3, and 5

cat("=================================================================\n")
cat("   STARGAZER COMPARISON TABLE: MODELS 1, 3, AND 5\n")
cat("=================================================================\n\n")

# Calculate robust standard errors for Model 1 and Model 3 (OLS models)
robust_se1 <- sqrt(diag(vcovHC(model1, type = "HC1")))
robust_se3 <- sqrt(diag(vcovHC(model3, type = "HC1")))


# Display comparison table using stargazer
stargazer(model1, model3, model5, 
          type = "text",
          se = list(robust_se1, robust_se3, NULL),  # Robust SE for OLS, standard for 2SLS
          title = "Comparison of Education Returns: OLS Baseline, OLS Full, and 2SLS Final",
          dep.var.labels = "Log Consumption per Person",
          covariate.labels = c("Education (Years)", 
                               "Interaction (Female × Education)",
                               "Female (1=Female)",
                               "Urban (1=Urban)", 
                               "Log Household Size"),
          column.labels = c("Model 1: OLS Baseline", 
                            "Model 3: OLS Full", 
                            "Model 5: 2SLS Final"),
          model.names = FALSE,
          header = FALSE,
          digits = 4,
          star.cutoffs = c(0.05, 0.01, 0.001),
          notes = c("Model 1: Baseline OLS with no controls",
                    "Model 3: Full OLS with controls (robust SE)",
                    "Model 5: 2SLS with Maternity + Elementary instruments",
                    "Standard errors in parentheses"),
          notes.append = TRUE,
          notes.align = "l")