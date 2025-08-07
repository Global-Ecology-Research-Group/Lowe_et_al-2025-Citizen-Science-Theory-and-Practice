# Demographic investigation of survey respondents
# Samantha K. Lowe
# 07/12/2024

library(tidyverse)

#*Quota Sample####
quota_sample <- readRDS("Data/ANON_cat_survey_results.rds")

####Age####
age_quota <- quota_sample|>
        select(age) |>
        group_by(age) |>
        summarise(count = n()) |>
        mutate(percent = (count/nrow(quota_sample))*100)

####Gender####
gender_quota <- quota_sample|>
  select(Gender) |>
  group_by(Gender) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

####Race/Ethnicity####
race_quota <- quota_sample|>
  select(`race/ethnicity`) |>
  group_by(`race/ethnicity`) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

####Education####
education_quota <- quota_sample|>
  select(Education) |>
  group_by(Education) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

science_job_quota <- quota_sample|>
  select(Occupation) |>
  group_by(Occupation) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

####Income####
income_quota <- quota_sample|>
  select(Income) |>
  group_by(Income) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

####Social Use of iNaturalist####
inat_use_quota <- quota_sample|>
  select(inat_social) |>
  group_by(inat_social) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(quota_sample))*100)

####Years on iNaturalist####
mean(quota_sample$years_on_inat, na.rm = TRUE)
median(quota_sample$years_on_inat, na.rm = TRUE)

#*Convenience Sample####
conv_sample <- readRDS("Data/ANON_conv_cat_survey_results.rds")

####Age####
age_conv <- conv_sample|>
  select(age) |>
  group_by(age) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Gender####
gender_conv <- conv_sample|>
  select(Gender) |>
  group_by(Gender) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Race/Ethnicity####
race_conv <- conv_sample|>
  select(`race/ethnicity`) |>
  group_by(`race/ethnicity`) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Education####
education_conv <- conv_sample|>
  select(Education) |>
  group_by(Education) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

science_job_conv <- conv_sample|>
  select(Occupation) |>
  group_by(Occupation) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Income####
income_conv <- conv_sample|>
  select(Income) |>
  group_by(Income) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Social Use of iNaturalist####
inat_use_conv <- conv_sample|>
  select(inat_social) |>
  group_by(inat_social) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(conv_sample))*100)

####Years on iNaturalist####
mean(conv_sample$years_on_inat, na.rm = TRUE)
median(conv_sample$years_on_inat, na.rm = TRUE)

#*All responses####
survey_results <- rbind(quota_sample, conv_sample)
survey_results <- readRDS("Data/ANON_conv_cat_survey_results.rds")

####Age####
age_all <- survey_results|>
  select(age) |>
  group_by(age) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

no_na_age <- survey_results|>
  filter(!is.na(age)) |>
  mutate(age=factor(age,
                    levels = c("18 - 24", "25 - 34", "35 - 44", "45 - 54", "55 - 64", "65 - 74", "75 and up"),
                    ordered = TRUE))

levels(no_na_age$age)[median(as.numeric(no_na_age$age))]

####Gender####
gender_all <- survey_results|>
  select(Gender) |>
  group_by(Gender) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

####Race/Ethnicity####
race_all <- survey_results|>
  select(`race/ethnicity`) |>
  group_by(`race/ethnicity`) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

####Education####
education_all <- survey_results|>
  select(Education) |>
  group_by(Education) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

science_job_all <- survey_results|>
  select(Occupation) |>
  group_by(Occupation) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

####Income####
#unify the incomes 
survey_results$Income <- gsub(" a ", " to ", survey_results$Income)

income_all <- survey_results|>
  select(Income) |>
  group_by(Income) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

####Social Use of iNaturalist####
inat_use_all <- survey_results|>
  select(inat_social) |>
  group_by(inat_social) |>
  summarise(count = n()) |>
  mutate(percent = (count/nrow(survey_results))*100)

####Years on iNaturalist####
mean(survey_results$years_on_inat, na.rm = TRUE)
median(survey_results$years_on_inat, na.rm = TRUE)

####Correlation of Age and Income?####
#give a numeric value to age and income
survey_results$age_numeric <- sapply(survey_results$age, function(x) {
  range <- as.numeric(unlist(strsplit(x, "-")))
  mean(range) # Use the midpoint of the range
})

survey_results$Income <- gsub("\\$200,000 or more", "$200,000 to $250,000", survey_results$Income)
survey_results$income_numeric <- sapply(survey_results$Income, function(x) {
  range <- as.numeric(gsub("[\\$,]", "", unlist(strsplit(x, " to "))))
  mean(range)
})

corr_age_income <- cor(survey_results$age_numeric, survey_results$income_numeric, use = "complete.obs")

print(corr_age_income)

ggplot(survey_results, aes(x = age_numeric, y = income_numeric)) +
  geom_jitter(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Age vs Income", x = "Age", y = "Income") +
  theme_minimal()

