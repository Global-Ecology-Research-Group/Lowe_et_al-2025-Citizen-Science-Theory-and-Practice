# iNaturalist Motivations Data Cleaning
# Samantha K. Lowe
# 05/30/2024

library(tidyverse)
#Parts of this script involve operations using usernames which have been
#removed to maintain anonymity. Many data files needed to run this script cannot
#be provided to maintain respondent anonymity. This script is meant to show how we cleaned
#the data we saved directly from Qualtrics. Cleaned data files that result from this process
#have been anonymized and are available.

#Quota Sample####
#The following data file cannot be provided to maintain anonymity:
survey_results <- read_csv("num_iNaturalist Motivations - Final_July 19, 2024_10.36.csv")

####cleaning the data (numeric Likert)####
#this works using the raw csv file produced when data is exported from Qualtrics 
#change the column names for question 1
colnames(survey_results)[colnames(survey_results) == "Q1_1"] <- "Q1_science"
colnames(survey_results)[colnames(survey_results) == "Q1_2"] <- "Q1_fun"
colnames(survey_results)[colnames(survey_results) == "Q1_3"] <- "Q1_discovery"
colnames(survey_results)[colnames(survey_results) == "Q1_4"] <- "Q1_species"
colnames(survey_results)[colnames(survey_results) == "Q1_5"] <- "Q1_career"
colnames(survey_results)[colnames(survey_results) == "Q1_6"] <- "Q1_recognition"
colnames(survey_results)[colnames(survey_results) == "Q1_7"] <- "Q1_outside"
colnames(survey_results)[colnames(survey_results) == "Q1_8"] <- "Q1_exercise"
colnames(survey_results)[colnames(survey_results) == "Q1_9"] <- "Q1_protect"
colnames(survey_results)[colnames(survey_results) == "Q1_10"] <- "Q1_right"
colnames(survey_results)[colnames(survey_results) == "Q1_11"] <- "Q1_cs"
colnames(survey_results)[colnames(survey_results) == "Q1_12"] <- "Q1_request"
colnames(survey_results)[colnames(survey_results) == "Q1_13"] <- "Q1_connection"
colnames(survey_results)[colnames(survey_results) == "Q1_14"] <- "Q1_friends"
colnames(survey_results)[colnames(survey_results) == "Q1_15"] <- "Q1_metrics"

#change column name for Q2
colnames(survey_results)[colnames(survey_results) == "Q2"] <- "Q2_initial_motiv"

#change column names for Q3
colnames(survey_results)[colnames(survey_results) == "Q3_1"] <- "Q3_science"
colnames(survey_results)[colnames(survey_results) == "Q3_3"] <- "Q3_fun"
colnames(survey_results)[colnames(survey_results) == "Q3_4"] <- "Q3_discovery"
colnames(survey_results)[colnames(survey_results) == "Q3_5"] <- "Q3_species"
colnames(survey_results)[colnames(survey_results) == "Q3_6"] <- "Q3_career"
colnames(survey_results)[colnames(survey_results) == "Q3_7"] <- "Q3_recognition"
colnames(survey_results)[colnames(survey_results) == "Q3_8"] <- "Q3_outside"
colnames(survey_results)[colnames(survey_results) == "Q3_9"] <- "Q3_exercise"
colnames(survey_results)[colnames(survey_results) == "Q3_11"] <- "Q3_protect"
colnames(survey_results)[colnames(survey_results) == "Q3_12"] <- "Q3_right"
colnames(survey_results)[colnames(survey_results) == "Q3_14"] <- "Q3_cs"
colnames(survey_results)[colnames(survey_results) == "Q3_15"] <- "Q3_request"
colnames(survey_results)[colnames(survey_results) == "Q3_16"] <- "Q3_connection"
colnames(survey_results)[colnames(survey_results) == "Q3_19"] <- "Q3_friends"
colnames(survey_results)[colnames(survey_results) == "Q3_21"] <- "Q3_metrics"

#change column names for the rest of the questions
colnames(survey_results)[colnames(survey_results) == "Q4"] <- "years_on_inat"
colnames(survey_results)[colnames(survey_results) == "Q5"] <- "cat_obs_count"
colnames(survey_results)[colnames(survey_results) == "Q6"] <- "monthly_obs"
colnames(survey_results)[colnames(survey_results) == "Q7"] <- "inat_social"
colnames(survey_results)[colnames(survey_results) == "Q8"] <- "years_other_cs"
colnames(survey_results)[colnames(survey_results) == "Q9"] <- "username"

#remove rows for surveys that weren't completed at all (NAs in Q1)
survey_results <- survey_results |>
  filter(!is.na(Q1_science))

#get rid of first 2 rows which don't contain data
survey_results <- survey_results |>
  slice(-c(1,2))
#save this dataframe that includes all the variables Qualtrics gives in case I want it later
full_survey_results <- survey_results

#changes survey_results to have the results from the survey questions only
survey_results<- survey_results[,18:64]

#do this step if using the likert values as numbers
survey_results[1:15] <- lapply(survey_results[1:15], as.numeric)
survey_results$years_on_inat <- as.numeric(survey_results$years_on_inat)

# to generate fake obs_counts to look at the data that doesn't have an obs count: 
# Function to generate random number based on obs_count category:
generate_fake_obs_count <- function(category) {
  if (is.na(category)) {
    return(NA)
  } else if (category == "9") {
    return(sample(0:4, 1))
  } else if (category == "1") {
    return(sample(5:10, 1))
  } else if (category == "2") {
    return(sample(11:50, 1))
  } else if (category == "3") {
    return(sample(51:300, 1))
  } else if (category == "5") {
    return(sample(301:1000, 1))
  } else if (category == "8") {
    return(sample(1001:2000, 1))
  } else {
    return(NA)
  }
}

set.seed(123)

# Add fake_obs_count column
survey_results <- survey_results |>
  mutate(fake_obs_count = sapply(cat_obs_count, generate_fake_obs_count))

#add real observation counts for responses that gave usernames:
#first, correct usernames that were spelled wrong:
survey_results <- survey_results |>
  mutate(username = tolower(username))|>
  mutate(username = case_when(
    username == "a" ~ "b",
    username == "c" ~ "d",
    username == "e" ~ "f",
    username == "g" ~ "h",
    username == "i" ~ "j",
    username == "k" ~ NA,
    username == "0" ~ NA,
    username == "l" ~ NA,
    TRUE ~ username))

#then load in inat sample pool with obs from when respondents took the survey
#to maintain anonymity, this data file also cannot be provided:
inat_user_pool <- read_csv("quota_iNat_usernames_and_dates_w_obs.csv") |>
  select(username, num_obs)
colnames(inat_user_pool)[colnames(inat_user_pool) == "num_obs"] <- "observations_count"

survey_results <- left_join(survey_results, inat_user_pool, join_by(username))
survey_results <- survey_results|>
  distinct()

#check if all real usernames have obs counts:
sum(is.na(survey_results$username))
sum(is.na(survey_results$observations_count))

#recode the cat_obs_count column so that it has the range and not the Qualtrics-assigned number:
survey_results <- survey_results |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "9" ~ "0 - 4",
    cat_obs_count == "1" ~ "5 - 10",
    cat_obs_count == "2" ~ "11 - 50",
    cat_obs_count == "3" ~ "51 - 300",
    cat_obs_count == "5" ~ "301 - 1000",
    cat_obs_count == "8" ~ "greater than 1000",
    TRUE ~ cat_obs_count))

#save this as an RDS
saveRDS(survey_results, file = "intermediate_data/Survey_results.rds")
#save for combination later:
quota_num <- survey_results

####cleaning data with CATEGORICAL Likert variables####
#As stated above raw data cannot be provided to maintain anonymity:
cat_survey_results <- read_csv("cat_iNaturalist Motivations - Final_July 19, 2024_10.38.csv")
#this works using the raw csv file produced when you export from Qualtrics 
#change the column names for question 1
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_1"] <- "Q1_science"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_2"] <- "Q1_fun"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_3"] <- "Q1_discovery"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_4"] <- "Q1_species"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_5"] <- "Q1_career"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_6"] <- "Q1_recognition"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_7"] <- "Q1_outside"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_8"] <- "Q1_exercise"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_9"] <- "Q1_protect"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_10"] <- "Q1_right"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_11"] <- "Q1_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_12"] <- "Q1_request"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_13"] <- "Q1_connection"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_14"] <- "Q1_friends"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_15"] <- "Q1_metrics"

#change column name for Q2
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q2"] <- "Q2_initial_motiv"

#change column names for Q3
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_1"] <- "Q3_science"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_3"] <- "Q3_fun"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_4"] <- "Q3_discovery"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_5"] <- "Q3_species"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_6"] <- "Q3_career"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_7"] <- "Q3_recognition"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_8"] <- "Q3_outside"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_9"] <- "Q3_exercise"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_11"] <- "Q3_protect"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_12"] <- "Q3_right"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_14"] <- "Q3_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_15"] <- "Q3_request"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_16"] <- "Q3_connection"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_19"] <- "Q3_friends"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_21"] <- "Q3_metrics"

#change column names for rest of questions
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q4"] <- "years_on_inat"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q5"] <- "cat_obs_count"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q6"] <- "monthly_obs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q7"] <- "inat_social"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q8"] <- "years_other_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q9"] <- "username"

#remove rows for surveys that weren't completed at all (NAs in Q1)
cat_survey_results <- cat_survey_results |>
  filter(!is.na(Q1_science))

#get rid of first 2 rows which don't contain data
cat_survey_results <- cat_survey_results |>
  slice(-c(1,2))

#save this dataframe that includes all the variables Qualtrics gives us
full_cat_survey_results <- cat_survey_results

#changes survey_results to have the results from the survey questions only
cat_survey_results<- cat_survey_results[,18:64]

#do this step if using the likert values as numbers
cat_survey_results$years_on_inat <- as.numeric(cat_survey_results$years_on_inat)

# I want to generate fake obs_counts to look at the data that doesn't have an obs count: 
# Function to generate random number based on obs_count category:
generate_fake_obs_count <- function(category) {
  if (is.na(category)) {
    return(NA)
  } else if (category == "0 - 4") {
    return(sample(0:4, 1))
  } else if (category == "5 - 10") {
    return(sample(5:10, 1))
  } else if (category == "11 - 50") {
    return(sample(11:50, 1))
  } else if (category == "51 - 300") {
    return(sample(51:300, 1))
  } else if (category == "301 - 1000") {
    return(sample(301:1000, 1))
  } else if (category == "greater than 1000") {
    return(sample(1001:2000, 1))
  } else {
    return(NA)
  }
}

set.seed(123)

# Add fake_obs_count column
cat_survey_results <- cat_survey_results |>
  mutate(fake_obs_count = sapply(cat_obs_count, generate_fake_obs_count))

#add real observation counts for responses that gave usernames:
#first, correct usernames that were spelled wrong:
cat_survey_results <- cat_survey_results |>
  mutate(username = tolower(username))|>
  mutate(username = case_when(
    username == "a" ~ "b",
    username == "c" ~ "d",
    username == "e" ~ "f",
    username == "g" ~ "h",
    username == "i" ~ "j",
    username == "k" ~ NA,
    username == "0" ~ NA,
    username == "l" ~ NA,
    TRUE ~ username))

#then load in inat sample pool
#data file not provided to preserve anonymity:
inat_user_pool <- read_csv("quota_iNat_usernames_and_dates_w_obs.csv") |>
  select(username, num_obs)
colnames(inat_user_pool)[colnames(inat_user_pool) == "num_obs"] <- "observations_count"

cat_survey_results <- left_join(cat_survey_results, inat_user_pool, join_by(username))
cat_survey_results <- cat_survey_results|>
  distinct()

#check if all real usernames have obs counts:
sum(is.na(cat_survey_results$username))
sum(is.na(cat_survey_results$observations_count))

#save this as an RDS
saveRDS(cat_survey_results, file = "intermediate_data/cat_survey_results.rds")
#save for combination later:
quota_cat <- cat_survey_results

#Convenience Sample####
#raw data cannot be provided to preserve respondent anonymity:
spanish_survey_results <- read_csv("data/num_spanish_iNaturalist Motivations - Spanish Version Final Convenience Sample_July 19, 2024_10.42.csv")|>
  slice(-c(1,2))
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Q3_22"] <- "Q3_3"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Edad"] <- "age"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Género"] <- "Gender"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Género_4_TEXT"] <- "Gender_4_TEXT"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Raza/etnia"] <- "race/ethnicity"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Raza/etnia_13_TEXT"] <- "race/ethnicity_13_TEXT"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Educación"] <- "Education"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Ingreso"] <- "Income"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Código postal"] <- "Zipcode"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Ocupación"] <- "Occupation"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Comentarios"] <- "Comment"
survey_results <- read_csv("data/num_iNaturalist Motivations - Final Convenience Sample_July 19, 2024_10.40.csv") 
survey_results <- rbind(survey_results, spanish_survey_results)

####cleaning the data (numeric Likert)####
#this works using the raw csv file produced when you export from Qualtrics 
#change the column names for question 1
colnames(survey_results)[colnames(survey_results) == "Q1_1"] <- "Q1_science"
colnames(survey_results)[colnames(survey_results) == "Q1_2"] <- "Q1_fun"
colnames(survey_results)[colnames(survey_results) == "Q1_3"] <- "Q1_discovery"
colnames(survey_results)[colnames(survey_results) == "Q1_4"] <- "Q1_species"
colnames(survey_results)[colnames(survey_results) == "Q1_5"] <- "Q1_career"
colnames(survey_results)[colnames(survey_results) == "Q1_6"] <- "Q1_recognition"
colnames(survey_results)[colnames(survey_results) == "Q1_7"] <- "Q1_outside"
colnames(survey_results)[colnames(survey_results) == "Q1_8"] <- "Q1_exercise"
colnames(survey_results)[colnames(survey_results) == "Q1_9"] <- "Q1_protect"
colnames(survey_results)[colnames(survey_results) == "Q1_10"] <- "Q1_right"
colnames(survey_results)[colnames(survey_results) == "Q1_11"] <- "Q1_cs"
colnames(survey_results)[colnames(survey_results) == "Q1_12"] <- "Q1_request"
colnames(survey_results)[colnames(survey_results) == "Q1_13"] <- "Q1_connection"
colnames(survey_results)[colnames(survey_results) == "Q1_14"] <- "Q1_friends"
colnames(survey_results)[colnames(survey_results) == "Q1_15"] <- "Q1_metrics"

#change column name for Q2
colnames(survey_results)[colnames(survey_results) == "Q2"] <- "Q2_initial_motiv"

#change column names for Q3
colnames(survey_results)[colnames(survey_results) == "Q3_1"] <- "Q3_science"
colnames(survey_results)[colnames(survey_results) == "Q3_3"] <- "Q3_fun"
colnames(survey_results)[colnames(survey_results) == "Q3_4"] <- "Q3_discovery"
colnames(survey_results)[colnames(survey_results) == "Q3_5"] <- "Q3_species"
colnames(survey_results)[colnames(survey_results) == "Q3_6"] <- "Q3_career"
colnames(survey_results)[colnames(survey_results) == "Q3_7"] <- "Q3_recognition"
colnames(survey_results)[colnames(survey_results) == "Q3_8"] <- "Q3_outside"
colnames(survey_results)[colnames(survey_results) == "Q3_9"] <- "Q3_exercise"
colnames(survey_results)[colnames(survey_results) == "Q3_11"] <- "Q3_protect"
colnames(survey_results)[colnames(survey_results) == "Q3_12"] <- "Q3_right"
colnames(survey_results)[colnames(survey_results) == "Q3_14"] <- "Q3_cs"
colnames(survey_results)[colnames(survey_results) == "Q3_15"] <- "Q3_request"
colnames(survey_results)[colnames(survey_results) == "Q3_16"] <- "Q3_connection"
colnames(survey_results)[colnames(survey_results) == "Q3_19"] <- "Q3_friends"
colnames(survey_results)[colnames(survey_results) == "Q3_21"] <- "Q3_metrics"

#change column names for rest of questions
colnames(survey_results)[colnames(survey_results) == "Q4"] <- "years_on_inat"
colnames(survey_results)[colnames(survey_results) == "Q5"] <- "cat_obs_count"
colnames(survey_results)[colnames(survey_results) == "Q6"] <- "monthly_obs"
colnames(survey_results)[colnames(survey_results) == "Q7"] <- "inat_social"
colnames(survey_results)[colnames(survey_results) == "Q8"] <- "years_other_cs"
colnames(survey_results)[colnames(survey_results) == "Q9"] <- "username"

#remove rows for surveys that weren't completed at all (NAs in Q1)
survey_results <- survey_results |>
  filter(!is.na(Q1_science))

#get rid of first 2 rows which don't contain data
survey_results <- survey_results |>
  slice(-c(1,2))

#save this dataframe that includes all the variables Qualtrics gives in case I want it later
full_survey_results <- survey_results

#changes survey_results to have the results from the survey questions only
survey_results<- survey_results[,18:64]

#do this step if using the likert values as numbers
survey_results[1:15] <- lapply(survey_results[1:15], as.numeric)
survey_results$years_on_inat <- as.numeric(survey_results$years_on_inat)

# to generate fake obs_counts to look at the data that doesn't have an obs count: 
# Function to generate random number based on obs_count category:
generate_fake_obs_count <- function(category) {
  if (is.na(category)) {
    return(NA)
  } else if (category == "9") {
    return(sample(0:4, 1))
  } else if (category == "1") {
    return(sample(5:10, 1))
  } else if (category == "2") {
    return(sample(11:50, 1))
  } else if (category == "3") {
    return(sample(51:300, 1))
  } else if (category == "5") {
    return(sample(301:1000, 1))
  } else if (category == "8") {
    return(sample(1001:2000, 1))
  } else {
    return(NA)
  }
}

set.seed(123)

# Add fake_obs_count column
survey_results <- survey_results |>
  mutate(fake_obs_count = sapply(cat_obs_count, generate_fake_obs_count))

#add real observation counts for responses that gave usernames(start by editing usernames):
survey_results <- survey_results |>
  mutate(username = tolower(username))|>
  filter(!(username %in% c("sam_test", "sam_test_2")))|> #gets rid of 2 responses I (Samantha Lowe) did to make sure the survey worked
  mutate(username = case_when(
    username == "a" ~ "b",
    username == "c" ~ "d",
    username == "e" ~ "f",
    username == "g" ~ "h",
    username == "i" ~ "j",
    username == "k" ~ "l",
    username == "m" ~ "n",
    username == "o" ~ "p",
    username == "q" ~ "r",
    username == "s" ~ "t",
    username == "n/a" ~ NA,
    username == "-" ~ NA,
    username == "u" ~ NA,
    username == "v" ~ NA,
    username == "w" ~ NA,
    username == "x" ~ NA,
    TRUE ~ username))

#then load in inat sample pool
#this data file is not provided to protect anonymity of respondents:
inat_user_pool <- read_csv("iNat_usernames_and_dates_w_obs.csv") |>
  select(username, num_obs)
colnames(inat_user_pool)[colnames(inat_user_pool) == "num_obs"] <- "observations_count"

survey_results <- left_join(survey_results, inat_user_pool, join_by(username))
survey_results <- survey_results|>
  distinct()

#check if all real usernames have obs counts:
sum(is.na(survey_results$username))
sum(is.na(survey_results$observations_count))

#recode the cat_obs_count column so that it has the range and not the Qualtrics-assigned number:
survey_results <- survey_results |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "9" ~ "0 - 4",
    cat_obs_count == "1" ~ "5 - 10",
    cat_obs_count == "2" ~ "11 - 50",
    cat_obs_count == "3" ~ "51 - 300",
    cat_obs_count == "5" ~ "301 - 1000",
    cat_obs_count == "8" ~ "greater than 1000",
    TRUE ~ cat_obs_count))

#save this as an RDS
saveRDS(survey_results, file = "intermediate_data/conv_survey_results.rds")

#save for combination later:
conv_num <- survey_results

####cleaning data with CATEGORICAL Likert variables####
spanish_survey_results <- read_csv("cat_spanish_iNaturalist Motivations - Spanish Version Final Convenience Sample_July 19, 2024_10.41.csv")|>
  slice(-c(1,2))
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Q3_22"] <- "Q3_3"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Edad"] <- "age"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Género"] <- "Gender"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Género_4_TEXT"] <- "Gender_4_TEXT"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Raza/etnia"] <- "race/ethnicity"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Raza/etnia_13_TEXT"] <- "race/ethnicity_13_TEXT"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Educación"] <- "Education"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Ingreso"] <- "Income"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Código postal"] <- "Zipcode"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Ocupación"] <- "Occupation"
colnames(spanish_survey_results)[colnames(spanish_survey_results) == "Comentarios"] <- "Comment"
cat_survey_results <- read_csv("cat_iNaturalist Motivations - Final Convenience Sample_July 19, 2024_10.40.csv")
cat_survey_results <- rbind(cat_survey_results, spanish_survey_results)

#this works using the raw csv file produced when you export from Qualtrics 
#change the column names for question 1
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_1"] <- "Q1_science"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_2"] <- "Q1_fun"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_3"] <- "Q1_discovery"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_4"] <- "Q1_species"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_5"] <- "Q1_career"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_6"] <- "Q1_recognition"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_7"] <- "Q1_outside"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_8"] <- "Q1_exercise"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_9"] <- "Q1_protect"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_10"] <- "Q1_right"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_11"] <- "Q1_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_12"] <- "Q1_request"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_13"] <- "Q1_connection"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_14"] <- "Q1_friends"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q1_15"] <- "Q1_metrics"

#change column name for Q2
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q2"] <- "Q2_initial_motiv"

#change column names for Q3
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_1"] <- "Q3_science"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_3"] <- "Q3_fun"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_4"] <- "Q3_discovery"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_5"] <- "Q3_species"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_6"] <- "Q3_career"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_7"] <- "Q3_recognition"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_8"] <- "Q3_outside"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_9"] <- "Q3_exercise"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_11"] <- "Q3_protect"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_12"] <- "Q3_right"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_14"] <- "Q3_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_15"] <- "Q3_request"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_16"] <- "Q3_connection"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_19"] <- "Q3_friends"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q3_21"] <- "Q3_metrics"

#change column names for rest of questions
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q4"] <- "years_on_inat"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q5"] <- "cat_obs_count"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q6"] <- "monthly_obs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q7"] <- "inat_social"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q8"] <- "years_other_cs"
colnames(cat_survey_results)[colnames(cat_survey_results) == "Q9"] <- "username"

#remove rows for surveys that weren't completed at all (NAs in Q1)
cat_survey_results <- cat_survey_results |>
  filter(!is.na(Q1_science))

#get rid of first 2 rows which don't contain data
cat_survey_results <- cat_survey_results |>
  slice(-c(1,2))
#save this dataframe that includes all the variables Qualtrics gives in case I want it later
full_cat_survey_results <- cat_survey_results

#changes survey_results to have the results from the survey questions only
cat_survey_results<- cat_survey_results[,18:64]

#do this step if using the likert values as numbers
cat_survey_results$years_on_inat <- as.numeric(cat_survey_results$years_on_inat)

# to generate fake obs_counts to look at the data that doesn't have an obs count: 
# Function to generate random number based on obs_count category:
generate_fake_obs_count <- function(category) {
  if (is.na(category)) {
    return(NA)
  } else if (category == "0 - 4") {
    return(sample(0:4, 1))
  } else if (category == "5 - 10") {
    return(sample(5:10, 1))
  } else if (category == "11 - 50") {
    return(sample(11:50, 1))
  } else if (category == "51 - 300") {
    return(sample(51:300, 1))
  } else if (category == "301 - 1000") {
    return(sample(301:1000, 1))
  } else if (category == "greater than 1000") {
    return(sample(1001:2000, 1))
  } else {
    return(NA)
  }
}

set.seed(123)

# Add fake_obs_count column
cat_survey_results <- cat_survey_results |>
  mutate(fake_obs_count = sapply(cat_obs_count, generate_fake_obs_count))

#add real observation counts for responses that gave usernames(start by editing usernames):
cat_survey_results <- cat_survey_results |>
  mutate(username = tolower(username))|>
  filter(!(username %in% c("sam_test", "sam_test_2")))|> #removes 2 responses I (Samantha Lowe) did to make sure the survey ran properly
  mutate(username = case_when(
    username == "a" ~ "b",
    username == "c" ~ "d",
    username == "e" ~ "f",
    username == "g" ~ "h",
    username == "i" ~ "j",
    username == "k" ~ "l",
    username == "m" ~ "n",
    username == "o" ~ "p",
    username == "q" ~ "r",
    username == "s" ~ "t",
    username == "n/a" ~ NA,
    username == "-" ~ NA,
    username == "u" ~ NA,
    username == "v" ~ NA,
    username == "w" ~ NA,
    username == "x" ~ NA,
    TRUE ~ username))

#then load in inat sample pool
#this data isn't provided to maintain respondent anonymity:
inat_user_pool <- read_csv("iNat_usernames_and_dates_w_obs.csv") |>
select(username, num_obs)
colnames(inat_user_pool)[colnames(inat_user_pool) == "num_obs"] <- "observations_count"

cat_survey_results <- left_join(cat_survey_results, inat_user_pool, join_by(username))
cat_survey_results <- cat_survey_results|>
  distinct()

#check if all real usernames have obs counts:
sum(is.na(cat_survey_results$username))
sum(is.na(cat_survey_results$observations_count))

#save this as an RDS
saveRDS(cat_survey_results, file = "intermediate_data/conv_cat_survey_results.rds")
#save for combination later:
conv_cat <- cat_survey_results

#All responses: combine cleaned quota and convenience data to have files with data for all responses:####
####numeric####
all_numeric <- rbind(quota_num, conv_num)
saveRDS(all_numeric, file = "intermediate_data/all_survey_results.rds")

####categorical####
all_categorical <- rbind(quota_cat, conv_cat)
saveRDS(all_categorical, file = "intermediate_data/all_cat_survey_results.rds")
