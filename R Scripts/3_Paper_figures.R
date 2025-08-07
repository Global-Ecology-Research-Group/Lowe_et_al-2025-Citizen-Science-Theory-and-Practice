#Figures
#Samantha K. Lowe
#August 2025
library(tidyverse)
library(likert)
library(forcats)
library(scales)

survey_results <- readRDS("Data/ANON_all_survey_results.rds")
cat_survey_results <- readRDS("Data/ANON_all_cat_survey_results.rds")

#Figure 1 ##############
#### Likert of motivation ACROSS all observations ###########
survey_data <- cat_survey_results|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

#Choose 1 of the heading choices (paper uses abbreviated ones): 
VarHeadings <- c("Contributing to important scientific research and conservation efforts",
                 "Having fun", "Discovering new information about ecosystems where I live",
                 "Improving my knowledge about species, especially by identifying species I am unfamiliar with",
                 "Advancing my current or future career",
                 "Gaining recognition and respect from others",
                 "Getting outside and enjoying time in nature",
                 "Exercising and getting fresh air",
                 "Protecting/improving nature in a specific place",
                 "Believing that restoring the environment is the right thing to do",
                 "Holding the belief that citizen science is important",
                 "Responding to a direct request (through my education or another organization)",
                 "Feeling connected to nature/attachment to a particular place",
                 "Building friendships with other people who enjoy iNaturalist",
                 "Watching my personal metrics on the platform increase as I submit more observations")
#names(survey_data) <- VarHeadings
#or
AbbrHeadings <- c("Science and conservation",
                 "Fun", "Discovery",
                 "Species knowledge",
                 "Career",
                 "Recognition",
                 "Getting outside",
                 "Exercise",
                 "Protecting nature",
                 "Right thing to do",
                 "Citizen science",
                 "Direct request",
                 "Connection",
                 "Building friendships",
                 "Personal metrics")
names(survey_data) <- AbbrHeadings

likert(survey_data)

p <-  likert(survey_data)
likertplot_all <- likert.bar.plot(p, legend.position = "right") +
     theme(text = element_text(size = rel(6)),
           axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "All respondents") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.text.y = element_text(size = rel(1.5)))+
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))

plot(likertplot_all)

#ggsave("figures/FINAL_Figure1.jpeg", width = 11, height = 6, units = "in", dpi = 300)
#ggsave("figures/Likert_all_obs.jpeg", likertplot_all,width = 11 , height = 6,units = "in" )
#ggsave("figures/Likert_all_obs_abbr.jpeg", likertplot_all,width = 11 , height = 6,units = "in" )

#Supplementary Figure 4####
conv_cat_survey_results <- readRDS("Data/Convenience_sample.rds")

#Likert motivation across all Convenience sample responses
survey_data <- conv_cat_survey_results|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

VarHeadings <- c("Contributing to important scientific research and conservation efforts",
                 "Having fun", "Discovering new information about ecosystems where I live",
                 "Improving my knowledge about species, especially by identifying species I am unfamiliar with",
                 "Advancing my current or future career",
                 "Gaining recognition and respect from others",
                 "Getting outside and enjoying time in nature",
                 "Exercising and getting fresh air",
                 "Protecting/improving nature in a specific place",
                 "Believing that restoring the environment is the right thing to do",
                 "Holding the belief that citizen science is important",
                 "Responding to a direct request (through my education or another organization)",
                 "Feeling connected to nature/attachment to a particular place",
                 "Building friendships with other people who enjoy iNaturalist",
                 "Watching my personal metrics on the platform increase as I submit more observations")
names(survey_data) <- VarHeadings

likert(survey_data)

p <-  likert(survey_data)
likertplot_all <- likert.bar.plot(p, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(4)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "All Observation Groups - Convenience Sample") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))
plot(likertplot_all)

#Likert motivation across all quota sample responses
quota_cat_survey_results <- readRDS("Data/ANON_cat_survey_results.rds")
survey_data <- quota_cat_survey_results|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

p <-  likert(survey_data)
likertplot_all <- likert.bar.plot(p, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(4)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "All Observation Groups - Quota Sample") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))
plot(likertplot_all)

#Supplementary Figures 6,7,8,9, and 10####
#### Likert of motivation different observation counts###########
# Likert motivations across 5 cat_obs_count groups
#### 0 - 10 observations####
survey_data <- cat_survey_results|>
  filter(cat_obs_count == "0 - 4"|cat_obs_count == "5 - 10")|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

z <-  likert(survey_data)
likertplot_zeroten <- likert.bar.plot(z, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(6)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "0 - 10 Observations") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))
plot(likertplot_zeroten)
#ggsave("figures/Likert_all_obs_zeroten.jpeg", likertplot_zeroten,width = 11 , height = 6,units = "in" )

#### 11 - 50 observations####
survey_data <- cat_survey_results|>
  filter(cat_obs_count == "11 - 50")|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

e <-  likert(survey_data)
likertplot_elevenfifty <- likert.bar.plot(e, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(6)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "11 - 50 Observations") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))
plot(likertplot_elevenfifty)
#ggsave("figures/Likert_all_obs_elevenfifty.jpeg", likertplot_elevenfifty,width = 11 , height = 6,units = "in" )

#### 51 - 300 observations####
survey_data <- cat_survey_results|>
  filter(cat_obs_count == "51 - 300")|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

f <-  likert(survey_data)
likertplot_fiftyonethreehun <- likert.bar.plot(f, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(6)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "51 - 300 Observations") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))
plot(likertplot_fiftyonethreehun)
#ggsave("figures/Likert_all_obs_fiftyonethreehun.jpeg", likertplot_fiftyonethreehun,width = 11 , height = 6,units = "in" )

#### 301 - 1000####
survey_data <- cat_survey_results|>
  filter(cat_obs_count == "301 - 1000")|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

t <-  likert(survey_data)
likertplot_threehundone <- likert.bar.plot(t, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(6)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "301 - 1000 Observations") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))
plot(likertplot_threehundone)
#ggsave("figures/Likert_all_obs_threehundone.jpeg", likertplot_threehundone,width = 11 , height = 6,units = "in" )

#### greater than 1000 observations####
survey_data <- cat_survey_results|>
  filter(cat_obs_count == "greater than 1000")|>
  select(Q1_science, Q1_fun, Q1_discovery, Q1_species, Q1_career, Q1_recognition,
         Q1_outside, Q1_exercise, Q1_protect, Q1_right, Q1_cs, Q1_request, 
         Q1_connection, Q1_friends, Q1_metrics)

factor_levels <- c("Not at all important",
                   "Slightly important",
                   "Moderately important",
                   "Very important",
                   "Extremely important")

survey_data$Q1_science <- factor(survey_data$Q1_science, levels = factor_levels)
survey_data$Q1_fun <- factor(survey_data$Q1_fun, levels = factor_levels)
survey_data$Q1_discovery <- factor(survey_data$Q1_discovery, levels = factor_levels)
survey_data$Q1_species <- factor(survey_data$Q1_species, levels = factor_levels)
survey_data$Q1_career <- factor(survey_data$Q1_career, levels = factor_levels)
survey_data$Q1_recognition <- factor(survey_data$Q1_recognition, levels = factor_levels)
survey_data$Q1_outside <- factor(survey_data$Q1_outside, levels = factor_levels)
survey_data$Q1_exercise <- factor(survey_data$Q1_exercise, levels = factor_levels)
survey_data$Q1_protect <- factor(survey_data$Q1_protect, levels = factor_levels)
survey_data$Q1_right <- factor(survey_data$Q1_right, levels = factor_levels)
survey_data$Q1_cs <- factor(survey_data$Q1_cs, levels = factor_levels)
survey_data$Q1_request <- factor(survey_data$Q1_request, levels = factor_levels)
survey_data$Q1_connection <- factor(survey_data$Q1_connection, levels = factor_levels)
survey_data$Q1_friends <- factor(survey_data$Q1_friends, levels = factor_levels)
survey_data$Q1_metrics <- factor(survey_data$Q1_metrics, levels = factor_levels)

survey_data <- as.data.frame(survey_data)

names(survey_data) <- VarHeadings

likert(survey_data)

g <-  likert(survey_data)
likertplot_greaterthousand <- likert.bar.plot(g, legend.position = "right", text.size = 4) +
  theme(text = element_text(size = rel(6)),
        axis.text.y = element_text(size = rel(2))) +
  theme_update(legend.text = element_text(size = rel(0.7))) +
  labs(title = "Greater than 1000 Observations") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5)) +
  theme(axis.title.y.left = element_text(color = "black"))+
  theme(legend.background = element_rect(fill = "transparent"))
plot(likertplot_greaterthousand)
#ggsave("figures/Likert_all_obs_greaterthousand.jpeg", likertplot_greaterthousand,width = 11 , height = 6,units = "in" )

#Figure 2####
####Percent importance of motivations by observation count groups####
survey_link_intermediate <- survey_results |>
  select(Q1_science:Q1_metrics, cat_obs_count)|>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count))|>
  pivot_longer(cols=Q1_science:Q1_metrics,
               names_to=c("motivation"),
               values_to="Likert") |>
  filter(Likert == 4 | Likert == 5)

link_summary <- survey_link_intermediate|>
  group_by(motivation, cat_obs_count)|>
  summarise(number_important = n())|>
  mutate(motivation = case_when(
    motivation == "Q1_career" ~ "Career",
    motivation == "Q1_connection" ~ "Connection",
    motivation == "Q1_cs" ~ "Citizen science",
    motivation == "Q1_discovery" ~ "Discovery",
    motivation == "Q1_exercise" ~ "Exercise",
    motivation == "Q1_friends" ~ "*Building friendships",
    motivation == "Q1_fun" ~ "Fun",
    motivation == "Q1_metrics" ~ "*Personal metrics",
    motivation == "Q1_outside" ~ "Getting outside",
    motivation == "Q1_protect" ~ "Protecting nature",
    motivation == "Q1_recognition" ~ "*Recognition",
    motivation == "Q1_request" ~ "Direct request",
    motivation == "Q1_right" ~  "Right thing to do",
    motivation == "Q1_science" ~ "*Science and conservation",
    motivation == "Q1_species" ~ "Species knowledge"))

#to get percent importance for each cat_obs_group, split into 5 dfs and add percent importance then rejoin
zeroten <- link_summary|>
  filter(cat_obs_count == "0 - 10") |>
  mutate(percent_importance = ((number_important/(sum(survey_results$cat_obs_count == "0 - 4", na.rm = TRUE) + sum(survey_results$cat_obs_count == "5 - 10", na.rm = TRUE)))*100))

elevenfifty <- link_summary|>
  filter(cat_obs_count == "11 - 50") |>
  mutate(percent_importance = ((number_important/(sum(survey_results$cat_obs_count == "11 - 50", na.rm = TRUE))*100)))

fiftyonethreehun <- link_summary|>
  filter(cat_obs_count == "51 - 300") |>
  mutate(percent_importance = ((number_important/(sum(survey_results$cat_obs_count == "51 - 300", na.rm = TRUE))*100)))

threehunthousand <- link_summary|>
  filter(cat_obs_count == "301 - 1000") |>
  mutate(percent_importance = ((number_important/(sum(survey_results$cat_obs_count == "301 - 1000", na.rm = TRUE))*100)))

greaterthousand <- link_summary|>
  filter(cat_obs_count == "greater than 1000") |>
  mutate(percent_importance = ((number_important/(sum(survey_results$cat_obs_count == "greater than 1000", na.rm = TRUE))*100)))

#resave link_summary by joining 5 dfs
link_summary <- rbind(zeroten, elevenfifty,
                      fiftyonethreehun, threehunthousand, greaterthousand)
link_summary$cat_obs_count <- factor(link_summary$cat_obs_count,
                                     levels=c("0 - 10", "11 - 50",
                                              "51 - 300", "301 - 1000",
                                              "greater than 1000"))
#rename factor levels to meet CSTP house standards:
link_summary$cat_obs_count <- fct_recode(link_summary$cat_obs_count,
                                         "0–10" = "0 - 10",
                                         "11–50"  = "11 - 50",
                                         "51–300" = "51 - 300",
                                         "301–1000"  = "301 - 1000",
                                         ">1000" = "greater than 1000")

#Make plot:
ggplot(data= link_summary, mapping = aes(x = motivation, y = percent_importance, fill = motivation)) +
  geom_bar(stat = "identity") +
  facet_wrap(~cat_obs_count) +
  scale_fill_viridis_d(option = "magma")+
  guides(fill = "none")+
  labs(x = "Motivation", y = "Percent importance (%)")+
  coord_flip() +
  theme_bw()
#ggsave("figures/Figure2_FINAL.jpeg", width = 11, height = 6, units = "in", dpi = 300)

#Figure 3####
####How do motivations rated highly differ####
#number of people that didn't do any rankings for Q3:
cols <- c("Q3_science",             "Q3_fun",                
          "Q3_discovery",           "Q3_species",             "Q3_career",             
          "Q3_recognition",         "Q3_outside",             "Q3_exercise",           
          "Q3_protect",             "Q3_right",               "Q3_cs",                 
          "Q3_request",             "Q3_connection",          "Q3_friends",            
          "Q3_metrics")
no_Q3ranks <- survey_results|>
  filter(if_all(all_of(cols), is.na)) 

# 19 people didn't respond
#one dataframe where each motivation is its own column
Q3_investigation <- survey_results |>
  select(Q3_science: cat_obs_count, observations_count) |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))
Q3_investigation[1:15] <- lapply(Q3_investigation[1:15], as.numeric)

#one 'long' dataframe where motivation is a column with 15 different categories
Q3_investigation_long <- survey_results |>
  select(Q3_science:Q3_metrics, cat_obs_count, observations_count) |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))|>
  pivot_longer(cols=Q3_science:Q3_metrics,
               names_to=c("motivation"),
               values_to="Ranking")
Q3_investigation_long$Ranking <- as.numeric(Q3_investigation_long$Ranking)

na_counts<- sapply(Q3_investigation[1:15], function(x) sum(is.na(x)))
means <- c(mean(Q3_investigation$Q3_science, na.rm = TRUE),
           mean(Q3_investigation$Q3_fun, na.rm = TRUE),
           mean(Q3_investigation$Q3_discovery, na.rm = TRUE),
           mean(Q3_investigation$Q3_species, na.rm = TRUE),
           mean(Q3_investigation$Q3_career, na.rm = TRUE),
           mean(Q3_investigation$Q3_recognition, na.rm = TRUE),
           mean(Q3_investigation$Q3_outside, na.rm = TRUE),
           mean(Q3_investigation$Q3_exercise, na.rm = TRUE),
           mean(Q3_investigation$Q3_protect, na.rm = TRUE),
           mean(Q3_investigation$Q3_right, na.rm = TRUE),
           mean(Q3_investigation$Q3_cs, na.rm = TRUE),
           mean(Q3_investigation$Q3_request, na.rm = TRUE),
           mean(Q3_investigation$Q3_connection, na.rm = TRUE),
           mean(Q3_investigation$Q3_friends, na.rm = TRUE),
           mean(Q3_investigation$Q3_metrics, na.rm = TRUE))

#Summary table to understand data
Q3_response_summary <- as.data.frame(na_counts) |>
  mutate(rank_count = ((nrow(Q3_investigation) - na_counts))) |>
  mutate(percent_ranked = ((rank_count/nrow(Q3_investigation))*100)) |>
  mutate(mean_rank = means)
#na_counts is how many people didn't mark a rank (either wasn't ranked 4 or 5
#in likert or they didn't answer Q3). rank_count is how many people ranked that
#motivation. percent_ranked is what percentage of respondents provided a rank
#for that motivation. mean_rank is the average rank of each motivation.

#Takeaways based on summary: species knowledge is ranked 4 or 5 the most often and 
#of highly ranked motivations has the highest average rank of 2.27
obs_factor_levels <- c("0 - 10", "11 - 50", "51 - 300", "301 - 1000",
                       "greater than 1000")
Q3_long_grouped <- Q3_investigation_long |>
  filter(!is.na(cat_obs_count))|>
  group_by(motivation, cat_obs_count) |>
  summarise(mean_rank = mean(Ranking, na.rm = TRUE))

#for visualizing purposes, factor obs count and change motivation names:
Q3_long_grouped <- Q3_long_grouped |>
  mutate(motivation = case_when(
    motivation == "Q3_career" ~ "Career",
    motivation == "Q3_connection" ~ "Connection",
    motivation == "Q3_cs" ~ "Citizen science",
    motivation == "Q3_discovery" ~ "Discovery",
    motivation == "Q3_exercise" ~ "Exercise",
    motivation == "Q3_friends" ~ "Building friendships",
    motivation == "Q3_fun" ~ "Fun",
    motivation == "Q3_metrics" ~ "Personal metrics",
    motivation == "Q3_outside" ~ "Getting outside",
    motivation == "Q3_protect" ~ "Protecting nature",
    motivation == "Q3_recognition" ~ "Recognition",
    motivation == "Q3_request" ~ "Direct request",
    motivation == "Q3_right" ~  "Right thing to do",
    motivation == "Q3_science" ~ "Science and conservation",
    motivation == "Q3_species" ~ "Species knowledge"))
Q3_long_grouped$cat_obs_count <- factor(Q3_long_grouped$cat_obs_count,
                                        levels = obs_factor_levels)
#rename factors to meet CSTP house standards:
Q3_long_grouped$cat_obs_count <- fct_recode(Q3_long_grouped$cat_obs_count,
                                            "0–10" = "0 - 10",
                                            "11–50"  = "11 - 50",
                                            "51–300" = "51 - 300",
                                            "301–1000"  = "301 - 1000",
                                            ">1000" = "greater than 1000")

#to better visualize them I'm breaking this into 3 dataframes by motivation,
#according to the overall ranks from Q3_response summary. Q3_long_grouped_1 will be the top 5 motivations.
#Figure 3 plot:
Q3_long_grouped_1 <- Q3_long_grouped |>
  filter(motivation == "Species knowledge" | motivation == "Discovery" |
           motivation == "Citizen science" |motivation == "Fun" | 
           motivation == "Connection")

ggplot(data = Q3_long_grouped_1, mapping = aes(x = cat_obs_count, y = mean_rank,
                                               color = motivation, shape = motivation)) +
  geom_point(size = 4) +
  scale_y_reverse() +
  geom_line(aes(group = motivation))+
  labs(x = "Observation count", y = "Mean rank", color = "Motivation",
       shape = "Motivation") +
  theme_bw() +
  theme(axis.text.x = element_text(hjust = 1, angle = 25))
#ggsave("figures/Figure3_FINAL.jpeg", width = 7, height = 4.5, units = "in", dpi = 300)

#Key takeaways from this: Species knowledge is ranked highly among other top motivators across 
#all observation count groups.Discovery follows a similar pattern, but with a drop in importance for 
# greater than 1000 obs. Fun is ranked more important for lower level observation groups
#than high obs count groups (starting at 4.5 going to 5.5).

#Figure 4 ####
#### iNat obs vs. likert ratings for each motivation####
#rating for each motivation by each respondent:
all_likert_questions_data <- survey_results %>%
  dplyr::select(Q1_science:Q1_metrics, observations_count) %>%
  pivot_longer(
    cols=Q1_science:Q1_metrics,
    names_to=c("motivation"),
    values_to="Likert rating"
  )

custom_headers <- c(Q1_career = "Career**",
                    Q1_connection = "Connection",
                   Q1_cs = "Citizen science**",
                   Q1_discovery = "Discovery",
                   Q1_exercise = "Exercise",
                   Q1_friends = "Building friendships**",
                   Q1_fun = "Fun",
                   Q1_metrics = "Personal metrics**",
                   Q1_outside = "Getting outside",
                   Q1_protect = "Protecting nature",
                   Q1_recognition = "Recognition**",
                   Q1_request = "Direct request",
                   Q1_right = "Right thing to do",
                   Q1_science = "Science and conservation**",
                   Q1_species = "Species knowledge")

####Supplementary Figure 11####
ggplot(all_likert_questions_data, aes(x=observations_count, y=`Likert rating`))+
  geom_point(alpha = 0.6, size = 0.8, color = "purple4",fill = "purple4")+
  facet_wrap(~motivation, ncol=3, labeller = labeller(motivation = custom_headers))+
  scale_x_log10(labels = function(x) format(x, scientific = FALSE))+
  scale_y_continuous(limits = c(1, 5.25)) +
  labs(x = "Number of observations") +
  theme_bw() +
  theme(plot.margin = margin(t = 0, r = 10, b = 0, l = 2))
#ggsave("figures/all_motivs_change.jpeg",width = 6, height = 6, units = "in")

#Or only show significant changes:
significant_clm <- all_likert_questions_data |>
  filter(motivation == "Q1_career" | motivation == "Q1_cs" | motivation == "Q1_friends" |
           motivation == "Q1_metrics" | motivation == "Q1_recognition" | motivation == "Q1_science")
new_custom_headers <- c(Q1_career = "Career",
                    Q1_connection = "Connection",
                    Q1_cs = "Citizen science",
                    Q1_discovery = "Discovery",
                    Q1_exercise = "Exercise",
                    Q1_friends = "Building friendships",
                    Q1_fun = "Fun",
                    Q1_metrics = "Personal metrics",
                    Q1_outside = "Getting outside",
                    Q1_protect = "Protecting nature",
                    Q1_recognition = "Recognition",
                    Q1_request = "Direct request",
                    Q1_right = "Right thing to do",
                    Q1_science = "Science and conservation",
                    Q1_species = "Species knowledge")
ggplot(significant_clm, aes(x=observations_count, y=`Likert rating`))+
  geom_point(alpha = 0.6,color = "purple4",fill = "purple4")+
  facet_wrap(~motivation, ncol=3, labeller = labeller(motivation = new_custom_headers))+
  scale_x_log10(labels = function(x) format(x, scientific = FALSE))+
  scale_y_continuous(limits = c(1, 5.25)) +
  labs(x = "Number of observations") +
  theme_bw() +
  theme(plot.margin = margin(t = 0, r = 10, b = 0, l = 2))
#ggsave("figures/Figure4_FINAL.jpeg", width = 6, height = 4, units = "in", dpi = 300)

#Supplementary Figure 12####
# read in clm results
# which were generated in the stats_chapter_1.R script
clm_results <- readRDS("clm_model_results.RDS")

custom_headers <- c(Q1_career = "Career*",
                    Q1_connection = "Connection",
                    Q1_cs = "Citizen Science*",
                    Q1_discovery = "Discovery",
                    Q1_exercise = "Exercise",
                    Q1_friends = "Building Friendships*",
                    Q1_fun = "Fun",
                    Q1_metrics = "Personal Metrics*",
                    Q1_outside = "Getting outside",
                    Q1_protect = "Protecting Nature",
                    Q1_recognition = "Recognition*",
                    Q1_request = "Direct Request",
                    Q1_right = "Right Thing to Do",
                    Q1_science = "Science and Conservation*",
                    Q1_species = "Species Knowledge")
str(custom_headers)

clm_results %>%
  ungroup() %>%
  arrange(estimate) %>%
  mutate(motivation=fct_inorder(motivation)) %>%
  mutate(motivation = recode_factor(motivation,
                             Q1_career = "Career*",
                             Q1_connection = "Connection",
                             Q1_cs = "Citizen Science*",
                             Q1_discovery = "Discovery",
                             Q1_exercise = "Exercise",
                             Q1_friends = "Building Friendships*",
                             Q1_fun = "Fun",
                             Q1_metrics = "Personal Metrics*",
                             Q1_outside = "Getting outside",
                             Q1_protect = "Protecting Nature",
                             Q1_recognition = "Recognition*",
                             Q1_request = "Direct Request",
                             Q1_right = "Right Thing to Do",
                             Q1_science = "Science and Conservation*",
                             Q1_species = "Species Knowledge"),
         motivation = factor(motivation, levels = unique(motivation))) %>%
  ggplot(.)+
  geom_point(aes(x=estimate, y=motivation))+
  geom_errorbar(aes(x=estimate, y=motivation, xmin=conf.low, xmax=conf.high))+
  labs(x = "Estimate", y = "Motivation") +
  theme_bw()+
  geom_vline(xintercept=0, color="red", linetype="dashed")

#ggsave("figures/s12_clm_model_estimates.jpeg",width = 6, height = 6, units = "in")

#Table 2: Investigation of initial motivators####
# note:recognition was not marked in quota responses but could be marked later***
#this creates a df with either 1,2,or 3 motivations marked for each survey taker:
dat <- survey_results %>%
  dplyr::select(Q2_initial_motiv) %>%
  mutate(survey_id=1:nrow(.)) %>%
  separate_rows(Q2_initial_motiv, sep = ",")
#check this with 
unique(dat$Q2_initial_motiv)

#this makes a df with the motivation name that corresponds to the number assigned by qualtrics:
mappings <- data.frame(Q2_initial_motiv=c("4", "5", "14", "8", "16", "9", "11", "12",
                                          "3", "1", "15", "21", "6", "19", "7"),
                       motivation=c("discovery", "species", "cs", "outside", "connection", "exercise",
                               "protect", "right", "fun", "science", "request", "metrics", "career", "friends", "recognition")) 

#replaces the motivation number code with a name code:
dat2 <- dat %>%
  left_join(., mappings) %>%
  dplyr::select(-Q2_initial_motiv) %>%
  rename(initial_motivation=motivation)

#df of how each survey respondent Likert ranked each of the 15 motivations:
dat3 <- survey_results %>%
  mutate(survey_id=1:nrow(.)) %>%
  dplyr::select(Q1_science:Q1_metrics, survey_id) %>%
  pivot_longer(
    cols=Q1_science:Q1_metrics,
    names_to=c("motivation"),
    values_to="Likert rating"
  ) %>%
  mutate(motivation=gsub("Q1_", "", motivation)) %>%
  rename(current_motivation=motivation)

# comparison of initial vs current
comparison <- dat2 %>%
  left_join(., dat3, by="survey_id") %>%
  # mutate(`Likert rating`=case_when(`Likert rating`==1 ~ "Low",
  #                                 `Likert rating`==2 ~ "Low",
  #                                 `Likert rating`==3 ~ "Low",
  #                                 `Likert rating`==4 ~ "High",
  #                                 `Likert rating`==5 ~ "High")) %>%
  dplyr::filter(initial_motivation==current_motivation)

# first look of likert rankings among people who ranked each motiv. initially important:
ggplot(comparison, aes(x=initial_motivation, y=`Likert rating`))+
  geom_boxplot()+
  coord_flip()

# second look showing the number of people who marked a motivation as initially important
#and then it's Likert ranking reflecting its current importance:
comp_with_proportion <- comparison %>%
  group_by(initial_motivation) %>%
  summarize(Number_initial=n(),
            mean_likert=mean(`Likert rating`)) %>%
  mutate(proportion_initial = (Number_initial/nrow(survey_results))* 100)
#investigation for 5th column of Table 2:
total_importance <- survey_results|>
  mutate(survey_id=1:nrow(survey_results)) %>%
  dplyr::select(Q1_science:Q1_metrics, survey_id) %>%
  pivot_longer(
    cols=Q1_science:Q1_metrics,
    names_to=c("motivation"),
    values_to="Likert rating"
  ) |>
  group_by(motivation, `Likert rating`) |>
  group_by(motivation)|>
  summarise(mean_importance = mean(`Likert rating`))

#comp_with_proportion is the table
#ggplot of table: 
ggplot(comp_with_proportion, aes(x=proportion_initial, y=mean_likert, label=initial_motivation))+
  geom_point()+
  labs(x = "Percent of respondents that marked motivation\nas initially important",
       y = "Mean Likert rank of motivation's\ncurrent importance to respondents") +
  theme_bw()+
  scale_x_log10()+
  ggrepel::geom_label_repel()

#ggsave("figures/initial_motiv_current_likert.jpeg", width = 6, height = 4, units = "in")
  
#Supplementary Figure 1####
#observation count vs time on the platform
ggplot(data = survey_results, mapping = aes(x = years_on_inat, y = observations_count)) +
  geom_point() +
  geom_smooth(method = "lm") +
  scale_y_log10(labels = function(x) format(x, scientific = FALSE)) +
  labs(x = "Years on iNaturalist", y = "Number of Observations") +
  theme_bw()
#ggsave("figures/s1_years_inat_vs_obs.jpeg", height = 4.5, width = 7, units = "in")

#Supplementary Figure 2: Quota sample response rate####
quota_survey_results <- readRDS("Data/ANON_survey_results.rds")
response_rate <- quota_survey_results |>
  group_by(cat_obs_count) |>
  summarise(number_response = n())

other_responses <- data.frame(cat_obs_count = c("other", "total"),
                              number_response = c((response_rate$number_response[1] +
                                                     response_rate$number_response[7]),
                                                  sum(response_rate$number_response[1:7])
                              ))
response_rate <- response_rate |>
  slice(-c(1,7)) |>
  rbind(other_responses) |>
  mutate(response_rate = case_when(
    cat_obs_count %in% c("11 - 50", "5 - 10") ~ (number_response / 200) * 100,
    cat_obs_count %in% c("301 - 1000", "51 - 300", "greater than 1000") ~ (number_response / 100) * 100,
    cat_obs_count == "total" ~ (number_response / 700) * 100,
    cat_obs_count == "other" ~ NA_real_
  )) |>
  slice(-c(6)) |>
  mutate(color = c((rep("purple", 5)), "slategrey"))

response_rate$cat_obs_count <- factor(response_rate$cat_obs_count, levels=c("5 - 10", "11 - 50", 
                                                                            "51 - 300", "301 - 1000", "greater than 1000",
                                                                            "total"))  
ggplot(data = response_rate, mapping = aes(x= cat_obs_count, y = response_rate, fill = color)) +
  geom_col() +
  labs(x = "Observation Count Sampling Group", y = "Survey Response Rate (%)") +
  scale_fill_manual(values = c("purple3", "slategrey")) +
  guides(fill = "none") +
  theme_bw()
#ggsave("figures/s2_quota_response_rate.jpeg", height = 4.5, width = 7, units = "in")

#Supplementary Figure 3: Comparing observation count distributions of quota and convenience samples####
conv_sample <- readRDS("Data/ANON_conv_cat_survey_results.rds") |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ as.character(cat_obs_count))) |>
  mutate(sample_type = "Convenience") |>
  mutate(cat_obs_count = factor(cat_obs_count, 
                                levels = c("0 - 10", "11 - 50", "51 - 300", 
                                           "301 - 1000", "greater than 1000", "Unknown")))
conv_sample$cat_obs_count[is.na(conv_sample$cat_obs_count)] <- "Unknown"


quota_sample <- readRDS("Data/ANON_cat_survey_results.rds") |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count)) |>
  mutate(sample_type = "Quota")
quota_sample$cat_obs_count[is.na(quota_sample$cat_obs_count)] <- "Unknown"
quota_sample$cat_obs_count <- factor(quota_sample$cat_obs_count, levels=c("0 - 10", "11 - 50","51 - 300", "301 - 1000", "greater than 1000", "Unknown"))

combined_sample <- rbind(conv_sample, quota_sample)

ggplot(data = combined_sample, mapping = aes(x = cat_obs_count, fill = sample_type)) +
  geom_bar(position = "stack", alpha = 1) +
  scale_fill_manual(name = "Survey Sample Type", values = c("red1", "blue"), labels = c("Convenience sample", 
                                                                                        "Quota sample")) +
  labs(x = "Respondent iNaturalist Observation Count", y = "Number of Survey Responses") +
  theme_bw() +
  theme(legend.position = c(0.15, 0.85), legend.background = element_rect(fill = "transparent",
                                                                         color = "black"))
#ggsave("figures/s3_obscount_by_survey_method.jpeg", height = 4.5, width = 7, units = "in")

#Supplementary Figure 5 ####
conv <- readRDS("Data/ANON_conv_survey_results.rds")|>
  select(Q1_science:Q1_metrics)
quota <- readRDS("Data/ANON_survey_results.rds")|>
  select(Q1_science:Q1_metrics) 

conv_long <- conv |>
  pivot_longer(cols=Q1_science:Q1_metrics,
               names_to=c("motivation"),
               values_to="Likert") |>
  filter(Likert == 4 | Likert == 5)

conv_summary <- conv_long|>
  group_by(motivation)|>
  summarise(number_important_conv = n(),
            percent_importance_conv = (number_important_conv/nrow(conv)*100))

quota_long <- quota |>
  pivot_longer(cols=Q1_science:Q1_metrics,
               names_to=c("motivation"),
               values_to="Likert") |>
  filter(Likert == 4 | Likert == 5)

quota_summary <- quota_long|>
  group_by(motivation)|>
  summarise(number_important_quota = n(),
            percent_importance_quota = (number_important_quota/nrow(quota)*100))

quota_conv_comparison <- inner_join(conv_summary, quota_summary, join_by(motivation)) |>
  mutate(motivation = case_when(
    motivation == "Q1_career" ~ "Career",
    motivation == "Q1_connection" ~ "Connection",
    motivation == "Q1_cs" ~ "Citizen Science",
    motivation == "Q1_discovery" ~ "Discovery",
    motivation == "Q1_exercise" ~ "Exercise",
    motivation == "Q1_friends" ~ "Building Friendships",
    motivation == "Q1_fun" ~ "Fun",
    motivation == "Q1_metrics" ~ "Personal Metrics",
    motivation == "Q1_outside" ~ "Getting outside",
    motivation == "Q1_protect" ~ "Protecting Nature",
    motivation == "Q1_recognition" ~ "Recognition",
    motivation == "Q1_request" ~ "Direct Request",
    motivation == "Q1_right" ~  "Right Thing to Do",
    motivation == "Q1_science" ~ "Science and Conservation",
    motivation == "Q1_species" ~ "Species Knowledge"))

#make the plot
ggplot(data = quota_conv_comparison, mapping = aes(x = percent_importance_conv,
                                                   y = percent_importance_quota,
                                                   label = motivation)) +
  geom_point()+
  geom_smooth(method = "lm")+
  labs(x = "Importance in Convenience Sample (%)",
       y = "Importance in Quota Sample (%)")+
  ggrepel::geom_label_repel(size = 3) +
  theme_bw()
#ggsave("figures/s5_quota_conv_likert_comparison.jpeg", height = 4.5, width = 7, units = "in")

#correlation coefficient:
cor(quota_conv_comparison$percent_importance_conv,
    quota_conv_comparison$percent_importance_quota, method = "pearson") 
# 0.936
