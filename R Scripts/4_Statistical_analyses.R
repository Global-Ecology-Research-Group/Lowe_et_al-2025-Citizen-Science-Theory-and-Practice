#iNaturalist Motivations Statistics 
#Samantha K. Lowe
#contributions from Brittany M. Mason
# 06/12/2024
library(tidyverse)
library(ordinal)
library(ggcorrplot)
library(RcmdrMisc)
library(psych)
library(stats)
library(factoextra)
library(qgraph)
library(corrr) 
library(broom)
readRDS("Data/clm_model_results.RDS")
#ALL RESPONSES####
all_results <- readRDS("Data/ANON_all_survey_results.rds")
all_cat_results <- readRDS("Data/ANON_all_cat_survey_results.rds")

##Pearson's Correlation: years vs obs on iNat (SFig1)####
int_pearson <- all_results |>
  filter(!is.na(observations_count))
pearson <- cor(int_pearson$observations_count, int_pearson$years_on_inat,
               method = "pearson")
pearson_sig <- cor.test(int_pearson$observations_count, int_pearson$years_on_inat,
               method = "pearson")
print(pearson)
print(pearson_sig)

#how many NAs are in each column:
colSums(is.na(all_results)) #25 in cat_obs is probably most important

#correlation matrix (just of Q1 likert responses b/c that's what I'm interested in):
all_results_motivations <- all_results |>
  select(Q1_science:Q1_metrics)
rcorr.adjust(all_results_motivations)

#KMO test to see how well suited the motivation variables are for cluster analysis:
KMO(all_results_motivations)
##overall MSA is 0.86 which is "meritorius"
#Bartlett's test for sphericity to rule out that the variables are uncorrelated:
cortest.bartlett(all_results_motivations)
##interpretation: evidence suggests strong evidence to reject null hypothesis(that corrmatrix
#is an identity matrix). The data is suitable for a factor analysis

#Determine number of factors to extract:
ev <- eigen(cor(all_results_motivations)) # get eigenvalues
ev$values
#this method (Kaiser's Rule) suggests 4 factors
scree(all_results_motivations, pc=FALSE)
#scree plot suggests between 2 and 3
fa.parallel(all_results_motivations, fa="fa")

##Factor Analysis####
#We didn't use this analysis in the main paper, but provide the code here as it was explored.
#Extract factors:
#oblique rotation if factors are correlated and not independent
Nfacs <- 4  # This is for four factors which I may change to be 2 or 3.
#after checking, the factor correlations are high enough to warrant an oblique rotation like promax:
fit <- factanal(all_results_motivations, Nfacs, rotation="promax")

print(fit, digits=2, cutoff=0.3, sort=TRUE)

load <- fit$loadings[,1:2]
plot(load,type="n") # set up plot
text(load,labels=names(all_results_motivations),cex=.7)
# look at what factors correspond to what motivations:
#all together
loads <- fit$loadings
fa.diagram(loads)
#broken apart:
loads2 <- fit$loadings[,1:2]
fa.diagram(loads2)

loads3 <- fit$loadings[,3:4]
fa.diagram(loads3)

#Cronbach's Alpha
f1 <- all_results_motivations[,c("Q1_science", "Q1_protect",
                                 "Q1_right", "Q1_cs")]
f2 <- all_results_motivations[,c("Q1_career", "Q1_recognition",
                                 "Q1_friends", "Q1_metrics", "Q1_request")]
f3 <- all_results_motivations[,c("Q1_fun", "Q1_outside", 
                                 "Q1_exercise")]
f4 <- all_results_motivations[,c("Q1_discovery", "Q1_species",
                                 "Q1_connection")]
alpha(f1) #0.81; the factor is internally consistent
alpha(f2) #0.74; the factor is internally consistent but weaker than f1
alpha(f3) #0.78; same^
alpha(f4) #0.64; factor isn't internally consistent...?

##Repeat analysis but change to 3 factors instead of 4####
Nfacs <- 3  # This is for three factors which I may change to be 2 or 3.
#after checking, the factor correlations are high enough to warrant an oblique rotation like promax:
fit <- factanal(all_results_motivations, Nfacs, rotation="promax")

print(fit, digits=2, cutoff=0.3, sort=TRUE)

load <- fit$loadings[,1:2]
plot(load,type="n") # set up plot
text(load,labels=names(all_results_motivations),cex=.7)
# look at what factors correspond to what motivations:
#all together
loads <- fit$loadings
fa.diagram(loads)

#Cronbach's Alpha
f1 <- all_results_motivations[,c("Q1_science", "Q1_protect",
                                 "Q1_right", "Q1_cs",
                                 "Q1_discovery")]
f2 <- all_results_motivations[,c("Q1_career", "Q1_recognition",
                                 "Q1_friends", "Q1_metrics",
                                 "Q1_request")]
f3 <- all_results_motivations[,c("Q1_fun", "Q1_outside", 
                                 "Q1_exercise", "Q1_connection", "Q1_species")]
alpha(f1) #0.8; the factor is internally consistent
alpha(f2) #0.74; the factor is internally consistent but weaker than f1
alpha(f3) #0.75; same^

#add factor scores back to original dataframe:
fit <- factanal(all_results_motivations, Nfacs, rotation = "promax", scores = "regression")
factor_scores <- fit$scores
factor_scores_df <- as.data.frame(factor_scores)
all_results$factor <- apply(factor_scores_df, 1, function(x) {
  factor_number <- which.max(x)
  return(paste("Factor", factor_number))
})

#summarize factor groups and obs_counts:
factor_summary <- all_results |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))|>
  group_by(factor, cat_obs_count)|>
  summarise(count = n())
factor_summary$cat_obs_count[is.na(factor_summary$cat_obs_count)] <- "Unknown"
factor_summary$cat_obs_count <- factor(factor_summary$cat_obs_count, levels=c("0 - 10", "11 - 50","51 - 300", "301 - 1000", "greater than 1000", "Unknown"))
#visualize

ggplot(data = factor_summary, mapping = aes(x = factor, y = count, fill = cat_obs_count)) +
  geom_bar(stat = "identity") +
  scale_fill_viridis_d(option = "magma")+
  labs(x = "Factor", y = "Number of Respondents", fill = "Observation Count") +
  theme_bw() +
  theme(legend.key.size = unit(2, "lines"))

##K-means cluster analysis####
#Again, we didn't include this but the process is still interesting.

#determine ideal number of clusters:
fviz_nbclust(all_results_motivations, kmeans, method = "gap_stat")

#compute k-means with k = 3
set.seed(123)
km.res <- kmeans(all_results_motivations, 3, nstart = 25)
print(km.res)
#visualize
fviz_cluster(km.res, data = all_results_motivations)
#adding cluster assignments back to my original data:
all_results$cluster <- as.factor(km.res$cluster)
#visualize how observation counts fit into clusters:
p <- fviz_cluster(km.res, data = all_results_motivations, geom = "point", ellipse = TRUE, show.clust.cent = FALSE,
                  ellipse.alpha = 0) +
  geom_point(color = "white")+
  theme_bw()
p

#summarize the clusters by obs_counts:
kmeans_cluster_summary <- all_results |>
  group_by(cluster, cat_obs_count)|>
  summarise(count = n())

ggplot(data = kmeans_cluster_summary, mapping = aes(x = factor(cluster), y = count, fill = cat_obs_count)) +
  geom_bar(stat = "identity")+
  labs(title = "Distribution of Obs Counts Across Clusters",
       x = "Cluster",
       y = "Count",
       fill = "Number of Observations") +
  theme_minimal()

##Chi-Squared test of independence####
#Used to find if 2 categorical variables (rankings of each motivation and cat_obs_count) are independent or related?
#make contingency tables out of the data (each motivation compared to cat_obs_count separately)
all_survey_results <- readRDS("Data/ANON_all_survey_results.rds") |>
  filter(!is.na(cat_obs_count)) |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))

#note that 25 responses with NA cat_obs_count were removed.
all_survey_results[,1:15] <- lapply(all_survey_results[,1:15], as.character)
all_survey_results <- as.data.frame(all_survey_results)
num_factor_levels <- c(1,2,3,4,5)
obs_factor_levels <- c("0 - 10", "11 - 50", "51 - 300", "301 - 1000",
                       "greater than 1000")
all_survey_results$cat_obs_count <- factor(all_survey_results$cat_obs_count,
                                           levels = obs_factor_levels)
for (i in 1:15) {
  # Get the variable name
  var_name <- names(all_survey_results)[i]
  
  # Factor each variable
  all_survey_results[[var_name]] <- factor(all_survey_results[[var_name]],
                                           levels = num_factor_levels)
  
}
all_survey_results$Q1_science <- factor(all_survey_results$Q1_science, 
                                        levels = num_factor_levels)

#check that data is in correct format for analysis:
str(all_survey_results)
sum(is.na(all_survey_results$cat_obs_count))

for (i in 1:15) {
  # Get the variable name
  var_name <- names(all_survey_results)[i]
  
  # Create the contingency table
  contingency_table <- table(all_survey_results[[var_name]], all_survey_results$cat_obs_count)
  
  # Perform the chi-squared test
  chi_test <- chisq.test(contingency_table)
  
  # Print the result
  cat("Chi-Squared Test for", var_name, "vs cat_obs_count\n")
  print(chi_test)
  cat("\n\n")  # Add space between outputs
}
#Statistically significant p-values found with Q1_science, Q1_recognition,
# Q1_friends, and Q1_metrics. For the other motivations, the p-values were
#greater than 0.05.

##Correlations####
str(all_survey_results)
num_survey_results <- all_survey_results
num_survey_results[,1:15] <- lapply(num_survey_results[,1:15], as.numeric)
#categorical likert with entirety of categorical obs count and numeric exact obs count
cor_matrix <- cor_auto(all_survey_results|>
                         select(Q1_science:Q1_metrics, cat_obs_count, observations_count))

##correlations of each motivation with each observation group (Fig2)####
# Create dummy variables for cat_obs_count
num_survey_results <- num_survey_results |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))
dummy_df <- model.matrix(~ cat_obs_count - 1, data = num_survey_results)

motivation_df <- num_survey_results %>% select(Q1_science:Q1_metrics)
combined_df <- cbind(motivation_df, dummy_df)

correlation_matrix <- cor(combined_df)

correlation_matrix
correlations_of_interest <- correlation_matrix[1:15,16:20]

#now find the p values of those correlations:
p_value_matrix <- matrix(NA, nrow = 15, ncol = 5)

# Perform correlation test for each pair and store p-values
for (i in 1:15) {
  for (j in 16:20) {
    test_result <- cor.test(combined_df[, i], combined_df[, j])
    p_value_matrix[i, j - 15] <- test_result$p.value
  }
}

# Name the rows and columns
rownames(p_value_matrix) <- colnames(motivation_df)
colnames(p_value_matrix) <- colnames(dummy_df)
# Print the p-value matrix
p_value_matrix
#how ordinal (categorical) likert ranks are effected by level of (categorical) obs count
factored_survey_results <- all_survey_results |>
  filter(!is.na(cat_obs_count)) |>
  mutate(cat_obs_count = case_when(
    cat_obs_count == "0 - 4" ~ "0 - 10",
    cat_obs_count == "5 - 10" ~ "0 - 10",
    TRUE ~ cat_obs_count
  ))

num_factor_levels <- c(1,2,3,4,5)
obs_factor_levels <- c("0 - 10", "11 - 50", "51 - 300", "301 - 1000",
                       "greater than 1000")
factored_survey_results$cat_obs_count <- factor(factored_survey_results$cat_obs_count,
                                                levels = obs_factor_levels)
for (i in 1:15) {
  # Get the variable name
  var_name <- names(factored_survey_results)[i]
  
  # Factor the motivation Likert scores
  factored_survey_results[[var_name]] <- factor(factored_survey_results[[var_name]],
                                                levels = num_factor_levels)
  
  # Create the formula dynamically using as.formula()
  formula <- as.formula(paste(var_name, "~ cat_obs_count"))
  
  # Perform the clm
  clm_model <- clm(formula, data = factored_survey_results)
  
  # Print the result
  cat("CLM for", var_name, "by cat_obs_count\n")
  print(summary(clm_model))
  cat("\n\n")  # Add space between outputs
}

##Kruskal-Wallis Test####
#compares ordinal rankings across levels of categorical variable (obs_count)
for (i in 1:15) {
  var_name <- names(all_survey_results)[i]
  kruskal_test <- kruskal.test(all_survey_results[[var_name]] ~ all_survey_results$cat_obs_count)
  cat("Kruskal-Wallis Test for", var_name, "vs cat_obs_count\n")
  print(kruskal_test)
  cat("\n\n")
}
#significant results for science, career, recognition, request, friends, and metrics

##Ordinal regression analysis (for Fig4)####
all_likert_questions_data <- all_results %>%
  dplyr::select(Q1_science:Q1_metrics, observations_count) %>%
  pivot_longer(
    cols=Q1_science:Q1_metrics,
    names_to=c("motivation"),
    values_to="Likert rating"
  ) |>
  filter(!is.na(observations_count))
all_likert_questions_data$`Likert rating` <- as.character(all_likert_questions_data$`Likert rating`)
# Fit a cumulative link model for each motivation
clm_results <- all_likert_questions_data |>
  group_by(motivation) |>
  do({
    model <- clm(as.factor(`Likert rating`) ~ log10(observations_count + 1), data = .)
    tidy_model <- tidy(model, conf.int = TRUE)  # Add conf.int = TRUE to extract confidence intervals
    tidy_model
  }) |>
  filter(term == "log10(observations_count + 1)") |>
  select(motivation, estimate, conf.low, conf.high, p.value) |>
  mutate(significant = case_when(p.value > 0.05 ~ "no",
                                 p.value < 0.05 ~ "yes"))
print(clm_results)

#saveRDS(clm_results, "Data/clm_model_results.RDS") #this data file is provided

#significant relationships were career, cs, friends, metrics, recognition, and science

