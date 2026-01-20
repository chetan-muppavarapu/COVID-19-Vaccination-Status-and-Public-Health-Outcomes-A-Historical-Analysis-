# load the required library function

library(tidyverse)

# Load the dataset file

file_path <- "D:/George Mason/1st sem/AIT 580/PDFS/COVID-19_Outcomes_by_Vaccination_Status_-_Historical (1).csv"
data <- read.csv(file_path, stringsAsFactors = FALSE)

# Display the first few rows in the dataset

head(data)

# data cleaning and transformation

# take off the columns with mostly missing values

threshold <- 0.5 * nrow(data)
data_cleaned <- data %>% select_if(~ sum(is.na(.)) < threshold)

# fill the remaining NA values with "0" for numeric columns and "Unknown" for character columns

data_cleaned <- data_cleaned %>% 
  mutate(across(where(is.numeric), ~ replace_na(., 0)),
         across(where(is.character), ~ replace_na(., "Unknown")))
data_cleaned$Week.End <- as.Date(data_cleaned$Week.End, format = "%m/%d/%Y")
data_cleaned <- distinct(data_cleaned)

# display the cleaned dataset file

head(data_cleaned)

# showing summary statistics

# summary of numeric columns

summary(select_if(data_cleaned, is.numeric))

# summary of categorical columns
summary(select_if(data_cleaned, is.character))

# install required libraries 

if (!require("reshape2")) install.packages("reshape2")
library(reshape2)

# compute the correlation matrix for numeric columns

numeric_cols <- select_if(data_cleaned, is.numeric)
cor_matrix <- cor(numeric_cols, use = "complete.obs")
melted_cor_matrix <- melt(cor_matrix)

# showing the visualizations 

# Ploting the heatmap

ggplot(melted_cor_matrix, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "darkgreen", high = "darkred", mid = "white", midpoint = 0) +
  labs(title = "Correlation Heatmap Between the Rates ",
       x = "Variables",
       y = "Variables",
       fill = "Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Group by the age group and outcome

outcome_age_group <- data_cleaned %>%
  group_by(Age.Group, Outcome) %>%
  summarise(Count = n(), .groups = "drop")

# Ploting the stacked bar chart

ggplot(outcome_age_group, aes(x = Age.Group, y = Count, fill = Outcome)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Proportion of Outcomes by Age Group",
       x = "Age Group",
       y = "Proportion",
       fill = "Outcome") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# show the rows where rates are non zero for visualization

filtered_data <- data_cleaned %>%
  filter(Unvaccinated.Rate > 0 | Vaccinated.Rate > 0)

# Plotting the boxplot

ggplot(filtered_data, aes(x = Age.Group, y = Unvaccinated.Rate, fill = Age.Group)) +
  geom_boxplot() +
  labs(title = "Distribution of Unvaccinated Rates by Age Group",
       x = "Age Group",
       y = "Unvaccinated Rate") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

# UNIVARIATE AND MULTIVARIATE ANALYSIS ACROSS NOIR DATA TYPES

# Example Nominal Data

set.seed(123)
data <- data.frame(
  Vaccination_Status = factor(sample(c("Vaccinated", "Unvaccinated"), 200, replace = TRUE)),
  Outcome = factor(sample(c("Death", "Recovery", "Active"), 200, replace = TRUE))
)
proportions <- prop.table(table(data$Outcome, data$Vaccination_Status), margin = 2)
library(ggplot2)
proportions_df <- as.data.frame(as.table(proportions))
colnames(proportions_df) <- c("Outcome", "Vaccination_Status", "Proportion")
ggplot(proportions_df, aes(x = Outcome, y = Proportion, fill = Vaccination_Status)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Proportion of Outcomes by Vaccination Status (Nominal Data)",
    x = "Outcome",
    y = "Proportion"
  ) +
  theme_minimal()

# Example Ordinal Data

set.seed(123)
data <- data.frame(
  Age_Group = factor(sample(c("0-18", "19-35", "36-50", "51+"), 200, replace = TRUE), 
                     levels = c("0-18", "19-35", "36-50", "51+"), ordered = TRUE),
  Hospitalization = sample(c(0, 1), 200, replace = TRUE)  # 1 = Hospitalized, 0 = Not Hospitalized
)
hospitalization_rates <- aggregate(Hospitalization ~ Age_Group, data = data, mean)
ggplot(hospitalization_rates, aes(x = Age_Group, y = Hospitalization)) +
  geom_bar(stat = "identity", fill = "lightblue") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Hospitalization Rates by Age Group (Ordinal Data)",
    x = "Age Group",
    y = "Hospitalization Rate"
  ) +
  theme_minimal()

# Example Interval Data

set.seed(123)
data <- data.frame(
  Year = sample(2020:2024, 500, replace = TRUE),
  COVID_Cases = rnorm(500, mean = 1000, sd = 200)
)
avg_cases_per_year <- aggregate(COVID_Cases ~ Year, data = data, mean)
ggplot(avg_cases_per_year, aes(x = Year, y = COVID_Cases)) +
  geom_line(group = 1, color = "green") +
  geom_point(size = 4, color = "red") +
  labs(
    title = "Average COVID-19 Cases Over Time (Interval Data)",
    x = "Year",
    y = "Average Cases"
  ) +
  theme_minimal()

# Example ratio data 

library(ggplot2)
set.seed(123)
data <- data.frame(
  Vaccination_Rate = runif(100, 30, 90),      
  Hospitalization_Rate = runif(100, 5, 15),  
  Mortality_Rate = runif(100, 0.5, 5),       
  Case_Fatality_Rate = runif(100, 1, 10)     
)
scaled_data <- scale(data)
pca <- prcomp(scaled_data, scale. = TRUE)
explained_variance <- (pca$sdev)^2 / sum((pca$sdev)^2)
scree_plot <- data.frame(
  Component = 1:length(explained_variance),
  ExplainedVariance = explained_variance
)
ggplot(scree_plot, aes(x = Component, y = ExplainedVariance)) +
  geom_point(size = 4, color = "pink") +
  geom_line(color = "gold") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Scree Plot for Ratio Data",
    x = "Principal Component",
    y = "Explained Variance Ratio"
  ) +
  theme_minimal()




