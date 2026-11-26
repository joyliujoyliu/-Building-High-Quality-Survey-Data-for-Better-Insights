library(tidyverse)
library(ggplot2)
library(rsample)
library(ggcorrplot)
library(psych)
library(tidyr)
library(dplyr)
library(gt)


# Dataset

set.seed(123)

n <- 20000

population <- tibble(
  id = 1:n,
  
  # Geographic coordinates
  lon = runif(n, -63.75, -63.05),
  lat = runif(n, 44.45, 44.85),
  
  # Survey year
  year = sample(2024:2026, n, replace = TRUE),
  
  # Age
  age = sample(18:85, n, replace = TRUE),
  
  # Region based on geographic location
  region = case_when(
    lon < -63.50 & lat >= 44.65 ~ "Northwest",
    lon >= -63.50 & lat >= 44.65 ~ "Northeast",
    lon < -63.50 & lat < 44.65 ~ "Southwest",
    TRUE ~ "Southeast"
  ),
  
  
  # Survey responses
  wait_time = round(
    pmax(rnorm(n, mean = 30, sd = 12), 0)
  ),
  
  satisfaction = round(
    pmin(
      pmax(rnorm(n, mean = 3.5, sd = 0.9), 1),
      5
    ),
    1
  )
)

ggplot(population,
       aes(x = lon, y = lat)) +
  geom_point(alpha = 0.25, size = 1) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "Population",
    x = "Longitude",
    y = "Latitude"
  )





# Random sampling (n=500)


random_sample <- population %>%
  slice_sample(n = 500)


ggplot() +
  geom_point(
    data = population,
    aes(x = lon, y = lat),
    alpha = 0.15,
    size = 1
  ) +
  geom_point(
    data = random_sample,
    aes(x = lon, y = lat),
    color='red',
    size = 1
  ) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "Simple Random Sample",
    subtitle = "500 people randomly selected from 20,000"
  )





# Stratified sampling 

region_sizes <- population %>%
  count(region, name = "population_size") %>%
  mutate(
    proportion = population_size / sum(population_size),
    sample_size = round(proportion * 500)
  )

## Draw a proportionate random sample from each region
stratified_sample <- population %>%
  left_join(region_sizes, by = "region") %>%
  group_by(region) %>%
  group_modify(~ slice_sample(.x, n = unique(.x$sample_size))) %>%
  ungroup()

## Check the sample size from each region
stratified_sample %>%
  count(region)

ggplot(stratified_sample,
       aes(x = lon, y = lat, colour = region)) +
  geom_point(size = 1) +
  coord_fixed() +
  theme_minimal() +
  labs(title = "Stratified Sample")


# Cluster sampling
population <- population %>%
  mutate(
    lon_group = ntile(lon, 5),
    lat_group = ntile(lat, 4),
    cluster = paste0("C", (lat_group - 1) * 5 + lon_group)
  )

population %>%
  count(cluster)

ggplot(population,
       aes(x = lon, y = lat, colour = cluster)) +
  geom_point(alpha = 0.4) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "Population divided into 20 clusters",
    x = "Longitude",
    y = "Latitude"
  )

## select 5 clusters

selected_clusters <- population %>%
  distinct(cluster) %>%
  slice_sample(n = 5)

selected_clusters

## take everyone from the chosen clusters

cluster_sample <- population %>%
  semi_join(selected_clusters, by = "cluster")

ggplot(cluster_sample,
       aes(x = lon, y = lat, colour = cluster)) +
  geom_point(alpha = 0.5,size = 1) +
  coord_fixed() +
  theme_minimal() +
  labs(title = "Cluster Sample")





#Bootstrap

bootstrap_means <- replicate(
  1000,
  population %>%
    slice_sample(n = nrow(population), replace = TRUE) %>%
    summarise(mean_satisfaction = mean(satisfaction)) %>%
    pull(mean_satisfaction)
)



bootstrap_results <- tibble(
  mean_satisfaction = bootstrap_means
)

ggplot(bootstrap_results, aes(x = mean_satisfaction)) +
  geom_histogram(bins = 30) +
  geom_vline(
    xintercept = mean(population$satisfaction),
    linetype = "dashed"
  ) +
  labs(
    x = "Mean satisfaction",
    y = "Number of bootstrap samples"
  )



# K-fold CV

folds <- vfold_cv(population, v = 5)

cv_results <- folds %>%
  mutate(
    results = map(splits, function(split) {
      
      ## Training data
      train <- analysis(split)
      
      ## Testing data
      test <- assessment(split)
      
      ## Fit model on training data
      model <- lm(
        satisfaction ~ age + wait_time + region,
        data = train
      )
      
      ## Predict on testing data
      test <- test %>%
        mutate(
          predicted = predict(model, newdata = test),
          squared_error = (satisfaction - predicted)^2
        )
      
      ## MSPE for this fold
      tibble(
        MSPE = mean(test$squared_error)
      )
    })
  ) %>%
  unnest(results)

cv_results






# Survey analysis

set.seed(123)

n <- 200

survey <- tibble(
  id = 1:n,
  department = sample(
    c("Sales", "IT", "HR", "Operations"),
    n, replace = TRUE
  ),
  age = round(rnorm(n, 38, 9)),
  years_at_company = round(
    runif(n, 0.5, 15), 1
  )
)

job_satisfaction <- rnorm(n, 3.5, 0.8)

survey <- survey %>%
  mutate(
    Q1 = factor(pmin(pmax(
      round(job_satisfaction + rnorm(n, 0, 0.6)), 1), 5)),
    
    Q2 = factor(pmin(pmax(
      round(job_satisfaction + rnorm(n, 0, 0.5)), 1), 5)),
    
    Q3 = factor(pmin(pmax(
      round(job_satisfaction + rnorm(n, 0, 0.7)), 1), 5)),
    
    Q4 = factor(pmin(pmax(
      round(6 - job_satisfaction + rnorm(n, 0, 0.6)), 1), 5)),
    
    Q5 = factor(pmin(pmax(
      round(3.2 + rnorm(n, 0, 1.0)), 1), 5))
  )


# Convert survey items from factors to numeric
survey <- survey %>%
  mutate(
    across(
      c(Q1, Q2, Q3, Q4, Q5),
      ~ as.numeric(as.character(.))
    )
  )

# Reverse-score Q4
items <- survey %>%
  mutate(
    Q4_reverse = 6 - Q4
  ) %>%
  select(Q1, Q2, Q3, Q4_reverse, Q5)

# Calculate correlations
cor_matrix <- cor(
  items,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Round correlations for display
cor_matrix_round <- round(cor_matrix, 2)

# Correlation heatmap
ggcorrplot(
  cor_matrix_round,
  method = "square",
  lab = TRUE,
  colors = c("blue", "white", "red"),
  title = "Correlation Between Survey Items"
)

# Alpha


alpha(
  items  %>%
    select(Q1, Q2, Q3, Q4_reverse, Q5)
)


# Bar plot

survey %>%
  count(department) %>%
  ggplot(aes(x = department, y = n, fill =department )) +
  geom_col() +
  labs(
    title = "Number of Survey Respondents by Department",
    x = "Department",
    y = "Number of respondents"
  ) +
  theme_minimal()


# pie plot

survey %>%
  count(department) %>%
  mutate(
    percentage = n / sum(n) * 100,
    label = paste0(round(percentage, 1), "%")
  ) %>%
  ggplot(aes(x = "", y = n, fill = department)) +
  geom_col(width = 1) +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5)
  ) +
  coord_polar(theta = "y") +
  labs(
    title = "Survey Respondents by Department",
    fill = "Department"
  ) +
  theme_void()

# Likert plot
survey %>%
  select(Q1, Q2, Q3, Q4, Q5) %>%
  pivot_longer(
    everything(),
    names_to = "question",
    values_to = "response"
  ) %>%
  count(question, response) %>%
  group_by(question) %>%
  mutate(
    percent = n / sum(n) * 100,
    label = paste0(round(percent, 1), "%")
  ) %>%
  ggplot(
    aes(
      x = question,
      y = percent,
      fill = factor(response, levels = 1:5)
    )
  ) +
  geom_col() +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    color = "black"
  ) +
  scale_fill_manual(
    labels = c(
      "1" = "Very dissatisfied",
      "2" = "Dissatisfied",
      "3" = "Neutral",
      "4" = "Satisfied",
      "5" = "Very satisfied"
    ),
    values = c(
      "1" = "#d73027",
      "2" = "#fc8d59",
      "3" = "#fee08b",
      "4" = "#91cf60",
      "5" = "#1a9850"
    )
  ) +
  labs(
    title = "Distribution of Survey Responses",
    x = "Question",
    y = "Percent of respondents",
    fill = "Response"
  ) +
  theme_minimal()


# Histogram

ggplot(survey, aes(x = age)) +
  geom_histogram(
    binwidth = 5,
    boundary = 0
  ) +
  labs(
    title = "Age Distribution of Survey Respondents",
    x = "Age",
    y = "Number of respondents"
  ) +
  theme_minimal()


# Box plot
ggplot(survey, aes(x = department, y = age, fill=department)) +
  geom_boxplot() +
  labs(
    title = "Age Distribution by Department",
    x = "Department",
    y = "Age"
  ) +
  theme_minimal()

# Scatter plot

ggplot(
  survey,
  aes(x = age, y = years_at_company, color=department)
) +
  geom_point() +
  labs(
    title = "Age vs. Years at Company",
    x = "Age",
    y = "Years at company"
  ) +
  theme_minimal()


ggplot(
  survey,
  aes(x = age, y = years_at_company)
) +
  geom_point(alpha = 0.7) +
  facet_wrap(~ department) +
  labs(
    title = "Age vs. Years at Company by Department",
    x = "Age",
    y = "Years at company"
  ) +
  theme_minimal()

# Table

survey_table <- survey %>%
  group_by(department) %>%
  summarise(
    Q1 = median(Q1, na.rm = TRUE),
    Q2 = median(Q2, na.rm = TRUE),
    Q3 = median(Q3, na.rm = TRUE),
    Q4 = median(Q4, na.rm = TRUE),
    Q5 = median(Q5, na.rm = TRUE),
    .groups = "drop"
  )

total <- survey %>%
  summarise(
    department = "Total",
    Q1 = median(Q1, na.rm = TRUE),
    Q2 = median(Q2, na.rm = TRUE),
    Q3 = median(Q3, na.rm = TRUE),
    Q4 = median(Q4, na.rm = TRUE),
    Q5 = median(Q5, na.rm = TRUE)
  )

survey_table <- bind_rows(survey_table, total)

survey_table %>%
  pivot_longer(
    cols = -department,
    names_to = "question",
    values_to = "median"
  ) %>%
  pivot_wider(
    names_from = department,
    values_from = median
  )

survey_table %>%
  pivot_longer(
    cols = -department,
    names_to = "question",
    values_to = "median"
  ) %>%
  pivot_wider(
    names_from = department,
    values_from = median
  ) %>%
  mutate(
    question = recode(
      question,
      Q1 = "I enjoy my work.",
      Q2 = "I'm satisfied with my job.",
      Q3 = "I would recommend my workplace.",
      Q4 = "I often dislike my work.*",
      Q5 = "I'm satisfied with my salary."
    )
  )

survey %>%
  group_by(department) %>%
  summarise(
    Q1 = median(Q1, na.rm = TRUE),
    Q2 = median(Q2, na.rm = TRUE),
    Q3 = median(Q3, na.rm = TRUE),
    Q4 = median(Q4, na.rm = TRUE),
    Q5 = median(Q5, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  bind_rows(
    survey %>%
      summarise(
        department = "Total",
        Q1 = median(Q1, na.rm = TRUE),
        Q2 = median(Q2, na.rm = TRUE),
        Q3 = median(Q3, na.rm = TRUE),
        Q4 = median(Q4, na.rm = TRUE),
        Q5 = median(Q5, na.rm = TRUE)
      )
  ) %>%
  pivot_longer(
    cols = -department,
    names_to = "question",
    values_to = "median"
  ) %>%
  pivot_wider(
    names_from = department,
    values_from = median
  ) %>%
  mutate(
    question = recode(
      question,
      Q1 = "I enjoy my work.",
      Q2 = "I'm satisfied with my job.",
      Q3 = "I would recommend my workplace.",
      Q4 = "I often dislike my work.*",
      Q5 = "I'm satisfied with my salary."
    )
  ) %>%
  gt() %>%
  tab_header(
    title = "Table 1. Median Responses to Workplace Satisfaction Items by Department"
  ) %>%
  cols_label(
    question = "Survey item"
  ) %>%
  tab_source_note(
    source_note = md(
      "**Note.** *N* = 200 respondents. Department distribution: Sales = 25%, IT = 25%, HR = 25%, and Operations = 25%. Values are median responses. Response scale: 1 = Very dissatisfied; 2 = Dissatisfied; 3 = Neutral; 4 = Satisfied; 5 = Very satisfied. *Q4 uses negative wording; therefore, a lower median indicates a more positive response.*"
    )
  )