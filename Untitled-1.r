---
title: "STA130 Final Project Q2: Does Clean Energy Imply Good Health and Well-Being?"
authors: "Rachael and Ruby"
output:
  pdf_document: default
  html_document: default
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

```{r, include=FALSE}
library(tidyverse)
library(openintro)
```

# Data cleaning

```{r}
sdg <- read_csv("sdr_fd5e4b5a.csv")

# rename columns (from UNICEF Project Exploration - STA130 Winter 2024)
names(sdg)[1:(2*17)] <- 
  paste(c(rep(paste("goal_", 1:17, sep=""), each=2)), 
        rep(c("_status", "_trend"), times=17), sep="")
names(sdg)[(2*17 + 1):(3*17)] <- 
  paste("goal_", 1:17, "_score", sep="")
names(sdg)[names(sdg)=="2023 SDG Index Score"] <- 
  "SDG_index_score_2023"
names(sdg)[names(sdg)=="2023 SDG Index Rank"] <- 
  "SDG_index_rank_2023"
names(sdg)[names(sdg)=="Percentage missing values"] <- 
  "percentage_missing_values"
names(sdg)[names(sdg)=="International Spillovers Score (0-100)"] <- 
  "international_spillover_score"
names(sdg)[names(sdg)=="International Spillovers Rank"] <- 
  "international_spillover_rank"
names(sdg)[names(sdg)=="Country Code ISO3"] <- 
  "country_code_iso3"
#end of code (from UNICEF Project Exploration - STA130 Winter 2024)

# filtering data, contains NA values
data <- sdg
sdr_tidy_with_na <- data |> select(country_code_iso3, SDG_index_score_2023, goal_3_status, goal_3_trend, goal_3_score, goal_7_status, goal_7_trend, goal_7_score)
sdr_tidy_with_na

# filtering data, does not contain NA values
sdr_tidy_no_na <- na.omit(sdr_tidy_with_na)
sdr_tidy_no_na
```
#summary tables
```{r}
#
sdg2 = sdr_tidy_no_na
sdg2 |> mutate(overall_goal_3_score = case_when(goal_3_score >=50 ~ "Score 50 and over (SDG goal 3)", goal_3_score <50 ~ "Score less than 50 (SDG goal 3)")) |> group_by(overall_goal_3_score) |> summarise(n = n())

sdg2 |> mutate(overall_goal_7_score = case_when(goal_7_score >= 50 ~ "Score 50 and over (SDG goal 7)", goal_7_score < 50 ~ "Score less than 50 (SDG goal 7)")) |> group_by(overall_goal_7_score) |> summarise(n = n())
```

From the summary tables, it's evident that the number of countries with a clean energy SDG score (goal 7) over 50 is very close to the number of countries with a good health and well being SDG score (goal 3) over 50. This may imply that there is a relationship between these two goals, something that will be explored further using linear regressions. 

To create a simple linear regression model to investigate whether the SDG score for goal 7 (Clean Energy) implies the SDG score for goal 3 (Good Health and Well-Being), we can use the following linear regression model:
$$goal3 = \hat{\beta}_0 + \hat{\beta}_1 \times goal7 + \epsilon$$

In this model:
- goal3 is the dependent variable representing the score for SDG goal 3 (good health and well-being).
- goal7 is the independent variable representing the score for SDG goal 7 (clean energy).
- $\hat{\beta}_0$ is the intercept term, which represents the expected value of goal3 when goal7 is zero.
- $\hat{\beta}_1$ is the slope coefficient, which represents the change in goal3 for a one-unit change in goal7.
- $\epsilon$ is the error term, representing the random variability in goal3 that is not explained by goal7.

```{r}
# Calculating r
cor(x = sdg2$goal_7_score, y = sdg2$goal_3_score)
```
An r value of around 0.57 suggests that a linear regression could be suitable, and that the two variables (SDG Goal 7 Score and SDG Goal 3 Score) have a moderate positive linear relationship.

```{r}
# Fit the linear regression model
lm_model <- lm(goal_3_score ~ goal_7_score, data = sdg2)

# Print the summary of the regression model
summary(lm_model)$coefficients
```
```{r}
# Get the coefficient of determination (R-squared)
r_squared <- summary(lm_model)$r.squared

# Print the R-squared value
print(r_squared)
```

```{r}
# Plotting the scatterplot
ggplot(data = sdg2, aes(x = goal_7_score, y = goal_3_score)) +
    geom_point() +
   # Add linear regression line
    geom_smooth(formula = y ~ x, method = "lm", se = FALSE, color = "blue") +
    labs(x = "SDG Goal 7 Score (Clean Energy)",
         y = "SDG Goal 3 Score (Good Health and Well-Being)",
         title = "Relationship between Clean Energy and Good Health") +
    theme_minimal()
```
We got a R^2 value of around 0.32 from this linear regression model. This means that around 32% of the variability in SDG Goal 3 Score is explained by our fitted regression line. This means that there is a moderate influence between SDG Goal 7 Score and SDG Goal 3 Score, implying that there is a relationship between them. 

Our hypotheses were:
$$H_0:{\beta}_1 = 0, H_A: {\beta}_1\neq 0$$ 
where our null hypothesis states that the slope is 0, meaning that knowing the value of x (SDG Goal 7 Score) does not help us predict the value of y (SDG Goal 3 Score).
Our alternative hypothesis states that the slope is not 0, meaning that knowing x helps us with making better predictions for y.

We got a p-value of 1.031915e-16, which is a very small number. Thus, we have very strong evidence against our null hypothesis that our slope is 0.

From our fitted linear regression model, we get a general equation for our fitted line, where x is our SDG Goal 7 Score value:
$$\widehat{\text{SDG Goal 3 Score}} = 31.9948550 + 0.4200088 * x$$ 

From our graph, we can see that it follows a linear pattern with a positive association. However, it seems to have a mediocre strength. This is supported by our r value of around 0.57, which tells us there is a positive association with mediocre strength
There are many observations with large residual values that occur when SDG Goal 7 Score is under 50. 


```{r}
# Calculate predicted values and residuals for the new linear regression model
sdg2$predicted_goal3 <- predict(lm_model, newdata = sdg2)
sdg2$residuals_goal3 <- residuals(lm_model, newdata = sdg2)

# Aggregate residuals by SDG goal 7 score
residuals_summary <- sdg2 %>%
  group_by(goal_7_score) %>%
  summarise(mean_residual_goal3 = mean(residuals_goal3),
            sd_residual_goal3 = sd(residuals_goal3))

# Plot error bar plot for goal 3 score vs. goal 7 score
ggplot(data = residuals_summary, aes(x = goal_7_score, 
                                     y = mean_residual_goal3, 
                                     ymin = mean_residual_goal3 - sd_residual_goal3, 
                                     ymax = mean_residual_goal3 + sd_residual_goal3)) +
  geom_errorbar(width = 0.8, color = "red") +  
  geom_point(aes(y = mean_residual_goal3)) +  
  labs(x = "SDG Goal 7 Score (Clean Energy)",
       y = "Mean Residual Goal 3",
       title = "Error Bar Plot for Goal 3 Score vs. Goal 7 Score") +
  theme_minimal()
```
This scatterplot with an error bar plot shows the relationship between SDG Goal 7 Score and the mean residual goal 3 score. It has a slightly linear form. There does not seem to be a direction on this scatterplot, and has a mediocre strength. This plot allows us to see the how the residuals of Goal 3 Score varies according to SDG Goal 7 Score. Based on our error bars, it suggests that we have the least accuracy around 63 and 70 because those are around where our largest error bars occur. As well, the lack of error bars under SDG Goal 7 Score of 50 implies that we do not have enough data to plot error bars. Looking at our graph of SDG Goal 7 Score vs SDG Goal 3 Score, we can see that around an SDG Goal 7 Score of 63 and 70, our largest residual values occur, supporting our error bar plot. 
Overall, the error bar plot tells us that our linear regression model has many areas where it performs poorly.