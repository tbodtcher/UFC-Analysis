# UFC-Analysis
This is a project done in R to explore fighter data in the UFC. 


---
title: "UFC Analysis"
author: "Thomas Bodtcher"
date: "2026-05-09"
output:
  html_document:
    theme: journal
    toc: true
    toc_float: true
    df_print: paged
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
library(tidyverse)
library(dplyr)
library(ggplot2)
```

## Summary: 

### For this analysis, I chose to work with a dataset of UFC fights from 1994 to 2021. This was a publically avaliable dataset found on Kaggle. For this analysis, I wanted to focus on exploring what fighting skill is the most important for a fighter to master to win more fights. 

## Data Cleaning:

### In the UFC world, the 2010's were considered the "Golden Era" for the sport, so I first decided to filter our data to only include fights that took place during that decade. 

```{r}
# Loading the dataset
raw_df <- read.csv("C:/Users/thoma/OneDrive/School/R/FINAL PROJECT/data.csv")

# Filtering the dataset for fights in the 2010's
df <- raw_df %>% mutate(date = as.Date(date)) %>%  filter(date >= as.Date('2010-01-01') & date <= as.Date('2019-12-31'))
```

### To start things off, I wanted to take a look at the data overall to see what I was working with. 
```{r}
# Looking at the total number of rows
count(df)

# Double checking that my filter is working properly
min(df$date)
max(df$date)

# Observing what some of the data looks like in their respective columns
str(df)
```

### Duplicates and N/A
```{r}
# Checking for duplicates
sum(duplicated(df))

# N/As
sum(is.na(df))
```

### We can see from our code output that we do not have any duplicates, which is a good thing. However, we see that we have a total of 64,170 N/As. At first glance, this could seem very alarming! However in the UFC if a fight is cancelled, or ends in a draw, then there are multiple columns that are left blank. What we now need to do is check for missing values in key columns that would show us if we are truly missing data. 
```{r}
# Checking for missing values in fighter names and the winner column
sum(is.na(df$R_fighter) == TRUE)
sum(is.na(df$B_fighter) == TRUE)
sum(is.na(df$Winner) == TRUE)
```

### We now can see that there are no missing values from our key columns. 

## Data Manipulation:

```{r}
head(df)
```

### When we look at our data overall, we can see that it can be a bit confusing with the number of columns that we have in our dataset. For each fight, there is a Red fighter and a Blue fighter, and there are summary statistics for each fighter broken down by corner color. A fighter could be a Red fighter for one night, then a blue fighter the next. My next goal was to combine these, and start taking a look at my target variables. 

### From my time watching the UFC, it has always seemed like the guy who dealt more significant strikes, knocked/took down their opponent more, or submitted them more always won the fight. So for this analysis, I decided to look at those factors to see if those could attribute to more wins or a higher win percentage. 
```{r}
# RED CORNER
red_df <- df %>%
  transmute(
    fighter = R_fighter,

    won = ifelse(Winner == "Red", 1, 0),

    KD_diff = R_avg_KD - B_avg_KD,
    SIG_STR_diff = R_avg_SIG_STR_pct - B_avg_SIG_STR_pct,
    TD_diff = R_avg_TD_pct - B_avg_TD_pct,
    SUB_diff = R_avg_SUB_ATT - B_avg_SUB_ATT
  )

# BLUE CORNER
blue_df <- df %>%
  transmute(
    fighter = B_fighter,

    won = ifelse(Winner == "Blue", 1, 0),

    KD_diff = B_avg_KD - R_avg_KD,
    SIG_STR_diff = B_avg_SIG_STR_pct - R_avg_SIG_STR_pct,
    TD_diff = B_avg_TD_pct - R_avg_TD_pct,
    SUB_diff = B_avg_SUB_ATT - R_avg_SUB_ATT
  )

fighter_stats <- bind_rows(red_df, blue_df)
```

### Let's take a look at the new dataset that was created. 
```{r}
head(fighter_stats)
```

### We now have a dataset where each row is a fighter with the difference between their statistics and their opponent's, for each fight. We now will create a summarized version of this for each fighter. 
```{r}
fighter_summary <- fighter_stats %>%
  group_by(fighter) %>%
  summarise(
    avg_KD_diff = mean(KD_diff, na.rm = TRUE),
    avg_SIG_STR_diff = mean(SIG_STR_diff, na.rm = TRUE),
    avg_TD_diff = mean(TD_diff, na.rm = TRUE),
    avg_SUB_diff = mean(SUB_diff, na.rm = TRUE),

    wins = sum(won),
    total_fights = n(),
    losses = total_fights - wins,
    win_pct = wins / total_fights
  )

fighter_summary
```

### Now that we have our new dataset made, we can look at each individual fighter and the average difference in their statistics. We also can see the total number of fights they participated in, along with win/loss record and win percentage. From here, we can create powerful visualizations, and perform hypothesis testing.

## Correlation:

### Now before we move into finding out correlation between average differences and wins, we need to further filter some of our data. If a fighter fought less that 5 fights in the 2010s, they could heavily skew the data either way since there is not that much data to work with. Because of that, we will filter out fighters who fought less than 5 fights and view our correlation. 
```{r}
correlation <- fighter_summary %>%
  filter(total_fights >= 5) %>% 
  select(
    avg_KD_diff,
    avg_SIG_STR_diff,
    avg_TD_diff,
    avg_SUB_diff,
    wins,
    win_pct
  ) %>%
  cor(use = "complete.obs")

correlation
```

### When we want to see things that could increase win percentage, we can look at the "win_pct" column and see the intercept of each statistic and their correlation with win percentage. Although all of our correlations appear to be very weak, we can still set up some things for our next analysis step. We can see that takedown difference (avg_TD_diff) has the highest correlation at 0.088, so we can take a look at this at a deeper level and perform a t-test do see if winners generally have a higher takedown differential than losers. 

## Hypothesis Testing:

### Null Hypothesis: There is no statistically significant difference between the takedown differential in winners vs. losers.
### Alternative Hypothesis: There is a statistically significant difference between the takedown differential in winners vs. losers.
```{r}
t.test(TD_diff ~ won, data = fighter_stats)
```
### Because the p-value (0.0009148) is less than 0.05, we reject the null hypothesis and conclude that there is a statistically significant difference in takedown differential between winners and losers. This supports the correlation that we viewed earlier that shows that takedown difference correlates with a higher win percentage. I then checked for the p-value of each other important variable. 
```{r}
t.test(KD_diff ~ won, data = fighter_stats)
t.test(SIG_STR_diff ~ won, data = fighter_stats)
t.test(SUB_diff ~ won, data = fighter_stats)
```

## Linear Regression:

### I wanted to take things a step further, and find out which statistical advantage best predicts winning? To do this, I made a linear regression model that shows the answer to our question. 
```{r}
model <- lm(won ~ SIG_STR_diff + TD_diff + KD_diff + SUB_diff,
            data = fighter_stats)

summary(model)
```

### After looking at our coefficients, we can see that the difference in Significant Strikes Landed had the highest estimate at 0.13. This means that for each unit increase of Significant Strikes Difference, win percentage increases by 0.13.

## Data Visualization: 

### The first visual that I wanted to make was to plot the coeffecients on a chart to show which statstical difference is associated the highest with win percentage. 
```{r}
library(broom)
library(ggplot2)

model <- lm(win_pct ~ avg_SIG_STR_diff + avg_TD_diff + avg_KD_diff + avg_SUB_diff,
            data = fighter_summary)

tidy(model) %>%
  filter(term != "(Intercept)") %>%
  ggplot(aes(x = reorder(term, estimate), y = estimate)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  geom_text(aes(label = round(estimate, 3)),
            hjust = -0.2,
            size = 3.5) +
  labs(
    title = "Impact of Statistical Differentials on Win Percentage",
    x = "Metric",
    y = "Regression Coefficient"
  ) +
  theme_minimal()
```
### Our graph clearly shows us that Significant Stike Difference has the highest association with win percentage. After I learned that, I wanted to see who the top 10 fighters were in the 2010's with the highest Significant Strike Difference. 

```{r}
top_sig_str_fighters <- fighter_summary %>%
  filter(total_fights >= 5) %>%
  slice_max(avg_SIG_STR_diff, n = 10)

ggplot(top_sig_str_fighters,
       aes(x = reorder(fighter, avg_SIG_STR_diff))) +
  
  geom_col(aes(y = avg_SIG_STR_diff),
           fill = "skyblue") +
  
  geom_point(aes(y = win_pct * max(avg_SIG_STR_diff)),
             color = "red",
             size = 3) +
  
  geom_text(aes(y = win_pct * max(avg_SIG_STR_diff),
                label = scales::percent(win_pct, 1)),
            vjust = -0.5,
            size = 3) +
  
  coord_flip() +
  
  labs(
    title = "Strike Differential vs Win Success",
    x = "Fighter",
    y = "Scaled Metrics"
  ) +
  
  theme_minimal()
```

### What is interesting to me is that our highest Significant Strike Difference belonged to Cyrille Diabate. However, this fighter only won 50% of their fights. On the other hand, Tatiana Suarez fought 5 fights, and won them all. She had a total score of 0.29 Significant Strike difference. 

### Because we know the impact that these difference scores have on fighter success, I wanted to combine all of these to find out what the differentials looked like for the top 10 fighters based on win percentage. 
```{r}
# Top 20 fighters by win percentage
top20 <- fighter_summary %>%
  filter(total_fights >= 5) %>% 
  arrange(desc(win_pct)) %>%
  slice(1:10)

# Convert metrics to long format for grouped bars
plot_data <- top20 %>%
  select(fighter, win_pct,
         avg_KD_diff,
         avg_SIG_STR_diff,
         avg_TD_diff,
         avg_SUB_diff) %>%
  pivot_longer(
    cols = starts_with("avg_"),
    names_to = "metric",
    values_to = "value"
  )

ggplot(plot_data,
       aes(x = value,
           y = reorder(fighter, win_pct),
           color = metric)) +

  geom_point(size = 3) +

  geom_vline(xintercept = 0,
             linetype = "dashed",
             color = "gray50") +

  labs(
    title = "Difference Metrics for Top 20 Fighters",
    x = "Metric Difference",
    y = "Fighter"
  ) +

  theme_minimal()
```

### This very clearly shows the metrics for our top 10 fighters. We can see that Significant Strikes Difference only goes under a score of 0 for two fighters, which is the least out of all of our important metrics. This further supports our findings of the importance of significant strike differential. 

## Conclusion: 

### This analysis of the UFC fight data explored various aspects of fighter statistics in the 2010's, and helped us pinpoint some of the key factors to increasing win percentage. As we found in our analysis, the difference between significant strikes landed by the fighter and their opponent has the strongest association to increasing win percentage. Maybe fighters can implement more striking in their fights to win more! 
