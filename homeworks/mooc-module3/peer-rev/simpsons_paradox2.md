# Introduction

In this work I explore a dataset about women, their smoking habits and
whether they were alive or dead. My question is simple: **do smokers die
more often than non-smokers?**

## The subject:

**Subject 6: Around Simpson’s Paradox**

In 1972-1974, in Whickham, a town in the north-east of England, located
approximately 6.5 kilometres south-west of Newcastle upon Tyne, a survey
of one-sixth of the electorate was conducted in order to inform work on
thyroid and heart disease (Tunbridge and al. 1977). A continuation of
this study was carried out twenty years later. (Vanderpump et al. 1995).
Some of the results were related to smoking and whether individuals were
still alive at the time of the second study. For the purpose of
simplicity, we will restrict the data to women and among these to the
1314 that were categorized as “smoking currently” or “never smoked”.
There were relatively few women in the initial survey who smoked but
have since quit (162) and very few for which information was not
available (18). Survival at 20 years was determined for all women of the
first survey.

All these data are available in this file CSV. You will find on each
line if the person smokes or not, whether alive or dead at the time of
the second study, and his age at the time of the first survey.

# Discovering the data

## Loading the data

I start by loading the data and looking at the first rows.

``` r
library(tidyverse)

data <- read.csv("Subject6_smoking.csv")
head(data)
```

    ##   Smoker Status  Age
    ## 1    Yes  Alive 21.0
    ## 2    Yes  Alive 19.3
    ## 3     No   Dead 57.5
    ## 4     No  Alive 47.1
    ## 5    Yes  Alive 81.4
    ## 6     No  Alive 36.8

## Counting each group

I count how many women are alive or dead among smokers and non-smokers,
then turn the counts into proportions.

``` r
smoke_summary <- data |>
  summarize(counts = n(), .by = c(Smoker, Status)) |>
  mutate(ratios = counts / sum(counts), .by = Smoker)

smoke_summary
```

    ##   Smoker Status counts    ratios
    ## 1    Yes  Alive    443 0.7611684
    ## 2     No   Dead    230 0.3142077
    ## 3     No  Alive    502 0.6857923
    ## 4    Yes   Dead    139 0.2388316

# First look: smoking and mortality

## Raw counts

``` r
smoke_summary |>
  ggplot(aes(x = Smoker, y = counts, fill = Status)) +
  geom_col() +
  labs(title = "Alive and dead counts by smoking status", y = "Number of women")
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

There are more deaths among non-smokers, but that group is also bigger,
so counts alone are not enough.

## Mortality rates

To compare fairly, I look at the proportion of deaths in each group.

``` r
smoke_summary |>
  filter(Status == "Dead") |>
  ggplot(aes(x = Smoker, y = ratios, fill = Smoker)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Overall mortality rate by smoking status", y = "Mortality rate") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

Surprisingly, non-smokers have a higher mortality rate than smokers.

## Could this be chance?

I add 95% confidence intervals to see if the sample size can explain the
gap.

``` r
ci <- data |>
  summarize(total = n(),
            deaths = sum(Status == "Dead"),
            lower = prop.test(deaths, total)$conf.int[1],
            upper = prop.test(deaths, total)$conf.int[2],
            .by = Smoker)
ci
```

    ##   Smoker total deaths     lower     upper
    ## 1    Yes   582    139 0.2051648 0.2760081
    ## 2     No   732    230 0.2809639 0.3494305

``` r
ci |>
  ggplot(aes(x = Smoker, y = deaths / total, fill = Smoker)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Mortality rate by smoking status (95% CI)", y = "Mortality rate") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

The intervals do not overlap (even if only by about half a percentage
point), so the difference is unlikely to be due to chance alone. This
does not mean smoking protects people. Something else may be hiding
behind this result, and my first suspect is **age** distribution (e.g.,
whether non-smokers are older on average than smokers).

# Looking for the hidden variable: age

## Creating age groups

``` r
data |> summarize(min_age = min(Age), max_age = max(Age))
```

    ##   min_age max_age
    ## 1      18    89.9

``` r
data_by_age <- data |>
  mutate(age_group = case_when(Age <= 34 ~ "18-34",
                               Age <= 54 ~ "35-54",
                               Age <= 64 ~ "55-64",
                               Age > 64 ~ "65+"))
```

## Comparing smokers and non-smokers within each age group

``` r
age_counts <- data_by_age |>
  summarize(counts = n(), .by = c(age_group, Smoker, Status))

age_counts |>
  ggplot(aes(x = Smoker, y = counts, fill = Status)) +
  geom_col(width = 0.6) +
  facet_wrap(~ age_group, nrow = 1) +
  labs(title = "Alive and dead counts by age group", y = "Number of women") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
age_summary <- data_by_age |>
  summarize(total = n(),
            deaths = sum(Status == "Dead"),
            rate = deaths / total,
            lower = prop.test(deaths, total)$conf.int[1],
            upper = prop.test(deaths, total)$conf.int[2],
            .by = c(Smoker, age_group))

age_summary[order(age_summary$age_group), ]
```

    ##   Smoker age_group total deaths       rate      lower      upper
    ## 1    Yes     18-34   181      5 0.02762431 0.01021395 0.06674671
    ## 5     No     18-34   219      6 0.02739726 0.01118546 0.06149860
    ## 3     No     35-54   199     19 0.09547739 0.05997522 0.14721910
    ## 7    Yes     35-54   237     41 0.17299578 0.12830832 0.22856546
    ## 2     No     55-64   121     40 0.33057851 0.24935878 0.42272974
    ## 6    Yes     55-64   115     51 0.44347826 0.35185023 0.53893243
    ## 4    Yes       65+    49     42 0.85714286 0.72141651 0.93591759
    ## 8     No       65+   193    165 0.85492228 0.79542023 0.89986308

``` r
age_summary |>
  ggplot(aes(x = Smoker, y = rate, fill = Smoker)) +
  geom_col() +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  facet_wrap(~ age_group, nrow = 1) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Mortality rate by age group (95% CI)", y = "Mortality rate") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

The surprising result mostly disappears. Between 35 and 64, smokers die
more than non-smokers. In the 18-34 and 65+ groups, the rates are
similar. The intervals overlap within each group, so I stay careful
about each individual difference.

## Are the two groups the same age?

``` r
age_dist <- data_by_age |>
  summarize(n = n(), .by = c(Smoker, age_group)) |>
  mutate(pct = n / sum(n), .by = Smoker)

age_dist |>
  ggplot(aes(x = Smoker, y = pct, fill = age_group)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(pct, accuracy = 0.1)),
            position = position_stack(vjust = 0.5), size = 3.5) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Age composition of each group", y = "Share of group", fill = "Age group") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

No: 26.4% of non-smokers are 65 or older, against only 8.4% of smokers.

## Does age affect mortality?

``` r
data_by_age |>
  summarize(total = n(),
            deaths = sum(Status == "Dead"),
            mortality_rate = deaths / total,
            .by = age_group) |>
  arrange(age_group)
```

    ##   age_group total deaths mortality_rate
    ## 1     18-34   400     11      0.0275000
    ## 2     35-54   436     60      0.1376147
    ## 3     55-64   236     91      0.3855932
    ## 4       65+   242    207      0.8553719

Yes, strongly: mortality goes from about 3% at 18-34 to about 86% at
65+.

# Explaining the paradox

Together, these explain the paradox: because the unstratified mortality
rate is a weighted average of each age group’s rate, the larger share of
65+ women pulls the non-smokers’ overall rate upward.

# Correcting for age

## Age-standardized mortality rate

If both groups had the same ages, what would their mortality be? To
answer this, I apply the age distribution of the whole dataset to both
groups.

``` r
weights <- data_by_age |>
  summarize(n = n(), .by = age_group) |>
  mutate(weight = n / sum(n))

standardized <- age_summary |>
  left_join(weights, by = "age_group") |>
  summarize(standardized_rate = sum(rate * weight), .by = Smoker)

comparison <- ci |>
  mutate(crude_rate = deaths / total) |>
  select(Smoker, crude_rate) |>
  left_join(standardized, by = "Smoker")
comparison
```

    ##   Smoker crude_rate standardized_rate
    ## 1    Yes  0.2388316         0.3033222
    ## 2     No  0.3142077         0.2568453

``` r
comparison |>
  pivot_longer(c(crude_rate, standardized_rate),
               names_to = "metric", values_to = "rate") |>
  ggplot(aes(x = Smoker, y = rate, fill = Smoker)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(rate, accuracy = 0.1)), vjust = -0.5) +
  facet_wrap(~ metric, labeller = as_labeller(c(crude_rate = "Crude",
                                                standardized_rate = "Age-standardized"))) +
  scale_y_continuous(labels = scales::percent_format(),
                     expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Before and after correcting for age", y = "Mortality rate") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

Once age is taken into account, the order reverses: smokers are at 30.3%
and non-smokers at 25.7%.

## Logistic regression

Age groups are a bit arbitrary, so I also use the exact age. A logistic
regression is suited here because the outcome has only two values (dead
or alive). I fit one curve for smokers and one for non-smokers.

``` r
data |>
  ggplot(aes(x = Age, y = as.numeric(Status == "Dead"), color = Smoker)) +
  geom_smooth(method = "glm", formula = y ~ x,
              method.args = list(family = "binomial")) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Probability of death by age and smoking status", y = "Probability of death") +
  theme_minimal()
```

![](simpsons_paradox2_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

Up to about 60, the smokers’ curve is above the non-smokers’ curve. At
older ages the curves meet and cross. The confidence bands overlap a
lot, so this graph alone does not prove a clear difference.

# Conclusion

At first, smoking seemed to be linked to lower mortality. This was
misleading because non-smokers in this data were older. After accounting
for age, smokers have the higher mortality. The lesson for me: before
comparing two groups, check that they are actually comparable.
