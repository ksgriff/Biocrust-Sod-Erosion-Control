Soil_Agg_Stab
================
Helen Rowe
2026-04-05

## 00.a Data Uploads

``` r
## Raw data file (just frame data, need to recalculate metrics)
SRP_Soil_Stability_RAW <- read.csv("01_DATA_FILES/SRP_Soil_Stability_RAW.csv")
```

## 00.b Load Packages

``` r
library(lme4)
```

    ## Loading required package: Matrix

``` r
library(lmerTest)
```

    ## 
    ## Attaching package: 'lmerTest'

    ## The following object is masked from 'package:lme4':
    ## 
    ##     lmer

    ## The following object is masked from 'package:stats':
    ## 
    ##     step

``` r
library(ggplot2)
library(readr)
library(dplyr)
```

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
library(emmeans)
library(multcomp)
```

    ## Loading required package: mvtnorm

    ## Loading required package: survival

    ## Loading required package: TH.data

    ## Loading required package: MASS

    ## 
    ## Attaching package: 'MASS'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     select

    ## 
    ## Attaching package: 'TH.data'

    ## The following object is masked from 'package:MASS':
    ## 
    ##     geyser

``` r
library(multcompView)
```

# 01. Analysis Overview

All analysis prepared by Helen Rowe & Darren Olney.

Final graphs prepared by Keven Griffen.

# 02. Data Cleaning and Prep

``` r
na.omit(SRP_Soil_Stability_RAW)
```

    ##           Date Block Plot Treatment subplot Stability_Class
    ## 1   12/17/2023     1    1 treatment       2               2
    ## 2   12/17/2023     1    1 treatment       4               2
    ## 3   12/17/2023     1    1 treatment       6               4
    ## 4   12/17/2023     1    2   control       2               3
    ## 5   12/17/2023     1    2   control       4               3
    ## 6   12/17/2023     1    2   control       6               3
    ## 7   12/17/2023     2    3   control       2               1
    ## 8   12/17/2023     2    3   control       4               3
    ## 9   12/17/2023     2    3   control       6               4
    ## 10  12/17/2023     2    4 treatment       2               3
    ## 11  12/17/2023     2    4 treatment       4               5
    ## 12  12/17/2023     2    4 treatment       6               3
    ## 13  12/17/2023     3    5 treatment       2               1
    ## 14  12/17/2023     3    5 treatment       4               1
    ## 15  12/17/2023     3    5 treatment       6               0
    ## 16  12/17/2023     3    6   control       2               6
    ## 17  12/17/2023     3    6   control       4               0
    ## 18  12/17/2023     3    6   control       6               5
    ## 19  12/17/2023     4    7 treatment       2               5
    ## 20  12/17/2023     4    7 treatment       4               3
    ## 21  12/17/2023     4    7 treatment       6               1
    ## 22  12/17/2023     4    8   control       2               0
    ## 23  12/17/2023     4    8   control       4               1
    ## 24  12/17/2023     4    8   control       6               6
    ## 25  12/17/2023     5    9 treatment       2               6
    ## 26  12/17/2023     5    9 treatment       4               3
    ## 27  12/17/2023     5    9 treatment       6               5
    ## 28  12/17/2023     5   10   control       2               1
    ## 29  12/17/2023     5   10   control       4               4
    ## 30  12/17/2023     5   10   control       6               6
    ## 31    2/1/2025     1    1 treatment       2               5
    ## 32    2/1/2025     1    1 treatment       2               1
    ## 33    2/1/2025     1    1 treatment       2               5
    ## 34    2/1/2025     1    1 treatment       4               2
    ## 35    2/1/2025     1    1 treatment       4               4
    ## 36    2/1/2025     1    1 treatment       4               2
    ## 37    2/1/2025     1    1 treatment       6               5
    ## 38    2/1/2025     1    1 treatment       6               2
    ## 39    2/1/2025     1    1 treatment       6               1
    ## 40    2/1/2025     1    2   control       2               1
    ## 41    2/1/2025     1    2   control       2               2
    ## 42    2/1/2025     1    2   control       2               2
    ## 43    2/1/2025     1    2   control       4               3
    ## 44    2/1/2025     1    2   control       4               3
    ## 45    2/1/2025     1    2   control       4               1
    ## 46    2/1/2025     1    2   control       6               1
    ## 47    2/1/2025     1    2   control       6               2
    ## 48    2/1/2025     1    2   control       6               4
    ## 49    2/1/2025     2    3   control       2               1
    ## 50    2/1/2025     2    3   control       2               1
    ## 51    2/1/2025     2    3   control       2               1
    ## 52    2/1/2025     2    3   control       4               3
    ## 53    2/1/2025     2    3   control       4               1
    ## 54    2/1/2025     2    3   control       4               2
    ## 55    2/1/2025     2    3   control       6               1
    ## 56    2/1/2025     2    3   control       6               2
    ## 57    2/1/2025     2    3   control       6               2
    ## 58    2/1/2025     2    4 treatment       2               5
    ## 59    2/1/2025     2    4 treatment       2               5
    ## 60    2/1/2025     2    4 treatment       2               6
    ## 61    2/1/2025     2    4 treatment       4               3
    ## 62    2/1/2025     2    4 treatment       4               3
    ## 63    2/1/2025     2    4 treatment       4               4
    ## 64    2/1/2025     2    4 treatment       6               4
    ## 65    2/1/2025     2    4 treatment       6               5
    ## 66    2/1/2025     2    4 treatment       6               5
    ## 67    2/1/2025     3    5 treatment       2               5
    ## 68    2/1/2025     3    5 treatment       2               6
    ## 69    2/1/2025     3    5 treatment       2               4
    ## 70    2/1/2025     3    5 treatment       4               5
    ## 71    2/1/2025     3    5 treatment       4               6
    ## 72    2/1/2025     3    5 treatment       4               2
    ## 73    2/1/2025     3    5 treatment       6               5
    ## 74    2/1/2025     3    5 treatment       6               4
    ## 75    2/1/2025     3    5 treatment       6               5
    ## 76    2/1/2025     3    6   control       2               3
    ## 77    2/1/2025     3    6   control       2               5
    ## 78    2/1/2025     3    6   control       2               3
    ## 79    2/1/2025     3    6   control       4               1
    ## 80    2/1/2025     3    6   control       4               3
    ## 81    2/1/2025     3    6   control       4               2
    ## 82    2/1/2025     3    6   control       6               3
    ## 83    2/1/2025     3    6   control       6               3
    ## 84    2/1/2025     3    6   control       6               3
    ## 85    2/1/2025     4    7 treatment       2               3
    ## 86    2/1/2025     4    7 treatment       2               5
    ## 87    2/1/2025     4    7 treatment       2               6
    ## 88    2/1/2025     4    7 treatment       4               6
    ## 89    2/1/2025     4    7 treatment       4               5
    ## 90    2/1/2025     4    7 treatment       4               5
    ## 91    2/1/2025     4    7 treatment       6               4
    ## 92    2/1/2025     4    7 treatment       6               6
    ## 93    2/1/2025     4    7 treatment       6               4
    ## 94    2/1/2025     4    8   control       2               5
    ## 95    2/1/2025     4    8   control       2               5
    ## 96    2/1/2025     4    8   control       2               2
    ## 97    2/1/2025     4    8   control       4               4
    ## 98    2/1/2025     4    8   control       4               5
    ## 99    2/1/2025     4    8   control       4               4
    ## 100   2/1/2025     4    8   control       6               2
    ## 101   2/1/2025     4    8   control       6               3
    ## 102   2/1/2025     4    8   control       6               5
    ## 103   2/1/2025     5    9 treatment       2               5
    ## 104   2/1/2025     5    9 treatment       2               5
    ## 105   2/1/2025     5    9 treatment       2               6
    ## 106   2/1/2025     5    9 treatment       4               4
    ## 107   2/1/2025     5    9 treatment       4               4
    ## 108   2/1/2025     5    9 treatment       4               1
    ## 109   2/1/2025     5    9 treatment       6               6
    ## 110   2/1/2025     5    9 treatment       6               5
    ## 111   2/1/2025     5    9 treatment       6               3
    ## 112   2/1/2025     5   10   control       2               6
    ## 113   2/1/2025     5   10   control       2               4
    ## 114   2/1/2025     5   10   control       2               6
    ## 115   2/1/2025     5   10   control       4               5
    ## 116   2/1/2025     5   10   control       4               4
    ## 117   2/1/2025     5   10   control       4               3
    ## 118   2/1/2025     5   10   control       6               5
    ## 119   2/1/2025     5   10   control       6               5
    ## 120   2/1/2025     5   10   control       6               6

``` r
##Convert appropriate columns to factors
SRP_Soil_Stability_RAW <-within(SRP_Soil_Stability_RAW, {
  
  block<-factor(Block) 
  plot<-factor(Plot)
  Subplot<-factor(subplot)
  treatment<-factor(Treatment)
  date<-factor(Date)})

# view summary
summary(SRP_Soil_Stability_RAW)
```

    ##      Date               Block        Plot       Treatment            subplot 
    ##  Length:120         Min.   :1   Min.   : 1.0   Length:120         Min.   :2  
    ##  Class :character   1st Qu.:2   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median :3   Median : 5.5   Mode  :character   Median :4  
    ##                     Mean   :3   Mean   : 5.5                      Mean   :4  
    ##                     3rd Qu.:4   3rd Qu.: 8.0                      3rd Qu.:6  
    ##                     Max.   :5   Max.   :10.0                      Max.   :6  
    ##                                                                              
    ##  Stability_Class         date        treatment  Subplot      plot    block 
    ##  Min.   :0.0     12/17/2023:30   control  :60   2:40    1      :12   1:24  
    ##  1st Qu.:2.0     2/1/2025  :90   treatment:60   4:40    2      :12   2:24  
    ##  Median :4.0                                    6:40    3      :12   3:24  
    ##  Mean   :3.5                                            4      :12   4:24  
    ##  3rd Qu.:5.0                                            5      :12   5:24  
    ##  Max.   :6.0                                            6      :12         
    ##                                                         (Other):48

# 03. Models and Analysis

``` r
m1ss <- lmer(Stability_Class ~ treatment*date +(1|block/Subplot), data = SRP_Soil_Stability_RAW)
anova(m1ss)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## treatment         6.4     6.4     1   102  2.8081 0.09685 .
    ## date             10.0    10.0     1   102  4.3877 0.03868 *
    ## treatment:date   10.0    10.0     1   102  4.3877 0.03868 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m1ss)
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-1.png)<!-- -->

``` r
summary(m1ss)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Stability_Class ~ treatment * date + (1 | block/Subplot)
    ##    Data: SRP_Soil_Stability_RAW
    ## 
    ## REML criterion at convergence: 445.4
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.67424 -0.68704  0.06203  0.74326  1.98327 
    ## 
    ## Random effects:
    ##  Groups        Name        Variance Std.Dev.
    ##  Subplot:block (Intercept) 0.01719  0.1311  
    ##  block         (Intercept) 0.44967  0.6706  
    ##  Residual                  2.27909  1.5097  
    ## Number of obs: 120, groups:  Subplot:block, 15; block, 5
    ## 
    ## Fixed effects:
    ##                                   Estimate Std. Error         df t value
    ## (Intercept)                      3.067e+00  4.930e-01  1.844e+01   6.221
    ## treatmenttreatment              -1.333e-01  5.513e-01  1.020e+02  -0.242
    ## date2/1/2025                    -8.426e-16  4.501e-01  1.020e+02   0.000
    ## treatmenttreatment:date2/1/2025  1.333e+00  6.365e-01  1.020e+02   2.095
    ##                                 Pr(>|t|)    
    ## (Intercept)                     6.45e-06 ***
    ## treatmenttreatment                0.8094    
    ## date2/1/2025                      1.0000    
    ## treatmenttreatment:date2/1/2025   0.0387 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) trtmnt d2/1/2
    ## trtmnttrtmn -0.559              
    ## dat2/1/2025 -0.685  0.612       
    ## tr:2/1/2025  0.484 -0.866 -0.707

``` r
# Extract the residuals and create the QQ plot
qqnorm(resid(m1ss), main = "Q-Q Plot of Residuals Normal")

# Add a reference line to the plot to visually check for normality
qqline(resid(m1ss))## line curves off at the top
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-2.png)<!-- -->

``` r
AIC(m1ss) ##459.3954
```

    ## [1] 459.3954

``` r
m2ss <- lmer(sqrt(Stability_Class) ~ treatment*date +(1|block/Subplot), data = SRP_Soil_Stability_RAW)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m2ss)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF DenDF F value   Pr(>F)   
    ## treatment      0.74542 0.74542     1   112  3.0041 0.085808 . 
    ## date           1.72646 1.72646     1   112  6.9577 0.009532 **
    ## treatment:date 0.54226 0.54226     1   112  2.1853 0.142137   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m2ss)
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-3.png)<!-- -->

``` r
summary(m2ss)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Stability_Class) ~ treatment * date + (1 | block/Subplot)
    ##    Data: SRP_Soil_Stability_RAW
    ## 
    ## REML criterion at convergence: 186.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.3219 -0.4978  0.2080  0.6603  1.8927 
    ## 
    ## Random effects:
    ##  Groups        Name        Variance Std.Dev.
    ##  Subplot:block (Intercept) 0.00000  0.0000  
    ##  block         (Intercept) 0.03136  0.1771  
    ##  Residual                  0.24814  0.4981  
    ## Number of obs: 120, groups:  Subplot:block, 15; block, 5
    ## 
    ## Fixed effects:
    ##                                  Estimate Std. Error        df t value Pr(>|t|)
    ## (Intercept)                       1.56752    0.15104  27.02684  10.378  6.3e-11
    ## treatmenttreatment                0.02677    0.18189 112.00000   0.147    0.883
    ## date2/1/2025                      0.12176    0.14851 112.00000   0.820    0.414
    ## treatmenttreatment:date2/1/2025   0.31049    0.21003 112.00000   1.478    0.142
    ##                                    
    ## (Intercept)                     ***
    ## treatmenttreatment                 
    ## date2/1/2025                       
    ## treatmenttreatment:date2/1/2025    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) trtmnt d2/1/2
    ## trtmnttrtmn -0.602              
    ## dat2/1/2025 -0.737  0.612       
    ## tr:2/1/2025  0.521 -0.866 -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
# Extract the residuals and create the QQ plot
qqnorm(resid(m2ss), main = "Q-Q Plot of ResidualsSQRT")

# Add a reference line to the plot to visually check for normality
qqline(resid(m2ss)) #worse
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-4.png)<!-- -->

``` r
AIC(m2ss) ##457.2175
```

    ## [1] 200.1228

``` r
m3ss <- lmer(log(Stability_Class+1) ~ treatment*date +(1|block/Subplot), data = SRP_Soil_Stability_RAW)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m3ss)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## treatment      0.52713 0.52713     1   112  2.9490 0.08869 .
    ## date           1.16155 1.16155     1   112  6.4982 0.01215 *
    ## treatment:date 0.40661 0.40661     1   112  2.2747 0.13431  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m3ss)
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-5.png)<!-- -->

``` r
summary(m3ss)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: log(Stability_Class + 1) ~ treatment * date + (1 | block/Subplot)
    ##    Data: SRP_Soil_Stability_RAW
    ## 
    ## REML criterion at convergence: 148
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.0921 -0.4400  0.2507  0.6712  1.7981 
    ## 
    ## Random effects:
    ##  Groups        Name        Variance Std.Dev.
    ##  Subplot:block (Intercept) 0.00000  0.0000  
    ##  block         (Intercept) 0.02222  0.1491  
    ##  Residual                  0.17875  0.4228  
    ## Number of obs: 120, groups:  Subplot:block, 15; block, 5
    ## 
    ## Fixed effects:
    ##                                  Estimate Std. Error        df t value Pr(>|t|)
    ## (Intercept)                       1.23153    0.12791  27.39093   9.628 2.75e-10
    ## treatmenttreatment                0.01863    0.15438 111.99984   0.121    0.904
    ## date2/1/2025                      0.09278    0.12605 111.99984   0.736    0.463
    ## treatmenttreatment:date2/1/2025   0.26886    0.17826 111.99984   1.508    0.134
    ##                                    
    ## (Intercept)                     ***
    ## treatmenttreatment                 
    ## date2/1/2025                       
    ## treatmenttreatment:date2/1/2025    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) trtmnt d2/1/2
    ## trtmnttrtmn -0.603              
    ## dat2/1/2025 -0.739  0.612       
    ## tr:2/1/2025  0.523 -0.866 -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
# Extract the residuals and create the QQ plot
qqnorm(resid(m3ss), main = "Q-Q Plot of Residualslog")

# Add a reference line to the plot to visually check for normality
qqline(resid(m3ss)) #does not improve
```

![](Soil_Agg_Stab_files/figure-gfm/Mixed%20Models%20for%20Soil%20Stability-6.png)<!-- -->

``` r
AIC(m2ss) ##457.2175
```

    ## [1] 200.1228

Proceed with m1ss as best-fitting model.

``` r
# Recode treatment labels safely
SRP_Soil_Stability_RAW <- SRP_Soil_Stability_RAW %>%
  mutate(
    treatment = case_when(
      treatment %in% c("treatment", "Treated") ~ "Sod",
      treatment %in% c("control", "Control")   ~ "No sod",
      TRUE ~ as.character(treatment)
    ),
    treatment = factor(treatment)
  )

# Refit model so emmeans sees new labels
m1ss <- update(m1ss, data = SRP_Soil_Stability_RAW)

# Boxplot
treatment_year_boxplot <- ggplot(
  SRP_Soil_Stability_RAW,
  aes(x = treatment, y = Stability_Class, fill = treatment)
) +
  geom_boxplot() +
  facet_grid(~ date) +
  labs(
    x = "Treatment",
    y = "Soil stability (class)"
  ) +
  theme_light() +
  theme(legend.position = "none")

# Tukey letters (treatment within date)
emm_letters <- emmeans(m1ss, ~ treatment | date)

letters_df <- cld(
  emm_letters,
  adjust = "tukey",
  Letters = letters
) %>%
  mutate(.group = gsub(" ", "", .group))
```

    ## Note: adjust = "tukey" was changed to "sidak"
    ## because "tukey" is only appropriate for one set of pairwise comparisons

``` r
# Letter positions
letter_positions <- SRP_Soil_Stability_RAW %>%
  group_by(date, treatment) %>%
  summarise(
    y_pos = max(as.numeric(Stability_Class), na.rm = TRUE) + 0.2,
    .groups = "drop"
  )

letters_plot <- left_join(
  letters_df,
  letter_positions,
  by = c("date", "treatment")
)

# Final plot with letters
treatment_year_boxplot +
  geom_text(
    data = letters_plot,
    aes(x = treatment, y = y_pos, label = .group),
    inherit.aes = FALSE,
    size = 5,
    fontface = "bold"
  )
```

![](Soil_Agg_Stab_files/figure-gfm/initial%20plots-1.png)<!-- -->

The above are Helen’s plots. Below update to match formatting of rest of
paper.

# 04. Publication Plots

``` r
ero_pal <- c(
  "No sod" = "#7b3294",
  "Sod" = "#008837"
)

#### Calculate mean and SE for each Season and Treatment combo ####

## Create new column for Date as month. year 

SRP_Soil_Stability_RAW <- SRP_Soil_Stability_RAW %>%
  mutate(
    Date_leg = case_when(
      Date == "12/17/2023" ~ "Dec. 2023",
      Date == "2/1/2025" ~ "Feb. 2025")) %>%
  mutate(Date_leg = as.factor(Date_leg))

SA_sum <- SRP_Soil_Stability_RAW %>%
  group_by(Date_leg, treatment) %>%
  summarise(
    mean = mean(Stability_Class, na.rm = TRUE),
    SD   = sd(Stability_Class, na.rm = TRUE),
    n    = n(),
    SE   = SD / sqrt(n),
    .groups = "drop"
  )

SA_sum <- SA_sum %>%
  mutate(ymin = mean-SE,
         ymax = mean+SE) 

## join letters df 

letters_df <- letters_df %>%
  mutate(
    Date_leg = case_when(
      date == "12/17/2023" ~ "Dec. 2023",
      date == "2/1/2025" ~ "Feb. 2025")) %>%
  mutate(Date_leg = as.factor(Date_leg)) %>%
  dplyr::select(-date)

SA_sum <- SA_sum %>%
  left_join(
    letters_df %>% 
      dplyr::select(treatment, Date_leg, .group),
    by = c("treatment", "Date_leg")
  )
```

Now we can actually make the finalized plots.

``` r
SAS_plot <- ggplot() +
  ylim(0, 6) +
  geom_jitter(data = SRP_Soil_Stability_RAW,
              aes(x = treatment, y = Stability_Class, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = SA_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = SA_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = SA_sum,
          inherit.aes = FALSE,
          x = SA_sum$treatment,
          y = SA_sum$ymax,
          label = SA_sum$.group,
          vjust = -0.6,
          size = 6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  ylab("Soil Stability Class") +
  xlab(NULL) +
  labs(
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    legend.position = "none"
  )

SAS_plot
```

![](Soil_Agg_Stab_files/figure-gfm/Pub%20Plots-1.png)<!-- -->

``` r
#### Could also try it as a violin plot to show point densities? ####

SAS_plot_violin <- ggplot() +
  ylim(0, 6) +
  geom_violin(
    data = SRP_Soil_Stability_RAW,
    aes(x = treatment, y = Stability_Class, fill = treatment),
    alpha = 0.2,
    width = 0.8,
    trim = FALSE,
    color = NA
  ) +
  geom_jitter(data = SRP_Soil_Stability_RAW,
              aes(x = treatment, y = Stability_Class, color = treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = SA_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = SA_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = SA_sum,
          inherit.aes = FALSE,
          x = SA_sum$treatment,
          y = SA_sum$ymax,
          label = SA_sum$.group,
          vjust = -0.6,
          size = 6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  scale_fill_manual(values = ero_pal) +
  ylab("Soil Stability Class") +
  xlab(NULL) +
  labs(
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    legend.position = "none"
  )

SAS_plot_violin
```

    ## Warning: Removed 750 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Soil_Agg_Stab_files/figure-gfm/Pub%20Plots-2.png)<!-- -->
