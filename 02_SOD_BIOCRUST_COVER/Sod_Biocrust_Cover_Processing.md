Sod_Biocrust_Cover_Processing
================
Keven Griffen
2026-03-17

## 00.a Data Uploads

``` r
## Raw data file 
sod_data <- read.csv("01_DATA_FILES/Sod_Data_Raw.csv")
```

## 00.b Load Packages

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.0     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.0     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.3     ✔ tidyr     1.3.1
    ## ✔ purrr     1.2.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(lme4)
```

    ## Loading required package: Matrix
    ## 
    ## Attaching package: 'Matrix'
    ## 
    ## The following objects are masked from 'package:tidyr':
    ## 
    ##     expand, pack, unpack

``` r
library(lmerTest)
```

    ## 
    ## Attaching package: 'lmerTest'
    ## 
    ## The following object is masked from 'package:lme4':
    ## 
    ##     lmer
    ## 
    ## The following object is masked from 'package:stats':
    ## 
    ##     step

``` r
library(glmmTMB)
library(emmeans)
library(DHARMa)
```

    ## This is DHARMa 0.4.7. For overview type '?DHARMa'. For recent changes, type news(package = 'DHARMa')

``` r
library(multcomp)
```

    ## Loading required package: mvtnorm
    ## Loading required package: survival
    ## Loading required package: TH.data
    ## Loading required package: MASS
    ## 
    ## Attaching package: 'MASS'
    ## 
    ## The following object is masked from 'package:dplyr':
    ## 
    ##     select
    ## 
    ## 
    ## Attaching package: 'TH.data'
    ## 
    ## The following object is masked from 'package:MASS':
    ## 
    ##     geyser

``` r
library(cowplot)
```

    ## 
    ## Attaching package: 'cowplot'
    ## 
    ## The following object is masked from 'package:lubridate':
    ## 
    ##     stamp

# 01. Analysis Approach

1.  Prep and clean data. Compile scripts into one document; make
    summarizations and compilation steps clean and replicable.
2.  Data exploration following Zuur et al. (2008) to assess
    appropriateness of statistical approach.
3.  Data transformations as necessary
4.  **Analysis**: 4a. Mixed models for % Total Biocrust and % LSBC 1.
    Start with linear, gaussian models, increase complexity if needed

There is some data prep required to make sure we’re all using the same
terminology and analyzing the same things. Prep and cleaning here:

# 02. Data Prep and Cleaning

For my naming convention, the four treatments will be:

1.  Sod (formerly SodSod)
2.  Between_Sod (formerly SodNoSod)
3.  Control (formerly noSodSod)
4.  Between_Control (formerly noSodnoSod)

``` r
#### Assign New Treatment Names ####

## vector of "treated" subplots (either On Sod on On Control)

subplots_between <- c(2,4,6)
subplot_on <- c(1,3,5,7)

sod_data <- sod_data %>%
  mutate(Plot_treatment = case_when(Plot_treatment == "sod" ~ "Sod",
                                    TRUE ~ "Control"))

sod_data <- sod_data %>%
  mutate(Subplot_Treatment = case_when(Plot_treatment == "Sod" & Subplot_ %in% subplot_on ~ "Sod",
                                       Plot_treatment == "Sod" & Subplot_ %in% subplots_between ~ "Between_Sod",
                                       Plot_treatment == "Control" & Subplot_ %in% subplot_on ~ "Control",
                                       Plot_treatment == "Control" & Subplot_ %in% subplots_between ~ "Between_Control"))

#### Assign Factors ####

str(sod_data)
```

    ## 'data.frame':    280 obs. of  24 variables:
    ##  $ Date                             : chr  "12/18/23" "12/18/23" "12/18/23" "12/18/23" ...
    ##  $ Season                           : chr  "December_2023" "December_2023" "December_2023" "December_2023" ...
    ##  $ Plot_treatment                   : chr  "Sod" "Sod" "Sod" "Sod" ...
    ##  $ Block                            : int  5 5 5 5 5 5 5 4 4 4 ...
    ##  $ Plot                             : int  9 9 9 9 9 9 9 8 8 8 ...
    ##  $ Subplot_                         : int  1 2 3 4 5 6 7 1 2 3 ...
    ##  $ plot_subplot                     : chr  "9 _ 1" "9 _ 2" "9 _ 3" "9 _ 4" ...
    ##  $ subplot_treatment                : chr  "sod" "nosod" "sod" "nosod" ...
    ##  $ Plot_subplot_treatment           : chr  "sodsod" "sodnosod" "sodsod" "sodnosod" ...
    ##  $ bare_soil__sand                  : int  12 12 6 12 3 17 5 15 9 15 ...
    ##  $ cyano__light                     : num  2 0 10 7 15 4 4 1 0 1 ...
    ##  $ Lichen                           : num  1 0 1 0.5 0.5 1 1 0 0 0.5 ...
    ##  $ moss                             : num  2 0 0.5 0 0.5 0 0 0 0 0 ...
    ##  $ jute                             : int  0 0 1 0 0 0 0 0 0 0 ...
    ##  $ cyano__dark                      : num  8 0 10 0 7 0 3 0 0 1 ...
    ##  $ litter                           : int  0 11 0 5 0 0 0 0 0 6 ...
    ##  $ gravel                           : int  0 2 0 1 0 0 1 4 7 1 ...
    ##  $ SS                               : int  0 0 0 0 0 3 1 5 9 1 ...
    ##  $ MS                               : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ LS                               : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ total___points                   : num  25 25 28.5 25.5 26 25 15 25 25 25.5 ...
    ##  $ Plant_cover_points__not_converted: chr  "." "." "." "." ...
    ##  $ Plant_cover                      : chr  "." "." "." "." ...
    ##  $ Subplot_Treatment                : chr  "Sod" "Between_Sod" "Sod" "Between_Sod" ...

``` r
sod_data <- sod_data %>%
  mutate(Plot_treatment = factor(Plot_treatment)) %>%
  mutate(Subplot_Treatment = factor(Subplot_Treatment)) %>%
  mutate(Plot = factor(Plot)) %>%
  mutate(plot_subplot = factor(plot_subplot)) %>%
  mutate(Block = factor(Block))

sod_data$Season <- factor(sod_data$Season)
levels(sod_data$Season)
```

    ## [1] "December_2023" "March_2024"    "March_2025"    "October_2024"

``` r
sod_data <- sod_data %>%
  mutate(
    Season = str_trim(Season),
    Season = fct_relevel(
      Season,
      "December_2023",
      "March_2024",
      "October_2024",
      "March_2025"
    )
  )

levels(sod_data$Season)
```

    ## [1] "December_2023" "March_2024"    "October_2024"  "March_2025"

We also need to calculate values for total habitat (excluding rocks),
and therefore obtain a % cover value for both Total BSC (inclusive of
light cyanobacteria) and late-successional biocrust cover, LSBC
(exclusive of light cyano; includes Dark Cyano, Lichen, and Moss).

``` r
LSBC <- c("Lichen", "moss", "cyano__dark")

allBSC <- c("cyano__light", "Lichen", "moss", "cyano__dark")

not_hab <- c("jute", "gravel", "SS", "MS", "LS")

#### Total Counts (inclusive of 0.5 values) ####

## Total BSC
sod_data <- sod_data %>%
  mutate(Total_BSC = rowSums(
      across(c(cyano__light, cyano__dark, moss, Lichen))
    )
  )

## LSBC

sod_data <- sod_data %>%
  mutate(Total_LSBC = rowSums(
      across(c(cyano__dark, moss, Lichen))
    )
  )

#### Calculate Percent Biocrust Cover in Biocrust Habitat ####

## NOT habitat
sod_data <- sod_data %>%
  mutate(not_hab = rowSums(
      across(all_of(not_hab))
    )
  )

## Total Habitat
sod_data <- sod_data %>%
  mutate(hab = total___points - not_hab)

## Total BSC Cover IN habitat

sod_data <- sod_data %>%
  mutate(total_BSC_cover = (Total_BSC/hab)*100)

## Total LSBC IN habitat

sod_data <- sod_data %>%
  mutate(LSBC_cover = (Total_LSBC/hab)*100)
```

Now we will start data exploration using the Zuur et al. (2008) data
exploration checklist. This is designed to understand the structure of
the data and any potential issues we’ll run into in analysis.

# 03. Sod Data Exploration

``` r
#### 01. Outliers X & Y ####

ggplot(sod_data, aes(y = LSBC_cover)) +
  geom_boxplot() ## a few issues here
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-1.png)<!-- -->

``` r
ggplot(sod_data, aes(y = total_BSC_cover)) +
  geom_boxplot() ## not so bad
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-2.png)<!-- -->

``` r
#### 02. Homogeneity of Variance ####

## for late-successional 

ggplot(sod_data, aes(x = Plot_treatment, y = LSBC_cover)) +
  geom_boxplot() ## unequal variance at the plot level
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-3.png)<!-- -->

``` r
ggplot(sod_data, aes(x = Subplot_Treatment, y = LSBC_cover)) +
  geom_boxplot() ## unequal variance here too
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-4.png)<!-- -->

``` r
## for total bsc

ggplot(sod_data, aes(x = Plot_treatment, y = total_BSC_cover)) +
  geom_boxplot() ## unequal variance at the plot level
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-5.png)<!-- -->

``` r
ggplot(sod_data, aes(x = Subplot_Treatment, y = total_BSC_cover)) +
  geom_boxplot() ## slightly better but persists
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-6.png)<!-- -->

``` r
#### 03. Normality/Distribution ####

## late-successional
hist(sod_data$LSBC_cover) ## lots of zeros
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-7.png)<!-- -->

``` r
qqnorm(sod_data$LSBC_cover)
qqline(sod_data$LSBC_cover, col = "hotpink", lwd = 2) ## not great, but the model residuals are more important
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-8.png)<!-- -->

``` r
## total BSc=C

hist(sod_data$total_BSC_cover) ## high on zeroes and on 100s, weirdly
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-9.png)<!-- -->

``` r
qqnorm(sod_data$total_BSC_cover)
qqline(sod_data$total_BSC_cover, col = "hotpink", lwd = 2) ## still squirrely at the tails
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-10.png)<!-- -->

``` r
#### 04. Zero Trouble ####

## LS

hist(sod_data$LSBC_cover, breaks = 100) ## <-- LOTS of zeros
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-11.png)<!-- -->

``` r
## Total

hist(sod_data$total_BSC_cover, breaks = 100) ## more 100s than 0's, but could be dealt with using a zero-inflated poisson? Maybe? 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-12.png)<!-- -->

``` r
#### 0.5 Colinearity of Predictors ####

## not really applicable since the "predictors" are essentially just the categorical treatments
## we do want to include random effects for each Plot or subplot given the repeated measures
    ## also likely need to include nested effect of subplot within Block 

#### 0.6 Relationships X & Y ####

## LS BSC cover over time and by treatment

ggplot(sod_data, aes(x = Subplot_Treatment, y = LSBC_cover, fill = Subplot_Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 4)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-13.png)<!-- -->

``` r
# look at just on sod vs. on control for LSBC

sod_data %>%
  filter(Subplot_Treatment %in% c("Sod", "Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = LSBC_cover, fill = Subplot_Treatment)) +
  geom_boxplot()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-14.png)<!-- -->

``` r
# look at just between-sod and between-control for LSBC

sod_data %>%
  filter(Subplot_Treatment %in% c("Between_Sod", "Between_Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = LSBC_cover, fill = Subplot_Treatment)) +
  geom_boxplot()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-15.png)<!-- -->

``` r
## Total BSC cover over time and by treatment 

ggplot(sod_data, aes(x = Subplot_Treatment, y = total_BSC_cover, fill = Subplot_Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 4)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-16.png)<!-- -->

``` r
# look at just on-sod vs on-control for total BSC

sod_data %>%
  filter(Subplot_Treatment %in% c("Sod", "Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = total_BSC_cover, fill = Subplot_Treatment)) +
  geom_boxplot()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-17.png)<!-- -->

``` r
# look at just between-sod and between-control for total BSC

sod_data %>%
  filter(Subplot_Treatment %in% c("Between_Sod", "Between_Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = total_BSC_cover, fill = Subplot_Treatment)) +
  geom_boxplot()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-18.png)<!-- -->

``` r
#### 0.7 Interactions ####

## From examining boxplots it looks like there is an interaction with the sod treatment over time. Everything else is pretty static but it's a good argument for including Season as an interactive variable. 

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot. 
```

There are some issues with an abundance of zeros, but they’re largely
meaningful. Homogeneity of variance is likely to be an issue as well.
Proceed with Darren’s approach: we may want to test square-root or
arcsine-square root transformations if needed.

# 04. Linear Mixed Model for Total Biocrust On-Sod vs On-Control

``` r
#### Filter Subplots into On-Sod/Control vs. Between-Sod/Control

OnSod_dat <- sod_data %>%
  filter(Subplot_ %in% subplot_on)

OnSod_dat <- OnSod_dat %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025")) 

Between_dat <- sod_data %>%
  filter(Subplot_ %in% subplots_between)

Between_dat <- Between_dat %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025"))

Between_dat <- Between_dat %>%
  mutate(Subplot_Treatment = fct_recode(Subplot_Treatment,
                                        "Control" = "Between_Control",
                                        "Sod" = "Between_Sod"))

#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

mod1 <- lmer(total_BSC_cover ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_cover ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 1348.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.7427 -0.3783  0.1042  0.4978  3.2322 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  60.25    7.762  
    ##  Block      (Intercept)  17.39    4.170  
    ##  Residual               329.01   18.139  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error      df t value
    ## (Intercept)                             9.021      5.655  20.135   1.595
    ## Plot_treatmentSod                      62.411      7.550  12.239   8.266
    ## SeasonMarch 2024                       85.215      5.736 144.000  14.856
    ## SeasonOctober 2024                     59.968      5.736 144.000  10.455
    ## SeasonMarch 2025                       29.222      5.736 144.000   5.095
    ## Plot_treatmentSod:SeasonMarch 2024    -62.508      8.112 144.000  -7.706
    ## Plot_treatmentSod:SeasonOctober 2024  -44.271      8.112 144.000  -5.458
    ## Plot_treatmentSod:SeasonMarch 2025     -6.385      8.112 144.000  -0.787
    ##                                      Pr(>|t|)    
    ## (Intercept)                             0.126    
    ## Plot_treatmentSod                    2.35e-06 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                     1.08e-06 ***
    ## Plot_treatmentSod:SeasonMarch 2024   1.93e-12 ***
    ## Plot_treatmentSod:SeasonOctober 2024 2.05e-07 ***
    ## Plot_treatmentSod:SeasonMarch 2025      0.432    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.668                                               
    ## SsnMrch2024 -0.507  0.380                                        
    ## SsnOctb2024 -0.507  0.380  0.500                                 
    ## SsnMrch2025 -0.507  0.380  0.500  0.500                          
    ## Pl_S:SM2024  0.359 -0.537 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.359 -0.537 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.359 -0.537 -0.354 -0.354 -0.707  0.500      0.500

``` r
AIC(mod1) ## 1370.71
```

    ## [1] 1370.71

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(mod1) ## funnel-shaped residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(mod1))
qqline(resid(mod1), col = "hotpink") ## poor fit at the tails 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-2.png)<!-- -->

``` r
#### Try Transformations? ####

hist(sqrt(OnSod_dat$total_BSC_cover)) ## addresses the excess zeros but not the ones
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-3.png)<!-- -->

``` r
OnSod_dat <- OnSod_dat %>%
  mutate(total_BSC_prop = total_BSC_cover/100) %>%
  mutate(total_BSC_asin = asin(sqrt(total_BSC_prop))) 

hist(OnSod_dat$total_BSC_asin) ## maybe slightly tighter but still not amazing 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-4.png)<!-- -->

``` r
#### Model the sqrt transformed total BSC data ####

mod2 <- lmer(sqrt(total_BSC_cover) ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(total_BSC_cover) ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 605.4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.5580 -0.2491  0.1025  0.4101  3.8602 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.67567  0.8220  
    ##  Block      (Intercept) 0.08874  0.2979  
    ##  Residual               2.44343  1.5631  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            2.1248     0.5245  17.5807   4.051
    ## Plot_treatmentSod                      6.2838     0.7174   9.5671   8.760
    ## SeasonMarch 2024                       7.5724     0.4943 144.0000  15.319
    ## SeasonOctober 2024                     5.8017     0.4943 144.0000  11.737
    ## SeasonMarch 2025                       3.4092     0.4943 144.0000   6.897
    ## Plot_treatmentSod:SeasonMarch 2024    -6.4314     0.6991 144.0000  -9.200
    ## Plot_treatmentSod:SeasonOctober 2024  -4.9260     0.6991 144.0000  -7.047
    ## Plot_treatmentSod:SeasonMarch 2025    -2.1282     0.6991 144.0000  -3.044
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.000781 ***
    ## Plot_treatmentSod                    7.11e-06 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                     1.55e-10 ***
    ## Plot_treatmentSod:SeasonMarch 2024   3.77e-16 ***
    ## Plot_treatmentSod:SeasonOctober 2024 7.00e-11 ***
    ## Plot_treatmentSod:SeasonMarch 2025   0.002773 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.684                                               
    ## SsnMrch2024 -0.471  0.345                                        
    ## SsnOctb2024 -0.471  0.345  0.500                                 
    ## SsnMrch2025 -0.471  0.345  0.500  0.500                          
    ## Pl_S:SM2024  0.333 -0.487 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.333 -0.487 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.333 -0.487 -0.354 -0.354 -0.707  0.500      0.500

``` r
AIC(mod2) ## AIC = 627.4244 <-- not truly comparable to above? 
```

    ## [1] 627.4244

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(mod2) ## funnel-shaped residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-5.png)<!-- -->

``` r
# assess residual normality 
qqnorm(resid(mod2))
qqline(resid(mod2), col = "hotpink") ## issues at tails maybe worse?
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-6.png)<!-- -->

``` r
#### Try the arcsine transformed total BSC data ####

mod3 <- lmer(total_BSC_asin ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod3) 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_asin ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 64.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.4647 -0.5767  0.1508  0.5665  2.7442 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.010845 0.10414 
    ##  Block      (Intercept) 0.007278 0.08531 
    ##  Residual               0.070151 0.26486 
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.22353    0.08445  17.87411   2.647
    ## Plot_treatmentSod                      0.80505    0.10655  13.61104   7.556
    ## SeasonMarch 2024                       1.19019    0.08376 144.00000  14.210
    ## SeasonOctober 2024                     0.81399    0.08376 144.00000   9.719
    ## SeasonMarch 2025                       0.40711    0.08376 144.00000   4.861
    ## Plot_treatmentSod:SeasonMarch 2024    -0.76782    0.11845 144.00000  -6.482
    ## Plot_treatmentSod:SeasonOctober 2024  -0.52694    0.11845 144.00000  -4.449
    ## Plot_treatmentSod:SeasonMarch 2025     0.00520    0.11845 144.00000   0.044
    ##                                      Pr(>|t|)    
    ## (Intercept)                            0.0165 *  
    ## Plot_treatmentSod                    3.14e-06 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                     3.02e-06 ***
    ## Plot_treatmentSod:SeasonMarch 2024   1.35e-09 ***
    ## Plot_treatmentSod:SeasonOctober 2024 1.72e-05 ***
    ## Plot_treatmentSod:SeasonMarch 2025     0.9650    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.631                                               
    ## SsnMrch2024 -0.496  0.393                                        
    ## SsnOctb2024 -0.496  0.393  0.500                                 
    ## SsnMrch2025 -0.496  0.393  0.500  0.500                          
    ## Pl_S:SM2024  0.351 -0.556 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.351 -0.556 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.351 -0.556 -0.354 -0.354 -0.707  0.500      0.500

``` r
AIC(mod3) ## AIC = 86.09
```

    ## [1] 86.08685

``` r
## post-hoc diagnostics

# look at residuals vs. fitted
plot(mod3) ## football/funnel-shape still present
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-7.png)<!-- -->

``` r
# assess normality of residuals 
qqnorm(resid(mod3))
qqline(resid(mod3), col = "hotpink") ## issues at tails not as bad
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Linear%20Mixed%20Model%20for%20OnSod%20or%20Control%20Data-8.png)<!-- -->

It seems like the strange residual shape is likely due to heterogeneity
of variance; the fact that the residuals became more normal in the
arcsine-square-root transformed state suggests that one culprit is the
large number of both zeros and 100%s in the data.

Out of these, the arcsine square-root transformed model (mod3) seems to
have the best fit? Using mod3, we get the following in terms of ANOVA
and emmeans/tukey contrast results:

``` r
anova(mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                        Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment         2.6827  2.6827     1     4  38.241  0.003475 ** 
    ## Season                13.6353  4.5451     3   144  64.791 < 2.2e-16 ***
    ## Plot_treatment:Season  4.5150  1.5050     3   144  21.454  1.52e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(mod3, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December 2023 - March 2024     -0.806 0.0592 144 -13.614  <.0001
    ##  December 2023 - October 2024   -0.551 0.0592 144  -9.296  <.0001
    ##  December 2023 - March 2025     -0.410 0.0592 144  -6.918  <.0001
    ##  March 2024 - October 2024       0.256 0.0592 144   4.318  0.0002
    ##  March 2024 - March 2025         0.397 0.0592 144   6.696  <.0001
    ##  October 2024 - March 2025       0.141 0.0592 144   2.378  0.0860
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE   df lower.CL upper.CL .group
    ##  December 2023  0.626 0.0655 8.27    0.476    0.776  a    
    ##  March 2025     1.036 0.0655 8.27    0.885    1.186   b   
    ##  October 2024   1.177 0.0655 8.27    1.026    1.327   b   
    ##  March 2024     1.432 0.0655 8.27    1.282    1.583    c  
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 4 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
#### estimate marginal means for treatment*season interaction ####

emm_combo <- emmeans(mod3, ~ Plot_treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.80505 0.1066  13.6  -7.556
    ##  Control December 2023 - Control March 2024   -1.19019 0.0838 144.0 -14.210
    ##  Control December 2023 - Sod March 2024       -1.22742 0.1066  13.6 -11.520
    ##  Control December 2023 - Control October 2024 -0.81399 0.0838 144.0  -9.719
    ##  Control December 2023 - Sod October 2024     -1.09210 0.1066  13.6 -10.250
    ##  Control December 2023 - Control March 2025   -0.40711 0.0838 144.0  -4.861
    ##  Control December 2023 - Sod March 2025       -1.21735 0.1066  13.6 -11.425
    ##  Sod December 2023 - Control March 2024       -0.38514 0.1066  13.6  -3.615
    ##  Sod December 2023 - Sod March 2024           -0.42237 0.0838 144.0  -5.043
    ##  Sod December 2023 - Control October 2024     -0.00894 0.1066  13.6  -0.084
    ##  Sod December 2023 - Sod October 2024         -0.28705 0.0838 144.0  -3.427
    ##  Sod December 2023 - Control March 2025        0.39794 0.1066  13.6   3.735
    ##  Sod December 2023 - Sod March 2025           -0.41231 0.0838 144.0  -4.923
    ##  Control March 2024 - Sod March 2024          -0.03722 0.1066  13.6  -0.349
    ##  Control March 2024 - Control October 2024     0.37620 0.0838 144.0   4.492
    ##  Control March 2024 - Sod October 2024         0.09809 0.1066  13.6   0.921
    ##  Control March 2024 - Control March 2025       0.78308 0.0838 144.0   9.350
    ##  Control March 2024 - Sod March 2025          -0.02716 0.1066  13.6  -0.255
    ##  Sod March 2024 - Control October 2024         0.41342 0.1066  13.6   3.880
    ##  Sod March 2024 - Sod October 2024             0.13531 0.0838 144.0   1.616
    ##  Sod March 2024 - Control March 2025           0.82031 0.1066  13.6   7.699
    ##  Sod March 2024 - Sod March 2025               0.01006 0.0838 144.0   0.120
    ##  Control October 2024 - Sod October 2024      -0.27811 0.1066  13.6  -2.610
    ##  Control October 2024 - Control March 2025     0.40689 0.0838 144.0   4.858
    ##  Control October 2024 - Sod March 2025        -0.40336 0.1066  13.6  -3.786
    ##  Sod October 2024 - Control March 2025         0.68499 0.1066  13.6   6.429
    ##  Sod October 2024 - Sod March 2025            -0.12525 0.0838 144.0  -1.495
    ##  Control March 2025 - Sod March 2025          -0.81025 0.1066  13.6  -7.604
    ##  p.value
    ##   0.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   <.0001
    ##   0.0442
    ##   <.0001
    ##   1.0000
    ##   0.0176
    ##   0.0358
    ##   0.0001
    ##   0.9999
    ##   0.0004
    ##   0.9785
    ##   <.0001
    ##   1.0000
    ##   0.0277
    ##   0.7402
    ##   0.0001
    ##   1.0000
    ##   0.2316
    ##   0.0001
    ##   0.0327
    ##   0.0004
    ##   0.8088
    ##   0.0001
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
mod3_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
mod3_cld$.group <- trimws(mod3_cld$.group)
```

Last step is to plot the modeled means + SEs with the CLD letters.

``` r
mod3_ests <- as.data.frame(mod3_cld)

## calculate positioning of error bars (mean +/- SE)
mod3_ests$ymin <- mod3_ests$emmean - mod3_ests$SE
mod3_ests$ymax <- mod3_ests$emmean + mod3_ests$SE

#### Plot ####

ggplot() +
  geom_jitter(data = OnSod_dat, 
             aes(x = Plot_treatment, y = total_BSC_asin, color = Plot_treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = mod3_ests, 
             aes(x = Plot_treatment, y = emmean), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = mod3_ests,
                aes(x = Plot_treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = mod3_ests,
            aes(x = Plot_treatment, label = .group, y = ymax), 
            vjust = -0.6, 
            size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  ylab("Arcsine Square Root of Total Biocrust Cover") +
  xlab(NULL) +
  labs(
    title = "Total Biocrust Cover On-Sod and On-Control",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12)
  ) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Plot%20estimated%20marginal%20means%20and%20statistical%20differences%20for%20total%20biocrust%20onSod%20or%20Control-1.png)<!-- -->

Difficulties with this: hard to interpret the transformed data. If we
want to back-transform:

``` r
#### Create Color palette ####

Total_onSod_colors <- c("#a6611a", "#018571")

## create object describing what we did in the model 
rg <- ref_grid(mod3, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

emm_bt <- emmeans(rg, ~ Plot_treatment*Season, type = "response")

pairs(emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.80505 0.1066  13.6  -7.556
    ##  Control December 2023 - Control March 2024   -1.19019 0.0838 144.0 -14.210
    ##  Control December 2023 - Sod March 2024       -1.22742 0.1066  13.6 -11.520
    ##  Control December 2023 - Control October 2024 -0.81399 0.0838 144.0  -9.719
    ##  Control December 2023 - Sod October 2024     -1.09210 0.1066  13.6 -10.250
    ##  Control December 2023 - Control March 2025   -0.40711 0.0838 144.0  -4.861
    ##  Control December 2023 - Sod March 2025       -1.21735 0.1066  13.6 -11.425
    ##  Sod December 2023 - Control March 2024       -0.38514 0.1066  13.6  -3.615
    ##  Sod December 2023 - Sod March 2024           -0.42237 0.0838 144.0  -5.043
    ##  Sod December 2023 - Control October 2024     -0.00894 0.1066  13.6  -0.084
    ##  Sod December 2023 - Sod October 2024         -0.28705 0.0838 144.0  -3.427
    ##  Sod December 2023 - Control March 2025        0.39794 0.1066  13.6   3.735
    ##  Sod December 2023 - Sod March 2025           -0.41231 0.0838 144.0  -4.923
    ##  Control March 2024 - Sod March 2024          -0.03722 0.1066  13.6  -0.349
    ##  Control March 2024 - Control October 2024     0.37620 0.0838 144.0   4.492
    ##  Control March 2024 - Sod October 2024         0.09809 0.1066  13.6   0.921
    ##  Control March 2024 - Control March 2025       0.78308 0.0838 144.0   9.350
    ##  Control March 2024 - Sod March 2025          -0.02716 0.1066  13.6  -0.255
    ##  Sod March 2024 - Control October 2024         0.41342 0.1066  13.6   3.880
    ##  Sod March 2024 - Sod October 2024             0.13531 0.0838 144.0   1.616
    ##  Sod March 2024 - Control March 2025           0.82031 0.1066  13.6   7.699
    ##  Sod March 2024 - Sod March 2025               0.01006 0.0838 144.0   0.120
    ##  Control October 2024 - Sod October 2024      -0.27811 0.1066  13.6  -2.610
    ##  Control October 2024 - Control March 2025     0.40689 0.0838 144.0   4.858
    ##  Control October 2024 - Sod March 2025        -0.40336 0.1066  13.6  -3.786
    ##  Sod October 2024 - Control March 2025         0.68499 0.1066  13.6   6.429
    ##  Sod October 2024 - Sod March 2025            -0.12525 0.0838 144.0  -1.495
    ##  Control March 2025 - Sod March 2025          -0.81025 0.1066  13.6  -7.604
    ##  p.value
    ##   0.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   <.0001
    ##   0.0442
    ##   <.0001
    ##   1.0000
    ##   0.0176
    ##   0.0358
    ##   0.0001
    ##   0.9999
    ##   0.0004
    ##   0.9785
    ##   <.0001
    ##   1.0000
    ##   0.0277
    ##   0.7402
    ##   0.0001
    ##   1.0000
    ##   0.2316
    ##   0.0001
    ##   0.0327
    ##   0.0004
    ##   0.8088
    ##   0.0001
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

cld_mod3_bt <- cld(emm_bt, Letters = letters)
cld_mod3_bt$.group <- trimws(cld_mod3_bt$.group)

plot_mod3_bt <- as.data.frame(cld_mod3_bt)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

plot_mod3_bt$ymin <- plot_mod3_bt$response - plot_mod3_bt$SE
plot_mod3_bt$ymax <- plot_mod3_bt$response + plot_mod3_bt$SE

ggplot() +
  ylim(-0.1, 1.05) +
  geom_jitter(data = OnSod_dat, 
             aes(x = Plot_treatment, y = total_BSC_prop, color = Plot_treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = plot_mod3_bt, 
             aes(x = Plot_treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = plot_mod3_bt,
                aes(x = Plot_treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = plot_mod3_bt,
            aes(x = Plot_treatment, label = .group, y = ymax), 
            vjust = -0.6, 
            size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = Total_onSod_colors) +
  ylab("Total Biocrust Cover") +
  xlab(NULL) +
  labs(
    title = "Total Biocrust Cover On-Sod and On-Control (Model estimated mean & SE; raw data points",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12)
  ) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Calculate%20back-transformed%20Emmeans%20and%20plot%20with%20original%20perc%20cover%20data-1.png)<!-- -->

Above graph is significantly more interpretable.

If we just want raw data with means and SEs, but keeping the letters
derived from the model, here’s that:

``` r
tot.BSC_onSOd_sum <- OnSod_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(total_BSC_cover), SD = sd(total_BSC_cover)) %>%
  mutate(SE = SD/sqrt(20))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
tot.BSC_onSOd_sum <- tot.BSC_onSOd_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

tot.BSC_onSOd_sum <- tot.BSC_onSOd_sum %>%
  left_join(
    plot_mod3_bt %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

str(tot.BSC_onSOd_sum$.group)
```

    ##  chr [1:8] "a" "e" "cd" "b" "c" "e" "de" "e"

``` r
#### Plot of Raw Data with Means and SEs (Raw superimposed) ####

total_on <- ggplot() +
  ylim(-1, 105) +
  geom_point(data = tot.BSC_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tot.BSC_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = total_BSC_cover, color = Plot_treatment),
              width = 0.2,
              alpha = 0.5) +
 geom_text(data = tot.BSC_onSOd_sum,
          inherit.aes = FALSE,
          x = tot.BSC_onSOd_sum$Plot_treatment,
          y = tot.BSC_onSOd_sum$ymax,
          label = tot.BSC_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = Total_onSod_colors) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Total Biocrust Cover in On-Sod and On-Control Subplots",
    color = NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) 

total_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Plot%20raw%20data%20with%20Mean%20and%20SE%20of%20Raw%20Data-1.png)<!-- -->

# 05. Linear Mixed Model for Late-Successional Biocrust OnSod/Control

``` r
#### Build LM for LSBC ~ Plot_treatment*Season + (1|Block/Plot) ####

LS.mod1 <- lmer(LSBC_cover ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(LS.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: LSBC_cover ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 1289.4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4394 -0.4794 -0.1434  0.3106  3.5120 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  27.6516  5.2585 
    ##  Block      (Intercept)   0.1984  0.4454 
    ##  Residual               228.1984 15.1062 
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            3.3782     4.1207  30.7507   0.820
    ## Plot_treatmentSod                     43.1762     5.8207  15.8555   7.418
    ## SeasonMarch 2024                       9.7101     4.7770 144.0000   2.033
    ## SeasonOctober 2024                     0.8112     4.7770 144.0000   0.170
    ## SeasonMarch 2025                       4.4707     4.7770 144.0000   0.936
    ## Plot_treatmentSod:SeasonMarch 2024    -1.9480     6.7557 144.0000  -0.288
    ## Plot_treatmentSod:SeasonOctober 2024 -26.6909     6.7557 144.0000  -3.951
    ## Plot_treatmentSod:SeasonMarch 2025    40.2073     6.7557 144.0000   5.952
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.418625    
    ## Plot_treatmentSod                    1.54e-06 ***
    ## SeasonMarch 2024                     0.043924 *  
    ## SeasonOctober 2024                   0.865392    
    ## SeasonMarch 2025                     0.350898    
    ## Plot_treatmentSod:SeasonMarch 2024   0.773492    
    ## Plot_treatmentSod:SeasonOctober 2024 0.000122 ***
    ## Plot_treatmentSod:SeasonMarch 2025   1.93e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.706                                               
    ## SsnMrch2024 -0.580  0.410                                        
    ## SsnOctb2024 -0.580  0.410  0.500                                 
    ## SsnMrch2025 -0.580  0.410  0.500  0.500                          
    ## Pl_S:SM2024  0.410 -0.580 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.410 -0.580 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.410 -0.580 -0.354 -0.354 -0.707  0.500      0.500

``` r
AIC(LS.mod1) ## 1311.378
```

    ## [1] 1311.378

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(LS.mod1) ## football-shaped residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(LS.mod1))
qqline(resid(LS.mod1), col = "red") ## Issues at the tails 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-2.png)<!-- -->

``` r
#### Square-Root Transformed Response ####

OnSod_dat <- OnSod_dat %>%
  mutate(sqrt_LSBC = sqrt(LSBC_cover))

hist(OnSod_dat$sqrt_LSBC)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-3.png)<!-- -->

``` r
LS.mod2 <- lmer(sqrt_LSBC ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
## throws a singularity error --> probably means we've lost any variance in one of the random effects 

summary(LS.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt_LSBC ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 626.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.9493 -0.5339 -0.1314  0.3252  3.1390 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev. 
    ##  Plot:Block (Intercept) 5.172e-01 7.192e-01
    ##  Block      (Intercept) 2.269e-14 1.506e-07
    ##  Residual               2.864e+00 1.692e+00
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.99608    0.49666  24.29909   2.006
    ## Plot_treatmentSod                      5.71616    0.70238  24.29909   8.138
    ## SeasonMarch 2024                       1.73268    0.53520 144.00000   3.237
    ## SeasonOctober 2024                     0.06526    0.53520 144.00000   0.122
    ## SeasonMarch 2025                       0.43804    0.53520 144.00000   0.818
    ## Plot_treatmentSod:SeasonMarch 2024    -1.34320    0.75689 144.00000  -1.775
    ## Plot_treatmentSod:SeasonOctober 2024  -2.49009    0.75689 144.00000  -3.290
    ## Plot_treatmentSod:SeasonMarch 2025     2.37398    0.75689 144.00000   3.136
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.05616 .  
    ## Plot_treatmentSod                    2.12e-08 ***
    ## SeasonMarch 2024                      0.00150 ** 
    ## SeasonOctober 2024                    0.90313    
    ## SeasonMarch 2025                      0.41444    
    ## Plot_treatmentSod:SeasonMarch 2024    0.07807 .  
    ## Plot_treatmentSod:SeasonOctober 2024  0.00126 ** 
    ## Plot_treatmentSod:SeasonMarch 2025    0.00207 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.539  0.381                                        
    ## SsnOctb2024 -0.539  0.381  0.500                                 
    ## SsnMrch2025 -0.539  0.381  0.500  0.500                          
    ## Pl_S:SM2024  0.381 -0.539 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.381 -0.539 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.381 -0.539 -0.354 -0.354 -0.707  0.500      0.500 
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
ranef(LS.mod2) ## <-- Some variance at the Plot level; variances at Block level are extremely tiny 
```

    ## $`Plot:Block`
    ##       (Intercept)
    ## 1:1  -0.545318874
    ## 2:1  -0.543869225
    ## 3:2  -0.773754729
    ## 4:2   0.586736546
    ## 5:3   0.214889676
    ## 6:3   0.307023036
    ## 7:4   0.005376451
    ## 8:4  -0.134289988
    ## 9:5  -0.261683798
    ## 10:5  1.144890908
    ## 
    ## $Block
    ##     (Intercept)
    ## 1 -4.779065e-14
    ## 2 -8.205856e-15
    ## 3  2.290013e-14
    ## 4 -5.656380e-15
    ## 5  3.875276e-14
    ## 
    ## with conditional variances for "Plot:Block" "Block"

``` r
## explore visually 

ggplot(OnSod_dat, aes(x = Plot, y = sqrt_LSBC, fill = Plot_treatment)) +
  geom_boxplot() +
  facet_wrap(~Block, ncol = 5)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-4.png)<!-- -->

``` r
## could try leaving out the Block effect per Barr (2013) and Pasch, Bolker, & Phelps (2013)

#### Square-Root with Block Removed ####

LS.mod3 <- lmer(sqrt_LSBC ~ Plot_treatment*Season + (1|Plot),
             data = OnSod_dat)

summary(LS.mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt_LSBC ~ Plot_treatment * Season + (1 | Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 626.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.9493 -0.5339 -0.1314  0.3252  3.1390 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Plot     (Intercept) 0.5172   0.7192  
    ##  Residual             2.8644   1.6925  
    ## Number of obs: 160, groups:  Plot, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.99608    0.49666  24.29910   2.006
    ## Plot_treatmentSod                      5.71616    0.70238  24.29910   8.138
    ## SeasonMarch 2024                       1.73268    0.53520 144.00000   3.237
    ## SeasonOctober 2024                     0.06526    0.53520 144.00000   0.122
    ## SeasonMarch 2025                       0.43804    0.53520 144.00000   0.818
    ## Plot_treatmentSod:SeasonMarch 2024    -1.34320    0.75689 144.00000  -1.775
    ## Plot_treatmentSod:SeasonOctober 2024  -2.49009    0.75689 144.00000  -3.290
    ## Plot_treatmentSod:SeasonMarch 2025     2.37398    0.75689 144.00000   3.136
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.05616 .  
    ## Plot_treatmentSod                    2.12e-08 ***
    ## SeasonMarch 2024                      0.00150 ** 
    ## SeasonOctober 2024                    0.90313    
    ## SeasonMarch 2025                      0.41444    
    ## Plot_treatmentSod:SeasonMarch 2024    0.07807 .  
    ## Plot_treatmentSod:SeasonOctober 2024  0.00126 ** 
    ## Plot_treatmentSod:SeasonMarch 2025    0.00207 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.539  0.381                                        
    ## SsnOctb2024 -0.539  0.381  0.500                                 
    ## SsnMrch2025 -0.539  0.381  0.500  0.500                          
    ## Pl_S:SM2024  0.381 -0.539 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.381 -0.539 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.381 -0.539 -0.354 -0.354 -0.707  0.500      0.500

``` r
ranef(LS.mod3) ## looks better
```

    ## $Plot
    ##    (Intercept)
    ## 1  -0.54531883
    ## 2  -0.54386918
    ## 3  -0.77375467
    ## 4   0.58673650
    ## 5   0.21488966
    ## 6   0.30702301
    ## 7   0.00537645
    ## 8  -0.13428998
    ## 9  -0.26168378
    ## 10  1.14489081
    ## 
    ## with conditional variances for "Plot"

``` r
## post-hoc diagnostics 

plot(LS.mod3) ## looks better -- less obvious structure to the residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-5.png)<!-- -->

``` r
qqnorm(resid(LS.mod3))
qqline(resid(LS.mod3), col = "orange") ## still problematic at the tails 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-6.png)<!-- -->

``` r
#### ArcSine Square-Root Transformed response ####

OnSod_dat <- OnSod_dat %>%
  mutate(LSBC_prop = LSBC_cover/100) %>%
  mutate(asin_LSBC = asin(sqrt(LSBC_prop)))

hist(OnSod_dat$asin_LSBC)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-7.png)<!-- -->

``` r
LS.mod4 <- lmer(asin_LSBC ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
## got another singularity error 

summary(LS.mod4)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_LSBC ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: -4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.9860 -0.4877 -0.1900  0.6148  3.0954 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.007523 0.08673 
    ##  Block      (Intercept) 0.000000 0.00000 
    ##  Residual               0.045498 0.21330 
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                        Estimate Std. Error         df t value
    ## (Intercept)                            0.102717   0.061477  25.620918   1.671
    ## Plot_treatmentSod                      0.649986   0.086942  25.620918   7.476
    ## SeasonMarch 2024                       0.186579   0.067452 144.000002   2.766
    ## SeasonOctober 2024                     0.007456   0.067452 144.000002   0.111
    ## SeasonMarch 2025                       0.050672   0.067452 144.000002   0.751
    ## Plot_treatmentSod:SeasonMarch 2024    -0.115701   0.095392 144.000002  -1.213
    ## Plot_treatmentSod:SeasonOctober 2024  -0.309286   0.095392 144.000002  -3.242
    ## Plot_treatmentSod:SeasonMarch 2025     0.569875   0.095392 144.000002   5.974
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.10693    
    ## Plot_treatmentSod                    6.75e-08 ***
    ## SeasonMarch 2024                      0.00642 ** 
    ## SeasonOctober 2024                    0.91214    
    ## SeasonMarch 2025                      0.45375    
    ## Plot_treatmentSod:SeasonMarch 2024    0.22715    
    ## Plot_treatmentSod:SeasonOctober 2024  0.00147 ** 
    ## Plot_treatmentSod:SeasonMarch 2025   1.73e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.549  0.388                                        
    ## SsnOctb2024 -0.549  0.388  0.500                                 
    ## SsnMrch2025 -0.549  0.388  0.500  0.500                          
    ## Pl_S:SM2024  0.388 -0.549 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.388 -0.549 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.388 -0.549 -0.354 -0.354 -0.707  0.500      0.500 
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(LS.mod4) ## 17.98
```

    ## [1] 17.97898

``` r
ranef(LS.mod4) ## block estimated at exactly zero 
```

    ## $`Plot:Block`
    ##      (Intercept)
    ## 1:1  -0.09487374
    ## 2:1  -0.05865716
    ## 3:2  -0.08081655
    ## 4:2   0.06915397
    ## 5:3   0.04797803
    ## 6:3   0.03830462
    ## 7:4   0.01963351
    ## 8:4  -0.01608985
    ## 9:5  -0.04189177
    ## 10:5  0.11725893
    ## 
    ## $Block
    ##   (Intercept)
    ## 1           0
    ## 2           0
    ## 3           0
    ## 4           0
    ## 5           0
    ## 
    ## with conditional variances for "Plot:Block" "Block"

``` r
## look at post-hocs anyway? 

plot(LS.mod4) ## looks better -- less obvious structure to the residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-8.png)<!-- -->

``` r
qqnorm(resid(LS.mod4))
qqline(resid(LS.mod4), col = "green") ## still some deviation at tails but its the best of the bunch 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-9.png)<!-- -->

``` r
#### ArcSine with Block Removed ####

LS.mod5 <- lmer(asin_LSBC ~ Plot_treatment*Season + (1|Plot),
             data = OnSod_dat)

summary(LS.mod5)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_LSBC ~ Plot_treatment * Season + (1 | Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: -4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.9860 -0.4877 -0.1900  0.6148  3.0954 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Plot     (Intercept) 0.007523 0.08673 
    ##  Residual             0.045498 0.21330 
    ## Number of obs: 160, groups:  Plot, 10
    ## 
    ## Fixed effects:
    ##                                        Estimate Std. Error         df t value
    ## (Intercept)                            0.102717   0.061477  25.620925   1.671
    ## Plot_treatmentSod                      0.649986   0.086942  25.620925   7.476
    ## SeasonMarch 2024                       0.186579   0.067452 144.000001   2.766
    ## SeasonOctober 2024                     0.007456   0.067452 144.000001   0.111
    ## SeasonMarch 2025                       0.050672   0.067452 144.000001   0.751
    ## Plot_treatmentSod:SeasonMarch 2024    -0.115701   0.095392 144.000001  -1.213
    ## Plot_treatmentSod:SeasonOctober 2024  -0.309286   0.095392 144.000001  -3.242
    ## Plot_treatmentSod:SeasonMarch 2025     0.569875   0.095392 144.000001   5.974
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.10693    
    ## Plot_treatmentSod                    6.75e-08 ***
    ## SeasonMarch 2024                      0.00642 ** 
    ## SeasonOctober 2024                    0.91214    
    ## SeasonMarch 2025                      0.45375    
    ## Plot_treatmentSod:SeasonMarch 2024    0.22715    
    ## Plot_treatmentSod:SeasonOctober 2024  0.00147 ** 
    ## Plot_treatmentSod:SeasonMarch 2025   1.73e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.549  0.388                                        
    ## SsnOctb2024 -0.549  0.388  0.500                                 
    ## SsnMrch2025 -0.549  0.388  0.500  0.500                          
    ## Pl_S:SM2024  0.388 -0.549 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.388 -0.549 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.388 -0.549 -0.354 -0.354 -0.707  0.500      0.500

``` r
AIC(LS.mod5) ## 15.98
```

    ## [1] 15.97898

``` r
ranef(LS.mod5) ## non-zero effects
```

    ## $Plot
    ##    (Intercept)
    ## 1  -0.09487374
    ## 2  -0.05865715
    ## 3  -0.08081654
    ## 4   0.06915397
    ## 5   0.04797803
    ## 6   0.03830462
    ## 7   0.01963351
    ## 8  -0.01608985
    ## 9  -0.04189177
    ## 10  0.11725893
    ## 
    ## with conditional variances for "Plot"

``` r
## post-hocs

plot(LS.mod5) ## looks better -- less obvious structure to the residuals 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-10.png)<!-- -->

``` r
qqnorm(resid(LS.mod5))
qqline(resid(LS.mod5), col = "blue") ## exactly the same as mod 4
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20LSBC%20OnSod-11.png)<!-- -->

``` r
#### Make sure it's not a data structure issue ####

str(OnSod_dat$Block) ## <- factor with 5 levels
```

    ##  Factor w/ 5 levels "1","2","3","4",..: 5 5 5 5 4 4 4 4 4 4 ...

``` r
str(OnSod_dat$Plot) ## <- factor with 10 levels 
```

    ##  Factor w/ 10 levels "1","2","3","4",..: 9 9 9 9 8 8 8 8 7 7 ...

Issues in the above:

1.  ArcSine Sqrt performs the best of these models
2.  If we include Block, the model achieves a singlular fit –\> still
    runs, but essentially we’re estimating a random parameter with zero
    variance. Pasch, Bolker, & Phelps (2013) have successfully published
    studies where random effects were included because their variance
    was estimated at exactly zero (as above). Barr (2013) states that
    for nested models, random effects for the highest order factor of
    within-unit combinations, which I think in our case is Plot. We
    could also keep Block/Plot in –\> doesn’t effect estimates at all,
    as far as I can tell.

AIC is exactly two points lower with the Block effect removed; for now
keep it in for plotting purposes.

``` r
anova(LS.mod4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        5.1668  5.1668     1     8 113.559 5.270e-06 ***
    ## Season                5.0289  1.6763     3   144  36.843 < 2.2e-16 ***
    ## Plot_treatment:Season 4.2855  1.4285     3   144  31.397 1.122e-15 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(LS.mod4, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December 2023 - March 2024     -0.129 0.0477 144  -2.699  0.0386
    ##  December 2023 - October 2024    0.147 0.0477 144   3.086  0.0129
    ##  December 2023 - March 2025     -0.336 0.0477 144  -7.036  <.0001
    ##  March 2024 - October 2024       0.276 0.0477 144   5.785  <.0001
    ##  March 2024 - March 2025        -0.207 0.0477 144  -4.337  0.0002
    ##  October 2024 - March 2025      -0.483 0.0477 144 -10.122  <.0001
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE df lower.CL upper.CL .group
    ##  October 2024   0.281 0.0435 13    0.187    0.374  a    
    ##  December 2023  0.428 0.0435 13    0.334    0.522   b   
    ##  March 2024     0.556 0.0435 13    0.463    0.650    c  
    ##  March 2025     0.763 0.0435 13    0.669    0.857     d 
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 4 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
#### estimate marginal means for treatment*season interaction ####

emm_combo <- emmeans(LS.mod4, ~ Plot_treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                     estimate     SE  df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.64999 0.0869  13  -7.476
    ##  Control December 2023 - Control March 2024   -0.18658 0.0675 144  -2.766
    ##  Control December 2023 - Sod March 2024       -0.72086 0.0869  13  -8.291
    ##  Control December 2023 - Control October 2024 -0.00746 0.0675 144  -0.111
    ##  Control December 2023 - Sod October 2024     -0.34816 0.0869  13  -4.004
    ##  Control December 2023 - Control March 2025   -0.05067 0.0675 144  -0.751
    ##  Control December 2023 - Sod March 2025       -1.27053 0.0869  13 -14.614
    ##  Sod December 2023 - Control March 2024        0.46341 0.0869  13   5.330
    ##  Sod December 2023 - Sod March 2024           -0.07088 0.0675 144  -1.051
    ##  Sod December 2023 - Control October 2024      0.64253 0.0869  13   7.390
    ##  Sod December 2023 - Sod October 2024          0.30183 0.0675 144   4.475
    ##  Sod December 2023 - Control March 2025        0.59931 0.0869  13   6.893
    ##  Sod December 2023 - Sod March 2025           -0.62055 0.0675 144  -9.200
    ##  Control March 2024 - Sod March 2024          -0.53429 0.0869  13  -6.145
    ##  Control March 2024 - Control October 2024     0.17912 0.0675 144   2.656
    ##  Control March 2024 - Sod October 2024        -0.16158 0.0869  13  -1.858
    ##  Control March 2024 - Control March 2025       0.13591 0.0675 144   2.015
    ##  Control March 2024 - Sod March 2025          -1.08395 0.0869  13 -12.468
    ##  Sod March 2024 - Control October 2024         0.71341 0.0869  13   8.206
    ##  Sod March 2024 - Sod October 2024             0.37271 0.0675 144   5.525
    ##  Sod March 2024 - Control March 2025           0.67019 0.0869  13   7.708
    ##  Sod March 2024 - Sod March 2025              -0.54967 0.0675 144  -8.149
    ##  Control October 2024 - Sod October 2024      -0.34070 0.0869  13  -3.919
    ##  Control October 2024 - Control March 2025    -0.04322 0.0675 144  -0.641
    ##  Control October 2024 - Sod March 2025        -1.26308 0.0869  13 -14.528
    ##  Sod October 2024 - Control March 2025         0.29748 0.0869  13   3.422
    ##  Sod October 2024 - Sod March 2025            -0.92238 0.0675 144 -13.674
    ##  Control March 2025 - Sod March 2025          -1.21986 0.0869  13 -14.031
    ##  p.value
    ##   0.0001
    ##   0.1120
    ##   <.0001
    ##   1.0000
    ##   0.0236
    ##   0.9952
    ##   <.0001
    ##   0.0025
    ##   0.9655
    ##   0.0001
    ##   0.0004
    ##   0.0002
    ##   <.0001
    ##   0.0007
    ##   0.1452
    ##   0.5968
    ##   0.4756
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   <.0001
    ##   0.0274
    ##   0.9982
    ##   <.0001
    ##   0.0641
    ##   <.0001
    ##   <.0001
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
LS.mod4_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
LS.mod4_cld$.group <- trimws(LS.mod4_cld$.group)
```

We also want to back-transform these estimates so we can have them on
the original scale.

``` r
## create object describing what we did in the model 
LS.OS.rg <- ref_grid(LS.mod4, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LS.mod4_emm_bt <- emmeans(LS.OS.rg, ~ Plot_treatment*Season, type = "response")

pairs(LS.mod4_emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE  df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.64999 0.0869  13  -7.476
    ##  Control December 2023 - Control March 2024   -0.18658 0.0675 144  -2.766
    ##  Control December 2023 - Sod March 2024       -0.72086 0.0869  13  -8.291
    ##  Control December 2023 - Control October 2024 -0.00746 0.0675 144  -0.111
    ##  Control December 2023 - Sod October 2024     -0.34816 0.0869  13  -4.004
    ##  Control December 2023 - Control March 2025   -0.05067 0.0675 144  -0.751
    ##  Control December 2023 - Sod March 2025       -1.27053 0.0869  13 -14.614
    ##  Sod December 2023 - Control March 2024        0.46341 0.0869  13   5.330
    ##  Sod December 2023 - Sod March 2024           -0.07088 0.0675 144  -1.051
    ##  Sod December 2023 - Control October 2024      0.64253 0.0869  13   7.390
    ##  Sod December 2023 - Sod October 2024          0.30183 0.0675 144   4.475
    ##  Sod December 2023 - Control March 2025        0.59931 0.0869  13   6.893
    ##  Sod December 2023 - Sod March 2025           -0.62055 0.0675 144  -9.200
    ##  Control March 2024 - Sod March 2024          -0.53429 0.0869  13  -6.145
    ##  Control March 2024 - Control October 2024     0.17912 0.0675 144   2.656
    ##  Control March 2024 - Sod October 2024        -0.16158 0.0869  13  -1.858
    ##  Control March 2024 - Control March 2025       0.13591 0.0675 144   2.015
    ##  Control March 2024 - Sod March 2025          -1.08395 0.0869  13 -12.468
    ##  Sod March 2024 - Control October 2024         0.71341 0.0869  13   8.206
    ##  Sod March 2024 - Sod October 2024             0.37271 0.0675 144   5.525
    ##  Sod March 2024 - Control March 2025           0.67019 0.0869  13   7.708
    ##  Sod March 2024 - Sod March 2025              -0.54967 0.0675 144  -8.149
    ##  Control October 2024 - Sod October 2024      -0.34070 0.0869  13  -3.919
    ##  Control October 2024 - Control March 2025    -0.04322 0.0675 144  -0.641
    ##  Control October 2024 - Sod March 2025        -1.26308 0.0869  13 -14.528
    ##  Sod October 2024 - Control March 2025         0.29748 0.0869  13   3.422
    ##  Sod October 2024 - Sod March 2025            -0.92238 0.0675 144 -13.674
    ##  Control March 2025 - Sod March 2025          -1.21986 0.0869  13 -14.031
    ##  p.value
    ##   0.0001
    ##   0.1120
    ##   <.0001
    ##   1.0000
    ##   0.0236
    ##   0.9952
    ##   <.0001
    ##   0.0025
    ##   0.9655
    ##   0.0001
    ##   0.0004
    ##   0.0002
    ##   <.0001
    ##   0.0007
    ##   0.1452
    ##   0.5968
    ##   0.4756
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   <.0001
    ##   0.0274
    ##   0.9982
    ##   <.0001
    ##   0.0641
    ##   <.0001
    ##   <.0001
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

LS.mod4_bt.cld <- cld(LS.mod4_emm_bt, Letters = letters)
LS.mod4_bt.cld$.group <- trimws(LS.mod4_bt.cld$.group)

LS.mod4_bt.cld <- as.data.frame(LS.mod4_bt.cld)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

LS.mod4_bt.cld$ymin <- LS.mod4_bt.cld$response - LS.mod4_bt.cld$SE
LS.mod4_bt.cld$ymax <- LS.mod4_bt.cld$response + LS.mod4_bt.cld$SE

#### Develop Color Palette ####

LSBC_OnSod_colors <- c("#d01c8b", "#4dac26")

ggplot() +
  ylim(-.01, 1.05) +
  geom_jitter(data = OnSod_dat, 
             aes(x = Plot_treatment, y = LSBC_prop, color = Plot_treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = LS.mod4_bt.cld, 
             aes(x = Plot_treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = LS.mod4_bt.cld,
                aes(x = Plot_treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = LS.mod4_bt.cld,
            aes(x = Plot_treatment, label = .group, y = ymax), 
            vjust = -0.6, 
            size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = LSBC_OnSod_colors) +
  ylab("Late-Successional Biocrust Cover") +
  xlab(NULL) +
  labs(
    title = "Late-Successional Biocrust Cover On-Sod and On-Control (model estimates + raw data)",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12)
  ) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/plot%20backtransformed%20LS%20on-sod%20data-1.png)<!-- -->

Or, we could do raw data summaries with the cld letters superimposed.

``` r
LSBC_onSOd_sum <- OnSod_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(LSBC_cover), SD = sd(LSBC_cover)) %>%
  mutate(SE = SD/sqrt(20))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
LSBC_onSOd_sum <- LSBC_onSOd_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

LSBC_onSOd_sum <- LSBC_onSOd_sum %>%
  left_join(
    LS.mod4_bt.cld %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

#### Plot of Raw Data with Means and SEs (Raw superimposed) ####

LS_on <- ggplot() +
  ylim(-1, 105) +
  geom_point(data = LSBC_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LSBC_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = LSBC_cover, color = Plot_treatment),
              width = 0.2,
              alpha = 0.5) +
 geom_text(data = LSBC_onSOd_sum,
          inherit.aes = FALSE,
          x = LSBC_onSOd_sum$Plot_treatment,
          y = LSBC_onSOd_sum$ymax,
          label = LSBC_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = LSBC_OnSod_colors) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Late-Successional Biocrust Cover in On-Sod and On-Control Subplots",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) 

LS_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LSBC%20On-sod%20Raw%20data%20and%20summaries%20with%20cld%20letters%20imported-1.png)<!-- -->

# 06. LMM for Total BSC Between-Sod/Controls

``` r
#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

btw.mod1 <- lmer(total_BSC_cover ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.mod1) ## <-- once again, ran. effect at the Block level is effectively zero 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_cover ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 988.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.1930 -0.5215  0.1074  0.5305  2.4556 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  91.83    9.583  
    ##  Block      (Intercept)   0.00    0.000  
    ##  Residual               294.38   17.157  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                         Estimate Std. Error      df t value
    ## (Intercept)                                9.146      6.164  20.683   1.484
    ## Subplot_TreatmentSod                       5.033      8.717  20.683   0.577
    ## SeasonMarch 2024                          83.122      6.265 104.000  13.268
    ## SeasonOctober 2024                        60.215      6.265 104.000   9.611
    ## SeasonMarch 2025                          25.330      6.265 104.000   4.043
    ## Subplot_TreatmentSod:SeasonMarch 2024     -7.924      8.860 104.000  -0.894
    ## Subplot_TreatmentSod:SeasonOctober 2024   11.830      8.860 104.000   1.335
    ## Subplot_TreatmentSod:SeasonMarch 2025    -11.271      8.860 104.000  -1.272
    ##                                         Pr(>|t|)    
    ## (Intercept)                             0.152919    
    ## Subplot_TreatmentSod                    0.569937    
    ## SeasonMarch 2024                         < 2e-16 ***
    ## SeasonOctober 2024                      4.97e-16 ***
    ## SeasonMarch 2025                        0.000101 ***
    ## Subplot_TreatmentSod:SeasonMarch 2024   0.373178    
    ## Subplot_TreatmentSod:SeasonOctober 2024 0.184737    
    ## Subplot_TreatmentSod:SeasonMarch 2025   0.206154    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.707                                                 
    ## SsnMrch2024 -0.508  0.359                                          
    ## SsnOctb2024 -0.508  0.359  0.500                                   
    ## SsnMrch2025 -0.508  0.359  0.500  0.500                            
    ## S_TS:SM2024  0.359 -0.508 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.359 -0.508 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.359 -0.508 -0.354 -0.354 -0.707  0.500       0.500  
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
ranef(btw.mod1)
```

    ## $`Plot:Block`
    ##      (Intercept)
    ## 1:1   -14.294627
    ## 2:1     7.601558
    ## 3:2   -14.577649
    ## 4:2     1.225709
    ## 5:3     7.583064
    ## 6:3     0.756604
    ## 7:4     1.522102
    ## 8:4     1.081799
    ## 9:5     3.963753
    ## 10:5    5.137688
    ## 
    ## $Block
    ##   (Intercept)
    ## 1           0
    ## 2           0
    ## 3           0
    ## 4           0
    ## 5           0
    ## 
    ## with conditional variances for "Plot:Block" "Block"

``` r
AIC(btw.mod1) ## 1010.666
```

    ## [1] 1010.666

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(btw.mod1) ## slight football shape  
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(btw.mod1))
qqline(resid(btw.mod1), col = "hotpink") ## poor fit at the tails but actually not terrible 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-2.png)<!-- -->

``` r
#### Remove Block? ####

btw.mod2 <- lmer(total_BSC_cover ~ Subplot_Treatment*Season + (1|Plot),
             data = Between_dat)

summary(btw.mod2) ## <-- singularity is fixed but results otherwise the same
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_cover ~ Subplot_Treatment * Season + (1 | Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 988.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.1930 -0.5215  0.1074  0.5305  2.4556 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Plot     (Intercept)  91.84    9.583  
    ##  Residual             294.38   17.157  
    ## Number of obs: 120, groups:  Plot, 10
    ## 
    ## Fixed effects:
    ##                                         Estimate Std. Error      df t value
    ## (Intercept)                                9.146      6.164  20.682   1.484
    ## Subplot_TreatmentSod                       5.033      8.717  20.682   0.577
    ## SeasonMarch 2024                          83.122      6.265 104.000  13.268
    ## SeasonOctober 2024                        60.215      6.265 104.000   9.611
    ## SeasonMarch 2025                          25.330      6.265 104.000   4.043
    ## Subplot_TreatmentSod:SeasonMarch 2024     -7.924      8.860 104.000  -0.894
    ## Subplot_TreatmentSod:SeasonOctober 2024   11.830      8.860 104.000   1.335
    ## Subplot_TreatmentSod:SeasonMarch 2025    -11.271      8.860 104.000  -1.272
    ##                                         Pr(>|t|)    
    ## (Intercept)                             0.152921    
    ## Subplot_TreatmentSod                    0.569939    
    ## SeasonMarch 2024                         < 2e-16 ***
    ## SeasonOctober 2024                      4.97e-16 ***
    ## SeasonMarch 2025                        0.000101 ***
    ## Subplot_TreatmentSod:SeasonMarch 2024   0.373178    
    ## Subplot_TreatmentSod:SeasonOctober 2024 0.184737    
    ## Subplot_TreatmentSod:SeasonMarch 2025   0.206154    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.707                                                 
    ## SsnMrch2024 -0.508  0.359                                          
    ## SsnOctb2024 -0.508  0.359  0.500                                   
    ## SsnMrch2025 -0.508  0.359  0.500  0.500                            
    ## S_TS:SM2024  0.359 -0.508 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.359 -0.508 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.359 -0.508 -0.354 -0.354 -0.707  0.500       0.500

``` r
ranef(btw.mod2) ## Plot has a pretty significant effect 
```

    ## $Plot
    ##    (Intercept)
    ## 1  -14.2946922
    ## 2    7.6015928
    ## 3  -14.5777158
    ## 4    1.2257148
    ## 5    7.5830982
    ## 6    0.7566075
    ## 7    1.5221085
    ## 8    1.0818042
    ## 9    3.9637707
    ## 10   5.1377114
    ## 
    ## with conditional variances for "Plot"

``` r
AIC(btw.mod2) ## 1008.67 <- basically exactly two points lower. 
```

    ## [1] 1008.666

``` r
## post-hoc diagnostics

plot(btw.mod2) ## basically identical 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-3.png)<!-- -->

``` r
#### Sqrt transformation ####

btw.mod3 <- lmer(sqrt(total_BSC_cover) ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
# singularity warning

summary(btw.mod3) ## same problem as before --> block variance is basically zero
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(total_BSC_cover) ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 489.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.5948 -0.3907  0.1251  0.5147  2.1182 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.6154   0.7845  
    ##  Block      (Intercept) 0.0000   0.0000  
    ##  Residual               3.5142   1.8746  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                         Estimate Std. Error       df t value
    ## (Intercept)                               2.3533     0.5978  28.8824   3.937
    ## Subplot_TreatmentSod                      0.4932     0.8454  28.8824   0.583
    ## SeasonMarch 2024                          7.2404     0.6845 103.9999  10.577
    ## SeasonOctober 2024                        5.4618     0.6845 103.9999   7.979
    ## SeasonMarch 2025                          3.1247     0.6845 103.9999   4.565
    ## Subplot_TreatmentSod:SeasonMarch 2024    -0.7069     0.9680 103.9999  -0.730
    ## Subplot_TreatmentSod:SeasonOctober 2024   0.9388     0.9680 103.9999   0.970
    ## Subplot_TreatmentSod:SeasonMarch 2025    -1.1929     0.9680 103.9999  -1.232
    ##                                         Pr(>|t|)    
    ## (Intercept)                             0.000478 ***
    ## Subplot_TreatmentSod                    0.564141    
    ## SeasonMarch 2024                         < 2e-16 ***
    ## SeasonOctober 2024                      2.04e-12 ***
    ## SeasonMarch 2025                        1.37e-05 ***
    ## Subplot_TreatmentSod:SeasonMarch 2024   0.466863    
    ## Subplot_TreatmentSod:SeasonOctober 2024 0.334395    
    ## Subplot_TreatmentSod:SeasonMarch 2025   0.220616    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.707                                                 
    ## SsnMrch2024 -0.573  0.405                                          
    ## SsnOctb2024 -0.573  0.405  0.500                                   
    ## SsnMrch2025 -0.573  0.405  0.500  0.500                            
    ## S_TS:SM2024  0.405 -0.573 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.405 -0.573 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.405 -0.573 -0.354 -0.354 -0.707  0.500       0.500  
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(btw.mod3) ## 511.32
```

    ## [1] 511.3233

``` r
## post-hoc 

plot(btw.mod3) ## tighter cluster near the top end
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-4.png)<!-- -->

``` r
qqnorm(resid(btw.mod3))
qqline(resid(btw.mod3), col = "purple") ## qq actually looks worse to me 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-5.png)<!-- -->

``` r
#### Try Arcsine square-root ####

Between_dat <- Between_dat %>%
  mutate(total_BSC_prop = total_BSC_cover/100) %>%
  mutate(total_BSC_asin = asin(sqrt(total_BSC_prop)))

btw.mod4 <- lmer(total_BSC_asin ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.mod4) ## block again estimated at 0 variance
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_asin ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 51.8
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -3.15762 -0.45005  0.01083  0.70000  2.03116 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.01856  0.1362  
    ##  Block      (Intercept) 0.00000  0.0000  
    ##  Residual               0.06913  0.2629  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                          Estimate Std. Error        df t value
    ## (Intercept)                               0.24259    0.09121  22.53575   2.660
    ## Subplot_TreatmentSod                      0.05771    0.12900  22.53575   0.447
    ## SeasonMarch 2024                          1.12691    0.09601 104.00002  11.738
    ## SeasonOctober 2024                        0.78552    0.09601 104.00002   8.182
    ## SeasonMarch 2025                          0.36016    0.09601 104.00002   3.751
    ## Subplot_TreatmentSod:SeasonMarch 2024    -0.07838    0.13577 104.00002  -0.577
    ## Subplot_TreatmentSod:SeasonOctober 2024   0.18436    0.13577 104.00002   1.358
    ## Subplot_TreatmentSod:SeasonMarch 2025    -0.14562    0.13577 104.00002  -1.073
    ##                                         Pr(>|t|)    
    ## (Intercept)                              0.01414 *  
    ## Subplot_TreatmentSod                     0.65889    
    ## SeasonMarch 2024                         < 2e-16 ***
    ## SeasonOctober 2024                      7.36e-13 ***
    ## SeasonMarch 2025                         0.00029 ***
    ## Subplot_TreatmentSod:SeasonMarch 2024    0.56499    
    ## Subplot_TreatmentSod:SeasonOctober 2024  0.17746    
    ## Subplot_TreatmentSod:SeasonMarch 2025    0.28596    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.707                                                 
    ## SsnMrch2024 -0.526  0.372                                          
    ## SsnOctb2024 -0.526  0.372  0.500                                   
    ## SsnMrch2025 -0.526  0.372  0.500  0.500                            
    ## S_TS:SM2024  0.372 -0.526 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.372 -0.526 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.372 -0.526 -0.354 -0.354 -0.707  0.500       0.500  
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(btw.mod4) ## 73.79
```

    ## [1] 73.78634

``` r
## post-hoc analyses

plot(btw.mod4) ## resids look better
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-6.png)<!-- -->

``` r
qqnorm(resid(btw.mod4))
qqline(resid(btw.mod4), col = "blue") ## still issues at the bottom, but the top edge is better aligned 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-7.png)<!-- -->

``` r
#### Remove Block Effect from Asin Model ####

btw.mod5 <- lmer(total_BSC_asin ~ Subplot_Treatment*Season + (1|Plot),
             data = Between_dat)

summary(btw.mod5) ## block again estimated at 0 variance
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_BSC_asin ~ Subplot_Treatment * Season + (1 | Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 51.8
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -3.15762 -0.45005  0.01083  0.70000  2.03116 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Plot     (Intercept) 0.01856  0.1362  
    ##  Residual             0.06913  0.2629  
    ## Number of obs: 120, groups:  Plot, 10
    ## 
    ## Fixed effects:
    ##                                          Estimate Std. Error        df t value
    ## (Intercept)                               0.24259    0.09121  22.53593   2.660
    ## Subplot_TreatmentSod                      0.05771    0.12900  22.53593   0.447
    ## SeasonMarch 2024                          1.12691    0.09601 104.00000  11.738
    ## SeasonOctober 2024                        0.78552    0.09601 104.00000   8.182
    ## SeasonMarch 2025                          0.36016    0.09601 104.00000   3.751
    ## Subplot_TreatmentSod:SeasonMarch 2024    -0.07838    0.13577 104.00000  -0.577
    ## Subplot_TreatmentSod:SeasonOctober 2024   0.18436    0.13577 104.00000   1.358
    ## Subplot_TreatmentSod:SeasonMarch 2025    -0.14562    0.13577 104.00000  -1.073
    ##                                         Pr(>|t|)    
    ## (Intercept)                              0.01414 *  
    ## Subplot_TreatmentSod                     0.65889    
    ## SeasonMarch 2024                         < 2e-16 ***
    ## SeasonOctober 2024                      7.36e-13 ***
    ## SeasonMarch 2025                         0.00029 ***
    ## Subplot_TreatmentSod:SeasonMarch 2024    0.56499    
    ## Subplot_TreatmentSod:SeasonOctober 2024  0.17746    
    ## Subplot_TreatmentSod:SeasonMarch 2025    0.28596    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.707                                                 
    ## SsnMrch2024 -0.526  0.372                                          
    ## SsnOctb2024 -0.526  0.372  0.500                                   
    ## SsnMrch2025 -0.526  0.372  0.500  0.500                            
    ## S_TS:SM2024  0.372 -0.526 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.372 -0.526 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.372 -0.526 -0.354 -0.354 -0.707  0.500       0.500

``` r
AIC(btw.mod5) ## 71.79 
```

    ## [1] 71.78634

``` r
plot(btw.mod5) ## exactly the same 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-8.png)<!-- -->

``` r
qqnorm(resid(btw.mod5))
qqline(resid(btw.mod5), col = "turquoise") ## exactly the same 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between%20plots-9.png)<!-- -->

``` r
#### Check that block problem isn't a data structure issue ####

str(Between_dat$Block) ## <- factor with 5 levels 
```

    ##  Factor w/ 5 levels "1","2","3","4",..: 5 5 5 4 4 4 4 4 4 2 ...

``` r
str(Between_dat$Plot) ## factor with 10 levels 
```

    ##  Factor w/ 10 levels "1","2","3","4",..: 9 9 9 8 8 8 7 7 7 4 ...

I think the arcsine model is the best of this bunch as well. For now
proceeding with the Block **included**.

``` r
anova(btw.mod4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF DenDF  F value  Pr(>F)    
    ## Subplot_Treatment         0.0162  0.0162     1     8   0.2348 0.64094    
    ## Season                   23.0196  7.6732     3   104 111.0001 < 2e-16 ***
    ## Subplot_Treatment:Season  0.4571  0.1524     3   104   2.2040 0.09203 .  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(btw.mod4, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December 2023 - March 2024     -1.088 0.0679 104 -16.023  <.0001
    ##  December 2023 - October 2024   -0.878 0.0679 104 -12.929  <.0001
    ##  December 2023 - March 2025     -0.287 0.0679 104  -4.233  0.0003
    ##  March 2024 - October 2024       0.210 0.0679 104   3.094  0.0133
    ##  March 2024 - March 2025         0.800 0.0679 104  11.790  <.0001
    ##  October 2024 - March 2025       0.590 0.0679 104   8.696  <.0001
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE   df lower.CL upper.CL .group
    ##  December 2023  0.271 0.0645 11.5    0.130    0.413  a    
    ##  March 2025     0.559 0.0645 11.5    0.418    0.700   b   
    ##  October 2024   1.149 0.0645 11.5    1.008    1.290    c  
    ##  March 2024     1.359 0.0645 11.5    1.218    1.500     d 
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 4 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
#### estimate marginal means for treatment*season interaction ####

emm_combo <- emmeans(btw.mod4, ~ Subplot_Treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                     estimate    SE    df t.ratio
    ##  Control December 2023 - Sod December 2023     -0.0577 0.129  11.5  -0.447
    ##  Control December 2023 - Control March 2024    -1.1269 0.096 104.0 -11.738
    ##  Control December 2023 - Sod March 2024        -1.1062 0.129  11.5  -8.576
    ##  Control December 2023 - Control October 2024  -0.7855 0.096 104.0  -8.182
    ##  Control December 2023 - Sod October 2024      -1.0276 0.129  11.5  -7.966
    ##  Control December 2023 - Control March 2025    -0.3602 0.096 104.0  -3.751
    ##  Control December 2023 - Sod March 2025        -0.2722 0.129  11.5  -2.111
    ##  Sod December 2023 - Control March 2024        -1.0692 0.129  11.5  -8.289
    ##  Sod December 2023 - Sod March 2024            -1.0485 0.096 104.0 -10.922
    ##  Sod December 2023 - Control October 2024      -0.7278 0.129  11.5  -5.642
    ##  Sod December 2023 - Sod October 2024          -0.9699 0.096 104.0 -10.102
    ##  Sod December 2023 - Control March 2025        -0.3025 0.129  11.5  -2.345
    ##  Sod December 2023 - Sod March 2025            -0.2145 0.096 104.0  -2.235
    ##  Control March 2024 - Sod March 2024            0.0207 0.129  11.5   0.160
    ##  Control March 2024 - Control October 2024      0.3414 0.096 104.0   3.556
    ##  Control March 2024 - Sod October 2024          0.0993 0.129  11.5   0.770
    ##  Control March 2024 - Control March 2025        0.7668 0.096 104.0   7.987
    ##  Control March 2024 - Sod March 2025            0.8547 0.129  11.5   6.626
    ##  Sod March 2024 - Control October 2024          0.3207 0.129  11.5   2.486
    ##  Sod March 2024 - Sod October 2024              0.0787 0.096 104.0   0.819
    ##  Sod March 2024 - Control March 2025            0.7461 0.129  11.5   5.784
    ##  Sod March 2024 - Sod March 2025                0.8340 0.096 104.0   8.687
    ##  Control October 2024 - Sod October 2024       -0.2421 0.129  11.5  -1.877
    ##  Control October 2024 - Control March 2025      0.4254 0.096 104.0   4.431
    ##  Control October 2024 - Sod March 2025          0.5133 0.129  11.5   3.979
    ##  Sod October 2024 - Control March 2025          0.6674 0.129  11.5   5.174
    ##  Sod October 2024 - Sod March 2025              0.7553 0.096 104.0   7.868
    ##  Control March 2025 - Sod March 2025            0.0879 0.129  11.5   0.682
    ##  p.value
    ##   0.9997
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   0.0068
    ##   0.4607
    ##   0.0001
    ##   <.0001
    ##   0.0022
    ##   <.0001
    ##   0.3474
    ##   0.3401
    ##   1.0000
    ##   0.0128
    ##   0.9917
    ##   <.0001
    ##   0.0006
    ##   0.2886
    ##   0.9917
    ##   0.0018
    ##   <.0001
    ##   0.5887
    ##   0.0006
    ##   0.0295
    ##   0.0045
    ##   <.0001
    ##   0.9960
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
btw.mod4_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
btw.mod4_cld$.group <- trimws(btw.mod4_cld$.group)
```

Back-transform estimates to the original scale

``` r
## create object describing what we did in the model 
btw.rg <- ref_grid(btw.mod4, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

btw.mod4_emm_bt <- emmeans(btw.rg, ~ Subplot_Treatment*Season, type = "response")

pairs(btw.mod4_emm_bt, type = "tukey")
```

    ##  contrast                                     estimate    SE    df t.ratio
    ##  Control December 2023 - Sod December 2023     -0.0577 0.129  11.5  -0.447
    ##  Control December 2023 - Control March 2024    -1.1269 0.096 104.0 -11.738
    ##  Control December 2023 - Sod March 2024        -1.1062 0.129  11.5  -8.576
    ##  Control December 2023 - Control October 2024  -0.7855 0.096 104.0  -8.182
    ##  Control December 2023 - Sod October 2024      -1.0276 0.129  11.5  -7.966
    ##  Control December 2023 - Control March 2025    -0.3602 0.096 104.0  -3.751
    ##  Control December 2023 - Sod March 2025        -0.2722 0.129  11.5  -2.111
    ##  Sod December 2023 - Control March 2024        -1.0692 0.129  11.5  -8.289
    ##  Sod December 2023 - Sod March 2024            -1.0485 0.096 104.0 -10.922
    ##  Sod December 2023 - Control October 2024      -0.7278 0.129  11.5  -5.642
    ##  Sod December 2023 - Sod October 2024          -0.9699 0.096 104.0 -10.102
    ##  Sod December 2023 - Control March 2025        -0.3025 0.129  11.5  -2.345
    ##  Sod December 2023 - Sod March 2025            -0.2145 0.096 104.0  -2.235
    ##  Control March 2024 - Sod March 2024            0.0207 0.129  11.5   0.160
    ##  Control March 2024 - Control October 2024      0.3414 0.096 104.0   3.556
    ##  Control March 2024 - Sod October 2024          0.0993 0.129  11.5   0.770
    ##  Control March 2024 - Control March 2025        0.7668 0.096 104.0   7.987
    ##  Control March 2024 - Sod March 2025            0.8547 0.129  11.5   6.626
    ##  Sod March 2024 - Control October 2024          0.3207 0.129  11.5   2.486
    ##  Sod March 2024 - Sod October 2024              0.0787 0.096 104.0   0.819
    ##  Sod March 2024 - Control March 2025            0.7461 0.129  11.5   5.784
    ##  Sod March 2024 - Sod March 2025                0.8340 0.096 104.0   8.687
    ##  Control October 2024 - Sod October 2024       -0.2421 0.129  11.5  -1.877
    ##  Control October 2024 - Control March 2025      0.4254 0.096 104.0   4.431
    ##  Control October 2024 - Sod March 2025          0.5133 0.129  11.5   3.979
    ##  Sod October 2024 - Control March 2025          0.6674 0.129  11.5   5.174
    ##  Sod October 2024 - Sod March 2025              0.7553 0.096 104.0   7.868
    ##  Control March 2025 - Sod March 2025            0.0879 0.129  11.5   0.682
    ##  p.value
    ##   0.9997
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0001
    ##   0.0068
    ##   0.4607
    ##   0.0001
    ##   <.0001
    ##   0.0022
    ##   <.0001
    ##   0.3474
    ##   0.3401
    ##   1.0000
    ##   0.0128
    ##   0.9917
    ##   <.0001
    ##   0.0006
    ##   0.2886
    ##   0.9917
    ##   0.0018
    ##   <.0001
    ##   0.5887
    ##   0.0006
    ##   0.0295
    ##   0.0045
    ##   <.0001
    ##   0.9960
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

btw.mod4_bt.cld <- cld(btw.mod4_emm_bt, Letters = letters)
btw.mod4_bt.cld$.group <- trimws(btw.mod4_bt.cld$.group)

btw.mod4_bt.cld <- as.data.frame(btw.mod4_bt.cld)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

btw.mod4_bt.cld$ymin <- btw.mod4_bt.cld$response - btw.mod4_bt.cld$SE
btw.mod4_bt.cld$ymax <- btw.mod4_bt.cld$response + btw.mod4_bt.cld$SE

#### Develop Color Palette ####

total_btw_colors <- c("#e66101", "#5e3c99")

ggplot() +
  ylim(-.01, 1.05) +
  geom_jitter(data = Between_dat, 
             aes(x = Subplot_Treatment, y = total_BSC_prop, color = Subplot_Treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = btw.mod4_bt.cld, 
             aes(x = Subplot_Treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = btw.mod4_bt.cld,
                aes(x = Subplot_Treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = btw.mod4_bt.cld,
            aes(x = Subplot_Treatment, label = .group, y = ymax), 
            vjust = -0.6, 
            size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = total_btw_colors) +
  ylab("Total Biocrust Cover") +
  xlab(NULL) +
  labs(
    title = "Total Biocrust Cover Between Sods/Controls (model estimates + raw data)",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12)
  ) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Back-transform%20Total%20BSC%20between%20plots%20and%20graph%20with%20original%20perc%20cover%20data-1.png)<!-- -->

Now just do raw data plus mean & SE. NOTE THAT n = 15 for
between-sod/control plots (3 subplots per tx, 5 reps)

``` r
total_btw_sum <- Between_dat %>%
  group_by(Subplot_Treatment, Season) %>%
  summarise(Mean = mean(total_BSC_cover), SD = sd(total_BSC_cover)) %>%
  mutate(SE = SD/sqrt(15))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Subplot_Treatment and Season.
    ## ℹ Output is grouped by Subplot_Treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Subplot_Treatment, Season))` for per-operation
    ##   grouping (`?dplyr::dplyr_by`) instead.

``` r
total_btw_sum <- total_btw_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

total_btw_sum <- total_btw_sum %>%
  left_join(
    btw.mod4_bt.cld %>% 
      dplyr::select(Subplot_Treatment, Season, .group),
    by = c("Subplot_Treatment", "Season")
  )

#### Plot of Raw Data with Means and SEs (Raw superimposed) ####

Total_btw <- ggplot() +
  ylim(-1, 105) +
  geom_point(data = total_btw_sum,
           aes(x = Subplot_Treatment, y = Mean, color = Subplot_Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = total_btw_sum,
                aes(x = Subplot_Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  geom_jitter(data = Between_dat,
              aes(x = Subplot_Treatment, y = total_BSC_cover, color = Subplot_Treatment),
              width = 0.2,
              alpha = 0.5) +
 geom_text(data = total_btw_sum,
          inherit.aes = FALSE,
          x = total_btw_sum$Subplot_Treatment,
          y = total_btw_sum$ymax,
          label = total_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = total_btw_colors) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Total Biocrust Cover in Between-Sod and Between-Control Subplots",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) 

Total_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Total%20BSC%20between%20Raw%20data%20and%20summaries%20with%20cld%20letters%20imported-1.png)<!-- -->

# 07. LMM for LSBC Between Sods/Controls

``` r
#### Build LM for Total BSC ~ Subplot_Treatment*Season + (1|Block/Plot) ####

LS.btw.mod1 <- lmer(LSBC_cover ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(LS.btw.mod1) 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: LSBC_cover ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 871
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.0683 -0.5141 -0.0889  0.3130  4.3447 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  35.02    5.917  
    ##  Block      (Intercept)   3.87    1.967  
    ##  Residual               101.83   10.091  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                         Estimate Std. Error       df t value
    ## (Intercept)                               2.3094     3.8165  18.3778   0.605
    ## Subplot_TreatmentSod                      3.3511     5.2520   9.9197   0.638
    ## SeasonMarch 2024                         10.3815     3.6847 104.0000   2.817
    ## SeasonOctober 2024                        1.3679     3.6847 104.0000   0.371
    ## SeasonMarch 2025                          0.4201     3.6847 104.0000   0.114
    ## Subplot_TreatmentSod:SeasonMarch 2024     5.0363     5.2110 104.0000   0.966
    ## Subplot_TreatmentSod:SeasonOctober 2024   2.0395     5.2110 104.0000   0.391
    ## Subplot_TreatmentSod:SeasonMarch 2025     4.1888     5.2110 104.0000   0.804
    ##                                         Pr(>|t|)   
    ## (Intercept)                              0.55251   
    ## Subplot_TreatmentSod                     0.53788   
    ## SeasonMarch 2024                         0.00579 **
    ## SeasonOctober 2024                       0.71122   
    ## SeasonMarch 2025                         0.90944   
    ## Subplot_TreatmentSod:SeasonMarch 2024    0.33605   
    ## Subplot_TreatmentSod:SeasonOctober 2024  0.69631   
    ## Subplot_TreatmentSod:SeasonMarch 2025    0.42332   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.688                                                 
    ## SsnMrch2024 -0.483  0.351                                          
    ## SsnOctb2024 -0.483  0.351  0.500                                   
    ## SsnMrch2025 -0.483  0.351  0.500  0.500                            
    ## S_TS:SM2024  0.341 -0.496 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.341 -0.496 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.341 -0.496 -0.354 -0.354 -0.707  0.500       0.500

``` r
AIC(LS.btw.mod1) ## 839.05
```

    ## [1] 893.0464

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(LS.btw.mod1) ## definite funnel shape  
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(LS.btw.mod1))
qqline(resid(LS.btw.mod1), col = "hotpink") ## poor fit at the tails 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-2.png)<!-- -->

``` r
#### Try sqrt transformation ####

LS.btw.mod2 <- lmer(sqrt(LSBC_cover) ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(LS.btw.mod2) 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(LSBC_cover) ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 468.4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.2092 -0.5278 -0.1369  0.5950  2.2378 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.9353   0.9671  
    ##  Block      (Intercept) 0.0603   0.2456  
    ##  Residual               2.8075   1.6755  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                          Estimate Std. Error        df t value
    ## (Intercept)                               1.01560    0.62151  19.21276   1.634
    ## Subplot_TreatmentSod                      0.56873    0.86512  10.10367   0.657
    ## SeasonMarch 2024                          1.85801    0.61182 104.00000   3.037
    ## SeasonOctober 2024                        0.04824    0.61182 104.00000   0.079
    ## SeasonMarch 2025                         -0.30473    0.61182 104.00000  -0.498
    ## Subplot_TreatmentSod:SeasonMarch 2024     0.41428    0.86525 104.00000   0.479
    ## Subplot_TreatmentSod:SeasonOctober 2024   0.95486    0.86525 104.00000   1.104
    ## Subplot_TreatmentSod:SeasonMarch 2025     0.98860    0.86525 104.00000   1.143
    ##                                         Pr(>|t|)   
    ## (Intercept)                              0.11852   
    ## Subplot_TreatmentSod                     0.52561   
    ## SeasonMarch 2024                         0.00302 **
    ## SeasonOctober 2024                       0.93731   
    ## SeasonMarch 2025                         0.61949   
    ## Subplot_TreatmentSod:SeasonMarch 2024    0.63308   
    ## Subplot_TreatmentSod:SeasonOctober 2024  0.27233   
    ## Subplot_TreatmentSod:SeasonMarch 2025    0.25584   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.696                                                 
    ## SsnMrch2024 -0.492  0.354                                          
    ## SsnOctb2024 -0.492  0.354  0.500                                   
    ## SsnMrch2025 -0.492  0.354  0.500  0.500                            
    ## S_TS:SM2024  0.348 -0.500 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.348 -0.500 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.348 -0.500 -0.354 -0.354 -0.707  0.500       0.500

``` r
AIC(LS.btw.mod2) ## 490.39
```

    ## [1] 490.3861

``` r
## post-hocs

plot(LS.btw.mod2) ## funky shape persists
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-3.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(LS.btw.mod2))
qqline(resid(LS.btw.mod2), col = "turquoise") ## looks significantly better
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-4.png)<!-- -->

``` r
#### Try arcsine sqrt for consistency with other models ####

Between_dat <- Between_dat %>%
  mutate(LSBC_prop = LSBC_cover/100) %>%
  mutate(LSBC_asin = asin(sqrt(LSBC_prop)))

## run model 
LS.btw.mod3 <- lmer(LSBC_asin ~ Subplot_Treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(LS.btw.mod3) 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: LSBC_asin ~ Subplot_Treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: -32.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.1971 -0.5437 -0.1370  0.5522  2.7264 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev.
    ##  Plot:Block (Intercept) 0.0108746 0.10428 
    ##  Block      (Intercept) 0.0007239 0.02691 
    ##  Residual               0.0321442 0.17929 
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                           Estimate Std. Error         df
    ## (Intercept)                               0.102489   0.066803  19.027566
    ## Subplot_TreatmentSod                      0.060230   0.092929  10.014949
    ## SeasonMarch 2024                          0.197619   0.065467 104.000002
    ## SeasonOctober 2024                        0.006349   0.065467 104.000002
    ## SeasonMarch 2025                         -0.029408   0.065467 104.000002
    ## Subplot_TreatmentSod:SeasonMarch 2024     0.054860   0.092584 104.000002
    ## Subplot_TreatmentSod:SeasonOctober 2024   0.096413   0.092584 104.000002
    ## Subplot_TreatmentSod:SeasonMarch 2025     0.102711   0.092584 104.000002
    ##                                         t value Pr(>|t|)   
    ## (Intercept)                               1.534  0.14144   
    ## Subplot_TreatmentSod                      0.648  0.53148   
    ## SeasonMarch 2024                          3.019  0.00319 **
    ## SeasonOctober 2024                        0.097  0.92292   
    ## SeasonMarch 2025                         -0.449  0.65422   
    ## Subplot_TreatmentSod:SeasonMarch 2024     0.593  0.55477   
    ## Subplot_TreatmentSod:SeasonOctober 2024   1.041  0.30013   
    ## Subplot_TreatmentSod:SeasonMarch 2025     1.109  0.26982   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Sbp_TS SM2024 SO2024 SM2025 S_TS:SM2024 S_TS:SO2
    ## Sbplt_TrtmS -0.696                                                 
    ## SsnMrch2024 -0.490  0.352                                          
    ## SsnOctb2024 -0.490  0.352  0.500                                   
    ## SsnMrch2025 -0.490  0.352  0.500  0.500                            
    ## S_TS:SM2024  0.346 -0.498 -0.707 -0.354 -0.354                     
    ## S_TS:SO2024  0.346 -0.498 -0.354 -0.707 -0.354  0.500              
    ## S_TS:SM2025  0.346 -0.498 -0.354 -0.354 -0.707  0.500       0.500

``` r
AIC(LS.btw.mod3) ## -10.12
```

    ## [1] -10.11961

``` r
## post-hoc tests

plot(LS.btw.mod3) ## shape still odd
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-5.png)<!-- -->

``` r
qqnorm(resid(LS.btw.mod3))
qqline(resid(LS.btw.mod3), col = "purple")
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20for%20Total%20BSC%20in%20Between-Sod%20and%20Between-Control%20plots-6.png)<!-- -->

Hard to say actually which is the better fitting. Maybe for consistency
keep with the asin transformed model?

``` r
anova(LS.btw.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq  Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Subplot_Treatment        0.09077 0.090766     1     4  2.8237    0.1682    
    ## Season                   0.94115 0.313716     3   104  9.7596 9.919e-06 ***
    ## Subplot_Treatment:Season 0.05046 0.016819     3   104  0.5232    0.6672    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(LS.btw.mod3, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December 2023 - March 2024    -0.2250 0.0463 104  -4.862  <.0001
    ##  December 2023 - October 2024  -0.0546 0.0463 104  -1.179  0.6417
    ##  December 2023 - March 2025    -0.0219 0.0463 104  -0.474  0.9646
    ##  March 2024 - October 2024      0.1705 0.0463 104   3.683  0.0021
    ##  March 2024 - March 2025        0.2031 0.0463 104   4.387  0.0002
    ##  October 2024 - March 2025      0.0326 0.0463 104   0.704  0.8951
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean    SE   df lower.CL upper.CL .group
    ##  December 2023  0.133 0.048 9.33   0.0246    0.241  a    
    ##  March 2025     0.155 0.048 9.33   0.0466    0.263  a    
    ##  October 2024   0.187 0.048 9.33   0.0792    0.295  a    
    ##  March 2024     0.358 0.048 9.33   0.2497    0.466   b   
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 4 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
#### estimate marginal means for treatment*season interaction ####

emm_combo <- emmeans(LS.btw.mod3, ~ Subplot_Treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                     estimate     SE  df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.06023 0.0929  10  -0.648
    ##  Control December 2023 - Control March 2024   -0.19762 0.0655 104  -3.019
    ##  Control December 2023 - Sod March 2024       -0.31271 0.0929  10  -3.365
    ##  Control December 2023 - Control October 2024 -0.00635 0.0655 104  -0.097
    ##  Control December 2023 - Sod October 2024     -0.16299 0.0929  10  -1.754
    ##  Control December 2023 - Control March 2025    0.02941 0.0655 104   0.449
    ##  Control December 2023 - Sod March 2025       -0.13353 0.0929  10  -1.437
    ##  Sod December 2023 - Control March 2024       -0.13739 0.0929  10  -1.478
    ##  Sod December 2023 - Sod March 2024           -0.25248 0.0655 104  -3.857
    ##  Sod December 2023 - Control October 2024      0.05388 0.0929  10   0.580
    ##  Sod December 2023 - Sod October 2024         -0.10276 0.0655 104  -1.570
    ##  Sod December 2023 - Control March 2025        0.08964 0.0929  10   0.965
    ##  Sod December 2023 - Sod March 2025           -0.07330 0.0655 104  -1.120
    ##  Control March 2024 - Sod March 2024          -0.11509 0.0929  10  -1.238
    ##  Control March 2024 - Control October 2024     0.19127 0.0655 104   2.922
    ##  Control March 2024 - Sod October 2024         0.03463 0.0929  10   0.373
    ##  Control March 2024 - Control March 2025       0.22703 0.0655 104   3.468
    ##  Control March 2024 - Sod March 2025           0.06409 0.0929  10   0.690
    ##  Sod March 2024 - Control October 2024         0.30636 0.0929  10   3.297
    ##  Sod March 2024 - Sod October 2024             0.14972 0.0655 104   2.287
    ##  Sod March 2024 - Control March 2025           0.34212 0.0929  10   3.682
    ##  Sod March 2024 - Sod March 2025               0.17918 0.0655 104   2.737
    ##  Control October 2024 - Sod October 2024      -0.15664 0.0929  10  -1.686
    ##  Control October 2024 - Control March 2025     0.03576 0.0655 104   0.546
    ##  Control October 2024 - Sod March 2025        -0.12718 0.0929  10  -1.369
    ##  Sod October 2024 - Control March 2025         0.19240 0.0929  10   2.070
    ##  Sod October 2024 - Sod March 2025             0.02946 0.0655 104   0.450
    ##  Control March 2025 - Sod March 2025          -0.16294 0.0929  10  -1.753
    ##  p.value
    ##   0.9968
    ##   0.0611
    ##   0.0880
    ##   1.0000
    ##   0.6589
    ##   0.9998
    ##   0.8223
    ##   0.8029
    ##   0.0048
    ##   0.9984
    ##   0.7671
    ##   0.9701
    ##   0.9511
    ##   0.9021
    ##   0.0786
    ##   0.9999
    ##   0.0168
    ##   0.9954
    ##   0.0972
    ##   0.3108
    ##   0.0553
    ##   0.1233
    ##   0.6963
    ##   0.9994
    ##   0.8524
    ##   0.4872
    ##   0.9998
    ##   0.6592
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
LS.btw.mod3_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
LS.btw.mod3_cld$.group <- trimws(LS.btw.mod3_cld$.group)
```

Back-transform to the scale of the raw data.

``` r
## create object describing what we did in the model 
LS.btw.rg <- ref_grid(LS.btw.mod3, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LS.btw.mod3_emm_bt <- emmeans(LS.btw.rg, ~ Subplot_Treatment*Season, type = "response")

pairs(LS.btw.mod3_emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE  df t.ratio
    ##  Control December 2023 - Sod December 2023    -0.06023 0.0929  10  -0.648
    ##  Control December 2023 - Control March 2024   -0.19762 0.0655 104  -3.019
    ##  Control December 2023 - Sod March 2024       -0.31271 0.0929  10  -3.365
    ##  Control December 2023 - Control October 2024 -0.00635 0.0655 104  -0.097
    ##  Control December 2023 - Sod October 2024     -0.16299 0.0929  10  -1.754
    ##  Control December 2023 - Control March 2025    0.02941 0.0655 104   0.449
    ##  Control December 2023 - Sod March 2025       -0.13353 0.0929  10  -1.437
    ##  Sod December 2023 - Control March 2024       -0.13739 0.0929  10  -1.478
    ##  Sod December 2023 - Sod March 2024           -0.25248 0.0655 104  -3.857
    ##  Sod December 2023 - Control October 2024      0.05388 0.0929  10   0.580
    ##  Sod December 2023 - Sod October 2024         -0.10276 0.0655 104  -1.570
    ##  Sod December 2023 - Control March 2025        0.08964 0.0929  10   0.965
    ##  Sod December 2023 - Sod March 2025           -0.07330 0.0655 104  -1.120
    ##  Control March 2024 - Sod March 2024          -0.11509 0.0929  10  -1.238
    ##  Control March 2024 - Control October 2024     0.19127 0.0655 104   2.922
    ##  Control March 2024 - Sod October 2024         0.03463 0.0929  10   0.373
    ##  Control March 2024 - Control March 2025       0.22703 0.0655 104   3.468
    ##  Control March 2024 - Sod March 2025           0.06409 0.0929  10   0.690
    ##  Sod March 2024 - Control October 2024         0.30636 0.0929  10   3.297
    ##  Sod March 2024 - Sod October 2024             0.14972 0.0655 104   2.287
    ##  Sod March 2024 - Control March 2025           0.34212 0.0929  10   3.682
    ##  Sod March 2024 - Sod March 2025               0.17918 0.0655 104   2.737
    ##  Control October 2024 - Sod October 2024      -0.15664 0.0929  10  -1.686
    ##  Control October 2024 - Control March 2025     0.03576 0.0655 104   0.546
    ##  Control October 2024 - Sod March 2025        -0.12718 0.0929  10  -1.369
    ##  Sod October 2024 - Control March 2025         0.19240 0.0929  10   2.070
    ##  Sod October 2024 - Sod March 2025             0.02946 0.0655 104   0.450
    ##  Control March 2025 - Sod March 2025          -0.16294 0.0929  10  -1.753
    ##  p.value
    ##   0.9968
    ##   0.0611
    ##   0.0880
    ##   1.0000
    ##   0.6589
    ##   0.9998
    ##   0.8223
    ##   0.8029
    ##   0.0048
    ##   0.9984
    ##   0.7671
    ##   0.9701
    ##   0.9511
    ##   0.9021
    ##   0.0786
    ##   0.9999
    ##   0.0168
    ##   0.9954
    ##   0.0972
    ##   0.3108
    ##   0.0553
    ##   0.1233
    ##   0.6963
    ##   0.9994
    ##   0.8524
    ##   0.4872
    ##   0.9998
    ##   0.6592
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

LS.btw.mod3_bt.cld <- cld(LS.btw.mod3_emm_bt, Letters = letters)
LS.btw.mod3_bt.cld$.group <- trimws(LS.btw.mod3_bt.cld$.group)

LS.btw.mod3_bt.cld <- as.data.frame(LS.btw.mod3_bt.cld)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

LS.btw.mod3_bt.cld$ymin <- LS.btw.mod3_bt.cld$response - LS.btw.mod3_bt.cld$SE
LS.btw.mod3_bt.cld$ymax <- LS.btw.mod3_bt.cld$response + LS.btw.mod3_bt.cld$SE

#### Develop Color Palette ####

LSBC_btw_colors <- c("#ca0020", "#0571b0")

ggplot() +
  ylim(-.01, 1.05) +
  geom_jitter(data = Between_dat, 
             aes(x = Subplot_Treatment, y = LSBC_prop, color = Subplot_Treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = LS.btw.mod3_bt.cld, 
             aes(x = Subplot_Treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = LS.btw.mod3_bt.cld,
                aes(x = Subplot_Treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = LS.btw.mod3_bt.cld,
            aes(x = Subplot_Treatment, label = .group, y = ymax), 
            vjust = -0.6, 
            size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = LSBC_btw_colors) +
  ylab("Late-Successional Biocrust Cover") +
  xlab(NULL) +
  labs(
    title = "Late-Successional Biocrust Cover Between Sods/Controls (model estimates + raw data)",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Calculate%20back-transformed%20Emmeans%20and%20plot%20with%20original%20perc%20cover%20data%20for%20LSBC%20between%20plots-1.png)<!-- -->

Last on: raw means and SEs with raw data and cld imported

``` r
LS_btw_sum <- Between_dat %>%
  group_by(Subplot_Treatment, Season) %>%
  summarise(Mean = mean(LSBC_cover), SD = sd(LSBC_cover)) %>%
  mutate(SE = SD/sqrt(15))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Subplot_Treatment and Season.
    ## ℹ Output is grouped by Subplot_Treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Subplot_Treatment, Season))` for per-operation
    ##   grouping (`?dplyr::dplyr_by`) instead.

``` r
LS_btw_sum <- LS_btw_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

LS_btw_sum <- LS_btw_sum %>%
  left_join(
    LS.btw.mod3_bt.cld %>% 
      dplyr::select(Subplot_Treatment, Season, .group),
    by = c("Subplot_Treatment", "Season")
  )

#### Plot of Raw Data with Means and SEs (Raw superimposed) ####

LS_btw <- ggplot() +
  ylim(-1, 105) +
  geom_point(data = LS_btw_sum,
           aes(x = Subplot_Treatment, y = Mean, color = Subplot_Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LS_btw_sum,
                aes(x = Subplot_Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  geom_jitter(data = Between_dat,
              aes(x = Subplot_Treatment, y = LSBC_cover, color = Subplot_Treatment),
              width = 0.2,
              alpha = 0.5) +
 geom_text(data = LS_btw_sum,
          inherit.aes = FALSE,
          x = LS_btw_sum$Subplot_Treatment,
          y = LS_btw_sum$ymax,
          label = LS_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = LSBC_btw_colors) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Late-Successional Biocrust Cover in Between-Sod and Between-Control Subplots",
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) 

LS_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LSBC%20between%20plots%20raw%20data%20and%20summaries%20with%20cld%20letters%20imported-1.png)<!-- -->

# 08. Knit Together Total and LS plots for On-Sod and Between-Sod

``` r
combo_total <- plot_grid(
  total_on, 
  Total_btw,
  labels = c("A", "B"),  
  ncol = 1,
  align = "hv"
)

combo_total
```

<img src="Sod_Biocrust_Cover_Processing_files/figure-gfm/On and Between Total BSC-1.png" height="800px" />

``` r
combo_LS <- plot_grid(
  LS_on,       
  LS_btw,        
  labels = c("A", "B"),  
  ncol = 1,
  align = "hv"
)

combo_LS
```

<img src="Sod_Biocrust_Cover_Processing_files/figure-gfm/On & Between LSBC-1.png" height="800px" />

# 09 Plots for Publication

Plot for Publication

``` r
pub_palette_1 <- c(
  "Control" = "#a6611a",
  "Between_Control" = "#dfc27d",
  "Between_Sod" = "#80cdc1",
  "Sod" = "#018571"
)

pub_palette_2 <- c(
  "Control" = "#ca0020",
  "Between_Control" = "#f4a582",
  "Between_Sod" = "#92c5de",
  "Sod" = "#0571b0"
)

#### total-on plot ####

## adjust cld positions

tot.BSC_onSOd_sum <- tot.BSC_onSOd_sum %>%
  mutate(yletters = case_when(.group == "a" ~ 15,
                              .group == "b" ~ 48,
                              .group == "c" ~ 76,
                              .group == "cd" ~ 76,
                              .group == "de" ~ 92,
                              .group == "e" ~ 101))

total_on <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = total_BSC_cover, color = Plot_treatment),
              width = 0.2,
              height = 0,
              alpha = 0.5) +
  geom_point(data = tot.BSC_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tot.BSC_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = tot.BSC_onSOd_sum,
          inherit.aes = FALSE,
          x = tot.BSC_onSOd_sum$Plot_treatment,
          y = tot.BSC_onSOd_sum$yletters,
          label = tot.BSC_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_2) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

total_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/plots%20for%20pub-1.png)<!-- -->

``` r
#### total between ###

Total_btw <- ggplot() +
  ylim(-1, 105) +
    geom_jitter(data = Between_dat,
              aes(x = Subplot_Treatment, y = total_BSC_cover, color = Subplot_Treatment),
              width = 0.2,
              height = 0,
              alpha = 0.7) +
  geom_point(data = total_btw_sum,
           aes(x = Subplot_Treatment, y = Mean, color = Subplot_Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = total_btw_sum,
                aes(x = Subplot_Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = total_btw_sum,
          inherit.aes = FALSE,
          x = total_btw_sum$Subplot_Treatment,
          y = total_btw_sum$ymax,
          label = total_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_1) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
 theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

Total_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/plots%20for%20pub-2.png)<!-- -->

``` r
#### ls on ####

LS_on <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = LSBC_cover, color = Plot_treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = LSBC_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LSBC_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = LSBC_onSOd_sum,
          inherit.aes = FALSE,
          x = LSBC_onSOd_sum$Plot_treatment,
          y = LSBC_onSOd_sum$ymax,
          label = LSBC_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_2) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )  

LS_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/plots%20for%20pub-3.png)<!-- -->

``` r
#### ls between ####

LS_btw_sum <- LS_btw_sum %>%
  mutate(.group = str_remove_all(.group, "\\s+"))

LS_btw <- ggplot() +
  ylim(-1, 105) +
  geom_jitter(data = Between_dat,
              aes(x = Subplot_Treatment, y = LSBC_cover, color = Subplot_Treatment),
              width = 0.2,
              alpha = 0.7,
              height = 0) +
  geom_point(data = LS_btw_sum,
           aes(x = Subplot_Treatment, y = Mean, color = Subplot_Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LS_btw_sum,
                aes(x = Subplot_Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = LS_btw_sum,
          inherit.aes = FALSE,
          x = LS_btw_sum$Subplot_Treatment,
          y = LS_btw_sum$ymax,
          label = LS_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_1) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )   

LS_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/plots%20for%20pub-4.png)<!-- -->

Knit together into a 2 x 2 grid for publication:

``` r
all_plots <- plot_grid(
  LS_on,  
  LS_btw,
  total_on,
  Total_btw,
  labels = c("A", "B", "C", "D"),  
  ncol = 2,
  nrow = 2,
  align = "hv"
)

all_plots
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Final%20cowplot%202x2-1.png)<!-- -->

# 10. Final Data Checks – Why is cover so high on sods in Spring 2025?

Just want to check whether there’s a significant difference in any one
functional group or by a particular observer.

``` r
lsbc_df <- sod_data %>%
  dplyr::select(Season, Plot_treatment, Subplot_Treatment, Lichen, moss, cyano__dark)

metadat <- c("Season", "Plot_treatment", "Subplot_Treatment")

lsbc_long <- lsbc_df %>%
  pivot_longer(
    cols = -all_of(metadat),
    names_to = "LC_org",
    values_to = "count"
  )

ggplot(lsbc_long,
       aes(x = LC_org,
           y = count,
           fill = Subplot_Treatment)) +
  geom_bar(stat = "identity") +
  labs(x = "LC organism",
       y = "Count",
       fill = "Subplot Treatment") +
  facet_wrap(~Season, ncol = 4) +
  theme_light()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
#### It seems like cover *should* be highest in Spring 2024 based on this. Why isn't it? 

not_hab.df <- sod_data %>%
  dplyr::select(Season, Plot_treatment, Subplot_Treatment, jute, litter, all_of(not_hab))

NH_long <- not_hab.df %>%
  pivot_longer(
    cols = -all_of(metadat),
    names_to = "NH_org",
    values_to = "count"
  )

##

ggplot(NH_long,
       aes(x = NH_org,
           y = count,
           fill = Subplot_Treatment)) +
  geom_bar(stat = "identity") +
  labs(x = "'Not Habitat' Cover Type Type",
       y = "Count",
       fill = "Subplot Treatment") +
  facet_wrap(~Season, ncol = 4) +
  theme_light()
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/unnamed-chunk-4-2.png)<!-- -->

The issue is an increase in **gravel** in 2025. This is unlikely to be a
real phenomenon and more likely reflects observer biases.

# 11. Triage Cover Calculations

What if instead of subtracting ineligible habitat we did % cover out of
total observations?

``` r
#### Calculate perc cover out of total Hits ####

sod_data <- sod_data %>%
  mutate(bsc_cover_all = (Total_BSC/total___points)*100) %>%
  mutate(lsbc_cover_all = (Total_LSBC/total___points)*100)

#### See if that changes overall distribution ####

## LATE

sod_data %>%
  filter(Subplot_Treatment %in% c("Sod", "Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = lsbc_cover_all, fill = Subplot_Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 4)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/perc%20cover%20out%20of%20total%20hits-1.png)<!-- -->

``` r
hist(sod_data$lsbc_cover_all, breaks = 100) ## right-skewed
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/perc%20cover%20out%20of%20total%20hits-2.png)<!-- -->

``` r
## Total 

sod_data %>%
  filter(Subplot_Treatment %in% c("Sod", "Control")) %>%
  ggplot(aes(x = Subplot_Treatment, y = bsc_cover_all, fill = Subplot_Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 4) ## more reasonable
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/perc%20cover%20out%20of%20total%20hits-3.png)<!-- -->

``` r
hist(sod_data$bsc_cover_all, breaks = 100) ## right-skewed but not awful, just lots of 0s
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/perc%20cover%20out%20of%20total%20hits-4.png)<!-- -->

Re-calculate On and Between DFs

``` r
#### Filter Subplots into On-Sod/Control vs. Between-Sod/Control

OnSod_dat <- sod_data %>%
  filter(Subplot_ %in% subplot_on)

OnSod_dat <- OnSod_dat %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025")) 

Between_dat <- sod_data %>%
  filter(Subplot_ %in% subplots_between)

Between_dat <- Between_dat %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025"))

Between_dat <- Between_dat %>%
  mutate(Subplot_Treatment = fct_recode(Subplot_Treatment,
                                        "Control" = "Between_Control",
                                        "Sod" = "Between_Sod"))
```

# 12. LMM for Total Biocrust OnSod (Absolute)

``` r
#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

mod1 <- lmer(bsc_cover_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: bsc_cover_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 1314.2
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.4342 -0.5051  0.0665  0.5916  2.6343 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  17.14    4.140  
    ##  Block      (Intercept)  43.84    6.621  
    ##  Residual               264.91   16.276  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error      df t value
    ## (Intercept)                             6.677      5.044  16.041   1.324
    ## Plot_treatmentSod                      59.182      5.775  23.092  10.249
    ## SeasonMarch 2024                       56.481      5.147 144.000  10.974
    ## SeasonOctober 2024                     49.143      5.147 144.000   9.548
    ## SeasonMarch 2025                       16.523      5.147 144.000   3.210
    ## Plot_treatmentSod:SeasonMarch 2024    -46.392      7.279 144.000  -6.373
    ## Plot_treatmentSod:SeasonOctober 2024  -43.029      7.279 144.000  -5.911
    ## Plot_treatmentSod:SeasonMarch 2025    -41.298      7.279 144.000  -5.674
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.20413    
    ## Plot_treatmentSod                    4.60e-10 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                      0.00164 ** 
    ## Plot_treatmentSod:SeasonMarch 2024   2.35e-09 ***
    ## Plot_treatmentSod:SeasonOctober 2024 2.35e-08 ***
    ## Plot_treatmentSod:SeasonMarch 2025   7.42e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.572                                               
    ## SsnMrch2024 -0.510  0.446                                        
    ## SsnOctb2024 -0.510  0.446  0.500                                 
    ## SsnMrch2025 -0.510  0.446  0.500  0.500                          
    ## Pl_S:SM2024  0.361 -0.630 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.361 -0.630 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.361 -0.630 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(mod1) ## actually look okay, maybe a little funnel-shaped at higher values
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-1.png)<!-- -->

``` r
qqnorm(resid(mod1))
qqline(resid(mod1), col = "turquoise") ## falls off at tails a little @ low edge
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-2.png)<!-- -->

``` r
#### Try a sqrt transform ####

mod2 <- lmer(sqrt(bsc_cover_all) ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(bsc_cover_all) ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 576.9
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.4823 -0.4611  0.0650  0.5197  3.6440 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.3583   0.5986  
    ##  Block      (Intercept) 0.2955   0.5436  
    ##  Residual               2.0309   1.4251  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            1.8107     0.4820  15.3115   3.757
    ## Plot_treatmentSod                      6.2562     0.5886  12.5259  10.629
    ## SeasonMarch 2024                       6.0707     0.4507 143.9999  13.471
    ## SeasonOctober 2024                     5.2883     0.4507 143.9999  11.735
    ## SeasonMarch 2025                       2.5104     0.4507 143.9999   5.571
    ## Plot_treatmentSod:SeasonMarch 2024    -5.5976     0.6373 143.9999  -8.783
    ## Plot_treatmentSod:SeasonOctober 2024  -4.9367     0.6373 143.9999  -7.746
    ## Plot_treatmentSod:SeasonMarch 2025    -4.1932     0.6373 143.9999  -6.579
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.00184 ** 
    ## Plot_treatmentSod                    1.25e-07 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                     1.21e-07 ***
    ## Plot_treatmentSod:SeasonMarch 2024   4.28e-15 ***
    ## Plot_treatmentSod:SeasonOctober 2024 1.55e-12 ***
    ## Plot_treatmentSod:SeasonMarch 2025   8.16e-10 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.611                                               
    ## SsnMrch2024 -0.467  0.383                                        
    ## SsnOctb2024 -0.467  0.383  0.500                                 
    ## SsnMrch2025 -0.467  0.383  0.500  0.500                          
    ## Pl_S:SM2024  0.331 -0.541 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.331 -0.541 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.331 -0.541 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(mod2) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-3.png)<!-- -->

``` r
qqnorm(resid(mod2))
qqline(resid(mod2), col = "green") ## I think this might be worse
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-4.png)<!-- -->

``` r
#### Try asin(sqrt()) transform ####

OnSod_dat <- OnSod_dat %>%
  mutate(bsc_all_prop = bsc_cover_all/100) %>%
  mutate(asin_bsc_all = asin(sqrt(bsc_all_prop)))

mod3 <- lmer(asin_bsc_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_bsc_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: -12.5
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.3895 -0.5914  0.0286  0.5945  2.8671 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.003771 0.06140 
    ##  Block      (Intercept) 0.008361 0.09144 
    ##  Residual               0.042506 0.20617 
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.18728    0.06747  14.18395   2.776
    ## Plot_treatmentSod                      0.77875    0.07589  19.24874  10.262
    ## SeasonMarch 2024                       0.73955    0.06520 144.00000  11.343
    ## SeasonOctober 2024                     0.65037    0.06520 144.00000   9.975
    ## SeasonMarch 2025                       0.27327    0.06520 144.00000   4.192
    ## Plot_treatmentSod:SeasonMarch 2024    -0.60540    0.09220 144.00000  -6.566
    ## Plot_treatmentSod:SeasonOctober 2024  -0.58248    0.09220 144.00000  -6.317
    ## Plot_treatmentSod:SeasonMarch 2025    -0.54457    0.09220 144.00000  -5.906
    ##                                      Pr(>|t|)    
    ## (Intercept)                            0.0147 *  
    ## Plot_treatmentSod                    3.03e-09 ***
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                    < 2e-16 ***
    ## SeasonMarch 2025                     4.81e-05 ***
    ## Plot_treatmentSod:SeasonMarch 2024   8.75e-10 ***
    ## Plot_treatmentSod:SeasonOctober 2024 3.12e-09 ***
    ## Plot_treatmentSod:SeasonMarch 2025   2.41e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.562                                               
    ## SsnMrch2024 -0.483  0.430                                        
    ## SsnOctb2024 -0.483  0.430  0.500                                 
    ## SsnMrch2025 -0.483  0.430  0.500  0.500                          
    ## Pl_S:SM2024  0.342 -0.607 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.342 -0.607 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.342 -0.607 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(mod3) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-5.png)<!-- -->

``` r
qqnorm(resid(mod3))
qqline(resid(mod3), col = "blue") ## this seems like the best-fitting approach
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20Total%20OnSod%20Absolute%20Cover-6.png)<!-- -->

Use the asin(sqrt) transformed data.

``` r
anova(mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        1.9752 1.97518     1     4  46.468  0.002421 ** 
    ## Season                6.4410 2.14698     3   144  50.510 < 2.2e-16 ***
    ## Plot_treatment:Season 2.5201 0.84002     3   144  19.762 8.732e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## create object describing what we did in the model 
rg <- ref_grid(mod3, tran = "asin.sqrt")

## calculate treatment effects averaged over all seasons: 

emm_trt <- emmeans(rg, ~Plot_treatment, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(emm_trt, type = "tukey")
```

    ##  contrast      estimate     SE df t.ratio p.value
    ##  Control - Sod   -0.346 0.0507  4  -6.817  0.0024
    ## 
    ## Results are averaged over the levels of: Season 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

emm_bt <- emmeans(rg, ~ Plot_treatment*Season, type = "response")

pairs(emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December 2023 - Sod December 2023     -0.7788 0.0759  19.2 -10.262
    ##  Control December 2023 - Control March 2024    -0.7396 0.0652 144.0 -11.343
    ##  Control December 2023 - Sod March 2024        -0.9129 0.0759  19.2 -12.030
    ##  Control December 2023 - Control October 2024  -0.6504 0.0652 144.0  -9.975
    ##  Control December 2023 - Sod October 2024      -0.8466 0.0759  19.2 -11.156
    ##  Control December 2023 - Control March 2025    -0.2733 0.0652 144.0  -4.192
    ##  Control December 2023 - Sod March 2025        -0.5075 0.0759  19.2  -6.687
    ##  Sod December 2023 - Control March 2024         0.0392 0.0759  19.2   0.517
    ##  Sod December 2023 - Sod March 2024            -0.1342 0.0652 144.0  -2.058
    ##  Sod December 2023 - Control October 2024       0.1284 0.0759  19.2   1.692
    ##  Sod December 2023 - Sod October 2024          -0.0679 0.0652 144.0  -1.041
    ##  Sod December 2023 - Control March 2025         0.5055 0.0759  19.2   6.661
    ##  Sod December 2023 - Sod March 2025             0.2713 0.0652 144.0   4.161
    ##  Control March 2024 - Sod March 2024           -0.1733 0.0759  19.2  -2.284
    ##  Control March 2024 - Control October 2024      0.0892 0.0652 144.0   1.368
    ##  Control March 2024 - Sod October 2024         -0.1071 0.0759  19.2  -1.411
    ##  Control March 2024 - Control March 2025        0.4663 0.0652 144.0   7.152
    ##  Control March 2024 - Sod March 2025            0.2321 0.0759  19.2   3.059
    ##  Sod March 2024 - Control October 2024          0.2625 0.0759  19.2   3.460
    ##  Sod March 2024 - Sod October 2024              0.0663 0.0652 144.0   1.016
    ##  Sod March 2024 - Control March 2025            0.6396 0.0759  19.2   8.429
    ##  Sod March 2024 - Sod March 2025                0.4055 0.0652 144.0   6.219
    ##  Control October 2024 - Sod October 2024       -0.1963 0.0759  19.2  -2.586
    ##  Control October 2024 - Control March 2025      0.3771 0.0652 144.0   5.784
    ##  Control October 2024 - Sod March 2025          0.1429 0.0759  19.2   1.883
    ##  Sod October 2024 - Control March 2025          0.5734 0.0759  19.2   7.555
    ##  Sod October 2024 - Sod March 2025              0.3392 0.0652 144.0   5.202
    ##  Control March 2025 - Sod March 2025           -0.2342 0.0759  19.2  -3.086
    ##  p.value
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0012
    ##   <.0001
    ##   0.9994
    ##   0.4474
    ##   0.6922
    ##   0.9672
    ##   <.0001
    ##   0.0014
    ##   0.3498
    ##   0.8702
    ##   0.8416
    ##   <.0001
    ##   0.0947
    ##   0.0430
    ##   0.9713
    ##   <.0001
    ##   <.0001
    ##   0.2196
    ##   <.0001
    ##   0.5767
    ##   <.0001
    ##   <.0001
    ##   0.0899
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

cld_mod3_bt <- cld(emm_bt, Letters = letters)
cld_mod3_bt$.group <- trimws(cld_mod3_bt$.group)

plot_mod3_bt <- as.data.frame(cld_mod3_bt)
```

Calculate summary stats, import cld letters, and plot:

``` r
bsc_all_onSOd_sum <- OnSod_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(bsc_cover_all), SD = sd(bsc_cover_all)) %>%
  mutate(SE = SD/sqrt(20))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
bsc_all_onSOd_sum <- bsc_all_onSOd_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

bsc_all_onSOd_sum <- bsc_all_onSOd_sum %>%
  left_join(
    plot_mod3_bt %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

#### Plot with Letters ####

total_on <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = bsc_cover_all, color = Plot_treatment),
              width = 0.2,
              height = 0,
              alpha = 0.5) +
  geom_point(data = bsc_all_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = bsc_all_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = bsc_all_onSOd_sum,
          inherit.aes = FALSE,
          x = bsc_all_onSOd_sum$Plot_treatment,
          y = bsc_all_onSOd_sum$ymax,
          label = bsc_all_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_2) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

total_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Summary%20stats%20and%20plot%20for%20total%20bsc%20absolute%20cover-1.png)<!-- -->

# 13 LMM for total between (absolute cover)

``` r
#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

btw.mod1 <- lmer(bsc_cover_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(btw.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: bsc_cover_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 962.5
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.86149 -0.38411  0.06717  0.50409  2.42370 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  68.96    8.304  
    ##  Block      (Intercept)  23.73    4.871  
    ##  Residual               229.93   15.163  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error      df t value
    ## (Intercept)                             6.189      5.819  17.212   1.063
    ## Plot_treatmentSod                       2.628      7.632  10.745   0.344
    ## SeasonMarch 2024                       59.049      5.537 104.000  10.665
    ## SeasonOctober 2024                     48.834      5.537 104.000   8.820
    ## SeasonMarch 2025                       15.945      5.537 104.000   2.880
    ## Plot_treatmentSod:SeasonMarch 2024     -7.532      7.830 104.000  -0.962
    ## Plot_treatmentSod:SeasonOctober 2024    5.469      7.830 104.000   0.698
    ## Plot_treatmentSod:SeasonMarch 2025    -10.095      7.830 104.000  -1.289
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.30228    
    ## Plot_treatmentSod                     0.73720    
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                   2.88e-14 ***
    ## SeasonMarch 2025                      0.00483 ** 
    ## Plot_treatmentSod:SeasonMarch 2024    0.33833    
    ## Plot_treatmentSod:SeasonOctober 2024  0.48644    
    ## Plot_treatmentSod:SeasonMarch 2025    0.20018    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.656                                               
    ## SsnMrch2024 -0.476  0.363                                        
    ## SsnOctb2024 -0.476  0.363  0.500                                 
    ## SsnMrch2025 -0.476  0.363  0.500  0.500                          
    ## Pl_S:SM2024  0.336 -0.513 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.336 -0.513 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.336 -0.513 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(btw.mod1) ## some strange patterns here but not obvious what's causing it
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-1.png)<!-- -->

``` r
qqnorm(resid(btw.mod1))
qqline(resid(btw.mod1), col = "turquoise") ## falls off at tails a little @ low edge
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-2.png)<!-- -->

``` r
#### sqrt transform ####

btw.mod2 <- lmer(sqrt(bsc_cover_all) ~ Plot_treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(btw.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(bsc_cover_all) ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 460.9
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4341 -0.4970  0.1149  0.5764  1.8465 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.78026  0.8833  
    ##  Block      (Intercept) 0.04639  0.2154  
    ##  Residual               2.64496  1.6263  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            1.9046     0.5845  20.6217   3.258
    ## Plot_treatmentSod                      0.3460     0.8153  10.8500   0.424
    ## SeasonMarch 2024                       6.0857     0.5939 104.0000  10.248
    ## SeasonOctober 2024                     4.9591     0.5939 104.0000   8.351
    ## SeasonMarch 2025                       2.4174     0.5939 104.0000   4.071
    ## Plot_treatmentSod:SeasonMarch 2024    -0.6847     0.8398 104.0000  -0.815
    ## Plot_treatmentSod:SeasonOctober 2024   0.6566     0.8398 104.0000   0.782
    ## Plot_treatmentSod:SeasonMarch 2025    -1.2435     0.8398 104.0000  -1.481
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.00382 ** 
    ## Plot_treatmentSod                     0.67962    
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                   3.14e-13 ***
    ## SeasonMarch 2025                     9.15e-05 ***
    ## Plot_treatmentSod:SeasonMarch 2024    0.41680    
    ## Plot_treatmentSod:SeasonOctober 2024  0.43612    
    ## Plot_treatmentSod:SeasonMarch 2025    0.14173    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.697                                               
    ## SsnMrch2024 -0.508  0.364                                        
    ## SsnOctb2024 -0.508  0.364  0.500                                 
    ## SsnMrch2025 -0.508  0.364  0.500  0.500                          
    ## Pl_S:SM2024  0.359 -0.515 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.359 -0.515 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.359 -0.515 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(btw.mod2) ## some strange patterns here but not obvious what's causing it
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-3.png)<!-- -->

``` r
qqnorm(resid(btw.mod2))
qqline(resid(btw.mod2), col = "purple") ## falling at the end
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-4.png)<!-- -->

``` r
#### arcsine sqrt transform ####

Between_dat <- Between_dat %>%
  mutate(bsc_all_prop = bsc_cover_all/100) %>%
  mutate(asin_bsc_all = asin(sqrt(bsc_all_prop)))

btw.mod3 <- lmer(asin_bsc_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(btw.mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_bsc_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: -3.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.1884 -0.5081  0.0967  0.5193  2.2238 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.011642 0.10790 
    ##  Block      (Intercept) 0.003973 0.06303 
    ##  Residual               0.041375 0.20341 
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.19458    0.07669  17.85673   2.537
    ## Plot_treatmentSod                      0.03742    0.10086  11.16107   0.371
    ## SeasonMarch 2024                       0.76726    0.07427 104.00001  10.330
    ## SeasonOctober 2024                     0.62630    0.07427 104.00001   8.432
    ## SeasonMarch 2025                       0.26317    0.07427 104.00001   3.543
    ## Plot_treatmentSod:SeasonMarch 2024    -0.10405    0.10504 104.00001  -0.991
    ## Plot_treatmentSod:SeasonOctober 2024   0.06670    0.10504 104.00001   0.635
    ## Plot_treatmentSod:SeasonMarch 2025    -0.14027    0.10504 104.00001  -1.335
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.020728 *  
    ## Plot_treatmentSod                    0.717576    
    ## SeasonMarch 2024                      < 2e-16 ***
    ## SeasonOctober 2024                   2.07e-13 ***
    ## SeasonMarch 2025                     0.000593 ***
    ## Plot_treatmentSod:SeasonMarch 2024   0.324198    
    ## Plot_treatmentSod:SeasonOctober 2024 0.526830    
    ## Plot_treatmentSod:SeasonMarch 2025   0.184669    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.658                                               
    ## SsnMrch2024 -0.484  0.368                                        
    ## SsnOctb2024 -0.484  0.368  0.500                                 
    ## SsnMrch2025 -0.484  0.368  0.500  0.500                          
    ## Pl_S:SM2024  0.342 -0.521 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.342 -0.521 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.342 -0.521 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(btw.mod3) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-5.png)<!-- -->

``` r
qqnorm(resid(btw.mod3))
qqline(resid(btw.mod3), col = "blue") ## still better (barely)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/total%20bsc%20absolute%20cover%20between%20sods-6.png)<!-- -->

Move forward with the asin model.

``` r
anova(btw.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                        Sum Sq Mean Sq NumDF DenDF F value Pr(>F)    
    ## Plot_treatment         0.0003  0.0003     1     4  0.0081 0.9327    
    ## Season                11.0810  3.6937     3   104 89.2742 <2e-16 ***
    ## Plot_treatment:Season  0.2030  0.0677     3   104  1.6352 0.1858    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## create object describing what we did in the model 
btw.rg <- ref_grid(btw.mod3, tran = "asin.sqrt")

## calculate treatment effects averaged over all seasons: 

btw.emm_trt <- emmeans(btw.rg, ~Plot_treatment, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(btw.emm_trt, type = "tukey")
```

    ##  contrast      estimate     SE df t.ratio p.value
    ##  Control - Sod  0.00698 0.0777  4   0.090  0.9327
    ## 
    ## Results are averaged over the levels of: Season 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

btw.emm_bt <- emmeans(btw.rg, ~ Plot_treatment*Season, type = "response")

pairs(btw.emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December 2023 - Sod December 2023     -0.0374 0.1009  11.2  -0.371
    ##  Control December 2023 - Control March 2024    -0.7673 0.0743 104.0 -10.330
    ##  Control December 2023 - Sod March 2024        -0.7006 0.1009  11.2  -6.946
    ##  Control December 2023 - Control October 2024  -0.6263 0.0743 104.0  -8.432
    ##  Control December 2023 - Sod October 2024      -0.7304 0.1009  11.2  -7.242
    ##  Control December 2023 - Control March 2025    -0.2632 0.0743 104.0  -3.543
    ##  Control December 2023 - Sod March 2025        -0.1603 0.1009  11.2  -1.590
    ##  Sod December 2023 - Control March 2024        -0.7298 0.1009  11.2  -7.236
    ##  Sod December 2023 - Sod March 2024            -0.6632 0.0743 104.0  -8.929
    ##  Sod December 2023 - Control October 2024      -0.5889 0.1009  11.2  -5.838
    ##  Sod December 2023 - Sod October 2024          -0.6930 0.0743 104.0  -9.330
    ##  Sod December 2023 - Control March 2025        -0.2257 0.1009  11.2  -2.238
    ##  Sod December 2023 - Sod March 2025            -0.1229 0.0743 104.0  -1.655
    ##  Control March 2024 - Sod March 2024            0.0666 0.1009  11.2   0.661
    ##  Control March 2024 - Control October 2024      0.1410 0.0743 104.0   1.898
    ##  Control March 2024 - Sod October 2024          0.0368 0.1009  11.2   0.365
    ##  Control March 2024 - Control March 2025        0.5041 0.0743 104.0   6.787
    ##  Control March 2024 - Sod March 2025            0.6069 0.1009  11.2   6.017
    ##  Sod March 2024 - Control October 2024          0.0743 0.1009  11.2   0.737
    ##  Sod March 2024 - Sod October 2024             -0.0298 0.0743 104.0  -0.401
    ##  Sod March 2024 - Control March 2025            0.4375 0.1009  11.2   4.337
    ##  Sod March 2024 - Sod March 2025                0.5403 0.0743 104.0   7.275
    ##  Control October 2024 - Sod October 2024       -0.1041 0.1009  11.2  -1.032
    ##  Control October 2024 - Control March 2025      0.3631 0.0743 104.0   4.889
    ##  Control October 2024 - Sod March 2025          0.4660 0.1009  11.2   4.620
    ##  Sod October 2024 - Control March 2025          0.4673 0.1009  11.2   4.632
    ##  Sod October 2024 - Sod March 2025              0.5701 0.0743 104.0   7.676
    ##  Control March 2025 - Sod March 2025            0.1028 0.1009  11.2   1.020
    ##  p.value
    ##   0.9999
    ##   <.0001
    ##   0.0004
    ##   <.0001
    ##   0.0003
    ##   0.0133
    ##   0.7480
    ##   0.0003
    ##   <.0001
    ##   0.0018
    ##   <.0001
    ##   0.3981
    ##   0.7159
    ##   0.9966
    ##   0.5556
    ##   0.9999
    ##   <.0001
    ##   0.0014
    ##   0.9935
    ##   0.9999
    ##   0.0175
    ##   <.0001
    ##   0.9590
    ##   0.0001
    ##   0.0113
    ##   0.0110
    ##   <.0001
    ##   0.9615
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

cld_btw.3 <- cld(btw.emm_bt, Letters = letters)
cld_btw.3$.group <- trimws(cld_btw.3$.group)

plot_btw.3_bt <- as.data.frame(cld_btw.3)
```

Calculate summary stats and plot.

``` r
bsc_all_btw_sum <- Between_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(bsc_cover_all), SD = sd(bsc_cover_all)) %>%
  mutate(SE = SD/sqrt(15))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
bsc_all_btw_sum <- bsc_all_btw_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

bsc_all_btw_sum <- bsc_all_btw_sum %>%
  left_join(
    plot_btw.3_bt %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

#### Plot with Letters ####

total_btw <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = Between_dat,
              aes(x = Plot_treatment, y = bsc_cover_all, color = Plot_treatment),
              width = 0.2,
              height = 0,
              alpha = 0.5) +
  geom_point(data = bsc_all_btw_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = bsc_all_btw_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = bsc_all_btw_sum,
          inherit.aes = FALSE,
          x = bsc_all_btw_sum$Plot_treatment,
          y = bsc_all_btw_sum$ymax,
          label = bsc_all_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_1) +
  ylab("Total Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

total_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/summary%20and%20plot%20for%20absolute%20total%20bsc%20cover%20between-1.png)<!-- -->

# 14. LSBC OnSod (Absolute cover)

``` r
#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

ls.mod1 <- lmer(lsbc_cover_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)

summary(ls.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lsbc_cover_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 1228.6
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.3928 -0.4281 -0.1659  0.2638  3.0094 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)   4.965   2.228  
    ##  Block      (Intercept)   2.856   1.690  
    ##  Residual               157.202  12.538  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error      df t value
    ## (Intercept)                             2.517      3.070  48.298   0.820
    ## Plot_treatmentSod                      40.759      4.208  32.268   9.687
    ## SeasonMarch 2024                        6.965      3.965 143.999   1.757
    ## SeasonOctober 2024                      1.166      3.965 143.999   0.294
    ## SeasonMarch 2025                        2.683      3.965 143.999   0.677
    ## Plot_treatmentSod:SeasonMarch 2024     -5.996      5.607 143.999  -1.069
    ## Plot_treatmentSod:SeasonOctober 2024  -27.711      5.607 143.999  -4.942
    ## Plot_treatmentSod:SeasonMarch 2025     -6.275      5.607 143.999  -1.119
    ##                                      Pr(>|t|)    
    ## (Intercept)                            0.4163    
    ## Plot_treatmentSod                    4.51e-11 ***
    ## SeasonMarch 2024                       0.0811 .  
    ## SeasonOctober 2024                     0.7692    
    ## SeasonMarch 2025                       0.4997    
    ## Plot_treatmentSod:SeasonMarch 2024     0.2867    
    ## Plot_treatmentSod:SeasonOctober 2024 2.12e-06 ***
    ## Plot_treatmentSod:SeasonMarch 2025     0.2650    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.685                                               
    ## SsnMrch2024 -0.646  0.471                                        
    ## SsnOctb2024 -0.646  0.471  0.500                                 
    ## SsnMrch2025 -0.646  0.471  0.500  0.500                          
    ## Pl_S:SM2024  0.457 -0.666 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.457 -0.666 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.457 -0.666 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(ls.mod1) ## weird separation in the middle? 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-1.png)<!-- -->

``` r
qqnorm(resid(ls.mod1))
qqline(resid(ls.mod1), col = "turquoise") ## tails are all over the place
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-2.png)<!-- -->

``` r
#### Try a sqrt transform ####

ls.mod2 <- lmer(sqrt(lsbc_cover_all) ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.mod2) ## estimated Block variance = 0; try without next
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover_all) ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 591.8
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.0790 -0.5588 -0.1495  0.3680  3.1552 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.3477   0.5897  
    ##  Block      (Intercept) 0.0000   0.0000  
    ##  Residual               2.3010   1.5169  
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            0.8693     0.4296  27.0493   2.023
    ## Plot_treatmentSod                      5.5872     0.6076  27.0493   9.196
    ## SeasonMarch 2024                       1.4440     0.4797 144.0000   3.010
    ## SeasonOctober 2024                     0.1204     0.4797 144.0000   0.251
    ## SeasonMarch 2025                       0.2847     0.4797 144.0000   0.593
    ## Plot_treatmentSod:SeasonMarch 2024    -1.5191     0.6784 144.0000  -2.239
    ## Plot_treatmentSod:SeasonOctober 2024  -2.7116     0.6784 144.0000  -3.997
    ## Plot_treatmentSod:SeasonMarch 2025    -0.4693     0.6784 144.0000  -0.692
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.053019 .  
    ## Plot_treatmentSod                    8.18e-10 ***
    ## SeasonMarch 2024                     0.003083 ** 
    ## SeasonOctober 2024                   0.802151    
    ## SeasonMarch 2025                     0.553788    
    ## Plot_treatmentSod:SeasonMarch 2024   0.026665 *  
    ## Plot_treatmentSod:SeasonOctober 2024 0.000102 ***
    ## Plot_treatmentSod:SeasonMarch 2025   0.490179    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.558  0.395                                        
    ## SsnOctb2024 -0.558  0.395  0.500                                 
    ## SsnMrch2025 -0.558  0.395  0.500  0.500                          
    ## Pl_S:SM2024  0.395 -0.558 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.395 -0.558 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.395 -0.558 -0.354 -0.354 -0.707  0.500      0.500 
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hocs

plot(ls.mod2) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-3.png)<!-- -->

``` r
qqnorm(resid(ls.mod2))
qqline(resid(ls.mod2), col = "green") ## somewhat better
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-4.png)<!-- -->

``` r
#### Try asin(sqrt()) transform ####

OnSod_dat <- OnSod_dat %>%
  mutate(lsbc_all_prop = lsbc_cover_all/100) %>%
  mutate(asin_lsbc_all = asin(sqrt(lsbc_all_prop)))

ls.mod3 <- lmer(asin_lsbc_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = OnSod_dat)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.mod3) ## Block and plot variance quite low
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_lsbc_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: -67.6
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.1622 -0.5380 -0.1677  0.3828  2.9706 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev. 
    ##  Plot:Block (Intercept) 3.744e-03 6.119e-02
    ##  Block      (Intercept) 1.380e-10 1.175e-05
    ##  Residual               3.027e-02 1.740e-01
    ## Number of obs: 160, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error        df t value
    ## (Intercept)                            0.08875    0.04756  30.50794   1.866
    ## Plot_treatmentSod                      0.62716    0.06727  30.50792   9.323
    ## SeasonMarch 2024                       0.15129    0.05502 143.99990   2.750
    ## SeasonOctober 2024                     0.01350    0.05502 143.99990   0.245
    ## SeasonMarch 2025                       0.03176    0.05502 143.99990   0.577
    ## Plot_treatmentSod:SeasonMarch 2024    -0.15327    0.07781 143.99990  -1.970
    ## Plot_treatmentSod:SeasonOctober 2024  -0.32740    0.07781 143.99990  -4.208
    ## Plot_treatmentSod:SeasonMarch 2025    -0.06739    0.07781 143.99990  -0.866
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.07169 .  
    ## Plot_treatmentSod                    1.94e-10 ***
    ## SeasonMarch 2024                      0.00673 ** 
    ## SeasonOctober 2024                    0.80648    
    ## SeasonMarch 2025                      0.56467    
    ## Plot_treatmentSod:SeasonMarch 2024    0.05078 .  
    ## Plot_treatmentSod:SeasonOctober 2024 4.52e-05 ***
    ## Plot_treatmentSod:SeasonMarch 2025    0.38789    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.578  0.409                                        
    ## SsnOctb2024 -0.578  0.409  0.500                                 
    ## SsnMrch2025 -0.578  0.409  0.500  0.500                          
    ## Pl_S:SM2024  0.409 -0.578 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.409 -0.578 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.409 -0.578 -0.354 -0.354 -0.707  0.500      0.500 
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hocs

plot(ls.mod3) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-5.png)<!-- -->

``` r
qqnorm(resid(ls.mod3))
qqline(resid(ls.mod3), col = "blue") ## not better I don't think
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-6.png)<!-- -->

``` r
#### Try sqrt without Block effect ####

ls.mod4 <- lmer(sqrt(lsbc_cover_all) ~ Plot_treatment*Season + (1|Plot),
             data = OnSod_dat)

summary(ls.mod4) ## estimated Block variance = 0; try without next
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover_all) ~ Plot_treatment * Season + (1 | Plot)
    ##    Data: OnSod_dat
    ## 
    ## REML criterion at convergence: 591.8
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.0790 -0.5588 -0.1495  0.3680  3.1552 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Plot     (Intercept) 0.3477   0.5897  
    ##  Residual             2.3010   1.5169  
    ## Number of obs: 160, groups:  Plot, 10
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            0.8693     0.4296  27.0493   2.023
    ## Plot_treatmentSod                      5.5872     0.6076  27.0493   9.196
    ## SeasonMarch 2024                       1.4440     0.4797 144.0000   3.010
    ## SeasonOctober 2024                     0.1204     0.4797 144.0000   0.251
    ## SeasonMarch 2025                       0.2847     0.4797 144.0000   0.593
    ## Plot_treatmentSod:SeasonMarch 2024    -1.5191     0.6784 144.0000  -2.239
    ## Plot_treatmentSod:SeasonOctober 2024  -2.7116     0.6784 144.0000  -3.997
    ## Plot_treatmentSod:SeasonMarch 2025    -0.4693     0.6784 144.0000  -0.692
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.053019 .  
    ## Plot_treatmentSod                    8.18e-10 ***
    ## SeasonMarch 2024                     0.003083 ** 
    ## SeasonOctober 2024                   0.802151    
    ## SeasonMarch 2025                     0.553788    
    ## Plot_treatmentSod:SeasonMarch 2024   0.026665 *  
    ## Plot_treatmentSod:SeasonOctober 2024 0.000102 ***
    ## Plot_treatmentSod:SeasonMarch 2025   0.490179    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.707                                               
    ## SsnMrch2024 -0.558  0.395                                        
    ## SsnOctb2024 -0.558  0.395  0.500                                 
    ## SsnMrch2025 -0.558  0.395  0.500  0.500                          
    ## Pl_S:SM2024  0.395 -0.558 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.395 -0.558 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.395 -0.558 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(ls.mod4) 
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-7.png)<!-- -->

``` r
qqnorm(resid(ls.mod4))
qqline(resid(ls.mod4), col = "green")
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/LMM%20LSBC%20OnSod%20Absolute%20Cover-8.png)<!-- -->

Use model 2: sqrt transformed with Block included.

``` r
anova(ls.mod2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                        Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        227.835 227.835     1     8 99.0169 8.807e-06 ***
    ## Season                 77.373  25.791     3   144 11.2087 1.180e-06 ***
    ## Plot_treatment:Season  43.582  14.527     3   144  6.3136 0.0004711 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## create object describing what we did in the model 
ls.rg <- ref_grid(ls.mod2, tran = "sqrt")

## calculate treatment effects averaged over all seasons: 

ls.emm_trt <- emmeans(ls.rg, ~Plot_treatment, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(ls.emm_trt, type = "tukey")
```

    ##  contrast      estimate    SE df t.ratio p.value
    ##  Control - Sod    -4.41 0.443  4  -9.951  0.0006
    ## 
    ## Results are averaged over the levels of: Season 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

ls.emm_bt <- emmeans(ls.rg, ~ Plot_treatment*Season, type = "response")

pairs(ls.emm_bt, type = "tukey")
```

    ##  contrast                                     estimate    SE    df t.ratio
    ##  Control December 2023 - Sod December 2023     -5.5873 0.608  13.8  -9.196
    ##  Control December 2023 - Control March 2024    -1.4440 0.480 144.0  -3.010
    ##  Control December 2023 - Sod March 2024        -5.5121 0.608  13.8  -9.072
    ##  Control December 2023 - Control October 2024  -0.1204 0.480 144.0  -0.251
    ##  Control December 2023 - Sod October 2024      -2.9961 0.608  13.8  -4.931
    ##  Control December 2023 - Control March 2025    -0.2847 0.480 144.0  -0.593
    ##  Control December 2023 - Sod March 2025        -5.4026 0.608  13.8  -8.892
    ##  Sod December 2023 - Control March 2024         4.1433 0.608  13.8   6.819
    ##  Sod December 2023 - Sod March 2024             0.0752 0.480 144.0   0.157
    ##  Sod December 2023 - Control October 2024       5.4668 0.608  13.8   8.997
    ##  Sod December 2023 - Sod October 2024           2.5912 0.480 144.0   5.402
    ##  Sod December 2023 - Control March 2025         5.3026 0.608  13.8   8.727
    ##  Sod December 2023 - Sod March 2025             0.1846 0.480 144.0   0.385
    ##  Control March 2024 - Sod March 2024           -4.0681 0.608  13.8  -6.695
    ##  Control March 2024 - Control October 2024      1.3235 0.480 144.0   2.759
    ##  Control March 2024 - Sod October 2024         -1.5521 0.608  13.8  -2.554
    ##  Control March 2024 - Control March 2025        1.1593 0.480 144.0   2.417
    ##  Control March 2024 - Sod March 2025           -3.9587 0.608  13.8  -6.515
    ##  Sod March 2024 - Control October 2024          5.3917 0.608  13.8   8.874
    ##  Sod March 2024 - Sod October 2024              2.5160 0.480 144.0   5.245
    ##  Sod March 2024 - Control March 2025            5.2274 0.608  13.8   8.603
    ##  Sod March 2024 - Sod March 2025                0.1094 0.480 144.0   0.228
    ##  Control October 2024 - Sod October 2024       -2.8757 0.608  13.8  -4.733
    ##  Control October 2024 - Control March 2025     -0.1643 0.480 144.0  -0.342
    ##  Control October 2024 - Sod March 2025         -5.2822 0.608  13.8  -8.694
    ##  Sod October 2024 - Control March 2025          2.7114 0.608  13.8   4.462
    ##  Sod October 2024 - Sod March 2025             -2.4066 0.480 144.0  -5.017
    ##  Control March 2025 - Sod March 2025           -5.1180 0.608  13.8  -8.423
    ##  p.value
    ##   <.0001
    ##   0.0599
    ##   <.0001
    ##   1.0000
    ##   0.0042
    ##   0.9989
    ##   <.0001
    ##   0.0002
    ##   1.0000
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.9999
    ##   0.0002
    ##   0.1139
    ##   0.2505
    ##   0.2413
    ##   0.0003
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   1.0000
    ##   0.0059
    ##   1.0000
    ##   <.0001
    ##   0.0096
    ##   <.0001
    ##   <.0001
    ## 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

cld_ls_bt <- cld(ls.emm_bt, Letters = letters)
cld_ls_bt$.group <- trimws(cld_ls_bt$.group)

plot_ls_bt <- as.data.frame(cld_ls_bt)
```

Calculate summary stats and plot.

``` r
ls_onSOd_sum <- OnSod_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(lsbc_cover_all), SD = sd(lsbc_cover_all)) %>%
  mutate(SE = SD/sqrt(20))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
ls_onSOd_sum <- ls_onSOd_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

ls_onSOd_sum <- ls_onSOd_sum %>%
  left_join(
    plot_ls_bt %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

#### Plot with Letters ####

ls_on <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = OnSod_dat,
              aes(x = Plot_treatment, y = lsbc_cover_all, color = Plot_treatment),
              width = 0.2,
              height = 0,
              alpha = 0.5) +
  geom_point(data = ls_onSOd_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = ls_onSOd_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = ls_onSOd_sum,
          inherit.aes = FALSE,
          x = ls_onSOd_sum$Plot_treatment,
          y = ls_onSOd_sum$ymax,
          label = ls_onSOd_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_2) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

ls_on
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/sums%20and%20plot%20ls%20OnSod-1.png)<!-- -->

# 15. LS between (absolute cover)

``` r
#### Build LM for Total BSC ~ Plot_treatment*Season + (1|Block/Plot) ####

ls.btw.mod1 <- lmer(lsbc_cover_all ~ Plot_treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(ls.btw.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lsbc_cover_all ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 802.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.8970 -0.4802 -0.0686  0.2845  3.7436 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 16.722   4.089   
    ##  Block      (Intercept)  2.651   1.628   
    ##  Residual               55.607   7.457   
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            1.5773     2.7535  19.2172   0.573
    ## Plot_treatmentSod                      1.6018     3.7554  10.7282   0.427
    ## SeasonMarch 2024                       7.9491     2.7229 104.0000   2.919
    ## SeasonOctober 2024                     1.4815     2.7229 104.0000   0.544
    ## SeasonMarch 2025                       0.2894     2.7229 104.0000   0.106
    ## Plot_treatmentSod:SeasonMarch 2024     4.1362     3.8508 104.0000   1.074
    ## Plot_treatmentSod:SeasonOctober 2024   2.0589     3.8508 104.0000   0.535
    ## Plot_treatmentSod:SeasonMarch 2025     2.1315     3.8508 104.0000   0.554
    ##                                      Pr(>|t|)   
    ## (Intercept)                            0.5734   
    ## Plot_treatmentSod                      0.6782   
    ## SeasonMarch 2024                       0.0043 **
    ## SeasonOctober 2024                     0.5875   
    ## SeasonMarch 2025                       0.9156   
    ## Plot_treatmentSod:SeasonMarch 2024     0.2853   
    ## Plot_treatmentSod:SeasonOctober 2024   0.5940   
    ## Plot_treatmentSod:SeasonMarch 2025     0.5811   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.682                                               
    ## SsnMrch2024 -0.494  0.363                                        
    ## SsnOctb2024 -0.494  0.363  0.500                                 
    ## SsnMrch2025 -0.494  0.363  0.500  0.500                          
    ## Pl_S:SM2024  0.350 -0.513 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.350 -0.513 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.350 -0.513 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(ls.btw.mod1) ## some hard edges, maybe slight funnel
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/lsbc%20absolute%20cover%20between%20sods-1.png)<!-- -->

``` r
qqnorm(resid(ls.btw.mod1))
qqline(resid(ls.btw.mod1), col = "turquoise") ## high end at tails
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/lsbc%20absolute%20cover%20between%20sods-2.png)<!-- -->

``` r
#### sqrt transform ####

ls.btw.mod2 <- lmer(sqrt(lsbc_cover_all) ~ Plot_treatment*Season + (1|Block/Plot),
             data = Between_dat)

summary(ls.btw.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover_all) ~ Plot_treatment * Season + (1 | Block/Plot)
    ##    Data: Between_dat
    ## 
    ## REML criterion at convergence: 430.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.1616 -0.5450 -0.1310  0.6763  2.4096 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.64440  0.8027  
    ##  Block      (Intercept) 0.06795  0.2607  
    ##  Residual               1.99779  1.4134  
    ## Number of obs: 120, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error       df t value
    ## (Intercept)                            0.8389     0.5250  19.0904   1.598
    ## Plot_treatmentSod                      0.3718     0.7240  10.2926   0.514
    ## SeasonMarch 2024                       1.5896     0.5161 103.9996   3.080
    ## SeasonOctober 2024                     0.1185     0.5161 103.9996   0.230
    ## SeasonMarch 2025                      -0.2437     0.5161 103.9996  -0.472
    ## Plot_treatmentSod:SeasonMarch 2024     0.4184     0.7299 103.9996   0.573
    ## Plot_treatmentSod:SeasonOctober 2024   0.8785     0.7299 103.9996   1.204
    ## Plot_treatmentSod:SeasonMarch 2025     0.6896     0.7299 103.9996   0.945
    ##                                      Pr(>|t|)   
    ## (Intercept)                           0.12649   
    ## Plot_treatmentSod                     0.61844   
    ## SeasonMarch 2024                      0.00265 **
    ## SeasonOctober 2024                    0.81884   
    ## SeasonMarch 2025                      0.63776   
    ## Plot_treatmentSod:SeasonMarch 2024    0.56774   
    ## Plot_treatmentSod:SeasonOctober 2024  0.23150   
    ## Plot_treatmentSod:SeasonMarch 2025    0.34696   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM2024 SO2024 SM2025 P_S:SM2024 P_S:SO2
    ## Plt_trtmntS -0.689                                               
    ## SsnMrch2024 -0.492  0.356                                        
    ## SsnOctb2024 -0.492  0.356  0.500                                 
    ## SsnMrch2025 -0.492  0.356  0.500  0.500                          
    ## Pl_S:SM2024  0.348 -0.504 -0.707 -0.354 -0.354                   
    ## Pl_S:SO2024  0.348 -0.504 -0.354 -0.707 -0.354  0.500            
    ## Pl_S:SM2025  0.348 -0.504 -0.354 -0.354 -0.707  0.500      0.500

``` r
## post-hocs

plot(ls.btw.mod2) ## hard edge is still there (probably the zeros)
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/lsbc%20absolute%20cover%20between%20sods-3.png)<!-- -->

``` r
qqnorm(resid(ls.btw.mod2))
qqline(resid(ls.btw.mod2), col = "purple") ## MUCH better
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/lsbc%20absolute%20cover%20between%20sods-4.png)<!-- -->

Calculate the means and differences.

``` r
anova(ls.btw.mod2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF   DenDF F value   Pr(>F)    
    ## Plot_treatment         4.644  4.6445     1   3.999  2.3248   0.2020    
    ## Season                61.408 20.4695     3 104.000 10.2461 5.73e-06 ***
    ## Plot_treatment:Season  3.268  1.0895     3 104.000  0.5453   0.6524    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## create object describing what we did in the model 
ls.btw.rg <- ref_grid(ls.btw.mod2, tran = "asin.sqrt")

## calculate treatment effects averaged over all seasons: 

ls.btw.emm_trt <- emmeans(ls.btw.rg, ~Plot_treatment, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(ls.btw.emm_trt, type = "tukey")
```

    ##  contrast      estimate   SE df t.ratio p.value
    ##  Control - Sod   -0.868 0.57  4  -1.525  0.2020
    ## 
    ## Results are averaged over the levels of: Season 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

ls.btw.emm_bt <- emmeans(ls.btw.rg, ~ Plot_treatment*Season, type = "response")

pairs(ls.btw.emm_bt, type = "tukey")
```

    ##  contrast                                     estimate    SE    df t.ratio
    ##  Control December 2023 - Sod December 2023      -0.372 0.724  10.3  -0.514
    ##  Control December 2023 - Control March 2024     -1.590 0.516 104.0  -3.080
    ##  Control December 2023 - Sod March 2024         -2.380 0.724  10.3  -3.287
    ##  Control December 2023 - Control October 2024   -0.119 0.516 104.0  -0.230
    ##  Control December 2023 - Sod October 2024       -1.369 0.724  10.3  -1.891
    ##  Control December 2023 - Control March 2025      0.244 0.516 104.0   0.472
    ##  Control December 2023 - Sod March 2025         -0.818 0.724  10.3  -1.129
    ##  Sod December 2023 - Control March 2024         -1.218 0.724  10.3  -1.682
    ##  Sod December 2023 - Sod March 2024             -2.008 0.516 104.0  -3.891
    ##  Sod December 2023 - Control October 2024        0.253 0.724  10.3   0.350
    ##  Sod December 2023 - Sod October 2024           -0.997 0.516 104.0  -1.932
    ##  Sod December 2023 - Control March 2025          0.615 0.724  10.3   0.850
    ##  Sod December 2023 - Sod March 2025             -0.446 0.516 104.0  -0.864
    ##  Control March 2024 - Sod March 2024            -0.790 0.724  10.3  -1.091
    ##  Control March 2024 - Control October 2024       1.471 0.516 104.0   2.850
    ##  Control March 2024 - Sod October 2024           0.221 0.724  10.3   0.305
    ##  Control March 2024 - Control March 2025         1.833 0.516 104.0   3.552
    ##  Control March 2024 - Sod March 2025             0.772 0.724  10.3   1.066
    ##  Sod March 2024 - Control October 2024           2.261 0.724  10.3   3.123
    ##  Sod March 2024 - Sod October 2024               1.011 0.516 104.0   1.959
    ##  Sod March 2024 - Control March 2025             2.623 0.724  10.3   3.624
    ##  Sod March 2024 - Sod March 2025                 1.562 0.516 104.0   3.027
    ##  Control October 2024 - Sod October 2024        -1.250 0.724  10.3  -1.727
    ##  Control October 2024 - Control March 2025       0.362 0.516 104.0   0.702
    ##  Control October 2024 - Sod March 2025          -0.699 0.724  10.3  -0.966
    ##  Sod October 2024 - Control March 2025           1.612 0.724  10.3   2.227
    ##  Sod October 2024 - Sod March 2025               0.551 0.516 104.0   1.068
    ##  Control March 2025 - Sod March 2025            -1.061 0.724  10.3  -1.466
    ##  p.value
    ##   0.9993
    ##   0.0519
    ##   0.0965
    ##   1.0000
    ##   0.5830
    ##   0.9998
    ##   0.9356
    ##   0.6981
    ##   0.0042
    ##   0.9999
    ##   0.5327
    ##   0.9849
    ##   0.9886
    ##   0.9452
    ##   0.0940
    ##   1.0000
    ##   0.0130
    ##   0.9510
    ##   0.1226
    ##   0.5144
    ##   0.0584
    ##   0.0598
    ##   0.6736
    ##   0.9968
    ##   0.9702
    ##   0.4078
    ##   0.9620
    ##   0.8091
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

cld_ls.btw <- cld(ls.btw.emm_bt, Letters = letters)
cld_ls.btw$.group <- trimws(cld_ls.btw$.group)

plot_ls.btw <- as.data.frame(cld_ls.btw)
```

Calculate the summaries and plot.

``` r
ls_btw_sum <- Between_dat %>%
  group_by(Plot_treatment, Season) %>%
  summarise(Mean = mean(lsbc_cover_all), SD = sd(lsbc_cover_all)) %>%
  mutate(SE = SD/sqrt(15))
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Plot_treatment and Season.
    ## ℹ Output is grouped by Plot_treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Plot_treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
ls_btw_sum <- ls_btw_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

ls_btw_sum <- ls_btw_sum %>%
  left_join(
    plot_ls.btw %>% 
      dplyr::select(Plot_treatment, Season, .group),
    by = c("Plot_treatment", "Season")
  )

#### Plot with Letters ####

ls_btw <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = Between_dat,
              aes(x = Plot_treatment, y = lsbc_cover_all, color = Plot_treatment),
              width = 0.2,
              height = 0,
              alpha = 0.5) +
  geom_point(data = ls_btw_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = ls_btw_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = ls_btw_sum,
          inherit.aes = FALSE,
          x = ls_btw_sum$Plot_treatment,
          y = ls_btw_sum$ymax,
          label = ls_btw_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_1) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

ls_btw
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/Plot%20ls%20btw-1.png)<!-- -->

# 16. Final Plot Knitting

``` r
all_plots <- plot_grid(
  ls_on,  
  ls_btw,
  total_on,
  total_btw,
  labels = c("A", "B", "C", "D"),  
  ncol = 2,
  nrow = 2,
  align = "hv"
)

all_plots
```

![](Sod_Biocrust_Cover_Processing_files/figure-gfm/UPDATED%20cowplot%202x2-1.png)<!-- -->

# 17. Final ANOVA Roundup

``` r
#### Total BSC OnSod ####

anova(mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        1.9752 1.97518     1     4  46.468  0.002421 ** 
    ## Season                6.4410 2.14698     3   144  50.510 < 2.2e-16 ***
    ## Plot_treatment:Season 2.5201 0.84002     3   144  19.762 8.732e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### LSBC OnSod ####

anova(ls.mod2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                        Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        227.835 227.835     1     8 99.0169 8.807e-06 ***
    ## Season                 77.373  25.791     3   144 11.2087 1.180e-06 ***
    ## Plot_treatment:Season  43.582  14.527     3   144  6.3136 0.0004711 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### Total Between ####

anova(btw.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                        Sum Sq Mean Sq NumDF DenDF F value Pr(>F)    
    ## Plot_treatment         0.0003  0.0003     1     4  0.0081 0.9327    
    ## Season                11.0810  3.6937     3   104 89.2742 <2e-16 ***
    ## Plot_treatment:Season  0.2030  0.0677     3   104  1.6352 0.1858    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### LSBC Between ####

anova(ls.btw.mod2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF   DenDF F value   Pr(>F)    
    ## Plot_treatment         4.644  4.6445     1   3.999  2.3248   0.2020    
    ## Season                61.408 20.4695     3 104.000 10.2461 5.73e-06 ***
    ## Plot_treatment:Season  3.268  1.0895     3 104.000  0.5453   0.6524    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
