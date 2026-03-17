Plant_Biocrust_Analysis_Sods
================
Keven Griffen
2026-03-17

## 00.a Data Uploads

``` r
## Raw data file (just frame data, need to recalculate metrics)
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

``` r
library(effects)
```

    ## Loading required package: carData
    ## lattice theme set by effectsTheme()
    ## See ?effectsTheme for details.

``` r
library(gtsummary)
```

    ## 
    ## Attaching package: 'gtsummary'
    ## 
    ## The following object is masked from 'package:MASS':
    ## 
    ##     select

# 01. Analysis Approach

Main questions are 1) how treatment alone affects plant cover and 2) how
total biocrust cover affects plant cover by treatment.

Only measured plant percent cover in March 2024, so Season is not
relevant here.

1.  Prep and clean data. Make summarizations and compilation steps clean
    and replicable.
2.  Data exploration following Zuur et al. (2008) to assess
    appropriateness of statistical approach.
3.  Data transformations as necessary
4.  **Analysis**: 4a. Linear Mixed models for % plant cover 1. Start
    with linear, gaussian models, increase complexity if needed 2.
    Random effect for block? 4b. Linear regression of LSBC (Late
    successional biocrust) and total biocrust against Plant Cover. 1.
    Random effect for block?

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

``` r
#### Filter to JUST March 2024 ####

plant_dat <- sod_data %>%
  filter(Season == "March_2024")

#### Make sure plant cover is numeric ####

plant_dat$Plant_cover <- as.numeric(plant_dat$Plant_cover)

str(plant_dat$Plant_cover)
```

    ##  num [1:70] 10.07 9.03 13.89 9.03 11.81 ...

We also need to calculate values for total habitat (excluding rocks),
and therefore obtain a % cover value for both Total BSC (inclusive of
light cyanobacteria) and late-successional biocrust cover, LSBC
(exclusive of light cyano; includes Dark Cyano, Lichen, and Moss).

``` r
LSBC <- c("Lichen", "moss", "cyano__dark")

allBSC <- c("cyano__light", "Lichen", "moss", "cyano__dark")

not_hab <- c("jute", "gravel", "SS", "MS", "LS")

#### Absolute BSC Cover ####

## Total BSC
plant_dat <- plant_dat %>%
  mutate(Total_BSC = rowSums(
      across(c(cyano__light, cyano__dark, moss, Lichen))
    )
  )

plant_dat <- plant_dat %>%
  mutate(total_BSC_cover = (Total_BSC/total___points)*100)

####  Absolute LSBC cover ####

plant_dat <- plant_dat %>%
  mutate(Total_LSBC = rowSums(
      across(c(cyano__dark, moss, Lichen))
    )
  )

plant_dat <- plant_dat %>%
  mutate(LSBC_cover = (Total_LSBC/total___points)*100)
```

Now we will start data exploration using the Zuur et al. (2008) data
exploration checklist. This is designed to understand the structure of
the data and any potential issues we’ll run into in analysis.

# 03. Sod Data Exploration

``` r
#### 01. Outliers X & Y ####

ggplot(plant_dat, aes(y = LSBC_cover)) +
  geom_boxplot() ## a few issues here
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-1.png)<!-- -->

``` r
ggplot(plant_dat, aes(y = total_BSC_cover)) +
  geom_boxplot() ## not so bad
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-2.png)<!-- -->

``` r
ggplot(plant_dat, aes(y = Plant_cover)) +
  geom_boxplot()
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-3.png)<!-- -->

``` r
#### 02. Homogeneity of Variance ####

## for late-successional 

ggplot(plant_dat, aes(x = Plot_treatment, y = LSBC_cover)) +
  geom_boxplot() ## unequal variance at the plot level
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-4.png)<!-- -->

``` r
ggplot(plant_dat, aes(x = Subplot_Treatment, y = LSBC_cover)) +
  geom_boxplot() ## unequal variance here too
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-5.png)<!-- -->

``` r
## for total bsc

ggplot(plant_dat, aes(x = Plot_treatment, y = total_BSC_cover)) +
  geom_boxplot() ## unequal variance at the plot level
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-6.png)<!-- -->

``` r
ggplot(plant_dat, aes(x = Subplot_Treatment, y = total_BSC_cover)) +
  geom_boxplot() ## slightly better but persists
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-7.png)<!-- -->

``` r
## for plant cover

ggplot(plant_dat, aes(x = Plot_treatment, y = Plant_cover)) +
  geom_boxplot() ## essentially the same
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-8.png)<!-- -->

``` r
ggplot(plant_dat, aes(x = Subplot_Treatment, y = Plant_cover)) +
  geom_boxplot() ## also very similar
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-9.png)<!-- -->

``` r
#### 03. Normality/Distribution ####

## late-successional
hist(plant_dat$LSBC_cover) ## lots of zeros
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-10.png)<!-- -->

``` r
qqnorm(plant_dat$LSBC_cover)
qqline(plant_dat$LSBC_cover, col = "hotpink", lwd = 2) ## not great, but the model residuals are more important
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-11.png)<!-- -->

``` r
## total BSc=C

hist(plant_dat$total_BSC_cover) ## high on zeroes and on 100s, weirdly
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-12.png)<!-- -->

``` r
qqnorm(plant_dat$total_BSC_cover)
qqline(plant_dat$total_BSC_cover, col = "hotpink", lwd = 2) ## still squirrely at the tails
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-13.png)<!-- -->

``` r
## plant cover

hist(plant_dat$Plant_cover) ## right-skewed
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-14.png)<!-- -->

``` r
qqnorm(plant_dat$Plant_cover)
qqline(plant_dat$Plant_cover, col = "darkgreen", lwd = 2) ## weird at the ends
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-15.png)<!-- -->

``` r
#### 04. Zero Trouble ####

## LS

hist(plant_dat$LSBC_cover, breaks = 100) ## <-- LOTS of zeros
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-16.png)<!-- -->

``` r
## Total

hist(plant_dat$total_BSC_cover, breaks = 100) ## more 100s than 0's, but could be dealt with using a zero-inflated poisson? Maybe? 
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-17.png)<!-- -->

``` r
## plants

hist(plant_dat$Plant_cover, breaks = 26) ## not so bad, actually
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-18.png)<!-- -->

``` r
#### 0.5 Colinearity of Predictors ####

## not really applicable since the "predictors" are essentially just the categorical treatments
## we do want to include a random effect for Block, probably 

#### 0.6 Relationships X & Y ####

## Plant cover by treatment

ggplot(plant_dat, aes(x = Subplot_Treatment, y = Plant_cover, fill = Subplot_Treatment)) +
  geom_boxplot()
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-19.png)<!-- -->

``` r
## plant cover vs lsbc by treatment

ggplot(plant_dat, aes(x = LSBC_cover, y = Plant_cover, color = Subplot_Treatment)) +
  geom_point() ## nothing too obvious
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-20.png)<!-- -->

``` r
## plant cover by total biocrust cover and treatment

ggplot(plant_dat, aes(x = total_BSC_cover, y = Plant_cover, color = Subplot_Treatment)) +
  geom_point()
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Zuur%20Checklist%20for%20Biocrust%20Data-21.png)<!-- -->

``` r
#### 0.7 Interactions ####

## probably and interaction between biocrust cover and treatment

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot. 
```

First and easier step is plant cover by treatment to see if it differs.

# 04. LMM for Plant Cover On Sods

``` r
#### Filter Subplots into On-Sod/Control vs. Between-Sod/Control

OnSod_plants <- plant_dat %>%
  filter(Subplot_ %in% subplot_on)

OnSod_plants <- OnSod_plants %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025")) 

Between_plants <- plant_dat %>%
  filter(Subplot_ %in% subplots_between)

Between_plants <- Between_plants %>%
  mutate(Season = fct_recode(Season, 
                             "December 2023" = "December_2023",
                             "March 2024" = "March_2024",
                             "October 2024" = "October_2024",
                             "March 2025" = "March_2025"))

Between_plants <- Between_plants %>%
  mutate(Subplot_Treatment = fct_recode(Subplot_Treatment,
                                        "Control" = "Between_Control",
                                        "Sod" = "Between_Sod"))
```

Now run the LMM.

``` r
#### Build LM for Plants ~ Plot_treatment+ (1|Block) ####

mod1 <- lmer(Plant_cover ~ Plot_treatment+ (1|Block),
             data = OnSod_plants)

summary(mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ Plot_treatment + (1 | Block)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 184.5
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.9590 -0.6439 -0.1094  0.2609  2.3793 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 8.645    2.940   
    ##  Residual             4.824    2.196   
    ## Number of obs: 40, groups:  Block, 5
    ## 
    ## Fixed effects:
    ##                   Estimate Std. Error      df t value Pr(>|t|)  
    ## (Intercept)         4.4965     1.4036  4.5363   3.204   0.0274 *
    ## Plot_treatmentSod   0.4690     0.6945 34.0000   0.675   0.5041  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Plt_trtmntS -0.247

``` r
AIC(mod1) ## 192.5464
```

    ## [1] 192.5464

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(mod1) ## funnel-shaped residuals maybe?
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(mod1))
qqline(resid(mod1), col = "hotpink") ## high variance at highest end
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-2.png)<!-- -->

``` r
#### try with random effect for plot, too ####

mod2 <- lmer(Plant_cover ~ Plot_treatment+ (1|Block/Plot),
             data = OnSod_plants)

summary(mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ Plot_treatment + (1 | Block/Plot)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 179.8
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.52563 -0.62297 -0.09211  0.47265  2.51737 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 2.662    1.632   
    ##  Block      (Intercept) 7.470    2.733   
    ##  Residual               3.571    1.890   
    ## Number of obs: 40, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                   Estimate Std. Error    df t value Pr(>|t|)  
    ## (Intercept)          4.497      1.485 5.483   3.028   0.0259 *
    ## Plot_treatmentSod    0.469      1.192 4.000   0.393   0.7142  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Plt_trtmntS -0.402

``` r
AIC(mod2) ## 189.850
```

    ## [1] 189.8492

``` r
## post-hoc

# look at residuals vs. fitted
plot(mod2) ## a little funnel shaped
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-3.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(mod2))
qqline(resid(mod2), col = "green") ## fit is better!
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-4.png)<!-- -->

``` r
#### Square root transform ####

mod3 <- lmer(sqrt(Plant_cover) ~ Plot_treatment+ (1|Block),
             data = OnSod_plants)

summary(mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ Plot_treatment + (1 | Block)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 67.7
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.64412 -0.65940 -0.02932  0.62022  2.22646 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 0.4160   0.6449  
    ##  Residual             0.2218   0.4709  
    ## Number of obs: 40, groups:  Block, 5
    ## 
    ## Fixed effects:
    ##                   Estimate Std. Error       df t value Pr(>|t|)   
    ## (Intercept)        2.01128    0.30705  4.51337   6.550  0.00182 **
    ## Plot_treatmentSod  0.06957    0.14892 34.00000   0.467  0.64338   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Plt_trtmntS -0.242

``` r
AIC(mod3) ## 75.6885
```

    ## [1] 75.68885

``` r
## post-hoc

plot(mod3) ## moderately better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-5.png)<!-- -->

``` r
qqnorm(resid(mod3))
qqline(resid(mod3), col = "blue") ## way better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-6.png)<!-- -->

``` r
#### square root with random effect for plot

mod4 <- lmer(sqrt(Plant_cover) ~ Plot_treatment+ (1|Block/Plot),
             data = OnSod_plants)

summary(mod4)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ Plot_treatment + (1 | Block/Plot)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 65.9
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.58734 -0.62120 -0.03722  0.55772  2.26286 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.06884  0.2624  
    ##  Block      (Intercept) 0.38559  0.6210  
    ##  Residual               0.18937  0.4352  
    ## Number of obs: 40, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                   Estimate Std. Error      df t value Pr(>|t|)   
    ## (Intercept)        2.01128    0.31679 5.02968   6.349   0.0014 **
    ## Plot_treatmentSod  0.06957    0.21557 4.00004   0.323   0.7631   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Plt_trtmntS -0.340

``` r
AIC(mod4) ## 79.91075
```

    ## [1] 75.91075

``` r
## post-hoc

plot(mod4) ## moderately better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-7.png)<!-- -->

``` r
qqnorm(resid(mod4))
qqline(resid(mod4), col = "red")
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Plant%20LMM-8.png)<!-- -->

Model two is the best-fitting, but if we need to include nested random
effect then model 4 is the best-fitting.

``` r
anova(mod4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF DenDF F value Pr(>F)
    ## Plot_treatment 0.01972 0.01972     1     4  0.1041 0.7631

``` r
#### estimate marginal means for each treatment ####

emm_trt <- emmeans(mod4, ~ Plot_treatment)

## tukey-adjusted pairwise comparisons
pairs(emm_trt, adjust = "tukey")
```

    ##  contrast      estimate    SE df t.ratio p.value
    ##  Control - Sod  -0.0696 0.216  4  -0.323  0.7631
    ## 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger

``` r
## generate cld for figures
mod4_cld <- cld(emm_trt, Letters = letters)

# cleanup by removing the spaces in front of letters
mod4_cld$.group <- trimws(mod4_cld$.group)
```

Plot outcome with letters.

``` r
OS_plant_sum <- OnSod_plants %>%
  group_by(Plot_treatment) %>%
  summarise(Mean = mean(Plant_cover), SD = sd(Plant_cover)) %>%
  mutate(SE = SD/sqrt(20))

OS_plant_sum <- OS_plant_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

OS_plant_sum <- OS_plant_sum %>%
  left_join(
    mod4_cld %>% 
      dplyr::select(Plot_treatment, .group),
    by = "Plot_treatment"
  )

#### Plot ####

pub_palette_2 <- c(
  "Control" = "#ca0020",
  "Between_Control" = "#f4a582",
  "Between_Sod" = "#92c5de",
  "Sod" = "#0571b0"
)

plants_on <- ggplot() +
  ylim(-1, 25) +
  geom_jitter(data = OnSod_plants,
              aes(x = Plot_treatment, y = Plant_cover, color = Plot_treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = OS_plant_sum,
           aes(x = Plot_treatment, y = Mean, color = Plot_treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = OS_plant_sum,
                aes(x = Plot_treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = OS_plant_sum,
          inherit.aes = FALSE,
          x = OS_plant_sum$Plot_treatment,
          y = OS_plant_sum$ymax,
          label = OS_plant_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_2) +
  ylab("Plant Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Plant Cover in On-Sod Positions",
    color = NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

plants_on
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Plot%20for%20onSod%20LMM-1.png)<!-- -->

# 05. LMM for Plant Cover Between Sod Positions

``` r
#### Build LM for Plants ~ treatment + (1|Block/Plot) ####

btw.mod1 <- lmer(Plant_cover ~ Subplot_Treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ Subplot_Treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 161.8
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.2700 -0.4623 -0.1488  0.0649  3.4535 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  0.000   0.000   
    ##  Block      (Intercept)  9.811   3.132   
    ##  Residual               12.140   3.484   
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                      Estimate Std. Error     df t value Pr(>|t|)  
    ## (Intercept)             4.862      1.665  5.458   2.920   0.0297 *
    ## Subplot_TreatmentSod    0.902      1.272 24.000   0.709   0.4852  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Sbplt_TrtmS -0.382
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(btw.mod1) ## 169.8446
```

    ## [1] 171.8446

``` r
## post-hoc diagnostics 

# look at residuals vs. fitted
plot(btw.mod1) ## funnel-shaped residuals maybe?
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-1.png)<!-- -->

``` r
# assess residual normality
qqnorm(resid(btw.mod1))
qqline(resid(btw.mod1), col = "hotpink") ## tail at high end drifts off
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-2.png)<!-- -->

``` r
hist(Between_plants$Plant_cover) ## right-skew
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-3.png)<!-- -->

``` r
#### Try square root transform ####

btw.mod2 <- lmer(sqrt(Plant_cover) ~ Subplot_Treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ Subplot_Treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 67
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.4257 -0.4145 -0.1247  0.1901  2.5840 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.4795   0.6925  
    ##  Residual               0.3897   0.6243  
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                      Estimate Std. Error      df t value Pr(>|t|)   
    ## (Intercept)            2.0828     0.3491  4.9995   5.966  0.00189 **
    ## Subplot_TreatmentSod   0.1065     0.2280 24.0000   0.467  0.64461   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Sbplt_TrtmS -0.326
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(btw.mod2) ## 76.996
```

    ## [1] 76.99593

``` r
## post-hoc tests

plot(btw.mod2)
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-4.png)<!-- -->

``` r
qqnorm(resid(btw.mod2))
qqline(resid(btw.mod2), col = "orange") ## maybe worse? 
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-5.png)<!-- -->

``` r
#### Try asin(sqrt) for plant cover? ####

Between_plants <- Between_plants %>%
  mutate(plants_prop = Plant_cover/100) %>%
  mutate(asin_plants = asin(sqrt(plants_prop)))

btw.mod3 <- lmer(asin_plants ~ Subplot_Treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_plants ~ Subplot_Treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: -59.6
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.4026 -0.4174 -0.1301  0.1725  2.6733 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.000000 0.00000 
    ##  Block      (Intercept) 0.005095 0.07138 
    ##  Residual               0.004250 0.06519 
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                      Estimate Std. Error       df t value Pr(>|t|)   
    ## (Intercept)           0.21044    0.03609  5.02364   5.831  0.00206 **
    ## Subplot_TreatmentSod  0.01162    0.02381 24.00000   0.488  0.62983   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr)
    ## Sbplt_TrtmS -0.330
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests 

plot(btw.mod3) ## still a little clustered but okay
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-6.png)<!-- -->

``` r
qqnorm(resid(btw.mod3))
qqline(resid(btw.mod3), col = "purple")
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/LMM%20between%20sod%20plants-7.png)<!-- -->

Of these three, the untransformed data produce the best fit. Proceed
with that model.

``` r
anova(btw.mod1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                   Sum Sq Mean Sq NumDF DenDF F value Pr(>F)
    ## Subplot_Treatment  6.102   6.102     1    24  0.5026 0.4852

``` r
#### estimate marginal means for each treatment ####

btw.1.emm_trt <- emmeans(btw.mod1, ~ Subplot_Treatment)

## tukey-adjusted pairwise comparisons
pairs(btw.1.emm_trt, adjust = "tukey")
```

    ##  contrast      estimate   SE df t.ratio p.value
    ##  Control - Sod   -0.902 1.27  4  -0.709  0.5175
    ## 
    ## Degrees-of-freedom method: kenward-roger

``` r
## generate cld for figures
btw.1_cld <- cld(btw.1.emm_trt, Letters = letters)

# cleanup by removing the spaces in front of letters
btw.1_cld$.group <- trimws(btw.1_cld$.group)
```

Now plot the data.

``` r
btw_plant_sum <- Between_plants %>%
  group_by(Subplot_Treatment) %>%
  summarise(Mean = mean(Plant_cover), SD = sd(Plant_cover)) %>%
  mutate(SE = SD/sqrt(20))

btw_plant_sum <- btw_plant_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

btw_plant_sum <- btw_plant_sum %>%
  left_join(
    btw.1_cld %>% 
      dplyr::select(Subplot_Treatment, .group),
    by = "Subplot_Treatment"
  )

#### Plot ####

pub_palette_1 <- c(
  "Control" = "#a6611a",
  "Between_Control" = "#dfc27d",
  "Between_Sod" = "#80cdc1",
  "Sod" = "#018571"
)

plants_btw <- ggplot() +
  ylim(-1, 25) +
  geom_jitter(data = Between_plants,
              aes(x = Subplot_Treatment, y = Plant_cover, color = Subplot_Treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = btw_plant_sum,
           aes(x = Subplot_Treatment, y = Mean, color = Subplot_Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = btw_plant_sum,
                aes(x = Subplot_Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = btw_plant_sum,
          inherit.aes = FALSE,
          x = btw_plant_sum$Subplot_Treatment,
          y = btw_plant_sum$ymax,
          label = btw_plant_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = pub_palette_1) +
  ylab("Plant Cover (%)") +
  xlab(NULL) +
  labs(
    title = "Plant Cover in Between-Sod Positions",
    color = NULL) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

plants_btw
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Plot%20Between%20Sod%20LMM-1.png)<!-- -->

So, plant cover does not vary by treatment.

# 06. Plant cover in response to total bsc cover OnSod?

So, now we want to see whether % plant cover changes in response to %
total BSC cover BY TREATMENT, with a random effect for Block.

``` r
#### Start with Raw Data ####

reg1 <- lmer(Plant_cover ~ total_BSC_cover*Plot_treatment + (1|Block/Plot),
             data = OnSod_plants)

summary(reg1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ total_BSC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 189.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.49169 -0.61810 -0.08331  0.49577  2.48870 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 2.950    1.717   
    ##  Block      (Intercept) 7.662    2.768   
    ##  Residual               3.660    1.913   
    ## Number of obs: 40, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                    Estimate Std. Error        df t value
    ## (Intercept)                        4.349392   2.811975 28.805218   1.547
    ## total_BSC_cover                    0.002329   0.037475 33.568090   0.062
    ## Plot_treatmentSod                 -0.847009   3.068083 24.897316  -0.276
    ## total_BSC_cover:Plot_treatmentSod  0.016935   0.042227 32.235434   0.401
    ##                                   Pr(>|t|)
    ## (Intercept)                          0.133
    ## total_BSC_cover                      0.951
    ## Plot_treatmentSod                    0.785
    ## total_BSC_cover:Plot_treatmentSod    0.691
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) tt_BSC_ Plt_tS
    ## ttl_BSC_cvr -0.842               
    ## Plt_trtmntS -0.716  0.744        
    ## tt_BSC_:P_S  0.725 -0.861  -0.911

``` r
## post-hoc tests 

plot(reg1) ## funnel-shaped variance
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Total%20BSC%20reg-1.png)<!-- -->

``` r
qqnorm(resid(reg1))
qqline(resid(reg1), col = "blue") ## a few high values at high tail
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20Total%20BSC%20reg-2.png)<!-- -->

I actually think that this looks fairly good. What we want to do now is
to plot the predicted values and fitted line for each treatment.

``` r
## anova ##

anova(reg1) ## slope of total bsc and interaction is not significantly different from zero
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                 Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## total_BSC_cover                0.87579 0.87579     1 32.270  0.2393 0.6280
    ## Plot_treatment                 0.27895 0.27895     1 24.897  0.0762 0.7848
    ## total_BSC_cover:Plot_treatment 0.58869 0.58869     1 32.235  0.1608 0.6910

***NO significant differences or correlations***

``` r
set.seed(1995)

reg1.preds <- expand.grid(
  total_BSC_cover = seq(min(OnSod_plants$total_BSC_cover, na.rm = TRUE), ## generates 200 observations between min 
               max(OnSod_plants$total_BSC_cover, na.rm = TRUE), ## max of total_BSC_cover for each treatment level
               length.out = 200),
  Plot_treatment = levels(OnSod_plants$Plot_treatment)
)

reg1.preds$fit <- predict(reg1, newdata = reg1.preds, re.form = NA) ## re.form = NA suppresses individual block estimation

reg1.preds <- as.data.frame(reg1.preds)

#### calculate CIs (using boot.mer method from Sonderegger textbook) ####

  ## still use reg1.preds dataset generated above 

## function to generate the new predicted dataset

reg1.myStats <- function(reg1.star){
  out <- predict( reg1.star, newdata=reg1.preds, re.form=~0 )
  return(out)
}

## bootstrap the dataset

reg1.boot <- lme4::bootMer(reg1, FUN=reg1.myStats, nsim = 1000 )

## get CI from bootstrapped object 

reg1.CI <- confint( reg1.boot,  level=0.95, ci='bca') 
colnames(reg1.CI) <- c('ci.lwr','ci.upr') 
reg1.ConfData <- cbind(reg1.preds, reg1.CI)

#### plot ####

reg_total_on <- ggplot(OnSod_plants,
       aes(x = total_BSC_cover, y = Plant_cover)) +
  ylim(0, 25) +
  # xlim(-1,100) +
  geom_point(color = "black") +
  geom_ribbon(data = reg1.ConfData,
            aes(x = total_BSC_cover,
                ymin = pmax(ci.lwr, 0),   # <- truncate at 0
                ymax = ci.upr,
                fill = Plot_treatment,
                group = Plot_treatment),
            inherit.aes = FALSE,
            alpha = 0.25,
            colour = NA) +
  geom_line(data = reg1.ConfData,
            aes(x = total_BSC_cover, y = fit, group = Plot_treatment,
                colour = Plot_treatment),
            inherit.aes = FALSE,
            linewidth = .5) +
  ylab("Plant Cover (%)") +
  xlab("Total Biocrust Cover (%)") +
  scale_color_manual(values = pub_palette_2) +
  scale_fill_manual(values = pub_palette_2) +
  facet_wrap(~ Plot_treatment) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    axis.title.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    legend.position = "none"
  ) 

reg_total_on
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/predict%20values%20and%20plot%20total%20bsc%20for%20OnSod-1.png)<!-- -->

Okay, now we repeat the process with between-sod total BSC

# 07. Reg for total bsc between plots

``` r
#### Start with Raw Data ####

btw.reg1 <- lmer(Plant_cover ~ total_BSC_cover*Plot_treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.reg1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ total_BSC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 163.4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.3353 -0.4977 -0.2470  0.2666  2.5761 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev. 
    ##  Plot:Block (Intercept) 4.488e-15 6.699e-08
    ##  Block      (Intercept) 4.893e+00 2.212e+00
    ##  Residual               1.105e+01 3.324e+00
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                    Estimate Std. Error        df t value
    ## (Intercept)                        5.271240   3.710126 25.996876   1.421
    ## total_BSC_cover                   -0.006273   0.053210 24.360278  -0.118
    ## Plot_treatmentSod                  9.106082   4.763737 24.558344   1.912
    ## total_BSC_cover:Plot_treatmentSod -0.136488   0.073268 24.789275  -1.863
    ##                                   Pr(>|t|)  
    ## (Intercept)                         0.1673  
    ## total_BSC_cover                     0.9071  
    ## Plot_treatmentSod                   0.0677 .
    ## total_BSC_cover:Plot_treatmentSod   0.0744 .
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) tt_BSC_ Plt_tS
    ## ttl_BSC_cvr -0.936               
    ## Plt_trtmntS -0.699  0.703        
    ## tt_BSC_:P_S  0.653 -0.698  -0.966
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests 

plot(btw.reg1) ## looks okay
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-1.png)<!-- -->

``` r
qqnorm(resid(btw.reg1))
qqline(resid(btw.reg1), col = "blue") ## fit at upper end is poor
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-2.png)<!-- -->

``` r
#### square root transform response? ####

btw.reg2 <- lmer(sqrt(Plant_cover) ~ total_BSC_cover*Plot_treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.reg2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: 
    ## sqrt(Plant_cover) ~ total_BSC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 77.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.2517 -0.6812 -0.1350  0.3313  1.9246 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.3036   0.5510  
    ##  Residual               0.3750   0.6124  
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                    Estimate Std. Error        df t value
    ## (Intercept)                        2.187877   0.710020 25.826404   3.081
    ## total_BSC_cover                   -0.001610   0.009915 23.530147  -0.162
    ## Plot_treatmentSod                  1.322416   0.888716 23.696041   1.488
    ## total_BSC_cover:Plot_treatmentSod -0.020284   0.013687 23.875555  -1.482
    ##                                   Pr(>|t|)   
    ## (Intercept)                        0.00485 **
    ## total_BSC_cover                    0.87238   
    ## Plot_treatmentSod                  0.14994   
    ## total_BSC_cover:Plot_treatmentSod  0.15143   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) tt_BSC_ Plt_tS
    ## ttl_BSC_cvr -0.911               
    ## Plt_trtmntS -0.674  0.697        
    ## tt_BSC_:P_S  0.629 -0.691  -0.967
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hocs 

plot(btw.reg2) ## much better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-3.png)<!-- -->

``` r
qqnorm(resid(btw.reg2))
qqline(resid(btw.reg2), col = "purple") ## same issue at top end and now bottom is off
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-4.png)<!-- -->

``` r
#### sqrt bsc cover too? ####

btw.reg3 <- lmer(sqrt(Plant_cover) ~ sqrt(total_BSC_cover)*Plot_treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.reg3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ sqrt(total_BSC_cover) * Plot_treatment +  
    ##     (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 66.4
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.3225 -0.6549 -0.1571  0.3173  1.9375 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.2931   0.5414  
    ##  Residual               0.3724   0.6102  
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                          Estimate Std. Error        df t value
    ## (Intercept)                              2.064391   1.182037 24.996853   1.746
    ## sqrt(total_BSC_cover)                    0.002308   0.143449 23.244319   0.016
    ## Plot_treatmentSod                        2.540073   1.567000 23.942979   1.621
    ## sqrt(total_BSC_cover):Plot_treatmentSod -0.317948   0.198102 24.018731  -1.605
    ##                                         Pr(>|t|)  
    ## (Intercept)                                0.093 .
    ## sqrt(total_BSC_cover)                      0.987  
    ## Plot_treatmentSod                          0.118  
    ## sqrt(total_BSC_cover):Plot_treatmentSod    0.122  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) sq(_BSC_) Plt_tS
    ## sqrt(_BSC_) -0.970                 
    ## Plt_trtmntS -0.718  0.726          
    ## s(_BSC_):P_  0.697 -0.719    -0.990
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hocs 

plot(btw.reg3) ## much better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-5.png)<!-- -->

``` r
qqnorm(resid(btw.reg3))
qqline(resid(btw.reg3), col = "hotpink") ## worse
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/BetweenSod%20Total%20BSC%20reg-6.png)<!-- -->

For now keep to untransformed data? Fit is not awful. Proceed with btw1.

***Treatment (Sod) and Total_BSC_cover $x$ Sod are marginally
significant ***

``` r
## anova

anova(btw.reg1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## total_BSC_cover                42.272  42.272     1 25.684  3.8252 0.06145 .
    ## Plot_treatment                 40.380  40.380     1 24.558  3.6540 0.06767 .
    ## total_BSC_cover:Plot_treatment 38.350  38.350     1 24.789  3.4702 0.07437 .
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## pred grid

btw1.preds <- expand.grid(
  total_BSC_cover = seq(min(Between_plants$total_BSC_cover, na.rm = TRUE),
               max(Between_plants$total_BSC_cover, na.rm = TRUE),
               length.out = 200),
  Plot_treatment = levels(Between_plants$Plot_treatment)
)

btw1.preds$fit <- predict(btw.reg1, newdata = btw1.preds, re.form = NA) ## re.form = NA suppresses individual block estimation

btw1.preds <- as.data.frame(btw1.preds)

#### calculate CIs (using boot.mer method from Sonderegger textbook) ####

  ## still use btw1.preds dataset generated above 

## function to generate the new predicted dataset

btw1.myStats <- function(btw1.star){
  out <- predict( btw1.star, newdata=btw1.preds, re.form=~0 )
  return(out)
}

## bootstrap the dataset

btw1.boot <- lme4::bootMer(btw.reg1, FUN=btw1.myStats, nsim = 1000 )

## get CI from bootstrapped object 

btw1.CI <- confint( btw1.boot,  level=0.95, ci='bca') 
colnames(btw1.CI) <- c('ci.lwr','ci.upr') 
btw1.ConfData <- cbind(btw1.preds, btw1.CI)

#### plot ####

reg_total_btw <- ggplot(Between_plants, aes(x = total_BSC_cover, y = Plant_cover)) +
  ylim(0, 25) +
  # xlim(-1,100) +
  geom_point(color = "black") +
  geom_ribbon(data = btw1.ConfData,
            aes(x = total_BSC_cover,
                ymin = pmax(ci.lwr, 0),   # <- truncate at 0
                ymax = ci.upr,
                fill = Plot_treatment,
                group = Plot_treatment),
            inherit.aes = FALSE,
            alpha = 0.25,
            colour = NA) +
  geom_line(data = btw1.ConfData,
            aes(x = total_BSC_cover, y = fit, group = Plot_treatment,
                colour = Plot_treatment),
            inherit.aes = FALSE,
            linewidth = 0.5) +
  ylab("Plant Cover (%)") +
  xlab("Total Biocrust Cover (%)") +
  scale_color_manual(values = pub_palette_1) +
  scale_fill_manual(values = pub_palette_1) +
  facet_wrap(~ Plot_treatment) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    axis.title.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    legend.position = "none"
  ) 

reg_total_btw
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/predict%20values%20and%20plot%20total%20bsc%20for%20Betweens-1.png)<!-- -->

Now we can look at late-successional biocrust cover.

# 08. Plant/LSBC relationship OnSods

``` r
#### Start with Raw Data ####

ls1 <- lmer(Plant_cover ~ LSBC_cover*Plot_treatment + (1|Block/Plot),
             data = OnSod_plants)

summary(ls1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ LSBC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: OnSod_plants
    ## 
    ## REML criterion at convergence: 188.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.5617 -0.6311 -0.1189  0.4972  2.5006 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 3.203    1.790   
    ##  Block      (Intercept) 7.127    2.670   
    ##  Residual               3.538    1.881   
    ## Number of obs: 40, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                               Estimate Std. Error        df t value Pr(>|t|)  
    ## (Intercept)                   4.568224   1.554132  6.529432   2.939   0.0235 *
    ## LSBC_cover                   -0.007564   0.043794 32.156153  -0.173   0.8640  
    ## Plot_treatmentSod            -0.917738   1.668154  9.830847  -0.550   0.5945  
    ## LSBC_cover:Plot_treatmentSod  0.037285   0.048904 31.977772   0.762   0.4514  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) LSBC_c Plt_tS
    ## LSBC_cover  -0.267              
    ## Plt_trtmntS -0.379  0.239       
    ## LSBC_cv:P_S  0.237 -0.888 -0.486

``` r
## post-hoc tests 

plot(ls1) ## slight funnel shape here, too
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20LSBC%20reg-1.png)<!-- -->

``` r
qqnorm(resid(ls1))
qqline(resid(ls1), col = "blue") ## a few high values at high tail
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/OnSod%20LSBC%20reg-2.png)<!-- -->

I’m gonna say that’s good enough based on previous acceptable models.

``` r
## anova 

anova(ls1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                            Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## LSBC_cover                0.70787 0.70787     1 31.265  0.2001 0.6578
    ## Plot_treatment            1.07097 1.07097     1  9.831  0.3027 0.5945
    ## LSBC_cover:Plot_treatment 2.05685 2.05685     1 31.978  0.5813 0.4514

``` r
## preds

ls1.preds <- expand.grid(
  LSBC_cover = seq(min(OnSod_plants$LSBC_cover, na.rm = TRUE),
               max(OnSod_plants$LSBC_cover, na.rm = TRUE),
               length.out = 200),
  Plot_treatment = levels(OnSod_plants$Plot_treatment)
)

ls1.preds$fit <- predict(ls1, newdata = ls1.preds, re.form = NA) ## re.form = NA suppresses individual block estimation

ls1.preds <- as.data.frame(ls1.preds)

#### calculate CIs (using boot.mer method from Sonderegger textbook) ####

  ## still use btw1.preds dataset generated above 

## function to generate the new predicted dataset

ls1.myStats <- function(ls1.star){
  out <- predict( ls1.star, newdata=ls1.preds, re.form=~0 )
  return(out)
}

## bootstrap the dataset

ls1.boot <- lme4::bootMer(ls1, FUN=ls1.myStats, nsim = 1000 )

## get CI from bootstrapped object 

ls1.CI <- confint( ls1.boot,  level=0.95, ci='bca') 
colnames(ls1.CI) <- c('ci.lwr','ci.upr') 
ls1.ConfData <- cbind(ls1.preds, ls1.CI)

#### plot ####

reg_ls_on <- ggplot(OnSod_plants,
       aes(x = LSBC_cover, y = Plant_cover)) +
  ylim(0,25) +
  #  xlim(-1,100) +
  geom_point(color = "black") +
  geom_ribbon(data = ls1.ConfData,
            aes(x = LSBC_cover,
                ymin = pmax(ci.lwr, 0),   # <- truncate at 0
                ymax = ci.upr,
                fill = Plot_treatment,
                group = Plot_treatment),
            inherit.aes = FALSE,
            alpha = 0.25,
            colour = NA) +
  geom_line(data = ls1.ConfData,
            aes(x = LSBC_cover, y = fit, group = Plot_treatment,
                colour = Plot_treatment),
            inherit.aes = FALSE,
            linewidth = 0.5) +
  ylab("Plant Cover (%)") +
  xlab("Late-Successional Biocrust Cover (%)") +
  scale_color_manual(values = pub_palette_2) +
  scale_fill_manual(values = pub_palette_2) +
  facet_wrap(~ Plot_treatment) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    axis.title.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    legend.position = "none"
  ) 

reg_ls_on
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/predict%20values%20and%20plot%20lsbc%20for%20OnSod-1.png)<!-- -->

Last one is late-successional cover vs. plants between sods.

# 09. Late-Successional Biocrust Cover vs. Plants Between Sods

``` r
#### Start with Raw Data ####

ls.btw.1 <- lmer(Plant_cover ~ LSBC_cover*Plot_treatment + (1|Block/Plot),
             data = Between_plants)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.btw.1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ LSBC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: Between_plants
    ## 
    ## REML criterion at convergence: 164.2
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.1310 -0.5121 -0.1229  0.4092  3.4009 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept)  0.000   0.000   
    ##  Block      (Intercept)  6.487   2.547   
    ##  Residual               11.657   3.414   
    ## Number of obs: 30, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                              Estimate Std. Error       df t value Pr(>|t|)  
    ## (Intercept)                   3.65577    1.65055  8.80214   2.215   0.0547 .
    ## LSBC_cover                    0.12662    0.08462 23.11840   1.496   0.1481  
    ## Plot_treatmentSod             3.72180    1.81198 24.07967   2.054   0.0510 .
    ## LSBC_cover:Plot_treatmentSod -0.23233    0.10974 25.00158  -2.117   0.0444 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) LSBC_c Plt_tS
    ## LSBC_cover  -0.488              
    ## Plt_trtmntS -0.493  0.478       
    ## LSBC_cv:P_S  0.394 -0.807 -0.708
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests 

plot(ls.btw.1) ## looks okay
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/reg%20for%20LSBC%20between-1.png)<!-- -->

``` r
qqnorm(resid(ls.btw.1))
qqline(resid(ls.btw.1), col = "blue") ## fit is decent (a few outliers)
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/reg%20for%20LSBC%20between-2.png)<!-- -->

``` r
#### run anova ####

anova(ls.btw.1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## LSBC_cover                 0.476   0.476     1 23.442  0.0408 0.84159  
    ## Plot_treatment            49.179  49.179     1 24.080  4.2189 0.05099 .
    ## LSBC_cover:Plot_treatment 52.246  52.246     1 25.002  4.4820 0.04438 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### get r-squared ####

library(performance)

r2(ls.btw.1)
```

    ## Warning: Can't compute random effect variances. Some variance components equal
    ##   zero. Your model may suffer from singularity (see `?lme4::isSingular`
    ##   and `?performance::check_singularity`).
    ##   Solution: Respecify random structure! You may also decrease the
    ##   `tolerance` level to enforce the calculation of random effect variances.

    ## Random effect variances not available. Returned R2 does not account for random effects.

    ## # R2 for Mixed Models
    ## 
    ##   Conditional R2: NA
    ##      Marginal R2: 0.185

Plot and get predicted values.

``` r
## anova

anova(ls.btw.1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## LSBC_cover                 0.476   0.476     1 23.442  0.0408 0.84159  
    ## Plot_treatment            49.179  49.179     1 24.080  4.2189 0.05099 .
    ## LSBC_cover:Plot_treatment 52.246  52.246     1 25.002  4.4820 0.04438 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## preds

ls.btw.preds <- expand.grid(
  LSBC_cover = seq(min(Between_plants$LSBC_cover, na.rm = TRUE),
               max(Between_plants$LSBC_cover, na.rm = TRUE),
               length.out = 200),
  Plot_treatment = levels(Between_plants$Plot_treatment)
)

ls.btw.preds$fit <- predict(ls.btw.1, newdata = ls.btw.preds, re.form = NA) ## re.form = NA suppresses individual block estimation

ls.btw.preds <- as.data.frame(ls.btw.preds)

#### calculate CIs (using boot.mer method from Sonderegger textbook) ####

  ## still use btw1.preds dataset generated above 

## function to generate the new predicted dataset

ls.btw.myStats <- function(ls.btw.star){
  out <- predict( ls.btw.star, newdata=ls.btw.preds, re.form=~0 )
  return(out)
}

## bootstrap the dataset

ls.btw.boot <- lme4::bootMer(ls.btw.1, FUN=ls.btw.myStats, nsim = 1000 )

## get CI from bootstrapped object 

ls.btw.CI <- confint( ls.btw.boot,  level=0.95, ci='bca') 
colnames(ls.btw.CI) <- c('ci.lwr','ci.upr') 
ls.btw.ConfData <- cbind(ls.btw.preds, ls.btw.CI)

#### plot ####

reg_ls_btw <- ggplot(Between_plants,
       aes(x = LSBC_cover, y = Plant_cover)) +
  ylim(0,25) +
  # xlim(-1,100) +
  geom_point(color = "black") +
  geom_ribbon(data = ls.btw.ConfData,
            aes(x = LSBC_cover,
                ymin = pmax(ci.lwr, 0),   # <- truncate at 0
                ymax = ci.upr,
                fill = Plot_treatment,
                group = Plot_treatment),
            inherit.aes = FALSE,
            alpha = 0.25,
            colour = NA) +
  geom_line(data = ls.btw.ConfData,
            aes(x = LSBC_cover, y = fit, group = Plot_treatment,
                colour = Plot_treatment),
            inherit.aes = FALSE,
            linewidth = 0.5) +
  ylab("Plant Cover (%)") +
  xlab("Late-Successional Biocrust Cover (%)") +
  scale_color_manual(values = pub_palette_1) +
  scale_fill_manual(values = pub_palette_1) +
  facet_wrap(~ Plot_treatment) +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    axis.title.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    legend.position = "none"
  ) 

reg_ls_btw
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/predict%20values%20and%20plot%20LSBC%20for%20Betweens-1.png)<!-- -->

# 10. Stitch Plants-On and Plants-Between Plots

``` r
plants_trt <- plot_grid(
  plants_on,
  plants_btw,
  labels = c("A", "B"),
  ncol = 1,
  align = "hv"
)

plants_trt
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Plants%20TRT%20graph-1.png)<!-- -->

# 11. Stitch plant/crust plots together

``` r
plants_bsc_all <- plot_grid(
  reg_ls_on,
  reg_ls_btw,
  reg_total_on,
  reg_total_btw,
  labels = c("A", "B", "C", "D"),
  ncol = 2,
  align = "hv"
)

plants_bsc_all
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Plants%20BSC%20graphs-1.png)<!-- -->

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/plants_bsc_regs.pdf", plot = plants_bsc_all, width = 12, height = 10)
```

In terms of significance, there are no significant predictors for A, but
in B, Treatment(Sod) (p \< 0.1) and Treatment(Sod) $x$ Total BSC cover
(p \< 0.05) are significant. For C there are no significant terms. In D,
Treatment(Sod) (p \< 0.1) and Treatment(Sod) $x$ Total BSC cover (p \<
0.1) are significant.

# 12. Remove outlier from between-sod plots and rerun total and LSBC analyses

There is one outlier in the between-sod plant cover data that seems like
it might be causing problems.

``` r
ggplot(Between_plants, aes(y = Plant_cover, fill = Plot_treatment)) +
  geom_boxplot() ## single outlier at ~22
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Filter%20outlier%20out-1.png)<!-- -->

``` r
between_plants_filt <- Between_plants %>%
  filter(Plant_cover < 20)

ggplot(between_plants_filt, aes(y = Plant_cover, fill = Plot_treatment)) +
  geom_boxplot() ## removed successfully
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/Filter%20outlier%20out-2.png)<!-- -->

## Run LSBC between with outlier removed

``` r
ls.btw.rem <- lmer(Plant_cover ~ LSBC_cover*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.btw.rem)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ LSBC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 139.9
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.7458 -0.3896 -0.0337  0.4441  1.7797 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.000    0.000   
    ##  Block      (Intercept) 3.857    1.964   
    ##  Residual               5.313    2.305   
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                              Estimate Std. Error       df t value Pr(>|t|)  
    ## (Intercept)                   3.70458    1.19307  7.45629   3.105   0.0159 *
    ## LSBC_cover                    0.12150    0.05729 21.70702   2.121   0.0456 *
    ## Plot_treatmentSod             2.13448    1.25935 22.45712   1.695   0.1039  
    ## LSBC_cover:Plot_treatmentSod -0.18812    0.07499 23.38096  -2.509   0.0195 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) LSBC_c Plt_tS
    ## LSBC_cover  -0.457              
    ## Plt_trtmntS -0.452  0.472       
    ## LSBC_cv:P_S  0.368 -0.804 -0.712
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
anova(ls.btw.rem) ## remains significant 
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## LSBC_cover                 3.238   3.238     1 21.923  0.6094 0.44336  
    ## Plot_treatment            15.262  15.262     1 22.457  2.8727 0.10392  
    ## LSBC_cover:Plot_treatment 33.433  33.433     1 23.381  6.2931 0.01949 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests 

plot(ls.btw.rem) ## looks okay
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
qqnorm(resid(ls.btw.rem))
qqline(resid(ls.btw.rem), col = "blue") ## fit looking a little worse -- squirrelly at tails? 
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-2.png)<!-- -->

``` r
#### try a sqrt transform of response? ####

ls.btw.rem2 <- lmer(sqrt(Plant_cover) ~ LSBC_cover*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.btw.rem2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ LSBC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 65.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.7394 -0.4025  0.0125  0.5604  1.6065 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.2378   0.4877  
    ##  Residual               0.2606   0.5105  
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                              Estimate Std. Error       df t value Pr(>|t|)    
    ## (Intercept)                   1.86233    0.28214  6.88794   6.601 0.000326 ***
    ## LSBC_cover                    0.02315    0.01271 21.59276   1.821 0.082518 .  
    ## Plot_treatmentSod             0.46681    0.27990 22.23996   1.668 0.109382    
    ## LSBC_cover:Plot_treatmentSod -0.04048    0.01670 23.03729  -2.423 0.023645 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) LSBC_c Plt_tS
    ## LSBC_cover  -0.429              
    ## Plt_trtmntS -0.423  0.473       
    ## LSBC_cv:P_S  0.345 -0.803 -0.714
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests 

plot(ls.btw.rem2) ## looks okay
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-3.png)<!-- -->

``` r
qqnorm(resid(ls.btw.rem2))
qqline(resid(ls.btw.rem2), col = "purple") ## actually somewhat better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-4.png)<!-- -->

``` r
#### sqrt transform lsbc cover, too ####

ls.btw.rem3 <- lmer(sqrt(Plant_cover) ~ sqrt(LSBC_cover)*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(ls.btw.rem3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ sqrt(LSBC_cover) * Plot_treatment + (1 |  
    ##     Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 56.1
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.84178 -0.64716  0.04131  0.57541  1.50894 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.1953   0.4419  
    ##  Residual               0.2483   0.4983  
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                    Estimate Std. Error       df t value
    ## (Intercept)                         1.73052    0.29292 10.33925   5.908
    ## sqrt(LSBC_cover)                    0.14508    0.07156 22.10057   2.027
    ## Plot_treatmentSod                   0.83531    0.35454 23.49134   2.356
    ## sqrt(LSBC_cover):Plot_treatmentSod -0.30228    0.10563 24.12824  -2.862
    ##                                    Pr(>|t|)    
    ## (Intercept)                        0.000131 ***
    ## sqrt(LSBC_cover)                   0.054850 .  
    ## Plot_treatmentSod                  0.027171 *  
    ## sqrt(LSBC_cover):Plot_treatmentSod 0.008573 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) sq(LSBC_) Plt_tS
    ## sqrt(LSBC_) -0.593                 
    ## Plt_trtmntS -0.491  0.559          
    ## s(LSBC_):P_  0.445 -0.751    -0.844
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
anova(ls.btw.rem3) ## also remains significant here. 
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                  Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)
    ## sqrt(LSBC_cover)                0.00409 0.00409     1 22.014  0.0165 0.899083
    ## Plot_treatment                  1.37815 1.37815     1 23.491  5.5509 0.027171
    ## sqrt(LSBC_cover):Plot_treatment 2.03310 2.03310     1 24.128  8.1889 0.008573
    ##                                   
    ## sqrt(LSBC_cover)                  
    ## Plot_treatment                  * 
    ## sqrt(LSBC_cover):Plot_treatment **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests 

plot(ls.btw.rem3) ## looks improved
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-5.png)<!-- -->

``` r
qqnorm(resid(ls.btw.rem3))
qqline(resid(ls.btw.rem3), col = "hotpink") ## best fit
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-4-6.png)<!-- -->

So, for LSBC, no matter how you slice it, the effect of lsbc\*treatment
remains significant. Effect is not just due to outlier; outlier is a
valid observation, so I think we should keep it in.

## Run total biocrust between with outlier removed

``` r
btw.rem1 <- lmer(Plant_cover ~ total_BSC_cover*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.rem1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Plant_cover ~ total_BSC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 145.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -1.3280 -0.3949 -0.2150  0.1827  2.2281 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.000    0.000   
    ##  Block      (Intercept) 4.668    2.161   
    ##  Residual               6.456    2.541   
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                    Estimate Std. Error        df t value
    ## (Intercept)                        5.011818   2.925242 24.940492   1.713
    ## total_BSC_cover                   -0.002297   0.041111 22.649554  -0.056
    ## Plot_treatmentSod                  2.373369   3.950897 22.486035   0.601
    ## total_BSC_cover:Plot_treatmentSod -0.039294   0.060247 22.694502  -0.652
    ##                                   Pr(>|t|)  
    ## (Intercept)                         0.0991 .
    ## total_BSC_cover                     0.9559  
    ## Plot_treatmentSod                   0.5540  
    ## total_BSC_cover:Plot_treatmentSod   0.5208  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) tt_BSC_ Plt_tS
    ## ttl_BSC_cvr -0.917               
    ## Plt_trtmntS -0.616  0.631        
    ## tt_BSC_:P_S  0.581 -0.633  -0.971
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
anova(btw.rem1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## total_BSC_cover                3.0204  3.0204     1 23.881  0.4679 0.5006
    ## Plot_treatment                 2.3297  2.3297     1 22.486  0.3609 0.5540
    ## total_BSC_cover:Plot_treatment 2.7462  2.7462     1 22.695  0.4254 0.5208

``` r
## post-hoc tests

plot(btw.rem1) ## looks fine
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
qqnorm(resid(btw.rem1))
qqline(resid(btw.rem1), col = "hotpink") ## fit is poor
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-2.png)<!-- -->

``` r
#### sqrt plant cover ####

btw.rem2 <- lmer(sqrt(Plant_cover) ~ total_BSC_cover*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.rem2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: 
    ## sqrt(Plant_cover) ~ total_BSC_cover * Plot_treatment + (1 | Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 70.7
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.48963 -0.36310 -0.08839  0.25865  1.91287 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.2979   0.5458  
    ##  Residual               0.3094   0.5562  
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error         df t value
    ## (Intercept)                        2.1298228  0.6543406 24.7329258   3.255
    ## total_BSC_cover                   -0.0007203  0.0090419 22.3297440  -0.080
    ## Plot_treatmentSod                  0.5117953  0.8685748 22.2031663   0.589
    ## total_BSC_cover:Plot_treatmentSod -0.0086523  0.0132525 22.3743204  -0.653
    ##                                   Pr(>|t|)   
    ## (Intercept)                        0.00328 **
    ## total_BSC_cover                    0.93722   
    ## Plot_treatmentSod                  0.56165   
    ## total_BSC_cover:Plot_treatmentSod  0.52049   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) tt_BSC_ Plt_tS
    ## ttl_BSC_cvr -0.901               
    ## Plt_trtmntS -0.603  0.628        
    ## tt_BSC_:P_S  0.568 -0.630  -0.971
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests

plot(btw.rem2) ## looks fine
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-3.png)<!-- -->

``` r
qqnorm(resid(btw.rem2))
qqline(resid(btw.rem2), col = "purple") ## not any better
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-4.png)<!-- -->

``` r
#### sqrt bsc cover too ####

btw.rem3 <- lmer(sqrt(Plant_cover) ~ sqrt(total_BSC_cover)*Plot_treatment + (1|Block/Plot),
             data = between_plants_filt)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(btw.rem3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(Plant_cover) ~ sqrt(total_BSC_cover) * Plot_treatment +  
    ##     (1 | Block/Plot)
    ##    Data: between_plants_filt
    ## 
    ## REML criterion at convergence: 60.1
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.47862 -0.31552 -0.07261  0.24921  1.91095 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  Plot:Block (Intercept) 0.0000   0.0000  
    ##  Block      (Intercept) 0.2956   0.5437  
    ##  Residual               0.3107   0.5574  
    ## Number of obs: 29, groups:  Plot:Block, 10; Block, 5
    ## 
    ## Fixed effects:
    ##                                          Estimate Std. Error        df t value
    ## (Intercept)                              2.006641   1.087712 24.018829   1.845
    ## sqrt(total_BSC_cover)                    0.009536   0.131456 22.050907   0.073
    ## Plot_treatmentSod                        1.052338   1.554687 22.409541   0.677
    ## sqrt(total_BSC_cover):Plot_treatmentSod -0.137860   0.195256 22.487499  -0.706
    ##                                         Pr(>|t|)  
    ## (Intercept)                               0.0774 .
    ## sqrt(total_BSC_cover)                     0.9428  
    ## Plot_treatmentSod                         0.5054  
    ## sqrt(total_BSC_cover):Plot_treatmentSod   0.4874  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) sq(_BSC_) Plt_tS
    ## sqrt(_BSC_) -0.966                 
    ## Plt_trtmntS -0.645  0.655          
    ## s(_BSC_):P_  0.630 -0.653    -0.991
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hocs

plot(btw.rem3) ## looks fine
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-5.png)<!-- -->

``` r
qqnorm(resid(btw.rem3))
qqline(resid(btw.rem3), col = "green") ## still bad, just use OG data. 
```

![](Plant_Biocrust_Analysis_Sods_files/figure-gfm/unnamed-chunk-5-6.png)<!-- -->

# 13. Corrall all anova comparisons together for quick access

## Outlier Inclusive Models

``` r
## Total on
anova(reg1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                 Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## total_BSC_cover                0.87579 0.87579     1 32.270  0.2393 0.6280
    ## Plot_treatment                 0.27895 0.27895     1 24.897  0.0762 0.7848
    ## total_BSC_cover:Plot_treatment 0.58869 0.58869     1 32.235  0.1608 0.6910

``` r
anova(reg1) %>% 
  as.data.frame() %>% 
  write.csv(file = "/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/F-Tables/reg1_anova.csv")

## Total between
anova(btw.reg1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## total_BSC_cover                42.272  42.272     1 25.684  3.8252 0.06145 .
    ## Plot_treatment                 40.380  40.380     1 24.558  3.6540 0.06767 .
    ## total_BSC_cover:Plot_treatment 38.350  38.350     1 24.789  3.4702 0.07437 .
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
anova(btw.reg1) %>% 
  as.data.frame() %>% 
  write.csv(file = "/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/F-Tables/btw.reg1_anova.csv")

## LSBC on
anova(ls1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                            Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## LSBC_cover                0.70787 0.70787     1 31.265  0.2001 0.6578
    ## Plot_treatment            1.07097 1.07097     1  9.831  0.3027 0.5945
    ## LSBC_cover:Plot_treatment 2.05685 2.05685     1 31.978  0.5813 0.4514

``` r
anova(ls1) %>% 
  as.data.frame() %>% 
  write.csv(file = "/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/F-Tables/ls1_anova.csv")

## LSBC between
anova(ls.btw.1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## LSBC_cover                 0.476   0.476     1 23.442  0.0408 0.84159  
    ## Plot_treatment            49.179  49.179     1 24.080  4.2189 0.05099 .
    ## LSBC_cover:Plot_treatment 52.246  52.246     1 25.002  4.4820 0.04438 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
anova(ls.btw.1) %>% 
  as.data.frame() %>% 
  write.csv(file = "/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/F-Tables/ls.btw.1_anova.csv")
```

Easy access to comparison with outliers removed:

## Outliers excluded

``` r
## total between 
anova(btw.rem1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                                Sum Sq Mean Sq NumDF  DenDF F value Pr(>F)
    ## total_BSC_cover                3.0204  3.0204     1 23.881  0.4679 0.5006
    ## Plot_treatment                 2.3297  2.3297     1 22.486  0.3609 0.5540
    ## total_BSC_cover:Plot_treatment 2.7462  2.7462     1 22.695  0.4254 0.5208

``` r
## LSBC between 
anova(ls.btw.rem)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                           Sum Sq Mean Sq NumDF  DenDF F value  Pr(>F)  
    ## LSBC_cover                 3.238   3.238     1 21.923  0.6094 0.44336  
    ## Plot_treatment            15.262  15.262     1 22.457  2.8727 0.10392  
    ## LSBC_cover:Plot_treatment 33.433  33.433     1 23.381  6.2931 0.01949 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
