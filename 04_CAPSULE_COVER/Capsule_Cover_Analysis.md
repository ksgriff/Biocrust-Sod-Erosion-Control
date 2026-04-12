Capsule_Cover_Analysis
================
Keven Griffen
2026-04-12

\##00.a Data Uploads

``` r
## Raw data file 
data <- read.csv("01_DATA_FILES/CAPSULE_DATA.csv")
```

\##00.b Load Packages

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.0     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.2     ✔ tibble    3.3.0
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

\#01. Analysis Approach

1.  Prep and clean data. Compile scripts into one document; make
    summarizations and compilation steps clean and replicable.
2.  Data exploration following Zuur et al. (2008) to assess
    appropriateness of statistical approach.
3.  Data transformations as necessary
4.  **Analysis**: 4a. Linear Mixed models for % Total Biocrust and %
    LSBC 1. Start with linear, gaussian models, increase complexity if
    needed 4b. Poisson GLMM for Seedling Counts

\#02. Data Prep and Cleaning

There are some pre-computed total columns in the dataset already, but
there are errors. We need: 1. A Late_Successional Biocrust Cover Column
(all biocrust elements)

There are also some inconsistencies in the naming of the Plot column,
likely from Excel drag-and-drop problems. Fix those too.

``` r
data <- data %>%
  mutate(LSBC = dark.cyano + lichen + moss) 

#### Calculate percent covers ####

data <- data %>%
  mutate(lsbc_cover = (LSBC/total.points)*100) %>%
  mutate(lc_cover = (light.cyano/total.points)*100) 

#### Check data structure, convert factors where needed ####

str(data)
```

    ## 'data.frame':    90 obs. of  27 variables:
    ##  $ Date                     : chr  "3/23/24" "3/23/24" "3/23/24" "3/23/24" ...
    ##  $ Block                    : int  1 1 1 2 2 2 3 3 3 4 ...
    ##  $ Plot                     : chr  "P1-b1" "P2-p2" "P3-c3" "P1-c4" ...
    ##  $ Treatmentcode            : chr  "b" "p" "c" "c" ...
    ##  $ Treatment                : chr  "broadcast" "pellet" "control" "control" ...
    ##  $ bare.soil                : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ dark.cyano               : num  1 4 0 0 1 4 0 2 0 2 ...
    ##  $ lichen                   : num  0 0 0 0 0 0 0.5 0.5 0 0.5 ...
    ##  $ Bamu                     : int  14 12 0 0 1 6 5 4 0 0 ...
    ##  $ moss                     : num  0 0 0 0 0 0 0 0.5 0 0 ...
    ##  $ light.cyano              : int  23 21 25 25 23 22 26 20 24 22 ...
    ##  $ gravel.1mm.2mm           : int  0 1 0 0 1 1 1 0 0 2 ...
    ##  $ ss.2mm.10mm              : int  1 0 0 0 0 0 0 0 1 0 ...
    ##  $ ms.10mm.30mm             : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ TotalBiocrustHabitat     : num  24 25 25 25 24 26 26.5 23 24 22 ...
    ##  $ total.points             : num  25 26 25 25 25 27 27.5 23 25 24 ...
    ##  $ X                        : logi  NA NA NA NA NA NA ...
    ##  $ Total_rock_pts_Litter_Pts: int  1 1 0 0 1 1 1 0 1 2 ...
    ##  $ LCyanoCover              : num  95.8 84 100 100 95.8 ...
    ##  $ LSB_Pts                  : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ LSBcover                 : num  4.17 16 0 0 4.17 ...
    ##  $ Biocrust_richness        : int  2 2 1 1 2 2 2 4 1 3 ...
    ##  $ Plant_cover              : int  8 6 6 5 5 5 6 6 5 6 ...
    ##  $ BAMUseedlings            : int  14 12 0 0 1 6 5 4 0 0 ...
    ##  $ LSBC                     : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ lsbc_cover               : num  4 15.4 0 0 4 ...
    ##  $ lc_cover                 : num  92 80.8 100 100 92 ...

``` r
## create a season factor

data <- data %>%
  mutate(Season = case_when(Date == "3/23/24" ~ "March_2024",
                            Date == "10/27/24" ~ "Oct_2024",
                            Date == "3/22/25" ~ "March_2025"))

data$Season <- factor(data$Season)
levels(data$Season)
```

    ## [1] "March_2024" "March_2025" "Oct_2024"

``` r
data <- data %>%
  mutate(Season = fct_relevel(Season,"March_2024", "Oct_2024", "March_2025")) %>%
  mutate(Season = fct_recode(Season, "March 2024" = "March_2024",
                                      "October 2024" = "Oct_2024",
                                      "March 2025" = "March_2025"))

## fix naming of plots per block

data <- data %>%
  mutate(plot_fixed = paste0("p", Block, "_", Treatmentcode))

## Assign Block, Plot, and Treatment as factors

data <- data %>%
  mutate(Block = factor(Block),
         plot_fixed = factor(plot_fixed),
         Treatment = factor(Treatment))

str(data)
```

    ## 'data.frame':    90 obs. of  29 variables:
    ##  $ Date                     : chr  "3/23/24" "3/23/24" "3/23/24" "3/23/24" ...
    ##  $ Block                    : Factor w/ 10 levels "1","2","3","4",..: 1 1 1 2 2 2 3 3 3 4 ...
    ##  $ Plot                     : chr  "P1-b1" "P2-p2" "P3-c3" "P1-c4" ...
    ##  $ Treatmentcode            : chr  "b" "p" "c" "c" ...
    ##  $ Treatment                : Factor w/ 3 levels "broadcast","control",..: 1 3 2 2 1 3 1 3 2 2 ...
    ##  $ bare.soil                : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ dark.cyano               : num  1 4 0 0 1 4 0 2 0 2 ...
    ##  $ lichen                   : num  0 0 0 0 0 0 0.5 0.5 0 0.5 ...
    ##  $ Bamu                     : int  14 12 0 0 1 6 5 4 0 0 ...
    ##  $ moss                     : num  0 0 0 0 0 0 0 0.5 0 0 ...
    ##  $ light.cyano              : int  23 21 25 25 23 22 26 20 24 22 ...
    ##  $ gravel.1mm.2mm           : int  0 1 0 0 1 1 1 0 0 2 ...
    ##  $ ss.2mm.10mm              : int  1 0 0 0 0 0 0 0 1 0 ...
    ##  $ ms.10mm.30mm             : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ TotalBiocrustHabitat     : num  24 25 25 25 24 26 26.5 23 24 22 ...
    ##  $ total.points             : num  25 26 25 25 25 27 27.5 23 25 24 ...
    ##  $ X                        : logi  NA NA NA NA NA NA ...
    ##  $ Total_rock_pts_Litter_Pts: int  1 1 0 0 1 1 1 0 1 2 ...
    ##  $ LCyanoCover              : num  95.8 84 100 100 95.8 ...
    ##  $ LSB_Pts                  : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ LSBcover                 : num  4.17 16 0 0 4.17 ...
    ##  $ Biocrust_richness        : int  2 2 1 1 2 2 2 4 1 3 ...
    ##  $ Plant_cover              : int  8 6 6 5 5 5 6 6 5 6 ...
    ##  $ BAMUseedlings            : int  14 12 0 0 1 6 5 4 0 0 ...
    ##  $ LSBC                     : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ lsbc_cover               : num  4 15.4 0 0 4 ...
    ##  $ lc_cover                 : num  92 80.8 100 100 92 ...
    ##  $ Season                   : Factor w/ 3 levels "March 2024","October 2024",..: 1 1 1 1 1 1 1 1 1 1 ...
    ##  $ plot_fixed               : Factor w/ 30 levels "p1_b","p1_c",..: 1 3 2 8 7 9 10 12 11 14 ...

``` r
#### rename any "pellet" treatments to "capsule" ####

data <- data %>%
  mutate(Treatment = as.character(Treatment),
         Treatment = dplyr::recode(Treatment, "pellet" = "capsule"),
         Treatment = factor(Treatment),
         Treatment = fct_relevel(Treatment, "broadcast", "capsule", "control")) ## purely for plot aesthetics later
```

\#03.Data Exploration for Crust Cover

``` r
#### 01. Outliers X & Y ####

ggplot(data, aes(y = lsbc_cover)) +
  geom_boxplot() ## a few issues here
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-1.png)<!-- -->

``` r
ggplot(data, aes(y = lc_cover)) +
  geom_boxplot() ## a few towards the bottom end
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-2.png)<!-- -->

``` r
#### 02. Homogeneity of Variance ####

## for late-successional 

ggplot(data, aes(x = Treatment, y = lsbc_cover)) +
  geom_boxplot() ## slightly higher var in control but not too bad
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-3.png)<!-- -->

``` r
## for light 

ggplot(data, aes(x = Treatment, y = lc_cover)) +
  geom_boxplot() ## slightly lower var in capsule
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-4.png)<!-- -->

``` r
#### 03. Normality/Distribution ####

## late-successional
hist(data$lsbc_cover, breaks = 100) ## looooots of zeros 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-5.png)<!-- -->

``` r
qqnorm(data$lsbc_cover)
qqline(data$lsbc_cover, col = "hotpink", lwd = 2) ## not great, but the model residuals are more important
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-6.png)<!-- -->

``` r
## total BSc=C

hist(data$lc_cover, breaks = 100) ## a little left-skewed
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-7.png)<!-- -->

``` r
qqnorm(data$lc_cover)
qqline(data$lc_cover, col = "purple", lwd = 2) ## not perfect at tails but generally okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-8.png)<!-- -->

``` r
#### 04. Zero Trouble ####

## excess of zeros for lsbc, not LC

#### 0.5 Colinearity of Predictors ####

## not really applicable since the "predictors" are essentially just the categorical treatments and seasons
## we do want to include random effects for Block and Plot given the repeated measures

#### 0.6 Relationships X & Y ####

## LSBC cover over time and by treatment

ggplot(data, aes(x = Treatment, y = lsbc_cover, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-9.png)<!-- -->

``` r
## LC cover over time and by treatment 

ggplot(data, aes(x = Treatment, y = lc_cover, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3) # strong seasonal effect
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-10.png)<!-- -->

``` r
#### 0.7 Interactions ####

## From examining boxplots it looks like there is a pretty strong Seasonal effect on Treatment, particularly for total BSC (not really noticeable for LSBC)

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot.
```

\#04. LMM for Light Cyano Cover

``` r
#### Build Model ####

LC_mod1 <- lmer(lc_cover ~ Treatment*Season + (1|Block),
                data = data)

summary(LC_mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lc_cover ~ Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 694.5
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.42326 -0.59291  0.04203  0.75796  1.97902 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept)  67.39    8.209  
    ##  Residual             205.87   14.348  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error      df t value
    ## (Intercept)                           85.415      5.227  54.488  16.340
    ## Treatmentcapsule                      -3.661      6.417  72.000  -0.571
    ## Treatmentcontrol                     -12.335      6.417  72.000  -1.922
    ## SeasonOctober 2024                    -1.470      6.417  72.000  -0.229
    ## SeasonMarch 2025                     -35.415      6.417  72.000  -5.519
    ## Treatmentcapsule:SeasonOctober 2024    1.254      9.075  72.000   0.138
    ## Treatmentcontrol:SeasonOctober 2024   -0.259      9.075  72.000  -0.029
    ## Treatmentcapsule:SeasonMarch 2025      7.261      9.075  72.000   0.800
    ## Treatmentcontrol:SeasonMarch 2025     13.535      9.075  72.000   1.492
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.5700    
    ## Treatmentcontrol                      0.0585 .  
    ## SeasonOctober 2024                    0.8195    
    ## SeasonMarch 2025                    5.08e-07 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.8905    
    ## Treatmentcontrol:SeasonOctober 2024   0.9773    
    ## Treatmentcapsule:SeasonMarch 2025     0.4262    
    ## Treatmentcontrol:SeasonMarch 2025     0.1402    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.614                                                
    ## Trtmntcntrl     -0.614  0.500                                         
    ## SsnOctb2024     -0.614  0.500    0.500                                
    ## SsnMrch2025     -0.614  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.434 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.434 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.434 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.434 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500

``` r
AIC(LC_mod1)
```

    ## [1] 716.4508

``` r
## post-hoc tests

plot(LC_mod1) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-1.png)<!-- -->

``` r
qqnorm(resid(LC_mod1))
qqline(resid(LC_mod1), col = "hotpink") ## fit is pretty good
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-2.png)<!-- -->

``` r
#### Drop Interaction of Treatment and Season? ####

LC_mod2 <- lmer(lc_cover ~ Treatment + Season + (1|Block),
                data = data)

summary(LC_mod2) ## singular fit
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lc_cover ~ Treatment + Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 721.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.5768 -0.5470  0.1319  0.7107  1.9147 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept)  67.67    8.226  
    ##  Residual             203.31   14.259  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                    Estimate Std. Error       df t value Pr(>|t|)    
    ## (Intercept)         82.9936     4.2500  32.2151  19.528  < 2e-16 ***
    ## Treatmentcapsule    -0.8231     3.6816  76.0000  -0.224   0.8237    
    ## Treatmentcontrol    -7.9094     3.6816  76.0000  -2.148   0.0349 *  
    ## SeasonOctober 2024  -1.1381     3.6816  76.0000  -0.309   0.7581    
    ## SeasonMarch 2025   -28.4827     3.6816  76.0000  -7.737 3.51e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Trtmntcp Trtmntcn SO2024
    ## Tretmntcpsl -0.433                         
    ## Trtmntcntrl -0.433  0.500                  
    ## SsnOctb2024 -0.433  0.000    0.000         
    ## SsnMrch2025 -0.433  0.000    0.000    0.500

``` r
AIC(LC_mod2) ## AIC higher --> keep interaction in the model
```

    ## [1] 735.3452

``` r
#### Try arcsine square-root transformation ####

data <- data %>%
  mutate(lc_prop = lc_cover/100) %>%
  mutate(asin_lc = asin(sqrt(lc_prop)))

LC_mod3 <- lmer(asin_lc ~ Treatment + Season + Treatment*Season + (1|Block),
                data = data) ## make sure it's the same as Helen's syntax, just in case 

summary(LC_mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_lc ~ Treatment + Season + Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: -15.9
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.37542 -0.55843  0.00939  0.65906  2.21453 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 0.008622 0.09286 
    ##  Residual             0.032532 0.18037 
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          1.1931271  0.0641515 59.9485903  18.599
    ## Treatmentcapsule                    -0.0517132  0.0806622 72.0000001  -0.641
    ## Treatmentcontrol                    -0.0910594  0.0806622 72.0000001  -1.129
    ## SeasonOctober 2024                  -0.0061945  0.0806622 72.0000001  -0.077
    ## SeasonMarch 2025                    -0.4100461  0.0806622 72.0000001  -5.083
    ## Treatmentcapsule:SeasonOctober 2024 -0.0008751  0.1140736 72.0000001  -0.008
    ## Treatmentcontrol:SeasonOctober 2024 -0.0781424  0.1140736 72.0000001  -0.685
    ## Treatmentcapsule:SeasonMarch 2025    0.0905340  0.1140736 72.0000001   0.794
    ## Treatmentcontrol:SeasonMarch 2025    0.1027632  0.1140736 72.0000001   0.901
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                       0.523    
    ## Treatmentcontrol                       0.263    
    ## SeasonOctober 2024                     0.939    
    ## SeasonMarch 2025                    2.82e-06 ***
    ## Treatmentcapsule:SeasonOctober 2024    0.994    
    ## Treatmentcontrol:SeasonOctober 2024    0.496    
    ## Treatmentcapsule:SeasonMarch 2025      0.430    
    ## Treatmentcontrol:SeasonMarch 2025      0.371    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.629                                                
    ## Trtmntcntrl     -0.629  0.500                                         
    ## SsnOctb2024     -0.629  0.500    0.500                                
    ## SsnMrch2025     -0.629  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.445 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.445 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.445 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.445 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500

``` r
AIC(LC_mod3)
```

    ## [1] 6.098283

``` r
## post-hoc tests

plot(LC_mod3) ## looks pretty good
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-3.png)<!-- -->

``` r
qqnorm(resid(LC_mod3))
qqline(resid(LC_mod3), col = "hotpink") ## Fit here is great 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-4.png)<!-- -->

``` r
## interaction is not significant --remove?

LC_mod4 <- lmer(asin_lc ~ Treatment + Season + (1|Block),
                data = data)  

summary(LC_mod4)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: asin_lc ~ Treatment + Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: -24.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.36699 -0.59338 -0.01274  0.59465  2.25560 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 0.008682 0.09318 
    ##  Residual             0.031990 0.17886 
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                    Estimate Std. Error       df t value Pr(>|t|)    
    ## (Intercept)         1.18043    0.05143 36.26623  22.950  < 2e-16 ***
    ## Treatmentcapsule   -0.02183    0.04618 76.00000  -0.473   0.6378    
    ## Treatmentcontrol   -0.08285    0.04618 76.00000  -1.794   0.0768 .  
    ## SeasonOctober 2024 -0.03253    0.04618 76.00000  -0.704   0.4833    
    ## SeasonMarch 2025   -0.34561    0.04618 76.00000  -7.484 1.06e-10 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Trtmntcp Trtmntcn SO2024
    ## Tretmntcpsl -0.449                         
    ## Trtmntcntrl -0.449  0.500                  
    ## SsnOctb2024 -0.449  0.000    0.000         
    ## SsnMrch2025 -0.449  0.000    0.000    0.500

``` r
AIC(LC_mod4)
```

    ## [1] -10.34394

``` r
## post-hoc tests

plot(LC_mod4) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-5.png)<!-- -->

``` r
qqnorm(resid(LC_mod4))
qqline(resid(LC_mod4), col = "green")
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-6.png)<!-- -->

``` r
anova(LC_mod3, LC_mod4)
```

    ## refitting model(s) with ML (instead of REML)

    ## Data: data
    ## Models:
    ## LC_mod4: asin_lc ~ Treatment + Season + (1 | Block)
    ## LC_mod3: asin_lc ~ Treatment + Season + Treatment * Season + (1 | Block)
    ##         npar     AIC     BIC logLik -2*log(L)  Chisq Df Pr(>Chisq)
    ## LC_mod4    7 -33.194 -15.696 23.597   -47.194                     
    ## LC_mod3   11 -28.177  -0.679 25.088   -50.177 2.9825  4     0.5608

No real difference in LC_mod3 versus Mod4 –\> Use LC_mod3 as final
model.

***LC_mod3 is thus the best fitting model***

Get estimated marginal means and differences between treatments for
LC_mod3.

``` r
anova(LC_mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                   Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Treatment        0.11065 0.05533     2    72  1.7006    0.1898    
    ## Season           2.18526 1.09263     2    72 33.5864 4.966e-11 ***
    ## Treatment:Season 0.08897 0.02224     4    72  0.6837    0.6055    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### Model-scale estimates ####

## treatment only 

trt.emm.tran <- emmeans(LC_mod3, ~Treatment)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(trt.emm.tran, type = "tukey")
```

    ##  contrast            estimate     SE df t.ratio p.value
    ##  broadcast - capsule   0.0218 0.0466 72   0.469  0.8862
    ##  broadcast - control   0.0829 0.0466 72   1.779  0.1839
    ##  capsule - control     0.0610 0.0466 72   1.310  0.3941
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## season-only 

trt.szn.tran <- emmeans(LC_mod3, ~Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(trt.szn.tran, type = "tukey")
```

    ##  contrast                  estimate     SE df t.ratio p.value
    ##  March 2024 - October 2024   0.0325 0.0466 72   0.699  0.7651
    ##  March 2024 - March 2025     0.3456 0.0466 72   7.421  <.0001
    ##  October 2024 - March 2025   0.3131 0.0466 72   6.723  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
#### generate cld for figures #### 

## treatment only 

LC.mod3_cld.trt <- cld(trt.emm.tran, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod3_cld.trt$.group <- trimws(LC.mod3_cld.trt$.group)

## szn only 

LC.mod3_cld.szn <- cld(trt.szn.tran, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod3_cld.szn$.group <- trimws(LC.mod3_cld.szn$.group)

#### Season and Treatment ####

trt.szn.all <- emmeans(LC_mod3, ~Season*Treatment)

cld(trt.szn.all)
```

    ##  Season       Treatment emmean     SE df lower.CL upper.CL .group
    ##  March 2025   broadcast  0.783 0.0642 60    0.655    0.911  1    
    ##  March 2025   control    0.795 0.0642 60    0.666    0.923  1    
    ##  March 2025   capsule    0.822 0.0642 60    0.694    0.950  1    
    ##  October 2024 control    1.018 0.0642 60    0.889    1.146  12   
    ##  March 2024   control    1.102 0.0642 60    0.974    1.230   2   
    ##  October 2024 capsule    1.134 0.0642 60    1.006    1.263   2   
    ##  March 2024   capsule    1.141 0.0642 60    1.013    1.270   2   
    ##  October 2024 broadcast  1.187 0.0642 60    1.059    1.315   2   
    ##  March 2024   broadcast  1.193 0.0642 60    1.065    1.321   2   
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 9 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
pairs(trt.szn.all)
```

    ##  contrast                                      estimate     SE df t.ratio
    ##  March 2024 broadcast - October 2024 broadcast  0.00619 0.0807 72   0.077
    ##  March 2024 broadcast - March 2025 broadcast    0.41005 0.0807 72   5.083
    ##  March 2024 broadcast - March 2024 capsule      0.05171 0.0807 72   0.641
    ##  March 2024 broadcast - October 2024 capsule    0.05878 0.0807 72   0.729
    ##  March 2024 broadcast - March 2025 capsule      0.37123 0.0807 72   4.602
    ##  March 2024 broadcast - March 2024 control      0.09106 0.0807 72   1.129
    ##  March 2024 broadcast - October 2024 control    0.17540 0.0807 72   2.174
    ##  March 2024 broadcast - March 2025 control      0.39834 0.0807 72   4.938
    ##  October 2024 broadcast - March 2025 broadcast  0.40385 0.0807 72   5.007
    ##  October 2024 broadcast - March 2024 capsule    0.04552 0.0807 72   0.564
    ##  October 2024 broadcast - October 2024 capsule  0.05259 0.0807 72   0.652
    ##  October 2024 broadcast - March 2025 capsule    0.36503 0.0807 72   4.525
    ##  October 2024 broadcast - March 2024 control    0.08486 0.0807 72   1.052
    ##  October 2024 broadcast - October 2024 control  0.16920 0.0807 72   2.098
    ##  October 2024 broadcast - March 2025 control    0.39215 0.0807 72   4.862
    ##  March 2025 broadcast - March 2024 capsule     -0.35833 0.0807 72  -4.442
    ##  March 2025 broadcast - October 2024 capsule   -0.35126 0.0807 72  -4.355
    ##  March 2025 broadcast - March 2025 capsule     -0.03882 0.0807 72  -0.481
    ##  March 2025 broadcast - March 2024 control     -0.31899 0.0807 72  -3.955
    ##  March 2025 broadcast - October 2024 control   -0.23465 0.0807 72  -2.909
    ##  March 2025 broadcast - March 2025 control     -0.01170 0.0807 72  -0.145
    ##  March 2024 capsule - October 2024 capsule      0.00707 0.0807 72   0.088
    ##  March 2024 capsule - March 2025 capsule        0.31951 0.0807 72   3.961
    ##  March 2024 capsule - March 2024 control        0.03935 0.0807 72   0.488
    ##  March 2024 capsule - October 2024 control      0.12368 0.0807 72   1.533
    ##  March 2024 capsule - March 2025 control        0.34663 0.0807 72   4.297
    ##  October 2024 capsule - March 2025 capsule      0.31244 0.0807 72   3.873
    ##  October 2024 capsule - March 2024 control      0.03228 0.0807 72   0.400
    ##  October 2024 capsule - October 2024 control    0.11661 0.0807 72   1.446
    ##  October 2024 capsule - March 2025 control      0.33956 0.0807 72   4.210
    ##  March 2025 capsule - March 2024 control       -0.28017 0.0807 72  -3.473
    ##  March 2025 capsule - October 2024 control     -0.19583 0.0807 72  -2.428
    ##  March 2025 capsule - March 2025 control        0.02712 0.0807 72   0.336
    ##  March 2024 control - October 2024 control      0.08434 0.0807 72   1.046
    ##  March 2024 control - March 2025 control        0.30728 0.0807 72   3.810
    ##  October 2024 control - March 2025 control      0.22295 0.0807 72   2.764
    ##  p.value
    ##   1.0000
    ##   0.0001
    ##   0.9993
    ##   0.9982
    ##   0.0006
    ##   0.9678
    ##   0.4331
    ##   0.0002
    ##   0.0001
    ##   0.9997
    ##   0.9992
    ##   0.0007
    ##   0.9790
    ##   0.4831
    ##   0.0002
    ##   0.0010
    ##   0.0014
    ##   0.9999
    ##   0.0053
    ##   0.1036
    ##   1.0000
    ##   1.0000
    ##   0.0052
    ##   0.9999
    ##   0.8360
    ##   0.0017
    ##   0.0068
    ##   1.0000
    ##   0.8759
    ##   0.0023
    ##   0.0232
    ##   0.2853
    ##   1.0000
    ##   0.9798
    ##   0.0084
    ##   0.1447
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

``` r
#### Backtransformed estimates (just to see on response scale) ####

## create object describing what we did in the model 
LC.rg <- ref_grid(LC_mod3, tran = "asin.sqrt")

## Backtransformed Emmeans for just Treatments

trt.emm <- emmeans(LC.rg, ~Treatment, type = "response") 
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
regrid(trt.emm, type = "response") ## back-transform using regrid
```

    ##  Treatment emmean     SE   df lower.CL upper.CL
    ##  broadcast  0.756 0.0379 21.8    0.678    0.835
    ##  capsule    0.737 0.0388 21.8    0.657    0.818
    ##  control    0.682 0.0411 21.8    0.597    0.767
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(trt.emm, type = "response")) ## get back-transformed pairs; multiply by 100 for percentages
```

    ##  contrast            estimate     SE   df t.ratio p.value
    ##  broadcast - capsule   0.0190 0.0405 21.8   0.469  0.8866
    ##  broadcast - control   0.0743 0.0418 21.8   1.779  0.1999
    ##  capsule - control     0.0554 0.0422 21.8   1.311  0.4045
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## emmeans for just season 

szn.emm <- emmeans(LC.rg, ~Season, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
regrid(szn.emm, type = "response")
```

    ##  Season       emmean     SE   df lower.CL upper.CL
    ##  March 2024    0.830 0.0332 21.8    0.761    0.899
    ##  October 2024  0.805 0.0350 21.8    0.732    0.877
    ##  March 2025    0.515 0.0441 21.8    0.423    0.606
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(szn.emm, type = "response"))
```

    ##  contrast                  estimate     SE   df t.ratio p.value
    ##  March 2024 - October 2024   0.0251 0.0360 21.8   0.698  0.7670
    ##  March 2024 - March 2025     0.3153 0.0418 21.8   7.538  <.0001
    ##  October 2024 - March 2025   0.2901 0.0425 21.8   6.835  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

\#04.b Plot Raw Data w cld letters imported

``` r
#### Plot treatment only ####

lc_sum_trt <- data %>%
  group_by(Treatment) %>%
  summarise(Mean = mean(lc_cover), SD = sd(lc_cover)) %>%
  mutate(SE = SD/sqrt(30)) ## 10 blocks with 1 rep of each treatment each season = 30 reps per tx overall

lc_sum_trt <- lc_sum_trt %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lc_sum_trt <- lc_sum_trt %>%
  left_join(
    LC.mod3_cld.trt %>% 
      dplyr::select(Treatment, .group),
    by = c("Treatment")
  )

#### Plot It, Chewie ####

lc_colors = c("#56B4E9", "#009E73", "#D55E00")

lc_plot_trt <- ggplot() +
  ylim(-1, 105) +
  geom_violin(data  = data,
              aes(x = Treatment, y = lc_cover, fill = Treatment),
              color = NA,          
              alpha = 0.2,        
              width = 0.9,         
              trim  = FALSE) +
   geom_jitter(data = data,
              aes(x = Treatment, y = lc_cover, color = Treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lc_sum_trt,
           aes(x = Treatment, y = Mean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lc_sum_trt,
                aes(x = Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lc_sum_trt,
          inherit.aes = FALSE,
          x = lc_sum_trt$Treatment,
          y = lc_sum_trt$ymax,
          label = lc_sum_trt$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = lc_colors) +
  scale_fill_manual(values = lc_colors) +
  ylab("Light Cyanobacterial Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

lc_plot_trt
```

    ## Warning: Removed 267 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Capsule_Cover_Analysis_files/figure-gfm/LC%20plot%20for%20treatment-1.png)<!-- -->

``` r
#### Plot season only ####

lc_sum_szn <- data %>%
  group_by(Season) %>%
  summarise(Mean = mean(lc_cover), SD = sd(lc_cover)) %>%
  mutate(SE = SD/sqrt(30)) ## 10 blocks with 3 treatments each per season = 30 reps per season 

lc_sum_szn <- lc_sum_szn %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lc_sum_szn <- lc_sum_szn %>%
  left_join(
    LC.mod3_cld.szn %>% 
      dplyr::select(Season, .group),
    by = c("Season")
  )

#### Plot ####

szn_pal <- c( "#fbb4b9", "#f768a1", "#ae017e")

lc_plot_szn <- ggplot() +
  ylim(-1, 105) +
  geom_violin(data  = data,
              aes(x = Season, y = lc_cover, fill = Season),
              color = NA,          
              alpha = 0.2,        
              width = 0.9,         
              trim  = FALSE) +
   geom_jitter(data = data,
              aes(x = Season, y = lc_cover, color = Season),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lc_sum_szn,
           aes(x = Season, y = Mean, color = Season),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lc_sum_szn,
                aes(x = Season,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lc_sum_szn,
          inherit.aes = FALSE,
          x = lc_sum_szn$Season,
          y = lc_sum_szn$ymax,
          label = lc_sum_szn$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = szn_pal) +
  scale_fill_manual(values = szn_pal) +
  ylab("Light Cyanobacterial Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

lc_plot_szn
```

    ## Warning: Removed 178 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Capsule_Cover_Analysis_files/figure-gfm/LC%20plot%20for%20Season-1.png)<!-- -->

Season, but not treatment, had a significant effect on LC cover.

## 04.c Boxplots for Helen

``` r
#### Summarize by season AND treatment ####

lc_sum_all <- data %>%
  group_by(Treatment, Season) %>%
  summarise(
    n = n(),
    mean = mean(lc_cover), 
    sd = sd(lc_cover),
    se = sd/sqrt(n)) 
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Treatment and Season.
    ## ℹ Output is grouped by Treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
lc_sum_all <- lc_sum_all %>%
  mutate(ymin = mean-se,
         ymax = mean+se) 

## customize y-value for letter placement ##

lc_sum_szn <- lc_sum_szn %>%
  mutate(letter_height = case_when(Season == "March 2024" ~ 100,
                                   Season == "October 2024" ~ 100,
                                   TRUE ~ 87.5))

#### Plot

season_pal = c("March 2024" = "#56B4E9", 
              "October 2024" = "#009E73", 
              "March 2025" = "#D55E00")

lc_box <- ggplot(data = data) +
  ylim(0, 105) +
  geom_jitter(
    aes(
      x = Season,
      y = lc_cover,
      color = Treatment),
    position = position_jitterdodge(
      jitter.width  = 0.25,
      jitter.height = 0,   
      dodge.width   = 0.76),
    alpha = 0.8,
    size = 2.5) +
  geom_boxplot(
    aes(
      x = Season,
      y = lc_cover,
      fill = Treatment),
    color = "black",
    alpha = 0.2) +
  ### RAW means and SEs ####
  # geom_point(
  #   data = lsbc_sum_all,
  #   aes(
  #     x = Treatment,
  #     y = mean,
  #     group = Season),
  #   position = position_dodge(width = 0.8),
  #   color = "black",
  #   size = 4,
  #   shape = 17) +
  # geom_errorbar(
  #   data = lsbc_sum_all,
  #   aes(
  #     x = Treatment,
  #     ymin = ymin,
  #     ymax = ymax,
  #     group = Season),
  #   position = position_dodge(width = 0.8),
  #   color = "black",
  #   width = 0.3) +
 geom_text(data = lc_sum_szn,
          inherit.aes = FALSE,
          x = lc_sum_szn$Season,
          y = lc_sum_szn$letter_height,
          label = lc_sum_szn$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = lc_colors) +
  scale_fill_manual(values = lc_colors) +
  ylab("Light Cyanobacterial Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    legend.position = "bottom",
    legend.text = element_text(size = 12, color = 'black')
  ) 

lc_box
```

![](Capsule_Cover_Analysis_files/figure-gfm/LC%20capsule%20box-plots-1.png)<!-- -->

# 05. LMM for LSBC Cover

``` r
#### Run maximal model ####

LSBC.mod1 <- lmer(lsbc_cover ~ Treatment*Season + (1|Block),
                  data = data)

summary(LSBC.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lsbc_cover ~ Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 650.5
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.00549 -0.58009 -0.07623  0.46057  3.07637 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept)  49.65    7.046  
    ##  Residual             117.00   10.817  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          10.401551   4.082348  47.366491   2.548
    ## Treatmentcapsule                      5.076172   4.837457  72.000000   1.049
    ## Treatmentcontrol                     14.055199   4.837457  72.000000   2.905
    ## SeasonOctober 2024                   -2.276061   4.837457  72.000000  -0.471
    ## SeasonMarch 2025                     -0.001551   4.837457  72.000000   0.000
    ## Treatmentcapsule:SeasonOctober 2024  -2.260486   6.841197  72.000000  -0.330
    ## Treatmentcontrol:SeasonOctober 2024 -10.654897   6.841197  72.000000  -1.557
    ## Treatmentcapsule:SeasonMarch 2025     0.523828   6.841197  72.000000   0.077
    ## Treatmentcontrol:SeasonMarch 2025   -19.655199   6.841197  72.000000  -2.873
    ##                                     Pr(>|t|)   
    ## (Intercept)                          0.01414 * 
    ## Treatmentcapsule                     0.29753   
    ## Treatmentcontrol                     0.00487 **
    ## SeasonOctober 2024                   0.63941   
    ## SeasonMarch 2025                     0.99975   
    ## Treatmentcapsule:SeasonOctober 2024  0.74204   
    ## Treatmentcontrol:SeasonOctober 2024  0.12375   
    ## Treatmentcapsule:SeasonMarch 2025    0.93918   
    ## Treatmentcontrol:SeasonMarch 2025    0.00534 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.592                                                
    ## Trtmntcntrl     -0.592  0.500                                         
    ## SsnOctb2024     -0.592  0.500    0.500                                
    ## SsnMrch2025     -0.592  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.419 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.419 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.419 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.419 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500

``` r
## post-hoc tests

plot(LSBC.mod1) ## weird
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-1.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod1))
qqline(resid(LSBC.mod1), col = "purple") ## not too bad --> minimal issues at upper tails
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-2.png)<!-- -->

``` r
#### Try sqrt? ####

LSBC.mod2 <- lmer(sqrt(lsbc_cover) ~ Treatment*Season + (1|Block),
                  data = data)

summary(LSBC.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover) ~ Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 348.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.09838 -0.63726 -0.03904  0.57115  2.00510 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 1.741    1.319   
    ##  Residual             2.700    1.643   
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error        df t value
    ## (Intercept)                          2.896079   0.666410 36.339128   4.346
    ## Treatmentcapsule                     0.888804   0.734896 72.000000   1.209
    ## Treatmentcontrol                     0.957461   0.734896 72.000000   1.303
    ## SeasonOctober 2024                  -0.678369   0.734896 72.000000  -0.923
    ## SeasonMarch 2025                    -0.450723   0.734896 72.000000  -0.613
    ## Treatmentcapsule:SeasonOctober 2024  0.135310   1.039300 72.000000   0.130
    ## Treatmentcontrol:SeasonOctober 2024 -1.110443   1.039300 72.000000  -1.068
    ## Treatmentcapsule:SeasonMarch 2025   -0.006167   1.039300 72.000000  -0.006
    ## Treatmentcontrol:SeasonMarch 2025   -2.043509   1.039300 72.000000  -1.966
    ##                                     Pr(>|t|)    
    ## (Intercept)                         0.000107 ***
    ## Treatmentcapsule                    0.230455    
    ## Treatmentcontrol                    0.196777    
    ## SeasonOctober 2024                  0.359048    
    ## SeasonMarch 2025                    0.541601    
    ## Treatmentcapsule:SeasonOctober 2024 0.896777    
    ## Treatmentcontrol:SeasonOctober 2024 0.288885    
    ## Treatmentcapsule:SeasonMarch 2025   0.995282    
    ## Treatmentcontrol:SeasonMarch 2025   0.053127 .  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.551                                                
    ## Trtmntcntrl     -0.551  0.500                                         
    ## SsnOctb2024     -0.551  0.500    0.500                                
    ## SsnMrch2025     -0.551  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.390 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.390 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.390 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.390 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500

``` r
## post-hoc tests

plot(LSBC.mod2) ## still a hard line from too many zeros
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-3.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod2))
qqline(resid(LSBC.mod2), col = "pink") ## fit is slightly better
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-4.png)<!-- -->

``` r
#### Remove interaction? ####

LSBC.mod3 <- lmer(sqrt(lsbc_cover) ~ Treatment + Season + (1|Block),
                  data = data)

summary(LSBC.mod3)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover) ~ Treatment + Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 360
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.87071 -0.66191 -0.09275  0.67383  2.33152 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 1.736    1.318   
    ##  Residual             2.743    1.656   
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                    Estimate Std. Error       df t value Pr(>|t|)    
    ## (Intercept)         3.23217    0.57095 22.03465   5.661 1.07e-05 ***
    ## Treatmentcapsule    0.93185    0.42764 76.00000   2.179  0.03243 *  
    ## Treatmentcontrol   -0.09386    0.42764 76.00000  -0.219  0.82687    
    ## SeasonOctober 2024 -1.00341    0.42764 76.00000  -2.346  0.02156 *  
    ## SeasonMarch 2025   -1.13395    0.42764 76.00000  -2.652  0.00974 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Trtmntcp Trtmntcn SO2024
    ## Tretmntcpsl -0.374                         
    ## Trtmntcntrl -0.374  0.500                  
    ## SsnOctb2024 -0.374  0.000    0.000         
    ## SsnMrch2025 -0.374  0.000    0.000    0.500

``` r
anova(LSBC.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##           Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## Treatment 19.292  9.6462     2    76  3.5165 0.03463 *
    ## Season    23.097 11.5486     2    76  4.2100 0.01845 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests

plot(LSBC.mod3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-5.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod3))
qqline(resid(LSBC.mod3), col = "purple") ## fit is a bit worse 
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-6.png)<!-- -->

``` r
anova(LSBC.mod2, LSBC.mod3) ## AIC not significantly lower with interaction removed, fit looks worse. Keep interaction. 
```

    ## refitting model(s) with ML (instead of REML)

    ## Data: data
    ## Models:
    ## LSBC.mod3: sqrt(lsbc_cover) ~ Treatment + Season + (1 | Block)
    ## LSBC.mod2: sqrt(lsbc_cover) ~ Treatment * Season + (1 | Block)
    ##           npar    AIC    BIC  logLik -2*log(L)  Chisq Df Pr(>Chisq)
    ## LSBC.mod3    7 374.09 391.58 -180.04    360.09                     
    ## LSBC.mod2   11 376.50 404.00 -177.25    354.50 5.5827  4     0.2326

Square-root transform with interaction is best mod.

***Proceed with LSBC.mod2***

``` r
anova(LSBC.mod2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                  Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## Treatment        19.292  9.6462     2    72  3.5722 0.03318 *
    ## Season           23.097 11.5486     2    72  4.2767 0.01758 *
    ## Treatment:Season 14.053  3.5131     4    72  1.3010 0.27785  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### Model-scale estimates ####

## treatment only 

emm_trt <- emmeans(LSBC.mod2, ~Treatment)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(emm_trt, type = "tukey")
```

    ##  contrast            estimate    SE df t.ratio p.value
    ##  broadcast - capsule  -0.9319 0.424 72  -2.196  0.0786
    ##  broadcast - control   0.0939 0.424 72   0.221  0.9734
    ##  capsule - control     1.0257 0.424 72   2.417  0.0472
    ## 
    ## Results are averaged over the levels of: Season 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## season only 

emm_szn <- emmeans(LSBC.mod2, ~Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(emm_szn, type = "tukey")
```

    ##  contrast                  estimate    SE df t.ratio p.value
    ##  March 2024 - October 2024    1.003 0.424 72   2.365  0.0535
    ##  March 2024 - March 2025      1.134 0.424 72   2.673  0.0249
    ##  October 2024 - March 2025    0.131 0.424 72   0.308  0.9492
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## all 

emm_combo <- emmeans(LSBC.mod2, ~Treatment*Season) ## interaction isn't significant in model 

pairs(emm_combo)
```

    ##  contrast                                      estimate    SE df t.ratio
    ##  broadcast March 2024 - capsule March 2024      -0.8888 0.735 72  -1.209
    ##  broadcast March 2024 - control March 2024      -0.9575 0.735 72  -1.303
    ##  broadcast March 2024 - broadcast October 2024   0.6784 0.735 72   0.923
    ##  broadcast March 2024 - capsule October 2024    -0.3457 0.735 72  -0.470
    ##  broadcast March 2024 - control October 2024     0.8314 0.735 72   1.131
    ##  broadcast March 2024 - broadcast March 2025     0.4507 0.735 72   0.613
    ##  broadcast March 2024 - capsule March 2025      -0.4319 0.735 72  -0.588
    ##  broadcast March 2024 - control March 2025       1.5368 0.735 72   2.091
    ##  capsule March 2024 - control March 2024        -0.0687 0.735 72  -0.093
    ##  capsule March 2024 - broadcast October 2024     1.5672 0.735 72   2.133
    ##  capsule March 2024 - capsule October 2024       0.5431 0.735 72   0.739
    ##  capsule March 2024 - control October 2024       1.7202 0.735 72   2.341
    ##  capsule March 2024 - broadcast March 2025       1.3395 0.735 72   1.823
    ##  capsule March 2024 - capsule March 2025         0.4569 0.735 72   0.622
    ##  capsule March 2024 - control March 2025         2.4256 0.735 72   3.301
    ##  control March 2024 - broadcast October 2024     1.6358 0.735 72   2.226
    ##  control March 2024 - capsule October 2024       0.6117 0.735 72   0.832
    ##  control March 2024 - control October 2024       1.7888 0.735 72   2.434
    ##  control March 2024 - broadcast March 2025       1.4082 0.735 72   1.916
    ##  control March 2024 - capsule March 2025         0.5255 0.735 72   0.715
    ##  control March 2024 - control March 2025         2.4942 0.735 72   3.394
    ##  broadcast October 2024 - capsule October 2024  -1.0241 0.735 72  -1.394
    ##  broadcast October 2024 - control October 2024   0.1530 0.735 72   0.208
    ##  broadcast October 2024 - broadcast March 2025  -0.2276 0.735 72  -0.310
    ##  broadcast October 2024 - capsule March 2025    -1.1103 0.735 72  -1.511
    ##  broadcast October 2024 - control March 2025     0.8584 0.735 72   1.168
    ##  capsule October 2024 - control October 2024     1.1771 0.735 72   1.602
    ##  capsule October 2024 - broadcast March 2025     0.7965 0.735 72   1.084
    ##  capsule October 2024 - capsule March 2025      -0.0862 0.735 72  -0.117
    ##  capsule October 2024 - control March 2025       1.8825 0.735 72   2.562
    ##  control October 2024 - broadcast March 2025    -0.3806 0.735 72  -0.518
    ##  control October 2024 - capsule March 2025      -1.2633 0.735 72  -1.719
    ##  control October 2024 - control March 2025       0.7054 0.735 72   0.960
    ##  broadcast March 2025 - capsule March 2025      -0.8826 0.735 72  -1.201
    ##  broadcast March 2025 - control March 2025       1.0860 0.735 72   1.478
    ##  capsule March 2025 - control March 2025         1.9687 0.735 72   2.679
    ##  p.value
    ##   0.9519
    ##   0.9273
    ##   0.9909
    ##   0.9999
    ##   0.9674
    ##   0.9995
    ##   0.9996
    ##   0.4874
    ##   1.0000
    ##   0.4602
    ##   0.9980
    ##   0.3325
    ##   0.6672
    ##   0.9994
    ##   0.0379
    ##   0.4006
    ##   0.9955
    ##   0.2821
    ##   0.6051
    ##   0.9984
    ##   0.0292
    ##   0.8967
    ##   1.0000
    ##   1.0000
    ##   0.8469
    ##   0.9606
    ##   0.8007
    ##   0.9748
    ##   1.0000
    ##   0.2213
    ##   0.9999
    ##   0.7330
    ##   0.9883
    ##   0.9537
    ##   0.8620
    ##   0.1740
    ## 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

``` r
## Get cld for trt

LSBC.mod2.cld_trt <- cld(emm_trt, Letters = letters)
LSBC.mod2.cld_trt$.group <- trimws(LSBC.mod2.cld_trt$.group) ## trim leading white space before letters

LSBC.mod2.cld_trt <- as.data.frame(LSBC.mod2.cld_trt)

## get cld for szn 

LSBC.mod2.cld_szn <- cld(emm_szn, Letters = letters)
LSBC.mod2.cld_szn$.group <- trimws(LSBC.mod2.cld_szn$.group) ## trim leading white space before letters

LSBC.mod2.cld_szn <- as.data.frame(LSBC.mod2.cld_szn)
```

``` r
#### Back-transformed estimates (just to see on response scale) ####

## create object describing what we did in the model 

LSBC.rg <- ref_grid(LSBC.mod2, tran = "sqrt")

## Backtransformed Emmeans for just Treatments

trt.emm <- emmeans(LSBC.rg, ~Treatment, type = "response") 
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
regrid(trt.emm, type = "response") ## back-transform using regrid
```

    ##  Treatment response   SE   df lower.CL upper.CL
    ##  broadcast     6.35 2.59 14.9    0.826     11.9
    ##  capsule      11.91 3.55 14.9    4.348     19.5
    ##  control       5.88 2.49 14.9    0.568     11.2
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(trt.emm, type = "response")) ## get back-transformed pairs 
```

    ##  contrast            estimate   SE   df t.ratio p.value
    ##  broadcast - capsule   -5.564 2.68 14.9  -2.077  0.1287
    ##  broadcast - control    0.464 2.10 14.9   0.221  0.9735
    ##  capsule - control      6.029 2.67 14.9   2.256  0.0940
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## emmeans for just season 

szn.emm <- emmeans(LSBC.rg, ~Season, type = "response")
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
regrid(szn.emm, type = "response")
```

    ##  Season       response   SE   df lower.CL upper.CL
    ##  March 2024      12.33 3.61 14.9    4.634     20.0
    ##  October 2024     6.29 2.58 14.9    0.793     11.8
    ##  March 2025       5.65 2.44 14.9    0.442     10.9
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(szn.emm, type = "response"))
```

    ##  contrast                  estimate   SE   df t.ratio p.value
    ##  March 2024 - October 2024    6.040 2.72 14.9   2.220  0.1003
    ##  March 2024 - March 2025      6.678 2.71 14.9   2.460  0.0649
    ##  October 2024 - March 2025    0.638 2.08 14.9   0.307  0.9495
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LSBC.mod2_emm <- emmeans(LSBC.rg, ~ Treatment*Season, type = "response")

regrid(LSBC.mod2_emm, type = "response")
```

    ##  Treatment Season       response   SE   df lower.CL upper.CL
    ##  broadcast March 2024       8.39 3.86 36.3    0.561    16.21
    ##  capsule   March 2024      14.33 5.04 36.3    4.098    24.55
    ##  control   March 2024      14.85 5.14 36.3    4.437    25.26
    ##  broadcast October 2024     4.92 2.96 36.3   -1.074    10.91
    ##  capsule   October 2024    10.51 4.32 36.3    1.749    19.27
    ##  control   October 2024     4.26 2.75 36.3   -1.316     9.84
    ##  broadcast March 2025       5.98 3.26 36.3   -0.628    12.59
    ##  capsule   March 2025      11.08 4.44 36.3    2.083    20.07
    ##  control   March 2025       1.85 1.81 36.3   -1.825     5.52
    ## 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(LSBC.mod2_emm, type = "response"))
```

    ##  contrast                                      estimate   SE   df t.ratio
    ##  broadcast March 2024 - capsule March 2024       -5.938 5.01 36.3  -1.186
    ##  broadcast March 2024 - control March 2024       -6.463 5.07 36.3  -1.274
    ##  broadcast March 2024 - broadcast October 2024    3.469 3.83 36.3   0.905
    ##  broadcast March 2024 - capsule October 2024     -2.122 4.53 36.3  -0.469
    ##  broadcast March 2024 - control October 2024      4.124 3.76 36.3   1.097
    ##  broadcast March 2024 - broadcast March 2025      2.408 3.96 36.3   0.608
    ##  broadcast March 2024 - capsule March 2025       -2.688 4.60 36.3  -0.585
    ##  broadcast March 2024 - control March 2025        6.540 3.56 36.3   1.835
    ##  capsule March 2024 - control March 2024         -0.524 5.61 36.3  -0.093
    ##  capsule March 2024 - broadcast October 2024      9.407 4.74 36.3   1.983
    ##  capsule March 2024 - capsule October 2024        3.816 5.20 36.3   0.734
    ##  capsule March 2024 - control October 2024       10.062 4.71 36.3   2.139
    ##  capsule March 2024 - broadcast March 2025        8.346 4.81 36.3   1.733
    ##  capsule March 2024 - capsule March 2025          3.250 5.25 36.3   0.619
    ##  capsule March 2024 - control March 2025         12.478 4.64 36.3   2.687
    ##  control March 2024 - broadcast October 2024      9.932 4.82 36.3   2.061
    ##  control March 2024 - capsule October 2024        4.340 5.26 36.3   0.825
    ##  control March 2024 - control October 2024       10.587 4.78 36.3   2.214
    ##  control March 2024 - broadcast March 2025        8.870 4.89 36.3   1.815
    ##  control March 2024 - capsule March 2025          3.774 5.31 36.3   0.711
    ##  control March 2024 - control March 2025         13.002 4.73 36.3   2.749
    ##  broadcast October 2024 - capsule October 2024   -5.591 4.17 36.3  -1.341
    ##  broadcast October 2024 - control October 2024    0.655 3.15 36.3   0.208
    ##  broadcast October 2024 - broadcast March 2025   -1.062 3.44 36.3  -0.309
    ##  broadcast October 2024 - capsule March 2025     -6.157 4.26 36.3  -1.446
    ##  broadcast October 2024 - control March 2025      3.071 2.80 36.3   1.098
    ##  capsule October 2024 - control October 2024      6.246 4.11 36.3   1.518
    ##  capsule October 2024 - broadcast March 2025      4.530 4.27 36.3   1.060
    ##  capsule October 2024 - capsule March 2025       -0.566 4.83 36.3  -0.117
    ##  capsule October 2024 - control March 2025        8.662 3.98 36.3   2.178
    ##  control October 2024 - broadcast March 2025     -1.717 3.34 36.3  -0.514
    ##  control October 2024 - capsule March 2025       -6.812 4.20 36.3  -1.620
    ##  control October 2024 - control March 2025        2.415 2.64 36.3   0.916
    ##  broadcast March 2025 - capsule March 2025       -5.096 4.35 36.3  -1.170
    ##  broadcast March 2025 - control March 2025        4.132 3.05 36.3   1.357
    ##  capsule March 2025 - control March 2025          9.228 4.08 36.3   2.261
    ##  p.value
    ##   0.9545
    ##   0.9326
    ##   0.9913
    ##   0.9999
    ##   0.9711
    ##   0.9994
    ##   0.9996
    ##   0.6597
    ##   1.0000
    ##   0.5639
    ##   0.9979
    ##   0.4646
    ##   0.7228
    ##   0.9994
    ##   0.1881
    ##   0.5136
    ##   0.9953
    ##   0.4187
    ##   0.6723
    ##   0.9983
    ##   0.1665
    ##   0.9119
    ##   1.0000
    ##   1.0000
    ##   0.8721
    ##   0.9709
    ##   0.8396
    ##   0.9764
    ##   1.0000
    ##   0.4402
    ##   0.9998
    ##   0.7877
    ##   0.9905
    ##   0.9578
    ##   0.9064
    ##   0.3907
    ## 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

\##05.b Plot LSBC Cover Data

``` r
#### By treatment ####

lsbc_sum_trt <- data %>%
  group_by(Treatment) %>%
  summarise(Mean = mean(lsbc_cover), SD = sd(lsbc_cover)) %>%
  mutate(SE = SD/sqrt(30)) ## 10 blocks with 1 rep of each treatment = 10 reps per time period, 30 total per treatment

lsbc_sum_trt <- lsbc_sum_trt %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lsbc_sum_trt <- lsbc_sum_trt %>%
  left_join(
    LSBC.mod2.cld_trt %>% 
      dplyr::select(Treatment, .group),
    by = c("Treatment")
  )

#### Plot ####

lc_colors = c("broadcast" = "#56B4E9", 
              "capsule" = "#009E73", 
              "control" = "#D55E00")

lsbc_plot_trt <- ggplot() +
  ylim(-1, 105) +
  geom_violin(data  = data,
              aes(x = Treatment, y = lsbc_cover, fill = Treatment),
              color = NA,          
              alpha = 0.2,        
              width = 0.9,         
              trim  = FALSE) +
  geom_jitter(data = data,
              aes(x = Treatment, y = lsbc_cover, color = Treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lsbc_sum_trt,
           aes(x = Treatment, y = Mean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lsbc_sum_trt,
                aes(x = Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lsbc_sum_trt,
          inherit.aes = FALSE,
          x = lsbc_sum_trt$Treatment,
          y = lsbc_sum_trt$ymax,
          label = lsbc_sum_trt$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = lc_colors) +
  scale_fill_manual(values = lc_colors) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

lsbc_plot_trt
```

    ## Warning: Removed 323 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20plot%20capsules%20by%20treatment-1.png)<!-- -->

``` r
lsbc_trt_sqrt <- ggplot() +
  ylim(-1, 10) +
  geom_jitter(data = data,
              aes(x = Treatment, y = sqrt(lsbc_cover), color = Treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = LSBC.mod2.cld_trt,
           aes(x = Treatment, y = emmean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LSBC.mod2.cld_trt,
                aes(x = Treatment,
                    ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = LSBC.mod2.cld_trt,
          inherit.aes = FALSE,
          x = LSBC.mod2.cld_trt$Treatment,
          y = LSBC.mod2.cld_trt$upper.CL,
          label = LSBC.mod2.cld_trt$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = lc_colors) +
  ylab("Square Root Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

lsbc_trt_sqrt
```

![](Capsule_Cover_Analysis_files/figure-gfm/Plot%20on%20model%20scale%20just%20to%20see-1.png)<!-- -->

The above plot just helps explain some of the apparent differences
between model outputs and the raw data. The issue is that in the
transformed data, control plots have a relatively much lower mean
because the high variance gets squashed down but there are still a lot
of zeros.

``` r
#### By treatment ####

lsbc_sum_szn <- data %>%
  group_by(Season) %>%
  summarise(Mean = mean(lsbc_cover), SD = sd(lsbc_cover)) %>%
  mutate(SE = SD/sqrt(30)) ## 10 blocks with 1 rep of each treatment (3 treatments) = 30 observations per season

lsbc_sum_szn <- lsbc_sum_szn %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lsbc_sum_szn <- lsbc_sum_szn %>%
  left_join(
    LSBC.mod2.cld_szn %>% 
      dplyr::select(Season, .group),
    by = c("Season")
  )

#### Plot ####

szn_pal <- c( "#fbb4b9", "#f768a1", "#ae017e")

lsbc_plot_szn <- ggplot() +
  ylim(-1, 105) +
  geom_violin(data  = data,
              aes(x = Season, y = lsbc_cover, fill = Season),
              color = NA,          
              alpha = 0.2,        
              width = 0.9,         
              trim  = FALSE) +  
  geom_jitter(data = data,
              aes(x = Season, y = lsbc_cover, color = Season),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lsbc_sum_szn,
           aes(x = Season, y = Mean, color = Season),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lsbc_sum_szn,
                aes(x = Season,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lsbc_sum_szn,
          inherit.aes = FALSE,
          x = lsbc_sum_szn$Season,
          y = lsbc_sum_szn$ymax,
          label = lsbc_sum_szn$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = szn_pal) +
  scale_fill_manual(values = szn_pal) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) 

lsbc_plot_szn
```

    ## Warning: Removed 296 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20plot%20capsules%20by%20season-1.png)<!-- -->

Confirms that: 1) capsules have the highest cover when averaged over
season. Capsules are also higher than broadcast. Broadcast is very
slightly higher than control but the two are not statistically
significantly different. 2) March 2024 had the highest cover across all
treatments, with March 2025 significantly lower (Oct. 2024 was
intermediate).

\##05.c Reconfigure Capsule Plots for Helen

``` r
#### Summarize by season AND treatment ####

lsbc_sum_all <- data %>%
  group_by(Treatment, Season) %>%
  summarise(
    n = n(),
    mean = mean(lsbc_cover), 
    sd = sd(lsbc_cover),
    se = sd/sqrt(n)) 
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Treatment and Season.
    ## ℹ Output is grouped by Treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
lsbc_sum_all <- lsbc_sum_all %>%
  mutate(ymin = mean-se,
         ymax = mean+se) 

## customize y-value for letter placement ##

lsbc_sum_trt <- lsbc_sum_trt %>%
  mutate(letter_height = case_when(Treatment == "broadcast" ~ 37.5,
                                   Treatment == "capsule" ~ 39.5,
                                   TRUE ~ 70))

#### add dashed lines for overall means ####

half_width <- 0.76 / 2 ## width of jitter/2


lsbc_sum_trt$x_center <- as.numeric(factor(lsbc_sum_trt$Treatment))
lsbc_sum_trt$x_start  <- lsbc_sum_trt$x_center - half_width
lsbc_sum_trt$x_end    <- lsbc_sum_trt$x_center + half_width

#### Plot

lsbc_box <- ggplot(data = data) +
  ylim(0, 105) +
  geom_jitter(
    aes(
      x = Treatment,
      y = lsbc_cover,
      color = Season),
    position = position_jitterdodge(
      jitter.width  = 0.25,
      jitter.height = 0,   
      dodge.width   = 0.76),
    alpha = 0.8,
    size = 2.5) +
  geom_boxplot(
    aes(
      x = Treatment,
      y = lsbc_cover,
      fill = Season),
      color = "black",
    alpha = 0.2) +
  # geom_segment(data = lsbc_sum_trt,
  #   inherit.aes = FALSE,
  #   aes(
  #     x = x_start,
  #     xend = x_end,
  #     y = Mean,
  #     yend = Mean
  #   ),
  #   linetype = "dashed",
  #   linewidth = 0.5,
  #   color = "black") +
  ### RAW means and SEs ####
  # geom_point(
  #   data = lsbc_sum_all,
  #   aes(
  #     x = Treatment,
  #     y = mean,
  #     group = Season),
  #   position = position_dodge(width = 0.76),
  #   color = "black",
  #   size = 4,
  #   shape = 17) +
  # geom_errorbar(
  #   data = lsbc_sum_all,
  #   aes(
  #     x = Treatment,
  #     ymin = ymin,
  #     ymax = ymax,
  #     group = Season),
  #   position = position_dodge(width = 0.8),
  #   color = "black",
  #   width = 0.3) +
 geom_text(data = lsbc_sum_trt,
          inherit.aes = FALSE,
          x = lsbc_sum_trt$Treatment,
          y = lsbc_sum_trt$letter_height,
          label = lsbc_sum_trt$.group,
          vjust = -0.6,
          size = 5) +
  scale_color_manual(values = szn_pal) +
  scale_fill_manual(values = szn_pal) +
  ylab("Late-Successional Biocrust Cover (%)") +
  xlab(NULL) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    legend.position = "bottom",
    legend.text = element_text(size = 12, color = 'black')
  ) 

lsbc_box
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20capsule%20box-plots-1.png)<!-- -->

# 07. BAMU Seedling Counts

Both the capsules and the broadcast mix included Baileya multiradiata
(Desert Marigold) seeds. Want to compare efficacy of seedling
establishment by treatment.

``` r
#### filter dataset to just the one season where we collected seedling data. 

first_dat <- data %>%
  filter(Season == "March 2024")

#### 01. Outliers X & Y ####

ggplot(first_dat, aes(y = BAMUseedlings)) +
  geom_boxplot() ## fine
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-1.png)<!-- -->

``` r
#### 02. Homogeneity of Variance ####

## By treatment

ggplot(first_dat, aes(x = Treatment, y = BAMUseedlings)) +
  geom_boxplot() ## slightly higher var in broadcast/capsule
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-2.png)<!-- -->

``` r
#### 03. Normality/Distribution ####

hist(first_dat$BAMUseedlings, breaks = 20) ## looooots of zeros 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-3.png)<!-- -->

``` r
qqnorm(first_dat$BAMUseedlings)
qqline(first_dat$BAMUseedlings, col = "hotpink", lwd = 2) ## not great, but the model residuals are more important
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-4.png)<!-- -->

``` r
  ## probably want to use a Poisson (or ZIP or ZINB) model

#### 04. Zero Trouble ####

## already know there are too many zeros

#### 0.5 Colinearity of Predictors ####

## not really applicable since the "predictors" are essentially just the categorical treatments and seasons
## we do want to include random effects for Block and Plot given the repeated measures

#### 0.6 Relationships X & Y ####

ggplot(data, aes(x = Treatment, y = BAMUseedlings, fill = Treatment)) +
  geom_boxplot()
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-5.png)<!-- -->

``` r
#### 0.7 Interactions ####

## Really only got seedlings to come up in March 2024

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot.
```

We only collected seedling data in Spring 2024.

``` r
#### Model with Just Treatment for March 2024 ####

bamu.mod1 <- glmmTMB(BAMUseedlings ~ Treatment + (1|Block),
                     data = data,
                     family = "poisson")

summary(bamu.mod1)
```

    ##  Family: poisson  ( log )
    ## Formula:          BAMUseedlings ~ Treatment + (1 | Block)
    ## Data: data
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##     430.4     440.4    -211.2     422.4        86 
    ## 
    ## Random effects:
    ## 
    ## Conditional model:
    ##  Groups Name        Variance Std.Dev.
    ##  Block  (Intercept) 0.2022   0.4496  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Conditional model:
    ##                    Estimate Std. Error z value Pr(>|z|)    
    ## (Intercept)         0.76007    0.19004   4.000 6.35e-05 ***
    ## Treatmentcapsule   -0.05799    0.17032  -0.340    0.734    
    ## Treatmentcontrol  -21.68191 6060.92146  -0.004    0.997    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hocs

sims <- simulateResiduals(bamu.mod1, n = 1000)

plot(sims)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-1.png)<!-- -->

``` r
plot(resid(bamu.mod1))
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-2.png)<!-- -->

``` r
testDispersion(sims) ## dispersion issues present --> disp. parameter = 5.09
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-3.png)<!-- -->

    ## 
    ##  DHARMa nonparametric dispersion test via sd of residuals fitted vs.
    ##  simulated
    ## 
    ## data:  simulationOutput
    ## dispersion = 5.0962, p-value < 2.2e-16
    ## alternative hypothesis: two.sided

``` r
testZeroInflation(sims) ## zero-inflation present
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-4.png)<!-- -->

    ## 
    ##  DHARMa zero-inflation test via comparison to expected zeros with
    ##  simulation under H0 = fitted model
    ## 
    ## data:  simulationOutput
    ## ratioObsSim = 1.8149, p-value < 2.2e-16
    ## alternative hypothesis: two.sided

``` r
#### Add ZI formula ####

bamu.mod2 <- glmmTMB(BAMUseedlings ~ Treatment + (1|Block),
                     data = data,
                     family = "poisson",
                     ziformula = ~1)

summary(bamu.mod2)
```

    ##  Family: poisson  ( log )
    ## Formula:          BAMUseedlings ~ Treatment + (1 | Block)
    ## Zero inflation:                 ~1
    ## Data: data
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##     192.0     204.5     -91.0     182.0        85 
    ## 
    ## Random effects:
    ## 
    ## Conditional model:
    ##  Groups Name        Variance Std.Dev.
    ##  Block  (Intercept) 0.1739   0.417   
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Conditional model:
    ##                    Estimate Std. Error z value Pr(>|z|)    
    ## (Intercept)          1.9769     0.1852  10.675   <2e-16 ***
    ## Treatmentcapsule    -0.1658     0.1744  -0.951    0.342    
    ## Treatmentcontrol   -22.7582 10082.2753  -0.002    0.998    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Zero-inflation model:
    ##             Estimate Std. Error z value Pr(>|z|)   
    ## (Intercept)   0.7591     0.2785   2.726  0.00642 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hocs

sims <- simulateResiduals(bamu.mod2, n = 1000)

plot(sims) ## that actually seems to have worked really well 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-5.png)<!-- -->

``` r
testDispersion(sims) ## fixed
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-6.png)<!-- -->

    ## 
    ##  DHARMa nonparametric dispersion test via sd of residuals fitted vs.
    ##  simulated
    ## 
    ## data:  simulationOutput
    ## dispersion = 1.0274, p-value = 0.746
    ## alternative hypothesis: two.sided

``` r
testZeroInflation(sims) ## also fixed
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-7.png)<!-- -->

    ## 
    ##  DHARMa zero-inflation test via comparison to expected zeros with
    ##  simulation under H0 = fitted model
    ## 
    ## data:  simulationOutput
    ## ratioObsSim = 1.003, p-value = 1
    ## alternative hypothesis: two.sided

So, the model we can work with here is bamu.mod4, which is a ZIP model
(zero-inflated poisson).

We should be able to still extract model estimates using emmeans. What I
think we want are the expected counts after correcting for
Zero-Inflation here.

``` r
library(car)
```

    ## Loading required package: carData

    ## 
    ## Attaching package: 'car'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode

    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

``` r
Anova(bamu.mod2, type = 3)
```

    ## Analysis of Deviance Table (Type III Wald chisquare tests)
    ## 
    ## Response: BAMUseedlings
    ##                Chisq Df Pr(>Chisq)    
    ## (Intercept) 113.9610  1     <2e-16 ***
    ## Treatment     0.9041  2     0.6363    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
emm_trt <- emmeans(bamu.mod2, ~ Treatment, 
                   component = "response",
                   type = "response")

pairs(emm_trt, type = "response")
```

    ##  contrast            estimate    SE  df z.ratio p.value
    ##  broadcast - capsule    0.352 0.381 Inf   0.923  0.6258
    ##  broadcast - control    2.302 0.608 Inf   3.790  0.0004
    ##  capsule - control      1.950 0.514 Inf   3.794  0.0004
    ## 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## get cld and convert to data frame 

bamu.cld <- cld(emm_trt, Letters = letters)
bamu.cld$.group <- trimws(bamu.cld$.group)

bamu.cld <- as.data.frame(bamu.cld)
```

Now we want to plot, but we only want to include the cld letters for the
first panel.

``` r
## calculate summary dataset ##

bamu_sum <- data %>%
  group_by(Treatment, Season) %>%
  summarise(Mean = mean(BAMUseedlings), SD = sd(BAMUseedlings)) %>%
  mutate(SE = SD/sqrt(10)) ## 10 blocks with 1 rep of each treatment = 10 reps per tx per time period
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by Treatment and Season.
    ## ℹ Output is grouped by Treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(Treatment, Season))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

``` r
bamu_sum <- bamu_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## create a bamu_sum_24 sub-dataset with the cld letters ##

bamu_sum_24 <- bamu_sum %>%
  filter(Season == "March 2024")

bamu_sum_24 <- bamu_sum_24 %>%
  left_join(
    bamu.cld %>% 
      dplyr::select(Treatment, .group),
    by = c("Treatment")
  )

#### Plot ####

lc_colors = c("#56B4E9", "#009E73", "#D55E00")

bamu_plot <- ggplot() +
  ylim(-1, 20) +
   geom_jitter(data = first_dat,
              aes(x = Treatment, y = BAMUseedlings, color = Treatment),
              width = 0.2,
              height = 0,
              alpha = 0.6) +
  geom_point(data = bamu_sum_24,
           aes(x = Treatment, y = Mean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = bamu_sum_24,
                aes(x = Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = bamu_sum_24,
          inherit.aes = FALSE,
          x = bamu_sum_24$Treatment,
          y = bamu_sum_24$ymax,
          label = bamu_sum_24$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = lc_colors) +
  ylab("Baileya multiradiata Seedlings (Count)") +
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

bamu_plot
```

![](Capsule_Cover_Analysis_files/figure-gfm/Plot%20for%20Seedling%20Counts-1.png)<!-- -->

# 08. Plots for Publication

Format the Crust Cover Data into a stacked comparison graph with
cowplot.

``` r
bsc_plot_all <- plot_grid(
  lc_plot_trt,
  lc_plot_szn,
  lsbc_plot_trt,
  lsbc_plot_szn,
  labels = "AUTO",
  ncol = 2,
  align = "hv"
)
```

    ## Warning: Removed 267 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

    ## Warning: Removed 178 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

    ## Warning: Removed 323 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

    ## Warning: Removed 296 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

``` r
bsc_plot_all
```

![](Capsule_Cover_Analysis_files/figure-gfm/Stacked%20Crust%20Cover%20Graph-1.png)<!-- -->

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/capsule_bsc.pdf", plot = bsc_plot_all, width = 10, height = 8)
```

Get one grid of the boxplots as well

``` r
bsc_boxes <- plot_grid(
  lsbc_box,
  lc_box,
  labels = "AUTO",
  ncol = 2,
  align = "hv"
)

bsc_boxes
```

![](Capsule_Cover_Analysis_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/capsule_bsc_box.pdf", plot = bsc_boxes, width = 9, height = 8)
```
