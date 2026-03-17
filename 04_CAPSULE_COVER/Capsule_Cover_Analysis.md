Capsule_Cover_Analysis
================
Keven Griffen
2026-03-17

## 00.a Data Uploads

``` r
## Raw data file 
data <- read.csv("01_DATA_FILES/CAPSULE_DATA.csv")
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

Main question is how total biocrust cover, late-successional biocrust
cover (LSBC), and Baileya multiradiata seedling count

1.  Prep and clean data. Compile scripts into one document; make
    summarizations and compilation steps clean and replicable.
2.  Data exploration following Zuur et al. (2008) to assess
    appropriateness of statistical approach.
3.  Data transformations as necessary
4.  **Analysis**: 4a. Linear Mixed models for % Total Biocrust and %
    LSBC 1. Start with linear, gaussian models, increase complexity if
    needed 4b. Poisson GLMM for Seedling Counts

# 02. Data Prep and Cleaning

There are some pre-computed total columns in the dataset already, but
there are errors. We need: 1. A TotalHits column including all BSC and
rock hits, but not BAMU 2. A TotalBiocrustHabitat column that excludes
rocks 3. A column called “Total_BSC” that includes light cyano + LSBC
hits. Currently we just have light cyano only OR LSBC only. 4. A
total_bsc_cover column calculated as Total BSC hits divided by Total
Habitat and multiplied by 100.

There are also some inconsistencies in the naming of the Plot column,
likely from Excel drag-and-drop problems. Fix those too.

``` r
Total.bsc <- c("dark.cyano", "lichen", "moss", "light.cyano")
lsbc <- c("dark.cyano", "lichen", "moss")
not.hab <- c("gravel.1mm.2mm", "ss.2mm.10mm", "ms.10mm.30mm")

data <- data %>%
  mutate(total_hits = bare.soil + dark.cyano + lichen + moss + light.cyano + gravel.1mm.2mm + ss.2mm.10mm + ms.10mm.30mm) %>%
  mutate(total_BSC = dark.cyano + lichen + moss + light.cyano) %>%
  mutate(LSBC = dark.cyano + lichen + moss) %>%
  mutate(not.hab = gravel.1mm.2mm + ss.2mm.10mm + ms.10mm.30mm) %>%
  mutate(total.hab = total_hits - not.hab)

#### Calculate percent covers ####

data <- data %>%
  mutate(total_bsc_cover = (total_BSC/total.points)*100) %>%
  mutate(lsbc_cover = (LSBC/total.points)*100) %>%
  mutate(lc_cover = (light.cyano/total.points)*100) 

#### Check data structure, convert factors where needed ####

str(data)
```

    ## 'data.frame':    90 obs. of  32 variables:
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
    ##  $ total_hits               : num  25 26 25 25 25 27 27.5 23 25 26.5 ...
    ##  $ total_BSC                : num  24 25 25 25 24 26 26.5 23 24 24.5 ...
    ##  $ LSBC                     : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ not.hab                  : int  1 1 0 0 1 1 1 0 1 2 ...
    ##  $ total.hab                : num  24 25 25 25 24 26 26.5 23 24 24.5 ...
    ##  $ total_bsc_cover          : num  96 96.2 100 100 96 ...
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

    ## 'data.frame':    90 obs. of  34 variables:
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
    ##  $ total_hits               : num  25 26 25 25 25 27 27.5 23 25 26.5 ...
    ##  $ total_BSC                : num  24 25 25 25 24 26 26.5 23 24 24.5 ...
    ##  $ LSBC                     : num  1 4 0 0 1 4 0.5 3 0 2.5 ...
    ##  $ not.hab                  : int  1 1 0 0 1 1 1 0 1 2 ...
    ##  $ total.hab                : num  24 25 25 25 24 26 26.5 23 24 24.5 ...
    ##  $ total_bsc_cover          : num  96 96.2 100 100 96 ...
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

# 03.Data Exploration for Crust Cover

``` r
#### 01. Outliers X & Y ####

ggplot(data, aes(y = lsbc_cover)) +
  geom_boxplot() ## a few issues here
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-1.png)<!-- -->

``` r
ggplot(data, aes(y = total_bsc_cover)) +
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
## for total 

ggplot(data, aes(x = Treatment, y = total_bsc_cover)) +
  geom_boxplot() ## slightly higher var in control but not too bad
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

hist(data$total_bsc_cover, breaks = 100) ## high on 100s (heavy left-skew)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-7.png)<!-- -->

``` r
qqnorm(data$total_bsc_cover)
qqline(data$total_bsc_cover, col = "purple", lwd = 2) ## Really not good
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-8.png)<!-- -->

``` r
#### 04. Zero Trouble ####

## excess of zeros for lsbc, not total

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
## Total BSC cover over time and by treatment 

ggplot(data, aes(x = Treatment, y = total_bsc_cover, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Zuur%20Checklist%20for%20Capsule%20Data-10.png)<!-- -->

``` r
#### 0.7 Interactions ####

## From examining boxplots it looks like there is a pretty strong Seasonal effect on Treatment, particularly for total BSC (not really noticeable for LSBC)

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot.
```

# 04. LMM for Total Biocrust Cover

We’ll start out attempting a linear mixed model on the untransformed
percent cover data. If fit is poor, we’ll transform and adapt as
necessary.

``` r
total.mod1 <- lmer(total_bsc_cover ~ Treatment*Season + (1|Block/plot_fixed),
                  data = data)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(total.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 675.4
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.84788 -0.42535  0.04258  0.46668  2.05156 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept)   0.0     0.000  
    ##  Block            (Intercept)  38.4     6.197  
    ##  Residual                     167.4    12.940  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error      df t value
    ## (Intercept)                           95.816      4.537  63.359  21.119
    ## Treatmentcapsule                       1.415      5.787  72.000   0.244
    ## Treatmentcontrol                       1.721      5.787  72.000   0.297
    ## SeasonOctober 2024                    -3.746      5.787  72.000  -0.647
    ## SeasonMarch 2025                     -35.416      5.787  72.000  -6.120
    ## Treatmentcapsule:SeasonOctober 2024   -1.007      8.184  72.000  -0.123
    ## Treatmentcontrol:SeasonOctober 2024  -10.914      8.184  72.000  -1.334
    ## Treatmentcapsule:SeasonMarch 2025      7.785      8.184  72.000   0.951
    ## Treatmentcontrol:SeasonMarch 2025     -6.121      8.184  72.000  -0.748
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                       0.808    
    ## Treatmentcontrol                       0.767    
    ## SeasonOctober 2024                     0.520    
    ## SeasonMarch 2025                    4.42e-08 ***
    ## Treatmentcapsule:SeasonOctober 2024    0.902    
    ## Treatmentcontrol:SeasonOctober 2024    0.187    
    ## Treatmentcapsule:SeasonMarch 2025      0.345    
    ## Treatmentcontrol:SeasonMarch 2025      0.457    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.638                                                
    ## Trtmntcntrl     -0.638  0.500                                         
    ## SsnOctb2024     -0.638  0.500    0.500                                
    ## SsnMrch2025     -0.638  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.451 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.451 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.451 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.451 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500         
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
  ## estimated variance at the Plot:Block level is basically zero. 

## post-hoc tests

plot(total.mod1) ## some strange patterns in the resids (backwards funnel)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-1.png)<!-- -->

``` r
qqnorm(resid(total.mod1))
qqline(resid(total.mod1), col = "hotpink") ## bad fit at bottom endge 
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-2.png)<!-- -->

``` r
#### Try a cube transformation to address left skew?

total.mod2 <- lmer(total_bsc_cover^3 ~ Treatment*Season + (1|Block/plot_fixed),
                  data = data)
```

    ## boundary (singular) fit: see help('isSingular')

    ## Warning in as_lmerModLT(model, devfun): Model may not have converged with 1
    ## eigenvalue close to zero: 7.8e-09

``` r
summary(total.mod2) ## <- same issue with plot/block variance
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2225.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.54526 -0.53951 -0.00785  0.47634  2.75508 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance  Std.Dev.
    ##  plot_fixed:Block (Intercept) 0.000e+00      0  
    ##  Block            (Intercept) 1.976e+09  44448  
    ##  Residual                     3.706e+10 192515  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          8.821e+05  6.248e+04  3.694e+02  14.119
    ## Treatmentcapsule                     4.176e+04  8.610e+04  1.540e+20   0.485
    ## Treatmentcontrol                     4.885e+04  8.610e+04  5.490e+19   0.567
    ## SeasonOctober 2024                  -9.089e+04  8.610e+04  1.469e+20  -1.056
    ## SeasonMarch 2025                    -5.768e+05  8.610e+04  5.870e+19  -6.700
    ## Treatmentcapsule:SeasonOctober 2024 -1.376e+04  1.218e+05  1.002e+21  -0.113
    ## Treatmentcontrol:SeasonOctober 2024 -2.502e+05  1.218e+05  1.904e+20  -2.055
    ## Treatmentcapsule:SeasonMarch 2025    1.068e+05  1.218e+05  2.579e+20   0.877
    ## Treatmentcontrol:SeasonMarch 2025   -1.371e+05  1.218e+05  1.052e+20  -1.126
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.6276    
    ## Treatmentcontrol                      0.5704    
    ## SeasonOctober 2024                    0.2911    
    ## SeasonMarch 2025                    2.09e-11 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.9100    
    ## Treatmentcontrol:SeasonOctober 2024   0.0399 *  
    ## Treatmentcapsule:SeasonMarch 2025     0.3806    
    ## Treatmentcontrol:SeasonMarch 2025     0.2602    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.689                                                
    ## Trtmntcntrl     -0.689  0.500                                         
    ## SsnOctb2024     -0.689  0.500    0.500                                
    ## SsnMrch2025     -0.689  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.487 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.487 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.487 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.487 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500         
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
## post-hoc tests

plot(total.mod2) ## still issues here
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-3.png)<!-- -->

``` r
qqnorm(resid(total.mod2))
qqline(resid(total.mod2), col = "purple") ## resids actually much better 
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-4.png)<!-- -->

``` r
#### Try to adjust for variance estimate issues ####

##Try removing plot from random effect structure? 

total.mod3 <- lmer(total_bsc_cover^3 ~ Treatment*Season + (1|Block),
                  data = data)
```

    ## Warning in as_lmerModLT(model, devfun): Model may not have converged with 1
    ## eigenvalue close to zero: 7.8e-09

``` r
summary(total.mod3) ## <- convergence warning 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2225.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.54526 -0.53951 -0.00785  0.47634  2.75508 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance  Std.Dev.
    ##  Block    (Intercept) 1.976e+09  44447  
    ##  Residual             3.706e+10 192515  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          8.821e+05  6.248e+04  3.694e+02  14.119
    ## Treatmentcapsule                     4.176e+04  8.610e+04  6.338e+22   0.485
    ## Treatmentcontrol                     4.885e+04  8.610e+04  2.433e+21   0.567
    ## SeasonOctober 2024                  -9.089e+04  8.610e+04  5.246e+21  -1.056
    ## SeasonMarch 2025                    -5.768e+05  8.610e+04  5.217e+21  -6.700
    ## Treatmentcapsule:SeasonOctober 2024 -1.376e+04  1.218e+05  2.828e+21  -0.113
    ## Treatmentcontrol:SeasonOctober 2024 -2.502e+05  1.218e+05  1.039e+21  -2.055
    ## Treatmentcapsule:SeasonMarch 2025    1.068e+05  1.218e+05  7.945e+21   0.877
    ## Treatmentcontrol:SeasonMarch 2025   -1.371e+05  1.218e+05  3.982e+20  -1.126
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.6276    
    ## Treatmentcontrol                      0.5704    
    ## SeasonOctober 2024                    0.2911    
    ## SeasonMarch 2025                    2.09e-11 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.9100    
    ## Treatmentcontrol:SeasonOctober 2024   0.0399 *  
    ## Treatmentcapsule:SeasonMarch 2025     0.3806    
    ## Treatmentcontrol:SeasonMarch 2025     0.2602    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.689                                                
    ## Trtmntcntrl     -0.689  0.500                                         
    ## SsnOctb2024     -0.689  0.500    0.500                                
    ## SsnMrch2025     -0.689  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.487 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.487 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.487 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.487 -0.354   -0.707   -0.354 -0.707  0.250         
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

plot(total.mod3) ## still issues here
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-5.png)<!-- -->

``` r
qqnorm(resid(total.mod3))
qqline(resid(total.mod3), col = "orange")
```

![](Capsule_Cover_Analysis_files/figure-gfm/LMM%20on%20Raw%20Perc%20Cover%20total%20bsc-6.png)<!-- -->

``` r
#### Try just plot? More in line with what I think Darren did ####

total.mod4 <- lmer(total_bsc_cover^3 ~ Treatment*Season + (1|plot_fixed),
                  data = data)
```

    ## boundary (singular) fit: see help('isSingular')

    ## Warning in as_lmerModLT(model, devfun): Model may not have converged with 1
    ## eigenvalue close to zero: 8.3e-09

``` r
summary(total.mod4) ## also throws a convergence warning. 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2226
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.77533 -0.53012  0.01309  0.47310  2.76420 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev.
    ##  plot_fixed (Intercept) 0.000e+00      0  
    ##  Residual               3.904e+10 197580  
    ## Number of obs: 90, groups:  plot_fixed, 30
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          8.821e+05  6.248e+04  2.561e+36  14.119
    ## Treatmentcapsule                     4.176e+04  8.836e+04  2.561e+36   0.473
    ## Treatmentcontrol                     4.885e+04  8.836e+04  2.561e+36   0.553
    ## SeasonOctober 2024                  -9.089e+04  8.836e+04  2.561e+36  -1.029
    ## SeasonMarch 2025                    -5.768e+05  8.836e+04  2.561e+36  -6.528
    ## Treatmentcapsule:SeasonOctober 2024 -1.376e+04  1.250e+05  2.561e+36  -0.110
    ## Treatmentcontrol:SeasonOctober 2024 -2.502e+05  1.250e+05  2.561e+36  -2.002
    ## Treatmentcapsule:SeasonMarch 2025    1.068e+05  1.250e+05  2.561e+36   0.854
    ## Treatmentcontrol:SeasonMarch 2025   -1.371e+05  1.250e+05  2.561e+36  -1.097
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.6365    
    ## Treatmentcontrol                      0.5803    
    ## SeasonOctober 2024                    0.3037    
    ## SeasonMarch 2025                    6.66e-11 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.9123    
    ## Treatmentcontrol:SeasonOctober 2024   0.0453 *  
    ## Treatmentcapsule:SeasonMarch 2025     0.3929    
    ## Treatmentcontrol:SeasonMarch 2025     0.2726    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.707                                                
    ## Trtmntcntrl     -0.707  0.500                                         
    ## SsnOctb2024     -0.707  0.500    0.500                                
    ## SsnMrch2025     -0.707  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.500 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.500 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.500 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.500 -0.354   -0.707   -0.354 -0.707  0.250         
    ##                 Trtmntcn:SO2024 Trtmntcp:SM2025
    ## Tretmntcpsl                                    
    ## Trtmntcntrl                                    
    ## SsnOctb2024                                    
    ## SsnMrch2025                                    
    ## Trtmntcp:SO2024                                
    ## Trtmntcn:SO2024                                
    ## Trtmntcp:SM2025  0.250                         
    ## Trtmntcn:SM2025  0.500           0.500         
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
ranef(total.mod4)
```

    ## $plot_fixed
    ##       (Intercept)
    ## p1_b            0
    ## p1_c            0
    ## p1_p            0
    ## p10_b           0
    ## p10_c           0
    ## p10_p           0
    ## p2_b            0
    ## p2_c            0
    ## p2_p            0
    ## p3_b            0
    ## p3_c            0
    ## p3_p            0
    ## p4_b            0
    ## p4_c            0
    ## p4_p            0
    ## p5_b            0
    ## p5_c            0
    ## p5_p            0
    ## p6_b            0
    ## p6_c            0
    ## p6_p            0
    ## p7_b            0
    ## p7_c            0
    ## p7_p            0
    ## p8_b            0
    ## p8_c            0
    ## p8_p            0
    ## p9_b            0
    ## p9_c            0
    ## p9_p            0
    ## 
    ## with conditional variances for "plot_fixed"

Seems like there are some issues here: model is really complex but data
really don’t vary that much between treatments, plots, or blocks and
differences in total cover seem to be mainly related to light cyano
colonization (which is high everywhere). We can test that directly and
see if it supports omission from the paper.

# 05. LMM for Light Cyano Cover

``` r
#### Light data exploration ####

hist(data$lc_cover, breaks = 100) ## slightly left-skewed
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-1.png)<!-- -->

``` r
ggplot(data, aes(x = Treatment, y = lc_cover, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3) ## essentially exactly the same, with more variance in control 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-2.png)<!-- -->

``` r
#### Build Model ####

LC_mod1 <- lmer(lc_cover ~ Treatment*Season + (1|Block/plot_fixed),
                data = data)

summary(LC_mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lc_cover ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 694.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.3911 -0.5896  0.0183  0.7419  1.9261 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept)   8.93    2.988  
    ##  Block            (Intercept)  65.16    8.072  
    ##  Residual                     199.17   14.113  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error      df t value
    ## (Intercept)                           85.415      5.227  54.430  16.340
    ## Treatmentcapsule                      -3.661      6.451  67.490  -0.568
    ## Treatmentcontrol                     -12.335      6.451  67.490  -1.912
    ## SeasonOctober 2024                    -1.470      6.311  54.000  -0.233
    ## SeasonMarch 2025                     -35.415      6.311  54.000  -5.611
    ## Treatmentcapsule:SeasonOctober 2024    1.254      8.926  54.000   0.140
    ## Treatmentcontrol:SeasonOctober 2024   -0.259      8.926  54.000  -0.029
    ## Treatmentcapsule:SeasonMarch 2025      7.261      8.926  54.000   0.814
    ## Treatmentcontrol:SeasonMarch 2025     13.535      8.926  54.000   1.516
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.5722    
    ## Treatmentcontrol                      0.0601 .  
    ## SeasonOctober 2024                    0.8168    
    ## SeasonMarch 2025                    7.11e-07 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.8888    
    ## Treatmentcontrol:SeasonOctober 2024   0.9770    
    ## Treatmentcapsule:SeasonMarch 2025     0.4195    
    ## Treatmentcontrol:SeasonMarch 2025     0.1353    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.617                                                
    ## Trtmntcntrl     -0.617  0.500                                         
    ## SsnOctb2024     -0.604  0.489    0.489                                
    ## SsnMrch2025     -0.604  0.489    0.489    0.500                       
    ## Trtmntcp:SO2024  0.427 -0.692   -0.346   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.427 -0.346   -0.692   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.427 -0.692   -0.346   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.427 -0.346   -0.692   -0.354 -0.707  0.250         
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

    ## [1] 718.3411

``` r
## post-hoc tests

plot(LC_mod1) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-3.png)<!-- -->

``` r
qqnorm(resid(LC_mod1))
qqline(resid(LC_mod1), col = "hotpink") ## fit is okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-4.png)<!-- -->

``` r
#### Compare without Plot as fixed effect ####

LC_mod1.5 <- lmer(lc_cover ~ Treatment*Season + (1|Block),
                data = data)

summary(LC_mod1.5)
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
AIC(LC_mod1.5) ## no difference 
```

    ## [1] 716.4508

``` r
anova(LC_mod1.5)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                   Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Treatment         1134.5   567.3     2    72  2.7555   0.07029 .  
    ## Season           15602.9  7801.4     2    72 37.8959 5.709e-12 ***
    ## Treatment:Season   629.1   157.3     4    72  0.7639   0.55217    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### Drop Interaction of Treatment and Season? ####

LC_mod2 <- lmer(lc_cover ~ Treatment + Season + (1|Block/plot_fixed),
                data = data)

summary(LC_mod2) ## singular fit
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lc_cover ~ Treatment + Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 721.2
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.5419 -0.5591  0.1192  0.6988  1.8323 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept)   9.892   3.145  
    ##  Block            (Intercept)  65.161   8.072  
    ##  Residual                     196.278  14.010  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                    Estimate Std. Error       df t value Pr(>|t|)    
    ## (Intercept)         82.9936     4.2906  31.4312  19.343  < 2e-16 ***
    ## Treatmentcapsule    -0.8231     3.8812  18.0000  -0.212   0.8344    
    ## Treatmentcontrol    -7.9094     3.8812  18.0000  -2.038   0.0565 .  
    ## SeasonOctober 2024  -1.1381     3.6173  57.9996  -0.315   0.7542    
    ## SeasonMarch 2025   -28.4827     3.6173  57.9996  -7.874 9.97e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Trtmntcp Trtmntcn SO2024
    ## Tretmntcpsl -0.452                         
    ## Trtmntcntrl -0.452  0.500                  
    ## SsnOctb2024 -0.422  0.000    0.000         
    ## SsnMrch2025 -0.422  0.000    0.000    0.500

``` r
AIC(LC_mod2) ## AIC higher
```

    ## [1] 737.2057

``` r
## keep interaction in the model 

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

plot(LC_mod3) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-5.png)<!-- -->

``` r
qqnorm(resid(LC_mod3))
qqline(resid(LC_mod3), col = "hotpink") ## Fit here is better 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-6.png)<!-- -->

``` r
## interaction is not significant --remove?

LC_mod4 <- lmer(asin_lc ~ Treatment + Season + (1|Block),
                data = data) ## make sure it's the same as Helen's syntax, just in case 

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

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-7.png)<!-- -->

``` r
qqnorm(resid(LC_mod4))
qqline(resid(LC_mod4), col = "green")
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-8.png)<!-- -->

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

Asin without interaction fits better.

``` r
data <- data %>%
  mutate(og_lc_rounded = round(LCyanoCover, digits = 2)) %>%
  mutate(new_lc_rounded = round(lc_cover, digits = 2)) %>%
  mutate(lc_diff_detail = if_else(og_lc_rounded == new_lc_rounded,
                              NA_character_,
                              paste0(og_lc_rounded, " → ", new_lc_rounded)))

data %>%
  filter(!is.na(lc_diff_detail)) %>%
  dplyr::select(lc_diff_detail) %>%
  print()
```

    ##    lc_diff_detail
    ## 1      95.83 → 92
    ## 2      84 → 80.77
    ## 3      95.83 → 92
    ## 4   84.62 → 81.48
    ## 5   98.11 → 94.55
    ## 6        100 → 96
    ## 7     100 → 91.67
    ## 8   84.62 → 75.86
    ## 9   84.44 → 77.55
    ## 10     86.96 → 80
    ## 11  70.83 → 65.38
    ## 12  89.43 → 82.71
    ## 13  80.85 → 74.51
    ## 14     32 → 30.77
    ## 15    100 → 95.83
    ## 16  96.55 → 93.33
    ## 17       100 → 88
    ## 18     83.33 → 80
    ## 19     86.96 → 80
    ## 20     82.61 → 76
    ## 21     90.91 → 80
    ## 22     83.33 → 80
    ## 23      87.5 → 84
    ## 24   87.5 → 80.77
    ## 25  85.71 → 82.35
    ## 26  77.55 → 74.51
    ## 27     95.83 → 92
    ## 28  61.22 → 58.82
    ## 29     94.74 → 72
    ## 30     94.12 → 64
    ## 31        80 → 48
    ## 32        85 → 68
    ## 33       100 → 48
    ## 34     95.24 → 80
    ## 35     73.91 → 68
    ## 36     76.19 → 64
    ## 37     83.33 → 80
    ## 38     77.27 → 68
    ## 39     65.22 → 60
    ## 40     45.83 → 44
    ## 41     58.33 → 56
    ## 42     36.36 → 32
    ## 43     39.13 → 36
    ## 44        50 → 48
    ## 45        50 → 48
    ## 46     21.05 → 16
    ## 47     20.83 → 20
    ## 48     33.33 → 32
    ## 49     20.83 → 20

There are a few places where there were errors in the pre-calculated
“total cover” columns in excel that have been rectified in my script.
Keep going with the columns calculated in-script (errors corrected).

***LC_mod4 is thus the best fitting model***

Get estimated marginal means and differences between treatments for
LC_mod3.

``` r
anova(LC_mod4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##            Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Treatment 0.11065 0.05533     2    76  1.7294    0.1843    
    ## Season    2.18526 1.09263     2    76 34.1549 2.616e-11 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### Model-scale estimates ####

## treatment only 

trt.emm.tran <- emmeans(LC_mod4, ~Treatment)

pairs(trt.emm.tran, type = "tukey")
```

    ##  contrast            estimate     SE df t.ratio p.value
    ##  broadcast - capsule   0.0218 0.0462 76   0.473  0.8844
    ##  broadcast - control   0.0829 0.0462 76   1.794  0.1784
    ##  capsule - control     0.0610 0.0462 76   1.321  0.3878
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## season-only 

trt.szn.tran <- emmeans(LC_mod4, ~Season)

pairs(trt.szn.tran, type = "tukey")
```

    ##  contrast                  estimate     SE df t.ratio p.value
    ##  March 2024 - October 2024   0.0325 0.0462 76   0.704  0.7616
    ##  March 2024 - March 2025     0.3456 0.0462 76   7.484  <.0001
    ##  October 2024 - March 2025   0.3131 0.0462 76   6.779  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
#### generate cld for figures #### 

## treatment only 

LC.mod4_cld.trt <- cld(trt.emm.tran, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod4_cld.trt$.group <- trimws(LC.mod4_cld.trt$.group)

## szn only 

LC.mod4_cld.szn <- cld(trt.szn.tran, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod4_cld.szn$.group <- trimws(LC.mod4_cld.szn$.group)
```

``` r
#### Backtransformed estimates (just to see on response scale) ####

## create object describing what we did in the model 
LC.rg <- ref_grid(LC_mod4, tran = "asin.sqrt")

## Backtransformed Emmeans for just Treatments

trt.emm <- emmeans(LC.rg, ~Treatment, type = "response") 

regrid(trt.emm, type = "response") ## back-transform using regrid
```

    ##  Treatment emmean     SE   df lower.CL upper.CL
    ##  broadcast  0.756 0.0378 21.6    0.678    0.835
    ##  capsule    0.737 0.0387 21.6    0.657    0.818
    ##  control    0.682 0.0410 21.6    0.597    0.767
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(trt.emm, type = "response")) ## get back-transformed pairs; multiply by 100 for percentages
```

    ##  contrast            estimate     SE   df t.ratio p.value
    ##  broadcast - capsule   0.0190 0.0402 21.6   0.473  0.8848
    ##  broadcast - control   0.0743 0.0414 21.6   1.794  0.1951
    ##  capsule - control     0.0554 0.0419 21.6   1.322  0.3988
    ## 
    ## Results are averaged over the levels of: Season 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
## emmeans for just season 

szn.emm <- emmeans(LC.rg, ~Season, type = "response")

regrid(szn.emm, type = "response")
```

    ##  Season       emmean     SE   df lower.CL upper.CL
    ##  March 2024    0.830 0.0331 21.6    0.761    0.898
    ##  October 2024  0.805 0.0349 21.6    0.732    0.877
    ##  March 2025    0.515 0.0440 21.6    0.423    0.606
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(szn.emm, type = "response"))
```

    ##  contrast                  estimate     SE   df t.ratio p.value
    ##  March 2024 - October 2024   0.0251 0.0357 21.6   0.704  0.7637
    ##  March 2024 - March 2025     0.3153 0.0415 21.6   7.599  <.0001
    ##  October 2024 - March 2025   0.2901 0.0421 21.6   6.891  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

# 05.b Plot Raw Data w cld letters imported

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
    LC.mod4_cld.trt %>% 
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
    LC.mod4_cld.szn %>% 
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

# 06. LMM for LSBC Cover

``` r
data <- data %>%
  mutate(og_lsbc_rounded = round(LSBcover, digits = 2)) %>%
  mutate(new_lsbc_rounded = round(lsbc_cover, digits = 2)) %>%
  mutate(lsbc_diff_detail = if_else(og_lsbc_rounded == new_lsbc_rounded,
                              NA_character_,
                              paste0(og_lsbc_rounded, " → ", new_lsbc_rounded)))

data %>%
  filter(!is.na(lsbc_diff_detail)) %>%
  dplyr::select(lsbc_diff_detail) %>%
  print()
```

    ##    lsbc_diff_detail
    ## 1          4.17 → 4
    ## 2        16 → 15.38
    ## 3          4.17 → 4
    ## 4     15.38 → 14.81
    ## 5       1.89 → 1.82
    ## 6     11.36 → 10.42
    ## 7     15.38 → 13.79
    ## 8      11.11 → 10.2
    ## 9        17.39 → 16
    ## 10    29.17 → 26.92
    ## 11      10.16 → 9.4
    ## 12    19.15 → 17.65
    ## 13       68 → 65.38
    ## 14      3.45 → 3.33
    ## 15        12.5 → 12
    ## 16       13.04 → 12
    ## 17         4.55 → 4
    ## 18       16.67 → 16
    ## 19        12.5 → 12
    ## 20      8.33 → 7.69
    ## 21    14.29 → 13.73
    ## 22      2.04 → 1.96
    ## 23      6.12 → 5.88
    ## 24       26.09 → 24
    ## 25       13.64 → 12
    ## 26       13.04 → 12
    ## 27         8.33 → 8
    ## 28          25 → 24
    ## 29       31.82 → 28
    ## 30       26.09 → 24
    ## 31          25 → 24
    ## 32         8.33 → 8
    ## 33       16.67 → 16

Slightly different values between the cleaned and uncleaned data.

``` r
#### Run maximal model ####

LSBC.mod1 <- lmer(lsbc_cover ~ Treatment*Season + (1|Block/plot_fixed),
                  data = data)

summary(LSBC.mod1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lsbc_cover ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 645.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.68257 -0.47718 -0.00566  0.40430  2.74463 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept) 37.92    6.158   
    ##  Block            (Intercept) 40.17    6.338   
    ##  Residual                     88.57    9.411   
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          10.401551   4.082345  45.309272   2.548
    ## Treatmentcapsule                      5.076172   5.029605  50.429928   1.009
    ## Treatmentcontrol                     14.055199   5.029605  50.429928   2.794
    ## SeasonOctober 2024                   -2.276061   4.208700  53.999942  -0.541
    ## SeasonMarch 2025                     -0.001551   4.208700  53.999942   0.000
    ## Treatmentcapsule:SeasonOctober 2024  -2.260486   5.952001  53.999942  -0.380
    ## Treatmentcontrol:SeasonOctober 2024 -10.654897   5.952001  53.999942  -1.790
    ## Treatmentcapsule:SeasonMarch 2025     0.523828   5.952001  53.999942   0.088
    ## Treatmentcontrol:SeasonMarch 2025   -19.655199   5.952001  53.999942  -3.302
    ##                                     Pr(>|t|)   
    ## (Intercept)                          0.01430 * 
    ## Treatmentcapsule                     0.31767   
    ## Treatmentcontrol                     0.00733 **
    ## SeasonOctober 2024                   0.59087   
    ## SeasonMarch 2025                     0.99971   
    ## Treatmentcapsule:SeasonOctober 2024  0.70559   
    ## Treatmentcontrol:SeasonOctober 2024  0.07904 . 
    ## Treatmentcapsule:SeasonMarch 2025    0.93020   
    ## Treatmentcontrol:SeasonMarch 2025    0.00171 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.616                                                
    ## Trtmntcntrl     -0.616  0.500                                         
    ## SsnOctb2024     -0.515  0.418    0.418                                
    ## SsnMrch2025     -0.515  0.418    0.418    0.500                       
    ## Trtmntcp:SO2024  0.364 -0.592   -0.296   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.364 -0.296   -0.592   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.364 -0.592   -0.296   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.364 -0.296   -0.592   -0.354 -0.707  0.250         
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

LSBC.mod2 <- lmer(sqrt(lsbc_cover) ~ Treatment*Season + (1|Block/plot_fixed),
                  data = data)

summary(LSBC.mod2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: sqrt(lsbc_cover) ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 342.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.70881 -0.52391  0.06598  0.48614  1.83153 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept) 0.9235   0.961   
    ##  Block            (Intercept) 1.5098   1.229   
    ##  Residual                     2.0078   1.417   
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error        df t value
    ## (Intercept)                          2.896079   0.666410 35.311669   4.346
    ## Treatmentcapsule                     0.888804   0.765666 49.349320   1.161
    ## Treatmentcontrol                     0.957461   0.765666 49.349320   1.250
    ## SeasonOctober 2024                  -0.678369   0.633683 54.000003  -1.071
    ## SeasonMarch 2025                    -0.450723   0.633683 54.000003  -0.711
    ## Treatmentcapsule:SeasonOctober 2024  0.135310   0.896163 54.000003   0.151
    ## Treatmentcontrol:SeasonOctober 2024 -1.110443   0.896163 54.000003  -1.239
    ## Treatmentcapsule:SeasonMarch 2025   -0.006167   0.896163 54.000003  -0.007
    ## Treatmentcontrol:SeasonMarch 2025   -2.043509   0.896163 54.000003  -2.280
    ##                                     Pr(>|t|)    
    ## (Intercept)                         0.000112 ***
    ## Treatmentcapsule                    0.251298    
    ## Treatmentcontrol                    0.217016    
    ## SeasonOctober 2024                  0.289148    
    ## SeasonMarch 2025                    0.479976    
    ## Treatmentcapsule:SeasonOctober 2024 0.880548    
    ## Treatmentcontrol:SeasonOctober 2024 0.220664    
    ## Treatmentcapsule:SeasonMarch 2025   0.994535    
    ## Treatmentcontrol:SeasonMarch 2025   0.026564 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.574                                                
    ## Trtmntcntrl     -0.574  0.500                                         
    ## SsnOctb2024     -0.475  0.414    0.414                                
    ## SsnMrch2025     -0.475  0.414    0.414    0.500                       
    ## Trtmntcp:SO2024  0.336 -0.585   -0.293   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.336 -0.293   -0.585   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.336 -0.585   -0.293   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.336 -0.293   -0.585   -0.354 -0.707  0.250         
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

plot(LSBC.mod2)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-3.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod2))
qqline(resid(LSBC.mod2), col = "pink") ## fit is slightly better
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-4.png)<!-- -->

``` r
  ## interesting that some of the effects have changed? 

#### Compare to Helen's Output (remove plot effect) ####

LSBC.mod3 <- lmer(sqrt(lsbc_cover) ~ Treatment*Season + (1|Block),
                  data = data)

summary(LSBC.mod3)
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
anova(LSBC.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                  Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## Treatment        19.292  9.6462     2    72  3.5722 0.03318 *
    ## Season           23.097 11.5486     2    72  4.2767 0.01758 *
    ## Treatment:Season 14.053  3.5131     4    72  1.3010 0.27785  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests

plot(LSBC.mod3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-5.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod3))
qqline(resid(LSBC.mod3), col = "pink") ## fit is better 
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-6.png)<!-- -->

``` r
#### Remove interaction? ####

LSBC.mod4 <- lmer(sqrt(lsbc_cover) ~ Treatment + Season + (1|Block),
                  data = data)

summary(LSBC.mod4)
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
anova(LSBC.mod4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##           Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## Treatment 19.292  9.6462     2    76  3.5165 0.03463 *
    ## Season    23.097 11.5486     2    76  4.2100 0.01845 *
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests

plot(LSBC.mod4)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-7.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod4))
qqline(resid(LSBC.mod4), col = "purple") ## fit is a bit worse 
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-8.png)<!-- -->

``` r
anova(LSBC.mod3, LSBC.mod4) ## AIC not significantly lower with interaction removed, fit looks worse. Keep interaction. 
```

    ## refitting model(s) with ML (instead of REML)

    ## Data: data
    ## Models:
    ## LSBC.mod4: sqrt(lsbc_cover) ~ Treatment + Season + (1 | Block)
    ## LSBC.mod3: sqrt(lsbc_cover) ~ Treatment * Season + (1 | Block)
    ##           npar    AIC    BIC  logLik -2*log(L)  Chisq Df Pr(>Chisq)
    ## LSBC.mod4    7 374.09 391.58 -180.04    360.09                     
    ## LSBC.mod3   11 376.50 404.00 -177.25    354.50 5.5827  4     0.2326

Seems like sqrt is a better fitting model. Want to get back-transformed
model estimates for that; Helen used just Block as random effect.
Proceed with mod 3

``` r
anova(LSBC.mod3)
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

emm_trt <- emmeans(LSBC.mod3, ~Treatment)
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

emm_szn <- emmeans(LSBC.mod3, ~Season)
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

emm_combo <- emmeans(LSBC.mod3, ~Treatment*Season) ## interaction isn't significant in model 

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

LSBC.mod3.cld_trt <- cld(emm_trt, Letters = letters)
LSBC.mod3.cld_trt$.group <- trimws(LSBC.mod3.cld_trt$.group) ## trim leading white space before letters

LSBC.mod3.cld_trt <- as.data.frame(LSBC.mod3.cld_trt)

## get cld for szn 

LSBC.mod3.cld_szn <- cld(emm_szn, Letters = letters)
LSBC.mod3.cld_szn$.group <- trimws(LSBC.mod3.cld_szn$.group) ## trim leading white space before letters

LSBC.mod3.cld_szn <- as.data.frame(LSBC.mod3.cld_szn)

#### Back-transformed estimates (just to see on response scale) ####

## create object describing what we did in the model 

LSBC.rg <- ref_grid(LSBC.mod3, tran = "sqrt")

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

LSBC.mod3_emm <- emmeans(LSBC.rg, ~ Treatment*Season, type = "response")

regrid(LSBC.mod3_emm, type = "response")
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
pairs(regrid(LSBC.mod3_emm, type = "response"))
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

## 06.b Plot LSBC Cover Data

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
    LSBC.mod3.cld_trt %>% 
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
  geom_point(data = LSBC.mod3.cld_trt,
           aes(x = Treatment, y = emmean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = LSBC.mod3.cld_trt,
                aes(x = Treatment,
                    ymin = emmean - SE,
                    ymax = emmean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = LSBC.mod3.cld_trt,
          inherit.aes = FALSE,
          x = LSBC.mod3.cld_trt$Treatment,
          y = LSBC.mod3.cld_trt$upper.CL,
          label = LSBC.mod3.cld_trt$.group,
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
    LSBC.mod3.cld_szn %>% 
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

# 07. BAMU Seedling Counts

Both the capsules and the broadcast mix included Baileya multiradiata
(Desert Marigold) seeds. Want to compare efficacy of seedling
establishment by treatment.

``` r
#### 01. Outliers X & Y ####

ggplot(data, aes(y = BAMUseedlings)) +
  geom_boxplot() ## Issues here (basically anything non-zero is an outlier)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-1.png)<!-- -->

``` r
#### 02. Homogeneity of Variance ####

## By treatment

ggplot(data, aes(x = Treatment, y = BAMUseedlings)) +
  geom_boxplot() ## slightly higher var in broadcast/capsule
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-2.png)<!-- -->

``` r
## By Season 
ggplot(data, aes(x = Season, y = BAMUseedlings)) +
  geom_boxplot() ## way unequal (none after March 2024)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-3.png)<!-- -->

``` r
#### 03. Normality/Distribution ####

hist(data$BAMUseedlings, breaks = 20) ## looooots of zeros 
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-4.png)<!-- -->

``` r
qqnorm(data$BAMUseedlings)
qqline(data$BAMUseedlings, col = "hotpink", lwd = 2) ## not great, but the model residuals are more important
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-5.png)<!-- -->

``` r
  ## probably want to use a Poisson (or ZIP or ZINB) model

#### 04. Zero Trouble ####

## already know there are too many zeros

#### 0.5 Colinearity of Predictors ####

## not really applicable since the "predictors" are essentially just the categorical treatments and seasons
## we do want to include random effects for Block and Plot given the repeated measures

#### 0.6 Relationships X & Y ####

ggplot(data, aes(x = Treatment, y = BAMUseedlings, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-6.png)<!-- -->

``` r
## Total BSC cover over time and by treatment 

ggplot(data, aes(x = Treatment, y = total_bsc_cover, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~Season, ncol = 3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Data%20Exploration-7.png)<!-- -->

``` r
#### 0.7 Interactions ####

## Really only got seedlings to come up in March 2024

#### 0.8 Independence ####

## Spatial and temporal dependence can be dealt with by adding random effects for Block/Plot.
```

We want to start with a basic poisson GLMM, then move to zero-inflated
models if necessary.

``` r
#### Build max poisson model ####

bamu.mod1 <- glmmTMB(BAMUseedlings ~ Treatment*Season + (1|Block/plot_fixed),
                     data = data,
                     family = "poisson")

summary(bamu.mod1)
```

    ##  Family: poisson  ( log )
    ## Formula:          BAMUseedlings ~ Treatment * Season + (1 | Block/plot_fixed)
    ## Data: data
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##     137.5     165.0     -57.8     115.5        79 
    ## 
    ## Random effects:
    ## 
    ## Conditional model:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept) 0.2047   0.4524  
    ##  Block            (Intercept) 0.1127   0.3358  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Conditional model:
    ##                                      Estimate Std. Error z value Pr(>|z|)
    ## (Intercept)                           1.76632        NaN     NaN      NaN
    ## Treatmentcapsule                      0.02467        NaN     NaN      NaN
    ## Treatmentcontrol                    -36.33368        NaN     NaN      NaN
    ## SeasonOctober 2024                  -24.06881        NaN     NaN      NaN
    ## SeasonMarch 2025                    -24.06881        NaN     NaN      NaN
    ## Treatmentcapsule:SeasonOctober 2024  -0.93989        NaN     NaN      NaN
    ## Treatmentcontrol:SeasonOctober 2024   1.13174        NaN     NaN      NaN
    ## Treatmentcapsule:SeasonMarch 2025    -0.93989        NaN     NaN      NaN
    ## Treatmentcontrol:SeasonMarch 2025     1.13174        NaN     NaN      NaN

``` r
  ## get all NaNs for model estimates...check zero inflation and dispersion issues (we likely have these)
  ## model seemed to have converged just fine, but the lack of calculations suggests there are bigger issues

qqnorm(resid(bamu.mod1))
qqline(resid(bamu.mod1), col = "orange")
```

![](Capsule_Cover_Analysis_files/figure-gfm/Models%20for%20seedlings-1.png)<!-- -->

``` r
sims <- simulateResiduals(bamu.mod1, n = 1000)

plot(sims)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Models%20for%20seedlings-2.png)<!-- -->

``` r
testDispersion(sims) ## actually not bad
```

![](Capsule_Cover_Analysis_files/figure-gfm/Models%20for%20seedlings-3.png)<!-- -->

    ## 
    ##  DHARMa nonparametric dispersion test via sd of residuals fitted vs.
    ##  simulated
    ## 
    ## data:  simulationOutput
    ## dispersion = 0.82154, p-value = 0.978
    ## alternative hypothesis: two.sided

``` r
testZeroInflation(sims) ## also not coming out as significant but let's try correcting for it with a ZIP anyway
```

![](Capsule_Cover_Analysis_files/figure-gfm/Models%20for%20seedlings-4.png)<!-- -->

    ## 
    ##  DHARMa zero-inflation test via comparison to expected zeros with
    ##  simulation under H0 = fitted model
    ## 
    ## data:  simulationOutput
    ## ratioObsSim = 1.009, p-value = 0.624
    ## alternative hypothesis: two.sided

``` r
#### Try ZIP model ####

bamu.mod2 <- glmmTMB(BAMUseedlings ~ Treatment*Season + (1|Block/plot_fixed),
                     data = data,
                     family = "poisson",
                     ziformula = ~1)
```

    ## Warning in finalizeTMB(TMBStruc, obj, fit, h, data.tmb.old): Model convergence
    ## problem; non-positive-definite Hessian matrix. See vignette('troubleshooting')

``` r
summary(bamu.mod2) ## finally get a convergence warning here; ZIP induces extra complexity and we don't have zero inflation per se, just a lot of zeros (ie, treatment failure over time)
```

    ##  Family: poisson  ( log )
    ## Formula:          BAMUseedlings ~ Treatment * Season + (1 | Block/plot_fixed)
    ## Zero inflation:                 ~1
    ## Data: data
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##        NA        NA        NA        NA        78 
    ## 
    ## Random effects:
    ## 
    ## Conditional model:
    ##  Groups           Name        Variance  Std.Dev. 
    ##  plot_fixed:Block (Intercept) 1.442e-12 1.201e-06
    ##  Block            (Intercept) 1.681e-01 4.100e-01
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Conditional model:
    ##                                     Estimate Std. Error z value Pr(>|z|)
    ## (Intercept)                           1.9783        NaN     NaN      NaN
    ## Treatmentcapsule                     -0.1596        NaN     NaN      NaN
    ## Treatmentcontrol                    -25.9806        NaN     NaN      NaN
    ## SeasonOctober 2024                  -23.7844        NaN     NaN      NaN
    ## SeasonMarch 2025                    -23.7844        NaN     NaN      NaN
    ## Treatmentcapsule:SeasonOctober 2024  -2.0486        NaN     NaN      NaN
    ## Treatmentcontrol:SeasonOctober 2024  -5.4627        NaN     NaN      NaN
    ## Treatmentcapsule:SeasonMarch 2025    -2.0486        NaN     NaN      NaN
    ## Treatmentcontrol:SeasonMarch 2025    -5.4627        NaN     NaN      NaN
    ## 
    ## Zero-inflation model:
    ##             Estimate Std. Error z value Pr(>|z|)
    ## (Intercept)   -2.976        NaN     NaN      NaN

Based on research on CrossValidated and vignettes from Ben Bolker
(glmmTMB dev), the issue here is probably that there are multiple
combinations of treatment and Season where BAMUseedlings is **always
zero**

One thing we could consider is to just test the Spring 2024 condition,
where we at least know that there are real counts to deal with. That
shows us how effective the treatments were compared to one another in
the single timepoint where we have any data.

***NOTE TO SELF: ACTUALLY ONLY COLELCTED DATA IN SPRING 2024***

``` r
first_dat <- data %>%
  filter(Season == "March 2024")

#### Model with Just Treatment for March 2024 ####

bamu.mod3 <- glmmTMB(BAMUseedlings ~ Treatment + (1|Block),
                     data = data,
                     family = "poisson")

summary(bamu.mod3)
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

sims <- simulateResiduals(bamu.mod3, n = 1000)

plot(sims)
```

![](Capsule_Cover_Analysis_files/figure-gfm/Examine%20Spring%202024%20Only-1.png)<!-- -->

``` r
plot(resid(bamu.mod3))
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

bamu.mod4 <- glmmTMB(BAMUseedlings ~ Treatment + (1|Block),
                     data = data,
                     family = "poisson",
                     ziformula = ~1)

summary(bamu.mod4)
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

sims <- simulateResiduals(bamu.mod4, n = 1000)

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
Anova(bamu.mod4, type = 3)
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
emm_trt <- emmeans(bamu.mod4, ~ Treatment, 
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
