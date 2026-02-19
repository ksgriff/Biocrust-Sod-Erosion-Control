Capsule_Cover_Analysis
================
Keven Griffen
2026-02-19

## 00.a Data Uploads

## 00.b Load Packages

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
  mutate(total_bsc_cover = (total_BSC/total.hab)*100) %>%
  mutate(lsbc_cover = (LSBC/total.hab)*100) %>%
  mutate(lc_cover = (light.cyano/total.hab)*100)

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
    ##  $ total_bsc_cover          : num  100 100 100 100 100 100 100 100 100 100 ...
    ##  $ lsbc_cover               : num  4.17 16 0 0 4.17 ...
    ##  $ lc_cover                 : num  95.8 84 100 100 95.8 ...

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
    ##  $ total_bsc_cover          : num  100 100 100 100 100 100 100 100 100 100 ...
    ##  $ lsbc_cover               : num  4.17 16 0 0 4.17 ...
    ##  $ lc_cover                 : num  95.8 84 100 100 95.8 ...
    ##  $ Season                   : Factor w/ 3 levels "March 2024","October 2024",..: 1 1 1 1 1 1 1 1 1 1 ...
    ##  $ plot_fixed               : Factor w/ 30 levels "p1_b","p1_c",..: 1 3 2 8 7 9 10 12 11 14 ...

``` r
#### rename any "pellet" treatments to "capsule" ####

data <- data %>%
  mutate(Treatment = as.character(Treatment),
         Treatment = recode(Treatment, "pellet" = "capsule"),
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
    ## REML criterion at convergence: 687.9
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.85546 -0.34964 -0.00358  0.54785  1.90585 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept)   0.00    0.000  
    ##  Block            (Intercept)  58.33    7.637  
    ##  Residual                     190.95   13.818  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                      Estimate Std. Error        df t value
    ## (Intercept)                          99.61538    4.99278  56.32703  19.952
    ## Treatmentcapsule                     -0.05983    6.17978  72.00000  -0.010
    ## Treatmentcontrol                     -0.39970    6.17978  72.00000  -0.065
    ## SeasonOctober 2024                   -4.46745    6.17978  72.00000  -0.723
    ## SeasonMarch 2025                    -27.51437    6.17978  72.00000  -4.452
    ## Treatmentcapsule:SeasonOctober 2024  -0.42462    8.73952  72.00000  -0.049
    ## Treatmentcontrol:SeasonOctober 2024 -10.05484    8.73952  72.00000  -1.151
    ## Treatmentcapsule:SeasonMarch 2025     3.44590    8.73952  72.00000   0.394
    ## Treatmentcontrol:SeasonMarch 2025    -9.01560    8.73952  72.00000  -1.032
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                       0.992    
    ## Treatmentcontrol                       0.949    
    ## SeasonOctober 2024                     0.472    
    ## SeasonMarch 2025                    3.04e-05 ***
    ## Treatmentcapsule:SeasonOctober 2024    0.961    
    ## Treatmentcontrol:SeasonOctober 2024    0.254    
    ## Treatmentcapsule:SeasonMarch 2025      0.695    
    ## Treatmentcontrol:SeasonMarch 2025      0.306    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.619                                                
    ## Trtmntcntrl     -0.619  0.500                                         
    ## SsnOctb2024     -0.619  0.500    0.500                                
    ## SsnMrch2025     -0.619  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.438 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.438 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.438 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.438 -0.354   -0.707   -0.354 -0.707  0.250         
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
    ## eigenvalue close to zero: 6.7e-09

``` r
summary(total.mod2) ## <- same issue with plot/block variance
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2242.1
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.10423 -0.47561 -0.01609  0.65624  2.02991 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance  Std.Dev.
    ##  plot_fixed:Block (Intercept) 0.000e+00      0  
    ##  Block            (Intercept) 7.077e+09  84127  
    ##  Residual                     4.305e+10 207479  
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          9.889e+05  7.080e+04  1.608e+02  13.968
    ## Treatmentcapsule                    -1.649e+03  9.279e+04  1.376e+22  -0.018
    ## Treatmentcontrol                    -1.063e+04  9.279e+04  1.051e+22  -0.115
    ## SeasonOctober 2024                  -1.177e+05  9.279e+04  1.063e+22  -1.268
    ## SeasonMarch 2025                    -4.747e+05  9.279e+04  5.126e+22  -5.116
    ## Treatmentcapsule:SeasonOctober 2024  2.289e+03  1.312e+05  1.509e+21   0.017
    ## Treatmentcontrol:SeasonOctober 2024 -2.272e+05  1.312e+05  1.436e+21  -1.731
    ## Treatmentcapsule:SeasonMarch 2025    4.928e+04  1.312e+05  3.780e+21   0.376
    ## Treatmentcontrol:SeasonMarch 2025   -1.894e+05  1.312e+05  1.824e+21  -1.444
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.9858    
    ## Treatmentcontrol                      0.9088    
    ## SeasonOctober 2024                    0.2048    
    ## SeasonMarch 2025                    3.13e-07 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.9861    
    ## Treatmentcontrol:SeasonOctober 2024   0.0834 .  
    ## Treatmentcapsule:SeasonMarch 2025     0.7073    
    ## Treatmentcontrol:SeasonMarch 2025     0.1489    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.655                                                
    ## Trtmntcntrl     -0.655  0.500                                         
    ## SsnOctb2024     -0.655  0.500    0.500                                
    ## SsnMrch2025     -0.655  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.463 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.463 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.463 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.463 -0.354   -0.707   -0.354 -0.707  0.250         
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
    ## eigenvalue close to zero: 6.7e-09

``` r
summary(total.mod3) ## <- convergence warning 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | Block)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2242.1
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.10423 -0.47561 -0.01609  0.65624  2.02991 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance  Std.Dev.
    ##  Block    (Intercept) 7.077e+09  84127  
    ##  Residual             4.305e+10 207479  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          9.889e+05  7.080e+04  1.608e+02  13.968
    ## Treatmentcapsule                    -1.649e+03  9.279e+04  8.269e+24  -0.018
    ## Treatmentcontrol                    -1.063e+04  9.279e+04  1.730e+21  -0.115
    ## SeasonOctober 2024                  -1.177e+05  9.279e+04  1.191e+24  -1.268
    ## SeasonMarch 2025                    -4.747e+05  9.279e+04  1.913e+21  -5.116
    ## Treatmentcapsule:SeasonOctober 2024  2.289e+03  1.312e+05  4.876e+22   0.017
    ## Treatmentcontrol:SeasonOctober 2024 -2.272e+05  1.312e+05  2.634e+22  -1.731
    ## Treatmentcapsule:SeasonMarch 2025    4.928e+04  1.312e+05  9.449e+21   0.376
    ## Treatmentcontrol:SeasonMarch 2025   -1.894e+05  1.312e+05  4.435e+21  -1.444
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                      0.9858    
    ## Treatmentcontrol                      0.9088    
    ## SeasonOctober 2024                    0.2048    
    ## SeasonMarch 2025                    3.13e-07 ***
    ## Treatmentcapsule:SeasonOctober 2024   0.9861    
    ## Treatmentcontrol:SeasonOctober 2024   0.0834 .  
    ## Treatmentcapsule:SeasonMarch 2025     0.7073    
    ## Treatmentcontrol:SeasonMarch 2025     0.1489    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.655                                                
    ## Trtmntcntrl     -0.655  0.500                                         
    ## SsnOctb2024     -0.655  0.500    0.500                                
    ## SsnMrch2025     -0.655  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.463 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.463 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.463 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.463 -0.354   -0.707   -0.354 -0.707  0.250         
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

    ## Warning in as_lmerModLT(model, devfun): Model may not have converged with 1
    ## eigenvalue close to zero: 4.3e-09

``` r
summary(total.mod4) ## also throws a convergence warning. 
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: total_bsc_cover^3 ~ Treatment * Season + (1 | plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 2246.3
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -2.5232 -0.4335  0.0565  0.5716  2.1684 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev.
    ##  plot_fixed (Intercept) 9.261e+07   9623  
    ##  Residual               5.003e+10 223679  
    ## Number of obs: 90, groups:  plot_fixed, 30
    ## 
    ## Fixed effects:
    ##                                       Estimate Std. Error         df t value
    ## (Intercept)                          9.889e+05  7.080e+04  2.412e+02  13.968
    ## Treatmentcapsule                    -1.649e+03  1.001e+05  2.412e+02  -0.016
    ## Treatmentcontrol                    -1.063e+04  1.001e+05  2.412e+02  -0.106
    ## SeasonOctober 2024                  -1.177e+05  1.000e+05  2.685e+17  -1.176
    ## SeasonMarch 2025                    -4.747e+05  1.000e+05  5.178e+17  -4.745
    ## Treatmentcapsule:SeasonOctober 2024  2.289e+03  1.415e+05  1.062e+19   0.016
    ## Treatmentcontrol:SeasonOctober 2024 -2.272e+05  1.415e+05  1.058e+18  -1.606
    ## Treatmentcapsule:SeasonMarch 2025    4.928e+04  1.415e+05  3.276e+18   0.348
    ## Treatmentcontrol:SeasonMarch 2025   -1.894e+05  1.415e+05  4.067e+18  -1.339
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                       0.987    
    ## Treatmentcontrol                       0.916    
    ## SeasonOctober 2024                     0.239    
    ## SeasonMarch 2025                    2.08e-06 ***
    ## Treatmentcapsule:SeasonOctober 2024    0.987    
    ## Treatmentcontrol:SeasonOctober 2024    0.108    
    ## Treatmentcapsule:SeasonMarch 2025      0.728    
    ## Treatmentcontrol:SeasonMarch 2025      0.181    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.707                                                
    ## Trtmntcntrl     -0.707  0.500                                         
    ## SsnOctb2024     -0.706  0.500    0.500                                
    ## SsnMrch2025     -0.706  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.500 -0.706   -0.353   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.500 -0.353   -0.706   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.500 -0.706   -0.353   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.500 -0.353   -0.706   -0.354 -0.707  0.250         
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
ranef(total.mod4)
```

    ## $plot_fixed
    ##        (Intercept)
    ## p1_b    876.016866
    ## p1_c     46.223833
    ## p1_p    352.332475
    ## p10_b  -833.108922
    ## p10_c  -502.995624
    ## p10_p  -677.859187
    ## p2_b    744.253163
    ## p2_c    234.209934
    ## p2_p    815.175159
    ## p3_b    751.597467
    ## p3_c    320.172887
    ## p3_p    845.176354
    ## p4_b    464.056600
    ## p4_c    451.982428
    ## p4_p    591.355270
    ## p5_b    193.210141
    ## p5_c   -739.200045
    ## p5_p    267.314911
    ## p6_b   -600.899238
    ## p6_c    -70.298627
    ## p6_p     33.113221
    ## p7_b    376.133034
    ## p7_c    239.089741
    ## p7_p   -191.485428
    ## p8_b   -386.686126
    ## p8_c    101.809228
    ## p8_p      1.634638
    ## p9_b  -1584.572985
    ## p9_c    -80.993756
    ## p9_p  -2036.757413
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
    ## REML criterion at convergence: 710.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.32091 -0.64169  0.03967  0.61178  2.09534 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance  Std.Dev. 
    ##  plot_fixed:Block (Intercept) 6.234e-06  0.002497
    ##  Block            (Intercept) 1.269e+02 11.265421
    ##  Residual                     2.412e+02 15.529528
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error       df t value
    ## (Intercept)                          88.7976     6.0669  41.5217  14.636
    ## Treatmentcapsule                     -5.0096     6.9450  71.9992  -0.721
    ## Treatmentcontrol                    -14.5148     6.9450  71.9992  -2.090
    ## SeasonOctober 2024                   -2.0042     6.9450  71.9992  -0.289
    ## SeasonMarch 2025                    -27.9153     6.9450  71.9992  -4.019
    ## Treatmentcapsule:SeasonOctober 2024   1.7539     9.8217  71.9992   0.179
    ## Treatmentcontrol:SeasonOctober 2024   0.8249     9.8217  71.9992   0.084
    ## Treatmentcapsule:SeasonMarch 2025     3.0659     9.8217  71.9992   0.312
    ## Treatmentcontrol:SeasonMarch 2025    11.4849     9.8217  71.9992   1.169
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                    0.473048    
    ## Treatmentcontrol                    0.040154 *  
    ## SeasonOctober 2024                  0.773730    
    ## SeasonMarch 2025                    0.000142 ***
    ## Treatmentcapsule:SeasonOctober 2024 0.858775    
    ## Treatmentcontrol:SeasonOctober 2024 0.933299    
    ## Treatmentcapsule:SeasonMarch 2025   0.755827    
    ## Treatmentcontrol:SeasonMarch 2025   0.246125    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.572                                                
    ## Trtmntcntrl     -0.572  0.500                                         
    ## SsnOctb2024     -0.572  0.500    0.500                                
    ## SsnMrch2025     -0.572  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.405 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.405 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.405 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.405 -0.354   -0.707   -0.354 -0.707  0.250         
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

    ## [1] 734.6367

``` r
## post-hoc tests

plot(LC_mod1) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-3.png)<!-- -->

``` r
qqnorm(resid(LC_mod1))
qqline(resid(LC_mod1), col = "hotpink") ## fit is actually great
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
    ## REML criterion at convergence: 710.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.32091 -0.64170  0.03966  0.61177  2.09537 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 126.9    11.27   
    ##  Residual             241.2    15.53   
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error       df t value
    ## (Intercept)                          88.7976     6.0670  41.5145  14.636
    ## Treatmentcapsule                     -5.0096     6.9450  71.9998  -0.721
    ## Treatmentcontrol                    -14.5148     6.9450  71.9998  -2.090
    ## SeasonOctober 2024                   -2.0042     6.9450  71.9998  -0.289
    ## SeasonMarch 2025                    -27.9153     6.9450  71.9998  -4.019
    ## Treatmentcapsule:SeasonOctober 2024   1.7539     9.8217  71.9998   0.179
    ## Treatmentcontrol:SeasonOctober 2024   0.8249     9.8217  71.9998   0.084
    ## Treatmentcapsule:SeasonMarch 2025     3.0659     9.8217  71.9998   0.312
    ## Treatmentcontrol:SeasonMarch 2025    11.4849     9.8217  71.9998   1.169
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                    0.473046    
    ## Treatmentcontrol                    0.040153 *  
    ## SeasonOctober 2024                  0.773729    
    ## SeasonMarch 2025                    0.000142 ***
    ## Treatmentcapsule:SeasonOctober 2024 0.858775    
    ## Treatmentcontrol:SeasonOctober 2024 0.933299    
    ## Treatmentcapsule:SeasonMarch 2025   0.755826    
    ## Treatmentcontrol:SeasonMarch 2025   0.246122    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.572                                                
    ## Trtmntcntrl     -0.572  0.500                                         
    ## SsnOctb2024     -0.572  0.500    0.500                                
    ## SsnMrch2025     -0.572  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.405 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.405 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.405 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.405 -0.354   -0.707   -0.354 -0.707  0.250         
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

    ## [1] 732.6367

``` r
#### Drop Interaction of Treatment and Season? ####

LC_mod2 <- lmer(lc_cover ~ Treatment + Season + (1|Block/plot_fixed),
                data = data)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(LC_mod2) ## singular fit
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: lc_cover ~ Treatment + Season + (1 | Block/plot_fixed)
    ##    Data: data
    ## 
    ## REML criterion at convergence: 737
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.22763 -0.63610  0.07429  0.66038  1.98225 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept)   0.0     0.00   
    ##  Block            (Intercept) 127.7    11.30   
    ##  Residual                     234.6    15.32   
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                    Estimate Std. Error      df t value Pr(>|t|)    
    ## (Intercept)          86.894      5.079  24.040  17.107 5.81e-15 ***
    ## Treatmentcapsule     -3.403      3.955  76.000  -0.860   0.3922    
    ## Treatmentcontrol    -10.412      3.955  76.000  -2.633   0.0103 *  
    ## SeasonOctober 2024   -1.145      3.955  76.000  -0.289   0.7730    
    ## SeasonMarch 2025    -23.065      3.955  76.000  -5.832 1.26e-07 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Trtmntcp Trtmntcn SO2024
    ## Tretmntcpsl -0.389                         
    ## Trtmntcntrl -0.389  0.500                  
    ## SsnOctb2024 -0.389  0.000    0.000         
    ## SsnMrch2025 -0.389  0.000    0.000    0.500
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(LC_mod2) ## AIC higher
```

    ## [1] 753.0186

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
    ## REML criterion at convergence: 9.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.04098 -0.71891 -0.01103  0.54320  2.24764 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 0.01951  0.1397  
    ##  Residual             0.04256  0.2063  
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error       df t value
    ## (Intercept)                          1.26271    0.07878 45.24242  16.027
    ## Treatmentcapsule                    -0.09368    0.09226 72.00000  -1.015
    ## Treatmentcontrol                    -0.12912    0.09226 72.00000  -1.400
    ## SeasonOctober 2024                  -0.01933    0.09226 72.00000  -0.210
    ## SeasonMarch 2025                    -0.32876    0.09226 72.00000  -3.563
    ## Treatmentcapsule:SeasonOctober 2024  0.01174    0.13048 72.00000   0.090
    ## Treatmentcontrol:SeasonOctober 2024 -0.06973    0.13048 72.00000  -0.534
    ## Treatmentcapsule:SeasonMarch 2025    0.05452    0.13048 72.00000   0.418
    ## Treatmentcontrol:SeasonMarch 2025    0.06417    0.13048 72.00000   0.492
    ##                                     Pr(>|t|)    
    ## (Intercept)                          < 2e-16 ***
    ## Treatmentcapsule                    0.313330    
    ## Treatmentcontrol                    0.165949    
    ## SeasonOctober 2024                  0.834605    
    ## SeasonMarch 2025                    0.000654 ***
    ## Treatmentcapsule:SeasonOctober 2024 0.928551    
    ## Treatmentcontrol:SeasonOctober 2024 0.594687    
    ## Treatmentcapsule:SeasonMarch 2025   0.677321    
    ## Treatmentcontrol:SeasonMarch 2025   0.624329    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.586                                                
    ## Trtmntcntrl     -0.586  0.500                                         
    ## SsnOctb2024     -0.586  0.500    0.500                                
    ## SsnMrch2025     -0.586  0.500    0.500    0.500                       
    ## Trtmntcp:SO2024  0.414 -0.707   -0.354   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.414 -0.354   -0.707   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.414 -0.707   -0.354   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.414 -0.354   -0.707   -0.354 -0.707  0.250         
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

    ## [1] 31.59696

``` r
## post-hoc tests

plot(LC_mod3) ## a little weird but look okay
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-5.png)<!-- -->

``` r
qqnorm(resid(LC_mod3))
qqline(resid(LC_mod3), col = "hotpink") ## I think the fit here is worse than in the un-transformed model
```

![](Capsule_Cover_Analysis_files/figure-gfm/Light%20Cyano%20model-6.png)<!-- -->

In Helen’s analysis, Asin fit better –\> I’m not seeing that, and it
also alters the significance of treatment variables.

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

    ##   lc_diff_detail
    ## 1     100 → 89.8
    ## 2  86.96 → 83.33
    ## 3   89.43 → 89.8

There are a few places where there were errors in the pre-calculated
“total cover” columns in excel that have been rectified in my script.
Keep going with the columns calculated in-script (errors corrected).

***LC_mod1 is thus the best fitting model***

Get estimated marginal means and differences between treatments for
LC_mod1.

``` r
anova(LC_mod1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                   Sum Sq Mean Sq NumDF  DenDF F value   Pr(>F)    
    ## Treatment         1691.0   845.5     2 71.999  3.5059  0.03524 *  
    ## Season           10138.1  5069.1     2 71.999 21.0190 6.46e-08 ***
    ## Treatment:Season   466.2   116.5     4 71.999  0.4832  0.74795    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(LC_mod1, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                  estimate   SE df t.ratio p.value
    ##  March 2024 - October 2024     1.14 4.01 54   0.285  0.9561
    ##  March 2024 - March 2025      23.07 4.01 54   5.752  <.0001
    ##  October 2024 - March 2025    21.92 4.01 54   5.467  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 3 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season       emmean   SE df lower.CL upper.CL .group
    ##  March 2025     59.2 4.55 16     49.6     68.9  a    
    ##  October 2024   81.1 4.55 16     71.5     90.8   b   
    ##  March 2024     82.3 4.55 16     72.6     91.9   b   
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## P value adjustment: tukey method for comparing a family of 3 estimates 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
#### estimate marginal means for treatment*season interaction ####

emm_combo <- emmeans(LC_mod1, ~ Treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                      estimate   SE   df t.ratio
    ##  broadcast March 2024 - capsule March 2024         5.01 6.95 69.4   0.721
    ##  broadcast March 2024 - control March 2024        14.51 6.95 69.4   2.090
    ##  broadcast March 2024 - broadcast October 2024     2.00 6.95 54.0   0.289
    ##  broadcast March 2024 - capsule October 2024       5.26 6.95 69.4   0.757
    ##  broadcast March 2024 - control October 2024      15.69 6.95 69.4   2.260
    ##  broadcast March 2024 - broadcast March 2025      27.92 6.95 54.0   4.019
    ##  broadcast March 2024 - capsule March 2025        29.86 6.95 69.4   4.299
    ##  broadcast March 2024 - control March 2025        30.95 6.95 69.4   4.456
    ##  capsule March 2024 - control March 2024           9.51 6.95 69.4   1.369
    ##  capsule March 2024 - broadcast October 2024      -3.01 6.95 69.4  -0.433
    ##  capsule March 2024 - capsule October 2024         0.25 6.95 54.0   0.036
    ##  capsule March 2024 - control October 2024        10.68 6.95 69.4   1.538
    ##  capsule March 2024 - broadcast March 2025        22.91 6.95 69.4   3.298
    ##  capsule March 2024 - capsule March 2025          24.85 6.95 54.0   3.578
    ##  capsule March 2024 - control March 2025          25.94 6.95 69.4   3.734
    ##  control March 2024 - broadcast October 2024     -12.51 6.95 69.4  -1.801
    ##  control March 2024 - capsule October 2024        -9.25 6.95 69.4  -1.333
    ##  control March 2024 - control October 2024         1.18 6.95 54.0   0.170
    ##  control March 2024 - broadcast March 2025        13.40 6.95 69.4   1.930
    ##  control March 2024 - capsule March 2025          15.34 6.95 69.4   2.209
    ##  control March 2024 - control March 2025          16.43 6.95 54.0   2.366
    ##  broadcast October 2024 - capsule October 2024     3.26 6.95 69.4   0.469
    ##  broadcast October 2024 - control October 2024    13.69 6.95 69.4   1.971
    ##  broadcast October 2024 - broadcast March 2025    25.91 6.95 54.0   3.731
    ##  broadcast October 2024 - capsule March 2025      27.85 6.95 69.4   4.011
    ##  broadcast October 2024 - control March 2025      28.94 6.95 69.4   4.167
    ##  capsule October 2024 - control October 2024      10.43 6.95 69.4   1.502
    ##  capsule October 2024 - broadcast March 2025      22.66 6.95 69.4   3.262
    ##  capsule October 2024 - capsule March 2025        24.60 6.95 54.0   3.542
    ##  capsule October 2024 - control March 2025        25.69 6.95 69.4   3.698
    ##  control October 2024 - broadcast March 2025      12.22 6.95 69.4   1.760
    ##  control October 2024 - capsule March 2025        14.16 6.95 69.4   2.040
    ##  control October 2024 - control March 2025        15.25 6.95 54.0   2.196
    ##  broadcast March 2025 - capsule March 2025         1.94 6.95 69.4   0.280
    ##  broadcast March 2025 - control March 2025         3.03 6.95 69.4   0.436
    ##  capsule March 2025 - control March 2025           1.09 6.95 69.4   0.156
    ##  p.value
    ##   0.9983
    ##   0.4884
    ##   1.0000
    ##   0.9976
    ##   0.3804
    ##   0.0053
    ##   0.0017
    ##   0.0010
    ##   0.9056
    ##   1.0000
    ##   1.0000
    ##   0.8334
    ##   0.0386
    ##   0.0196
    ##   0.0108
    ##   0.6811
    ##   0.9179
    ##   1.0000
    ##   0.5962
    ##   0.4114
    ##   0.3233
    ##   0.9999
    ##   0.5681
    ##   0.0126
    ##   0.0045
    ##   0.0027
    ##   0.8507
    ##   0.0425
    ##   0.0217
    ##   0.0121
    ##   0.7077
    ##   0.5220
    ##   0.4229
    ##   1.0000
    ##   1.0000
    ##   1.0000
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

``` r
## generate cld for figures
LC.mod1_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod1_cld$.group <- trimws(LC.mod1_cld$.group)
```

# 05.b Plot Raw Data w cld letters imported

``` r
lc_sum <- data %>%
  group_by(Treatment, Season) %>%
  summarise(Mean = mean(lc_cover), SD = sd(lc_cover)) %>%
  mutate(SE = SD/sqrt(10)) ## 10 blocks with 1 rep of each treatment = 10 reps per tx per time period
```

    ## `summarise()` has grouped output by 'Treatment'. You can override using the
    ## `.groups` argument.

``` r
lc_sum <- lc_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lc_sum <- lc_sum %>%
  left_join(
    LC.mod1_cld %>% 
      dplyr::select(Treatment, Season, .group),
    by = c("Treatment", "Season")
  )

#### Plot It, Chewie ####

lc_colors = c("#56B4E9", "#009E73", "#D55E00")

lc_plot <- ggplot() +
  ylim(-1, 105) +
   geom_jitter(data = data,
              aes(x = Treatment, y = lc_cover, color = Treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lc_sum,
           aes(x = Treatment, y = Mean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lc_sum,
                aes(x = Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lc_sum,
          inherit.aes = FALSE,
          x = lc_sum$Treatment,
          y = lc_sum$ymax,
          label = lc_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = lc_colors) +
  ylab("Light Cyanobacterial Cover (%)") +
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

lc_plot
```

![](Capsule_Cover_Analysis_files/figure-gfm/LC%20plot-1.png)<!-- -->

Conclusions from this: 1. LC lower thatn treated plots in first two
seasons 2. By Spring of 2025 the difference had evened out 3. Overall,
LC declined over the course of the experiment.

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

    ##   lsbc_diff_detail
    ## 1     11.36 → 10.2
    ## 2    17.39 → 16.67
    ## 3     10.16 → 10.2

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
    ## REML criterion at convergence: 648.6
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.68987 -0.43117 -0.02162  0.40200  2.85279 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept) 38.66    6.217   
    ##  Block            (Intercept) 42.25    6.500   
    ##  Residual                     92.49    9.617   
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error      df t value
    ## (Intercept)                           10.818      4.164  45.210   2.598
    ## Treatmentcapsule                       4.950      5.121  50.789   0.966
    ## Treatmentcontrol                      14.115      5.121  50.789   2.756
    ## SeasonOctober 2024                    -2.463      4.301  54.000  -0.573
    ## SeasonMarch 2025                       0.401      4.301  54.000   0.093
    ## Treatmentcapsule:SeasonOctober 2024   -2.179      6.082  54.000  -0.358
    ## Treatmentcontrol:SeasonOctober 2024  -10.880      6.082  54.000  -1.789
    ## Treatmentcapsule:SeasonMarch 2025      0.380      6.082  54.000   0.062
    ## Treatmentcontrol:SeasonMarch 2025    -20.500      6.082  54.000  -3.370
    ##                                     Pr(>|t|)   
    ## (Intercept)                          0.01262 * 
    ## Treatmentcapsule                     0.33838   
    ## Treatmentcontrol                     0.00810 **
    ## SeasonOctober 2024                   0.56921   
    ## SeasonMarch 2025                     0.92607   
    ## Treatmentcapsule:SeasonOctober 2024  0.72162   
    ## Treatmentcontrol:SeasonOctober 2024  0.07927 . 
    ## Treatmentcapsule:SeasonMarch 2025    0.95041   
    ## Treatmentcontrol:SeasonMarch 2025    0.00139 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.615                                                
    ## Trtmntcntrl     -0.615  0.500                                         
    ## SsnOctb2024     -0.516  0.420    0.420                                
    ## SsnMrch2025     -0.516  0.420    0.420    0.500                       
    ## Trtmntcp:SO2024  0.365 -0.594   -0.297   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.365 -0.297   -0.594   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.365 -0.594   -0.297   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.365 -0.297   -0.594   -0.354 -0.707  0.250         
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

plot(LSBC.mod1)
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
    ## REML criterion at convergence: 344.3
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -1.71749 -0.53938  0.07769  0.49845  1.79908 
    ## 
    ## Random effects:
    ##  Groups           Name        Variance Std.Dev.
    ##  plot_fixed:Block (Intercept) 0.9526   0.976   
    ##  Block            (Intercept) 1.5485   1.244   
    ##  Residual                     2.0466   1.431   
    ## Number of obs: 90, groups:  plot_fixed:Block, 30; Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error       df t value
    ## (Intercept)                          2.95345    0.67436 35.20825   4.380
    ## Treatmentcapsule                     0.87330    0.77449 49.16724   1.128
    ## Treatmentcontrol                     0.93710    0.77449 49.16724   1.210
    ## SeasonOctober 2024                  -0.70277    0.63978 54.00000  -1.098
    ## SeasonMarch 2025                    -0.41283    0.63978 54.00000  -0.645
    ## Treatmentcapsule:SeasonOctober 2024  0.15058    0.90478 54.00000   0.166
    ## Treatmentcontrol:SeasonOctober 2024 -1.11173    0.90478 54.00000  -1.229
    ## Treatmentcapsule:SeasonMarch 2025   -0.03264    0.90478 54.00000  -0.036
    ## Treatmentcontrol:SeasonMarch 2025   -2.11258    0.90478 54.00000  -2.335
    ##                                     Pr(>|t|)    
    ## (Intercept)                         0.000102 ***
    ## Treatmentcapsule                    0.264970    
    ## Treatmentcontrol                    0.232078    
    ## SeasonOctober 2024                  0.276875    
    ## SeasonMarch 2025                    0.521478    
    ## Treatmentcapsule:SeasonOctober 2024 0.868445    
    ## Treatmentcontrol:SeasonOctober 2024 0.224501    
    ## Treatmentcapsule:SeasonMarch 2025   0.971353    
    ## Treatmentcontrol:SeasonMarch 2025   0.023295 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                 (Intr) Trtmntcp Trtmntcn SO2024 SM2025 Trtmntcp:SO2024
    ## Tretmntcpsl     -0.574                                                
    ## Trtmntcntrl     -0.574  0.500                                         
    ## SsnOctb2024     -0.474  0.413    0.413                                
    ## SsnMrch2025     -0.474  0.413    0.413    0.500                       
    ## Trtmntcp:SO2024  0.335 -0.584   -0.292   -0.707 -0.354                
    ## Trtmntcn:SO2024  0.335 -0.292   -0.584   -0.707 -0.354  0.500         
    ## Trtmntcp:SM2025  0.335 -0.584   -0.292   -0.354 -0.707  0.500         
    ## Trtmntcn:SM2025  0.335 -0.292   -0.584   -0.354 -0.707  0.250         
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
qqline(resid(LSBC.mod2), col = "pink") ## fit is definitely better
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
    ## REML criterion at convergence: 350.1
    ## 
    ## Scaled residuals: 
    ##      Min       1Q   Median       3Q      Max 
    ## -2.11660 -0.65995 -0.04677  0.59750  1.98860 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  Block    (Intercept) 1.787    1.337   
    ##  Residual             2.761    1.662   
    ## Number of obs: 90, groups:  Block, 10
    ## 
    ## Fixed effects:
    ##                                     Estimate Std. Error       df t value
    ## (Intercept)                          2.95345    0.67436 36.24520   4.380
    ## Treatmentcapsule                     0.87330    0.74310 72.00000   1.175
    ## Treatmentcontrol                     0.93710    0.74310 72.00000   1.261
    ## SeasonOctober 2024                  -0.70277    0.74310 72.00000  -0.946
    ## SeasonMarch 2025                    -0.41283    0.74310 72.00000  -0.556
    ## Treatmentcapsule:SeasonOctober 2024  0.15058    1.05091 72.00000   0.143
    ## Treatmentcontrol:SeasonOctober 2024 -1.11173    1.05091 72.00000  -1.058
    ## Treatmentcapsule:SeasonMarch 2025   -0.03264    1.05091 72.00000  -0.031
    ## Treatmentcontrol:SeasonMarch 2025   -2.11258    1.05091 72.00000  -2.010
    ##                                     Pr(>|t|)    
    ## (Intercept)                         9.71e-05 ***
    ## Treatmentcapsule                      0.2438    
    ## Treatmentcontrol                      0.2114    
    ## SeasonOctober 2024                    0.3475    
    ## SeasonMarch 2025                      0.5802    
    ## Treatmentcapsule:SeasonOctober 2024   0.8865    
    ## Treatmentcontrol:SeasonOctober 2024   0.2936    
    ## Treatmentcapsule:SeasonMarch 2025     0.9753    
    ## Treatmentcontrol:SeasonMarch 2025     0.0482 *  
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
    ## Treatment        19.549  9.7744     2    72  3.5402 0.03416 *
    ## Season           23.300 11.6500     2    72  4.2195 0.01850 *
    ## Treatment:Season 14.829  3.7072     4    72  1.3427 0.26250  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## post-hoc tests

plot(LSBC.mod3)
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-5.png)<!-- -->

``` r
qqnorm(resid(LSBC.mod3))
qqline(resid(LSBC.mod3), col = "pink")
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20Model-6.png)<!-- -->

Seems like sqrt is a better fitting model. Want to get back-transformed
model estimates for that; Helen used just Block as random effect.

``` r
anova(LSBC.mod3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                  Sum Sq Mean Sq NumDF DenDF F value  Pr(>F)  
    ## Treatment        19.549  9.7744     2    72  3.5402 0.03416 *
    ## Season           23.300 11.6500     2    72  4.2195 0.01850 *
    ## Treatment:Season 14.829  3.7072     4    72  1.3427 0.26250  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
## create object describing what we did in the model 
LSBC.rg <- ref_grid(LSBC.mod3, tran = "sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LSBC.mod3_emm <- emmeans(LSBC.rg, ~ Treatment*Season, type = "response")

pairs(LSBC.mod3_emm, type = "tukey")
```

    ##  contrast                                      estimate    SE df t.ratio
    ##  broadcast March 2024 - capsule March 2024      -0.8733 0.743 72  -1.175
    ##  broadcast March 2024 - control March 2024      -0.9371 0.743 72  -1.261
    ##  broadcast March 2024 - broadcast October 2024   0.7028 0.743 72   0.946
    ##  broadcast March 2024 - capsule October 2024    -0.3211 0.743 72  -0.432
    ##  broadcast March 2024 - control October 2024     0.8774 0.743 72   1.181
    ##  broadcast March 2024 - broadcast March 2025     0.4128 0.743 72   0.556
    ##  broadcast March 2024 - capsule March 2025      -0.4278 0.743 72  -0.576
    ##  broadcast March 2024 - control March 2025       1.5883 0.743 72   2.137
    ##  capsule March 2024 - control March 2024        -0.0638 0.743 72  -0.086
    ##  capsule March 2024 - broadcast October 2024     1.5761 0.743 72   2.121
    ##  capsule March 2024 - capsule October 2024       0.5522 0.743 72   0.743
    ##  capsule March 2024 - control October 2024       1.7507 0.743 72   2.356
    ##  capsule March 2024 - broadcast March 2025       1.2861 0.743 72   1.731
    ##  capsule March 2024 - capsule March 2025         0.4455 0.743 72   0.599
    ##  capsule March 2024 - control March 2025         2.4616 0.743 72   3.313
    ##  control March 2024 - broadcast October 2024     1.6399 0.743 72   2.207
    ##  control March 2024 - capsule October 2024       0.6160 0.743 72   0.829
    ##  control March 2024 - control October 2024       1.8145 0.743 72   2.442
    ##  control March 2024 - broadcast March 2025       1.3499 0.743 72   1.817
    ##  control March 2024 - capsule March 2025         0.5093 0.743 72   0.685
    ##  control March 2024 - control March 2025         2.5254 0.743 72   3.398
    ##  broadcast October 2024 - capsule October 2024  -1.0239 0.743 72  -1.378
    ##  broadcast October 2024 - control October 2024   0.1746 0.743 72   0.235
    ##  broadcast October 2024 - broadcast March 2025  -0.2899 0.743 72  -0.390
    ##  broadcast October 2024 - capsule March 2025    -1.1306 0.743 72  -1.521
    ##  broadcast October 2024 - control March 2025     0.8855 0.743 72   1.192
    ##  capsule October 2024 - control October 2024     1.1985 0.743 72   1.613
    ##  capsule October 2024 - broadcast March 2025     0.7339 0.743 72   0.988
    ##  capsule October 2024 - capsule March 2025      -0.1067 0.743 72  -0.144
    ##  capsule October 2024 - control March 2025       1.9094 0.743 72   2.570
    ##  control October 2024 - broadcast March 2025    -0.4646 0.743 72  -0.625
    ##  control October 2024 - capsule March 2025      -1.3052 0.743 72  -1.756
    ##  control October 2024 - control March 2025       0.7109 0.743 72   0.957
    ##  broadcast March 2025 - capsule March 2025      -0.8407 0.743 72  -1.131
    ##  broadcast March 2025 - control March 2025       1.1755 0.743 72   1.582
    ##  capsule March 2025 - control March 2025         2.0161 0.743 72   2.713
    ##  p.value
    ##   0.9592
    ##   0.9391
    ##   0.9893
    ##   1.0000
    ##   0.9581
    ##   0.9998
    ##   0.9997
    ##   0.4570
    ##   1.0000
    ##   0.4677
    ##   0.9979
    ##   0.3240
    ##   0.7258
    ##   0.9996
    ##   0.0366
    ##   0.4126
    ##   0.9956
    ##   0.2781
    ##   0.6712
    ##   0.9988
    ##   0.0288
    ##   0.9025
    ##   1.0000
    ##   1.0000
    ##   0.8418
    ##   0.9558
    ##   0.7947
    ##   0.9859
    ##   1.0000
    ##   0.2179
    ##   0.9994
    ##   0.7098
    ##   0.9885
    ##   0.9674
    ##   0.8113
    ##   0.1617
    ## 
    ## Note: contrasts are still on the sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

``` r
## Get back-transformed estimates and cld

LSBC.mod3.cld <- cld(LSBC.mod3_emm, Letters = letters)
LSBC.mod3.cld$.group <- trimws(LSBC.mod3.cld$.group) ## trim leading white space before letters

LSBC.mod3.cld <- as.data.frame(LSBC.mod3.cld)
```

## 06.b Plot LSBC Cover Data

``` r
lsbc_sum <- data %>%
  group_by(Treatment, Season) %>%
  summarise(Mean = mean(lsbc_cover), SD = sd(lsbc_cover)) %>%
  mutate(SE = SD/sqrt(10)) ## 10 blocks with 1 rep of each treatment = 10 reps per tx per time period
```

    ## `summarise()` has grouped output by 'Treatment'. You can override using the
    ## `.groups` argument.

``` r
lsbc_sum <- lsbc_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

lsbc_sum <- lsbc_sum %>%
  left_join(
    LSBC.mod3.cld %>% 
      dplyr::select(Treatment, Season, .group),
    by = c("Treatment", "Season")
  )

#### Plot ####

lc_colors = c("#56B4E9", "#009E73", "#D55E00")

lsbc_plot <- ggplot() +
  ylim(-1, 105) +
  geom_jitter(data = data,
              aes(x = Treatment, y = lsbc_cover, color = Treatment),
              width = 0.2,
              alpha = 0.6,
              height = 0) +
  geom_point(data = lsbc_sum,
           aes(x = Treatment, y = Mean, color = Treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = lsbc_sum,
                aes(x = Treatment,
                    ymin = Mean - SE,
                    ymax = Mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = lsbc_sum,
          inherit.aes = FALSE,
          x = lsbc_sum$Treatment,
          y = lsbc_sum$ymax,
          label = lsbc_sum$.group,
          vjust = -0.6,
          size = 5) +
  facet_wrap(~ Season, ncol = 4) +
  scale_color_manual(values = lc_colors) +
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

lsbc_plot
```

![](Capsule_Cover_Analysis_files/figure-gfm/LSBC%20plot%20capsules-1.png)<!-- -->

Seems to suggest that: 1. Initially, LS was actually higher in control
plots 2. By Spring of 2025, LSBC cover was higher in broadcast and
capsule plots, but the increase relative to control was not
statistically significant 3. There was also not a statistically
significant increase over time, BUT LC actually globally declined over
the study –\> maybe just a bad time to be a biocrust!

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

    ## `summarise()` has grouped output by 'Treatment'. You can override using the
    ## `.groups` argument.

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

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/capsule_bamu.pdf", plot = bamu_plot, width = 6, height = 6)
```

# 08. Plots for Publication

Format the Crust Cover Data into a stacked comparison graph with
cowplot.

``` r
bsc_plot_all <- plot_grid(
  lc_plot,
  lsbc_plot,
  labels = "AUTO",
  ncol = 1,
  align = "hv"
)

bsc_plot_all
```

![](Capsule_Cover_Analysis_files/figure-gfm/Stacked%20Crust%20Cover%20Graph-1.png)<!-- -->

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/capsule_bsc.pdf", plot = bsc_plot_all, width = 12, height = 8)
```
