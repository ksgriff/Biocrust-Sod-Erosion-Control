Capsule_Cover_Analysis
================
Keven Griffen
2026-02-25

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

Asin fits better.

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
## all 

emm_combo.tran <- emmeans(LC_mod3, ~ Treatment*Season)

#### Backtransformed estimates ####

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

``` r
## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LC.mod3_emm <- emmeans(LC.rg, ~ Treatment*Season, type = "response")

regrid(LC.mod3_emm, type = "response")
```

    ##  Treatment Season       emmean     SE df lower.CL upper.CL
    ##  broadcast March 2024    0.864 0.0440 60    0.776    0.952
    ##  capsule   March 2024    0.827 0.0486 60    0.730    0.924
    ##  control   March 2024    0.796 0.0517 60    0.692    0.899
    ##  broadcast October 2024  0.860 0.0446 60    0.771    0.949
    ##  capsule   October 2024  0.821 0.0492 60    0.723    0.920
    ##  control   October 2024  0.724 0.0573 60    0.609    0.839
    ##  broadcast March 2025    0.498 0.0642 60    0.369    0.626
    ##  capsule   March 2025    0.536 0.0640 60    0.408    0.664
    ##  control   March 2025    0.509 0.0641 60    0.381    0.638
    ## 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## Confidence level used: 0.95

``` r
pairs(regrid(LC.mod3_emm, type = "response"))
```

    ##  contrast                                      estimate     SE df t.ratio
    ##  broadcast March 2024 - capsule March 2024      0.03733 0.0583 60   0.640
    ##  broadcast March 2024 - control March 2024      0.06810 0.0605 60   1.126
    ##  broadcast March 2024 - broadcast October 2024  0.00427 0.0557 60   0.077
    ##  broadcast March 2024 - capsule October 2024    0.04272 0.0587 60   0.728
    ##  broadcast March 2024 - control October 2024    0.13996 0.0645 60   2.168
    ##  broadcast March 2024 - broadcast March 2025    0.36634 0.0698 60   5.251
    ##  broadcast March 2024 - capsule March 2025      0.32755 0.0696 60   4.704
    ##  broadcast March 2024 - control March 2025      0.35463 0.0698 60   5.084
    ##  capsule March 2024 - control March 2024        0.03077 0.0631 60   0.488
    ##  capsule March 2024 - broadcast October 2024   -0.03306 0.0586 60  -0.564
    ##  capsule March 2024 - capsule October 2024      0.00538 0.0614 60   0.088
    ##  capsule March 2024 - control October 2024      0.10262 0.0669 60   1.533
    ##  capsule March 2024 - broadcast March 2025      0.32900 0.0719 60   4.576
    ##  capsule March 2024 - capsule March 2025        0.29022 0.0718 60   4.044
    ##  capsule March 2024 - control March 2025        0.31730 0.0719 60   4.414
    ##  control March 2024 - broadcast October 2024   -0.06383 0.0608 60  -1.050
    ##  control March 2024 - capsule October 2024     -0.02538 0.0634 60  -0.400
    ##  control March 2024 - control October 2024      0.07186 0.0687 60   1.046
    ##  control March 2024 - broadcast March 2025      0.29824 0.0735 60   4.059
    ##  control March 2024 - capsule March 2025        0.25945 0.0734 60   3.537
    ##  control March 2024 - control March 2025        0.28653 0.0735 60   3.900
    ##  broadcast October 2024 - capsule October 2024  0.03844 0.0590 60   0.651
    ##  broadcast October 2024 - control October 2024  0.13568 0.0648 60   2.093
    ##  broadcast October 2024 - broadcast March 2025  0.36206 0.0700 60   5.171
    ##  broadcast October 2024 - capsule March 2025    0.32327 0.0699 60   4.626
    ##  broadcast October 2024 - control March 2025    0.35036 0.0700 60   5.004
    ##  capsule October 2024 - control October 2024    0.09724 0.0673 60   1.446
    ##  capsule October 2024 - broadcast March 2025    0.32362 0.0722 60   4.483
    ##  capsule October 2024 - capsule March 2025      0.28483 0.0721 60   3.953
    ##  capsule October 2024 - control March 2025      0.31192 0.0722 60   4.322
    ##  control October 2024 - broadcast March 2025    0.22638 0.0766 60   2.957
    ##  control October 2024 - capsule March 2025      0.18759 0.0765 60   2.454
    ##  control October 2024 - control March 2025      0.21468 0.0766 60   2.804
    ##  broadcast March 2025 - capsule March 2025     -0.03879 0.0806 60  -0.482
    ##  broadcast March 2025 - control March 2025     -0.01170 0.0807 60  -0.145
    ##  capsule March 2025 - control March 2025        0.02709 0.0805 60   0.336
    ##  p.value
    ##   0.9993
    ##   0.9678
    ##   1.0000
    ##   0.9982
    ##   0.4389
    ##   0.0001
    ##   0.0005
    ##   0.0001
    ##   0.9999
    ##   0.9997
    ##   1.0000
    ##   0.8353
    ##   0.0008
    ##   0.0045
    ##   0.0013
    ##   0.9789
    ##   1.0000
    ##   0.9794
    ##   0.0043
    ##   0.0209
    ##   0.0071
    ##   0.9992
    ##   0.4878
    ##   0.0001
    ##   0.0007
    ##   0.0002
    ##   0.8751
    ##   0.0011
    ##   0.0060
    ##   0.0018
    ##   0.0958
    ##   0.2754
    ##   0.1358
    ##   0.9999
    ##   1.0000
    ##   1.0000
    ## 
    ## Degrees-of-freedom method: inherited from kenward-roger when re-gridding 
    ## P value adjustment: tukey method for comparing a family of 9 estimates

``` r
#### generate cld for figures #### 

LC.mod3_cld <- cld(emm_combo.tran, Letters = letters)

# cleanup by removing the spaces in front of letters
LC.mod3_cld$.group <- trimws(LC.mod3_cld$.group)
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
    LC.mod3_cld %>% 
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

emm_combo <- emmeans(LSBC.mod3, ~Treatment*Season)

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
#### Back-transformed estimates ####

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
