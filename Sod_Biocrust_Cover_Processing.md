Sod_Biocrust_Cover_Processing
================
Keven Griffen
2026-02-16

## 00.a Data Uploads

## 00.b Load Packages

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

Between_dat <- sod_data %>%
  filter(Subplot_ %in% subplots_between)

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
    ## SeasonMarch_2024                       85.215      5.736 144.000  14.856
    ## SeasonOctober_2024                     59.968      5.736 144.000  10.455
    ## SeasonMarch_2025                       29.222      5.736 144.000   5.095
    ## Plot_treatmentSod:SeasonMarch_2024    -62.508      8.112 144.000  -7.706
    ## Plot_treatmentSod:SeasonOctober_2024  -44.271      8.112 144.000  -5.458
    ## Plot_treatmentSod:SeasonMarch_2025     -6.385      8.112 144.000  -0.787
    ##                                      Pr(>|t|)    
    ## (Intercept)                             0.126    
    ## Plot_treatmentSod                    2.35e-06 ***
    ## SeasonMarch_2024                      < 2e-16 ***
    ## SeasonOctober_2024                    < 2e-16 ***
    ## SeasonMarch_2025                     1.08e-06 ***
    ## Plot_treatmentSod:SeasonMarch_2024   1.93e-12 ***
    ## Plot_treatmentSod:SeasonOctober_2024 2.05e-07 ***
    ## Plot_treatmentSod:SeasonMarch_2025      0.432    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.668                                                 
    ## SsnMrc_2024 -0.507  0.380                                          
    ## SsnOct_2024 -0.507  0.380  0.500                                   
    ## SsnMrc_2025 -0.507  0.380  0.500   0.500                           
    ## P_S:SM_2024  0.359 -0.537 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.359 -0.537 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.359 -0.537 -0.354  -0.354 -0.707   0.500       0.500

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
    ## SeasonMarch_2024                       7.5724     0.4943 144.0000  15.319
    ## SeasonOctober_2024                     5.8017     0.4943 144.0000  11.737
    ## SeasonMarch_2025                       3.4092     0.4943 144.0000   6.897
    ## Plot_treatmentSod:SeasonMarch_2024    -6.4314     0.6991 144.0000  -9.200
    ## Plot_treatmentSod:SeasonOctober_2024  -4.9260     0.6991 144.0000  -7.047
    ## Plot_treatmentSod:SeasonMarch_2025    -2.1282     0.6991 144.0000  -3.044
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.000781 ***
    ## Plot_treatmentSod                    7.11e-06 ***
    ## SeasonMarch_2024                      < 2e-16 ***
    ## SeasonOctober_2024                    < 2e-16 ***
    ## SeasonMarch_2025                     1.55e-10 ***
    ## Plot_treatmentSod:SeasonMarch_2024   3.77e-16 ***
    ## Plot_treatmentSod:SeasonOctober_2024 7.00e-11 ***
    ## Plot_treatmentSod:SeasonMarch_2025   0.002773 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.684                                                 
    ## SsnMrc_2024 -0.471  0.345                                          
    ## SsnOct_2024 -0.471  0.345  0.500                                   
    ## SsnMrc_2025 -0.471  0.345  0.500   0.500                           
    ## P_S:SM_2024  0.333 -0.487 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.333 -0.487 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.333 -0.487 -0.354  -0.354 -0.707   0.500       0.500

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
    ## SeasonMarch_2024                       1.19019    0.08376 144.00000  14.210
    ## SeasonOctober_2024                     0.81399    0.08376 144.00000   9.719
    ## SeasonMarch_2025                       0.40711    0.08376 144.00000   4.861
    ## Plot_treatmentSod:SeasonMarch_2024    -0.76782    0.11845 144.00000  -6.482
    ## Plot_treatmentSod:SeasonOctober_2024  -0.52694    0.11845 144.00000  -4.449
    ## Plot_treatmentSod:SeasonMarch_2025     0.00520    0.11845 144.00000   0.044
    ##                                      Pr(>|t|)    
    ## (Intercept)                            0.0165 *  
    ## Plot_treatmentSod                    3.14e-06 ***
    ## SeasonMarch_2024                      < 2e-16 ***
    ## SeasonOctober_2024                    < 2e-16 ***
    ## SeasonMarch_2025                     3.02e-06 ***
    ## Plot_treatmentSod:SeasonMarch_2024   1.35e-09 ***
    ## Plot_treatmentSod:SeasonOctober_2024 1.72e-05 ***
    ## Plot_treatmentSod:SeasonMarch_2025     0.9650    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.631                                                 
    ## SsnMrc_2024 -0.496  0.393                                          
    ## SsnOct_2024 -0.496  0.393  0.500                                   
    ## SsnMrc_2025 -0.496  0.393  0.500   0.500                           
    ## P_S:SM_2024  0.351 -0.556 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.351 -0.556 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.351 -0.556 -0.354  -0.354 -0.707   0.500       0.500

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
    ##  December_2023 - March_2024     -0.806 0.0592 144 -13.614  <.0001
    ##  December_2023 - October_2024   -0.551 0.0592 144  -9.296  <.0001
    ##  December_2023 - March_2025     -0.410 0.0592 144  -6.918  <.0001
    ##  March_2024 - October_2024       0.256 0.0592 144   4.318  0.0002
    ##  March_2024 - March_2025         0.397 0.0592 144   6.696  <.0001
    ##  October_2024 - March_2025       0.141 0.0592 144   2.378  0.0860
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE   df lower.CL upper.CL .group
    ##  December_2023  0.626 0.0655 8.27    0.476    0.776  a    
    ##  March_2025     1.036 0.0655 8.27    0.885    1.186   b   
    ##  October_2024   1.177 0.0655 8.27    1.026    1.327   b   
    ##  March_2024     1.432 0.0655 8.27    1.282    1.583    c  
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
    ##  Control December_2023 - Sod December_2023    -0.80505 0.1066  13.6  -7.556
    ##  Control December_2023 - Control March_2024   -1.19019 0.0838 144.0 -14.210
    ##  Control December_2023 - Sod March_2024       -1.22742 0.1066  13.6 -11.520
    ##  Control December_2023 - Control October_2024 -0.81399 0.0838 144.0  -9.719
    ##  Control December_2023 - Sod October_2024     -1.09210 0.1066  13.6 -10.250
    ##  Control December_2023 - Control March_2025   -0.40711 0.0838 144.0  -4.861
    ##  Control December_2023 - Sod March_2025       -1.21735 0.1066  13.6 -11.425
    ##  Sod December_2023 - Control March_2024       -0.38514 0.1066  13.6  -3.615
    ##  Sod December_2023 - Sod March_2024           -0.42237 0.0838 144.0  -5.043
    ##  Sod December_2023 - Control October_2024     -0.00894 0.1066  13.6  -0.084
    ##  Sod December_2023 - Sod October_2024         -0.28705 0.0838 144.0  -3.427
    ##  Sod December_2023 - Control March_2025        0.39794 0.1066  13.6   3.735
    ##  Sod December_2023 - Sod March_2025           -0.41231 0.0838 144.0  -4.923
    ##  Control March_2024 - Sod March_2024          -0.03722 0.1066  13.6  -0.349
    ##  Control March_2024 - Control October_2024     0.37620 0.0838 144.0   4.492
    ##  Control March_2024 - Sod October_2024         0.09809 0.1066  13.6   0.921
    ##  Control March_2024 - Control March_2025       0.78308 0.0838 144.0   9.350
    ##  Control March_2024 - Sod March_2025          -0.02716 0.1066  13.6  -0.255
    ##  Sod March_2024 - Control October_2024         0.41342 0.1066  13.6   3.880
    ##  Sod March_2024 - Sod October_2024             0.13531 0.0838 144.0   1.616
    ##  Sod March_2024 - Control March_2025           0.82031 0.1066  13.6   7.699
    ##  Sod March_2024 - Sod March_2025               0.01006 0.0838 144.0   0.120
    ##  Control October_2024 - Sod October_2024      -0.27811 0.1066  13.6  -2.610
    ##  Control October_2024 - Control March_2025     0.40689 0.0838 144.0   4.858
    ##  Control October_2024 - Sod March_2025        -0.40336 0.1066  13.6  -3.786
    ##  Sod October_2024 - Control March_2025         0.68499 0.1066  13.6   6.429
    ##  Sod October_2024 - Sod March_2025            -0.12525 0.0838 144.0  -1.495
    ##  Control March_2025 - Sod March_2025          -0.81025 0.1066  13.6  -7.604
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
    ##  Control December_2023 - Sod December_2023    -0.80505 0.1066  13.6  -7.556
    ##  Control December_2023 - Control March_2024   -1.19019 0.0838 144.0 -14.210
    ##  Control December_2023 - Sod March_2024       -1.22742 0.1066  13.6 -11.520
    ##  Control December_2023 - Control October_2024 -0.81399 0.0838 144.0  -9.719
    ##  Control December_2023 - Sod October_2024     -1.09210 0.1066  13.6 -10.250
    ##  Control December_2023 - Control March_2025   -0.40711 0.0838 144.0  -4.861
    ##  Control December_2023 - Sod March_2025       -1.21735 0.1066  13.6 -11.425
    ##  Sod December_2023 - Control March_2024       -0.38514 0.1066  13.6  -3.615
    ##  Sod December_2023 - Sod March_2024           -0.42237 0.0838 144.0  -5.043
    ##  Sod December_2023 - Control October_2024     -0.00894 0.1066  13.6  -0.084
    ##  Sod December_2023 - Sod October_2024         -0.28705 0.0838 144.0  -3.427
    ##  Sod December_2023 - Control March_2025        0.39794 0.1066  13.6   3.735
    ##  Sod December_2023 - Sod March_2025           -0.41231 0.0838 144.0  -4.923
    ##  Control March_2024 - Sod March_2024          -0.03722 0.1066  13.6  -0.349
    ##  Control March_2024 - Control October_2024     0.37620 0.0838 144.0   4.492
    ##  Control March_2024 - Sod October_2024         0.09809 0.1066  13.6   0.921
    ##  Control March_2024 - Control March_2025       0.78308 0.0838 144.0   9.350
    ##  Control March_2024 - Sod March_2025          -0.02716 0.1066  13.6  -0.255
    ##  Sod March_2024 - Control October_2024         0.41342 0.1066  13.6   3.880
    ##  Sod March_2024 - Sod October_2024             0.13531 0.0838 144.0   1.616
    ##  Sod March_2024 - Control March_2025           0.82031 0.1066  13.6   7.699
    ##  Sod March_2024 - Sod March_2025               0.01006 0.0838 144.0   0.120
    ##  Control October_2024 - Sod October_2024      -0.27811 0.1066  13.6  -2.610
    ##  Control October_2024 - Control March_2025     0.40689 0.0838 144.0   4.858
    ##  Control October_2024 - Sod March_2025        -0.40336 0.1066  13.6  -3.786
    ##  Sod October_2024 - Control March_2025         0.68499 0.1066  13.6   6.429
    ##  Sod October_2024 - Sod March_2025            -0.12525 0.0838 144.0  -1.495
    ##  Control March_2025 - Sod March_2025          -0.81025 0.1066  13.6  -7.604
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

    ## `summarise()` has grouped output by 'Plot_treatment'. You can override using
    ## the `.groups` argument.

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
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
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
    ## SeasonMarch_2024                       9.7101     4.7770 144.0000   2.033
    ## SeasonOctober_2024                     0.8112     4.7770 144.0000   0.170
    ## SeasonMarch_2025                       4.4707     4.7770 144.0000   0.936
    ## Plot_treatmentSod:SeasonMarch_2024    -1.9480     6.7557 144.0000  -0.288
    ## Plot_treatmentSod:SeasonOctober_2024 -26.6909     6.7557 144.0000  -3.951
    ## Plot_treatmentSod:SeasonMarch_2025    40.2073     6.7557 144.0000   5.952
    ##                                      Pr(>|t|)    
    ## (Intercept)                          0.418625    
    ## Plot_treatmentSod                    1.54e-06 ***
    ## SeasonMarch_2024                     0.043924 *  
    ## SeasonOctober_2024                   0.865392    
    ## SeasonMarch_2025                     0.350898    
    ## Plot_treatmentSod:SeasonMarch_2024   0.773492    
    ## Plot_treatmentSod:SeasonOctober_2024 0.000122 ***
    ## Plot_treatmentSod:SeasonMarch_2025   1.93e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.706                                                 
    ## SsnMrc_2024 -0.580  0.410                                          
    ## SsnOct_2024 -0.580  0.410  0.500                                   
    ## SsnMrc_2025 -0.580  0.410  0.500   0.500                           
    ## P_S:SM_2024  0.410 -0.580 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.410 -0.580 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.410 -0.580 -0.354  -0.354 -0.707   0.500       0.500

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
    ## SeasonMarch_2024                       1.73268    0.53520 144.00000   3.237
    ## SeasonOctober_2024                     0.06526    0.53520 144.00000   0.122
    ## SeasonMarch_2025                       0.43804    0.53520 144.00000   0.818
    ## Plot_treatmentSod:SeasonMarch_2024    -1.34320    0.75689 144.00000  -1.775
    ## Plot_treatmentSod:SeasonOctober_2024  -2.49009    0.75689 144.00000  -3.290
    ## Plot_treatmentSod:SeasonMarch_2025     2.37398    0.75689 144.00000   3.136
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.05616 .  
    ## Plot_treatmentSod                    2.12e-08 ***
    ## SeasonMarch_2024                      0.00150 ** 
    ## SeasonOctober_2024                    0.90313    
    ## SeasonMarch_2025                      0.41444    
    ## Plot_treatmentSod:SeasonMarch_2024    0.07807 .  
    ## Plot_treatmentSod:SeasonOctober_2024  0.00126 ** 
    ## Plot_treatmentSod:SeasonMarch_2025    0.00207 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.707                                                 
    ## SsnMrc_2024 -0.539  0.381                                          
    ## SsnOct_2024 -0.539  0.381  0.500                                   
    ## SsnMrc_2025 -0.539  0.381  0.500   0.500                           
    ## P_S:SM_2024  0.381 -0.539 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.381 -0.539 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.381 -0.539 -0.354  -0.354 -0.707   0.500       0.500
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
    ## SeasonMarch_2024                       1.73268    0.53520 144.00000   3.237
    ## SeasonOctober_2024                     0.06526    0.53520 144.00000   0.122
    ## SeasonMarch_2025                       0.43804    0.53520 144.00000   0.818
    ## Plot_treatmentSod:SeasonMarch_2024    -1.34320    0.75689 144.00000  -1.775
    ## Plot_treatmentSod:SeasonOctober_2024  -2.49009    0.75689 144.00000  -3.290
    ## Plot_treatmentSod:SeasonMarch_2025     2.37398    0.75689 144.00000   3.136
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.05616 .  
    ## Plot_treatmentSod                    2.12e-08 ***
    ## SeasonMarch_2024                      0.00150 ** 
    ## SeasonOctober_2024                    0.90313    
    ## SeasonMarch_2025                      0.41444    
    ## Plot_treatmentSod:SeasonMarch_2024    0.07807 .  
    ## Plot_treatmentSod:SeasonOctober_2024  0.00126 ** 
    ## Plot_treatmentSod:SeasonMarch_2025    0.00207 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.707                                                 
    ## SsnMrc_2024 -0.539  0.381                                          
    ## SsnOct_2024 -0.539  0.381  0.500                                   
    ## SsnMrc_2025 -0.539  0.381  0.500   0.500                           
    ## P_S:SM_2024  0.381 -0.539 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.381 -0.539 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.381 -0.539 -0.354  -0.354 -0.707   0.500       0.500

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
    ## SeasonMarch_2024                       0.186579   0.067452 144.000002   2.766
    ## SeasonOctober_2024                     0.007456   0.067452 144.000002   0.111
    ## SeasonMarch_2025                       0.050672   0.067452 144.000002   0.751
    ## Plot_treatmentSod:SeasonMarch_2024    -0.115701   0.095392 144.000002  -1.213
    ## Plot_treatmentSod:SeasonOctober_2024  -0.309286   0.095392 144.000002  -3.242
    ## Plot_treatmentSod:SeasonMarch_2025     0.569875   0.095392 144.000002   5.974
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.10693    
    ## Plot_treatmentSod                    6.75e-08 ***
    ## SeasonMarch_2024                      0.00642 ** 
    ## SeasonOctober_2024                    0.91214    
    ## SeasonMarch_2025                      0.45375    
    ## Plot_treatmentSod:SeasonMarch_2024    0.22715    
    ## Plot_treatmentSod:SeasonOctober_2024  0.00147 ** 
    ## Plot_treatmentSod:SeasonMarch_2025   1.73e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.707                                                 
    ## SsnMrc_2024 -0.549  0.388                                          
    ## SsnOct_2024 -0.549  0.388  0.500                                   
    ## SsnMrc_2025 -0.549  0.388  0.500   0.500                           
    ## P_S:SM_2024  0.388 -0.549 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.388 -0.549 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.388 -0.549 -0.354  -0.354 -0.707   0.500       0.500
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
    ## SeasonMarch_2024                       0.186579   0.067452 144.000001   2.766
    ## SeasonOctober_2024                     0.007456   0.067452 144.000001   0.111
    ## SeasonMarch_2025                       0.050672   0.067452 144.000001   0.751
    ## Plot_treatmentSod:SeasonMarch_2024    -0.115701   0.095392 144.000001  -1.213
    ## Plot_treatmentSod:SeasonOctober_2024  -0.309286   0.095392 144.000001  -3.242
    ## Plot_treatmentSod:SeasonMarch_2025     0.569875   0.095392 144.000001   5.974
    ##                                      Pr(>|t|)    
    ## (Intercept)                           0.10693    
    ## Plot_treatmentSod                    6.75e-08 ***
    ## SeasonMarch_2024                      0.00642 ** 
    ## SeasonOctober_2024                    0.91214    
    ## SeasonMarch_2025                      0.45375    
    ## Plot_treatmentSod:SeasonMarch_2024    0.22715    
    ## Plot_treatmentSod:SeasonOctober_2024  0.00147 ** 
    ## Plot_treatmentSod:SeasonMarch_2025   1.73e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) Plt_tS SM_2024 SO_202 SM_2025 P_S:SM_2024 P_S:SO
    ## Plt_trtmntS -0.707                                                 
    ## SsnMrc_2024 -0.549  0.388                                          
    ## SsnOct_2024 -0.549  0.388  0.500                                   
    ## SsnMrc_2025 -0.549  0.388  0.500   0.500                           
    ## P_S:SM_2024  0.388 -0.549 -0.707  -0.354 -0.354                    
    ## P_S:SO_2024  0.388 -0.549 -0.354  -0.707 -0.354   0.500            
    ## P_S:SM_2025  0.388 -0.549 -0.354  -0.354 -0.707   0.500       0.500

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

AIC is exactly two points lower with the Block effect removed.

``` r
anova(LS.mod5)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                       Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Plot_treatment        5.1668  5.1668     1     8 113.560 5.270e-06 ***
    ## Season                5.0289  1.6763     3   144  36.843 < 2.2e-16 ***
    ## Plot_treatment:Season 4.2855  1.4285     3   144  31.397 1.122e-15 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
#### estimate marginal means for each Season ####

emm_season <- emmeans(LS.mod5, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December_2023 - March_2024     -0.129 0.0477 144  -2.699  0.0386
    ##  December_2023 - October_2024    0.147 0.0477 144   3.086  0.0129
    ##  December_2023 - March_2025     -0.336 0.0477 144  -7.036  <.0001
    ##  March_2024 - October_2024       0.276 0.0477 144   5.785  <.0001
    ##  March_2024 - March_2025        -0.207 0.0477 144  -4.337  0.0002
    ##  October_2024 - March_2025      -0.483 0.0477 144 -10.122  <.0001
    ## 
    ## Results are averaged over the levels of: Plot_treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE   df lower.CL upper.CL .group
    ##  October_2024   0.281 0.0435 25.6    0.191    0.370  a    
    ##  December_2023  0.428 0.0435 25.6    0.338    0.517   b   
    ##  March_2024     0.556 0.0435 25.6    0.467    0.646    c  
    ##  March_2025     0.763 0.0435 25.6    0.674    0.853     d 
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

emm_combo <- emmeans(LS.mod5, ~ Plot_treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December_2023 - Sod December_2023    -0.64999 0.0869  25.6  -7.476
    ##  Control December_2023 - Control March_2024   -0.18658 0.0675 144.0  -2.766
    ##  Control December_2023 - Sod March_2024       -0.72086 0.0869  25.6  -8.291
    ##  Control December_2023 - Control October_2024 -0.00746 0.0675 144.0  -0.111
    ##  Control December_2023 - Sod October_2024     -0.34816 0.0869  25.6  -4.004
    ##  Control December_2023 - Control March_2025   -0.05067 0.0675 144.0  -0.751
    ##  Control December_2023 - Sod March_2025       -1.27053 0.0869  25.6 -14.614
    ##  Sod December_2023 - Control March_2024        0.46341 0.0869  25.6   5.330
    ##  Sod December_2023 - Sod March_2024           -0.07088 0.0675 144.0  -1.051
    ##  Sod December_2023 - Control October_2024      0.64253 0.0869  25.6   7.390
    ##  Sod December_2023 - Sod October_2024          0.30183 0.0675 144.0   4.475
    ##  Sod December_2023 - Control March_2025        0.59931 0.0869  25.6   6.893
    ##  Sod December_2023 - Sod March_2025           -0.62055 0.0675 144.0  -9.200
    ##  Control March_2024 - Sod March_2024          -0.53429 0.0869  25.6  -6.145
    ##  Control March_2024 - Control October_2024     0.17912 0.0675 144.0   2.656
    ##  Control March_2024 - Sod October_2024        -0.16158 0.0869  25.6  -1.858
    ##  Control March_2024 - Control March_2025       0.13591 0.0675 144.0   2.015
    ##  Control March_2024 - Sod March_2025          -1.08395 0.0869  25.6 -12.468
    ##  Sod March_2024 - Control October_2024         0.71341 0.0869  25.6   8.206
    ##  Sod March_2024 - Sod October_2024             0.37271 0.0675 144.0   5.525
    ##  Sod March_2024 - Control March_2025           0.67019 0.0869  25.6   7.708
    ##  Sod March_2024 - Sod March_2025              -0.54967 0.0675 144.0  -8.149
    ##  Control October_2024 - Sod October_2024      -0.34070 0.0869  25.6  -3.919
    ##  Control October_2024 - Control March_2025    -0.04322 0.0675 144.0  -0.641
    ##  Control October_2024 - Sod March_2025        -1.26308 0.0869  25.6 -14.528
    ##  Sod October_2024 - Control March_2025         0.29748 0.0869  25.6   3.422
    ##  Sod October_2024 - Sod March_2025            -0.92238 0.0675 144.0 -13.674
    ##  Control March_2025 - Sod March_2025          -1.21986 0.0869  25.6 -14.031
    ##  p.value
    ##   <.0001
    ##   0.1120
    ##   <.0001
    ##   1.0000
    ##   0.0096
    ##   0.9952
    ##   <.0001
    ##   0.0003
    ##   0.9655
    ##   <.0001
    ##   0.0004
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.1452
    ##   0.5890
    ##   0.4756
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0118
    ##   0.9982
    ##   <.0001
    ##   0.0376
    ##   <.0001
    ##   <.0001
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
LS.mod5_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
LS.mod5_cld$.group <- trimws(LS.mod5_cld$.group)
```

We also want to back-transform these estimates so we can have them on
the original scale.

``` r
## create object describing what we did in the model 
LS.OS.rg <- ref_grid(LS.mod5, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

LS.mod5_emm_bt <- emmeans(LS.OS.rg, ~ Plot_treatment*Season, type = "response")

pairs(LS.mod5_emm_bt, type = "tukey")
```

    ##  contrast                                     estimate     SE    df t.ratio
    ##  Control December_2023 - Sod December_2023    -0.64999 0.0869  25.6  -7.476
    ##  Control December_2023 - Control March_2024   -0.18658 0.0675 144.0  -2.766
    ##  Control December_2023 - Sod March_2024       -0.72086 0.0869  25.6  -8.291
    ##  Control December_2023 - Control October_2024 -0.00746 0.0675 144.0  -0.111
    ##  Control December_2023 - Sod October_2024     -0.34816 0.0869  25.6  -4.004
    ##  Control December_2023 - Control March_2025   -0.05067 0.0675 144.0  -0.751
    ##  Control December_2023 - Sod March_2025       -1.27053 0.0869  25.6 -14.614
    ##  Sod December_2023 - Control March_2024        0.46341 0.0869  25.6   5.330
    ##  Sod December_2023 - Sod March_2024           -0.07088 0.0675 144.0  -1.051
    ##  Sod December_2023 - Control October_2024      0.64253 0.0869  25.6   7.390
    ##  Sod December_2023 - Sod October_2024          0.30183 0.0675 144.0   4.475
    ##  Sod December_2023 - Control March_2025        0.59931 0.0869  25.6   6.893
    ##  Sod December_2023 - Sod March_2025           -0.62055 0.0675 144.0  -9.200
    ##  Control March_2024 - Sod March_2024          -0.53429 0.0869  25.6  -6.145
    ##  Control March_2024 - Control October_2024     0.17912 0.0675 144.0   2.656
    ##  Control March_2024 - Sod October_2024        -0.16158 0.0869  25.6  -1.858
    ##  Control March_2024 - Control March_2025       0.13591 0.0675 144.0   2.015
    ##  Control March_2024 - Sod March_2025          -1.08395 0.0869  25.6 -12.468
    ##  Sod March_2024 - Control October_2024         0.71341 0.0869  25.6   8.206
    ##  Sod March_2024 - Sod October_2024             0.37271 0.0675 144.0   5.525
    ##  Sod March_2024 - Control March_2025           0.67019 0.0869  25.6   7.708
    ##  Sod March_2024 - Sod March_2025              -0.54967 0.0675 144.0  -8.149
    ##  Control October_2024 - Sod October_2024      -0.34070 0.0869  25.6  -3.919
    ##  Control October_2024 - Control March_2025    -0.04322 0.0675 144.0  -0.641
    ##  Control October_2024 - Sod March_2025        -1.26308 0.0869  25.6 -14.528
    ##  Sod October_2024 - Control March_2025         0.29748 0.0869  25.6   3.422
    ##  Sod October_2024 - Sod March_2025            -0.92238 0.0675 144.0 -13.674
    ##  Control March_2025 - Sod March_2025          -1.21986 0.0869  25.6 -14.031
    ##  p.value
    ##   <.0001
    ##   0.1120
    ##   <.0001
    ##   1.0000
    ##   0.0096
    ##   0.9952
    ##   <.0001
    ##   0.0003
    ##   0.9655
    ##   <.0001
    ##   0.0004
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.1452
    ##   0.5890
    ##   0.4756
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   <.0001
    ##   0.0118
    ##   0.9982
    ##   <.0001
    ##   0.0376
    ##   <.0001
    ##   <.0001
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

LS.mod5_bt.cld <- cld(LS.mod5_emm_bt, Letters = letters)
LS.mod5_bt.cld$.group <- trimws(LS.mod5_bt.cld$.group)

LS.mod5_bt.cld <- as.data.frame(LS.mod5_bt.cld)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

LS.mod5_bt.cld$ymin <- LS.mod5_bt.cld$response - LS.mod5_bt.cld$SE
LS.mod5_bt.cld$ymax <- LS.mod5_bt.cld$response + LS.mod5_bt.cld$SE

#### Develop Color Palette ####

LSBC_OnSod_colors <- c("#d01c8b", "#4dac26")

ggplot() +
  ylim(-.01, 1.05) +
  geom_jitter(data = OnSod_dat, 
             aes(x = Plot_treatment, y = LSBC_prop, color = Plot_treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = LS.mod5_bt.cld, 
             aes(x = Plot_treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = LS.mod5_bt.cld,
                aes(x = Plot_treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = LS.mod5_bt.cld,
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

    ## `summarise()` has grouped output by 'Plot_treatment'. You can override using
    ## the `.groups` argument.

``` r
LSBC_onSOd_sum <- LSBC_onSOd_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

LSBC_onSOd_sum <- LSBC_onSOd_sum %>%
  left_join(
    LS.mod5_bt.cld %>% 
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
    ##                                                 Estimate Std. Error      df
    ## (Intercept)                                        9.146      6.164  20.683
    ## Subplot_TreatmentBetween_Sod                       5.033      8.717  20.683
    ## SeasonMarch_2024                                  83.122      6.265 104.000
    ## SeasonOctober_2024                                60.215      6.265 104.000
    ## SeasonMarch_2025                                  25.330      6.265 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     -7.924      8.860 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   11.830      8.860 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -11.271      8.860 104.000
    ##                                                 t value Pr(>|t|)    
    ## (Intercept)                                       1.484 0.152919    
    ## Subplot_TreatmentBetween_Sod                      0.577 0.569937    
    ## SeasonMarch_2024                                 13.268  < 2e-16 ***
    ## SeasonOctober_2024                                9.611 4.97e-16 ***
    ## SeasonMarch_2025                                  4.043 0.000101 ***
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.894 0.373178    
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   1.335 0.184737    
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.272 0.206154    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.707                                                        
    ## SsnMrc_2024    -0.508  0.359                                                 
    ## SsnOct_2024    -0.508  0.359   0.500                                         
    ## SsnMrc_2025    -0.508  0.359   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.359 -0.508  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.359 -0.508  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.359 -0.508  -0.354  -0.354 -0.707   0.500          0.500   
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
    ##                                                 Estimate Std. Error      df
    ## (Intercept)                                        9.146      6.164  20.682
    ## Subplot_TreatmentBetween_Sod                       5.033      8.717  20.682
    ## SeasonMarch_2024                                  83.122      6.265 104.000
    ## SeasonOctober_2024                                60.215      6.265 104.000
    ## SeasonMarch_2025                                  25.330      6.265 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     -7.924      8.860 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   11.830      8.860 104.000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -11.271      8.860 104.000
    ##                                                 t value Pr(>|t|)    
    ## (Intercept)                                       1.484 0.152921    
    ## Subplot_TreatmentBetween_Sod                      0.577 0.569939    
    ## SeasonMarch_2024                                 13.268  < 2e-16 ***
    ## SeasonOctober_2024                                9.611 4.97e-16 ***
    ## SeasonMarch_2025                                  4.043 0.000101 ***
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.894 0.373178    
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   1.335 0.184737    
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.272 0.206154    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.707                                                        
    ## SsnMrc_2024    -0.508  0.359                                                 
    ## SsnOct_2024    -0.508  0.359   0.500                                         
    ## SsnMrc_2025    -0.508  0.359   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.359 -0.508  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.359 -0.508  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.359 -0.508  -0.354  -0.354 -0.707   0.500          0.500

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
    ##                                                 Estimate Std. Error       df
    ## (Intercept)                                       2.3533     0.5978  28.8824
    ## Subplot_TreatmentBetween_Sod                      0.4932     0.8454  28.8824
    ## SeasonMarch_2024                                  7.2404     0.6845 103.9999
    ## SeasonOctober_2024                                5.4618     0.6845 103.9999
    ## SeasonMarch_2025                                  3.1247     0.6845 103.9999
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.7069     0.9680 103.9999
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.9388     0.9680 103.9999
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.1929     0.9680 103.9999
    ##                                                 t value Pr(>|t|)    
    ## (Intercept)                                       3.937 0.000478 ***
    ## Subplot_TreatmentBetween_Sod                      0.583 0.564141    
    ## SeasonMarch_2024                                 10.577  < 2e-16 ***
    ## SeasonOctober_2024                                7.979 2.04e-12 ***
    ## SeasonMarch_2025                                  4.565 1.37e-05 ***
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.730 0.466863    
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.970 0.334395    
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.232 0.220616    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.707                                                        
    ## SsnMrc_2024    -0.573  0.405                                                 
    ## SsnOct_2024    -0.573  0.405   0.500                                         
    ## SsnMrc_2025    -0.573  0.405   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.405 -0.573  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.405 -0.573  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.405 -0.573  -0.354  -0.354 -0.707   0.500          0.500   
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
    ##                                                  Estimate Std. Error        df
    ## (Intercept)                                       0.24259    0.09121  22.53575
    ## Subplot_TreatmentBetween_Sod                      0.05771    0.12900  22.53575
    ## SeasonMarch_2024                                  1.12691    0.09601 104.00002
    ## SeasonOctober_2024                                0.78552    0.09601 104.00002
    ## SeasonMarch_2025                                  0.36016    0.09601 104.00002
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.07838    0.13577 104.00002
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.18436    0.13577 104.00002
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -0.14562    0.13577 104.00002
    ##                                                 t value Pr(>|t|)    
    ## (Intercept)                                       2.660  0.01414 *  
    ## Subplot_TreatmentBetween_Sod                      0.447  0.65889    
    ## SeasonMarch_2024                                 11.738  < 2e-16 ***
    ## SeasonOctober_2024                                8.182 7.36e-13 ***
    ## SeasonMarch_2025                                  3.751  0.00029 ***
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.577  0.56499    
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   1.358  0.17746    
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.073  0.28596    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.707                                                        
    ## SsnMrc_2024    -0.526  0.372                                                 
    ## SsnOct_2024    -0.526  0.372   0.500                                         
    ## SsnMrc_2025    -0.526  0.372   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.372 -0.526  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.372 -0.526  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.372 -0.526  -0.354  -0.354 -0.707   0.500          0.500   
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
AIC(btw.mod4) ## 73.79
```

    ## [1] 73.78634

``` r
##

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
    ##                                                  Estimate Std. Error        df
    ## (Intercept)                                       0.24259    0.09121  22.53593
    ## Subplot_TreatmentBetween_Sod                      0.05771    0.12900  22.53593
    ## SeasonMarch_2024                                  1.12691    0.09601 104.00000
    ## SeasonOctober_2024                                0.78552    0.09601 104.00000
    ## SeasonMarch_2025                                  0.36016    0.09601 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.07838    0.13577 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.18436    0.13577 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -0.14562    0.13577 104.00000
    ##                                                 t value Pr(>|t|)    
    ## (Intercept)                                       2.660  0.01414 *  
    ## Subplot_TreatmentBetween_Sod                      0.447  0.65889    
    ## SeasonMarch_2024                                 11.738  < 2e-16 ***
    ## SeasonOctober_2024                                8.182 7.36e-13 ***
    ## SeasonMarch_2025                                  3.751  0.00029 ***
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024    -0.577  0.56499    
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   1.358  0.17746    
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025    -1.073  0.28596    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.707                                                        
    ## SsnMrc_2024    -0.526  0.372                                                 
    ## SsnOct_2024    -0.526  0.372   0.500                                         
    ## SsnMrc_2025    -0.526  0.372   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.372 -0.526  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.372 -0.526  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.372 -0.526  -0.354  -0.354 -0.707   0.500          0.500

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

I think the arcsine model is the best of this bunch as well. For now
proceeding with the Block effect removed.

``` r
anova(btw.mod5)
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

emm_season <- emmeans(btw.mod5, ~ Season)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
## Tukey-adjusted pairwise comparisons

pairs(emm_season, adjust = "tukey")
```

    ##  contrast                     estimate     SE  df t.ratio p.value
    ##  December_2023 - March_2024     -1.088 0.0679 104 -16.023  <.0001
    ##  December_2023 - October_2024   -0.878 0.0679 104 -12.929  <.0001
    ##  December_2023 - March_2025     -0.287 0.0679 104  -4.233  0.0003
    ##  March_2024 - October_2024       0.210 0.0679 104   3.094  0.0133
    ##  March_2024 - March_2025         0.800 0.0679 104  11.790  <.0001
    ##  October_2024 - March_2025       0.590 0.0679 104   8.696  <.0001
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean     SE   df lower.CL upper.CL .group
    ##  December_2023  0.271 0.0645 22.5    0.138    0.405  a    
    ##  March_2025     0.559 0.0645 22.5    0.425    0.692   b   
    ##  October_2024   1.149 0.0645 22.5    1.016    1.283    c  
    ##  March_2024     1.359 0.0645 22.5    1.226    1.493     d 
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

emm_combo <- emmeans(btw.mod5, ~ Subplot_Treatment * Season)

## tukey-adjusted pairwise comparisons
pairs(emm_combo, adjust = "tukey")
```

    ##  contrast                                                     estimate    SE
    ##  Between_Control December_2023 - Between_Sod December_2023     -0.0577 0.129
    ##  Between_Control December_2023 - Between_Control March_2024    -1.1269 0.096
    ##  Between_Control December_2023 - Between_Sod March_2024        -1.1062 0.129
    ##  Between_Control December_2023 - Between_Control October_2024  -0.7855 0.096
    ##  Between_Control December_2023 - Between_Sod October_2024      -1.0276 0.129
    ##  Between_Control December_2023 - Between_Control March_2025    -0.3602 0.096
    ##  Between_Control December_2023 - Between_Sod March_2025        -0.2722 0.129
    ##  Between_Sod December_2023 - Between_Control March_2024        -1.0692 0.129
    ##  Between_Sod December_2023 - Between_Sod March_2024            -1.0485 0.096
    ##  Between_Sod December_2023 - Between_Control October_2024      -0.7278 0.129
    ##  Between_Sod December_2023 - Between_Sod October_2024          -0.9699 0.096
    ##  Between_Sod December_2023 - Between_Control March_2025        -0.3025 0.129
    ##  Between_Sod December_2023 - Between_Sod March_2025            -0.2145 0.096
    ##  Between_Control March_2024 - Between_Sod March_2024            0.0207 0.129
    ##  Between_Control March_2024 - Between_Control October_2024      0.3414 0.096
    ##  Between_Control March_2024 - Between_Sod October_2024          0.0993 0.129
    ##  Between_Control March_2024 - Between_Control March_2025        0.7668 0.096
    ##  Between_Control March_2024 - Between_Sod March_2025            0.8547 0.129
    ##  Between_Sod March_2024 - Between_Control October_2024          0.3207 0.129
    ##  Between_Sod March_2024 - Between_Sod October_2024              0.0787 0.096
    ##  Between_Sod March_2024 - Between_Control March_2025            0.7461 0.129
    ##  Between_Sod March_2024 - Between_Sod March_2025                0.8340 0.096
    ##  Between_Control October_2024 - Between_Sod October_2024       -0.2421 0.129
    ##  Between_Control October_2024 - Between_Control March_2025      0.4254 0.096
    ##  Between_Control October_2024 - Between_Sod March_2025          0.5133 0.129
    ##  Between_Sod October_2024 - Between_Control March_2025          0.6674 0.129
    ##  Between_Sod October_2024 - Between_Sod March_2025              0.7553 0.096
    ##  Between_Control March_2025 - Between_Sod March_2025            0.0879 0.129
    ##     df t.ratio p.value
    ##   22.5  -0.447  0.9998
    ##  104.0 -11.738  <.0001
    ##   22.5  -8.576  <.0001
    ##  104.0  -8.182  <.0001
    ##   22.5  -7.966  <.0001
    ##  104.0  -3.751  0.0068
    ##   22.5  -2.111  0.4380
    ##   22.5  -8.289  <.0001
    ##  104.0 -10.922  <.0001
    ##   22.5  -5.642  0.0002
    ##  104.0 -10.102  <.0001
    ##   22.5  -2.345  0.3139
    ##  104.0  -2.235  0.3401
    ##   22.5   0.160  1.0000
    ##  104.0   3.556  0.0128
    ##   22.5   0.770  0.9931
    ##  104.0   7.987  <.0001
    ##   22.5   6.626  <.0001
    ##   22.5   2.486  0.2507
    ##  104.0   0.819  0.9917
    ##   22.5   5.784  0.0002
    ##  104.0   8.687  <.0001
    ##   22.5  -1.877  0.5790
    ##  104.0   4.431  0.0006
    ##   22.5   3.979  0.0119
    ##   22.5   5.174  0.0007
    ##  104.0   7.868  <.0001
    ##   22.5   0.682  0.9967
    ## 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## generate cld for figures
btw.mod5_cld <- cld(emm_combo, Letters = letters)

# cleanup by removing the spaces in front of letters
btw.mod5_cld$.group <- trimws(btw.mod5_cld$.group)
```

Back-transform estimates to the original scale

``` r
## create object describing what we did in the model 
btw.rg <- ref_grid(btw.mod5, tran = "asin.sqrt")

## calculate estimated marginal means and pairwise comparisons using the ref_grid above

btw.mod5_emm_bt <- emmeans(btw.rg, ~ Subplot_Treatment*Season, type = "response")

pairs(btw.mod5_emm_bt, type = "tukey")
```

    ##  contrast                                                     estimate    SE
    ##  Between_Control December_2023 - Between_Sod December_2023     -0.0577 0.129
    ##  Between_Control December_2023 - Between_Control March_2024    -1.1269 0.096
    ##  Between_Control December_2023 - Between_Sod March_2024        -1.1062 0.129
    ##  Between_Control December_2023 - Between_Control October_2024  -0.7855 0.096
    ##  Between_Control December_2023 - Between_Sod October_2024      -1.0276 0.129
    ##  Between_Control December_2023 - Between_Control March_2025    -0.3602 0.096
    ##  Between_Control December_2023 - Between_Sod March_2025        -0.2722 0.129
    ##  Between_Sod December_2023 - Between_Control March_2024        -1.0692 0.129
    ##  Between_Sod December_2023 - Between_Sod March_2024            -1.0485 0.096
    ##  Between_Sod December_2023 - Between_Control October_2024      -0.7278 0.129
    ##  Between_Sod December_2023 - Between_Sod October_2024          -0.9699 0.096
    ##  Between_Sod December_2023 - Between_Control March_2025        -0.3025 0.129
    ##  Between_Sod December_2023 - Between_Sod March_2025            -0.2145 0.096
    ##  Between_Control March_2024 - Between_Sod March_2024            0.0207 0.129
    ##  Between_Control March_2024 - Between_Control October_2024      0.3414 0.096
    ##  Between_Control March_2024 - Between_Sod October_2024          0.0993 0.129
    ##  Between_Control March_2024 - Between_Control March_2025        0.7668 0.096
    ##  Between_Control March_2024 - Between_Sod March_2025            0.8547 0.129
    ##  Between_Sod March_2024 - Between_Control October_2024          0.3207 0.129
    ##  Between_Sod March_2024 - Between_Sod October_2024              0.0787 0.096
    ##  Between_Sod March_2024 - Between_Control March_2025            0.7461 0.129
    ##  Between_Sod March_2024 - Between_Sod March_2025                0.8340 0.096
    ##  Between_Control October_2024 - Between_Sod October_2024       -0.2421 0.129
    ##  Between_Control October_2024 - Between_Control March_2025      0.4254 0.096
    ##  Between_Control October_2024 - Between_Sod March_2025          0.5133 0.129
    ##  Between_Sod October_2024 - Between_Control March_2025          0.6674 0.129
    ##  Between_Sod October_2024 - Between_Sod March_2025              0.7553 0.096
    ##  Between_Control March_2025 - Between_Sod March_2025            0.0879 0.129
    ##     df t.ratio p.value
    ##   22.5  -0.447  0.9998
    ##  104.0 -11.738  <.0001
    ##   22.5  -8.576  <.0001
    ##  104.0  -8.182  <.0001
    ##   22.5  -7.966  <.0001
    ##  104.0  -3.751  0.0068
    ##   22.5  -2.111  0.4380
    ##   22.5  -8.289  <.0001
    ##  104.0 -10.922  <.0001
    ##   22.5  -5.642  0.0002
    ##  104.0 -10.102  <.0001
    ##   22.5  -2.345  0.3139
    ##  104.0  -2.235  0.3401
    ##   22.5   0.160  1.0000
    ##  104.0   3.556  0.0128
    ##   22.5   0.770  0.9931
    ##  104.0   7.987  <.0001
    ##   22.5   6.626  <.0001
    ##   22.5   2.486  0.2507
    ##  104.0   0.819  0.9917
    ##   22.5   5.784  0.0002
    ##  104.0   8.687  <.0001
    ##   22.5  -1.877  0.5790
    ##  104.0   4.431  0.0006
    ##   22.5   3.979  0.0119
    ##   22.5   5.174  0.0007
    ##  104.0   7.868  <.0001
    ##   22.5   0.682  0.9967
    ## 
    ## Note: contrasts are still on the asin.sqrt scale 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 8 estimates

``` r
## Get back-transformed estimates and cld

btw.mod5_bt.cld <- cld(btw.mod5_emm_bt, Letters = letters)
btw.mod5_bt.cld$.group <- trimws(btw.mod5_bt.cld$.group)

btw.mod5_bt.cld <- as.data.frame(btw.mod5_bt.cld)

#### Plot using 0-1 proportional raw cover data and back-transformed model estimates ####

## calculate positioning of error bars (mean +/- SE)

btw.mod5_bt.cld$ymin <- btw.mod5_bt.cld$response - btw.mod5_bt.cld$SE
btw.mod5_bt.cld$ymax <- btw.mod5_bt.cld$response + btw.mod5_bt.cld$SE

#### Develop Color Palette ####

total_btw_colors <- c("#e66101", "#5e3c99")

ggplot() +
  ylim(-.01, 1.05) +
  geom_jitter(data = Between_dat, 
             aes(x = Subplot_Treatment, y = total_BSC_prop, color = Subplot_Treatment),
             width = 0.2,
             alpha = 0.5) +
  geom_point(data = btw.mod5_bt.cld, 
             aes(x = Subplot_Treatment, y = response), 
             size = 3, 
             color = "black") +
  geom_errorbar(data = btw.mod5_bt.cld,
                aes(x = Subplot_Treatment, ymin = ymin, ymax = ymax),
                width = 0.15,
                linewidth = 0.6)  +
  geom_text(data = btw.mod5_bt.cld,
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

    ## `summarise()` has grouped output by 'Subplot_Treatment'. You can override using
    ## the `.groups` argument.

``` r
total_btw_sum <- total_btw_sum %>%
  mutate(ymin = Mean-SE,
         ymax = Mean+SE) 

## add cld letters from model 

total_btw_sum <- total_btw_sum %>%
  left_join(
    btw.mod5_bt.cld %>% 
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
    ##                                                 Estimate Std. Error       df
    ## (Intercept)                                       2.3094     3.8165  18.3778
    ## Subplot_TreatmentBetween_Sod                      3.3511     5.2520   9.9197
    ## SeasonMarch_2024                                 10.3815     3.6847 104.0000
    ## SeasonOctober_2024                                1.3679     3.6847 104.0000
    ## SeasonMarch_2025                                  0.4201     3.6847 104.0000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     5.0363     5.2110 104.0000
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   2.0395     5.2110 104.0000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025     4.1888     5.2110 104.0000
    ##                                                 t value Pr(>|t|)   
    ## (Intercept)                                       0.605  0.55251   
    ## Subplot_TreatmentBetween_Sod                      0.638  0.53788   
    ## SeasonMarch_2024                                  2.817  0.00579 **
    ## SeasonOctober_2024                                0.371  0.71122   
    ## SeasonMarch_2025                                  0.114  0.90944   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     0.966  0.33605   
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.391  0.69631   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025     0.804  0.42332   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.688                                                        
    ## SsnMrc_2024    -0.483  0.351                                                 
    ## SsnOct_2024    -0.483  0.351   0.500                                         
    ## SsnMrc_2025    -0.483  0.351   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.341 -0.496  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.341 -0.496  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.341 -0.496  -0.354  -0.354 -0.707   0.500          0.500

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
    ##                                                  Estimate Std. Error        df
    ## (Intercept)                                       1.01560    0.62151  19.21276
    ## Subplot_TreatmentBetween_Sod                      0.56873    0.86512  10.10367
    ## SeasonMarch_2024                                  1.85801    0.61182 104.00000
    ## SeasonOctober_2024                                0.04824    0.61182 104.00000
    ## SeasonMarch_2025                                 -0.30473    0.61182 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     0.41428    0.86525 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.95486    0.86525 104.00000
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025     0.98860    0.86525 104.00000
    ##                                                 t value Pr(>|t|)   
    ## (Intercept)                                       1.634  0.11852   
    ## Subplot_TreatmentBetween_Sod                      0.657  0.52561   
    ## SeasonMarch_2024                                  3.037  0.00302 **
    ## SeasonOctober_2024                                0.079  0.93731   
    ## SeasonMarch_2025                                 -0.498  0.61949   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     0.479  0.63308   
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   1.104  0.27233   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025     1.143  0.25584   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.696                                                        
    ## SsnMrc_2024    -0.492  0.354                                                 
    ## SsnOct_2024    -0.492  0.354   0.500                                         
    ## SsnMrc_2025    -0.492  0.354   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.348 -0.500  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.348 -0.500  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.348 -0.500  -0.354  -0.354 -0.707   0.500          0.500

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
    ##                                                   Estimate Std. Error
    ## (Intercept)                                       0.102489   0.066803
    ## Subplot_TreatmentBetween_Sod                      0.060230   0.092929
    ## SeasonMarch_2024                                  0.197619   0.065467
    ## SeasonOctober_2024                                0.006349   0.065467
    ## SeasonMarch_2025                                 -0.029408   0.065467
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024     0.054860   0.092584
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024   0.096413   0.092584
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025     0.102711   0.092584
    ##                                                         df t value Pr(>|t|)   
    ## (Intercept)                                      19.027566   1.534  0.14144   
    ## Subplot_TreatmentBetween_Sod                     10.014949   0.648  0.53148   
    ## SeasonMarch_2024                                104.000002   3.019  0.00319 **
    ## SeasonOctober_2024                              104.000002   0.097  0.92292   
    ## SeasonMarch_2025                                104.000002  -0.449  0.65422   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2024   104.000002   0.593  0.55477   
    ## Subplot_TreatmentBetween_Sod:SeasonOctober_2024 104.000002   1.041  0.30013   
    ## Subplot_TreatmentBetween_Sod:SeasonMarch_2025   104.000002   1.109  0.26982   
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##                (Intr) Sb_TB_S SM_2024 SO_202 SM_2025 S_TB_S:SM_2024 S_TB_S:SO
    ## Sbplt_TrB_S    -0.696                                                        
    ## SsnMrc_2024    -0.490  0.352                                                 
    ## SsnOct_2024    -0.490  0.352   0.500                                         
    ## SsnMrc_2025    -0.490  0.352   0.500   0.500                                 
    ## S_TB_S:SM_2024  0.346 -0.498  -0.707  -0.354 -0.354                          
    ## S_TB_S:SO_2     0.346 -0.498  -0.354  -0.707 -0.354   0.500                  
    ## S_TB_S:SM_2025  0.346 -0.498  -0.354  -0.354 -0.707   0.500          0.500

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
    ##  December_2023 - March_2024    -0.2250 0.0463 104  -4.862  <.0001
    ##  December_2023 - October_2024  -0.0546 0.0463 104  -1.179  0.6417
    ##  December_2023 - March_2025    -0.0219 0.0463 104  -0.474  0.9646
    ##  March_2024 - October_2024      0.1705 0.0463 104   3.683  0.0021
    ##  March_2024 - March_2025        0.2031 0.0463 104   4.387  0.0002
    ##  October_2024 - March_2025      0.0326 0.0463 104   0.704  0.8951
    ## 
    ## Results are averaged over the levels of: Subplot_Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## P value adjustment: tukey method for comparing a family of 4 estimates

``` r
cld(emm_season, Letters = letters)
```

    ##  Season        emmean    SE   df lower.CL upper.CL .group
    ##  December_2023  0.133 0.048 9.33   0.0246    0.241  a    
    ##  March_2025     0.155 0.048 9.33   0.0466    0.263  a    
    ##  October_2024   0.187 0.048 9.33   0.0792    0.295  a    
    ##  March_2024     0.358 0.048 9.33   0.2497    0.466   b   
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

    ##  contrast                                                     estimate     SE
    ##  Between_Control December_2023 - Between_Sod December_2023    -0.06023 0.0929
    ##  Between_Control December_2023 - Between_Control March_2024   -0.19762 0.0655
    ##  Between_Control December_2023 - Between_Sod March_2024       -0.31271 0.0929
    ##  Between_Control December_2023 - Between_Control October_2024 -0.00635 0.0655
    ##  Between_Control December_2023 - Between_Sod October_2024     -0.16299 0.0929
    ##  Between_Control December_2023 - Between_Control March_2025    0.02941 0.0655
    ##  Between_Control December_2023 - Between_Sod March_2025       -0.13353 0.0929
    ##  Between_Sod December_2023 - Between_Control March_2024       -0.13739 0.0929
    ##  Between_Sod December_2023 - Between_Sod March_2024           -0.25248 0.0655
    ##  Between_Sod December_2023 - Between_Control October_2024      0.05388 0.0929
    ##  Between_Sod December_2023 - Between_Sod October_2024         -0.10276 0.0655
    ##  Between_Sod December_2023 - Between_Control March_2025        0.08964 0.0929
    ##  Between_Sod December_2023 - Between_Sod March_2025           -0.07330 0.0655
    ##  Between_Control March_2024 - Between_Sod March_2024          -0.11509 0.0929
    ##  Between_Control March_2024 - Between_Control October_2024     0.19127 0.0655
    ##  Between_Control March_2024 - Between_Sod October_2024         0.03463 0.0929
    ##  Between_Control March_2024 - Between_Control March_2025       0.22703 0.0655
    ##  Between_Control March_2024 - Between_Sod March_2025           0.06409 0.0929
    ##  Between_Sod March_2024 - Between_Control October_2024         0.30636 0.0929
    ##  Between_Sod March_2024 - Between_Sod October_2024             0.14972 0.0655
    ##  Between_Sod March_2024 - Between_Control March_2025           0.34212 0.0929
    ##  Between_Sod March_2024 - Between_Sod March_2025               0.17918 0.0655
    ##  Between_Control October_2024 - Between_Sod October_2024      -0.15664 0.0929
    ##  Between_Control October_2024 - Between_Control March_2025     0.03576 0.0655
    ##  Between_Control October_2024 - Between_Sod March_2025        -0.12718 0.0929
    ##  Between_Sod October_2024 - Between_Control March_2025         0.19240 0.0929
    ##  Between_Sod October_2024 - Between_Sod March_2025             0.02946 0.0655
    ##  Between_Control March_2025 - Between_Sod March_2025          -0.16294 0.0929
    ##   df t.ratio p.value
    ##   10  -0.648  0.9968
    ##  104  -3.019  0.0611
    ##   10  -3.365  0.0880
    ##  104  -0.097  1.0000
    ##   10  -1.754  0.6589
    ##  104   0.449  0.9998
    ##   10  -1.437  0.8223
    ##   10  -1.478  0.8029
    ##  104  -3.857  0.0048
    ##   10   0.580  0.9984
    ##  104  -1.570  0.7671
    ##   10   0.965  0.9701
    ##  104  -1.120  0.9511
    ##   10  -1.238  0.9021
    ##  104   2.922  0.0786
    ##   10   0.373  0.9999
    ##  104   3.468  0.0168
    ##   10   0.690  0.9954
    ##   10   3.297  0.0972
    ##  104   2.287  0.3108
    ##   10   3.682  0.0553
    ##  104   2.737  0.1233
    ##   10  -1.686  0.6963
    ##  104   0.546  0.9994
    ##   10  -1.369  0.8524
    ##   10   2.070  0.4872
    ##  104   0.450  0.9998
    ##   10  -1.753  0.6592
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

    ##  contrast                                                     estimate     SE
    ##  Between_Control December_2023 - Between_Sod December_2023    -0.06023 0.0929
    ##  Between_Control December_2023 - Between_Control March_2024   -0.19762 0.0655
    ##  Between_Control December_2023 - Between_Sod March_2024       -0.31271 0.0929
    ##  Between_Control December_2023 - Between_Control October_2024 -0.00635 0.0655
    ##  Between_Control December_2023 - Between_Sod October_2024     -0.16299 0.0929
    ##  Between_Control December_2023 - Between_Control March_2025    0.02941 0.0655
    ##  Between_Control December_2023 - Between_Sod March_2025       -0.13353 0.0929
    ##  Between_Sod December_2023 - Between_Control March_2024       -0.13739 0.0929
    ##  Between_Sod December_2023 - Between_Sod March_2024           -0.25248 0.0655
    ##  Between_Sod December_2023 - Between_Control October_2024      0.05388 0.0929
    ##  Between_Sod December_2023 - Between_Sod October_2024         -0.10276 0.0655
    ##  Between_Sod December_2023 - Between_Control March_2025        0.08964 0.0929
    ##  Between_Sod December_2023 - Between_Sod March_2025           -0.07330 0.0655
    ##  Between_Control March_2024 - Between_Sod March_2024          -0.11509 0.0929
    ##  Between_Control March_2024 - Between_Control October_2024     0.19127 0.0655
    ##  Between_Control March_2024 - Between_Sod October_2024         0.03463 0.0929
    ##  Between_Control March_2024 - Between_Control March_2025       0.22703 0.0655
    ##  Between_Control March_2024 - Between_Sod March_2025           0.06409 0.0929
    ##  Between_Sod March_2024 - Between_Control October_2024         0.30636 0.0929
    ##  Between_Sod March_2024 - Between_Sod October_2024             0.14972 0.0655
    ##  Between_Sod March_2024 - Between_Control March_2025           0.34212 0.0929
    ##  Between_Sod March_2024 - Between_Sod March_2025               0.17918 0.0655
    ##  Between_Control October_2024 - Between_Sod October_2024      -0.15664 0.0929
    ##  Between_Control October_2024 - Between_Control March_2025     0.03576 0.0655
    ##  Between_Control October_2024 - Between_Sod March_2025        -0.12718 0.0929
    ##  Between_Sod October_2024 - Between_Control March_2025         0.19240 0.0929
    ##  Between_Sod October_2024 - Between_Sod March_2025             0.02946 0.0655
    ##  Between_Control March_2025 - Between_Sod March_2025          -0.16294 0.0929
    ##   df t.ratio p.value
    ##   10  -0.648  0.9968
    ##  104  -3.019  0.0611
    ##   10  -3.365  0.0880
    ##  104  -0.097  1.0000
    ##   10  -1.754  0.6589
    ##  104   0.449  0.9998
    ##   10  -1.437  0.8223
    ##   10  -1.478  0.8029
    ##  104  -3.857  0.0048
    ##   10   0.580  0.9984
    ##  104  -1.570  0.7671
    ##   10   0.965  0.9701
    ##  104  -1.120  0.9511
    ##   10  -1.238  0.9021
    ##  104   2.922  0.0786
    ##   10   0.373  0.9999
    ##  104   3.468  0.0168
    ##   10   0.690  0.9954
    ##   10   3.297  0.0972
    ##  104   2.287  0.3108
    ##   10   3.682  0.0553
    ##  104   2.737  0.1233
    ##   10  -1.686  0.6963
    ##  104   0.546  0.9994
    ##   10  -1.369  0.8524
    ##   10   2.070  0.4872
    ##  104   0.450  0.9998
    ##   10  -1.753  0.6592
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

    ## `summarise()` has grouped output by 'Subplot_Treatment'. You can override using
    ## the `.groups` argument.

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
