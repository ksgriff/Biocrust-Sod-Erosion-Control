Torvane_Analysis
================
Helen Rowe
2026-04-05

## 00.a Data Uploads

``` r
## Raw data file (just frame data, need to recalculate metrics)
torvane_penetrometer <- read.csv("01_DATA_FILES/torvane_penetrometer.csv")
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
library(multcompView)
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
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ forcats   1.0.0     ✔ stringr   1.6.0
    ## ✔ lubridate 1.9.3     ✔ tibble    3.3.0
    ## ✔ purrr     1.2.0     ✔ tidyr     1.3.1

    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ tidyr::expand() masks Matrix::expand()
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ✖ tidyr::pack()   masks Matrix::pack()
    ## ✖ MASS::select()  masks dplyr::select()
    ## ✖ tidyr::unpack() masks Matrix::unpack()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(lubridate)
```

# 01. Analysis Overview

All analysis prepared by Helen Rowe & Darren Olney.

Final graphs prepared by Keven Griffen.

# 02. Data Cleaning and Prep

``` r
summary(torvane_penetrometer)
```

    ##      Date               Block        Plot       Treatment            Subplot 
    ##  Length:120         Min.   :1   Min.   : 1.0   Length:120         Min.   :2  
    ##  Class :character   1st Qu.:2   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median :3   Median : 5.5   Mode  :character   Median :4  
    ##                     Mean   :3   Mean   : 5.5                      Mean   :4  
    ##                     3rd Qu.:4   3rd Qu.: 8.0                      3rd Qu.:6  
    ##                     Max.   :5   Max.   :10.0                      Max.   :6  
    ##    Torvane_kg     Penetrometer_kg  ALTPenetrometer ALT2Penetrometer
    ##  Min.   : 0.000   Min.   : 0.000   Min.   :0.000   Min.   : 0.000  
    ##  1st Qu.: 1.212   1st Qu.: 2.000   1st Qu.:2.000   1st Qu.: 2.000  
    ##  Median : 3.250   Median : 3.000   Median :3.000   Median : 3.000  
    ##  Mean   : 3.745   Mean   : 8.335   Mean   :2.939   Mean   : 3.272  
    ##  3rd Qu.: 4.750   3rd Qu.: 4.000   3rd Qu.:4.000   3rd Qu.: 4.000  
    ##  Max.   :16.000   Max.   :75.000   Max.   :5.000   Max.   :11.500

``` r
na.omit(torvane_penetrometer)
```

    ##           Date Block Plot Treatment Subplot Torvane_kg Penetrometer_kg
    ## 1   12/17/2023     1    1   Treated       2       1.00            2.50
    ## 2   12/17/2023     1    1   Treated       4       0.00            4.10
    ## 3   12/17/2023     1    1   Treated       6       0.50            3.70
    ## 4   12/17/2023     1    2   Control       2       0.50            0.00
    ## 5   12/17/2023     1    2   Control       4       1.00           75.00
    ## 6   12/17/2023     1    2   Control       6       1.10           75.00
    ## 7   12/17/2023     2    3   Control       2       2.50            0.50
    ## 8   12/17/2023     2    3   Control       4       0.50            4.05
    ## 9   12/17/2023     2    3   Control       6       0.50            1.50
    ## 10  12/17/2023     2    4   Treated       2       0.00           75.00
    ## 11  12/17/2023     2    4   Treated       4       0.70           75.00
    ## 12  12/17/2023     2    4   Treated       6       0.70            3.80
    ## 13  12/17/2023     3    5   Treated       2       1.40            3.25
    ## 14  12/17/2023     3    5   Treated       4       0.50            3.75
    ## 15  12/17/2023     3    5   Treated       6       0.00            4.25
    ## 16  12/17/2023     3    6   Control       2       1.00            1.50
    ## 17  12/17/2023     3    6   Control       4       1.40            0.60
    ## 18  12/17/2023     3    6   Control       6       0.50            1.40
    ## 19  12/17/2023     4    7   Treated       2       4.00            4.70
    ## 20  12/17/2023     4    7   Treated       4       1.25           75.00
    ## 21  12/17/2023     4    7   Treated       6       1.00           75.00
    ## 22  12/17/2023     4    8   Control       2       0.50           75.00
    ## 23  12/17/2023     4    8   Control       4       1.00            2.65
    ## 24  12/17/2023     4    8   Control       6       1.00           75.00
    ## 25  12/17/2023     5    9   Treated       2       1.00            2.20
    ## 26  12/17/2023     5    9   Treated       4       3.00            4.20
    ## 27  12/17/2023     5    9   Treated       6       0.50           75.00
    ## 28  12/17/2023     5   10   Control       2       0.50            4.05
    ## 29  12/17/2023     5   10   Control       4       0.25            1.75
    ## 30  12/17/2023     5   10   Control       6       0.50            4.50
    ## 31    2/1/2025     1    1   Treated       2       5.50            2.50
    ## 32    2/1/2025     1    1   Treated       2       3.00            2.00
    ## 33    2/1/2025     1    1   Treated       2       3.00            1.50
    ## 34    2/1/2025     1    1   Treated       4       2.00            1.50
    ## 35    2/1/2025     1    1   Treated       4       3.25            3.00
    ## 36    2/1/2025     1    1   Treated       4       4.75            1.00
    ## 37    2/1/2025     1    1   Treated       6       3.50            3.50
    ## 38    2/1/2025     1    1   Treated       6       3.50            4.00
    ## 39    2/1/2025     1    1   Treated       6       3.50            0.50
    ## 40    2/1/2025     1    2   Control       2       3.00            2.50
    ## 41    2/1/2025     1    2   Control       2       8.50            3.50
    ## 42    2/1/2025     1    2   Control       2       4.25            3.00
    ## 43    2/1/2025     1    2   Control       4       4.25            2.50
    ## 44    2/1/2025     1    2   Control       4       3.00            2.50
    ## 45    2/1/2025     1    2   Control       4       3.00            2.50
    ## 46    2/1/2025     1    2   Control       6       4.50            2.50
    ## 47    2/1/2025     1    2   Control       6       3.00            1.50
    ## 48    2/1/2025     1    2   Control       6       4.35            1.50
    ## 49    2/1/2025     2    3   Control       2       0.00            1.50
    ## 50    2/1/2025     2    3   Control       2       0.00            1.00
    ## 51    2/1/2025     2    3   Control       2       2.00            1.00
    ## 52    2/1/2025     2    3   Control       4       1.00            3.00
    ## 53    2/1/2025     2    3   Control       4       3.00           11.50
    ## 54    2/1/2025     2    3   Control       4       6.50            1.50
    ## 55    2/1/2025     2    3   Control       6       1.25            4.00
    ## 56    2/1/2025     2    3   Control       6       1.00            3.00
    ## 57    2/1/2025     2    3   Control       6       2.50            3.00
    ## 58    2/1/2025     2    4   Treated       2       2.50            3.00
    ## 59    2/1/2025     2    4   Treated       2       6.50            4.00
    ## 60    2/1/2025     2    4   Treated       2       4.50            5.50
    ## 61    2/1/2025     2    4   Treated       4       3.50            0.50
    ## 62    2/1/2025     2    4   Treated       4       6.00            2.00
    ## 63    2/1/2025     2    4   Treated       4       2.50            1.00
    ## 64    2/1/2025     2    4   Treated       6       6.00            3.00
    ## 65    2/1/2025     2    4   Treated       6       6.00            4.00
    ## 66    2/1/2025     2    4   Treated       6       6.00            2.00
    ## 67    2/1/2025     3    5   Treated       2       3.50            3.00
    ## 68    2/1/2025     3    5   Treated       2       4.75            1.50
    ## 69    2/1/2025     3    5   Treated       2       3.25            1.00
    ## 70    2/1/2025     3    5   Treated       4       4.75            2.00
    ## 71    2/1/2025     3    5   Treated       4       4.00            2.50
    ## 72    2/1/2025     3    5   Treated       4       3.00            3.00
    ## 73    2/1/2025     3    5   Treated       6       5.00            2.00
    ## 74    2/1/2025     3    5   Treated       6       4.50            2.50
    ## 75    2/1/2025     3    5   Treated       6       6.00            2.00
    ## 76    2/1/2025     3    6   Control       2       2.50            1.00
    ## 77    2/1/2025     3    6   Control       2       2.00            1.00
    ## 78    2/1/2025     3    6   Control       2       2.00            1.00
    ## 79    2/1/2025     3    6   Control       4       1.75            2.00
    ## 80    2/1/2025     3    6   Control       4       1.75            1.00
    ## 81    2/1/2025     3    6   Control       4       1.75            1.50
    ## 82    2/1/2025     3    6   Control       6       1.00            2.50
    ## 83    2/1/2025     3    6   Control       6       1.00            3.00
    ## 84    2/1/2025     3    6   Control       6       3.00            2.00
    ## 85    2/1/2025     4    7   Treated       2       4.75            7.00
    ## 86    2/1/2025     4    7   Treated       2       6.50            2.50
    ## 87    2/1/2025     4    7   Treated       2       7.90            4.00
    ## 88    2/1/2025     4    7   Treated       4       9.50            3.50
    ## 89    2/1/2025     4    7   Treated       4       6.80            3.00
    ## 90    2/1/2025     4    7   Treated       4       6.25            3.50
    ## 91    2/1/2025     4    7   Treated       6       4.00            4.50
    ## 92    2/1/2025     4    7   Treated       6      10.00            5.50
    ## 93    2/1/2025     4    7   Treated       6      10.00            5.50
    ## 94    2/1/2025     4    8   Control       2      11.20            5.00
    ## 95    2/1/2025     4    8   Control       2       3.50            2.50
    ## 96    2/1/2025     4    8   Control       2      11.00            3.75
    ## 97    2/1/2025     4    8   Control       4      16.00            2.00
    ## 98    2/1/2025     4    8   Control       4      11.00            3.50
    ## 99    2/1/2025     4    8   Control       4       4.60            3.50
    ## 100   2/1/2025     4    8   Control       6       2.75            7.50
    ## 101   2/1/2025     4    8   Control       6       9.00            8.00
    ## 102   2/1/2025     4    8   Control       6       8.50            2.50
    ## 103   2/1/2025     5    9   Treated       2       3.75            4.50
    ## 104   2/1/2025     5    9   Treated       2       3.00            3.50
    ## 105   2/1/2025     5    9   Treated       2       3.00            3.50
    ## 106   2/1/2025     5    9   Treated       4       4.90            3.00
    ## 107   2/1/2025     5    9   Treated       4       3.75            3.50
    ## 108   2/1/2025     5    9   Treated       4       4.20            2.00
    ## 109   2/1/2025     5    9   Treated       6       5.20            2.00
    ## 110   2/1/2025     5    9   Treated       6       7.50            2.50
    ## 111   2/1/2025     5    9   Treated       6       3.60            6.50
    ## 112   2/1/2025     5   10   Control       2      16.00            2.00
    ## 113   2/1/2025     5   10   Control       2       3.60            3.00
    ## 114   2/1/2025     5   10   Control       2       7.00            3.50
    ## 115   2/1/2025     5   10   Control       4       4.60            5.50
    ## 116   2/1/2025     5   10   Control       4       4.70            1.50
    ## 117   2/1/2025     5   10   Control       4       3.60            2.00
    ## 118   2/1/2025     5   10   Control       6       4.50            3.00
    ## 119   2/1/2025     5   10   Control       6       3.30            4.50
    ## 120   2/1/2025     5   10   Control       6       5.60            2.50
    ##     ALTPenetrometer ALT2Penetrometer
    ## 1              2.50             2.50
    ## 2              4.10             4.10
    ## 3              3.70             3.70
    ## 4              0.00             0.00
    ## 5              5.00             7.50
    ## 6              5.00             7.50
    ## 7              0.50             0.50
    ## 8              4.05             4.05
    ## 9              1.50             1.50
    ## 10             5.00             7.50
    ## 11             5.00             7.50
    ## 12             3.80             3.80
    ## 13             3.25             3.25
    ## 14             3.75             3.75
    ## 15             4.25             4.25
    ## 16             1.50             1.50
    ## 17             0.60             0.60
    ## 18             1.40             1.40
    ## 19             4.70             4.70
    ## 20             5.00             7.50
    ## 21             5.00             7.50
    ## 22             5.00             7.50
    ## 23             2.65             2.65
    ## 24             5.00             7.50
    ## 25             2.20             2.20
    ## 26             4.20             4.20
    ## 27             5.00             7.50
    ## 28             4.05             4.05
    ## 29             1.75             1.75
    ## 30             4.50             4.50
    ## 31             2.50             2.50
    ## 32             2.00             2.00
    ## 33             1.50             1.50
    ## 34             1.50             1.50
    ## 35             3.00             3.00
    ## 36             1.00             1.00
    ## 37             3.50             3.50
    ## 38             4.00             4.00
    ## 39             0.50             0.50
    ## 40             2.50             2.50
    ## 41             3.50             3.50
    ## 42             3.00             3.00
    ## 43             2.50             2.50
    ## 44             2.50             2.50
    ## 45             2.50             2.50
    ## 46             2.50             2.50
    ## 47             1.50             1.50
    ## 48             1.50             1.50
    ## 49             1.50             1.50
    ## 50             1.00             1.00
    ## 51             1.00             1.00
    ## 52             3.00             3.00
    ## 53             5.00            11.50
    ## 54             1.50             1.50
    ## 55             4.00             4.00
    ## 56             3.00             3.00
    ## 57             3.00             3.00
    ## 58             3.00             3.00
    ## 59             4.00             4.00
    ## 60             5.00             5.50
    ## 61             0.50             0.50
    ## 62             2.00             2.00
    ## 63             1.00             1.00
    ## 64             3.00             3.00
    ## 65             4.00             4.00
    ## 66             2.00             2.00
    ## 67             3.00             3.00
    ## 68             1.50             1.50
    ## 69             1.00             1.00
    ## 70             2.00             2.00
    ## 71             2.50             2.50
    ## 72             3.00             3.00
    ## 73             2.00             2.00
    ## 74             2.50             2.50
    ## 75             2.00             2.00
    ## 76             1.00             1.00
    ## 77             1.00             1.00
    ## 78             1.00             1.00
    ## 79             2.00             2.00
    ## 80             1.00             1.00
    ## 81             1.50             1.50
    ## 82             2.50             2.50
    ## 83             3.00             3.00
    ## 84             2.00             2.00
    ## 85             5.00             7.00
    ## 86             2.50             2.50
    ## 87             4.00             4.00
    ## 88             3.50             3.50
    ## 89             3.00             3.00
    ## 90             3.50             3.50
    ## 91             4.50             4.50
    ## 92             5.00             5.50
    ## 93             5.00             5.50
    ## 94             5.00             5.00
    ## 95             2.50             2.50
    ## 96             3.75             3.75
    ## 97             2.00             2.00
    ## 98             3.50             3.50
    ## 99             3.50             3.50
    ## 100            5.00             7.50
    ## 101            5.00             8.00
    ## 102            2.50             2.50
    ## 103            4.50             4.50
    ## 104            3.50             3.50
    ## 105            3.50             3.50
    ## 106            3.00             3.00
    ## 107            3.50             3.50
    ## 108            2.00             2.00
    ## 109            2.00             2.00
    ## 110            2.50             2.50
    ## 111            5.00             6.50
    ## 112            2.00             2.00
    ## 113            3.00             3.00
    ## 114            3.50             3.50
    ## 115            5.00             5.50
    ## 116            1.50             1.50
    ## 117            2.00             2.00
    ## 118            3.00             3.00
    ## 119            4.50             4.50
    ## 120            2.50             2.50

``` r
torvane_penetrometer <-within(torvane_penetrometer, {
  
  plot<-factor(Plot) 
  subplot<-factor(Subplot) 
  treatment<-factor(Treatment) 
  block<-factor(Block)
  date<-factor(Date)})


summary(torvane_penetrometer)
```

    ##      Date               Block        Plot       Treatment            Subplot 
    ##  Length:120         Min.   :1   Min.   : 1.0   Length:120         Min.   :2  
    ##  Class :character   1st Qu.:2   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median :3   Median : 5.5   Mode  :character   Median :4  
    ##                     Mean   :3   Mean   : 5.5                      Mean   :4  
    ##                     3rd Qu.:4   3rd Qu.: 8.0                      3rd Qu.:6  
    ##                     Max.   :5   Max.   :10.0                      Max.   :6  
    ##                                                                              
    ##    Torvane_kg     Penetrometer_kg  ALTPenetrometer ALT2Penetrometer
    ##  Min.   : 0.000   Min.   : 0.000   Min.   :0.000   Min.   : 0.000  
    ##  1st Qu.: 1.212   1st Qu.: 2.000   1st Qu.:2.000   1st Qu.: 2.000  
    ##  Median : 3.250   Median : 3.000   Median :3.000   Median : 3.000  
    ##  Mean   : 3.745   Mean   : 8.335   Mean   :2.939   Mean   : 3.272  
    ##  3rd Qu.: 4.750   3rd Qu.: 4.000   3rd Qu.:4.000   3rd Qu.: 4.000  
    ##  Max.   :16.000   Max.   :75.000   Max.   :5.000   Max.   :11.500  
    ##                                                                    
    ##          date    block    treatment  subplot      plot   
    ##  12/17/2023:30   1:24   Control:60   2:40    1      :12  
    ##  2/1/2025  :90   2:24   Treated:60   4:40    2      :12  
    ##                  3:24                6:40    3      :12  
    ##                  4:24                        4      :12  
    ##                  5:24                        5      :12  
    ##                                              6      :12  
    ##                                              (Other):48

``` r
#check the structure of the dataset
str(torvane_penetrometer)
```

    ## 'data.frame':    120 obs. of  14 variables:
    ##  $ Date            : chr  "12/17/2023" "12/17/2023" "12/17/2023" "12/17/2023" ...
    ##  $ Block           : int  1 1 1 1 1 1 2 2 2 2 ...
    ##  $ Plot            : int  1 1 1 2 2 2 3 3 3 4 ...
    ##  $ Treatment       : chr  "Treated" "Treated" "Treated" "Control" ...
    ##  $ Subplot         : int  2 4 6 2 4 6 2 4 6 2 ...
    ##  $ Torvane_kg      : num  1 0 0.5 0.5 1 1.1 2.5 0.5 0.5 0 ...
    ##  $ Penetrometer_kg : num  2.5 4.1 3.7 0 75 75 0.5 4.05 1.5 75 ...
    ##  $ ALTPenetrometer : num  2.5 4.1 3.7 0 5 5 0.5 4.05 1.5 5 ...
    ##  $ ALT2Penetrometer: num  2.5 4.1 3.7 0 7.5 7.5 0.5 4.05 1.5 7.5 ...
    ##  $ date            : Factor w/ 2 levels "12/17/2023","2/1/2025": 1 1 1 1 1 1 1 1 1 1 ...
    ##  $ block           : Factor w/ 5 levels "1","2","3","4",..: 1 1 1 1 1 1 2 2 2 2 ...
    ##  $ treatment       : Factor w/ 2 levels "Control","Treated": 2 2 2 1 1 1 1 1 1 2 ...
    ##  $ subplot         : Factor w/ 3 levels "2","4","6": 1 2 3 1 2 3 1 2 3 1 ...
    ##  $ plot            : Factor w/ 10 levels "1","2","3","4",..: 1 1 1 2 2 2 3 3 3 4 ...

# 03. Mixed Models & Analysis

``` r
m1Tor <- lmer(Torvane_kg ~ date * treatment +(1|block/subplot), data=torvane_penetrometer)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m1Tor)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF DenDF F value   Pr(>F)    
    ## date           314.067 314.067     1   112 60.5694 3.83e-12 ***
    ## treatment        1.729   1.729     1   112  0.3335   0.5648    
    ## date:treatment   0.185   0.185     1   112  0.0356   0.8507    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m1Tor) #not great "<" shape with outliers
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-1.png)<!-- -->

``` r
m2SQTor <- lmer(sqrt(Torvane_kg) ~ date * treatment +(1|block/subplot), data=torvane_penetrometer)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m2SQTor)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF DenDF  F value Pr(>F)    
    ## date           31.5034 31.5034     1   112 107.3121 <2e-16 ***
    ## treatment       0.2176  0.2176     1   112   0.7413 0.3911    
    ## date:treatment  0.3649  0.3649     1   112   1.2429 0.2673    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m2SQTor)#looks good.still has a couple of outliers
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-2.png)<!-- -->

``` r
m3rankTor <- lmer(rank(Torvane_kg) ~ date * treatment +(1|block/subplot), data=torvane_penetrometer)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m3rankTor)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                Sum Sq Mean Sq NumDF DenDF  F value  Pr(>F)    
    ## date            61989   61989     1   112 125.9599 < 2e-16 ***
    ## treatment        1965    1965     1   112   3.9921 0.04814 *  
    ## date:treatment    742     742     1   112   1.5087 0.22192    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m3rankTor) #tried for funsies, but not as good
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-3.png)<!-- -->

``` r
#### see analysis without outliers greater than 10 ####
torvane_penetrometerno_outliers <- torvane_penetrometer %>%
  filter(Torvane_kg <= 10)

m1TorNO <- lmer(Torvane_kg ~ date * treatment +(1|block/subplot), data=torvane_penetrometerno_outliers)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m1TorNO)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF  DenDF F value    Pr(>F)    
    ## date           238.205 238.205     1 106.97 90.6954 6.138e-16 ***
    ## treatment       11.828  11.828     1 106.97  4.5035   0.03613 *  
    ## date:treatment   6.561   6.561     1 106.97  2.4980   0.11695    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m1TorNO) # something of a "<" shape
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-4.png)<!-- -->

``` r
m2SQTorNO <- lmer(sqrt(Torvane_kg) ~ date * treatment +(1|block/subplot), data=torvane_penetrometerno_outliers)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m2SQTorNO)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                 Sum Sq Mean Sq NumDF  DenDF  F value  Pr(>F)    
    ## date           26.7563 26.7563     1 106.98 121.7740 < 2e-16 ***
    ## treatment       0.7301  0.7301     1 106.98   3.3229 0.07112 .  
    ## date:treatment  0.9817  0.9817     1 106.98   4.4681 0.03686 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
plot(m2SQTorNO)#looks good!!
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-5.png)<!-- -->

``` r
##QQ plot

# Extract the residuals and create the QQ plot
qqnorm(resid(m2SQTorNO), main = "Q-Q Plot of ResidualsSQRT")

# Add a reference line to the plot to visually check for normality
qqline(resid(m2SQTorNO)) 
```

![](Torvane_Analysis_files/figure-gfm/model%20fitting-6.png)<!-- -->

Want to go ahead and graph both with and without outliers.

# 04. Prelim Plots and Post-hoc Analyses

First up: plots for regular data, outliers retained, comparisons based
on sqrt model(m2SQTor)

``` r
#rename treatments

torvane_penetrometer <- torvane_penetrometer %>%
  mutate(
    treatment = dplyr::recode(
      treatment,
      Treated = "Sod",
      Control = "No sod"
    )
  )

summary(torvane_penetrometer)
```

    ##      Date               Block        Plot       Treatment            Subplot 
    ##  Length:120         Min.   :1   Min.   : 1.0   Length:120         Min.   :2  
    ##  Class :character   1st Qu.:2   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median :3   Median : 5.5   Mode  :character   Median :4  
    ##                     Mean   :3   Mean   : 5.5                      Mean   :4  
    ##                     3rd Qu.:4   3rd Qu.: 8.0                      3rd Qu.:6  
    ##                     Max.   :5   Max.   :10.0                      Max.   :6  
    ##                                                                              
    ##    Torvane_kg     Penetrometer_kg  ALTPenetrometer ALT2Penetrometer
    ##  Min.   : 0.000   Min.   : 0.000   Min.   :0.000   Min.   : 0.000  
    ##  1st Qu.: 1.212   1st Qu.: 2.000   1st Qu.:2.000   1st Qu.: 2.000  
    ##  Median : 3.250   Median : 3.000   Median :3.000   Median : 3.000  
    ##  Mean   : 3.745   Mean   : 8.335   Mean   :2.939   Mean   : 3.272  
    ##  3rd Qu.: 4.750   3rd Qu.: 4.000   3rd Qu.:4.000   3rd Qu.: 4.000  
    ##  Max.   :16.000   Max.   :75.000   Max.   :5.000   Max.   :11.500  
    ##                                                                    
    ##          date    block   treatment  subplot      plot   
    ##  12/17/2023:30   1:24   No sod:60   2:40    1      :12  
    ##  2/1/2025  :90   2:24   Sod   :60   4:40    2      :12  
    ##                  3:24               6:40    3      :12  
    ##                  4:24                       4      :12  
    ##                  5:24                       5      :12  
    ##                                             6      :12  
    ##                                             (Other):48

``` r
#box plot
treatment_year_boxplot <- ggplot(data = torvane_penetrometer, aes(x = treatment, y = Torvane_kg, fill = treatment)) +
  geom_boxplot() +
  facet_grid(~date)+
  labs(
    x = "Treatment",
    y = "Torvane (kg/cm2)"
  )+
  
  theme_light() +
  theme(legend.position = "none")

treatment_year_boxplot
```

![](Torvane_Analysis_files/figure-gfm/early%20plots%20outliers%20retained-1.png)<!-- -->

Now try without outliers.

``` r
#box plot
treatment_year_boxplot <- ggplot(data = torvane_penetrometerno_outliers, aes(x = treatment, y = Torvane_kg, fill = treatment)) +
  geom_boxplot() +
  facet_grid(~date)+
  labs(
    x = "Treatment",
    y = "Torvane (kg/cm2)"
  )+
  
  theme_light() +
  theme(legend.position = "none")

treatment_year_boxplot
```

![](Torvane_Analysis_files/figure-gfm/prelim%20plots%20outliers%20removed-1.png)<!-- -->

``` r
#### Get post-hoc tukey test values ####

emm_letters <- emmeans(m2SQTorNO, ~ treatment | date)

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
## create y postions for letters
letter_positions <- torvane_penetrometerno_outliers %>%
  group_by(date, treatment) %>%
  summarise(
    y_pos = max(Torvane_kg, na.rm = TRUE) + 0.2,
    .groups = "drop"
  )

##join positions to letters

letters_plot <- letters_df %>%
  left_join(letter_positions, by = c("date", "treatment"))

##add letters to figure
treatment_year_boxplot +
  geom_text(
    data = letters_plot,
    aes(
      x = treatment,
      y = y_pos,
      label = .group
    ),
    inherit.aes = FALSE,
    size = 5
  )
```

![](Torvane_Analysis_files/figure-gfm/prelim%20plots%20outliers%20removed-2.png)<!-- -->

For the paper, we’re mainly interested in presenting the results with
the outliers removed, but we want high-quality plots of both (include
the outlier-retained plot as a supplementary fig). Letters not necessary
for the outlier-inclusive plots because treatment:date not significant
(date significant but nothing else).

# 05. Pub Plots

## 05.a Outliers Removed

``` r
ero_pal <- c(
  "No sod" = "#7b3294",
  "Sod" = "#008837"
)

#### Recode treatments in no_outlier data

torvane_penetrometerno_outliers <- torvane_penetrometerno_outliers %>%
  mutate(
    treatment = dplyr::recode(
      treatment,
      Treated = "Sod",
      Control = "No sod"
    )
  )

#### Calculate mean and SE for each Season and Treatment combo ####

## Create new column for Date as month. year 

torvane_penetrometerno_outliers <- torvane_penetrometerno_outliers %>%
  mutate(
    Date_leg = case_when(
      Date == "12/17/2023" ~ "Dec. 2023",
      Date == "2/1/2025" ~ "Feb. 2025")) %>%
  mutate(Date_leg = as.factor(Date_leg))

tor.no_sum <- torvane_penetrometerno_outliers %>%
  group_by(Date_leg, treatment) %>%
  summarise(
    mean = mean(Torvane_kg, na.rm = TRUE),
    SD   = sd(Torvane_kg, na.rm = TRUE),
    n    = n(),
    SE   = SD / sqrt(n),
    .groups = "drop"
  )

tor.no_sum <- tor.no_sum %>%
  mutate(ymin = mean-SE,
         ymax = mean+SE) 

## Prep for the join  

letters_df <- letters_df %>%
  mutate(
    treatment = dplyr::recode(
      treatment,
      Treated = "Sod",
      Control = "No sod"
    )
  ) %>%
  mutate(
    Date_leg = case_when(
      date == "12/17/2023" ~ "Dec. 2023",
      date == "2/1/2025" ~ "Feb. 2025")) %>%
  mutate(Date_leg = as.factor(Date_leg)) %>%
  dplyr::select(-date)

## do the join 
tor.no_sum <- tor.no_sum %>%
  left_join(
    letters_df %>% 
      dplyr::select(treatment, Date_leg, .group),
    by = c("treatment", "Date_leg")
  )
```

Now plot

``` r
tor.no_plot <- ggplot() +
  ylim(0, 10) +
  geom_jitter(data = torvane_penetrometerno_outliers,
              aes(x = treatment, y = Torvane_kg, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = tor.no_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tor.no_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = tor.no_sum,
          inherit.aes = FALSE,
          x = tor.no_sum$treatment,
          y = tor.no_sum$ymax,
          label = tor.no_sum$.group,
          vjust = -0.6,
          size = 6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  ylab("Torvane Resistance (kg/cm2)") +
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

tor.no_plot
```

![](Torvane_Analysis_files/figure-gfm/pub%20plot%20no%20outliers-1.png)<!-- -->

``` r
#### As Violin Plot ####

tor.no_plot_violin <- ggplot() +
  ylim(0, 10) +
  geom_violin(
    data = torvane_penetrometerno_outliers,
    aes(x = treatment, y = Torvane_kg, fill = treatment),
    alpha = 0.2,
    width = 0.8,
    trim = FALSE,
    color = NA
  ) +
  geom_jitter(data = torvane_penetrometerno_outliers,
              aes(x = treatment, y = Torvane_kg, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = tor.no_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tor.no_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
 geom_text(data = tor.no_sum,
          inherit.aes = FALSE,
          x = tor.no_sum$treatment,
          y = tor.no_sum$ymax,
          label = tor.no_sum$.group,
          vjust = -0.6,
          size = 6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  scale_fill_manual(values = ero_pal) +
  ylab("Torvane Resistance (kg/cm2)") +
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

tor.no_plot_violin
```

    ## Warning: Removed 375 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Torvane_Analysis_files/figure-gfm/pub%20plot%20no%20outliers-2.png)<!-- -->

``` r
ggsave("/Users/kgriffen/Documents/GRAD_SCHOOL/Grad_School/Projects/SRP_Erosion_Resistance/FIGURES/tor_noOut.pdf", plot = tor.no_plot_violin, width = 7, height = 6)
```

    ## Warning: Removed 375 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

Now we can make similar plots, just without the letters, for the outlier
inclusive pieces.

## 05.b Outlier-Inclusive

``` r
torvane_penetrometer <- torvane_penetrometer %>%
  mutate(
    Date_leg = case_when(
      Date == "12/17/2023" ~ "Dec. 2023",
      Date == "2/1/2025" ~ "Feb. 2025")) %>%
  mutate(Date_leg = as.factor(Date_leg))

tor_sum <- torvane_penetrometer %>%
  group_by(Date_leg, treatment) %>%
  summarise(
    mean = mean(Torvane_kg, na.rm = TRUE),
    SD   = sd(Torvane_kg, na.rm = TRUE),
    n    = n(),
    SE   = SD / sqrt(n),
    .groups = "drop"
  )
```

Plot now.

``` r
tor_plot <- ggplot() +
  ylim(0, 17) +
  geom_jitter(data = torvane_penetrometer,
              aes(x = treatment, y = Torvane_kg, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = tor_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tor_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  ylab("Torvane Resistance (kg/cm2)") +
  xlab(NULL) +
  labs(
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 15)),
    legend.position = "none"
  )

tor_plot
```

![](Torvane_Analysis_files/figure-gfm/pub-plot%20with%20outliers-1.png)<!-- -->

``` r
#### Violin Plot ####

tor_plot_violin <- ggplot() +
  ylim(0, 17) +
  geom_violin(
    data = torvane_penetrometer,
    aes(x = treatment, y = Torvane_kg, fill = treatment),
    alpha = 0.2,
    width = 0.8,
    trim = FALSE,
    color = NA
  ) +
  geom_jitter(data = torvane_penetrometer,
              aes(x = treatment, y = Torvane_kg, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = tor_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = tor_sum,
                aes(x = treatment,
                    ymin = mean - SE,
                    ymax = mean + SE),
                width = 0.15,
                linewidth = 0.6) +
  facet_wrap(~ Date_leg, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  scale_fill_manual(values = ero_pal) +
  ylab("Torvane Resistance (kg/cm2)") +
  xlab(NULL) +
  labs(
    color = "Treatment") +
  theme_light() +
  theme(
    strip.background = element_rect(fill = "black"),
    strip.text = element_text(color = "white", size = 12),
    axis.text.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.text.y = element_text(size = 12, color = "black"),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 15)),
    legend.position = "none"
  )

tor_plot_violin
```

    ## Warning: Removed 235 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Torvane_Analysis_files/figure-gfm/pub-plot%20with%20outliers-2.png)<!-- -->
