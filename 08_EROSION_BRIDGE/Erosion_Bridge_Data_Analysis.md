Erosion_Bridge_Data_Analysis
================
Helen Rowe
2026-04-05

## 00.a Data Uploads

``` r
## Raw data file (just frame data, need to recalculate metrics)
ErosionBridgeDataRoweDarrenDataOnly <- read.csv("01_DATA_FILES/Erosion_Bridge_Data.csv")
```

## 00.b Load Packages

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
library(ggplot2)
library(readr)
library(dplyr)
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

# 01. Analysis Overview

All analysis prepared by Helen Rowe & Darren Olney.

Final graphs prepared by Keven Griffen.

# 02. Data Checks & Cleaning

``` r
#check the structure of the dataset
str(ErosionBridgeDataRoweDarrenDataOnly)
```

    ## 'data.frame':    140 obs. of  12 variables:
    ##  $ Plot               : chr  "1T" "1T" "1T" "1T" ...
    ##  $ Plot.              : int  1 1 1 1 1 1 1 1 1 1 ...
    ##  $ Treatment          : chr  "T" "T" "T" "T" ...
    ##  $ Block              : int  1 1 1 1 1 1 1 1 1 1 ...
    ##  $ PinNoLtoR          : int  1 2 3 4 5 6 7 8 9 10 ...
    ##  $ concat             : chr  "1T1T11" "1T1T12" "1T1T13" "1T1T14" ...
    ##  $ Dec_23             : num  24.8 27.2 26.5 25.7 25.4 25.5 23.5 24.9 26.1 27.2 ...
    ##  $ Spring24           : num  26.4 28.1 27.1 28 27 26.8 24.5 25.7 28.1 28.3 ...
    ##  $ winter25           : num  26.2 27 27.4 27.3 26.5 26.3 24.1 28 26.2 28.8 ...
    ##  $ change25minus23Rowe: num  1.4 -0.2 0.9 1.6 1.1 0.8 0.6 3.1 0.1 1.6 ...
    ##  $ change24minus23    : num  1.6 0.9 0.6 2.3 1.6 1.3 1 0.8 2 1.1 ...
    ##  $ change25minus24    : num  -0.2 -1.1 0.3 -0.7 -0.5 -0.5 -0.4 2.3 -1.9 0.5 ...

``` r
#summary statistics
summary(ErosionBridgeDataRoweDarrenDataOnly)
```

    ##      Plot               Plot.       Treatment             Block  
    ##  Length:140         Min.   : 1.0   Length:140         Min.   :1  
    ##  Class :character   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median : 5.5   Mode  :character   Median :3  
    ##                     Mean   : 5.5                      Mean   :3  
    ##                     3rd Qu.: 8.0                      3rd Qu.:4  
    ##                     Max.   :10.0                      Max.   :5  
    ##    PinNoLtoR       concat              Dec_23         Spring24    
    ##  Min.   : 1.0   Length:140         Min.   :11.10   Min.   :10.90  
    ##  1st Qu.: 4.0   Class :character   1st Qu.:20.57   1st Qu.:20.68  
    ##  Median : 7.5   Mode  :character   Median :24.00   Median :24.85  
    ##  Mean   : 7.5                      Mean   :23.89   Mean   :24.41  
    ##  3rd Qu.:11.0                      3rd Qu.:27.32   3rd Qu.:28.10  
    ##  Max.   :14.0                      Max.   :33.70   Max.   :34.60  
    ##     winter25     change25minus23Rowe change24minus23   change25minus24  
    ##  Min.   :12.50   Min.   :-2.100      Min.   :-2.9000   Min.   :-3.5000  
    ##  1st Qu.:21.50   1st Qu.:-0.200      1st Qu.: 0.1000   1st Qu.:-0.8000  
    ##  Median :24.50   Median : 0.300      Median : 0.6000   Median :-0.4000  
    ##  Mean   :24.25   Mean   : 0.355      Mean   : 0.5214   Mean   :-0.1664  
    ##  3rd Qu.:28.00   3rd Qu.: 0.800      3rd Qu.: 1.1000   3rd Qu.: 0.3250  
    ##  Max.   :32.40   Max.   : 3.200      Max.   : 3.9000   Max.   : 4.1000

``` r
na.omit(ErosionBridgeDataRoweDarrenDataOnly)
```

    ##     Plot Plot. Treatment Block PinNoLtoR    concat Dec_23 Spring24 winter25
    ## 1     1T     1         T     1         1    1T1T11  24.80     26.4     26.2
    ## 2     1T     1         T     1         2    1T1T12  27.20     28.1     27.0
    ## 3     1T     1         T     1         3    1T1T13  26.50     27.1     27.4
    ## 4     1T     1         T     1         4    1T1T14  25.70     28.0     27.3
    ## 5     1T     1         T     1         5    1T1T15  25.40     27.0     26.5
    ## 6     1T     1         T     1         6    1T1T16  25.50     26.8     26.3
    ## 7     1T     1         T     1         7    1T1T17  23.50     24.5     24.1
    ## 8     1T     1         T     1         8    1T1T18  24.90     25.7     28.0
    ## 9     1T     1         T     1         9    1T1T19  26.10     28.1     26.2
    ## 10    1T     1         T     1        10   1T1T110  27.20     28.3     28.8
    ## 11    1T     1         T     1        11   1T1T111  29.40     31.1     30.1
    ## 12    1T     1         T     1        12   1T1T112  30.50     31.1     31.0
    ## 13    1T     1         T     1        13   1T1T113  31.00     31.9     31.5
    ## 14    1T     1         T     1        14   1T1T114  29.10     29.6     28.9
    ## 15    2C     2         C     1         1    2C2C11  29.00     29.6     29.9
    ## 16    2C     2         C     1         2    2C2C12  27.20     27.1     26.5
    ## 17    2C     2         C     1         3    2C2C13  24.60     25.4     25.3
    ## 18    2C     2         C     1         4    2C2C14  24.20     24.6     23.2
    ## 19    2C     2         C     1         5    2C2C15  26.80     28.1     25.3
    ## 20    2C     2         C     1         6    2C2C16  24.20     25.3     24.5
    ## 21    2C     2         C     1         7    2C2C17  20.90     21.3     21.2
    ## 22    2C     2         C     1         8    2C2C18  22.30     21.9     22.0
    ## 23    2C     2         C     1         9    2C2C19  23.50     23.5     22.9
    ## 24    2C     2         C     1        10   2C2C110  25.00     24.8     25.0
    ## 25    2C     2         C     1        11   2C2C111  25.60     26.0     25.1
    ## 26    2C     2         C     1        12   2C2C112  25.50     25.8     25.5
    ## 27    2C     2         C     1        13   2C2C113  25.90     26.6     26.1
    ## 28    2C     2         C     1        14   2C2C114  26.30     26.7     26.1
    ## 29    3C     3         C     2         1    3C3C21  23.60     24.9     24.6
    ## 30    3C     3         C     2         2    3C3C22  21.70     23.7     24.3
    ## 31    3C     3         C     2         3    3C3C23  21.40     22.7     23.0
    ## 32    3C     3         C     2         4    3C3C24  20.00     21.5     22.1
    ## 33    3C     3         C     2         5    3C3C25  19.50     20.4     21.5
    ## 34    3C     3         C     2         6    3C3C26  19.30     19.7     21.1
    ## 35    3C     3         C     2         7    3C3C27  18.90     19.6     21.8
    ## 36    3C     3         C     2         8    3C3C28  20.80     22.0     22.7
    ## 37    3C     3         C     2         9    3C3C29  23.60     23.1     23.0
    ## 38    3C     3         C     2        10   3C3C210  24.00     24.6     23.3
    ## 39    3C     3         C     2        11   3C3C211  24.90     25.1     24.8
    ## 40    3C     3         C     2        12   3C3C212  25.00     26.0     26.0
    ## 41    3C     3         C     2        13   3C3C213  25.80     26.6     26.2
    ## 42    3C     3         C     2        14   3C3C214  25.90     27.0     26.5
    ## 43    4T     4         T     2         1    4T4T21  22.10     23.0     21.7
    ## 44    4T     4         T     2         2    4T4T22  20.60     21.3     21.5
    ## 45    4T     4         T     2         3    4T4T23  20.40     21.2     20.3
    ## 46    4T     4         T     2         4    4T4T24  18.30     19.8     19.0
    ## 47    4T     4         T     2         5    4T4T25  17.50     18.6     18.3
    ## 48    4T     4         T     2         6    4T4T26  17.50     19.2     18.5
    ## 49    4T     4         T     2         7    4T4T27  19.30     19.1     18.3
    ## 50    4T     4         T     2         8    4T4T28  18.80     18.9     18.5
    ## 51    4T     4         T     2         9    4T4T29  18.30     18.1     17.3
    ## 52    4T     4         T     2        10   4T4T210  19.00     19.0     17.5
    ## 53    4T     4         T     2        11   4T4T211  19.30     17.9     17.5
    ## 54    4T     4         T     2        12   4T4T212  19.20     19.2     18.8
    ## 55    4T     4         T     2        13   4T4T213  20.50     20.5     21.1
    ## 56    4T     4         T     2        14   4T4T214  23.00     22.2     22.0
    ## 57    5T     5         T     3         1    5T5T31  24.00     22.2     24.5
    ## 58    5T     5         T     3         2    5T5T32  23.30     23.0     23.5
    ## 59    5T     5         T     3         3    5T5T33  22.60     22.4     23.2
    ## 60    5T     5         T     3         4    5T5T34  22.90     22.1     22.7
    ## 61    5T     5         T     3         5    5T5T35  21.50     20.1     21.7
    ## 62    5T     5         T     3         6    5T5T36  23.60     20.7     21.5
    ## 63    5T     5         T     3         7    5T5T37  15.80     15.6     19.0
    ## 64    5T     5         T     3         8    5T5T38  13.90     14.7     15.0
    ## 65    5T     5         T     3         9    5T5T39  12.30     10.9     12.5
    ## 66    5T     5         T     3        10   5T5T310  11.10     12.2     12.7
    ## 67    5T     5         T     3        11   5T5T311  12.50     12.6     13.5
    ## 68    5T     5         T     3        12   5T5T312  13.80     15.3     15.2
    ## 69    5T     5         T     3        13   5T5T313  17.60     17.7     17.2
    ## 70    5T     5         T     3        14   5T5T314  20.90     21.4     22.0
    ## 71    6C     6         C     3         1    6C6C31  29.00     30.2     29.6
    ## 72    6C     6         C     3         2    6C6C32  27.60     27.3     28.0
    ## 73    6C     6         C     3         3    6C6C33  27.10     27.6     29.2
    ## 74    6C     6         C     3         4    6C6C34  32.65     34.4     31.0
    ## 75    6C     6         C     3         5    6C6C35  23.90     25.6     24.1
    ## 76    6C     6         C     3         6    6C6C36  21.55     24.5     22.5
    ## 77    6C     6         C     3         7    6C6C37  23.40     24.2     24.2
    ## 78    6C     6         C     3         8    6C6C38  30.20     30.0     30.3
    ## 79    6C     6         C     3         9    6C6C39  29.70     30.0     29.5
    ## 80    6C     6         C     3        10   6C6C310  29.50     30.9     30.1
    ## 81    6C     6         C     3        11   6C6C311  30.20     31.4     30.5
    ## 82    6C     6         C     3        12   6C6C312  31.20     31.7     30.5
    ## 83    6C     6         C     3        13   6C6C313  33.55     34.1     32.4
    ## 84    6C     6         C     3        14   6C6C314  33.70     34.6     32.3
    ## 85    7T     7         T     4         1    7T7T41  26.00     26.6     27.4
    ## 86    7T     7         T     4         2    7T7T42  26.80     27.0     26.5
    ## 87    7T     7         T     4         3    7T7T43  27.30     27.9     27.3
    ## 88    7T     7         T     4         4    7T7T44  27.55     28.0     27.3
    ## 89    7T     7         T     4         5    7T7T45  28.00     28.6     28.0
    ## 90    7T     7         T     4         6    7T7T46  27.05     27.8     26.8
    ## 91    7T     7         T     4         7    7T7T47  28.40     29.5     28.5
    ## 92    7T     7         T     4         8    7T7T48  30.30     31.4     30.8
    ## 93    7T     7         T     4         9    7T7T49  30.20     31.0     29.7
    ## 94    7T     7         T     4        10   7T7T410  30.60     31.5     30.8
    ## 95    7T     7         T     4        11   7T7T411  29.70     30.8     30.0
    ## 96    7T     7         T     4        12   7T7T412  29.75     30.6     30.0
    ## 97    7T     7         T     4        13   7T7T413  28.85     30.2     29.2
    ## 98    7T     7         T     4        14   7T7T414  27.95     29.3     28.6
    ## 99    8C     8         C     4         1    8C8C41  19.70     19.0     20.5
    ## 100   8C     8         C     4         2    8C8C42  20.90     19.9     23.3
    ## 101   8C     8         C     4         3    8C8C43  20.80     19.0     23.1
    ## 102   8C     8         C     4         4    8C8C44  20.10     19.1     21.1
    ## 103   8C     8         C     4         5    8C8C45  20.25     18.6     20.0
    ## 104   8C     8         C     4         6    8C8C46  19.80     20.0     20.4
    ## 105   8C     8         C     4         7    8C8C47  19.10     18.8     20.2
    ## 106   8C     8         C     4         8    8C8C48  14.75     14.6     15.3
    ## 107   8C     8         C     4         9    8C8C49  14.10     13.6     15.0
    ## 108   8C     8         C     4        10   8C8C410  15.20     14.9     16.0
    ## 109   8C     8         C     4        11   8C8C411  17.80     16.8     16.8
    ## 110   8C     8         C     4        12   8C8C412  18.00     18.1     18.3
    ## 111   8C     8         C     4        13   8C8C413  19.40     23.3     19.8
    ## 112   8C     8         C     4        14   8C8C414  23.05     22.2     23.0
    ## 113   9T     9         T     5         1    9T9T51  29.95     30.5     30.1
    ## 114   9T     9         T     5         2    9T9T52  27.30     28.1     27.5
    ## 115   9T     9         T     5         3    9T9T53  27.10     27.5     26.8
    ## 116   9T     9         T     5         4    9T9T54  26.90     27.4     26.5
    ## 117   9T     9         T     5         5    9T9T55  26.80     27.1     27.0
    ## 118   9T     9         T     5         6    9T9T56  27.40     27.8     27.4
    ## 119   9T     9         T     5         7    9T9T57  27.60     27.9     28.0
    ## 120   9T     9         T     5         8    9T9T58  28.90     28.8     29.5
    ## 121   9T     9         T     5         9    9T9T59  28.40     28.9     28.8
    ## 122   9T     9         T     5        10   9T9T510  29.10     29.9     29.0
    ## 123   9T     9         T     5        11   9T9T511  28.80     29.4     28.8
    ## 124   9T     9         T     5        12   9T9T512  28.80     29.5     28.9
    ## 125   9T     9         T     5        13   9T9T513  29.00     29.7     29.2
    ## 126   9T     9         T     5        14   9T9T514  29.70     30.6     30.3
    ## 127  10C    10         C     5         1  10C10C51  25.80     27.0     26.4
    ## 128  10C    10         C     5         2  10C10C52  24.90     25.8     25.0
    ## 129  10C    10         C     5         3  10C10C53  23.90     25.0     24.6
    ## 130  10C    10         C     5         4  10C10C54  22.60     23.7     22.8
    ## 131  10C    10         C     5         5  10C10C55  20.90     21.0     21.0
    ## 132  10C    10         C     5         6  10C10C56  20.30     20.6     20.6
    ## 133  10C    10         C     5         7  10C10C57  20.00     20.3     20.5
    ## 134  10C    10         C     5         8  10C10C58  22.30     22.8     22.0
    ## 135  10C    10         C     5         9  10C10C59  21.70     22.4     21.7
    ## 136  10C    10         C     5        10 10C10C510  21.50     22.3     21.5
    ## 137  10C    10         C     5        11 10C10C511  21.60     22.8     22.0
    ## 138  10C    10         C     5        12 10C10C512  22.60     23.9     22.6
    ## 139  10C    10         C     5        13 10C10C513  22.90     24.0     22.8
    ## 140  10C    10         C     5        14 10C10C514  21.80     22.5     22.2
    ##     change25minus23Rowe change24minus23 change25minus24
    ## 1                  1.40            1.60            -0.2
    ## 2                 -0.20            0.90            -1.1
    ## 3                  0.90            0.60             0.3
    ## 4                  1.60            2.30            -0.7
    ## 5                  1.10            1.60            -0.5
    ## 6                  0.80            1.30            -0.5
    ## 7                  0.60            1.00            -0.4
    ## 8                  3.10            0.80             2.3
    ## 9                  0.10            2.00            -1.9
    ## 10                 1.60            1.10             0.5
    ## 11                 0.70            1.70            -1.0
    ## 12                 0.50            0.60            -0.1
    ## 13                 0.50            0.90            -0.4
    ## 14                -0.20            0.50            -0.7
    ## 15                 0.90            0.60             0.3
    ## 16                -0.70           -0.10            -0.6
    ## 17                 0.70            0.80            -0.1
    ## 18                -1.00            0.40            -1.4
    ## 19                -1.50            1.30            -2.8
    ## 20                 0.30            1.10            -0.8
    ## 21                 0.30            0.40            -0.1
    ## 22                -0.30           -0.40             0.1
    ## 23                -0.60            0.00            -0.6
    ## 24                 0.00           -0.20             0.2
    ## 25                -0.50            0.40            -0.9
    ## 26                 0.00            0.30            -0.3
    ## 27                 0.20            0.70            -0.5
    ## 28                -0.20            0.40            -0.6
    ## 29                 1.00            1.30            -0.3
    ## 30                 2.60            2.00             0.6
    ## 31                 1.60            1.30             0.3
    ## 32                 2.10            1.50             0.6
    ## 33                 2.00            0.90             1.1
    ## 34                 1.80            0.40             1.4
    ## 35                 2.90            0.70             2.2
    ## 36                 1.90            1.20             0.7
    ## 37                -0.60           -0.50            -0.1
    ## 38                -0.70            0.60            -1.3
    ## 39                -0.10            0.20            -0.3
    ## 40                 1.00            1.00             0.0
    ## 41                 0.40            0.80            -0.4
    ## 42                 0.60            1.10            -0.5
    ## 43                -0.40            0.90            -1.3
    ## 44                 0.90            0.70             0.2
    ## 45                -0.10            0.80            -0.9
    ## 46                 0.70            1.50            -0.8
    ## 47                 0.80            1.10            -0.3
    ## 48                 1.00            1.70            -0.7
    ## 49                -1.00           -0.20            -0.8
    ## 50                -0.30            0.10            -0.4
    ## 51                -1.00           -0.20            -0.8
    ## 52                -1.50            0.00            -1.5
    ## 53                -1.80           -1.40            -0.4
    ## 54                -0.40            0.00            -0.4
    ## 55                 0.60            0.00             0.6
    ## 56                -1.00           -0.80            -0.2
    ## 57                 0.50           -1.80             2.3
    ## 58                 0.20           -0.30             0.5
    ## 59                 0.60           -0.20             0.8
    ## 60                -0.20           -0.80             0.6
    ## 61                 0.20           -1.40             1.6
    ## 62                -2.10           -2.90             0.8
    ## 63                 3.20           -0.20             3.4
    ## 64                 1.10            0.80             0.3
    ## 65                 0.20           -1.40             1.6
    ## 66                 1.60            1.10             0.5
    ## 67                 1.00            0.10             0.9
    ## 68                 1.40            1.50            -0.1
    ## 69                -0.40            0.10            -0.5
    ## 70                 1.10            0.50             0.6
    ## 71                 0.60            1.20            -0.6
    ## 72                 0.40           -0.30             0.7
    ## 73                 2.10            0.50             1.6
    ## 74                -1.65            1.75            -3.4
    ## 75                 0.20            1.70            -1.5
    ## 76                 0.95            2.95            -2.0
    ## 77                 0.80            0.80             0.0
    ## 78                 0.10           -0.20             0.3
    ## 79                -0.20            0.30            -0.5
    ## 80                 0.60            1.40            -0.8
    ## 81                 0.30            1.20            -0.9
    ## 82                -0.70            0.50            -1.2
    ## 83                -1.15            0.55            -1.7
    ## 84                -1.40            0.90            -2.3
    ## 85                 1.40            0.60             0.8
    ## 86                -0.30            0.20            -0.5
    ## 87                 0.00            0.60            -0.6
    ## 88                -0.25            0.45            -0.7
    ## 89                 0.00            0.60            -0.6
    ## 90                -0.25            0.75            -1.0
    ## 91                 0.10            1.10            -1.0
    ## 92                 0.50            1.10            -0.6
    ## 93                -0.50            0.80            -1.3
    ## 94                 0.20            0.90            -0.7
    ## 95                 0.30            1.10            -0.8
    ## 96                 0.25            0.85            -0.6
    ## 97                 0.35            1.35            -1.0
    ## 98                 0.65            1.35            -0.7
    ## 99                 0.80           -0.70             1.5
    ## 100                2.40           -1.00             3.4
    ## 101                2.30           -1.80             4.1
    ## 102                1.00           -1.00             2.0
    ## 103               -0.25           -1.65             1.4
    ## 104                0.60            0.20             0.4
    ## 105                1.10           -0.30             1.4
    ## 106                0.55           -0.15             0.7
    ## 107                0.90           -0.50             1.4
    ## 108                0.80           -0.30             1.1
    ## 109               -1.00           -1.00             0.0
    ## 110                0.30            0.10             0.2
    ## 111                0.40            3.90            -3.5
    ## 112               -0.05           -0.85             0.8
    ## 113                0.15            0.55            -0.4
    ## 114                0.20            0.80            -0.6
    ## 115               -0.30            0.40            -0.7
    ## 116               -0.40            0.50            -0.9
    ## 117                0.20            0.30            -0.1
    ## 118                0.00            0.40            -0.4
    ## 119                0.40            0.30             0.1
    ## 120                0.60           -0.10             0.7
    ## 121                0.40            0.50            -0.1
    ## 122               -0.10            0.80            -0.9
    ## 123                0.00            0.60            -0.6
    ## 124                0.10            0.70            -0.6
    ## 125                0.20            0.70            -0.5
    ## 126                0.60            0.90            -0.3
    ## 127                0.60            1.20            -0.6
    ## 128                0.10            0.90            -0.8
    ## 129                0.70            1.10            -0.4
    ## 130                0.20            1.10            -0.9
    ## 131                0.10            0.10             0.0
    ## 132                0.30            0.30             0.0
    ## 133                0.50            0.30             0.2
    ## 134               -0.30            0.50            -0.8
    ## 135                0.00            0.70            -0.7
    ## 136                0.00            0.80            -0.8
    ## 137                0.40            1.20            -0.8
    ## 138                0.00            1.30            -1.3
    ## 139               -0.10            1.10            -1.2
    ## 140                0.40            0.70            -0.3

``` r
#Categorical data
ErosionBridgeDataRoweDarrenDataOnly <-within(ErosionBridgeDataRoweDarrenDataOnly, {

treatment<-factor(Treatment) 
plot<-factor(Plot)
block<-factor(Block)
})

summary(ErosionBridgeDataRoweDarrenDataOnly)
```

    ##      Plot               Plot.       Treatment             Block  
    ##  Length:140         Min.   : 1.0   Length:140         Min.   :1  
    ##  Class :character   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median : 5.5   Mode  :character   Median :3  
    ##                     Mean   : 5.5                      Mean   :3  
    ##                     3rd Qu.: 8.0                      3rd Qu.:4  
    ##                     Max.   :10.0                      Max.   :5  
    ##                                                                  
    ##    PinNoLtoR       concat              Dec_23         Spring24    
    ##  Min.   : 1.0   Length:140         Min.   :11.10   Min.   :10.90  
    ##  1st Qu.: 4.0   Class :character   1st Qu.:20.57   1st Qu.:20.68  
    ##  Median : 7.5   Mode  :character   Median :24.00   Median :24.85  
    ##  Mean   : 7.5                      Mean   :23.89   Mean   :24.41  
    ##  3rd Qu.:11.0                      3rd Qu.:27.32   3rd Qu.:28.10  
    ##  Max.   :14.0                      Max.   :33.70   Max.   :34.60  
    ##                                                                   
    ##     winter25     change25minus23Rowe change24minus23   change25minus24   block 
    ##  Min.   :12.50   Min.   :-2.100      Min.   :-2.9000   Min.   :-3.5000   1:28  
    ##  1st Qu.:21.50   1st Qu.:-0.200      1st Qu.: 0.1000   1st Qu.:-0.8000   2:28  
    ##  Median :24.50   Median : 0.300      Median : 0.6000   Median :-0.4000   3:28  
    ##  Mean   :24.25   Mean   : 0.355      Mean   : 0.5214   Mean   :-0.1664   4:28  
    ##  3rd Qu.:28.00   3rd Qu.: 0.800      3rd Qu.: 1.1000   3rd Qu.: 0.3250   5:28  
    ##  Max.   :32.40   Max.   : 3.200      Max.   : 3.9000   Max.   : 4.1000         
    ##                                                                                
    ##       plot    treatment
    ##  10C    :14   C:70     
    ##  1T     :14   T:70     
    ##  2C     :14            
    ##  3C     :14            
    ##  4T     :14            
    ##  5T     :14            
    ##  (Other):56

# 03. Simple Analysis: Treatment Differences at Different Time Points

``` r
#Difference over 2025 compared with 2023 period

m1 <- lmer(change25minus23Rowe ~ Treatment +(1|block/plot), data = ErosionBridgeDataRoweDarrenDataOnly)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m1)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##             Sum Sq  Mean Sq NumDF DenDF F value Pr(>F)
    ## Treatment 0.050888 0.050888     1     8  0.0727 0.7943

``` r
plot(m1)
```

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
summary(m1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: change25minus23Rowe ~ Treatment + (1 | block/plot)
    ##    Data: ErosionBridgeDataRoweDarrenDataOnly
    ## 
    ## REML criterion at convergence: 363.6
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.1567 -0.4353 -0.0223  0.5095  3.1776 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev. 
    ##  plot:block (Intercept) 1.943e-01 4.408e-01
    ##  block      (Intercept) 1.394e-15 3.734e-08
    ##  Residual               7.001e-01 8.367e-01
    ## Number of obs: 140, groups:  plot:block, 10; block, 5
    ## 
    ## Fixed effects:
    ##             Estimate Std. Error       df t value Pr(>|t|)
    ## (Intercept)  0.39714    0.22106  8.00000   1.797    0.110
    ## TreatmentT  -0.08429    0.31263  8.00000  -0.270    0.794
    ## 
    ## Correlation of Fixed Effects:
    ##            (Intr)
    ## TreatmentT -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
#difference first year

m2 <- lmer(change24minus23 ~ Treatment +(1|block/plot), data = ErosionBridgeDataRoweDarrenDataOnly)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m2)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##             Sum Sq  Mean Sq NumDF DenDF F value Pr(>F)
    ## Treatment 0.005525 0.005525     1     8  0.0092 0.9261

``` r
plot(m2)#outlier
```

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-5-2.png)<!-- -->

``` r
summary(m2)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: change24minus23 ~ Treatment + (1 | block/plot)
    ##    Data: ErosionBridgeDataRoweDarrenDataOnly
    ## 
    ## REML criterion at convergence: 346.5
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4300 -0.5041 -0.0303  0.4423  5.3290 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  plot:block (Intercept) 0.2779   0.5272  
    ##  block      (Intercept) 0.0000   0.0000  
    ##  Residual               0.6035   0.7769  
    ## Number of obs: 140, groups:  plot:block, 10; block, 5
    ## 
    ## Fixed effects:
    ##             Estimate Std. Error       df t value Pr(>|t|)  
    ## (Intercept)  0.53857    0.25339  8.00000   2.125   0.0663 .
    ## TreatmentT  -0.03429    0.35834  8.00000  -0.096   0.9261  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##            (Intr)
    ## TreatmentT -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
#difference second year

m3 <- lmer(change25minus24 ~ Treatment +(1|block/plot), data = ErosionBridgeDataRoweDarrenDataOnly)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
anova(m3)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##             Sum Sq  Mean Sq NumDF DenDF F value Pr(>F)
    ## Treatment 0.010465 0.010465     1     8  0.0117 0.9166

``` r
plot(m3)
```

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-5-3.png)<!-- -->

``` r
summary(m3)#low outlier
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: change25minus24 ~ Treatment + (1 | block/plot)
    ##    Data: ErosionBridgeDataRoweDarrenDataOnly
    ## 
    ## REML criterion at convergence: 402.1
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.6668 -0.4142 -0.0876  0.4018  3.3574 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance Std.Dev.
    ##  plot:block (Intercept) 0.4717   0.6868  
    ##  block      (Intercept) 0.0000   0.0000  
    ##  Residual               0.8971   0.9471  
    ## Number of obs: 140, groups:  plot:block, 10; block, 5
    ## 
    ## Fixed effects:
    ##             Estimate Std. Error      df t value Pr(>|t|)
    ## (Intercept)  -0.1414     0.3273  8.0000  -0.432    0.677
    ## TreatmentT   -0.0500     0.4629  8.0000  -0.108    0.917
    ## 
    ## Correlation of Fixed Effects:
    ##            (Intr)
    ## TreatmentT -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

Now work on the full model:

``` r
EB_long <- ErosionBridgeDataRoweDarrenDataOnly |>
  pivot_longer(
    cols = c(change24minus23, change25minus24),
    names_to = "Year",
    values_to = "Change"
  ) |>
  mutate(
    Year = recode(
      Year,
      change24minus23 = "2023–2024",      
          change25minus24 = "2024–2025"
    ),
    Year = factor(Year, levels = c("2023–2024", "2024–2025"))
  )

#Change treatment factor names

EB_long <- EB_long %>%
  mutate(
    treatment = recode(
      treatment,
      T = "Sod",
      C = "No sod"
    )
  )

summary(EB_long)
```

    ##      Plot               Plot.       Treatment             Block  
    ##  Length:280         Min.   : 1.0   Length:280         Min.   :1  
    ##  Class :character   1st Qu.: 3.0   Class :character   1st Qu.:2  
    ##  Mode  :character   Median : 5.5   Mode  :character   Median :3  
    ##                     Mean   : 5.5                      Mean   :3  
    ##                     3rd Qu.: 8.0                      3rd Qu.:4  
    ##                     Max.   :10.0                      Max.   :5  
    ##                                                                  
    ##    PinNoLtoR       concat              Dec_23         Spring24    
    ##  Min.   : 1.0   Length:280         Min.   :11.10   Min.   :10.90  
    ##  1st Qu.: 4.0   Class :character   1st Qu.:20.57   1st Qu.:20.68  
    ##  Median : 7.5   Mode  :character   Median :24.00   Median :24.85  
    ##  Mean   : 7.5                      Mean   :23.89   Mean   :24.41  
    ##  3rd Qu.:11.0                      3rd Qu.:27.32   3rd Qu.:28.10  
    ##  Max.   :14.0                      Max.   :33.70   Max.   :34.60  
    ##                                                                   
    ##     winter25     change25minus23Rowe block       plot      treatment  
    ##  Min.   :12.50   Min.   :-2.100      1:56   10C    : 28   No sod:140  
    ##  1st Qu.:21.50   1st Qu.:-0.200      2:56   1T     : 28   Sod   :140  
    ##  Median :24.50   Median : 0.300      3:56   2C     : 28               
    ##  Mean   :24.25   Mean   : 0.355      4:56   3C     : 28               
    ##  3rd Qu.:28.00   3rd Qu.: 0.800      5:56   4T     : 28               
    ##  Max.   :32.40   Max.   : 3.200             5T     : 28               
    ##                                             (Other):112               
    ##         Year         Change       
    ##  2023–2024:140   Min.   :-3.5000  
    ##  2024–2025:140   1st Qu.:-0.6000  
    ##                  Median : 0.2000  
    ##                  Mean   : 0.1775  
    ##                  3rd Qu.: 0.8000  
    ##                  Max.   : 4.1000  
    ## 

``` r
## PLOT ##

ggplot(EB_long, aes(x = treatment, y = Change, fill = Treatment)) +
  geom_boxplot() +
  facet_wrap(~ Year) +
  labs(
    x = "Treatment",
    y = "Change in distance to soil surface (cm)"
  ) +
  theme_light() +
  theme(legend.position = "none")
```

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
#### now use new long data set to test interaction of treatment and change ####

#Difference over whole time period

m4 <- lmer(Change ~ Treatment * Year + (1 | block/plot),
           data = EB_long)
```

    ## boundary (singular) fit: see help('isSingular')

``` r
summary(m4)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: Change ~ Treatment * Year + (1 | block/plot)
    ##    Data: EB_long
    ## 
    ## REML criterion at convergence: 813.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4021 -0.4890 -0.0243  0.5063  4.1098 
    ## 
    ## Random effects:
    ##  Groups     Name        Variance  Std.Dev. 
    ##  plot:block (Intercept) 2.412e-02 1.553e-01
    ##  block      (Intercept) 4.678e-18 2.163e-09
    ##  Residual               1.035e+00 1.017e+00
    ## Number of obs: 280, groups:  plot:block, 10; block, 5
    ## 
    ## Fixed effects:
    ##                           Estimate Std. Error        df t value Pr(>|t|)    
    ## (Intercept)                0.53857    0.14003  20.38757   3.846  0.00098 ***
    ## TreatmentT                -0.03429    0.19804  20.38757  -0.173  0.86426    
    ## Year2024–2025             -0.68000    0.17196 268.00000  -3.954 9.82e-05 ***
    ## TreatmentT:Year2024–2025  -0.01571    0.24318 268.00000  -0.065  0.94853    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    ## Warning in abbreviate(rn, minlength = 11): abbreviate used with non-ASCII chars

    ## 
    ## Correlation of Fixed Effects:

    ## Warning in abbreviate(rn, minlength = 6): abbreviate used with non-ASCII chars

    ##             (Intr) TrtmnT Y2024–
    ## TreatmentT  -0.707              
    ## Yr2024–2025 -0.614  0.434       
    ## TT:Y2024–20  0.434 -0.614 -0.707
    ## optimizer (nloptwrap) convergence code: 0 (OK)
    ## boundary (singular) fit: see help('isSingular')

``` r
plot(m4)
```

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

``` r
anova(m4)
```

    ## Type III Analysis of Variance Table with Satterthwaite's method
    ##                Sum Sq Mean Sq NumDF DenDF F value    Pr(>F)    
    ## Treatment       0.075   0.075     1     8  0.0727    0.7943    
    ## Year           33.120  33.120     1   268 32.0030 3.945e-08 ***
    ## Treatment:Year  0.004   0.004     1   268  0.0042    0.9485    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

No differences between treatments or with treatment/year, but year
itself is significant.

## 03.b Emmeans outputs for season –\> needed for final plots

``` r
#### Get cld and estimates of difference ####

emm_year <- emmeans(m4, ~Year)
```

    ## NOTE: Results may be misleading due to involvement in interactions

``` r
pairs(emm_year)
```

    ##  contrast              estimate    SE  df t.ratio p.value
    ##  2023–2024 - 2024–2025    0.688 0.122 268   5.657  <.0001
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger

``` r
cld(emm_year)
```

    ##  Year      emmean    SE   df lower.CL upper.CL .group
    ##  2024–2025 -0.166 0.099 10.2   -0.386   0.0535  1    
    ##  2023–2024  0.521 0.099 10.2    0.302   0.7413   2   
    ## 
    ## Results are averaged over the levels of: Treatment 
    ## Degrees-of-freedom method: kenward-roger 
    ## Confidence level used: 0.95 
    ## significance level used: alpha = 0.05 
    ## NOTE: If two or more means share the same grouping symbol,
    ##       then we cannot show them to be different.
    ##       But we also did not show them to be the same.

``` r
EB_letters <- cld(
  emm_year,
  adjust = "tukey",
  Letters = letters
) %>%
  mutate(.group = gsub(" ", "", .group))
```

    ## Note: adjust = "tukey" was changed to "sidak"
    ## because "tukey" is only appropriate for one set of pairwise comparisons

``` r
#### Summary stats ####

EB_sum <- EB_long %>%
  group_by(treatment, Year) %>%
  summarize(
    n = n(),
    mean = mean(Change),
    sd = sd(Change),
    se = sd/sqrt(n)
  )
```

    ## `summarise()` has regrouped the output.
    ## ℹ Summaries were computed grouped by treatment and Year.
    ## ℹ Output is grouped by treatment.
    ## ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ## ℹ Use `summarise(.by = c(treatment, Year))` for per-operation grouping
    ##   (`?dplyr::dplyr_by`) instead.

# 04. Publication Plots

``` r
ero_pal <- c(
  "No sod" = "#7b3294",
  "Sod" = "#008837"
)

## manucally specify height for letters 


EB_letters <- EB_letters %>%
  mutate(y = c(4.5, 5)) 


EB_plot_violin <- ggplot(data = EB_long) +
  ylim(-4, 5) +
  geom_violin(
    data = EB_long,
    aes(x = treatment, y = Change, fill = treatment),
    alpha = 0.2,
    width = 0.8,
    trim = FALSE,
    color = NA
  ) +
  geom_jitter(data = EB_long,
              aes(x = treatment, y = Change, color = treatment),
              width = 0.2,
              alpha = 0.5,
              height = 0) +
  geom_point(data = EB_sum,
           aes(x = treatment, y = mean, color = treatment),
             size = 3, 
             color = "black") +
  geom_errorbar(data = EB_sum,
                aes(x = treatment,
                    ymin = mean - se,
                    ymax = mean + se),
                width = 0.15,
                linewidth = 0.6) +
 # geom_text(data = EB_letters,
 #          inherit.aes = FALSE,
 #          x = 1.5,
 #          y = EB_letters$y,
 #          label = EB_letters$.group,
 #          size = 6) +
  facet_wrap(~ Year, ncol = 2) +
  scale_color_manual(values = ero_pal) +
  scale_fill_manual(values = ero_pal) +
  ylab("Change in Distance to Soil Surface (cm)") +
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

EB_plot_violin
```

    ## Warning: Removed 49 rows containing missing values or values outside the scale range
    ## (`geom_violin()`).

![](Erosion_Bridge_Data_Analysis_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->
