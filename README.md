
# liverscoreR <a href="https://github.com/soren-damsholt/liverscoreR"><img src="man/figures/logo.png" align="right" height="138"/></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/soren-damsholt/liverscorer/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/soren-damsholt/liverscorer/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/soren-damsholt/liverscorer/graph/badge.svg)](https://app.codecov.io/gh/soren-damsholt/liverscorer)

<!-- badges: end -->

Collection of severity scores in general hepatology. Currently i have
created fully vectorized functions for calculating:

- Child-Pugh score

- MELD score

- MELD-Na score

- MELD 3.0 score

- CLIF-C-AD score

- CLIF-C-ACLF score

- CLIF-C-OF score

- Liver frailty index

- ELF score

- FIB4 index

- APRI score

- PELD-Cr score

- Leipzig score

- CIRAS score

## Installation

You can install the development version of liverscoreR from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("soren-damsholt/liverscorer")
```

## Example

The functions can easily be applied to your data to calculate a severity
score, here the MELD score:

``` r
library(liverscoreR)
## basic calculations of singular values
meld(creatinine = 120, bilirubin = 80, inr = 2, dialysis = FALSE, unit = "SI")
#> [1] 23

lfi(
  grip1 = 23, grip2 = 25, grip3 = 22, time_to_stand = 14, side_balance = 10,
  semi_tandem = 10, tandem = 7, sex = "male"
)
#> [1] 4.38

## However it can also work with large vectors.
set.seed(123456)
meld_data <- data.frame(
  creatinine = sample(150, 20),
  bilirubin = sample(120, 20),
  inr = sample(2.5, 20, replace = TRUE)
)

meld_data$meld <- meld(
  creatinine = meld_data$creatinine,
  bilirubin = meld_data$bilirubin,
  inr = meld_data$inr, dialysis = FALSE,
  unit = "SI"
)

## This should also work seemlessly with the tidyverse functions
library(tidyverse)
#> ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
#> ✔ dplyr     1.2.1     ✔ readr     2.2.0
#> ✔ forcats   1.0.1     ✔ stringr   1.6.0
#> ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
#> ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
#> ✔ purrr     1.2.2     
#> ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
#> ✖ dplyr::filter() masks stats::filter()
#> ✖ dplyr::lag()    masks stats::lag()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

meld_data %>%
  mutate(meld2 = meld(
    creatinine = creatinine,
    bilirubin = bilirubin,
    inr = inr, dialysis = FALSE,
    unit = "SI"
  )) %>% 
  head()
#>   creatinine bilirubin inr meld meld2
#> 1         60        67   1   12    12
#> 2         42        98   2   21    21
#> 3        113       111   2   24    24
#> 4        126        70   2   23    23
#> 5         74        63   2   19    19
#> 6          3        48   1   10    10


## You may notice that the setting for dialysis, is currently set as a scalar. 
## This means that it is setting every observation as dialysis == FALSE. For 
## MELD calculation it keeps the creatinine input unmodified. However if the 
## subject has underwent dialysis at least twice in the past week the setting 
## should be set to `TRUE` instead. This will in turn set the creatinine level
## to 4 mg/dL, regardles of the measured value.
meld_data %>%
  mutate(meld2 = meld(
    creatinine = creatinine,
    bilirubin = bilirubin,
    inr = inr, dialysis = FALSE,
    unit = "SI"
  )) %>% 
  head()
#>   creatinine bilirubin inr meld meld2
#> 1         60        67   1   12    12
#> 2         42        98   2   21    21
#> 3        113       111   2   24    24
#> 4        126        70   2   23    23
#> 5         74        63   2   19    19
#> 6          3        48   1   10    10


## However you can also pass a vector of "TRUE" and "FALSE" per observation.
## Thereby allowing for you dataset to have patients with and without dialysis.
## In that case, the setting will be evaluated by individual and the analysis is
## adjusted accordingly.

meld_data %>%
  mutate(
    dialysis = sample(c(TRUE, FALSE), 20, replace = TRUE),
    meld2 = meld(creatinine, bilirubin, inr,
      dialysis = dialysis,
      unit = "SI"
    )
  ) %>% 
  head()
#>   creatinine bilirubin inr meld dialysis meld2
#> 1         60        67   1   12    FALSE    12
#> 2         42        98   2   21     TRUE    34
#> 3        113       111   2   24    FALSE    24
#> 4        126        70   2   23    FALSE    23
#> 5         74        63   2   19    FALSE    19
#> 6          3        48   1   10    FALSE    10

## Several arguments can be either scalar of vectors in this package. A great
## deal of care has gone into ensuring no unintended recycling of values. For 
## information on specific variables see the documentation.
```
