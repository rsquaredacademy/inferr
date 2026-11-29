
<!-- README.md is generated from README.Rmd. Please edit that file -->

# inferr

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/inferr)](https://CRAN.R-project.org/package=inferr)
[![R-CMD-check](https://github.com/rsquaredacademy/inferr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rsquaredacademy/inferr/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/rsquaredacademy/inferr/branch/develop/graph/badge.svg)](https://app.codecov.io/gh/rsquaredacademy/inferr?branch=develop)
<!-- badges: end -->

inferr helps analysts run common statistical tests on business data,
with more input options and structured results.

## Installation

``` r
# Release version from CRAN
install.packages("inferr")

# Development version from GitHub
# install.packages("pak")
pak::pak("rsquaredacademy/inferr")
```

## Quick example

The examples use `wholesale_customers`, a real data set from the UCI
Machine Learning Repository (CC BY 4.0; see `?wholesale_customers`).

Spending is right-skewed: a few customers spend much more than most. The
tests use logarithms to reduce this skew.

Prepare log grocery spending for the examples.

``` r
w <- transform(wholesale_customers, log_grocery = log(grocery))
```

Here, typical spending means the geometric mean: average the logarithms,
then convert back to spending.

### Compare two group averages

Do retail customers spend more on groceries than hotel, restaurant and
cafe customers?

``` r
# Do the two customer channels differ in typical log grocery spending?
ifr_ts_ind_ttest(w, channel, log_grocery)
#>                                     Group Statistics                                     
#> ----------------------------------------------------------------------------------------
#>         Group            Obs     Mean     Std. Err.    Std. Dev.    [95% Conf. Interval] 
#> ----------------------------------------------------------------------------------------
#> hotel_restaurant_cafe    298    7.933       0.054        0.932       7.826517   8.038952  
#>        retail            142    9.508       0.050        0.598       9.408977   9.607351  
#> ----------------------------------------------------------------------------------------
#>       combined           440    8.441       0.053        1.116       8.33659    8.54575   
#> ----------------------------------------------------------------------------------------
#>         diff             440    -1.575      0.086        0.839       -1.74355   -1.40731  
#> ----------------------------------------------------------------------------------------
#> 
#>                               Independent Samples Test                                
#>                               ------------------------                                
#> 
#>               Ho: mean(hotel_restaurant_cafe) - mean(retail) = diff = 0               
#>                                     Ha: diff ~= 0                                     
#> 
#> -------------------------------------------------------------------------------------
#>       Variable              Method        Variances      DF      t Value     P > |t|  
#> -------------------------------------------------------------------------------------
#>      log_grocery            Pooled          Equal       438      -18.4174    < 0.0001 
#>      log_grocery         Satterthwaite     Unequal     401.13    -21.3789    < 0.0001 
#> -------------------------------------------------------------------------------------
#> 
#>                        Test for Equality of Variances                        
#> ----------------------------------------------------------------------------
#>       Variable            Method     Num DF    Den DF    F Value     P > F   
#> ----------------------------------------------------------------------------
#>      log_grocery         Folded F     297       141      2.4286     < 0.0001 
#> ----------------------------------------------------------------------------
```

Typical retail grocery spending is about 4.8 times that of hotel,
restaurant and cafe customers. Both mean tests find a significant
difference.

The test reports the number of customers (Obs), each group’s mean
(average) and standard deviation (spread). It also gives a standard
error and a 95% confidence interval, a range of plausible values. The
standard error shows how much the mean would vary between samples.

The t statistic compares the difference between the group means with its
standard error. DF is the degrees of freedom, which the test uses to
find the p-value.

Pooled assumes equal spreads; Satterthwaite allows them to differ.

Folded F tests whether the two spreads are equal; Sig is the p-value.

A p-value is the chance of a result this extreme if there were no real
difference. Values below 0.05 usually count as statistically
significant.

### Compare an average with a target

Is typical grocery spending different from 4,000?

``` r
# Is typical grocery spend (the geometric mean) different from 4,000?
ifr_os_t_test(log(wholesale_customers$grocery), mu = log(4000))
#>                               One-Sample Statistics                               
#> ---------------------------------------------------------------------------------
#>  Variable    Obs     Mean     Std. Err.    Std. Dev.    [95% Conf. Interval] 
#> ---------------------------------------------------------------------------------
#>     x        440    8.4412     0.0532       1.1162        8.3366     8.5457   
#> ---------------------------------------------------------------------------------
#> 
#>                                   Two Tail Test                                  
#>                                  ---------------                                  
#> 
#>                           Ho: mean(x) ~=8.29404964010203                         
#>                           Ha: mean(x) !=8.29404964010203                          
#> --------------------------------------------------------------------------------
#>  Variable      t      DF       Sig       Mean Diff.    [95% Conf. Interval] 
#> --------------------------------------------------------------------------------
#>     x        2.765    439    0.00594       0.1471        0.0425     0.2517   
#> --------------------------------------------------------------------------------
```

Typical grocery spending is about 4,634, significantly above the 4,000
target.

### Check the spread between groups

Does grocery spending spread differ between retail and hotel, restaurant
and cafe customers?

``` r
# Do the two customer channels have equal variance in log grocery spending?
ifr_levene_test(w, log_grocery, group_var = channel)
#>                   Summary Statistics                    
#>        Levels            Frequency    Mean    Std. Dev  
#> -------------------------------------------------------
#> hotel_restaurant_cafe       298       7.93      0.93    
#>        retail               142       9.51       0.6    
#> -------------------------------------------------------
#>         Total               440       8.44      1.12    
#> -------------------------------------------------------
#> 
#>                              Test Statistics                               
#> --------------------------------------------------------------------------
#> Statistic                            Num DF    Den DF          F    Pr > F 
#> --------------------------------------------------------------------------
#> Brown and Forsythe                        1       438    12.2545     5e-04 
#> Levene                                    1       438    12.0327     6e-04 
#> Brown and Forsythe (Trimmed Mean)         1       438    12.2628     5e-04 
#> --------------------------------------------------------------------------
```

Log grocery spending varies significantly more among hotel, restaurant
and cafe customers than retail customers (standard deviations 0.93 and
0.60).

Levene’s test compares the standard deviation (spread) within each
group; variance is its square. Its F statistic compares how far values
sit from their group mean.

## Learn more

- [Documentation site](https://inferr.rsquaredacademy.com)
- Vignettes:
  - [Introduction to
    inferr](https://inferr.rsquaredacademy.com/articles/intro.html)
- [NEWS](https://inferr.rsquaredacademy.com/news/index.html)

## Getting help and contributing

**Help:** open an
[issue](https://github.com/rsquaredacademy/inferr/issues) with a minimal
reproducible example, built with
[reprex](https://reprex.tidyverse.org/).

**Contributing:** read the [contributing
guide](https://github.com/rsquaredacademy/inferr/blob/develop/.github/CONTRIBUTING.md).

**Code of Conduct:** Please note that the inferr project is released
with a [Contributor Code of
Conduct](https://inferr.rsquaredacademy.com/CODE_OF_CONDUCT.html). By
contributing to this project, you agree to abide by its terms.

**Citation:** run `citation("inferr")`. The [authors
page](https://inferr.rsquaredacademy.com/authors.html) lists the package
authors.

<div data-rsa-signup="" data-site="inferr.rsquaredacademy.com"
data-privacy-url="https://www.rsquaredacademy.com/privacy-policy.html">

</div>
