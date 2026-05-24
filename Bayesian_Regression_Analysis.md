DSSP Final Project: Caracas Crime Rates - Bayesian BRMS Analysis
================

``` r
library(devtools)
library(rstan)
library(rstanarm)
library(brms)
library(lme4)
library(dplyr)
library(haven)
library(bayesplot)
set.seed(1234)
```

``` r
# Recoded
victims <- read.csv("Victims_Codes.csv")
```

``` r
# Type of Victims
ord_1 <- brm(Victimario ~ 1, data = victims, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_1
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 
    ##    Data: victims (Number of observations: 2822) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##              Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]     0.11      0.04     0.04     0.18 1.00     4060     3043
    ## Intercept[2]     4.07      0.15     3.79     4.37 1.00     5080     3395
    ## Intercept[3]     5.25      0.26     4.77     5.77 1.00     4173     3081
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
# If relation between victim and murderer is a predictor of type of victim
ord_2 <- brm(Victimario ~ 1 + Relacion, data = victims, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_2
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 + Relacion 
    ##    Data: victims (Number of observations: 2822) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##              Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]    -0.16      0.04    -0.25    -0.09 1.00     3470     2724
    ## Intercept[2]     3.95      0.15     3.66     4.24 1.00     2388     2331
    ## Intercept[3]     5.13      0.26     4.66     5.65 1.00     2399     2115
    ## Relacion2       -2.26      0.18    -2.61    -1.91 1.00     2268     2140
    ## Relacion3       -2.21      0.57    -3.45    -1.20 1.00     2004     1780
    ## Relacion4       -4.35      1.30    -7.44    -2.45 1.00     1837     1091
    ## Relacion5     -107.49    102.06  -400.56    -6.91 1.01      819      733
    ## Relacion6        0.81      1.05    -1.26     2.92 1.00     2240     2042
    ## Relacion7       -1.64      0.44    -2.54    -0.85 1.00     2079     2018
    ## RelacionNd       1.24      0.41     0.44     2.08 1.00     2220     2256
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
# If having known the murderer is a predictor of type of victim
ord_3 <- brm(Victimario ~ 1 + Conocido, data = victims, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_3
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 + Conocido 
    ##    Data: victims (Number of observations: 2822) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##              Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]    -0.04      0.04    -0.12     0.04 1.00     5035     2944
    ## Intercept[2]     3.98      0.15     3.70     4.28 1.00     5750     3252
    ## Intercept[3]     5.15      0.26     4.67     5.70 1.00     4857     3112
    ## Conocido1       -0.77      0.09    -0.95    -0.59 1.00     4923     2637
    ## ConocidoNd       1.34      0.41     0.56     2.15 1.00     5055     3051
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
# If type of murderer is a predictor of type of victim
ord_4 <- brm(Victimario ~ 1 + Victima, data = victims, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_4
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 + Victima 
    ##    Data: victims (Number of observations: 2822) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##              Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]    -0.95      0.24    -1.42    -0.52 1.00     4679     2850
    ## Intercept[2]     3.02      0.28     2.47     3.55 1.00     4721     3103
    ## Intercept[3]     4.19      0.35     3.51     4.89 1.00     4040     3186
    ## Victima         -1.03      0.23    -1.48    -0.61 1.00     4549     2799
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
# PSISLOOCV Comparison
# Compares which model is a good predictor
loo_1 <- loo(ord_1)
loo_2 <- loo(ord_2)
loo_3 <- loo(ord_3)
loo_4 <- loo(ord_4)

loo_1
```

    ## 
    ## Computed from 4000 by 2822 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -2187.6 27.8
    ## p_loo         3.0  0.3
    ## looic      4375.2 55.7
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [1.0, 1.2]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_2
```

    ## 
    ## Computed from 4000 by 2822 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -2015.2 33.2
    ## p_loo        11.7  2.7
    ## looic      4030.4 66.5
    ## ------
    ## MCSE of elpd_loo is NA.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [0.4, 0.9]).
    ## 
    ## Pareto k diagnostic values:
    ##                          Count Pct.    Min. ESS
    ## (-Inf, 0.7]   (good)     2797  99.1%   510     
    ##    (0.7, 1]   (bad)         0   0.0%   <NA>    
    ##    (1, Inf)   (very bad)   25   0.9%   <NA>    
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_3
```

    ## 
    ## Computed from 4000 by 2822 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -2148.6 30.1
    ## p_loo         4.7  0.4
    ## looic      4297.3 60.2
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [1.1, 1.4]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_4
```

    ## 
    ## Computed from 4000 by 2822 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -2174.2 28.9
    ## p_loo         4.5  0.6
    ## looic      4348.3 57.7
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [1.0, 1.2]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_compare(loo_1, loo_2, loo_3, loo_4)
```

    ##       elpd_diff se_diff
    ## ord_2    0.0       0.0 
    ## ord_3 -133.5      14.4 
    ## ord_4 -159.0      18.2 
    ## ord_1 -172.4      17.2

``` r
# Posterior Prediction of Best Model
post <- posterior_predict(ord_4)
plot(loo(ord_4), label_points = TRUE)
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
# Visualize best model with loo
pp_check(ord_4, plotfun = "loo_intervals")
```

    ## Using 10 posterior draws for ppc type 'dens_overlay' by default.

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
mcmc_acf(ord_4, lags = 5)
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
mcmc_areas_ridges(ord_4, regex_pars = "^[^(]")
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
pairs(ord_4, regex_pars = "^[^pl]")
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
plot(marginal_effects(ord_4), points = TRUE)
```

    ## Ignoring unknown labels:
    ## • fill : "NA"
    ## • colour : "NA"
    ## Ignoring unknown labels:
    ## • fill : "NA"
    ## • colour : "NA"

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
vic_dets <- read.csv("Victims_Codes_Details.csv")
```

``` r
ord_5 <- brm(Victimario ~ 1 + Detalle_Victima, data = vic_dets, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_5
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 + Detalle_Victima 
    ##    Data: vic_dets (Number of observations: 2445) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]        0.13      0.04     0.05     0.21 1.00     4184     3200
    ## Intercept[2]        4.12      0.16     3.82     4.43 1.00     4510     3273
    ## Intercept[3]        5.25      0.28     4.74     5.84 1.00     4682     3156
    ## Detalle_Victima     0.01      0.03    -0.05     0.07 1.00     4212     3362
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
ord_6 <- brm(Victimario ~ 1 + Detalle_Victimario, data = vic_dets, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_6
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victimario ~ 1 + Detalle_Victimario 
    ##    Data: vic_dets (Number of observations: 2445) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##                    Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]           0.14      0.07    -0.00     0.28 1.00     3815     3213
    ## Intercept[2]           4.12      0.17     3.80     4.45 1.00     4260     3203
    ## Intercept[3]           5.25      0.28     4.73     5.86 1.00     4643     3186
    ## Detalle_Victimario     0.00      0.01    -0.02     0.02 1.00     4042     3131
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
ord_7 <- brm(Victima ~ 1 + Detalle_Victimario, data = vic_dets, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_7
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victima ~ 1 + Detalle_Victimario 
    ##    Data: vic_dets (Number of observations: 2445) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##                    Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]           3.85      0.24     3.40     4.34 1.00     3928     3049
    ## Intercept[2]           5.16      0.31     4.58     5.79 1.00     3717     3291
    ## Intercept[3]           6.89      0.56     5.90     8.06 1.00     4196     3134
    ## Detalle_Victimario     0.07      0.03     0.01     0.13 1.00     4230     3188
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
ord_8 <- brm(Victima ~ 1 + Detalle_Victima, data = vic_dets, family = cumulative)
```

    ## Compiling Stan program...

    ## Start sampling

``` r
ord_8
```

    ##  Family: cumulative 
    ##   Links: mu = logit 
    ## Formula: Victima ~ 1 + Detalle_Victima 
    ##    Data: vic_dets (Number of observations: 2445) 
    ##   Draws: 4 chains, each with iter = 2000; warmup = 1000; thin = 1;
    ##          total post-warmup draws = 4000
    ## 
    ## Regression Coefficients:
    ##                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## Intercept[1]        3.40      0.12     3.18     3.64 1.00     3743     2623
    ## Intercept[2]        4.71      0.21     4.34     5.17 1.00     1616     2367
    ## Intercept[3]        6.44      0.52     5.57     7.57 1.00     1335     1770
    ## Detalle_Victima    -4.78      5.24   -17.67    -0.28 1.01      330      276
    ## 
    ## Further Distributional Parameters:
    ##      Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
    ## disc     1.00      0.00     1.00     1.00   NA       NA       NA
    ## 
    ## Draws were sampled using sampling(NUTS). For each parameter, Bulk_ESS
    ## and Tail_ESS are effective sample size measures, and Rhat is the potential
    ## scale reduction factor on split chains (at convergence, Rhat = 1).

``` r
# PSISLOOCV Comparison
# Compares which model is a good predictor
loo_5 <- loo(ord_5)
loo_6 <- loo(ord_6)
loo_7 <- loo(ord_7)
loo_8 <- loo(ord_8)

loo_5
```

    ## 
    ## Computed from 4000 by 2445 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -1888.3 25.8
    ## p_loo         3.9  0.4
    ## looic      3776.7 51.6
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [1.0, 1.2]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_6
```

    ## 
    ## Computed from 4000 by 2445 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo  -1888.4 25.8
    ## p_loo         4.0  0.3
    ## looic      3776.9 51.5
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [0.9, 1.1]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_7
```

    ## 
    ## Computed from 4000 by 2445 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo   -395.3 36.4
    ## p_loo         4.0  0.7
    ## looic       790.7 72.8
    ## ------
    ## MCSE of elpd_loo is 0.0.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [0.9, 1.2]).
    ## 
    ## All Pareto k estimates are good (k < 0.7).
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_8
```

    ## 
    ## Computed from 4000 by 2445 log-likelihood matrix.
    ## 
    ##          Estimate   SE
    ## elpd_loo   -394.5 36.3
    ## p_loo         3.1  0.6
    ## looic       789.1 72.6
    ## ------
    ## MCSE of elpd_loo is NA.
    ## MCSE and ESS estimates assume MCMC draws (r_eff in [0.2, 0.9]).
    ## 
    ## Pareto k diagnostic values:
    ##                          Count Pct.    Min. ESS
    ## (-Inf, 0.7]   (good)     2431  99.4%   936     
    ##    (0.7, 1]   (bad)         7   0.3%   <NA>    
    ##    (1, Inf)   (very bad)    7   0.3%   <NA>    
    ## See help('pareto-k-diagnostic') for details.

``` r
loo_compare(loo_5, loo_6)
```

    ##       elpd_diff se_diff
    ## ord_5  0.0       0.0   
    ## ord_6 -0.1       0.4

``` r
loo_compare(loo_7, loo_8)
```

    ##       elpd_diff se_diff
    ## ord_8  0.0       0.0   
    ## ord_7 -0.8       2.2

``` r
# Posterior Prediction of Best Model
post <- posterior_predict(ord_5)
plot(loo(ord_5), label_points = TRUE)
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-22-1.png)<!-- -->

``` r
# Visualize best model with loo
pp_check(ord_5, plotfun = "loo_intervals")
```

    ## Using 10 posterior draws for ppc type 'dens_overlay' by default.

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->

``` r
mcmc_acf(ord_5, lags = 5)
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

``` r
mcmc_areas_ridges(ord_5, regex_pars = "^[^(]")
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-25-1.png)<!-- -->

``` r
pairs(ord_5, regex_pars = "^[^pl]")
```

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-26-1.png)<!-- -->

``` r
plot(marginal_effects(ord_5), points = TRUE)
```

    ## Ignoring unknown labels:
    ## • fill : "NA"
    ## • colour : "NA"
    ## Ignoring unknown labels:
    ## • fill : "NA"
    ## • colour : "NA"

![](Bayesian_Regression_Analysis_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->
