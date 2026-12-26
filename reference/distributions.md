# Distributions that can be drawn

Distributions that can be drawn

## Usage

``` r
distributions()
```

## Value

A data frame: the name to type, other names accepted, and the parameters
in the order they are read when unnamed.

## Examples

``` r
distributions()
#>                      name                              also
#> 1               bernoulli                              bern
#> 2                    beta                                  
#> 3               beta_mean                                  
#> 4               beta_mode                                  
#> 5                binomial                             binom
#> 6             categorical                               cat
#> 7                  cauchy                                  
#> 8             chi_squared                 chisq, chi_square
#> 9                   decov                                  
#> 10              dirichlet                             dirch
#> 11            exponential                               exp
#> 12       exponential_mean                                  
#> 13                   flat                          improper
#> 14                  gamma                                  
#> 15             gamma_mean                                  
#> 16       gamma_mean_shape                                  
#> 17             gamma_mode                                  
#> 18              geometric                              geom
#> 19         geometric_mean                                  
#> 20            half_cauchy                        halfcauchy
#> 21            half_normal                        halfnormal
#> 22                 half_t                    half_student_t
#> 23          inverse_gamma                         inv_gamma
#> 24                laplace                double_exponential
#> 25                    lkj                          lkj_corr
#> 26               logistic                                  
#> 27              lognormal                             lnorm
#> 28            multinomial                                  
#> 29              mv_normal              mvnorm, multi_normal
#> 30      negative_binomial neg_binomial, negbinomial, nbinom
#> 31 negative_binomial_prob                                  
#> 32                 normal                    gaussian, norm
#> 33                ordinal                           ordered
#> 34          ordinal_logit                  ordered_logistic
#> 35                 pareto                                  
#> 36                poisson                              pois
#> 37            skew_normal                                  
#> 38              student_t                        t, student
#> 39                uniform                              unif
#> 40              von_mises                                  
#> 41                weibull                                  
#> 42           weibull_mean                                  
#> 43           weibull_rate                                  
#> 44                wishart                              wish
#> 45           wishart_rate                                  
#>                                     parameters
#> 1                                         prob
#> 2                                         a, b
#> 3                          mean, concentration
#> 4                          mode, concentration
#> 5                                   size, prob
#> 6                                         prob
#> 7                                     mean, sd
#> 8                                           df
#> 9  regularization, concentration, shape, scale
#> 10                                           a
#> 11                                        rate
#> 12                                        mean
#> 13                                            
#> 14                                 shape, rate
#> 15                                    mean, sd
#> 16                                 mean, shape
#> 17                                    mode, sd
#> 18                                        prob
#> 19                                        mean
#> 20                                          sd
#> 21                                          sd
#> 22                                      df, sd
#> 23                                shape, scale
#> 24                                    mean, sd
#> 25                                         eta
#> 26                                    mean, sd
#> 27                                    mean, sd
#> 28                                  size, prob
#> 29                                   mean, cov
#> 30                                  mean, size
#> 31                                  prob, size
#> 32                                    mean, sd
#> 33                         mean, sd, cutpoints
#> 34                         mean, sd, cutpoints
#> 35                                  shape, low
#> 36                                        rate
#> 37                              mean, sd, skew
#> 38                                df, mean, sd
#> 39                                   low, high
#> 40                         mean, concentration
#> 41                                shape, scale
#> 42                                 mean, shape
#> 43                                 shape, rate
#> 44                                   scale, df
#> 45                                    rate, df
```
