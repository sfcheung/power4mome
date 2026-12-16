# Difficult Cases for Optimization (Internal)

## NOTE

This article is for internal testing of the printout.

``` r

library(power4mome)
options(power4mome.bz = TRUE)
```

``` r

mod <-
"
m ~ x
y ~ m + x
"
```

``` r

mod_es <-
"
m ~ x: m
y ~ m: s
y ~ x: s
"
```

``` r

out <- power4test(nrep = 2,
                  model = mod,
                  pop_es = mod_es,
                  n = 50000,
                  iseed = 1234)
```

``` r

print(out,
      data_long = TRUE)
#> 
#> ===================== Package Information =====================
#> 
#> Created by power4mome 0.3.0 
#> Supporting packages:
#> - lavaan 0.7.4 
#> - manymome 0.3.8.3 
#> - lmhelprs 0.4.5.9 
#> 
#> ====================== Model Information ======================
#> 
#> == Model on Factors/Variables ==
#> 
#> m ~ x
#> y ~ m + x
#> 
#> == Model on Variables/Indicators ==
#> 
#> m ~ x
#> y ~ m + x
#> 
#> 
#> ====== Population Values ======
#> 
#> Regressions:
#>                    Population
#>   m ~                        
#>     x                 0.300  
#>   y ~                        
#>     m                 0.100  
#>     x                 0.100  
#> 
#> Variances:
#>                    Population
#>    .m                 0.910  
#>    .y                 0.974  
#>     x                 1.000  
#> 
#> (Computing indirect effects for 2 paths ...)
#> 
#> == Population Conditional/Indirect Effect(s) ==
#> 
#> == Indirect Effect(s) ==
#> 
#>               ind
#> x -> m -> y 0.030
#> x -> y      0.100
#> 
#>  - The 'ind' column shows the indirect effect(s).
#>  
#> ======================= Data Information =======================
#> 
#> Number of Replications:  2 
#> Sample Sizes:  50000 
#> 
#> ==== Descriptive Statistics ====
#> 
#>   vars     n mean sd skew kurtosis se
#> m    1 1e+05 0.00  1 0.01     0.03  0
#> y    2 1e+05 0.01  1 0.01     0.00  0
#> x    3 1e+05 0.00  1 0.01     0.01  0
#> 
#> ===== Parameter Estimates Based on All 2 Samples Combined =====
#> 
#> Total Sample Size: 100000 
#> 
#> ==== Standardized Estimates ====
#> 
#> Variances and error variances omitted.
#> 
#> Regressions:
#>                     est.std
#>   m ~                      
#>     x                 0.301
#>   y ~                      
#>     m                 0.095
#>     x                 0.101
#> 
#> 
#> ==================== Extra Element(s) Found ====================
#> 
#> - fit
#> 
#> === Element(s) of the First Dataset ===
#> 
#> ============ <fit> ============
#> 
#> lavaan 0.7-4 ended normally after 1 iteration
#> 
#>   Estimator                                         ML
#>   Optimization method                           NLMINB
#>   Number of model parameters                         5
#> 
#>   Number of observations                         50000
#> 
#> Model Test User Model:
#>                                                       
#>   Test statistic                                 0.000
#>   Degrees of freedom                                 0
#>                                                       
#>   Browne's residual (NT model-based) test             
#>   Test statistic                                 0.000
#>   Degrees of freedom                                 0
```

``` r

out <- power4test(nrep = 200,
                  model = mod,
                  pop_es = mod_es,
                  n = 50,
                  R = 1000,
                  ci_type = "mc",
                  test_fun = test_indirect_effect,
                  test_args = list(x = "x",
                                   m = "m",
                                   y = "y",
                                   mc_ci = TRUE),
                  iseed = 2345,
                  parallel = TRUE)
```

``` r

print(out,
      test_long = TRUE)
#> 
#> ===================== Package Information =====================
#> 
#> Created by power4mome 0.3.0 
#> Supporting packages:
#> - lavaan 0.7.4 
#> - manymome 0.3.8.3 
#> - lmhelprs 0.4.5.9 
#> 
#> ====================== Model Information ======================
#> 
#> == Model on Factors/Variables ==
#> 
#> m ~ x
#> y ~ m + x
#> 
#> == Model on Variables/Indicators ==
#> 
#> m ~ x
#> y ~ m + x
#> 
#> 
#> ====== Population Values ======
#> 
#> Regressions:
#>                    Population
#>   m ~                        
#>     x                 0.300  
#>   y ~                        
#>     m                 0.100  
#>     x                 0.100  
#> 
#> Variances:
#>                    Population
#>    .m                 0.910  
#>    .y                 0.974  
#>     x                 1.000  
#> 
#> (Computing indirect effects for 2 paths ...)
#> 
#> == Population Conditional/Indirect Effect(s) ==
#> 
#> == Indirect Effect(s) ==
#> 
#>               ind
#> x -> m -> y 0.030
#> x -> y      0.100
#> 
#>  - The 'ind' column shows the indirect effect(s).
#>  
#> ======================= Data Information =======================
#> 
#> Number of Replications:  200 
#> Sample Sizes:  50 
#> 
#> Call print with 'data_long = TRUE' for further information.
#> 
#> ==================== Extra Element(s) Found ====================
#> 
#> - fit
#> - mc_out
#> 
#> === Element(s) of the First Dataset ===
#> 
#> ============ <fit> ============
#> 
#> lavaan 0.7-4 ended normally after 1 iteration
#> 
#>   Estimator                                         ML
#>   Optimization method                           NLMINB
#>   Number of model parameters                         5
#> 
#>   Number of observations                            50
#> 
#> Model Test User Model:
#>                                                       
#>   Test statistic                                 0.000
#>   Degrees of freedom                                 0
#>                                                       
#>   Browne's residual (NT model-based) test             
#>   Test statistic                                 0.000
#>   Degrees of freedom                                 0
#> 
#> =========== <mc_out> ===========
#> 
#> 
#> == A 'mc_out' class object ==
#> 
#> Number of Monte Carlo replications: 1000 
#> 
#> 
#> =============== <test_indirect: x->m->y> ===============
#> 
#> Mean(s) across replication:
#>   test_label   est   cilo  cihi   sig pvalue
#> 1    x->m->y 0.032 -0.075 0.155 0.090  0.461
#> 
#> - The column 'sig' shows the rejection rates.
#> - If the null hypothesis is false, the rate is the power.
#> - Number of valid replications for rejection rate(s): 200 
#> - Proportion of valid replications for rejection rate(s): 1.000
```

``` r

out_n <- n_from_power(out,
                      what = "ub",
                      seed = 4567)
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  ub   (Upper bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> Initial interval: [50, 100] 
#> 
#> 
#> Do the simulation for the upper bound:
#> 
#> Try x = 100 
#> 
#> Updating the simulation for sample size: 100 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 100: 0.150, 95.0% confidence interval: [0.107,0.206]
#> 
#> Initial interval: [50, 100] 
#> 
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.030 1.000  0.150  0.107  0.206
#> 
#> 
#> == Enter extending interval ...
#> Current interval: [50, 100] 
#> Interval below the solution. Extend the upper bound ...
#> 
#> Try x = 513 
#> 
#> Updating the simulation for sample size: 513 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 513: 0.575, 95.0% confidence interval: [0.506,0.641]
#> 
#> (Extending the interval) Iteration: 1 
#> New interval: [100, 513] 
#> 
#> Try x = 1314 
#> 
#> Updating the simulation for sample size: 1314 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1314: 0.950, 95.0% confidence interval: [0.910,0.973]
#> 
#> (Extending the interval) Iteration: 2 
#> New interval: [513, 1314] 
#> Interval OK.
#> Final extended interval: [513, 1314] 
#> == Exit extending interval ...
#> 
#> Iteration # 1 
#> 
#> Try x = 914 
#> 
#> Updating the simulation for sample size: 914 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 914: 0.835, 95.0% confidence interval: [0.777,0.880]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.030 1.000  0.150  0.107  0.206
#> 3  513 0.029 1.000  0.575  0.506  0.641
#> 4  914 0.030 1.000  0.835  0.777  0.880
#> 5 1314 0.030 1.000  0.950  0.910  0.973
#> 
#> New interval: [513, 914] 
#> Power curve used to find the next x ...
#> Updated x: 726 
#> 
#> Iteration # 2 
#> 
#> Try x = 726 
#> 
#> Updating the simulation for sample size: 726 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 726: 0.740, 95.0% confidence interval: [0.675,0.796]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.030 1.000  0.150  0.107  0.206
#> 3  513 0.029 1.000  0.575  0.506  0.641
#> 4  726 0.031 1.000  0.740  0.675  0.796
#> 5  914 0.030 1.000  0.835  0.777  0.880
#> 6 1314 0.030 1.000  0.950  0.910  0.973
#> 
#> Solution found.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:17:09 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.030 1.000  0.150  0.107  0.206
#> 3  513 0.029 1.000  0.575  0.506  0.641
#> 4  726 0.031 1.000  0.740  0.675  0.796
#> 5  914 0.030 1.000  0.835  0.777  0.880
#> 6 1314 0.030 1.000  0.950  0.910  0.973
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_model, start = power_curve_start, 
#>     lower_bound = lower_bound, upper_bound = upper_bound, nls_args = nls_args, 
#>     nls_control = nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> Nonlinear regression model
#>   model: reject ~ 1 - I(exp((a - x)/b))
#>    data: "(Omitted)"
#>       a       b 
#>   8.549 533.261 
#>  residual sum-of-squares: 0.6583
#> 
#> Algorithm "port", convergence message: relative convergence (4)
#> 
#> 
#> - Final Value: 726 
#> 
#> - Final Estimated Power: 0.7400 
#> - Confidence Interval: [0.6751; 0.7959]
#> - CI Level: 95.00%
```

``` r

out_n
#> Call:
#> power4mome::x_from_power(object = out, x = "n", what = "ub", 
#>     goal = "close_enough", final_nrep = 200, final_R = 1000, 
#>     seed = 4567)
#> Packages Version:
#> - power4mome: 0.3.0
#> - lavaan: 0.7.4
#> - manymome: 0.3.8.3
#> - lmhelprs: 0.4.5.9
#> 
#>                           Setting
#> Predictor(x):         Sample Size
#> Parameter:                    N/A
#> goal:                close_enough
#> what:                          ub
#> algorithm:              bisection
#> Level of confidence:       95.00%
#> Target Power:               0.800
#> 
#> - Final Value of Sample Size (n): 726
#> 
#> - Final Estimated Power (CI): 0.740 [0.675, 0.796]
#> 
#> Call `summary()` for detailed results.
```

``` r

summary(out_n)
#> 
#> ====== x_from_power Results ======
#> 
#> Call:
#> x_from_power(object = out, x = "n", what = "ub", goal = "close_enough", 
#>     final_nrep = 200, final_R = 1000, seed = 4567)
#> 
#> Predictor (x): Sample Size 
#> 
#> - Target Power: 0.800 
#> - Goal: Find 'x' with estimated upper confidence bound close enough to
#>   the target power.
#> 
#> === Major Results ===
#> 
#> - Final Value (Sample Size): 726
#> 
#> - Final Estimated Power: 0.740 
#> - Confidence Interval: [0.675; 0.796]
#> - Level of confidence: 95.0%
#> - Based on 200 replications.
#> 
#> === Technical Information ===
#> 
#> - Algorithm: bisection 
#> - Tolerance for 'close enough': Within 0.02000 of 0.800 
#> - The range of values explored: 50 to 1314 
#> - Time spent in the search: 52.28 secs 
#> - The final crude model for the power-predictor relation:
#> 
#> Model Type: Nonlinear Regression Model 
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_model, start = power_curve_start, 
#>     lower_bound = lower_bound, upper_bound = upper_bound, nls_args = nls_args, 
#>     nls_control = nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> Nonlinear regression model
#>   model: reject ~ 1 - I(exp((a - x)/b))
#>    data: "(Omitted)"
#>       a       b 
#>   8.549 533.261 
#>  residual sum-of-squares: 0.6583
#> 
#> Algorithm "port", convergence message: relative convergence (4)
#> 
#> - Detailed Results:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.030 1.000  0.150  0.107  0.206
#> 3  513 0.029 1.000  0.575  0.506  0.641
#> 4  726 0.031 1.000  0.740  0.675  0.796
#> 5  914 0.030 1.000  0.835  0.777  0.880
#> 6 1314 0.030 1.000  0.950  0.910  0.973
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
```

``` r

plot(out_n)
```

![The Power Curve](x_from_power_for_n_known_difficult_cases_1-1.png)

The Power Curve

``` r

out_n_lb <- n_from_power(out,
                         what = "lb",
                         seed = 2345)
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  lb   (Lower bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> Initial interval: [50, 100] 
#> 
#> 
#> Do the simulation for the upper bound:
#> 
#> Try x = 100 
#> 
#> Updating the simulation for sample size: 100 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 100: 0.110, 95.0% confidence interval: [0.074,0.161]
#> 
#> Initial interval: [50, 100] 
#> 
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.028 1.000  0.110  0.074  0.161
#> 
#> 
#> == Enter extending interval ...
#> Current interval: [50, 100] 
#> Interval below the solution. Extend the upper bound ...
#> 
#> Try x = 1452 
#> 
#> Updating the simulation for sample size: 1452 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1452: 0.960, 95.0% confidence interval: [0.923,0.980]
#> 
#> (Extending the interval) Iteration: 1 
#> New interval: [100, 1452] 
#> Interval OK.
#> Final extended interval: [100, 1452] 
#> == Exit extending interval ...
#> 
#> Iteration # 1 
#> 
#> Try x = 776 
#> 
#> Updating the simulation for sample size: 776 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 776: 0.755, 95.0% confidence interval: [0.691,0.809]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> New interval: [776, 1452] 
#> Power curve used to find the next x ...
#> Updated x: 1043 
#> 
#> Iteration # 2 
#> 
#> Try x = 1043 
#> 
#> Updating the simulation for sample size: 1043 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1043: 0.835, 95.0% confidence interval: [0.777,0.880]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> New interval: [1043, 1452] 
#> Power curve used to find the next x ...
#> Updated x: 1267 
#> 
#> Iteration # 3 
#> 
#> Try x = 1267 
#> 
#> Updating the simulation for sample size: 1267 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1267: 0.930, 95.0% confidence interval: [0.886,0.958]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1267 0.031 1.000  0.930  0.886  0.958
#> 6 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> New interval: [1043, 1267] 
#> Power curve used to find the next x ...
#> Updated x: 1137 
#> 
#> Iteration # 4 
#> 
#> Try x = 1137 
#> 
#> Updating the simulation for sample size: 1137 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1137: 0.890, 95.0% confidence interval: [0.839,0.926]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1137 0.031 1.000  0.890  0.839  0.926
#> 6 1267 0.031 1.000  0.930  0.886  0.958
#> 7 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> New interval: [1043, 1137] 
#> Power curve used to find the next x ...
#> Updated x: 1110 
#> 
#> Iteration # 5 
#> 
#> Try x = 1110 
#> 
#> Updating the simulation for sample size: 1110 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1110: 0.890, 95.0% confidence interval: [0.839,0.926]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1110 0.030 1.000  0.890  0.839  0.926
#> 6 1137 0.031 1.000  0.890  0.839  0.926
#> 7 1267 0.031 1.000  0.930  0.886  0.958
#> 8 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> New interval: [1043, 1110] 
#> Power curve used to find the next x ...
#> Updated x: 1089 
#> 
#> Iteration # 6 
#> 
#> Try x = 1089 
#> 
#> Updating the simulation for sample size: 1089 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 1089: 0.865, 95.0% confidence interval: [0.811,0.906]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1089 0.029 1.000  0.865  0.811  0.906
#> 6 1110 0.030 1.000  0.890  0.839  0.926
#> 7 1137 0.031 1.000  0.890  0.839  0.926
#> 8 1267 0.031 1.000  0.930  0.886  0.958
#> 9 1452 0.030 1.000  0.960  0.923  0.980
#> 
#> - 'nls()' estimation skipped when less than 4 values of predictor examined.
#> Solution found.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:18:21 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1089 0.029 1.000  0.865  0.811  0.906
#> 6 1110 0.030 1.000  0.890  0.839  0.926
#> 7 1137 0.031 1.000  0.890  0.839  0.926
#> 8 1267 0.031 1.000  0.930  0.886  0.958
#> 9 1452 0.030 1.000  0.960  0.923  0.980
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_model, start = power_curve_start, 
#>     lower_bound = lower_bound, upper_bound = upper_bound, nls_args = nls_args, 
#>     nls_control = nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.352292     0.003972  
#> 
#> Degrees of Freedom: 1799 Total (i.e. Null);  1798 Residual
#> Null Deviance:       2191 
#> Residual Deviance: 1274  AIC: 1278
#> 
#> 
#> - Final Value: 1089 
#> 
#> - Final Estimated Power: 0.8650 
#> - Confidence Interval: [0.8107; 0.9055]
#> - CI Level: 95.00%
```

``` r

out_n_lb
#> Call:
#> power4mome::x_from_power(object = out, x = "n", what = "lb", 
#>     goal = "close_enough", final_nrep = 200, final_R = 1000, 
#>     seed = 2345)
#> Packages Version:
#> - power4mome: 0.3.0
#> - lavaan: 0.7.4
#> - manymome: 0.3.8.3
#> - lmhelprs: 0.4.5.9
#> 
#>                           Setting
#> Predictor(x):         Sample Size
#> Parameter:                    N/A
#> goal:                close_enough
#> what:                          lb
#> algorithm:              bisection
#> Level of confidence:       95.00%
#> Target Power:               0.800
#> 
#> - Final Value of Sample Size (n): 1089
#> 
#> - Final Estimated Power (CI): 0.865 [0.811, 0.906]
#> 
#> Call `summary()` for detailed results.
```

``` r

summary(out_n_lb)
#> 
#> ====== x_from_power Results ======
#> 
#> Call:
#> x_from_power(object = out, x = "n", what = "lb", goal = "close_enough", 
#>     final_nrep = 200, final_R = 1000, seed = 2345)
#> 
#> Predictor (x): Sample Size 
#> 
#> - Target Power: 0.800 
#> - Goal: Find 'x' with estimated lower confidence bound close enough to
#>   the target power.
#> 
#> === Major Results ===
#> 
#> - Final Value (Sample Size): 1089
#> 
#> - Final Estimated Power: 0.865 
#> - Confidence Interval: [0.811; 0.906]
#> - Level of confidence: 95.0%
#> - Based on 200 replications.
#> 
#> === Technical Information ===
#> 
#> - Algorithm: bisection 
#> - Tolerance for 'close enough': Within 0.02000 of 0.800 
#> - The range of values explored: 50 to 1452 
#> - Time spent in the search: 1.209 mins 
#> - The final crude model for the power-predictor relation:
#> 
#> Model Type: Logistic Regression 
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_model, start = power_curve_start, 
#>     lower_bound = lower_bound, upper_bound = upper_bound, nls_args = nls_args, 
#>     nls_control = nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.352292     0.003972  
#> 
#> Degrees of Freedom: 1799 Total (i.e. Null);  1798 Residual
#> Null Deviance:       2191 
#> Residual Deviance: 1274  AIC: 1278
#> 
#> - Detailed Results:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1089 0.029 1.000  0.865  0.811  0.906
#> 6 1110 0.030 1.000  0.890  0.839  0.926
#> 7 1137 0.031 1.000  0.890  0.839  0.926
#> 8 1267 0.031 1.000  0.930  0.886  0.958
#> 9 1452 0.030 1.000  0.960  0.923  0.980
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
```

``` r

plot(out_n_lb)
```

![The Power Curve](x_from_power_for_n_known_difficult_cases_2-1.png)

The Power Curve

``` r

n_power_region <- n_region_from_power(out,
                                      seed = 2468)
#> 
#> =========== Phase 1: Upper Bound ===========
#> 
#> Find the approximate region with power significantly below 0.8 ...
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  ub   (Upper bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> Initial interval: [50, 100] 
#> 
#> 
#> Do the simulation for the upper bound:
#> 
#> Try x = 100 
#> 
#> Updating the simulation for sample size: 100 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 100: 0.120, 95.0% confidence interval: [0.082,0.172]
#> 
#> Initial interval: [50, 100] 
#> 
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 
#> 
#> == Enter extending interval ...
#> Current interval: [50, 100] 
#> Interval below the solution. Extend the upper bound ...
#> 
#> Try x = 866 
#> 
#> Updating the simulation for sample size: 866 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 866: 0.840, 95.0% confidence interval: [0.783,0.884]
#> 
#> (Extending the interval) Iteration: 1 
#> New interval: [100, 866] 
#> Interval OK.
#> Final extended interval: [100, 866] 
#> == Exit extending interval ...
#> 
#> Iteration # 1 
#> 
#> Try x = 483 
#> 
#> Updating the simulation for sample size: 483 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 483: 0.585, 95.0% confidence interval: [0.516,0.651]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 3 483 0.031 1.000  0.585  0.516  0.651
#> 4 866 0.030 1.000  0.840  0.783  0.884
#> 
#> New interval: [483, 866] 
#> Power curve used to find the next x ...
#> Updated x: 681 
#> 
#> Iteration # 2 
#> 
#> Try x = 681 
#> 
#> Updating the simulation for sample size: 681 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 681: 0.715, 95.0% confidence interval: [0.649,0.773]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 3 483 0.031 1.000  0.585  0.516  0.651
#> 4 681 0.030 1.000  0.715  0.649  0.773
#> 5 866 0.030 1.000  0.840  0.783  0.884
#> 
#> New interval: [681, 866] 
#> Power curve used to find the next x ...
#> Updated x: 736 
#> 
#> Iteration # 3 
#> 
#> Try x = 736 
#> 
#> Updating the simulation for sample size: 736 
#> Re-simulate the data:
#> Fit the model(s):
#> Generate Monte Carlo estimates:
#> Update the test(s):
#> Update test_indirect: x->m->y :
#> 
#> Estimated power at 736: 0.765, 95.0% confidence interval: [0.702,0.818]
#> - Rejection Rates:
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 3 483 0.031 1.000  0.585  0.516  0.651
#> 4 681 0.030 1.000  0.715  0.649  0.773
#> 5 736 0.030 1.000  0.765  0.702  0.818
#> 6 866 0.030 1.000  0.840  0.783  0.884
#> 
#> - 'nls()' estimation skipped when less than 4 values of predictor examined.
#> Solution found.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:19:07 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 3 483 0.031 1.000  0.585  0.516  0.651
#> 4 681 0.030 1.000  0.715  0.649  0.773
#> 5 736 0.030 1.000  0.765  0.702  0.818
#> 6 866 0.030 1.000  0.840  0.783  0.884
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_model, start = power_curve_start, 
#>     lower_bound = lower_bound, upper_bound = upper_bound, nls_args = nls_args, 
#>     nls_control = nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.334957     0.004854  
#> 
#> Degrees of Freedom: 1199 Total (i.e. Null);  1198 Residual
#> Null Deviance:       1662 
#> Residual Deviance: 1180  AIC: 1184
#> 
#> 
#> - Final Value: 736 
#> 
#> - Final Estimated Power: 0.7650 
#> - Confidence Interval: [0.7016; 0.8184]
#> - CI Level: 95.00%
#> 
#> =========== Phase 2: Lower Bound ===========
#> 
#> Find the approximate region with power significantly above 0.8 ...
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  lb   (Lower bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> --- Solution Already Found ---
#> 
#> Solution already found in the object. Search will be skipped.
#> - 'nls()' estimation skipped when less than 4 values of predictor examined.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:19:08 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>     n   est   p.v reject r.cilo r.cihi
#> 1  50 0.032 1.000  0.090  0.058  0.138
#> 2 100 0.027 1.000  0.120  0.082  0.172
#> 3 483 0.031 1.000  0.585  0.516  0.651
#> 4 681 0.030 1.000  0.715  0.649  0.773
#> 5 736 0.030 1.000  0.765  0.702  0.818
#> 6 866 0.030 1.000  0.840  0.783  0.884
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_curve_args$power_model, 
#>     start = power_curve_args$start, lower_bound = power_curve_args$lower_bound, 
#>     upper_bound = power_curve_args$upper_bound, nls_args = power_curve_args$nls_args, 
#>     nls_control = power_curve_args$nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.334957     0.004854  
#> 
#> Degrees of Freedom: 1199 Total (i.e. Null);  1198 Residual
#> Null Deviance:       1662 
#> Residual Deviance: 1180  AIC: 1184
#> 
#> 
#> - Final Value: 866 
#> 
#> - Final Estimated Power: 0.8400 
#> - Confidence Interval: [0.7829; 0.8843]
#> - CI Level: 95.00%
n_power_region
#> Call:
#> n_region_from_power(object = out, seed = 2468)
#> Packages Version:
#> - power4mome: 0.3.0
#> - lavaan: 0.7.4
#> - manymome: 0.3.8.3
#> - lmhelprs: 0.4.5.9
#> 
#>                      Setting                                      
#> Predictor(x)         Sample Size                                  
#> Goal:                Power significantly below or above the target
#> algorithm:           bisection                                    
#> Level of confidence: 95.00%                                       
#> Target Power:        0.800                                        
#> 
#> Solution: 
#> 
#> Approximate region of sample sizes with power:
#> - not significantly different from 0.800: 736 to 866
#> - significantly lower than 0.800: 736
#> - significantly higher than 0.800: 866
#> 
#> Confidence intervals of the estimated power:
#> - for the lower bound (736): [0.702, 0.818]
#> - for the upper bound (866): [0.783, 0.884]
#> 
#> Call `summary()` for detailed results.
```

``` r

plot(n_power_region)
```

![The Power Curve
(Region)](x_from_power_for_n_known_difficult_cases_3-1.png)

The Power Curve (Region)

``` r

n_power_region2 <- n_region_from_power(out_n_lb,
                                      seed = 24680)
#> 
#> =========== Phase 1: Upper Bound ===========
#> 
#> Find the approximate region with power significantly below 0.8 ...
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  ub   (Upper bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> --- Solution Already Found ---
#> 
#> Solution already found in the object. Search will be skipped.
#> - 'nls()' estimation skipped when less than 4 values of predictor examined.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:19:09 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1089 0.029 1.000  0.865  0.811  0.906
#> 6 1110 0.030 1.000  0.890  0.839  0.926
#> 7 1137 0.031 1.000  0.890  0.839  0.926
#> 8 1267 0.031 1.000  0.930  0.886  0.958
#> 9 1452 0.030 1.000  0.960  0.923  0.980
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_curve_args$power_model, 
#>     start = power_curve_args$start, lower_bound = power_curve_args$lower_bound, 
#>     upper_bound = power_curve_args$upper_bound, nls_args = power_curve_args$nls_args, 
#>     nls_control = power_curve_args$nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.352292     0.003972  
#> 
#> Degrees of Freedom: 1799 Total (i.e. Null);  1798 Residual
#> Null Deviance:       2191 
#> Residual Deviance: 1274  AIC: 1278
#> 
#> 
#> - Final Value: 776 
#> 
#> - Final Estimated Power: 0.7550 
#> - Confidence Interval: [0.6910; 0.8094]
#> - CI Level: 95.00%
#> 
#> =========== Phase 2: Lower Bound ===========
#> 
#> Find the approximate region with power significantly above 0.8 ...
#> 
#> --- Setting ---
#> 
#> Algorithm:  bisection 
#> Goal:  close_enough 
#> What:  lb   (Lower bound of the confidence interval) 
#> 
#> --- Progress  ---
#> 
#> - Set 'progress = FALSE' to suppress displaying the progress.
#> - Set 'simulation progress = FALSE' to suppress displaying the progress
#>   in the simulation.
#> 
#> --- Solution Already Found ---
#> 
#> Solution already found in the object. Search will be skipped.
#> - 'nls()' estimation skipped when less than 4 values of predictor examined.
#> 
#> ========== Final Stage ==========
#> 
#> - Start at 2026-12-15 20:19:10 
#> - Rejection Rates:
#> 
#> [test]: test_indirect: x->m->y 
#> [test_label]: x->m->y 
#>      n   est   p.v reject r.cilo r.cihi
#> 1   50 0.032 1.000  0.090  0.058  0.138
#> 2  100 0.028 1.000  0.110  0.074  0.161
#> 3  776 0.030 1.000  0.755  0.691  0.809
#> 4 1043 0.029 1.000  0.835  0.777  0.880
#> 5 1089 0.029 1.000  0.865  0.811  0.906
#> 6 1110 0.030 1.000  0.890  0.839  0.926
#> 7 1137 0.031 1.000  0.890  0.839  0.926
#> 8 1267 0.031 1.000  0.930  0.886  0.958
#> 9 1452 0.030 1.000  0.960  0.923  0.980
#> Notes:
#> - n: The sample size in a trial.
#> - p.v: The proportion of valid replications.
#> - est: The mean of the estimates in a test across replications.
#> - reject: The proportion of 'significant' replications, that is, the
#>   rejection rate. If the null hypothesis is true, this is the Type I
#>   error rate. If the null hypothesis is false, this is the power.
#> - r.cilo,r.cihi: The confidence interval of the rejection rate, based
#>   on Wilson's (1927) method.
#> - Refer to the tests for the meanings of other columns.
#> 
#> - Estimated Power Curve:
#> 
#> Call:
#> power_curve(object = by_x_1, formula = power_curve_args$power_model, 
#>     start = power_curve_args$start, lower_bound = power_curve_args$lower_bound, 
#>     upper_bound = power_curve_args$upper_bound, nls_args = power_curve_args$nls_args, 
#>     nls_control = power_curve_args$nls_control, verbose = progress)
#> 
#> Predictor: n (Sample Size)
#> 
#> Model:
#> 
#> Call:  stats::glm(formula = reject ~ x, family = "binomial", data = reject1)
#> 
#> Coefficients:
#> (Intercept)            x  
#>   -2.352292     0.003972  
#> 
#> Degrees of Freedom: 1799 Total (i.e. Null);  1798 Residual
#> Null Deviance:       2191 
#> Residual Deviance: 1274  AIC: 1278
#> 
#> 
#> - Final Value: 1089 
#> 
#> - Final Estimated Power: 0.8650 
#> - Confidence Interval: [0.8107; 0.9055]
#> - CI Level: 95.00%
n_power_region2
#> Call:
#> n_region_from_power(object = out_n_lb, seed = 24680)
#> Packages Version:
#> - power4mome: 0.3.0
#> - lavaan: 0.7.4
#> - manymome: 0.3.8.3
#> - lmhelprs: 0.4.5.9
#> 
#>                      Setting                                      
#> Predictor(x)         Sample Size                                  
#> Goal:                Power significantly below or above the target
#> algorithm:           bisection                                    
#> Level of confidence: 95.00%                                       
#> Target Power:        0.800                                        
#> 
#> Solution: 
#> 
#> Approximate region of sample sizes with power:
#> - not significantly different from 0.800: 776 to 1089
#> - significantly lower than 0.800: 776
#> - significantly higher than 0.800: 1089
#> 
#> Confidence intervals of the estimated power:
#> - for the lower bound (776): [0.691, 0.809]
#> - for the upper bound (1089): [0.811, 0.906]
#> 
#> Call `summary()` for detailed results.
```

``` r

plot(n_power_region2)
```

![The Power Curve (Region) Version
2](x_from_power_for_n_known_difficult_cases_4-1.png)

The Power Curve (Region) Version 2
