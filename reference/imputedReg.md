# Make a multiple imputed model

Make a multiple imputed model

## Usage

``` r
imputedReg(fit, data = NULL, m = 20, seed = 1234, digits = 2, mode = 1, ...)
```

## Arguments

- fit:

  An object of class lm, glm, coxph or survreg

- data:

  a data.frame

- m:

  Number of multiple imputations. The default is m=20.

- seed:

  An integer that is used as argument by the set.seed() for offsetting
  the random number generator.

- digits:

  Integer indicating the number of decimal place

- mode:

  integer indicating summary mode of class survreg

- ...:

  Further argument to be passed to mice

## Value

An object of class "imputedReg" which inherits from the class
"data.frame"

## Examples

``` r
data(cancer,package="survival")
fit=glm(status~rx+sex+age+obstruct+nodes,data=colon,family="binomial")
imputedReg(fit)
#> Warning: Number of logged events: 1
#>            id     estimate   std.error  statistic       df      p.value
#> 1 (Intercept) -0.650788202 0.281974732 -2.3079664 1840.194 2.111144e-02
#> 2       rxLev -0.047883080 0.118227541 -0.4050078 1847.652 6.855186e-01
#> 3   rxLev+5FU -0.617896462 0.120629223 -5.1222784 1845.750 3.333877e-07
#> 4         sex -0.034411665 0.098192167 -0.3504522 1847.302 7.260393e-01
#> 5         age  0.002073441 0.004171462  0.4970538 1845.536 6.192104e-01
#> 6    obstruct  0.306547111 0.123595913  2.4802366 1844.943 1.321814e-02
#> 7       nodes  0.192135548 0.018134035 10.5953005 1661.001 1.988785e-25
#>       conf.low   conf.high        OR     lower     upper
#> 1 -1.203812262 -0.09776414 0.5216345 0.3000482 0.9068628
#> 2 -0.279756697  0.18399054 0.9532452 0.7559676 1.2020044
#> 3 -0.854480535 -0.38131239 0.5390772 0.4255042 0.6829645
#> 4 -0.226990953  0.15816762 0.9661737 0.7969280 1.1713625
#> 5 -0.006107841  0.01025472 1.0020756 0.9939108 1.0103075
#> 6  0.064144547  0.54894967 1.3587255 1.0662465 1.7314335
#> 7  0.156567575  0.22770352 1.2118348 1.1694898 1.2557130
#>                      stats
#> 1 0.52 (0.30-0.91, p=.021)
#> 2 0.95 (0.76-1.20, p=.686)
#> 3 0.54 (0.43-0.68, p<.001)
#> 4 0.97 (0.80-1.17, p=.726)
#> 5 1.00 (0.99-1.01, p=.619)
#> 6 1.36 (1.07-1.73, p=.013)
#> 7 1.21 (1.17-1.26, p<.001)
# \donttest{
library(survival)
fit=coxph(Surv(time,status)~rx+age+sex+nodes+obstruct+perfor,data=colon)
imputedReg(fit)
#>          id     estimate   std.error  statistic       df      p.value
#> 1     rxLev -0.047137847 0.077143076 -0.6110444 910.2563 5.413227e-01
#> 2 rxLev+5FU -0.439312116 0.084162660 -5.2197984 909.8340 2.219797e-07
#> 3       age  0.001434845 0.002781016  0.5159426 909.7157 6.060199e-01
#> 4       sex -0.069094035 0.066453452 -1.0397358 910.5977 2.987386e-01
#> 5     nodes  0.087399839 0.006260153 13.9612946 897.7065 3.117575e-40
#> 6  obstruct  0.241040185 0.081493352  2.9577896 910.3222 3.178661e-03
#> 7    perfor  0.211124083 0.181819752  1.1611724 910.9518 2.458760e-01
#>       conf.low    conf.high        HR     lower     upper
#> 1 -0.198536807  0.104261113 0.9539559 0.8199296 1.1098902
#> 2 -0.604487628 -0.274136604 0.6444796 0.5463543 0.7602282
#> 3 -0.004023109  0.006892799 1.0014359 0.9959850 1.0069166
#> 4 -0.199513757  0.061325688 0.9332389 0.8191290 1.0632451
#> 5  0.075113600  0.099686078 1.0913330 1.0780066 1.1048240
#> 6  0.081103504  0.400976866 1.2725722 1.0844831 1.4932827
#> 7 -0.145710191  0.567958357 1.2350656 0.8644082 1.7646606
#>                      stats
#> 1 0.95 (0.82-1.11, p=.541)
#> 2 0.64 (0.55-0.76, p<.001)
#> 3 1.00 (1.00-1.01, p=.606)
#> 4 0.93 (0.82-1.06, p=.299)
#> 5 1.09 (1.08-1.10, p<.001)
#> 6 1.27 (1.08-1.49, p=.003)
#> 7 1.24 (0.86-1.76, p=.246)
fit=survreg(Surv(time,status)~rx+age+sex+nodes+obstruct+perfor,data=colon)
imputedReg(fit)
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#>            id     estimate   std.error   statistic       df       p.value
#> 1 (Intercept)  8.506290262 0.222595490  38.2141177 1843.692 7.825546e-236
#> 2       rxLev  0.070581090 0.091877396   0.7682095 1845.311  4.424610e-01
#> 3   rxLev+5FU  0.559427812 0.100790809   5.5503852 1844.405  3.263704e-08
#> 4         age -0.002116362 0.003325038  -0.6364926 1843.484  5.245344e-01
#> 5         sex  0.072368710 0.079165830   0.9141407 1845.973  3.607623e-01
#> 6       nodes -0.112096027 0.007692789 -14.5715710 1832.088  1.364382e-45
#> 7    obstruct -0.282026554 0.097354978  -2.8968889 1845.034  3.813250e-03
#> 8      perfor -0.276582612 0.216696716  -1.2763581 1846.884  2.019894e-01
#> 9  Log(scale)  0.174809189 0.029391002   5.9477112 1844.432  3.245275e-09
#>       conf.low    conf.high          ETR        lower        upper
#> 1  8.069724520  8.942856004 4945.7814621 3196.2212139 7653.0229398
#> 2 -0.109613488  0.250775668    1.0731316    0.8961805    1.2850218
#> 3  0.361751736  0.757103888    1.7496711    1.4358424    2.1320925
#> 4 -0.008637598  0.004404874    0.9978859    0.9913996    1.0044146
#> 5 -0.082895268  0.227632688    1.0750517    0.9204475    1.2556240
#> 6 -0.127183584 -0.097008469    0.8939584    0.8805720    0.9075483
#> 7 -0.472964060 -0.091089048    0.7542537    0.6231525    0.9129364
#> 8 -0.701578890  0.148413667    0.7583710    0.4958019    1.1599926
#> 9  0.117166058  0.232452320    1.1910189    1.1243061    1.2616903
#>                               stats
#> 1 4945.78 (3196.22-7653.02, p<.001)
#> 2          1.07 (0.90-1.29, p=.442)
#> 3          1.75 (1.44-2.13, p<.001)
#> 4          1.00 (0.99-1.00, p=.525)
#> 5          1.08 (0.92-1.26, p=.361)
#> 6          0.89 (0.88-0.91, p<.001)
#> 7          0.75 (0.62-0.91, p=.004)
#> 8          0.76 (0.50-1.16, p=.202)
#> 9          1.19 (1.12-1.26, p<.001)
imputedReg(fit,mode=2)
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#> Warning: The `exponentiate` argument is not supported in the `tidy()` method for `survreg` objects and will be ignored.
#>            id     estimate   std.error   statistic       df       p.value
#> 1 (Intercept)  8.506290262 0.222595490  38.2141177 1843.692 7.825546e-236
#> 2       rxLev  0.070581090 0.091877396   0.7682095 1845.311  4.424610e-01
#> 3   rxLev+5FU  0.559427812 0.100790809   5.5503852 1844.405  3.263704e-08
#> 4         age -0.002116362 0.003325038  -0.6364926 1843.484  5.245344e-01
#> 5         sex  0.072368710 0.079165830   0.9141407 1845.973  3.607623e-01
#> 6       nodes -0.112096027 0.007692789 -14.5715710 1832.088  1.364382e-45
#> 7    obstruct -0.282026554 0.097354978  -2.8968889 1845.034  3.813250e-03
#> 8      perfor -0.276582612 0.216696716  -1.2763581 1846.884  2.019894e-01
#> 9  Log(scale)  0.174809189 0.029391002   5.9477112 1844.432  3.245275e-09
#>       conf.low    conf.high         HR       lower        upper
#> 1  8.069724520  8.942856004 0.00077266 0.001116106 0.0005348988
#> 2 -0.109613488  0.250775668 0.94227578 1.096735509 0.8095695337
#> 3  0.361751736  0.757103888 0.62421515 0.737316162 0.5284633263
#> 4 -0.008637598  0.004404874 1.00178441 1.007302821 0.9962962241
#> 5 -0.082895268  0.227632688 0.94085789 1.072326627 0.8255074091
#> 6 -0.127183584 -0.097008469 1.09903149 1.113089008 1.0851515133
#> 7 -0.472964060 -0.091089048 1.26817424 1.489474534 1.0797538731
#> 8 -0.701578890  0.148413667 1.26237176 1.805807372 0.8824764348
#> 9  0.117166058  0.232452320 0.86307068 0.906014192 0.8221626087
#>                      stats
#> 1 0.00 (0.00-0.00, p<.001)
#> 2 0.94 (1.10-0.81, p=.442)
#> 3 0.62 (0.74-0.53, p<.001)
#> 4 1.00 (1.01-1.00, p=.525)
#> 5 0.94 (1.07-0.83, p=.361)
#> 6 1.10 (1.11-1.09, p<.001)
#> 7 1.27 (1.49-1.08, p=.004)
#> 8 1.26 (1.81-0.88, p=.202)
#> 9 0.86 (0.91-0.82, p<.001)
# }
```
