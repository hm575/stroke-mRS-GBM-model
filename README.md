Example application of the GBM model to predict Modified Rankin Score
================
Havell Markus

## Load packages

``` r
library("dplyr")
library("data.table")
library("caret")
```

## Load example data

- Each column represents a feature
- Gender; 1=male,0=females
- mRS_binary; 1=mRS≤2, 2=mRS≥3
- Race and ethnicity are also encoded into individual binary vectors
- Remaining columns are ICD-10 codes (e.g., `a419` = A41.9, `e11319` =
  E11.319)

``` r
load("example_data.RData")
head(example_data)
```

    ##      gender age a419 b9620 d62 d649 d689 d696 d72829 e039 e11319 e1142 e1165
    ## [1,]      1  74    0     0   0    0    0    0      0    0      0     0     0
    ## [2,]      1  89    0     0   0    0    0    0      1    1      0     0     0
    ## [3,]      1  85    0     0   0    0    0    0      0    1      0     0     0
    ## [4,]      1  51    0     0   0    0    0    0      0    0      0     0     0
    ## [5,]      0  85    0     0   0    0    0    0      0    0      0     0     0
    ## [6,]      1  40    0     0   0    0    0    0      0    0      0     0     0
    ##      e119 e43 e46 e559 e669 e7211 e7800 e785 e8339 e8342 e8351 e870 e871 e872
    ## [1,]    0   0   0    0    0     0     0    0     0     0     0    0    1    0
    ## [2,]    1   0   0    0    0     0     0    1     0     0     0    0    0    0
    ## [3,]    0   0   0    0    0     0     0    1     0     0     0    0    0    0
    ## [4,]    0   0   0    0    0     0     0    0     0     0     0    0    0    0
    ## [5,]    1   0   0    0    0     0     0    0     0     0     0    0    0    0
    ## [6,]    0   0   0    0    0     0     0    1     0     0     0    0    0    0
    ##      e873 e875 e876 f0280 f0390 f05 f419 g20 g2581 g40909 g43909 g459 g460
    ## [1,]    0    0    1     0     0   0    0   0     0      0      0    0    0
    ## [2,]    0    0    0     0     0   0    0   1     0      0      0    0    0
    ## [3,]    0    0    0     0     1   0    0   0     0      0      0    0    0
    ## [4,]    0    0    0     0     0   0    0   0     0      0      0    0    0
    ## [5,]    0    0    0     0     0   0    0   0     0      0      0    0    0
    ## [6,]    0    0    0     0     0   0    1   0     0      0      0    0    0
    ##      g4733 g8101 g8104 g8190 g8191 g8194 g911 g919 g9340 g9341 g9349 g935 g936
    ## [1,]     0     0     0     1     0     0    0    0     1     0     0    0    0
    ## [2,]     0     0     0     0     1     0    0    0     0     0     0    0    0
    ## [3,]     0     0     0     0     0     0    0    0     0     0     0    0    0
    ## [4,]     0     0     0     0     0     0    0    0     0     0     0    0    0
    ## [5,]     0     0     0     0     0     0    0    0     0     0     0    0    0
    ## [6,]     0     0     0     0     0     0    0    0     0     0     0    0    0
    ##      h532 h53462 h538 h547 i10 i110 i120 i130 i161 i214 i21a1 i248 i2720 i429
    ## [1,]    0      0    0    0   0    0    0    0    0    1     0    0     0    0
    ## [2,]    0      0    0    0   0    0    0    0    0    0     0    0     0    0
    ## [3,]    0      0    0    0   1    0    0    0    0    0     0    0     0    0
    ## [4,]    0      0    0    0   0    0    0    0    0    0     0    0     0    0
    ## [5,]    0      0    0    0   1    0    0    0    0    0     0    0     0    0
    ## [6,]    0      0    0    0   0    0    0    0    0    0     0    0     0    0
    ##      i471 i472 i4891 i5020 i5023 i608 i610 i611 i614 i615 i618 i619 i629 i6322
    ## [1,]    0    0     0     0     0    0    0    0    0    0    0    0    0     0
    ## [2,]    0    0     1     0     0    0    0    0    0    0    0    0    0     0
    ## [3,]    0    0     1     0     0    0    0    0    0    0    0    1    0     0
    ## [4,]    0    0     0     0     0    0    0    0    0    0    0    0    1     0
    ## [5,]    0    0     0     0     0    0    0    0    0    0    0    0    0     0
    ## [6,]    0    0     0     0     0    0    0    0    0    0    0    0    0     0
    ##      i63311 i63312 i6340 i63411 i63412 i6349 i63511 i63512 i6381 i6389 i639
    ## [1,]      1      0     0      0      0     0      0      0     0     0    0
    ## [2,]      0      0     0      0      0     0      0      0     0     0    0
    ## [3,]      0      0     0      0      0     0      0      0     0     0    1
    ## [4,]      0      0     0      0      0     0      0      0     0     0    0
    ## [5,]      0      0     0      0      0     0      0      0     0     0    0
    ## [6,]      0      0     0      0      0     0      0      0     0     0    0
    ##      i6523 i672 i6789 i69320 i69322 i69351 i69354 i69359 i69391 i69392 i7771
    ## [1,]     0    0     0      0      0      0      0      0      0      0     0
    ## [2,]     0    0     0      0      0      0      0      0      0      0     0
    ## [3,]     0    0     0      0      0      0      0      0      0      0     0
    ## [4,]     0    0     0      0      0      0      0      0      0      0     0
    ## [5,]     0    0     0      0      0      0      0      0      0      0     0
    ## [6,]     0    0     0      0      0      0      0      0      0      0     0
    ##      i779 i959 j189 j690 j811 j90 j9600 j9601 j9602 j9811 k219 k5900 k592 m1990
    ## [1,]    0    0    0    0    0   0     1     0     0     0    0     0    0     0
    ## [2,]    0    0    0    0    0   0     0     0     0     0    1     0    0     0
    ## [3,]    0    0    0    0    0   0     1     0     0     0    0     0    0     0
    ## [4,]    0    0    0    0    0   0     0     0     0     0    0     0    0     0
    ## [5,]    0    0    0    0    0   0     0     0     0     0    0     0    0     0
    ## [6,]    0    0    0    0    0   0     0     0     0     0    0     0    0     0
    ##      m6281 m810 n170 n179 n184 n186 n319 n390 n400 r0902 r1310 r1311 r1312 r200
    ## [1,]     0    0    0    1    0    0    0    1    0     0     1     0     0    0
    ## [2,]     0    0    0    1    0    0    0    0    0     0     0     0     0    0
    ## [3,]     0    0    0    0    0    0    0    1    0     0     0     0     0    0
    ## [4,]     0    0    0    0    0    0    0    0    0     0     0     0     0    0
    ## [5,]     0    0    0    0    0    0    0    0    0     0     0     0     0    0
    ## [6,]     0    0    0    0    0    0    0    0    0     0     0     0     0    0
    ##      r202 r260 r278 r29810 r32 r339 r4020 r410 r414 r42 r4701 r471 r51 r569
    ## [1,]    0    0    0      0   0    0     0    0    0   0     1    0   0    0
    ## [2,]    0    0    0      0   0    0     0    0    0   0     0    1   0    0
    ## [3,]    0    0    0      0   0    0     0    0    0   0     1    0   0    0
    ## [4,]    0    0    0      0   0    0     0    0    0   0     0    0   0    0
    ## [5,]    0    0    0      1   0    0     0    0    0   0     0    0   0    0
    ## [6,]    0    0    0      0   0    0     0    0    0   0     0    0   0    0
    ##      r6521 r7303 r739 r7881 z20822 z515 z66 z7902 z7951 z7982 z7984 z79899 z823
    ## [1,]     0     0    0     0      0    0   1     0     0     0     0      0    0
    ## [2,]     0     0    0     0      0    0   0     0     0     0     0      0    0
    ## [3,]     0     0    0     0      0    0   0     0     0     1     0      0    0
    ## [4,]     0     0    0     0      0    0   0     0     0     0     0      0    0
    ## [5,]     0     0    0     0      0    0   1     0     0     1     0      0    0
    ## [6,]     0     0    0     0      0    0   0     0     0     0     0      0    0
    ##      z8249 z833 z8546 z85828 z8673 z87891 z880 z882 z885 z888 z9049 z9119 z923
    ## [1,]     0    0     0      0     0      0    0    0    0    0     0     0    0
    ## [2,]     0    0     0      0     0      0    0    0    0    0     0     0    0
    ## [3,]     0    0     0      0     0      0    0    0    0    0     0     0    0
    ## [4,]     0    0     0      0     0      0    0    0    0    0     0     0    0
    ## [5,]     0    0     1      0     1      0    0    0    0    0     0     0    0
    ## [6,]     0    0     0      0     0      0    0    0    0    0     0     0    0
    ##      z9282 z9849 race_ethnicity_white race_ethnicity_black_or_african_american
    ## [1,]     0     0                    1                                        0
    ## [2,]     0     0                    1                                        0
    ## [3,]     0     0                    1                                        0
    ## [4,]     0     0                    1                                        0
    ## [5,]     0     0                    1                                        0
    ## [6,]     0     0                    1                                        0
    ##      race_ethnicity_hispanic race_ethnicity_utd race_ethnicity_asian
    ## [1,]                       0                  0                    0
    ## [2,]                       0                  0                    0
    ## [3,]                       0                  0                    0
    ## [4,]                       0                  0                    0
    ## [5,]                       0                  0                    0
    ## [6,]                       0                  0                    0
    ##      race_ethnicity_native_hawaiian_pacific_islander
    ## [1,]                                               0
    ## [2,]                                               0
    ## [3,]                                               0
    ## [4,]                                               0
    ## [5,]                                               0
    ## [6,]                                               0
    ##      race_ethnicity_american_indian_alaska_native mRS_binary
    ## [1,]                                            0          2
    ## [2,]                                            0          1
    ## [3,]                                            0          2
    ## [4,]                                            0          2
    ## [5,]                                            0          2
    ## [6,]                                            0          1

## Appy model

- Load the GBM model and apply to the example data

``` r
load("ALL_discharge_mrs_1_gbm_model.RData")
gbm.caret.predict <- predict(gbm.caret, newdata=example_data, type="prob")
head(gbm.caret.predict)
```

    ##        a_ls2     b_gr3
    ## 1 0.05446915 0.9455308
    ## 2 0.17142908 0.8285709
    ## 3 0.13243280 0.8675672
    ## 4 0.79961903 0.2003810
    ## 5 0.39700807 0.6029919
    ## 6 0.87241579 0.1275842

### Session info

``` r
sessionInfo()
```

    ## R version 4.2.1 (2022-06-23)
    ## Platform: x86_64-pc-linux-gnu (64-bit)
    ## Running under: Red Hat Enterprise Linux 8.10 (Ootpa)
    ## 
    ## Matrix products: default
    ## BLAS:   /storage/icds/RISE/sw8/R-4.2.1-gcc-8.5.0/rebuild/lib64/R/lib/libRblas.so
    ## LAPACK: /storage/icds/RISE/sw8/R-4.2.1-gcc-8.5.0/rebuild/lib64/R/lib/libRlapack.so
    ## 
    ## locale:
    ##  [1] LC_CTYPE=en_US.UTF-8 LC_NUMERIC=C         LC_TIME=C           
    ##  [4] LC_COLLATE=C         LC_MONETARY=C        LC_MESSAGES=C       
    ##  [7] LC_PAPER=C           LC_NAME=C            LC_ADDRESS=C        
    ## [10] LC_TELEPHONE=C       LC_MEASUREMENT=C     LC_IDENTIFICATION=C 
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## other attached packages:
    ## [1] caret_6.0-93      lattice_0.20-45   ggplot2_3.4.2     data.table_1.15.4
    ## [5] dplyr_1.1.2      
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] gbm_2.1.8.1          tidyselect_1.2.0     xfun_0.46           
    ##  [4] reshape2_1.4.4       purrr_1.0.2          listenv_0.9.0       
    ##  [7] splines_4.2.1        colorspace_2.0-3     vctrs_0.6.5         
    ## [10] generics_0.1.3       stats4_4.2.1         htmltools_0.5.8.1   
    ## [13] yaml_2.3.10          utf8_1.2.2           survival_3.6-4      
    ## [16] prodlim_2019.11.13   rlang_1.1.3          ModelMetrics_1.2.2.2
    ## [19] pillar_1.9.0         glue_1.7.0           withr_2.5.0         
    ## [22] foreach_1.5.2        lifecycle_1.0.3      plyr_1.8.8          
    ## [25] stringr_1.5.0        lava_1.7.2.1         timeDate_4022.108   
    ## [28] munsell_0.5.0        gtable_0.3.0         future_1.32.0       
    ## [31] recipes_1.0.5        codetools_0.2-18     evaluate_0.16       
    ## [34] knitr_1.48           fastmap_1.2.0        parallel_4.2.1      
    ## [37] class_7.3-21         fansi_1.0.3          Rcpp_1.0.12         
    ## [40] scales_1.2.0         ipred_0.9-14         parallelly_1.34.0   
    ## [43] digest_0.6.29        stringi_1.7.8        grid_4.2.1          
    ## [46] hardhat_1.2.0        cli_3.6.2            tools_4.2.1         
    ## [49] magrittr_2.0.3       tibble_3.2.1         future.apply_1.10.0 
    ## [52] pkgconfig_2.0.3      MASS_7.3-59          Matrix_1.6-1.1      
    ## [55] pROC_1.18.0          timechange_0.2.0     lubridate_1.9.2     
    ## [58] gower_1.0.1          rmarkdown_2.27       rstudioapi_0.13     
    ## [61] iterators_1.0.14     R6_2.5.1             globals_0.16.2      
    ## [64] rpart_4.1.16         nnet_7.3-17          nlme_3.1-157        
    ## [67] compiler_4.2.1
