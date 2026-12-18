Spring Outmigration 2025 & 2026
================
Tyler McCraney

Negative binomial.

``` r
library(brms)
library(tidyverse)

# Catch table
catch_col <- 
  cols(
    catch_id = col_integer(),
    sample_row_id = col_integer(),
    station_code = col_character(),
    sample_date = col_date(format = ""),
    sample_time = col_time(format = ""),
    common_name = col_character(),
    fork_length = col_double(),
    dead = col_logical(),
    lifestage = col_character(),
    weight = col_double(),
    count = col_integer(),
    run = col_character(),
    count_reference = col_integer(),
    ad_pelvic = col_logical(),
    adclip = col_logical(),
    mark_code = col_character()
  )

catch <- read_csv("../edi.1365.15/catch.csv", col_types = catch_col)

# A few FL have decimal digits. We round them to whole numbers.
catch[279828, 7] <- round(catch[279828, 7])
catch[281362, 7] <- round(catch[281362, 7])
catch[596745, 7] <- round(catch[596745, 7])


# Trap table
trap_col <- 
  cols(
    sample_row_id = col_integer(),
    sample_id = col_character(),
    id_date = col_date(format = ""),
    id_week = col_integer(),
    start_date = col_date(format = ""),
    start_time = col_time(format = ""),
    station_code = col_character(),
    start_counter = col_integer(),
    counter = col_integer(),
    gear_condition = col_character(),
    trap_sample_type = col_character(),
    habitat = col_character(),
    debris_tubs = col_double(),
    cone = col_double(),
    fish_properly = col_character(),
    flow_cfs = col_double(),
    temperature = col_double(),
    turbidity = col_double(),
    velocity = col_double(),
    river_depth = col_double(),
    gear = col_character(),
    diel = col_character(),
    sampling_weight = col_double(),
    location_in_river = col_character(),
    volume = col_double(),
    weather = col_character(),
    cone_depth = col_integer(),
    q_sid = col_double(),
    acre_feet = col_double(),
    qa_done = col_character()
  )

trap <- read_csv("../edi.1365.15/trap.csv", col_types=trap_col)

dat <- 
  full_join(x = trap, y = catch) |> 
  arrange(id_date, station_code, start_date, start_time, sample_date, sample_time)

# Cleanup workspace
rm(catch, catch_col, trap, trap_col)

# Wrangle data
dat$station_code <- 
  replace_values(
    dat$station_code,
    "5east" ~ "gate 5 e",
    "5west" ~ "gate 5 w"
    )

dat$gear_condition <- 
  replace_values(
    dat$gear_condition,
    "not recorded" ~ NA
  )

dat$fish_properly <- 
  factor(dat$fish_properly, levels = c("y", "n"), labels = c(TRUE, FALSE)) |> 
  as.logical()

dat$lifestage <- 
  replace_values(
    dat$lifestage,
    c("n/a", "n/p") ~ NA
  )

dat$run <- 
  replace_values(
    dat$run,
    "w" ~ "Winter",
    "not recorded" ~ NA,
  )

#
dat <- 
  filter(
    dat, 
    between(id_date, left = date("2025-03-01"), right = date("2025-06-30")) | between(id_date, left = date("2026-03-01"), right = date("2026-06-30")), 
    common_name=="Chinook Salmon") %>% 
  select(where(~ !all(is.na(.x))))

sid <- 
  left_join(
    x = tibble(id_date=c(seq.Date(from = date("2025-03-01"), to = date("2025-06-30")), seq.Date(from = date("2026-03-01"), to = date("2026-06-30")))), 
    y = distinct(dat, sample_id, id_date) |> filter(!grepl(pattern = "\\W+", sample_id))) |>
  distinct(id_date, .keep_all = TRUE)

dat <- 
  left_join(x = sid, y = dat) |> 
  arrange(id_date, station_code, start_date, start_time, sample_date, sample_time)

counts <-
  dat |>
  group_by(
    sample_id, id_date, id_week, start_date, start_time, sample_date, sample_time, 
    station_code, sampling_weight, trap_sample_type, gear, location_in_river, cone, cone_depth,
    flow_cfs, velocity, volume, q_d = q_sid, x_di = acre_feet, unmarked = is.na(mark_code),
    debris_tubs, turbidity, river_depth, diel) |> 
  summarise(count = sum(count, na.rm = TRUE)) |>
  ungroup() |>
  pivot_wider(names_from = unmarked, values_from = count) |>
  rename(unmarked = `TRUE`, marked = `FALSE`) |>
  filter(!is.na(sample_id)) |>
  replace_na(replace = list(unmarked=0, marked=0)) |>
  mutate(
    sample_date_sample_time_station_code=paste(sample_date, sample_time, station_code), 
    percent_q_di = (x_di / q_d) * 100)

# Import trap efficiency models
te_trials <- 
  read_csv("../Td59glm257.csv", col_types = "Dccidd") |> 
  mutate(nRecapture = round(nRelease*E) |> as.integer(), StationCode = tolower(StationCode)) |>
  select(release_date = ReleaseDate, station_code = StationCode, gear = GearID, release_count = nRelease, recapture_count = nRecapture, percent_q_di = PercQd)

te_trials
```

    ## # A tibble: 257 × 6
    ##    release_date station_code gear  release_count recapture_count percent_q_di
    ##    <date>       <chr>        <chr>         <int>           <int>        <dbl>
    ##  1 2018-10-09   gate 8       RSTR8          1177               8        1.04 
    ##  2 2018-10-09   gate 7       RSTR8          1177              27        1.11 
    ##  3 2018-10-09   gate 6       RSTR8          1177              35        1.05 
    ##  4 2018-10-11   gate 8       RSTR8          1247              18        0.993
    ##  5 2018-10-11   gate 7       RSTR8          1247              17        0.991
    ##  6 2018-10-11   gate 6       RSTR8          1247              35        1.22 
    ##  7 2018-10-17   gate 8       RSTR8          1147              16        1.07 
    ##  8 2018-10-17   gate 7       RSTR8          1147               6        0.938
    ##  9 2018-10-17   gate 6       RSTR8          1147               4        0.616
    ## 10 2018-12-28   gate 8       RSTR8          1073               9        1.30 
    ## # ℹ 247 more rows

``` r
te_priors_bb <- 
  c(prior(prior = normal(-6, 1), class = Intercept), 
    prior(prior = normal(1, 1), class = b), 
    prior(prior = exponential(2), class = sd, lb = 0),
    prior(prior = lkj(2), class = cor), 
    prior(prior = exponential(0.1), class = phi, lb = 0)
    )


te_model_bb <-
  brm(
    formula = recapture_count | trials(release_count) ~ percent_q_di + (percent_q_di | station_code) + (1 | release_date),
    prior = te_priors_bb,
    data = te_trials,
    family = beta_binomial,
    cores = 4,
    control = list(adapt_delta = 0.99),
    save_pars = save_pars(all = TRUE))
```

    ## Running /Library/Frameworks/R.framework/Resources/bin/R CMD SHLIB foo.c
    ## using C compiler: ‘Apple clang version 21.0.0 (clang-2100.5.3.3)’
    ## using SDK: ‘MacOSX27.3.sdk’
    ## clang -arch arm64 -I"/Library/Frameworks/R.framework/Resources/include" -DNDEBUG   -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/Rcpp/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/unsupported"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/BH/include" -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/src/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include/" -DRCPP_PARALLEL_USE_TBB=1 -DTBB_INTERFACE_NEW -I/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/rstan/include" -DEIGEN_NO_DEBUG  -DBOOST_DISABLE_ASSERTS  -DBOOST_PENDING_INTEGER_LOG2_HPP  -DSTAN_THREADS  -DUSE_STANC3 -DSTRICT_R_HEADERS  -DBOOST_PHOENIX_NO_VARIADIC_EXPRESSION  -D_HAS_AUTO_PTR_ETC=0  -include '/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp'  -D_REENTRANT -DRCPP_PARALLEL_USE_TBB=1   -I/opt/R/arm64/include    -fPIC  -falign-functions=64 -Wall -g -O2  -c foo.c -o foo.o
    ## In file included from <built-in>:1:
    ## /Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp:3:10: fatal error: 'stdexcept' file not found
    ##     3 | #include <stdexcept>
    ##       |          ^~~~~~~~~~~
    ## 1 error generated.
    ## make: *** [foo.o] Error 1

``` r
plot(te_model_bb, nvariables = 7)
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

``` r
te_model_bb <- add_criterion(te_model_bb, criterion = c("loo", "waic"), moment_match = TRUE)

pp_check(te_model_bb) + scale_color_viridis_d(end = 0.5, name = NULL) + theme_grey() + labs(title = "Beta Binomial")
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
##
te_priors_nb <- 
  c(prior(prior = normal(-6, 1), class = Intercept), 
    prior(prior = normal(1, 1), class = b), 
    prior(prior = exponential(2), class = sd, lb = 0),
    prior(prior = lkj(2), class = cor), 
    prior(prior = gamma(2, 0.1), class = shape, lb = 0)
  )


te_model_nb <- 
  brm(
    formula = recapture_count ~ offset(log(release_count)) + percent_q_di + (percent_q_di | station_code) + (1 | release_date),
    data = te_trials,
    family = negbinomial,
    prior = te_priors_nb,
    cores = 4,
    control = list(adapt_delta = 0.99),
    save_pars = save_pars(all = TRUE))
```

    ## Running /Library/Frameworks/R.framework/Resources/bin/R CMD SHLIB foo.c
    ## using C compiler: ‘Apple clang version 21.0.0 (clang-2100.5.3.3)’
    ## using SDK: ‘MacOSX27.3.sdk’
    ## clang -arch arm64 -I"/Library/Frameworks/R.framework/Resources/include" -DNDEBUG   -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/Rcpp/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/unsupported"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/BH/include" -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/src/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include/" -DRCPP_PARALLEL_USE_TBB=1 -DTBB_INTERFACE_NEW -I/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/rstan/include" -DEIGEN_NO_DEBUG  -DBOOST_DISABLE_ASSERTS  -DBOOST_PENDING_INTEGER_LOG2_HPP  -DSTAN_THREADS  -DUSE_STANC3 -DSTRICT_R_HEADERS  -DBOOST_PHOENIX_NO_VARIADIC_EXPRESSION  -D_HAS_AUTO_PTR_ETC=0  -include '/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp'  -D_REENTRANT -DRCPP_PARALLEL_USE_TBB=1   -I/opt/R/arm64/include    -fPIC  -falign-functions=64 -Wall -g -O2  -c foo.c -o foo.o
    ## In file included from <built-in>:1:
    ## /Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp:3:10: fatal error: 'stdexcept' file not found
    ##     3 | #include <stdexcept>
    ##       |          ^~~~~~~~~~~
    ## 1 error generated.
    ## make: *** [foo.o] Error 1

``` r
plot(te_model_nb, nvariables = 7)
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
te_model_nb <- add_criterion(te_model_nb, criterion = c("loo", "waic"), moment_match = TRUE)

pp_check(te_model_nb) + scale_color_viridis_d(end = 0.5, name = NULL) + theme_grey() + labs(title = "Negative Binomial")
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
loo_compare(te_model_bb, te_model_nb, model_names = c("beta binomial", "negative binomial"))
```

    ##              model elpd_diff se_diff p_worse diag_diff diag_elpd
    ##  negative binomial       0.0     0.0      NA                    
    ##      beta binomial      -9.2     5.5    0.95

``` r
#
te_mat <- posterior_epred(object = te_model_nb, newdata = mutate(counts, release_count = 1), re_formula = NULL, allow_new_levels = TRUE, sample_new_levels = "gaussian")

colnames(te_mat) <- counts$sample_date_sample_time_station_code

apply(te_mat, 2, median)
```

    ## 2025-04-10 08:24:00 gate 6 2025-04-10 08:23:00 gate 5 
    ##                0.019636012                0.004585466 
    ## 2025-04-10 09:02:00 gate 7 2026-04-10 00:55:00 gate 5 
    ##                0.006030869                0.002942217 
    ## 2026-04-10 00:59:00 gate 6 2026-04-10 01:04:00 gate 7 
    ##                0.003768417                0.004262910 
    ## 2026-04-10 01:08:00 gate 8 2025-04-11 08:34:00 gate 5 
    ##                0.001912685                0.004907385 
    ## 2025-04-11 08:09:00 gate 6 2026-04-11 06:08:00 gate 5 
    ##                0.016958652                0.003170768 
    ## 2026-04-11 06:13:00 gate 6 2026-04-11 06:19:00 gate 7 
    ##                0.004103961                0.004630962 
    ## 2026-04-11 06:23:00 gate 8 2025-04-12 08:23:00 gate 6 
    ##                0.002096939                0.014051523 
    ## 2025-04-12 08:52:00 gate 5 2025-04-12 09:40:00 gate 8 
    ##                0.004784527                0.002759442 
    ## 2026-04-12 13:12:00 gate 6 2026-04-12 13:15:00 gate 7 
    ##                0.004191716                0.004677313 
    ## 2026-04-12 13:42:00 gate 8 2026-04-12 22:37:00 gate 5 
    ##                0.002096043                0.003204866 
    ## 2026-04-12 22:55:00 gate 6 2026-04-12 23:13:00 gate 7 
    ##                0.004069189                0.004660947 
    ## 2026-04-12 23:25:00 gate 8 2026-04-14 08:14:00 gate 5 
    ##                0.002037497                0.004099238 
    ## 2026-04-14 09:17:00 gate 6 2026-04-14 10:05:00 gate 7 
    ##                0.005192129                0.006069537 
    ## 2026-04-14 10:55:00 gate 8 2025-04-15 09:25:00 gate 8 
    ##                0.002670266                0.002741383 
    ## 2025-04-15 09:01:00 gate 7 2025-04-15 08:45:00 gate 5 
    ##                0.006565955                0.004897903 
    ## 2025-04-15 09:48:00 gate 1 2025-04-15 08:46:00 gate 6 
    ##                0.001888034                0.016351238 
    ## 2026-04-15 08:39:00 gate 5 2026-04-15 09:50:00 gate 6 
    ##                0.004380578                0.005783495 
    ## 2026-04-15 11:06:00 gate 7 2026-04-15 12:01:00 gate 8 
    ##                0.006547820                0.002989995 
    ## 2026-04-16 08:41:00 gate 5 2026-04-16 09:39:00 gate 6 
    ##                0.004669587                0.006256130 
    ## 2026-04-16 10:24:00 gate 7 2026-04-16 11:09:00 gate 8 
    ##                0.006541848                0.003067939 
    ## 2026-04-17 08:54:00 gate 5 2026-04-17 09:52:00 gate 6 
    ##                0.004809102                0.005911158 
    ## 2026-04-17 10:46:00 gate 7 2026-04-17 11:43:00 gate 8 
    ##                0.006630574                0.002987200 
    ## 2026-04-18 09:34:00 gate 5 2026-04-18 10:12:00 gate 6 
    ##                0.004895312                0.005960259 
    ## 2026-04-18 10:51:00 gate 7 2026-04-18 11:18:00 gate 8 
    ##                0.007113036                0.003096867 
    ## 2025-04-19 12:58:00 gate 8 2025-04-19 10:53:00 gate 7 
    ##                0.002353796                0.005400506 
    ## 2025-04-19 08:17:00 gate 5 2025-04-19 14:04:00 gate 1 
    ##                0.003856033                0.001619828 
    ## 2026-04-19 08:18:00 gate 5 2026-04-19 09:03:00 gate 6 
    ##                0.004526983                0.006147412 
    ## 2026-04-19 09:30:00 gate 7 2026-04-19 09:54:00 gate 8 
    ##                0.006906894                0.003123563 
    ## 2025-04-20 10:19:00 gate 8 2025-04-20 08:08:00 gate 7 
    ##                0.002332246                0.005283582 
    ## 2025-04-20 08:25:00 gate 5 2025-04-20 11:09:00 gate 1 
    ##                0.003572601                0.001620575 
    ## 2026-04-20 08:12:00 gate 5 2026-04-20 08:48:00 gate 6 
    ##                0.004835745                0.006430080 
    ## 2026-04-20 09:17:00 gate 7 2026-04-20 09:43:00 gate 8 
    ##                0.007106306                0.003329063 
    ## 2025-04-21 09:23:00 gate 7 2025-04-21 08:33:00 gate 5 
    ##                0.005641751                0.003975570 
    ## 2025-04-21 10:26:00 gate 8 2026-04-21 08:31:00 gate 5 
    ##                0.002389647                0.004825969 
    ## 2026-04-21 09:16:00 gate 6 2026-04-21 09:52:00 gate 7 
    ##                0.005901406                0.006919936 
    ## 2026-04-21 10:27:00 gate 8 2025-04-22 09:54:00 gate 7 
    ##                0.003139847                0.005807876 
    ## 2025-04-22 10:47:00 gate 8 2025-04-22 08:45:00 gate 5 
    ##                0.002556226                0.003906020 
    ## 2025-04-22 11:30:00 gate 1 2026-04-22 09:05:00 gate 5 
    ##                0.001708205                0.004424005 
    ## 2026-04-22 10:00:00 gate 6 2026-04-22 10:40:00 gate 7 
    ##                0.005913958                0.006680356 
    ## 2026-04-22 11:13:00 gate 8 2025-04-23 10:01:00 gate 5 
    ##                0.002853337                0.004395950 
    ## 2025-04-23 10:31:00 gate 7 2025-04-23 11:06:00 gate 8 
    ##                0.006032553                0.002645519 
    ## 2025-04-23 09:11:00 gate 6 2025-04-23 11:20:00 gate 1 
    ##                0.012414372                0.001666879 
    ## 2026-04-23 08:53:00 gate 5 2026-04-23 10:36:00 gate 6 
    ##                0.003945088                0.005057406 
    ## 2026-04-23 12:27:00 gate 7 2026-04-23 14:08:00 gate 8 
    ##                0.005822186                0.002558191 
    ## 2025-04-24 08:41:00 gate 6 2025-04-24 09:53:00 gate 5 
    ##                0.013200527                0.004265796 
    ## 2025-04-24 10:34:00 gate 7 2025-04-24 11:05:00 gate 8 
    ##                0.006157742                0.002666487 
    ## 2025-04-24 11:35:00 gate 1 2026-04-24 08:35:00 gate 5 
    ##                0.001837805                0.004247358 
    ## 2026-04-24 09:51:00 gate 6 2026-04-24 10:53:00 gate 7 
    ##                0.005712837                0.006259897 
    ## 2026-04-24 11:53:00 gate 8 2025-04-25 08:31:00 gate 6 
    ##                0.002936653                0.016734245 
    ## 2025-04-25 09:13:00 gate 5 2025-04-25 09:45:00 gate 7 
    ##                0.005383959                0.006530822 
    ## 2025-04-25 10:05:00 gate 8 2025-04-25 10:27:00 gate 1 
    ##                0.002981440                0.001758512 
    ## 2026-04-25 08:35:00 gate 5 2026-04-25 09:33:00 gate 6 
    ##                0.004430898                0.005921203 
    ## 2026-04-25 10:11:00 gate 7 2026-04-25 10:46:00 gate 8 
    ##                0.006826672                0.003097674 
    ## 2025-04-26 08:22:00 gate 6 2025-04-26 09:07:00 gate 5 
    ##                0.017403484                0.005147451 
    ## 2025-04-26 09:38:00 gate 7 2025-04-26 09:52:00 gate 8 
    ##                0.006745836                0.002956319 
    ## 2026-04-26 08:48:00 gate 5 2026-04-26 09:33:00 gate 6 
    ##                0.004548339                0.005902586 
    ## 2026-04-26 10:10:00 gate 7 2026-04-26 10:32:00 gate 8 
    ##                0.006432578                0.002842050 
    ## 2025-04-27 08:49:00 gate 6 2025-04-27 09:34:00 gate 5 
    ##                0.018437403                0.005176650 
    ## 2025-04-27 10:06:00 gate 7 2025-04-27 10:44:00 gate 8 
    ##                0.006819944                0.003159660 
    ## 2025-04-27 11:08:00 gate 1 2026-04-27 08:49:00 gate 5 
    ##                0.001763488                0.004489333 
    ## 2026-04-27 09:28:00 gate 6 2026-04-27 10:01:00 gate 7 
    ##                0.005953393                0.006787155 
    ## 2026-04-27 10:24:00 gate 8 2025-04-28 10:13:00 gate 6 
    ##                0.003147701                0.013096895 
    ## 2025-04-28 11:22:00 gate 5 2025-04-28 12:07:00 gate 7 
    ##                0.004623536                0.006778210 
    ## 2025-04-28 12:43:00 gate 8 2025-04-28 13:17:00 gate 1 
    ##                0.002763046                0.001884542 
    ## 2026-04-28 08:54:00 gate 5 2026-04-28 09:49:00 gate 6 
    ##                0.004537450                0.005562848 
    ## 2026-04-28 10:45:00 gate 7 2026-04-28 11:22:00 gate 8 
    ##                0.006190321                0.002772187 
    ## 2025-04-29 06:05:00 gate 6 2025-04-29 06:14:00 gate 5 
    ##                0.017125256                0.004766038 
    ## 2025-04-29 06:21:00 gate 7 2025-04-29 06:31:00 gate 8 
    ##                0.006619365                0.002946638 
    ## 2025-04-29 06:45:00 gate 1 2026-04-29 09:01:00 gate 5 
    ##                0.001900403                0.005045654 
    ## 2026-04-29 10:10:00 gate 6 2026-04-29 10:45:00 gate 7 
    ##                0.005508953                0.007036589 
    ## 2026-04-29 11:13:00 gate 8 2026-04-30 08:03:00 gate 5 
    ##                0.003000355                0.005029806 
    ## 2026-04-30 08:51:00 gate 6 2026-04-30 09:37:00 gate 7 
    ##                0.006326748                0.006961299 
    ## 2026-04-30 10:08:00 gate 8 2025-04-30 09:22:00 gate 5 
    ##                0.003022171                0.003038275 
    ## 2025-04-30 09:27:00 gate 7 2025-04-30 09:31:00 gate 8 
    ##                0.004428611                0.002128075 
    ## 2025-04-30 09:15:00 gate 1 2025-05-01 03:45:00 gate 8 
    ##                0.001462881                0.002032131 
    ## 2025-05-01 03:53:00 gate 7 2025-05-01 03:35:00 gate 6 
    ##                0.004226656                0.004550887 
    ## 2025-05-01 04:07:00 gate 5 2025-05-01 04:18:00 gate 1 
    ##                0.002964417                0.001395437 
    ## 2026-05-01 08:35:00 gate 5 2026-05-01 09:19:00 gate 6 
    ##                0.004702058                0.006090131 
    ## 2026-05-01 10:03:00 gate 7 2026-05-01 10:33:00 gate 8 
    ##                0.007152088                0.003107301 
    ## 2025-05-02 09:47:00 gate 8 2025-05-02 09:12:00 gate 7 
    ##                0.002476643                0.004809452 
    ## 2025-05-02 08:01:00 gate 6 2025-05-02 08:42:00 gate 5 
    ##                0.006580293                0.003286611 
    ## 2025-05-02 10:29:00 gate 1 2026-05-02 08:51:00 gate 5 
    ##                0.001648013                0.004857347 
    ## 2026-05-02 09:30:00 gate 6 2026-05-02 09:53:00 gate 7 
    ##                0.005926350                0.006968356 
    ## 2026-05-02 10:18:00 gate 8 2026-05-03 08:38:00 gate 5 
    ##                0.003261880                0.004998105 
    ## 2026-05-03 09:11:00 gate 6 2026-05-03 09:51:00 gate 7 
    ##                0.006498265                0.006659770 
    ## 2026-05-03 10:19:00 gate 8 2026-05-04 08:38:00 gate 5 
    ##                0.003338987                0.004726983 
    ## 2026-05-04 09:17:00 gate 6 2026-05-04 09:55:00 gate 7 
    ##                0.006546168                0.006522656 
    ## 2026-05-04 10:26:00 gate 8 2025-05-05 10:41:00 gate 1 
    ##                0.003312174                0.001853037 
    ## 2025-05-05 09:12:00 gate 5 2025-05-05 08:30:00 gate 6 
    ##                0.004335727                0.013995495 
    ## 2025-05-05 09:42:00 gate 7 2025-05-05 10:14:00 gate 8 
    ##                0.006421962                0.002585369 
    ## 2026-05-05 08:40:00 gate 5 2026-05-05 09:32:00 gate 6 
    ##                0.004966776                0.006179361 
    ## 2026-05-05 10:00:00 gate 7 2026-05-05 10:35:00 gate 8 
    ##                0.007135056                0.003094545 
    ## 2025-05-06 08:52:00 gate 6 2025-05-06 10:03:00 gate 5 
    ##                0.014551806                0.004687917 
    ## 2025-05-06 10:38:00 gate 7 2025-05-06 11:13:00 gate 8 
    ##                0.006546864                0.002669961 
    ## 2025-05-06 11:44:00 gate 1 2026-05-06 08:35:00 gate 5 
    ##                0.001904490                0.004555172 
    ## 2026-05-06 09:34:00 gate 6 2026-05-06 10:19:00 gate 7 
    ##                0.005751416                0.006577044 
    ## 2026-05-06 10:59:00 gate 8 2025-05-07 08:48:00 gate 6 
    ##                0.002962791                0.013033400 
    ## 2025-05-07 09:59:00 gate 5 2025-05-07 10:38:00 gate 7 
    ##                0.004027060                0.006285182 
    ## 2025-05-07 11:14:00 gate 8 2025-05-07 11:42:00 gate 1 
    ##                0.002581153                0.001675365 
    ## 2026-05-07 08:17:00 gate 5 2026-05-07 08:59:00 gate 6 
    ##                0.004459757                0.005612867 
    ## 2026-05-07 09:39:00 gate 7 2026-05-07 10:20:00 gate 8 
    ##                0.006785596                0.002963022 
    ## 2025-05-08 08:56:00 gate 6 2025-05-08 09:46:00 gate 5 
    ##                0.016763193                0.004590560 
    ## 2025-05-08 10:24:00 gate 7 2025-05-08 10:42:00 gate 8 
    ##                0.006868301                0.002703111 
    ## 2025-05-08 11:09:00 gate 1 2026-05-08 08:48:00 gate 5 
    ##                0.001716008                0.004622433 
    ## 2026-05-08 09:51:00 gate 6 2026-05-08 10:36:00 gate 7 
    ##                0.005558600                0.006284092 
    ## 2026-05-08 11:12:00 gate 8 2025-05-09 08:37:00 gate 6 
    ##                0.002954226                0.016220861 
    ## 2025-05-09 09:45:00 gate 5 2025-05-09 11:20:00 gate 7 
    ##                0.004569115                0.006349183 
    ## 2025-05-09 10:18:00 gate 8 2025-05-09 11:08:00 gate 1 
    ##                0.002518866                0.001864218 
    ## 2026-05-09 08:14:00 gate 5 2026-05-09 09:08:00 gate 6 
    ##                0.004485430                0.005877483 
    ## 2026-05-09 09:56:00 gate 7 2026-05-09 10:30:00 gate 8 
    ##                0.006385422                0.002972466 
    ## 2025-05-10 08:36:00 gate 5 2025-05-10 11:41:00 gate 8 
    ##                0.003310914                0.002395337 
    ## 2025-05-10 09:44:00 gate 7 2026-05-10 08:47:00 gate 5 
    ##                0.004670398                0.004564148 
    ## 2026-05-10 09:53:00 gate 6 2026-05-10 10:37:00 gate 7 
    ##                0.005305507                0.006334065 
    ## 2026-05-10 11:20:00 gate 8 2025-05-11 08:10:00 gate 5 
    ##                0.002644088                0.003229475 
    ## 2025-05-11 09:05:00 gate 7 2025-05-11 10:53:00 gate 8 
    ##                0.004627279                0.002398859 
    ## 2026-05-11 08:48:00 gate 5 2026-05-11 09:43:00 gate 6 
    ##                0.004495005                0.005721707 
    ## 2026-05-11 10:27:00 gate 7 2026-05-11 11:12:00 gate 8 
    ##                0.006747997                0.002647142 
    ## 2025-05-12 10:30:00 gate 5 2025-05-12 11:25:00 gate 7 
    ##                0.004179796                0.005406426 
    ## 2025-05-12 09:25:00 gate 6 2025-05-12 12:25:00 gate 8 
    ##                0.009977826                0.002358759 
    ## 2026-05-12 09:05:00 gate 5 2026-05-12 10:18:00 gate 6 
    ##                0.004279518                0.005586000 
    ## 2026-05-12 11:01:00 gate 7 2026-05-12 11:49:00 gate 8 
    ##                0.006600298                0.002737920 
    ## 2025-05-13 08:27:00 gate 6 2025-05-13 09:20:00 gate 5 
    ##                0.010429700                0.003876049 
    ## 2025-05-13 10:38:00 gate 7 2025-05-13 11:15:00 gate 8 
    ##                0.005800825                0.002336065 
    ## 2025-05-13 11:50:00 gate 1 2026-05-13 07:31:00 gate 5 
    ##                0.001577458                0.004682778 
    ## 2026-05-13 08:37:00 gate 6 2026-05-13 07:16:00 gate 7 
    ##                0.005455544                0.006249491 
    ## 2026-05-13 07:47:00 gate 8 2025-05-14 09:07:00 gate 6 
    ##                0.002694585                0.010280709 
    ## 2025-05-14 10:08:00 gate 5 2025-05-14 10:47:00 gate 7 
    ##                0.004217568                0.005664735 
    ## 2025-05-14 11:24:00 gate 8 2025-05-14 08:40:00 gate 1 
    ##                0.002358478                0.001668822 
    ## 2026-05-14 07:18:00 gate 7 2026-05-14 07:14:00 gate 5 
    ##                0.006314040                0.004457132 
    ## 2026-05-14 08:16:00 gate 8 2026-05-14 08:00:00 gate 6 
    ##                0.002895996                0.005867153 
    ## 2025-05-15 08:36:00 gate 6 2025-05-15 09:31:00 gate 5 
    ##                0.013157818                0.004289151 
    ## 2025-05-15 10:14:00 gate 7 2025-05-15 10:48:00 gate 8 
    ##                0.006256095                0.002569776 
    ## 2026-05-15 07:27:00 gate 5 2026-05-15 09:36:00 gate 7 
    ##                0.004268484                0.005904935 
    ## 2026-05-15 08:36:00 gate 6 2026-05-15 10:15:00 gate 8 
    ##                0.005761822                0.002729871 
    ## 2025-05-16 08:17:00 gate 6 2025-05-16 08:57:00 gate 5 
    ##                0.015632373                0.004293031 
    ## 2025-05-16 09:34:00 gate 7 2025-05-16 09:48:00 gate 8 
    ##                0.006037648                0.002640816 
    ## 2025-05-16 10:08:00 gate 1 2026-05-16 07:17:00 gate 5 
    ##                0.001759886                0.004283222 
    ## 2026-05-16 08:20:00 gate 6 2026-05-16 08:59:00 gate 7 
    ##                0.005410406                0.006159601 
    ## 2026-05-16 09:45:00 gate 8 2025-05-17 08:17:00 gate 6 
    ##                0.002684961                0.010551361 
    ## 2025-05-17 09:02:00 gate 5 2025-05-17 09:29:00 gate 7 
    ##                0.004077130                0.006103953 
    ## 2025-05-17 09:51:00 gate 8 2025-05-17 10:18:00 gate 1 
    ##                0.002618952                0.001835491 
    ## 2026-05-17 09:01:00 gate 5 2026-05-17 09:47:00 gate 6 
    ##                0.004695539                0.005824937 
    ## 2026-05-17 10:27:00 gate 7 2026-05-17 11:03:00 gate 8 
    ##                0.006560050                0.002714959 
    ## 2025-05-18 08:45:00 gate 6 2025-05-18 09:54:00 gate 5 
    ##                0.011679083                0.004282257 
    ## 2025-05-18 10:32:00 gate 7 2025-05-18 11:13:00 gate 8 
    ##                0.006144711                0.002475264 
    ## 2026-05-18 07:53:00 gate 5 2026-05-18 07:51:00 gate 6 
    ##                0.004329800                0.005426834 
    ## 2026-05-18 08:44:00 gate 7 2026-05-18 08:43:00 gate 8 
    ##                0.005959831                0.002781004 
    ## 2025-05-19 08:43:00 gate 6 2025-05-19 09:36:00 gate 5 
    ##                0.009679236                0.004398829 
    ## 2025-05-19 10:15:00 gate 7 2025-05-19 10:44:00 gate 8 
    ##                0.005933663                0.002575157 
    ## 2026-05-19 09:27:00 gate 6 2026-05-19 09:26:00 gate 5 
    ##                0.005698338                0.003953984 
    ## 2026-05-19 10:30:00 gate 8 2026-05-19 10:43:00 gate 7 
    ##                0.002706709                0.006246310 
    ## 2025-05-20 08:12:00 gate 6 2025-05-20 09:03:00 gate 5 
    ##                0.012859690                0.004213051 
    ## 2025-05-20 09:36:00 gate 7 2025-05-20 10:11:00 gate 8 
    ##                0.006038455                0.002664773 
    ## 2026-05-20 09:14:00 gate 5 2026-05-20 10:07:00 gate 6 
    ##                0.004360112                0.005318138 
    ## 2026-05-20 11:28:00 gate 8 2026-05-20 10:49:00 gate 7 
    ##                0.002674370                0.006551410 
    ## 2025-05-21 09:39:00 gate 6 2025-05-21 11:16:00 gate 5 
    ##                0.008417988                0.003666131 
    ## 2025-05-21 12:05:00 gate 7 2025-05-21 12:54:00 gate 8 
    ##                0.005591847                0.002360059 
    ## 2026-05-21 07:52:00 gate 5 2026-05-21 08:14:00 gate 6 
    ##                0.003937725                0.005416393 
    ## 2026-05-21 09:25:00 gate 7 2026-05-21 09:14:00 gate 8 
    ##                0.006336271                0.002707214 
    ## 2025-05-22 08:26:00 gate 5 2025-05-22 09:13:00 gate 7 
    ##                0.003594755                0.004986097 
    ## 2025-05-22 08:48:00 gate 8 2026-05-22 08:47:00 gate 5 
    ##                0.002347259                0.004232158 
    ## 2026-05-22 09:45:00 gate 6 2026-05-22 11:07:00 gate 8 
    ##                0.005456635                0.002649630 
    ## 2026-05-22 10:30:00 gate 7 2025-05-23 09:47:00 gate 5 
    ##                0.006082446                0.003771490 
    ## 2025-05-23 10:35:00 gate 8 2025-05-23 10:15:00 gate 7 
    ##                0.002464191                0.005198586 
    ## 2025-05-23 09:29:00 gate 6 2026-05-23 08:42:00 gate 5 
    ##                0.009377779                0.004068966 
    ## 2026-05-23 10:04:00 gate 6 2026-05-23 10:41:00 gate 7 
    ##                0.005503266                0.006165888 
    ## 2026-05-23 11:12:00 gate 8 2025-05-24 09:24:00 gate 5 
    ##                0.002768482                0.003703918 
    ## 2025-05-24 09:49:00 gate 7 2025-05-24 10:14:00 gate 8 
    ##                0.005433789                0.002318274 
    ## 2026-05-24 08:45:00 gate 5 2026-05-24 09:37:00 gate 6 
    ##                0.004335436                0.005278713 
    ## 2026-05-24 10:19:00 gate 7 2026-05-24 10:59:00 gate 8 
    ##                0.006120641                0.002718486 
    ## 2025-05-25 09:16:00 gate 6 2025-05-25 10:09:00 gate 5 
    ##                0.008750359                0.003724131 
    ## 2025-05-25 10:42:00 gate 7 2025-05-25 11:19:00 gate 8 
    ##                0.005424956                0.002369949 
    ## 2026-05-25 08:34:00 gate 5 2026-05-25 09:29:00 gate 6 
    ##                0.004069551                0.005063153 
    ## 2026-05-25 10:07:00 gate 7 2026-05-25 10:37:00 gate 8 
    ##                0.006133575                0.002533051 
    ## 2025-05-26 08:16:00 gate 6 2025-05-26 09:15:00 gate 5 
    ##                0.009042906                0.004022661 
    ## 2025-05-26 09:32:00 gate 7 2025-05-26 10:00:00 gate 8 
    ##                0.006014936                0.002460498 
    ## 2026-05-26 08:37:00 gate 5 2026-05-26 09:15:00 gate 6 
    ##                0.004116236                0.005208498 
    ## 2026-05-26 09:52:00 gate 7 2026-05-26 10:25:00 gate 8 
    ##                0.006065531                0.002621506 
    ## 2025-05-27 08:30:00 gate 6 2025-05-27 09:23:00 gate 5 
    ##                0.010493162                0.003952798 
    ## 2025-05-27 09:51:00 gate 7 2026-05-27 08:45:00 gate 5 
    ##                0.006078786                0.004217919 
    ## 2026-05-27 10:13:00 gate 6 2026-05-27 12:11:00 gate 7 
    ##                0.005379967                0.005624057 
    ## 2026-05-27 12:53:00 gate 8 2025-05-28 08:37:00 gate 6 
    ##                0.002562619                0.010709412 
    ## 2025-05-28 09:22:00 gate 5 2025-05-28 09:42:00 gate 7 
    ##                0.004505595                0.005740453 
    ## 2025-05-28 10:04:00 gate 8 2026-05-28 08:33:00 gate 5 
    ##                0.002833385                0.004171070 
    ## 2026-05-28 09:30:00 gate 6 2026-05-28 10:12:00 gate 7 
    ##                0.005339797                0.006010144 
    ## 2026-05-28 10:27:00 gate 8 2025-05-29 09:57:00 gate 1 
    ##                0.002554734                0.001788526 
    ## 2025-05-29 08:14:00 gate 6 2025-05-29 08:41:00 gate 5 
    ##                0.011413885                0.003860101 
    ## 2025-05-29 09:17:00 gate 7 2025-05-29 09:38:00 gate 8 
    ##                0.005792813                0.002591327 
    ## 2026-05-29 08:37:00 gate 5 2026-05-29 09:17:00 gate 6 
    ##                0.004057363                0.005249832 
    ## 2026-05-29 09:52:00 gate 7 2026-05-29 10:10:00 gate 8 
    ##                0.005865906                0.002663432 
    ## 2025-05-30 08:11:00 gate 6 2025-05-30 08:14:00 gate 5 
    ##                0.011538550                0.003957441 
    ## 2025-05-30 08:26:00 gate 7 2025-05-30 08:43:00 gate 8 
    ##                0.005559711                0.002741293 
    ## 2026-05-30 08:20:00 gate 5 2026-05-30 09:14:00 gate 6 
    ##                0.003991315                0.005181216 
    ## 2026-05-30 09:47:00 gate 7 2026-05-30 10:13:00 gate 8 
    ##                0.005856377                0.002582546 
    ## 2025-05-31 08:40:00 gate 5 2025-05-31 09:14:00 gate 8 
    ##                0.004179716                0.002496016 
    ## 2025-05-31 09:37:00 gate 1 2025-05-31 09:05:00 gate 7 
    ##                0.001788233                0.006144505 
    ## 2026-05-31 08:46:00 gate 5 2026-05-31 10:01:00 gate 6 
    ##                0.004023733                0.005182725 
    ## 2026-05-31 10:39:00 gate 7 2026-05-31 11:10:00 gate 8 
    ##                0.005515507                0.002611570 
    ## 2025-06-01 08:30:00 gate 6 2025-06-01 09:41:00 gate 5 
    ##                0.009993428                0.004152446 
    ## 2025-06-01 10:08:00 gate 7 2025-06-01 10:28:00 gate 8 
    ##                0.005959467                0.002552075 
    ## 2025-06-01 11:04:00 gate 1 2026-06-01 08:59:00 gate 5 
    ##                0.001765802                0.004035519 
    ## 2026-06-01 09:58:00 gate 6 2026-06-01 10:45:00 gate 7 
    ##                0.005042831                0.005698670 
    ## 2026-06-01 10:48:00 gate 8 2025-06-02 08:31:00 gate 6 
    ##                0.002562089                0.012110699 
    ## 2025-06-02 09:27:00 gate 5 2025-06-02 09:51:00 gate 7 
    ##                0.004561312                0.006037623 
    ## 2025-06-02 10:31:00 gate 8 2026-06-02 09:04:00 gate 5 
    ##                0.002698499                0.004050324 
    ## 2026-06-02 09:43:00 gate 6 2026-06-02 10:22:00 gate 7 
    ##                0.005121392                0.005735892 
    ## 2026-06-02 10:45:00 gate 8 2025-06-03 08:29:00 gate 6 
    ##                0.002489713                0.014589673 
    ## 2025-06-03 09:00:00 gate 5 2025-06-03 09:26:00 gate 7 
    ##                0.004446492                0.006524236 
    ## 2025-06-03 09:36:00 gate 8 2026-06-03 09:01:00 gate 5 
    ##                0.002739988                0.004259319 
    ## 2026-06-03 09:44:00 gate 6 2026-06-03 10:15:00 gate 7 
    ##                0.005191373                0.005915162 
    ## 2026-06-03 10:42:00 gate 8 2025-06-04 08:49:00 gate 6 
    ##                0.002504676                0.012099523 
    ## 2025-06-04 09:07:00 gate 5 2025-06-04 09:29:00 gate 7 
    ##                0.004431711                0.006641587 
    ## 2025-06-04 09:48:00 gate 8 2026-06-04 08:38:00 gate 5 
    ##                0.002656932                0.004011005 
    ## 2026-06-04 09:22:00 gate 6 2026-06-04 11:05:00 gate 7 
    ##                0.005385499                0.005858815 
    ## 2026-06-04 11:37:00 gate 8 2025-06-05 08:37:00 gate 6 
    ##                0.002677414                0.013416148 
    ## 2025-06-05 09:22:00 gate 5 2025-06-05 09:53:00 gate 7 
    ##                0.004464862                0.006098213 
    ## 2025-06-05 10:18:00 gate 8 2026-06-05 08:38:00 gate 5 
    ##                0.002775443                0.004167775 
    ## 2026-06-05 09:28:00 gate 6 2026-06-05 10:02:00 gate 7 
    ##                0.005150969                0.005559922 
    ## 2026-06-05 10:49:00 gate 8 2025-06-06 08:50:00 gate 6 
    ##                0.002460644                0.010957446 
    ## 2025-06-06 09:31:00 gate 5 2025-06-06 09:59:00 gate 7 
    ##                0.004431837                0.006449838 
    ## 2025-06-06 10:13:00 gate 8 2026-06-06 08:30:00 gate 5 
    ##                0.002758587                0.003984007 
    ## 2026-06-06 09:01:00 gate 6 2026-06-06 09:33:00 gate 7 
    ##                0.004984943                0.005704857 
    ## 2026-06-06 09:52:00 gate 8 2025-06-07 08:36:00 gate 6 
    ##                0.002553925                0.013236902 
    ## 2025-06-07 09:02:00 gate 5 2025-06-07 09:58:00 gate 7 
    ##                0.004388907                0.006253855 
    ## 2025-06-07 10:09:00 gate 8 2026-06-07 08:56:00 gate 5 
    ##                0.002870297                0.004041364 
    ## 2026-06-07 09:44:00 gate 6 2026-06-07 10:15:00 gate 7 
    ##                0.005166097                0.005635612 
    ## 2026-06-07 10:47:00 gate 8 2025-06-08 07:27:00 gate 6 
    ##                0.002517379                0.010764077 
    ## 2025-06-08 08:11:00 gate 5 2025-06-08 09:15:00 gate 7 
    ##                0.004682088                0.006140812 
    ## 2025-06-08 09:29:00 gate 8 2026-06-08 08:51:00 gate 5 
    ##                0.002729334                0.004084437 
    ## 2026-06-08 10:25:00 gate 6 2026-06-08 11:06:00 gate 7 
    ##                0.005261892                0.005689851 
    ## 2026-06-08 11:56:00 gate 8 2025-06-09 07:15:00 gate 6 
    ##                0.002508492                0.013119619 
    ## 2025-06-09 08:06:00 gate 5 2025-06-09 08:19:00 gate 7 
    ##                0.004317484                0.006136577 
    ## 2025-06-09 08:46:00 gate 8 2026-06-09 08:28:00 gate 5 
    ##                0.002818630                0.004256026 
    ## 2026-06-09 09:22:00 gate 6 2026-06-09 10:01:00 gate 7 
    ##                0.005387727                0.005861288 
    ## 2026-06-09 10:33:00 gate 8 2025-06-10 07:18:00 gate 6 
    ##                0.002588521                0.012014707 
    ## 2025-06-10 07:47:00 gate 5 2025-06-10 08:10:00 gate 7 
    ##                0.004191556                0.006339071 
    ## 2026-06-10 08:37:00 gate 5 2026-06-10 09:30:00 gate 6 
    ##                0.004059552                0.005392695 
    ## 2026-06-10 10:03:00 gate 7 2026-06-10 10:36:00 gate 8 
    ##                0.005860968                0.002693815 
    ## 2025-06-11 07:26:00 gate 6 2025-06-11 08:15:00 gate 5 
    ##                0.013165266                0.004574568 
    ## 2025-06-11 08:35:00 gate 7 2025-06-11 09:00:00 gate 8 
    ##                0.006224825                0.002628135 
    ## 2026-06-11 08:33:00 gate 5 2026-06-11 09:02:00 gate 6 
    ##                0.004126772                0.005257197 
    ## 2026-06-11 09:27:00 gate 7 2026-06-11 09:47:00 gate 8 
    ##                0.005938918                0.002535418 
    ## 2025-06-12 07:58:00 gate 6 2025-06-12 08:57:00 gate 5 
    ##                0.010866867                0.004144841 
    ## 2025-06-12 09:29:00 gate 7 2025-06-12 10:01:00 gate 8 
    ##                0.005702296                0.002613837 
    ## 2026-06-12 09:00:00 gate 5 2026-06-12 09:41:00 gate 6 
    ##                0.004032135                0.005283393 
    ## 2026-06-12 10:19:00 gate 7 2026-06-12 10:51:00 gate 8 
    ##                0.005719585                0.002692347 
    ## 2025-06-13 08:20:00 gate 6 2025-06-13 09:02:00 gate 5 
    ##                0.011448086                0.004193230 
    ## 2025-06-13 09:25:00 gate 7 2025-06-13 09:47:00 gate 8 
    ##                0.005697672                0.002645611 
    ## 2026-06-13 08:30:00 gate 5 2026-06-13 08:59:00 gate 6 
    ##                0.004194494                0.005227366 
    ## 2026-06-13 09:21:00 gate 7 2026-06-13 09:44:00 gate 8 
    ##                0.006031947                0.002558847 
    ## 2025-06-14 08:27:00 gate 6 2025-06-14 09:01:00 gate 5 
    ##                0.009384058                0.004273696 
    ## 2025-06-14 09:22:00 gate 7 2025-06-14 09:46:00 gate 8 
    ##                0.005525863                0.002561111 
    ## 2026-06-14 07:28:00 gate 5 2026-06-14 07:58:00 gate 6 
    ##                0.003989224                0.005243081 
    ## 2026-06-14 08:21:00 gate 7 2026-06-14 08:40:00 gate 8 
    ##                0.005617178                0.002658692 
    ## 2025-06-15 08:14:00 gate 6 2025-06-15 09:52:00 gate 5 
    ##                0.008713609                0.003882836 
    ## 2025-06-15 09:07:00 gate 7 2025-06-15 09:33:00 gate 8 
    ##                0.005567370                0.002505228 
    ## 2026-06-15 08:33:00 gate 5 2026-06-15 09:11:00 gate 6 
    ##                0.003954195                0.005215322 
    ## 2026-06-15 09:33:00 gate 7 2026-06-15 09:51:00 gate 8 
    ##                0.005595757                0.002661211 
    ## 2025-06-16 08:34:00 gate 6 2025-06-16 09:50:00 gate 7 
    ##                0.009642042                0.005878138 
    ## 2025-06-16 10:18:00 gate 8 2025-06-16 09:24:00 gate 5 
    ##                0.002479963                0.004069160 
    ## 2026-06-16 08:38:00 gate 5 2026-06-16 09:18:00 gate 6 
    ##                0.004256017                0.004891053 
    ## 2026-06-16 09:41:00 gate 7 2026-06-16 10:10:00 gate 8 
    ##                0.005892906                0.002513257 
    ## 2025-06-17 08:16:00 gate 6 2025-06-17 09:02:00 gate 5 
    ##                0.008393219                0.004045350 
    ## 2025-06-17 09:32:00 gate 7 2025-06-17 09:47:00 gate 8 
    ##                0.005604637                0.002510018 
    ## 2026-06-17 08:40:00 gate 5 2026-06-17 09:09:00 gate 6 
    ##                0.004211236                0.005277461 
    ## 2026-06-17 09:29:00 gate 7 2026-06-17 09:47:00 gate 8 
    ##                0.005843678                0.002712146 
    ## 2025-06-18 08:26:00 gate 6 2025-06-18 09:07:00 gate 5 
    ##                0.009449924                0.003935175 
    ## 2025-06-18 09:44:00 gate 7 2026-06-18 09:00:00 gate 5 
    ##                0.005655211                0.003920040 
    ## 2026-06-18 11:17:00 gate 7 2026-06-18 12:00:00 gate 8 
    ##                0.005792832                0.002545630 
    ## 2026-06-18 10:01:00 gate 6 2025-06-19 08:31:00 gate 6 
    ##                0.005202056                0.008261473 
    ## 2025-06-19 08:55:00 gate 5 2025-06-19 09:11:00 gate 7 
    ##                0.004069365                0.005487771 
    ## 2025-06-19 09:34:00 gate 8 2026-06-19 07:23:00 gate 5 
    ##                0.002543035                0.004135441 
    ## 2026-06-19 07:52:00 gate 6 2026-06-19 08:20:00 gate 7 
    ##                0.005355741                0.005726206 
    ## 2026-06-19 08:35:00 gate 8 2025-06-20 09:13:00 gate 5 
    ##                0.002549535                0.003868152 
    ## 2025-06-20 09:56:00 gate 7 2025-06-20 10:38:00 gate 8 
    ##                0.005334618                0.002437672 
    ## 2026-06-20 08:07:00 gate 5 2026-06-20 08:35:00 gate 6 
    ##                0.004051617                0.005496832 
    ## 2026-06-20 09:04:00 gate 7 2026-06-20 09:24:00 gate 8 
    ##                0.005859876                0.002571302 
    ## 2025-06-21 09:37:00 gate 6 2025-06-21 10:18:00 gate 5 
    ##                0.009946933                0.003886823 
    ## 2025-06-21 10:31:00 gate 7 2025-06-21 10:44:00 gate 8 
    ##                0.005734524                0.002496260 
    ## 2026-06-21 08:00:00 gate 5 2026-06-21 08:25:00 gate 6 
    ##                0.004257345                0.005354229 
    ## 2026-06-21 08:27:00 gate 7 2026-06-21 09:04:00 gate 8 
    ##                0.005736650                0.002565277 
    ## 2025-06-22 08:20:00 gate 6 2025-06-22 09:09:00 gate 5 
    ##                0.009068776                0.003980556 
    ## 2025-06-22 09:31:00 gate 7 2025-06-22 10:00:00 gate 8 
    ##                0.005423366                0.002365104 
    ## 2026-06-22 07:30:00 gate 5 2026-06-22 08:13:00 gate 6 
    ##                0.003860602                0.005241574 
    ## 2026-06-22 08:51:00 gate 7 2026-06-22 09:33:00 gate 8 
    ##                0.005552231                0.002428258 
    ## 2025-06-23 08:44:00 gate 6 2025-06-23 09:29:00 gate 5 
    ##                0.007936881                0.004020641 
    ## 2025-06-23 10:16:00 gate 7 2026-06-23 08:38:00 gate 5 
    ##                0.005657440                0.004142120 
    ## 2026-06-23 09:31:00 gate 6 2026-06-23 10:03:00 gate 7 
    ##                0.005244456                0.005741875 
    ## 2026-06-23 10:37:00 gate 8 2025-06-24 08:27:00 gate 6 
    ##                0.002628948                0.009336574 
    ## 2025-06-24 09:10:00 gate 5 2025-06-24 09:41:00 gate 7 
    ##                0.004022754                0.005529038 
    ## 2026-06-24 08:35:00 gate 5 2026-06-24 09:25:00 gate 6 
    ##                0.004138170                0.004959731 
    ## 2026-06-24 09:56:00 gate 7 2026-06-24 10:16:00 gate 8 
    ##                0.005762660                0.002605704 
    ## 2025-06-25 09:04:00 gate 5 2025-06-25 09:27:00 gate 7 
    ##                0.003716618                0.005561905 
    ## 2025-06-25 09:49:00 gate 8 2025-06-25 08:29:00 gate 6 
    ##                0.002488208                0.008957495 
    ## 2026-06-25 08:40:00 gate 5 2026-06-25 09:24:00 gate 6 
    ##                0.004149894                0.005235629 
    ## 2026-06-25 10:21:00 gate 7 2026-06-25 10:48:00 gate 8 
    ##                0.005757538                0.002613123 
    ## 2025-06-26 08:37:00 gate 6 2025-06-26 09:17:00 gate 5 
    ##                0.008603696                0.003722909 
    ## 2025-06-26 09:40:00 gate 7 2025-06-26 10:00:00 gate 8 
    ##                0.005636540                0.002402358 
    ## 2026-06-26 08:30:00 gate 5 2026-06-26 09:10:00 gate 6 
    ##                0.004090688                0.005045209 
    ## 2026-06-26 09:44:00 gate 7 2026-06-26 10:08:00 gate 8 
    ##                0.005692956                0.002456244 
    ## 2025-06-27 09:03:00 gate 6 2025-06-27 09:37:00 gate 5 
    ##                0.009303419                0.004145350 
    ## 2025-06-27 10:07:00 gate 7 2025-06-27 10:30:00 gate 8 
    ##                0.005713610                0.002462549 
    ## 2026-06-27 08:27:00 gate 5 2026-06-27 09:09:00 gate 6 
    ##                0.004183865                0.005031228 
    ## 2026-06-27 09:33:00 gate 7 2026-06-27 09:56:00 gate 8 
    ##                0.005678548                0.002507778 
    ## 2025-06-28 08:28:00 gate 6 2025-06-28 09:08:00 gate 5 
    ##                0.009512328                0.004006304 
    ## 2025-06-28 09:25:00 gate 7 2025-06-28 09:41:00 gate 8 
    ##                0.005636926                0.002469801 
    ## 2026-06-28 08:16:00 gate 5 2026-06-28 08:41:00 gate 6 
    ##                0.003861191                0.005282965 
    ## 2026-06-28 09:13:00 gate 7 2026-06-28 09:29:00 gate 8 
    ##                0.005747391                0.002518936 
    ## 2025-06-29 08:51:00 gate 6 2025-06-29 09:36:00 gate 5 
    ##                0.009494207                0.003794734 
    ## 2025-06-29 10:06:00 gate 7 2025-06-29 10:26:00 gate 8 
    ##                0.005235942                0.002382121 
    ## 2026-06-29 07:45:00 gate 5 2026-06-29 08:08:00 gate 6 
    ##                0.003922609                0.005088747 
    ## 2026-06-29 08:50:00 gate 7 2026-06-29 09:06:00 gate 8 
    ##                0.005350315                0.002409502 
    ## 2025-06-30 08:57:00 gate 6 2025-06-30 09:58:00 gate 5 
    ##                0.009502571                0.003856456 
    ## 2025-06-30 10:47:00 gate 7 2025-06-30 11:17:00 gate 8 
    ##                0.005417317                0.002399801 
    ## 2026-06-30 08:46:00 gate 5 2026-06-30 09:03:00 gate 6 
    ##                0.003815475                0.004712426 
    ## 2026-06-30 09:26:00 gate 7 2026-06-30 09:40:00 gate 8 
    ##                0.005600502                0.002587291 
    ## 2025-03-01 08:45:00 gate 6 2025-03-01 09:24:00 gate 5 
    ##                0.009471018                0.004098193 
    ## 2025-03-01 09:46:00 gate 7 2025-03-01 10:01:00 gate 8 
    ##                0.005282870                0.002308997 
    ## 2025-03-01 10:24:00 gate 1 2026-03-01 10:07:00 gate 6 
    ##                0.001584675                0.004756233 
    ## 2026-03-01 09:26:00 gate 5 2026-03-01 10:46:00 gate 7 
    ##                0.003726398                0.010225024 
    ## 2026-03-01 11:25:00 gate 8 2026-03-03 08:42:00 gate 5 
    ##                0.004341148                0.003903445 
    ## 2026-03-03 09:15:00 gate 6 2026-03-03 10:23:00 gate 7 
    ##                0.004975441                0.011823088 
    ## 2026-03-03 11:16:00 gate 8 2025-03-04 10:40:00 gate 1 
    ##                0.004584438                0.001458726 
    ## 2025-03-04 09:30:00 gate 5 2025-03-04 08:54:00 gate 6 
    ##                0.003783850                0.010085554 
    ## 2025-03-04 09:46:00 gate 7 2025-03-04 10:14:00 gate 8 
    ##                0.005425258                0.002428318 
    ## 2026-03-04 08:54:00 gate 6 2026-03-04 09:19:00 gate 7 
    ##                0.005436056                0.012459576 
    ## 2026-03-04 09:46:00 gate 8 2025-03-05 07:49:00 gate 6 
    ##                0.005947682                0.009798486 
    ## 2025-03-05 08:07:00 gate 5 2025-03-05 07:50:00 gate 7 
    ##                0.004270588                0.005549172 
    ## 2025-03-05 08:08:00 gate 8 2025-03-05 08:33:00 gate 1 
    ##                0.002451367                0.001752355 
    ## 2026-03-05 10:46:00 gate 5 2026-03-05 10:11:00 gate 6 
    ##                0.004200002                0.005659802 
    ## 2026-03-05 09:39:00 gate 7 2026-03-05 08:48:00 gate 8 
    ##                0.013181319                0.007128693 
    ## 2025-03-06 08:40:00 gate 6 2025-03-06 09:31:00 gate 7 
    ##                0.009780690                0.005588036 
    ## 2025-03-06 09:06:00 gate 5 2025-03-06 09:49:00 gate 8 
    ##                0.003960683                0.002458550 
    ## 2025-03-06 10:18:00 gate 1 2026-03-06 10:33:00 gate 8 
    ##                0.001752024                0.007227523 
    ## 2026-03-06 09:47:00 gate 7 2026-03-06 09:22:00 gate 6 
    ##                0.017450778                0.005363054 
    ## 2026-03-06 08:52:00 gate 5 2025-03-07 08:12:00 gate 6 
    ##                0.004714888                0.010174346 
    ## 2025-03-07 08:41:00 gate 5 2025-03-07 08:53:00 gate 7 
    ##                0.003977635                0.005840555 
    ## 2025-03-07 09:07:00 gate 8 2025-03-07 09:26:00 gate 1 
    ##                0.002523798                0.001717240 
    ## 2026-03-07 08:56:00 gate 5 2026-03-07 09:45:00 gate 6 
    ##                0.004693690                0.005714864 
    ## 2026-03-07 10:14:00 gate 7 2026-03-07 11:53:00 gate 8 
    ##                0.017785810                0.007978519 
    ## 2025-03-08 08:18:00 gate 6 2025-03-08 08:45:00 gate 5 
    ##                0.010836158                0.004109178 
    ## 2025-03-08 08:59:00 gate 7 2025-03-08 09:13:00 gate 8 
    ##                0.005856835                0.002518320 
    ## 2025-03-08 09:34:00 gate 1 2026-03-08 09:48:00 gate 5 
    ##                0.001678701                0.004855305 
    ## 2026-03-08 10:08:00 gate 6 2026-03-08 10:30:00 gate 7 
    ##                0.005798743                0.019260282 
    ## 2026-03-08 10:55:00 gate 8 2026-03-09 08:41:00 gate 5 
    ##                0.007401709                0.004552030 
    ## 2026-03-09 09:06:00 gate 6 2026-03-09 09:41:00 gate 7 
    ##                0.005894617                0.018844291 
    ## 2026-03-09 10:09:00 gate 8 2026-03-10 08:37:00 gate 5 
    ##                0.007835936                0.004886445 
    ## 2026-03-10 09:15:00 gate 6 2026-03-10 09:45:00 gate 7 
    ##                0.006192909                0.018926451 
    ## 2026-03-10 10:20:00 gate 8 2025-03-11 08:44:00 gate 5 
    ##                0.007930204                0.004425426 
    ## 2025-03-11 08:22:00 gate 6 2025-03-11 08:55:00 gate 7 
    ##                0.011611966                0.005792720 
    ## 2025-03-11 09:08:00 gate 8 2026-03-11 08:31:00 gate 5 
    ##                0.002570494                0.004472236 
    ## 2026-03-11 09:22:00 gate 7 2026-03-11 09:06:00 gate 6 
    ##                0.006479811                0.005361846 
    ## 2026-03-11 09:35:00 gate 8 2025-03-12 08:17:00 gate 6 
    ##                0.002766393                0.012928865 
    ## 2025-03-12 08:46:00 gate 5 2025-03-12 09:07:00 gate 7 
    ##                0.004466770                0.005551535 
    ## 2025-03-12 09:22:00 gate 8 2025-03-12 09:47:00 gate 1 
    ##                0.002609741                0.001641415 
    ## 2026-03-12 08:22:00 gate 5 2026-03-12 08:41:00 gate 6 
    ##                0.004885338                0.005762705 
    ## 2026-03-12 08:59:00 gate 7 2026-03-12 09:09:00 gate 8 
    ##                0.006848558                0.003215117 
    ## 2026-03-13 08:46:00 gate 5 2026-03-13 09:04:00 gate 6 
    ##                0.005229820                0.006230928 
    ## 2026-03-13 09:17:00 gate 7 2026-03-13 09:27:00 gate 8 
    ##                0.007411060                0.003500171 
    ## 2025-03-14 02:36:00 gate 6 2025-03-14 02:45:00 gate 5 
    ##                0.011022387                0.004321167 
    ## 2025-03-14 03:03:00 gate 8 2026-03-14 08:17:00 gate 5 
    ##                0.002677911                0.004907272 
    ## 2026-03-14 08:30:00 gate 6 2026-03-14 08:44:00 gate 7 
    ##                0.006843647                0.007277090 
    ## 2026-03-14 08:58:00 gate 8 2025-03-15 01:23:00 gate 6 
    ##                0.003664834                0.006033905 
    ## 2025-03-15 01:37:00 gate 5 2026-03-15 08:45:00 gate 5 
    ##                0.003393399                0.005382872 
    ## 2026-03-15 09:12:00 gate 6 2026-03-15 09:32:00 gate 7 
    ##                0.006784975                0.007857342 
    ## 2026-03-15 09:48:00 gate 8 2026-03-16 08:48:00 gate 5 
    ##                0.003426785                0.005368085 
    ## 2026-03-16 09:21:00 gate 6 2026-03-16 09:31:00 gate 7 
    ##                0.006617298                0.007405434 
    ## 2026-03-16 09:41:00 gate 8 2026-03-17 08:51:00 gate 5 
    ##                0.003620588                0.005176430 
    ## 2026-03-17 09:19:00 gate 6 2026-03-17 09:37:00 gate 7 
    ##                0.006848562                0.007822277 
    ## 2026-03-17 09:59:00 gate 8 2026-03-18 08:16:00 gate 5 
    ##                0.003732892                0.005625248 
    ## 2026-03-18 08:30:00 gate 6 2026-03-18 08:44:00 gate 7 
    ##                0.006684100                0.007673680 
    ## 2026-03-18 08:54:00 gate 8 2025-03-18 18:50:00 gate 8 
    ##                0.003429207                0.002321699 
    ## 2025-03-18 18:57:00 gate 7 2025-03-18 19:08:00 gate 6 
    ##                0.005556020                0.009993418 
    ## 2025-03-18 19:05:00 gate 1 2025-03-18 18:50:00 gate 5 
    ##                0.001641231                0.004068388 
    ## 2026-03-19 08:49:00 gate 5 2026-03-19 09:13:00 gate 6 
    ##                0.005818458                0.007355883 
    ## 2026-03-19 09:35:00 gate 7 2026-03-19 09:55:00 gate 8 
    ##                0.008473951                0.004126090 
    ## 2025-03-19 16:25:00 gate 6 2025-03-19 16:44:00 gate 5 
    ##                0.005341129                0.003040046 
    ## 2025-03-19 22:38:00 gate 8 2025-03-19 22:26:00 gate 7 
    ##                0.001914007                0.004418110 
    ## 2025-03-19 22:09:00 gate 6 2026-03-20 08:25:00 gate 5 
    ##                0.005292434                0.006178812 
    ## 2026-03-20 08:38:00 gate 6 2026-03-20 08:48:00 gate 7 
    ##                0.006792363                0.008824648 
    ## 2026-03-20 09:00:00 gate 8 2025-03-20 11:12:00 gate 5 
    ##                0.003930256                0.003419545 
    ## 2025-03-20 10:55:00 gate 6 2025-03-20 11:26:00 gate 7 
    ##                0.007382716                0.004980365 
    ## 2026-03-21 08:24:00 gate 5 2026-03-21 09:14:00 gate 6 
    ##                0.006022490                0.007143571 
    ## 2026-03-21 09:59:00 gate 7 2026-03-21 10:31:00 gate 8 
    ##                0.008644987                0.004055211 
    ## 2025-03-22 09:27:00 gate 8 2025-03-22 09:10:00 gate 7 
    ##                0.002190005                0.004983734 
    ## 2025-03-22 08:05:00 gate 6 2025-03-22 08:52:00 gate 5 
    ##                0.007529936                0.003458057 
    ## 2026-03-22 08:31:00 gate 5 2026-03-22 09:23:00 gate 6 
    ##                0.005650048                0.007134401 
    ## 2026-03-22 10:16:00 gate 7 2026-03-22 10:57:00 gate 8 
    ##                0.008054017                0.003776859 
    ## 2026-03-23 08:22:00 gate 5 2026-03-23 09:34:00 gate 6 
    ##                0.005790949                0.006988412 
    ## 2026-03-23 10:30:00 gate 7 2026-03-23 11:05:00 gate 8 
    ##                0.008175465                0.003928704 
    ## 2025-03-25 09:34:00 gate 8 2025-03-25 09:18:00 gate 7 
    ##                0.002341571                0.005376831 
    ## 2025-03-25 08:42:00 gate 6 2025-03-25 09:00:00 gate 5 
    ##                0.009259969                0.003965993 
    ## 2025-03-26 08:36:00 gate 6 2025-03-26 08:57:00 gate 5 
    ##                0.008627548                0.003656696 
    ## 2025-03-26 09:16:00 gate 7 2025-03-26 09:31:00 gate 8 
    ##                0.005322835                0.002357424 
    ## 2025-03-26 09:56:00 gate 1 2025-03-27 08:39:00 gate 6 
    ##                0.001575089                0.009965986 
    ## 2025-03-27 08:58:00 gate 5 2025-03-27 09:12:00 gate 7 
    ##                0.003813041                0.005322194 
    ## 2025-03-27 09:34:00 gate 8 2025-03-27 10:00:00 gate 1 
    ##                0.002456855                0.001647225 
    ## 2026-03-26 16:14:00 gate 7 2026-03-26 16:22:00 gate 6 
    ##                0.005552810                0.005009410 
    ## 2026-03-26 16:28:00 gate 5 2026-03-27 04:03:00 gate 5 
    ##                0.003902498                0.003789477 
    ## 2026-03-27 04:02:00 gate 6 2026-03-27 04:19:00 gate 7 
    ##                0.004685768                0.005581841 
    ## 2026-03-27 04:29:00 gate 8 2025-03-28 08:22:00 gate 6 
    ##                0.002644353                0.011657359 
    ## 2025-03-28 08:39:00 gate 5 2025-03-28 09:03:00 gate 8 
    ##                0.004201306                0.002393624 
    ## 2026-03-28 06:53:00 gate 5 2026-03-28 06:54:00 gate 6 
    ##                0.003245496                0.004115995 
    ## 2026-03-28 06:48:00 gate 7 2026-03-28 06:45:00 gate 8 
    ##                0.005168685                0.002469470 
    ## 2025-03-29 09:14:00 gate 7 2025-03-29 09:24:00 gate 8 
    ##                0.005415498                0.002436863 
    ## 2026-03-30 10:06:00 gate 5 2026-03-30 10:44:00 gate 6 
    ##                0.005940639                0.007213963 
    ## 2026-03-30 11:21:00 gate 7 2026-03-30 11:44:00 gate 8 
    ##                0.008042377                0.003931538 
    ## 2026-03-31 08:12:00 gate 5 2026-03-31 08:43:00 gate 6 
    ##                0.005781207                0.006853919 
    ## 2026-03-31 09:02:00 gate 7 2026-03-31 09:29:00 gate 8 
    ##                0.007975829                0.003704325 
    ## 2025-04-01 09:02:00 gate 8 2025-04-01 08:48:00 gate 7 
    ##                0.002299462                0.005320128 
    ## 2025-04-01 08:16:00 gate 6 2025-04-01 08:35:00 gate 5 
    ##                0.007884675                0.003902853 
    ## 2025-04-01 09:22:00 gate 1 2026-04-01 08:12:00 gate 5 
    ##                0.001591493                0.005702394 
    ## 2026-04-01 08:34:00 gate 6 2026-04-01 08:56:00 gate 7 
    ##                0.007489572                0.008165810 
    ## 2026-04-01 09:31:00 gate 8 2025-04-02 08:21:00 gate 6 
    ##                0.004136245                0.009814673 
    ## 2025-04-02 08:42:00 gate 5 2025-04-02 09:02:00 gate 7 
    ##                0.003560695                0.005006821 
    ## 2025-04-02 09:34:00 gate 1 2026-04-02 08:35:00 gate 5 
    ##                0.001578885                0.005826825 
    ## 2026-04-02 09:26:00 gate 6 2026-04-02 10:11:00 gate 7 
    ##                0.007109542                0.007797096 
    ## 2026-04-02 10:58:00 gate 8 2025-04-03 08:32:00 gate 6 
    ##                0.003979322                0.011005417 
    ## 2025-04-03 08:51:00 gate 5 2025-04-03 09:08:00 gate 7 
    ##                0.003916884                0.005388626 
    ## 2025-04-03 09:28:00 gate 8 2025-04-03 09:49:00 gate 1 
    ##                0.002418909                0.001604989 
    ## 2026-04-03 08:44:00 gate 5 2026-04-03 09:49:00 gate 6 
    ##                0.005090554                0.007041710 
    ## 2026-04-03 10:43:00 gate 7 2026-04-03 11:46:00 gate 8 
    ##                0.007610633                0.003971007 
    ## 2025-04-04 08:24:00 gate 6 2025-04-04 09:13:00 gate 5 
    ##                0.014328676                0.004434332 
    ## 2025-04-04 09:41:00 gate 7 2025-04-04 10:03:00 gate 8 
    ##                0.006224675                0.002651819 
    ## 2026-04-04 08:50:00 gate 5 2026-04-04 09:42:00 gate 6 
    ##                0.006042813                0.006826365 
    ## 2026-04-04 10:33:00 gate 7 2026-04-04 11:13:00 gate 8 
    ##                0.008466439                0.004004125 
    ## 2025-04-05 08:54:00 gate 6 2025-04-05 09:19:00 gate 5 
    ##                0.013696571                0.004466685 
    ## 2025-04-05 09:38:00 gate 7 2025-04-05 10:00:00 gate 8 
    ##                0.006071830                0.002727314 
    ## 2026-04-05 09:46:00 gate 5 2026-04-05 10:43:00 gate 6 
    ##                0.006012069                0.007124696 
    ## 2026-04-05 11:16:00 gate 7 2026-04-05 12:09:00 gate 8 
    ##                0.008842517                0.004299953 
    ## 2026-04-06 08:45:00 gate 5 2026-04-06 09:35:00 gate 6 
    ##                0.005976506                0.006926860 
    ## 2026-04-06 09:56:00 gate 7 2026-04-06 10:37:00 gate 8 
    ##                0.008773402                0.003931625 
    ## 2026-04-07 06:01:00 gate 5 2026-04-07 05:59:00 gate 6 
    ##                0.005831091                0.006507338 
    ## 2026-04-07 06:35:00 gate 7 2026-04-07 06:34:00 gate 8 
    ##                0.008174247                0.003484512 
    ## 2025-04-08 09:49:00 gate 1 2025-04-08 08:25:00 gate 6 
    ##                0.001828570                0.016693817 
    ## 2025-04-08 08:43:00 gate 5 2025-04-08 09:10:00 gate 7 
    ##                0.004800925                0.005875799 
    ## 2026-04-08 05:02:00 gate 5 2026-04-08 05:10:00 gate 6 
    ##                0.003189483                0.004056268 
    ## 2026-04-08 05:28:00 gate 7 2026-04-08 05:41:00 gate 8 
    ##                0.004570522                0.002071007 
    ## 2025-04-09 08:32:00 gate 6 2025-04-09 09:22:00 gate 5 
    ##                0.014066179                0.004649510 
    ## 2026-04-09 03:50:00 gate 5 2026-04-09 03:58:00 gate 6 
    ##                0.002934637                0.003769473 
    ## 2026-04-09 04:00:00 gate 7 2026-04-09 04:06:00 gate 8 
    ##                0.004275199                0.001900023

``` r
# Sum across open gates per day and draw to get daily total trap efficiency (t_d)
t_d <- 
  as_tibble(te_mat, .name_repair = "minimal") |>
  rownames_to_column(var = "draw_index_posterior_predict") |>
  pivot_longer(
    cols = -draw_index_posterior_predict,
    names_to = "sample_date_sample_time_station_code",
    values_to = "t_di") |>
  mutate(draw_index_posterior_predict = as.integer(draw_index_posterior_predict)) |>
  left_join(counts, by = join_by(sample_date_sample_time_station_code)) |>
  group_by(id_date, draw_index_posterior_predict) |>
  summarise(
    t_d = sum(t_di),
    percent_q_d = sum(percent_q_di),
    .groups = "drop")

#
p_d_draws <- 
  inner_join(
    x = mutate(counts, unmarked, c_di_unmarked = unmarked / sampling_weight, marked, c_di_marked = marked / sampling_weight) |> 
      group_by(id_date) |> 
      summarize(c_d_unmarked = sum(c_di_unmarked), c_d_marked = sum(c_di_marked)),
    y = t_d,
    by = join_by(id_date)) |>
  mutate(p_d_unmarked = c_d_unmarked / t_d, p_d_marked = c_d_marked / t_d, p_d_wild = pmax(p_d_unmarked - 3*p_d_marked, 0))


daily_counts <- 
  group_by(counts, id_date, trap_sample_type) |> 
  summarise(count_unmarked = sum(unmarked), count_marked = sum(marked)) |>
  ungroup()

p_d <- 
  group_by(p_d_draws, id_date, c_d_unmarked, c_d_marked, percent_q_d) |>
  summarise(
    t_d_med = median(t_d, na.rm = TRUE) |> round(4),
    t_d_L95 = quantile(t_d, probs = 0.025, na.rm = TRUE) |> round(4),
    t_d_U95 = quantile(t_d, probs = 0.975, na.rm = TRUE) |> round(4),
    p_d_unmarked_med = median(p_d_unmarked, na.rm = TRUE) |> round(),
    p_d_unmarked_L95 = quantile(p_d_unmarked, probs = 0.025, na.rm = TRUE) |> round(),
    p_d_unmarked_U95 = quantile(p_d_unmarked, probs = 0.975, na.rm = TRUE) |> round(),
    p_d_marked_med = median(p_d_marked, na.rm = TRUE) |> round(),
    p_d_marked_L95 = quantile(p_d_marked, probs = 0.025, na.rm = TRUE) |> round(),
    p_d_marked_U95 = quantile(p_d_marked, probs = 0.975, na.rm = TRUE) |> round(),
    p_d_wild_med = median(p_d_wild, na.rm = TRUE) |> round(),
    p_d_wild_L95 = quantile(p_d_wild, probs = 0.025, na.rm = TRUE) |> round(),
    p_d_wild_U95 = quantile(p_d_wild, probs = 0.975, na.rm = TRUE) |> round()) |>
  ungroup() |>
  mutate(
    year = year(id_date), 
    day = yday(id_date), 
    c_d_unmarked = round(c_d_unmarked, 1), 
    c_d_marked = round(c_d_marked, 1), 
    percent_q_d = round(percent_q_d, 2)) |>
  left_join(y = daily_counts) |>
  relocate(year, day, trap_sample_type, count_unmarked, count_marked, .after = id_date)

date_labels <- 
  tibble(
    breaks = c(yday(date("2025-03-01")), yday(date("2025-04-01")), yday(date("2025-05-01")), yday(date("2025-06-01"))), 
    minor_breaks = c(yday(date("2025-03-15")), yday(date("2025-04-15")), yday(date("2025-05-15")), yday(date("2025-06-15"))), 
    labels = c("Mar-01", "Apr-01", "May-01", "Jun-01"))
```

``` r
ggplot(p_d, aes(x = day, y = p_d_wild_med)) +
  geom_ribbon(aes(x = day, ymin = p_d_wild_L95, ymax = p_d_wild_U95)) +
  geom_line(colour = "lightblue") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  scale_x_continuous(
    breaks = date_labels$breaks, 
    minor_breaks = date_labels$minor_breaks, 
    labels = date_labels$labels, 
    name = NULL)
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
ggplot(p_d, aes(x = p_d_unmarked_med, y = p_d_marked_med, colour = factor(year))) +
  scale_x_continuous(transform = "log1p") +
  scale_y_continuous(transform = "log1p") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  geom_point(show.legend = FALSE)
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
ggplot(p_d, aes(x = p_d_unmarked_med, y = p_d_wild_med, colour = factor(year))) +
  scale_x_continuous(transform = "log1p") +
  scale_y_continuous(transform = "log1p") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  geom_point(show.legend = FALSE)
```

![](wild-passage-spring-outmigration-2025-2026-revised_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

``` r
write_csv(p_d, "p_d_revised.csv")
```
