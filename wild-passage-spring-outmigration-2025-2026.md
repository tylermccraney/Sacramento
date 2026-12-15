Spring Outmigration 2025 & 2026
================
Tyler McCraney

``` r
library(brms)
library(tidyverse)

# Catch table
# read_csv("../edi.1365.15/catch.csv") |> attr("spec")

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

glimpse(catch)
```

    ## Rows: 1,097,244
    ## Columns: 16
    ## $ catch_id        <int> 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 14, 15, 16, 17, 19…
    ## $ sample_row_id   <int> 4467, 11198, 1582, 8214, 4275, 13572, 1511, 5425, 1400…
    ## $ station_code    <chr> "gate 11", "gate 5", "gate 1", "gate 6", "gate 2", "ga…
    ## $ sample_date     <date> 2000-04-25, 1995-04-26, 2004-08-06, 2000-03-14, 1995-…
    ## $ sample_time     <time> 06:48:00, 11:08:00, 10:06:00, 08:51:00, 08:35:00, 09:…
    ## $ common_name     <chr> "Chinook Salmon", "Chinook Salmon", "Rainbow Trout", "…
    ## $ fork_length     <dbl> 73, 68, 67, 117, 61, 71, 63, 33, 121, 37, 56, 73, 62, …
    ## $ dead            <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE…
    ## $ lifestage       <chr> "n/p", "n/p", "R4", "n/p", "n/p", "n/p", "n/p", "n/p",…
    ## $ weight          <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA…
    ## $ count           <int> 1, 8, 1, 1, 3, 1, 1, 1, 1, 4, 1, 1, 1, 1, 1, 1, 1, 1, …
    ## $ run             <chr> "Fall", "Fall", "not recorded", "not recorded", "Fall"…
    ## $ count_reference <int> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ ad_pelvic       <lgl> FALSE, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,…
    ## $ adclip          <lgl> TRUE, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ mark_code       <chr> "Adclipped", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, N…

``` r
# A few FL have decimal digits. Lets round them.
catch[279828, 7] <- round(catch[279828, 7])
catch[281362, 7] <- round(catch[281362, 7])
catch[596745, 7] <- round(catch[596745, 7])


# Trap table
# read_csv("../edi.1365.15/trap.csv") |> attr("spec")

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

trap <- read_csv("../edi.1365.15/trap.csv", col_types = trap_col)

glimpse(trap)
```

    ## Rows: 39,204
    ## Columns: 30
    ## $ sample_row_id     <int> 1826, 19806, 14090, 17830, 15069, 13792, 15575, 3183…
    ## $ sample_id         <chr> "225_07", "206_96", "72_11", "301_05", "272_95", "31…
    ## $ id_date           <date> 2007-08-13, 1996-07-24, 2011-03-13, 2005-10-28, 199…
    ## $ id_week           <int> 33, 30, 10, 43, 39, 4, 6, 30, 35, 1, 48, 23, 37, 7, …
    ## $ start_date        <date> 2007-08-12, 1996-07-24, 2011-03-12, 2005-10-27, 199…
    ## $ start_time        <time> 10:53:00, 02:45:00, 11:59:00, 09:04:00, 17:18:00, 0…
    ## $ station_code      <chr> "gate 1", "gate 9", "gate 6", "gate 8", "gate 7", "g…
    ## $ start_counter     <int> 0, NA, 0, 0, NA, 0, 0, NA, NA, 0, 0, 0, 0, NA, 0, 0,…
    ## $ counter           <int> 7097, NA, 8223, 6607, NA, NA, 10404, NA, NA, 1521, 9…
    ## $ gear_condition    <chr> "normal", "normal", "normal", "normal", "normal", "n…
    ## $ trap_sample_type  <chr> "normal", "random mort and storm", "normal", "normal…
    ## $ habitat           <chr> NA, NA, "run", "run", NA, "run", "run", NA, NA, "run…
    ## $ debris_tubs       <dbl> 3.3, NA, 2.0, 2.6, NA, 3.6, 3.1, NA, NA, 1.0, NA, 3.…
    ## $ cone              <dbl> 1.0, 1.0, 1.0, 1.0, 1.0, 0.5, 1.0, 1.0, 1.0, 1.0, 1.…
    ## $ fish_properly     <chr> "y", "y", "y", "y", "y", "y", "y", "y", "y", "y", "y…
    ## $ flow_cfs          <dbl> 12055, 13680, 8303, 7738, 9716, 10659, 29254, NA, 13…
    ## $ temperature       <dbl> NA, NA, 50.70, 56.30, NA, 49.40, 48.70, 13.90, 14.00…
    ## $ turbidity         <dbl> 0.86, NA, 4.78, 1.56, NA, 20.40, 8.51, 3.50, 3.20, 3…
    ## $ velocity          <dbl> 2.486153, 1.400000, 3.338125, 2.820708, 3.600000, 4.…
    ## $ river_depth       <dbl> NA, NA, 5.0, 8.0, NA, 7.5, 7.0, NA, NA, NA, 99.0, NA…
    ## $ gear              <chr> "RSTR8", "RSTR8", "RSTR8", "RSTR8", "RSTR8", "RSTR8"…
    ## $ diel              <chr> NA, "N3", NA, NA, NA, NA, NA, NA, NA, "D3", "D", NA,…
    ## $ sampling_weight   <dbl> 1.0437500, 0.9890000, 0.8131944, 0.9970000, 0.169000…
    ## $ location_in_river <chr> "MC", "MC", "MC", "WM", "MC", "MC", "MC", "WM", "MC"…
    ## $ volume            <dbl> 5380830.9, 367819.2, 5769601.9, 5978592.9, 79704.0, …
    ## $ weather           <chr> "clear", "clear", "cloudy", "cloudy", "clear", "clou…
    ## $ cone_depth        <int> 47, 48, 48, 48, 48, 50, 50, 48, 48, 49, 48, 48, 47, …
    ## $ q_sid             <dbl> 23911, 27133, 16469, 15348, 19271, 21142, 58024, NA,…
    ## $ acre_feet         <dbl> 118.349106, 8.537884, 162.878430, 137.662594, 10.826…
    ## $ qa_done           <chr> "Finalized", "Finalized", "Finalized", "Finalized", …

``` r
dat <- 
  full_join(x = trap, y = catch) |> 
  arrange(id_date, station_code, start_date, start_time, sample_date, sample_time)

# Cleanup workspace
rm(catch, catch_col, trap, trap_col)

# Wrangle data
# glimpse(dat)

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

glimpse(dat)
```

    ## Rows: 1,097,244
    ## Columns: 44
    ## $ sample_row_id     <int> 3023, 3024, 3024, 3024, 3024, 3024, 3024, 3024, 3024…
    ## $ sample_id         <chr> "200_94", "200_94", "200_94", "200_94", "200_94", "2…
    ## $ id_date           <date> 1994-07-18, 1994-07-19, 1994-07-19, 1994-07-19, 199…
    ## $ id_week           <int> 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, …
    ## $ start_date        <date> 1994-07-18, 1994-07-18, 1994-07-18, 1994-07-18, 199…
    ## $ start_time        <time> 12:00:00, 15:16:00, 15:16:00, 15:16:00, 15:16:00, 1…
    ## $ station_code      <chr> "gate 11", "gate 11", "gate 11", "gate 11", "gate 11…
    ## $ start_counter     <int> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ counter           <int> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ gear_condition    <chr> "normal", "normal", "normal", "normal", "normal", "n…
    ## $ trap_sample_type  <chr> "normal", "normal", "normal", "normal", "normal", "n…
    ## $ habitat           <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ debris_tubs       <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ cone              <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1…
    ## $ fish_properly     <lgl> TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE…
    ## $ flow_cfs          <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ temperature       <dbl> 13.9, 14.8, 14.8, 14.8, 14.8, 14.8, 14.8, 14.8, 14.8…
    ## $ turbidity         <dbl> 1.5, 1.4, 1.4, 1.4, 1.4, 1.4, 1.4, 1.4, 1.4, 1.4, 1.…
    ## $ velocity          <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ river_depth       <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ gear              <chr> "RSTR8", "RSTR8", "RSTR8", "RSTR8", "RSTR8", "RSTR8"…
    ## $ diel              <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ sampling_weight   <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1…
    ## $ location_in_river <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ volume            <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ weather           <chr> "clear", "clear", "clear", "clear", "clear", "clear"…
    ## $ cone_depth        <int> 48, 48, 48, 48, 48, 48, 48, 48, 48, 48, 48, 48, 48, …
    ## $ q_sid             <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ acre_feet         <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ qa_done           <chr> "Finalized", "Finalized", "Finalized", "Finalized", …
    ## $ catch_id          <int> NA, 31288, 62071, 82747, 140559, 143967, 231164, 237…
    ## $ sample_date       <date> 1994-07-18, 1994-07-19, 1994-07-19, 1994-07-19, 199…
    ## $ sample_time       <time> 15:16:00, 08:22:00, 08:22:00, 08:22:00, 08:22:00, 0…
    ## $ common_name       <chr> NA, "Sacramento Sucker", "Chinook Salmon", "Sacramen…
    ## $ fork_length       <dbl> NA, 27, 64, 45, 37, 25, 31, 93, 25, 31, 89, 44, 40, …
    ## $ dead              <lgl> NA, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,…
    ## $ lifestage         <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ weight            <dbl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ count             <int> NA, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, …
    ## $ run               <chr> NA, NA, "Late Fall", NA, NA, NA, NA, "Fall", NA, NA,…
    ## $ count_reference   <int> NA, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, …
    ## $ ad_pelvic         <lgl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ adclip            <lgl> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …
    ## $ mark_code         <chr> NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, …

``` r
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
  summarise(count = sum(count)) |>
  ungroup() |>
  pivot_wider(names_from = unmarked, values_from = count) |>
  rename(unmarked = `TRUE`, marked = `FALSE`) |>
  filter(!is.na(sample_id)) |>
  replace_na(replace = list(unmarked=0, marked=0)) |>
  mutate(
    sample_date__sample_time__station_code=paste(sample_date, sample_time, station_code, sep = "__"), 
    percent_q_di = (x_di / q_d) * 100)


glimpse(counts)
```

    ## Rows: 882
    ## Columns: 27
    ## $ sample_id                              <chr> "100_25", "100_25", "100_25", "…
    ## $ id_date                                <date> 2025-04-10, 2025-04-10, 2025-0…
    ## $ id_week                                <int> 15, 15, 15, 15, 15, 15, 15, 15,…
    ## $ start_date                             <date> 2025-04-09, 2025-04-09, 2025-0…
    ## $ start_time                             <time> 08:32:00, 09:22:00, 09:36:00, …
    ## $ sample_date                            <date> 2025-04-10, 2025-04-10, 2025-0…
    ## $ sample_time                            <time> 08:24:00, 08:23:00, 09:02:00, …
    ## $ station_code                           <chr> "gate 6", "gate 5", "gate 7", "…
    ## $ sampling_weight                        <dbl> 0.9944444, 0.9590278, 0.9763889…
    ## $ trap_sample_type                       <chr> "normal", "normal", "normal", N…
    ## $ gear                                   <chr> "RSTR8", "RSTR5", "RSTR5", "RST…
    ## $ location_in_river                      <chr> "MC", "MC", "MC", "MC", "MC", "…
    ## $ cone                                   <dbl> 1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 0…
    ## $ cone_depth                             <int> 50, 28, 28, 28, 28, 27, 28, 28,…
    ## $ flow_cfs                               <dbl> 8758, 8758, 8758, 10945, 10945,…
    ## $ velocity                               <dbl> 4.075953, 3.882237, 3.145917, 3…
    ## $ volume                                 <dbl> 9105353.4, 2653877.7, 2189463.6…
    ## $ q_d                                    <dbl> 17370, 17370, 17370, 21709, 217…
    ## $ x_di                                   <dbl> 210.19792, 63.52751, 51.47864, …
    ## $ debris_tubs                            <dbl> 1.6, 1.0, 0.3, 0.4, 0.5, 0.2, 0…
    ## $ turbidity                              <dbl> 5.28, 4.76, 5.18, 7.44, 5.65, 6…
    ## $ river_depth                            <dbl> 4.3, 4.7, 6.5, 6.6, 7.7, 6.6, 5…
    ## $ diel                                   <chr> NA, NA, NA, "N2", "N2", "N2", "…
    ## $ unmarked                               <int> 1, 5, 1, 167, 193, 59, 8, 4, 3,…
    ## $ marked                                 <int> 0, 0, 0, 46, 59, 17, 5, 0, 0, 2…
    ## $ sample_date__sample_time__station_code <chr> "2025-04-10__08:24:00__gate 6",…
    ## $ percent_q_di                           <dbl> 1.21012042, 0.36573121, 0.29636…

``` r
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
# Priors
te_priors <- 
  c(prior(prior = normal(-6, 1), class = Intercept), 
    prior(prior = normal(1, 1), class = b), 
    prior(prior = exponential(2), class = sd, group = station_code, coef = Intercept),
    prior(prior = exponential(3), class = sd, group = station_code, coef = percent_q_di),
    prior(prior = lkj(2), class = cor), 
    prior(prior = exponential(0.1), class = phi)
    )

te_model <-
  brm(
    formula = recapture_count | trials(release_count) ~ percent_q_di + (percent_q_di | station_code),
    prior = te_priors,
    data = te_trials,
    family = beta_binomial,
    cores = 4,
    silent = 2, 
    refresh = 0, 
    open_progress = FALSE,
    control = list(adapt_delta = 0.99),
    save_pars = save_pars(all = TRUE))
```

    ## Running /Library/Frameworks/R.framework/Resources/bin/R CMD SHLIB foo.c
    ## using C compiler: ‘Apple clang version 21.0.0 (clang-2100.4.1.1)’
    ## using SDK: ‘MacOSX27.2.sdk’
    ## clang -arch arm64 -I"/Library/Frameworks/R.framework/Resources/include" -DNDEBUG   -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/Rcpp/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppEigen/include/unsupported"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/BH/include" -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/src/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/"  -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include/" -DRCPP_PARALLEL_USE_TBB=1 -DTBB_INTERFACE_NEW -I/Library/Frameworks/R.framework/Versions/4.6/Resources/library/RcppParallel/include -I"/Library/Frameworks/R.framework/Versions/4.6/Resources/library/rstan/include" -DEIGEN_NO_DEBUG  -DBOOST_DISABLE_ASSERTS  -DBOOST_PENDING_INTEGER_LOG2_HPP  -DSTAN_THREADS  -DUSE_STANC3 -DSTRICT_R_HEADERS  -DBOOST_PHOENIX_NO_VARIADIC_EXPRESSION  -D_HAS_AUTO_PTR_ETC=0  -include '/Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp'  -D_REENTRANT -DRCPP_PARALLEL_USE_TBB=1   -I/opt/R/arm64/include    -fPIC  -falign-functions=64 -Wall -g -O2  -c foo.c -o foo.o
    ## In file included from <built-in>:1:
    ## /Library/Frameworks/R.framework/Versions/4.6/Resources/library/StanHeaders/include/stan/math/prim/fun/Eigen.hpp:3:10: fatal error: 'stdexcept' file not found
    ##     3 | #include <stdexcept>
    ##       |          ^~~~~~~~~~~
    ## 1 error generated.
    ## make: *** [foo.o] Error 1

``` r
plot(te_model, nvariables = 6)
```

![](wild-passage-spring-outmigration-2025-2026_files/figure-gfm/unnamed-chunk-2-1.png)<!-- -->

``` r
te_model <- add_criterion(te_model, criterion = "loo", moment_match = TRUE)

pp_check(te_model) + scale_color_viridis_d(end = 0.5)
```

![](wild-passage-spring-outmigration-2025-2026_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
# We predict trap efficiency (te) based on te trial release of 1,000 natural origin juvenile Chinook salmon.
release_count <- 1000

te_mat <- posterior_predict(object = te_model, newdata = mutate(counts, release_count = release_count), re_formula = NULL, allow_new_levels = TRUE) / release_count

colnames(te_mat) <- counts$sample_date__sample_time__station_code

t_d <- 
  left_join(
    x=counts, 
    y=as_tibble(te_mat, .name_repair = "minimal") |> 
      rownames_to_column(var = "draw_index_posterior_predict") |>
      pivot_longer(cols = starts_with(match = "2"), names_to = "sample_date__sample_time__station_code", values_to = "t_di"), 
    by=join_by(sample_date__sample_time__station_code)) |> 
  mutate(draw_index_posterior_predict = as.integer(draw_index_posterior_predict)) |> 
  group_by(id_date, draw_index_posterior_predict) |>
  summarise(t_d = sum(t_di), percent_q_d = sum(percent_q_di)) |>
  ungroup() 

p_d_draws <- 
  inner_join(
    x = mutate(counts, unmarked, c_di_unmarked = unmarked / sampling_weight, marked, c_di_marked = marked / sampling_weight) |> 
      group_by(id_date) |> 
      summarize(c_d_unmarked = sum(c_di_unmarked), c_d_marked = sum(c_di_marked)),
    y = t_d,
    by = join_by(id_date)) |>
  mutate(p_d_unmarked = c_d_unmarked / t_d, p_d_marked = c_d_marked / t_d, p_d_wild = pmax(p_d_unmarked - 3*p_d_marked, 0)) |>
  inner_join(y = t_d, by = join_by(id_date, draw_index_posterior_predict, t_d, percent_q_d))


daily_counts <- 
  group_by(counts, id_date, trap_sample_type) |> 
  summarise(count_unmarked = sum(unmarked), count_marked = sum(marked)) |>
  ungroup()

p_d <- 
  group_by(p_d_draws, id_date, c_d_unmarked, c_d_marked, percent_q_d) |>
  summarise(
    t_d_med = median(t_d, na.rm = TRUE) |> round(3),
    t_d_L95 = quantile(t_d, probs = 0.025, na.rm = TRUE) |> round(3),
    t_d_U95 = quantile(t_d, probs = 0.975, na.rm = TRUE) |> round(3),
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
  geom_line(colour = "white") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  scale_x_continuous(
    breaks = date_labels$breaks, 
    minor_breaks = date_labels$minor_breaks, 
    labels = date_labels$labels, 
    name = NULL)
```

![](wild-passage-spring-outmigration-2025-2026_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
ggplot(p_d, aes(x = p_d_unmarked_med, y = p_d_marked_med, colour = factor(year))) +
  scale_x_continuous(transform = "log1p") +
  scale_y_continuous(transform = "log1p") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  geom_point(show.legend = FALSE)
```

![](wild-passage-spring-outmigration-2025-2026_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
ggplot(p_d, aes(x = p_d_unmarked_med, y = p_d_wild_med, colour = factor(year))) +
  scale_x_continuous(transform = "log1p") +
  scale_y_continuous(transform = "log1p") +
  facet_wrap(vars(year), ncol = 1, scales = "fixed") +
  geom_point(show.legend = FALSE)
```

![](wild-passage-spring-outmigration-2025-2026_files/figure-gfm/unnamed-chunk-5-2.png)<!-- -->

``` r
write_csv(p_d, "p_d.csv")
```
