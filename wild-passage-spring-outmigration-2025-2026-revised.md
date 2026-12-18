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
    ##      beta binomial      -9.3     5.5    0.95

``` r
#
te_mat <- posterior_epred(object = te_model_nb, newdata = mutate(counts, release_count = 1), re_formula = NULL, allow_new_levels = TRUE, sample_new_levels = "gaussian")

colnames(te_mat) <- counts$sample_date_sample_time_station_code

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
