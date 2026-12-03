# Propensity Simulation for \`simglm\`

## Simulate Propensity Scores

``` r

sim_arguments <- list(
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, 0.15),
        outcome_type = 'binary'
    )
)

prop_data <- simulate_propensity(sim_arguments)

# prop_data |> ggformula::gf_density(~ ses, fill = ~factor(trt))
# prop_data |> ggformula::gf_density(~ age, fill = ~factor(trt))
```

## Include Propensity scores into broader process

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
    simulate_error(sim_args = sim_arguments) |>
    generate_response(sim_arguments) |>
    head()
```

    ##   X.Intercept. motivation trt age        ses level1_id       error
    ## 1            1 -20.226141   1   3  2.9547752         1  0.75002653
    ## 2            1  -7.490680   1  -3 -3.5282037         2  0.11824967
    ## 3            1 -16.125840   1   6  4.9334420         3 -1.18804707
    ## 4            1   3.781437   1   5  0.1617952         4  7.81504411
    ## 5            1  26.181661   1  -7 -2.4802179         5 -0.08809338
    ## 6            1  -2.642435   0  -7  8.3662453         6  1.71290162
    ##   fixed_outcome random_effects achievement
    ## 1      44.14824              0    44.89826
    ## 2      47.02168              0    47.13993
    ## 3      46.58302              0    45.39498
    ## 4      53.25302              0    61.06807
    ## 5      60.35261              0    60.26452
    ## 6      50.33459              0    52.04749

## Model fitting with propensity scores

This is a two-step process, estimate propensity scores, then estimate
final model.

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    model_fit = list(formula = achievement ~ 1 + motivation + trt + age + ses,
                   model_function = 'lm'),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'covariate'
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
  simulate_error(sim_args = sim_arguments) |>
  generate_response(sim_arguments)|> 
  fit_propensity(sim_arguments) |>
  model_fit(sim_arguments) |>
  extract_coefficients()
```

    ## # A tibble: 6 × 5
    ##   term        estimate std.error statistic   p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>     <dbl>
    ## 1 (Intercept)   49.9     0.206      242.    0       
    ## 2 motivation     0.404   0.00523     77.4   0       
    ## 3 trt            1.04    0.264        3.94  8.85e- 5
    ## 4 age            0.109   0.0254       4.29  1.93e- 5
    ## 5 ses            0.238   0.0237      10.1   1.05e-22
    ## 6 propensity    NA      NA           NA    NA    

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'ipw'
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
  simulate_error(sim_args = sim_arguments) |>
  generate_response(sim_arguments)|> 
  fit_propensity(sim_arguments) |>
  model_fit(sim_arguments) |>
  extract_coefficients()
```

    ## # A tibble: 5 × 5
    ##   term        estimate std.error statistic  p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>    <dbl>
    ## 1 (Intercept)   49.8     0.204      245.   0       
    ## 2 motivation     0.396   0.00498     79.5  0       
    ## 3 trt            1.49    0.260        5.74 1.24e- 8
    ## 4 age            0.109   0.0239       4.55 6.11e- 6
    ## 5 ses            0.245   0.0226      10.8  7.57e-26

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'sbw'
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
  simulate_error(sim_args = sim_arguments) |>
  generate_response(sim_arguments)|> 
  fit_propensity(sim_arguments) |>
  model_fit(sim_arguments) |>
  extract_coefficients()
```

    ## # A tibble: 5 × 5
    ##   term        estimate std.error statistic  p.value
    ##   <chr>          <dbl>     <dbl>     <dbl>    <dbl>
    ## 1 (Intercept)   49.8     0.207      241.   0       
    ## 2 motivation     0.396   0.00509     77.9  0       
    ## 3 trt            1.25    0.262        4.77 2.08e- 6
    ## 4 age            0.106   0.0239       4.44 1.00e- 5
    ## 5 ses            0.244   0.0237      10.3  1.24e-23

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    model_fit = list(formula = achievement ~ 1 + motivation + trt + age + ses,
                   model_function = 'lm'),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'covariate'
    ),
    replications = 20,
    extract_coefficients = TRUE
)
replicate_simulation(sim_arguments) |>
  compute_statistics(sim_arguments, alternative_power = FALSE, 
                     type_1_error = FALSE)
```

    ## # A tibble: 6 × 7
    ##   term   avg_estimate power param_estimate_sd avg_standard_error precision_ratio
    ##   <chr>         <dbl> <dbl>             <dbl>              <dbl>           <dbl>
    ## 1 (Inte…      50.0        1           0.150              0.204             0.736
    ## 2 age          0.0967     1           0.0242             0.0243            0.993
    ## 3 motiv…       0.400      1           0.00518            0.00502           1.03 
    ## 4 prope…      NA         NA          NA                 NA                NA    
    ## 5 ses          0.255      1           0.0246             0.0229            1.08 
    ## 6 trt          1.28       1           0.187              0.258             0.727
    ## # ℹ 1 more variable: replications <dbl>

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    model_fit = list(formula = achievement ~ 1 + motivation + trt + age + ses,
                   model_function = 'lm'),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'ipw',
        model_function = stats::glm,
    propensity_model_args = list(
      family = binomial()
    )
    ),
    replications = 500,
    extract_coefficients = TRUE
)
replicate_simulation(sim_arguments) |>
  compute_statistics(sim_arguments, alternative_power = FALSE, 
                     type_1_error = FALSE)
```

    ## # A tibble: 5 × 7
    ##   term   avg_estimate power param_estimate_sd avg_standard_error precision_ratio
    ##   <chr>         <dbl> <dbl>             <dbl>              <dbl>           <dbl>
    ## 1 (Inte…       50.0   1               0.307              0.216              1.42
    ## 2 age           0.101 0.906           0.0420             0.0252             1.66
    ## 3 motiv…        0.400 1               0.00975            0.00502            1.94
    ## 4 ses           0.245 0.996           0.0544             0.0205             2.65
    ## 5 trt           1.17  0.962           0.374              0.263              1.42
    ## # ℹ 1 more variable: replications <dbl>

``` r

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses,
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = 1000,
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    propensity = list(
        formula = trt ~ 1 + age + ses,
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5)),
        sample_size = 1000,
        error = list(variance = 5),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    ),
    model_fit = list(formula = achievement ~ 1 + motivation + trt + age + ses,
                   model_function = 'lm'),
    propensity_model = list(
        formula = trt ~ 1 + age + ses,
        propensity_type = 'sbw',
        model_function = stats::glm,
    propensity_model_args = list(
      family = binomial()
    )
    ),
    replications = 500,
    extract_coefficients = TRUE
)
replicate_simulation(sim_arguments) |>
  compute_statistics(sim_arguments, alternative_power = FALSE, 
                     type_1_error = FALSE)
```

    ## # A tibble: 5 × 7
    ##   term   avg_estimate power param_estimate_sd avg_standard_error precision_ratio
    ##   <chr>         <dbl> <dbl>             <dbl>              <dbl>           <dbl>
    ## 1 (Inte…       50.0   1               0.301              0.216              1.39
    ## 2 age           0.100 0.894           0.0401             0.0252             1.59
    ## 3 motiv…        0.400 1               0.00927            0.00502            1.85
    ## 4 ses           0.250 1               0.0524             0.0205             2.55
    ## 5 trt           1.19  0.964           0.381              0.262              1.45
    ## # ℹ 1 more variable: replications <dbl>

## Multilevel Propensity Scores

``` r

level1_samp <- sample(15:25, size = 50, replace = TRUE)

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses + (1 | classroom),
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = list(level1 = level1_samp, level2 = 50),
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    randomeffect = list(int_classroom = list(variance = 5, var_level = 2)),
    propensity = list(
        formula = trt ~ 1 + age + ses + (1 | classroom),
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5, 
                         var_level = 2)),
        sample_size = list(level1 = level1_samp, level2 = 50),
        error = list(variance = 5),
        randomeffect = list(int_classroom = list(variance = 5, var_level = 2)),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary'
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
    simulate_error(sim_args = sim_arguments) |>
    simulate_randomeffect(sim_args = sim_arguments) |>
    generate_response(sim_arguments) |>
    head()
```

    ##   X.Intercept. motivation trt age       ses level1_id classroom      error
    ## 1            1  26.295336   1   0 -1.396482         1         1  4.6338946
    ## 2            1   5.199130   1  -5 -1.396482         2         1 -5.1661146
    ## 3            1  -9.730616   1   2 -1.396482         3         1 -0.3411978
    ## 4            1  -4.707517   1  -4 -1.396482         4         1  0.6322827
    ## 5            1 -29.376829   1   1 -1.396482         5         1 -7.5022439
    ## 6            1  11.712622   1   4 -1.396482         6         1 -2.0222810
    ##   int_classroom fixed_outcome random_effects achievement
    ## 1      2.546474      61.36901       2.546474    68.54938
    ## 2      2.546474      52.43053       2.546474    49.81089
    ## 3      2.546474      47.15863       2.546474    49.36391
    ## 4      2.546474      48.56787       2.546474    51.74663
    ## 5      2.546474      39.20015       2.546474    34.24438
    ## 6      2.546474      55.93593       2.546474    56.46012

### Multilevel propensity scores - level 2 treatment

``` r

level1_samp <- sample(15:25, size = 50, replace = TRUE)

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses + (1 | classroom),
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = list(level1 = level1_samp, level2 = 50),
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    randomeffect = list(int_classroom = list(variance = 5, var_level = 2)),
    propensity = list(
        formula = trt ~ 1 + age + ses + (1 | classroom),
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5, 
                         var_level = 2)),
        sample_size = list(level1 = level1_samp, level2 = 50),
        error = list(variance = 5),
        randomeffect = list(int_classroom = list(variance = 5, var_level = 2)),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary',
        outcome_level = 2
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
    simulate_error(sim_args = sim_arguments) |>
    simulate_randomeffect(sim_args = sim_arguments) |>
    generate_response(sim_arguments) |>
    head()
```

    ##   X.Intercept. motivation trt age      ses level1_id classroom     error
    ## 1            1 -24.345155   1  -7 1.546126         1         1 0.6432024
    ## 2            1 -20.675756   1   3 1.546126         2         1 1.3000270
    ## 3            1  -9.605766   1  -5 1.546126         3         1 3.4408183
    ## 4            1  38.176706   1   7 1.546126         4         1 1.3053150
    ## 5            1  31.784995   1   2 1.546126         5         1 2.8373195
    ## 6            1  12.235503   1   2 1.546126         6         1 1.5255148
    ##   int_classroom fixed_outcome random_effects achievement
    ## 1    -0.7666704      41.14847     -0.7666704    41.02500
    ## 2    -0.7666704      43.61623     -0.7666704    44.14959
    ## 3    -0.7666704      47.24423     -0.7666704    49.91837
    ## 4    -0.7666704      67.55721     -0.7666704    68.09586
    ## 5    -0.7666704      64.50053     -0.7666704    66.57118
    ## 6    -0.7666704      56.68073     -0.7666704    57.43958

``` r

level1_samp <- sample(15:25, size = 150, replace = TRUE)

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses + (1 | classroom) + (1 | district),
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = list(level1 = level1_samp, level2 = 10, level3 = 15),
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    randomeffect = list(int_classroom = list(variance = 5, var_level = 2),
    int_district = list(variance = 2, var_level = 3)),
    propensity = list(
        formula = trt ~ 1 + age + ses + (1 | classroom) + (1 | district),
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5, 
                         var_level = 2)),
        sample_size =  list(level1 = level1_samp, level2 = 10, level3 = 15),
        error = list(variance = 5),
        randomeffect = list(int_classroom = list(variance = 5, var_level = 2),
        int_district = list(variance = 2, var_level = 3)),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary',
        outcome_level = 2
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
    simulate_error(sim_args = sim_arguments) |>
    simulate_randomeffect(sim_args = sim_arguments) |>
    generate_response(sim_arguments) |>
    head()
```

    ## New names:
    ## New names:
    ## • `X.Intercept.` -> `X.Intercept....1`
    ## • `X.Intercept.` -> `X.Intercept....2`

    ##   X.Intercept. motivation trt age       ses level1_id classroom district
    ## 1            1   8.070748   1   7 0.8391656         1         1        1
    ## 2            1   6.046918   1  -4 0.8391656         2         1        1
    ## 3            1 -20.014367   1  -5 0.8391656         3         1        1
    ## 4            1  36.374813   1   7 0.8391656         4         1        1
    ## 5            1   8.172997   1   4 0.8391656         5         1        1
    ## 6            1   1.566456   1  -1 0.8391656         6         1        1
    ##         error int_classroom int_district fixed_outcome random_effects
    ## 1 -1.54003401      -3.44658    -0.302994      55.33809      -3.749574
    ## 2  0.04308454      -3.44658    -0.302994      53.42856      -3.749574
    ## 3  1.85872665      -3.44658    -0.302994      42.90404      -3.749574
    ## 4  0.16503684      -3.44658    -0.302994      66.65972      -3.749574
    ## 5  3.30637187      -3.44658    -0.302994      55.07899      -3.749574
    ## 6  1.93967363      -3.44658    -0.302994      51.93637      -3.749574
    ##   achievement
    ## 1    50.04848
    ## 2    49.72207
    ## 3    41.01320
    ## 4    63.07518
    ## 5    54.63579
    ## 6    50.12647

``` r

level1_samp <- sample(15:25, size = 150, replace = TRUE)

sim_arguments <- list(
    formula = achievement ~ 1 + motivation + trt + age + ses + (1 | classroom) + (1 | district),
    fixed = list(
        motivation = list(var_type = 'continuous',
                           mean = 0, sd = 20)
    ),
    sample_size = list(level1 = level1_samp, level2 = 10, level3 = 15),
    error = list(variance = 10),
    reg_weights = c(50, 0.4, 1.2, 0.1, 0.25),
    randomeffect = list(int_classroom = list(variance = 5, var_level = 2),
    int_district = list(variance = 2, var_level = 3)),
    propensity = list(
        formula = trt ~ 1 + age + ses + (1 | classroom) + (1 | district),
        fixed = list(age = list(var_type = 'ordinal', 
                         levels = -7:7),
                     ses = list(var_type = 'continuous', 
                         mean = 0, sd = 5, 
                         var_level = 2)),
        sample_size =  list(level1 = level1_samp, level2 = 10, level3 = 15),
        error = list(variance = 5),
        randomeffect = list(int_classroom = list(variance = 5, var_level = 2),
        int_district = list(variance = 2, var_level = 3)),
        reg_weights = c(2, 0.3, -0.5),
        outcome_type = 'binary',
        outcome_level = 3
    )
)
simulate_fixed(data = NULL, sim_args = sim_arguments) |>
    simulate_error(sim_args = sim_arguments) |>
    simulate_randomeffect(sim_args = sim_arguments) |>
    generate_response(sim_arguments) |>
    head()
```

    ## New names:
    ## New names:
    ## • `X.Intercept.` -> `X.Intercept....1`
    ## • `X.Intercept.` -> `X.Intercept....2`

    ##   X.Intercept. motivation trt age      ses level1_id classroom district
    ## 1            1  18.724547   1   7 2.526554         1         1        1
    ## 2            1 -32.255535   1   0 2.526554         2         1        1
    ## 3            1  -2.968012   1  -3 2.526554         3         1        1
    ## 4            1  11.672648   1   5 2.526554         4         1        1
    ## 5            1  -5.053919   1  -3 2.526554         5         1        1
    ## 6            1  -4.736597   1   1 2.526554         6         1        1
    ##        error int_classroom int_district fixed_outcome random_effects
    ## 1  1.8873049    -0.8240614     0.877117      60.02146      0.0530556
    ## 2  1.5497998    -0.8240614     0.877117      38.92942      0.0530556
    ## 3 -0.5038167    -0.8240614     0.877117      50.34443      0.0530556
    ## 4 -0.1553542    -0.8240614     0.877117      57.00070      0.0530556
    ## 5 -3.1940874    -0.8240614     0.877117      49.51007      0.0530556
    ## 6 -4.5079058    -0.8240614     0.877117      50.03700      0.0530556
    ##   achievement
    ## 1    61.96182
    ## 2    40.53228
    ## 3    49.89367
    ## 4    56.89840
    ## 5    46.36904
    ## 6    45.58215
