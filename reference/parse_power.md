# Parse power specifications

Parse power specifications

## Usage

``` r
parse_power(sim_args, samp_size)
```

## Arguments

- sim_args:

  A named list with special model formula syntax. See details and
  examples for more information. The named list may contain the
  following:

  - fixed: This is the fixed portion of the model (i.e. covariates)

  - random: This is the random portion of the model (i.e. random
    effects)

  - error: This is the error (i.e. residual term).

- samp_size:

  The sample size pulled from the simulation arguments or the power
  model results when vary_arguments is used.
