# Replicate Simulation

Replicate Simulation

## Usage

``` r
replicate_simulation(sim_args, return_list = FALSE, future.seed = TRUE, ...)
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

- return_list:

  TRUE/FALSE indicating whether a full list output should be returned.
  If TRUE, the nested list is returned. If FALSE, replications are
  combined with a replication id appended.

- future.seed:

  TRUE/FALSE or numeric. Default value is true, see
  [`future_replicate`](https://future.apply.futureverse.org/reference/future_lapply.html).

- ...:

  Currently not used.
