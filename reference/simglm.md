# Single wrapper function

This function is most useful to pass to
[`replicate_simulation`](https://simglm.brandonlebeau.org/reference/replicate_simulation.md).
The function attempts to determine automatically which aspects to add to
the simulation/power generation based on the elements found in the
sim_args argument.

## Usage

``` r
simglm(sim_args)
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
