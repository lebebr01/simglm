context('factor simulation force equal')

test_that('treatment is randomized with equal counts within rooms each replicate', {
  sim_args <- list(
    formula = gain ~ diet + (1 | room),
    fixed = list(diet = list(
      var_type = 'factor',
      levels = c('Standard', 'High fibre'),
      force_equal = TRUE,
      balance_by = 'room'
    )),
    reg_weights = c(695, 45),
    randomeffect = list(room_shift = list(variance = 20^2, var_level = 2)),
    error = list(variance = 60^2, dist = 'rnorm'),
    sample_size = list(level1 = 4, level2 = 4),
    replications = 4
  )

  set.seed(1)
  simulations <- c(list(simglm(sim_args)), replicate_simulation(sim_args))
  for (sim in simulations) {
    expect_equal(as.vector(with(sim, table(room, diet))), rep(2L, 8))
    expect_identical(levels(sim$diet), sim_args$fixed$diet$levels)
    expect_equal(sim$diet_1, as.integer(sim$diet == 'High fibre'))
  }
  expect_gt(length(unique(lapply(simulations, function(sim) sim$diet))), 1L)

  set.seed(1)
  expect_identical(simglm(sim_args), simulations[[1L]])
})

test_that('blocked assignment counts pens with repeated observations once', {
  sim_args <- list(
    formula = gain ~ diet + (1 | pen) + (1 | room),
    fixed = list(diet = list(
      var_type = 'factor',
      levels = c('Standard', 'High fibre'),
      var_level = 2,
      force_equal = TRUE,
      balance_by = 'room'
    )),
    sample_size = list(level1 = c(2, 4, 2, 2, 4, 2), level2 = c(2, 4), level3 = 2)
  )

  set.seed(2)
  generated <- simulate_fixed(NULL, sim_args)
  ids <- generated[c('room', 'pen', 'level1_id')]
  ids$pen[ids$room == 2] <- ids$pen[ids$room == 2] - 2L
  ids <- ids[order(ids$level1_id, ids$pen, ids$room), ]
  supplied <- simulate_fixed(ids, sim_args)
  expect_identical(supplied[names(ids)], ids)

  for (sim in list(generated, supplied)) {
    pens <- unique(sim[c('room', 'pen', 'diet')])
    expect_equal(nrow(pens), 6L)
    expect_equal(as.vector(with(pens, table(room, diet))), c(1L, 2L, 1L, 2L))
  }

  sim_args$fixed$diet$var_level <- 1
  sim_args$fixed$diet$balance_by <- 'pen'
  by_pen <- simulate_fixed(ids, sim_args)
  counts <- with(by_pen, table(room, pen, diet))
  expect_equal(as.vector(counts[, , 'Standard']), as.vector(counts[, , 'High fibre']))
})

test_that('blocked balance rejects incompatible settings and block sizes', {
  sim_args <- list(
    formula = gain ~ diet + (1 | room),
    fixed = list(diet = list(
      var_type = 'factor',
      levels = c('Standard', 'High fibre'),
      force_equal = TRUE,
      balance_by = 'room'
    )),
    sample_size = list(level1 = c(4, 3), level2 = 2)
  )

  expect_error(simulate_fixed(NULL, sim_args), 'room = 2.*3 assignment units')

  sim_args$fixed$diet$var_level <- 2
  expect_error(simulate_fixed(NULL, sim_args), 'must be above the assignment level')

  sim_args$fixed$diet$var_level <- 1
  sim_args$fixed$diet$balance_by <- 'unknown'
  expect_error(simulate_fixed(NULL, sim_args), 'must name a nested grouping variable')

  sim_args$fixed$diet$balance_by <- 'room'
  sim_args$fixed$diet$force_equal <- FALSE
  expect_error(simulate_fixed(NULL, sim_args), 'requires a factor with `force_equal = TRUE`')
})

test_that('level1', {
  library(simglm)
  set.seed(321) 
  
  sim_arguments <- list(
    formula = y ~ 1 + trt,
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 'treatment'),
                            force_equal = TRUE)),
    sample_size = 10
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt,
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 'treatment'),
                            force_equal = TRUE)),
    sample_size = 15
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 2)

  sim_arguments <- list(
    formula = y ~ 1 + trt,
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment', 
                                       'treatment2', 
                                       'treatment3'),
                            force_equal = TRUE)),
    sample_size = 40
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  
  set.seed(1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt,
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment', 
                                       'treatment2', 
                                       'treatment3'),
                            force_equal = TRUE)),
    sample_size = 42
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 2)
})

test_that('level2', {
  set.seed(1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt + hospital + (1 | town),
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment'),
                            force_equal = TRUE),
                 hospital = list(var_type = 'factor', 
                                 levels = c('hosp1',
                                            'hosp2'),
                                 var_level = 2,
                                 force_equal = TRUE)),
    sample_size = list(level1 = 15, level2 = 10)
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  expect_equal(length(unique(table(data$hospital))), 1)
  
  set.seed(1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt + hospital + (1 | town),
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment'),
                            force_equal = TRUE),
                 hospital = list(var_type = 'factor', 
                                 levels = c('hosp1',
                                            'hosp2'),
                                 var_level = 2,
                                 force_equal = TRUE)),
    sample_size = list(level1 = 16, level2 = 11)
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  expect_equal(length(unique(table(data$hospital))), 2)
})

test_that('level3', {
  set.seed(1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt + hospital + country + (1 | town) + (1 | universe),
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment'),
                            force_equal = TRUE),
                 hospital = list(var_type = 'factor', 
                                 levels = c('hosp1',
                                            'hosp2'),
                                 var_level = 2,
                                 force_equal = TRUE),
                 country = list(var_type = 'factor', 
                                levels = c('country1', 
                                           'country2'),
                                var_level = 3,
                                force_equal = TRUE)),
    sample_size = list(level1 = 16, level2 = 11, 
                       level3 = 10)
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  expect_equal(length(unique(table(data$hospital))), 1)
  expect_equal(length(unique(table(data$country))), 1)
  
  set.seed(1)
  
  sim_arguments <- list(
    formula = y ~ 1 + trt + hospital + country + (1 | town) + (1 | universe),
    fixed = list(trt = list(var_type = 'factor', 
                            levels = c('control', 
                                       'treatment'),
                            force_equal = TRUE),
                 hospital = list(var_type = 'factor', 
                                 levels = c('hosp1',
                                            'hosp2'),
                                 var_level = 2,
                                 force_equal = TRUE),
                 country = list(var_type = 'factor', 
                                levels = c('country1', 
                                           'country2'),
                                var_level = 3,
                                force_equal = TRUE)),
    sample_size = list(level1 = 16, level2 = 11, 
                       level3 = 11)
  )
  
  data <- simulate_fixed(data = NULL, sim_arguments)
  
  expect_equal(length(unique(table(data$trt))), 1)
  expect_equal(length(unique(table(data$hospital))), 2)
  expect_equal(length(unique(table(data$country))), 2)
})
