#
# population calls
#
test_that("non-positive population time triggers an error", {
  expect_error(population("pop", time = -42, N = 100), "Split time must be a non-negative number")
  expect_s3_class(population("pop", time = 42, N = 100), "slendr_pop")
})

test_that("non-integer population split time is rounded", {
  pop <- population("pop", time = 41.6, N = 100)
  expect_true(attr(pop, "history")[[1]]$time %% 1 == 0)
  expect_true(attr(pop, "history")[[1]]$time == 42)
})

test_that("non-positive population size triggers an error", {
  expect_error(population("pop", time = 42, N = -100), "Population size must be a non-negative number")
  expect_s3_class(population("pop", time = 42, N = 100), "slendr_pop")
})

test_that("non-integer population split time is rounded", {
  pop <- population("pop", time = 42, N = 100.9)
  expect_true(attr(pop, "history")[[1]]$N %% 1 == 0)
  expect_true(attr(pop, "history")[[1]]$N == 101)
})

skip_on_cran()

test_that("parent cannot be scheduled for removal before a daughter splits (forward)", {
  error_msg <- "Parent population will be removed"

  parent <- population("parent", time = 1, N = 1, remove = 50)
  expect_error(population("daughter", time = 100, N = 1, parent = parent), error_msg)
  expect_error(population("daughter", time = 50, N = 1, parent = parent), error_msg)
  expect_s3_class(population("daughter", time = 30, N = 1, parent = parent), "slendr_pop")

  parent <- population("parent", time = 100, N = 1, remove = 150)
  expect_error(population("daughter", time = 200, N = 1, parent = parent), error_msg)
  expect_error(population("daughter", time = 150, N = 1, parent = parent), error_msg)
  expect_s3_class(daughter <- population("daughter", time = 120, N = 1, parent = parent), "slendr_pop")

  model <- compile_model(list(parent, daughter), simulation_length = 300, generation_time = 10)

  # successful model definition in slendr is one thing, but let's make sure the
  # simulation themselves really run
  skip_if(!check_dependencies(python = TRUE))
  expect_s3_class(msprime(model, sequence_length = 1, recombination_rate = 0), "slendr_ts")
  expect_s3_class(slim(model, sequence_length = 1, recombination_rate = 0), "slendr_ts")
})

test_that("parent cannot be scheduled for removal before a daughter splits (backward)", {
  error_msg <- "Parent population will be removed"

  parent <- population("parent", time = 1000, N = 1, remove = 500)
  expect_error(population("daughter", time = 100, N = 1, parent = parent), error_msg)
  expect_error(population("daughter", time = 500, N = 1, parent = parent), error_msg)
  expect_s3_class(daughter <- population("daughter", time = 800, N = 1, parent = parent), "slendr_pop")

  model <- compile_model(list(parent, daughter), generation_time = 10)

  # successful model definition in slendr is one thing, but let's make sure the
  # simulation themselves really run
  skip_if(!check_dependencies(python = TRUE))
  expect_s3_class(msprime(model, sequence_length = 1, recombination_rate = 0), "slendr_ts")
  expect_s3_class(slim(model, sequence_length = 1, recombination_rate = 0), "slendr_ts")
})

#
# population resizes (step)
#

test_that("non-integer population size is rounded (step resize)", {
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000.9, time = 100)
  expect_true(attr(pop, "history")[[2]]$N %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$N == 1001)
})

test_that("non-integer population resize time is rounded (step resize)", {
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000, time = 100.9)
  expect_true(attr(pop, "history")[[2]]$tresize %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$tresize == 101)
})

#
# population resizes (exponential)
#

test_that("non-integer population size is rounded (exponential resize)", {
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000.9, time = 100, end = 400)
  expect_true(attr(pop, "history")[[2]]$N %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$N == 1001)
})

test_that("non-integer population resize time is rounded (exponential resize)", {
  # start time non-integer
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000, time = 100.9, end = 400)
  expect_true(attr(pop, "history")[[2]]$tresize %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$tresize == 101)

  # end time non-integer
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000, time = 100, end = 400.9)
  expect_true(attr(pop, "history")[[2]]$tend %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$tend == 401)

  # start and end time non-integer
  pop <- population("pop", time = 42, N = 100) %>%
    resize(N = 1000, time = 100.9, end = 400.9)
  expect_true(attr(pop, "history")[[2]]$tresize %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$tresize == 101)
  expect_true(attr(pop, "history")[[2]]$tend %% 1 == 0)
  expect_true(attr(pop, "history")[[2]]$tend == 401)
})

test_that("only strings fitting the requirements of valid Python identifiers can be names", {
  error_msg <- "A population name must be a character scalar value which must also be"

  valid_names <- list(
    "valid_identifier",
    "ValidIdentifier",
    "_another_valid1",
    "identifierWithÜmlaut",
    "αλφαβητικός",
    "متغير_عربي",
    "변수_한글"
  )

  invalid_names <- list(
    "1invalid_identifier",
    "identifier-with-hyphen",
    "αλφα-βητικός",
    "3متغير_عربي",
    "123변수_한글",
    c("qwe", "asd")
  )

  for (n in invalid_names) {
    expect_error(population(n, time = 1000, N = 100), error_msg)
  }

  skip_if(!check_dependencies(python = TRUE))
  init_env()

  # msprime passes
  for (n in valid_names) {
    expect_s3_class(pop <- population(n, time = 1000, N = 100), "slendr_pop")
    model <- compile_model(pop, generation_time = 100, direction = "backward", serialize = FALSE)
    expect_s3_class(msprime(model, sequence_length = 1000, recombination_rate = 0), "slendr_ts")
  }

  # slim passes
  for (n in valid_names) {
    expect_s3_class(pop <- population(n, time = 1000, N = 100), "slendr_pop")
    model <- compile_model(pop, generation_time = 100, direction = "backward")
    expect_s3_class(slim(model, sequence_length = 1000, recombination_rate = 0), "slendr_ts")
  }
})

test_that("plot_model catches incorrect order specification", {
  popA <- population("popA", time = 1, N = 1)
  popB <- population("popB", time = 2, N = 1, parent = popA)
  popC <- population("popC", time = 3, N = 1, parent = popB)
  popD <- population("popD", time = 4, N = 1, parent = popC)

  model <- compile_model(
    populations = list(popA, popB, popC, popD),
    generation_time = 1, simulation_length = 10000,
    direction = "forward"
  )

  p <- plot_model(model)
  expect_s3_class(p, "ggplot")
  expect_error(p <- plot_model(model, order = c("popA"),
               "If order is given manually, all population names must be specified"))
  expect_error(p <- plot_model(model, order = c("popA", "popC", "popD", "popB"),
               "If order is given manually, all population names must be specified"))
})

test_that("plot_model preserves consistent colors between complete and truncated models", {
  get_plot_colors <- function(p) {
    built <- ggplot2::ggplot_build(p)
    labels_df <- built$data[[length(built$data)]]
    label_fills <- stats::setNames(labels_df$fill, labels_df$label)

    split_idx <- which(vapply(built$data, function(d) all(c("colour", "xend") %in% names(d)), logical(1)))
    split_colours <- if (length(split_idx)) {
      stats::setNames(built$data[[split_idx[1]]]$colour, as.character(p$layers[[split_idx[1]]]$data$pop))
    } else {
      character(0)
    }

    list(label_fills = label_fills, split_colours = split_colours)
  }

  # forward model
  popA_fwd <- population("popA", time = 1, N = 100)
  popB_fwd <- population("popB", time = 100, N = 100, parent = popA_fwd)
  popC_fwd <- population("popC", time = 200, N = 100, parent = popB_fwd)
  popD_fwd <- population("popD", time = 300, N = 100, parent = popC_fwd)

  full_fwd <- compile_model(
    list(popA_fwd, popB_fwd, popC_fwd, popD_fwd),
    generation_time = 1, simulation_length = 500, direction = "forward", serialize = FALSE
  )
  trunc_fwd <- compile_model(
    list(popA_fwd, popB_fwd, popC_fwd, popD_fwd),
    generation_time = 1, simulation_length = 150, direction = "forward", serialize = FALSE
  )

  colors_full_fwd <- get_plot_colors(plot_model(full_fwd))
  colors_trunc_fwd <- get_plot_colors(plot_model(trunc_fwd))

  expect_identical(
    colors_trunc_fwd$label_fills[c("popA", "popB")],
    colors_full_fwd$label_fills[c("popA", "popB")]
  )
  expect_identical(colors_trunc_fwd$split_colours["popB"], colors_full_fwd$split_colours["popB"])

  # backward model
  popA_bwd <- population("popA", time = 1000, N = 100)
  popB_bwd <- population("popB", time = 800, N = 100, parent = popA_bwd)
  popC_bwd <- population("popC", time = 500, N = 100, parent = popB_bwd)
  popD_bwd <- population("popD", time = 200, N = 100, parent = popC_bwd)

  full_bwd <- compile_model(
    list(popA_bwd, popB_bwd, popC_bwd, popD_bwd),
    generation_time = 1, direction = "backward", serialize = FALSE
  )
  trunc_bwd <- compile_model(
    list(popA_bwd, popB_bwd, popC_bwd, popD_bwd),
    generation_time = 1, simulation_length = 400, direction = "backward", serialize = FALSE
  )

  colors_full_bwd <- get_plot_colors(plot_model(full_bwd))
  colors_trunc_bwd <- get_plot_colors(plot_model(trunc_bwd))

  expect_identical(
    colors_trunc_bwd$label_fills[c("popA", "popB")],
    colors_full_bwd$label_fills[c("popA", "popB")]
  )
  expect_identical(colors_trunc_bwd$split_colours["popB"], colors_full_bwd$split_colours["popB"])
})
