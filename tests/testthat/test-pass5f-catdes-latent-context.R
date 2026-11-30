test_that("CATDES latent default context is provenance-neutral in joint mode", {
  data(iris)

  result <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    isolate.groups = FALSE,
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(result)

  expect_identical(names(blocks), "portfolio")
  expect_identical(
    blocks$portfolio$context,
    "The displayed groups are interpreted from their statistical profiles; their provenance is defined by the supplied data and analysis."
  )
  expect_false(grepl(
    "observations were grouped according to their similarities",
    nail_prompt(result, print = FALSE),
    fixed = TRUE
  ))
})


test_that("CATDES latent default context is provenance-neutral in isolated mode", {
  data(iris)

  result <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    isolate.groups = TRUE,
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(result)

  expect_identical(names(blocks), c("setosa", "versicolor", "virginica"))
  expect_true(all(vapply(
    blocks,
    function(unit) identical(
      unit$context,
      "The displayed groups are interpreted from their statistical profiles; their provenance is defined by the supplied data and analysis."
    ),
    logical(1)
  )))
  expect_false(any(grepl(
    "observations were grouped according to their similarities",
    unlist(nail_prompt(result, print = FALSE), use.names = FALSE),
    fixed = TRUE
  )))
})


test_that("CATDES latent custom introduction is preserved exactly", {
  data(iris)
  introduction <- "Custom provenance supplied by the analyst."

  result <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    introduction = introduction,
    isolate.groups = FALSE,
    generate = FALSE
  )

  expect_identical(
    nail_prompt_blocks(result)$portfolio$context,
    introduction
  )
  expect_match(nail_prompt(result, print = FALSE), introduction, fixed = TRUE)
})


test_that("CATDES standard prompt remains identical to the c780be6 reference", {
  data(iris)
  result <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "standard",
    isolate.groups = FALSE,
    generate = FALSE
  )

  prompt <- nail_prompt(result, print = FALSE)
  prompt_file <- tempfile(fileext = ".txt")
  writeLines(prompt, prompt_file, useBytes = TRUE)

  expect_identical(
    unname(tools::md5sum(prompt_file)),
    "c96349af05d6729cc28695f00b9e2334"
  )
  expect_identical(
    nail_prompt_blocks(result)$portfolio$context,
    "For this study, observations were described according to an explicit categorical variable."
  )
})


test_that("CATDES latent correction preserves statistical evidence and units", {
  data(iris)
  joint <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    isolate.groups = FALSE,
    generate = FALSE
  )
  local <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    isolate.groups = TRUE,
    generate = FALSE
  )

  expect_identical(names(nail_prompt_blocks(joint)), "portfolio")
  expect_identical(
    names(nail_prompt_blocks(local)),
    c("setosa", "versicolor", "virginica")
  )
  local_temp <- tempfile(fileext = ".rds")
  saveRDS(nail_evidence(joint), local_temp)
  expect_identical(
    unname(tools::md5sum(local_temp)),
    "0dee715e69b4919aed1192d70f4b13f5"
  )
})


test_that("CATDES prompt overrides remain independent from latent context", {
  data(iris)
  result <- nail_catdes(
    dataset = iris,
    num.var = 5,
    interpretation_mode = "latent",
    prompt_overrides = list(reading = "Override reading."),
    isolate.groups = FALSE,
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(result)$portfolio

  expect_identical(blocks$context,
                   "The displayed groups are interpreted from their statistical profiles; their provenance is defined by the supplied data and analysis.")
  expect_identical(blocks$reading, "Override reading.")
  expect_match(nail_prompt(result, print = FALSE), "Override reading.", fixed = TRUE)
})
