make_condes_prompt_override_data <- function(n = 90L) {
  target <- seq(-2.5, 2.5, length.out = n)
  i <- seq_len(n)

  data.frame(
    Score = target,
    Aligned = 1.8 * target + 0.12 * sin(i / 2),
    Opposed = -1.5 * target + 0.10 * cos(i / 3),
    Group = factor(ifelse(target < 0, "Lower", "Higher")),
    stringsAsFactors = TRUE
  )
}


test_that("CONDES default blocks preserve the existing prompt", {
  dat <- make_condes_prompt_override_data()
  base <- nail_condes(dat, num.var = 1, generate = FALSE)
  blocks <- attr(base, "condes_prompt_blocks", exact = TRUE)
  defaults <- nail_condes_default_blocks(
    interpretation_mode = "standard",
    target_label = "Score",
    source_target = "Score"
  )

  expect_identical(
    blocks[c("reading", "interpretation")],
    defaults
  )
  expect_identical(
    nail_prompt(base, print = FALSE),
    attr(base, "condes_prompt", exact = TRUE)
  )
})


test_that("CONDES reading overrides replace only reading", {
  dat <- make_condes_prompt_override_data()
  base <- nail_condes(dat, num.var = 1, generate = FALSE)
  custom <- nail_condes(
    dat,
    num.var = 1,
    prompt_overrides = list(reading = "CUSTOM READING"),
    generate = FALSE
  )
  base_blocks <- attr(base, "condes_prompt_blocks", exact = TRUE)
  custom_blocks <- attr(custom, "condes_prompt_blocks", exact = TRUE)

  expect_identical(custom_blocks$reading, "CUSTOM READING")
  expect_identical(custom_blocks[c(
    "context", "question", "interpretation", "evidence", "output"
  )], base_blocks[c(
    "context", "question", "interpretation", "evidence", "output"
  )])
  expect_identical(nail_evidence(custom), nail_evidence(base))
})


test_that("CONDES interpretation overrides are full replacements", {
  dat <- make_condes_prompt_override_data()
  base <- nail_condes(dat, num.var = 1, generate = FALSE)
  custom <- nail_condes(
    dat,
    num.var = 1,
    prompt_overrides = list(interpretation = "CUSTOM INTERPRETATION"),
    generate = FALSE
  )
  base_blocks <- attr(base, "condes_prompt_blocks", exact = TRUE)
  custom_blocks <- attr(custom, "condes_prompt_blocks", exact = TRUE)

  expect_identical(custom_blocks$interpretation, "CUSTOM INTERPRETATION")
  expect_false(grepl("Target Identity", custom_blocks$interpretation, fixed = TRUE))
  expect_identical(custom_blocks[c(
    "context", "reading", "question", "evidence", "output"
  )], base_blocks[c(
    "context", "reading", "question", "evidence", "output"
  )])
})


test_that("CONDES defaults can be explicitly extended with paste", {
  dat <- make_condes_prompt_override_data()
  defaults <- nail_condes_default_blocks(
    interpretation_mode = "latent",
    target_label = "Score",
    source_target = "Score"
  )
  extra <- "ADDITIONAL USER INSTRUCTION"
  custom <- nail_condes(
    dat,
    num.var = 1,
    interpretation_mode = "latent",
    prompt_overrides = list(
      interpretation = paste(defaults$interpretation, extra, sep = "\n\n")
    ),
    generate = FALSE
  )

  interpretation <- attr(custom, "condes_prompt_blocks", exact = TRUE)$interpretation
  expect_match(interpretation, defaults$interpretation, fixed = TRUE)
  expect_match(interpretation, extra, fixed = TRUE)
})


test_that("CONDES overrides preserve evidence in standard and latent modes", {
  dat <- make_condes_prompt_override_data()
  for (mode in c("standard", "latent")) {
    base <- nail_condes(
      dat,
      1,
      interpretation_mode = mode,
      target_label = "Displayed score",
      target_concept = "athletic achievement",
      generate = FALSE
    )
    custom <- nail_condes(
      dat,
      1,
      interpretation_mode = mode,
      target_label = "Displayed score",
      target_concept = "athletic achievement",
      prompt_overrides = list(
        reading = "CUSTOM READING",
        interpretation = "CUSTOM INTERPRETATION"
      ),
      generate = FALSE
    )

    expect_identical(
      attr(custom, "continuous_profile", exact = TRUE),
      attr(base, "continuous_profile", exact = TRUE)
    )
    expect_identical(
      attr(custom, "interpretation_evidence", exact = TRUE),
      attr(base, "interpretation_evidence", exact = TRUE)
    )
    expect_identical(
      attr(custom, "semantic_facing_evidence", exact = TRUE),
      attr(base, "semantic_facing_evidence", exact = TRUE)
    )
  }
})


test_that("CONDES prompt overrides are validated explicitly", {
  dat <- make_condes_prompt_override_data()
  call <- function(overrides) {
    nail_condes(
      dat,
      num.var = 1,
      prompt_overrides = overrides,
      generate = FALSE
    )
  }

  expect_error(call("not a list"), "named list")
  expect_error(call(list(context = "x")), "Allowed blocks")
  expect_error(call(list(question = "x")), "Allowed blocks")
  expect_error(call(list(evidence = "x")), "Allowed blocks")
  expect_error(call(list(output = "x")), "Allowed blocks")
  expect_error(call(list(unknown = "x")), "Allowed blocks")
  expect_error(call(list(reading = c("x", "y"))), "one non-empty")
  expect_error(call(list(reading = NA_character_)), "one non-empty")
  expect_error(call(list(reading = "   ")), "one non-empty")
  expect_error(
    call(list(reading = "x", reading = "y")),
    "duplicated"
  )
  expect_error(call(list()), "named list")
})


test_that("CONDES generated output stores the overridden prompt", {
  dat <- make_condes_prompt_override_data()
  testthat::local_mocked_bindings(
    .call_llm_base = function(provider, model, prompt, output, llm_api_options) {
      data.frame(response = "MOCK RESPONSE", stringsAsFactors = FALSE)
    },
    .package = "NaileR"
  )

  result <- nail_condes(
    dat,
    num.var = 1,
    prompt_overrides = list(reading = "GENERATED CUSTOM READING"),
    generate = TRUE
  )

  expect_identical(
    nail_prompt(result, print = FALSE),
    attr(result, "condes_prompt", exact = TRUE)
  )
  expect_match(nail_prompt(result, print = FALSE), "GENERATED CUSTOM READING", fixed = TRUE)
  expect_identical(nail_response(result, print = FALSE), "MOCK RESPONSE")
})
