make_textual_prompt_override_test_data <- function() {
  data.frame(
    group = factor(c("A", "A", "B", "B"), levels = c("A", "B")),
    text = c(
      "Local travel is practical when alternatives are available.",
      "I prefer trains for nearby journeys.",
      "Some distant trips remain difficult to replace.",
      "I try to reduce flights when time and cost allow it."
    ),
    stringsAsFactors = FALSE
  )
}


test_that("TEXTUAL exposes the prompt override argument and default accessor", {
  expect_true("prompt_overrides" %in% names(formals(nail_textual)))

  defaults <- nail_textual_default_blocks(
    prompt_style = "detailed",
    text_role = "responses"
  )

  expect_named(defaults, c("reading", "interpretation"))
  expect_true(all(vapply(defaults, is.character, logical(1))))
})


test_that("default TEXTUAL prompts and evidence remain identical", {
  dat <- make_textual_prompt_override_test_data()

  reference <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    sample.pct = 0.5,
    seed = 123,
    generate = FALSE
  )
  explicit_null <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    sample.pct = 0.5,
    seed = 123,
    prompt_overrides = NULL,
    generate = FALSE
  )

  expect_identical(nail_prompt(reference, print = FALSE),
                   nail_prompt(explicit_null, print = FALSE))
  expect_identical(nail_evidence(reference), nail_evidence(explicit_null))
  expect_identical(
    attr(reference, "textual_evidence", exact = TRUE),
    attr(explicit_null, "textual_evidence", exact = TRUE)
  )
  expect_identical(
    attr(reference, "interpretation_input", exact = TRUE),
    attr(explicit_null, "interpretation_input", exact = TRUE)
  )
})


test_that("local overrides replace only reading and interpretation", {
  dat <- make_textual_prompt_override_test_data()
  overrides <- list(
    reading = "Read the supplied responses as exact observations.",
    interpretation = "Synthesize recurring themes and preserve minority views."
  )

  reference <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    isolate.groups = TRUE,
    sample.pct = 1,
    seed = 123,
    generate = FALSE
  )
  customized <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    isolate.groups = TRUE,
    sample.pct = 1,
    seed = 123,
    prompt_overrides = overrides,
    generate = FALSE
  )

  reference_blocks <- nail_prompt_blocks(reference)
  customized_blocks <- nail_prompt_blocks(customized)

  expect_identical(names(customized_blocks), names(reference_blocks))
  for (group_name in names(reference_blocks)) {
    expect_identical(customized_blocks[[group_name]]$reading, overrides$reading)
    expect_identical(
      customized_blocks[[group_name]]$interpretation,
      overrides$interpretation
    )
    for (block_name in c("context", "question", "local_task", "evidence", "output")) {
      expect_identical(
        customized_blocks[[group_name]][[block_name]],
        reference_blocks[[group_name]][[block_name]],
        info = paste(group_name, block_name, sep = ":")
      )
    }
  }

  expect_identical(nail_evidence(reference), nail_evidence(customized))
  expect_identical(
    nail_prompt_blocks(customized, select = "interpretation"),
    stats::setNames(
      rep(list(overrides$interpretation), length(customized_blocks)),
      names(customized_blocks)
    )
  )
  expect_identical(
    attr(customized, "interpretation_input", exact = TRUE),
    attr(reference, "interpretation_input", exact = TRUE)
  )
  expect_false(identical(
    nail_prompt(reference, select = names(reference_blocks)[[1L]], print = FALSE),
    nail_prompt(customized, select = names(customized_blocks)[[1L]], print = FALSE)
  ))
})


test_that("joint overrides preserve the comparative task and evidence", {
  dat <- make_textual_prompt_override_test_data()

  reference <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    isolate.groups = FALSE,
    generate = FALSE
  )
  customized <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    isolate.groups = FALSE,
    prompt_overrides = list(
      reading = "Read all displayed responses literally.",
      interpretation = "Compare convergent themes and tensions across groups."
    ),
    generate = FALSE
  )

  reference_blocks <- nail_prompt_blocks(reference)$portfolio
  customized_blocks <- nail_prompt_blocks(customized)$portfolio

  expect_identical(customized_blocks$reading,
                   "Read all displayed responses literally.")
  expect_identical(customized_blocks$interpretation,
                   "Compare convergent themes and tensions across groups.")
  expect_identical(customized_blocks$joint_task, reference_blocks$joint_task)
  expect_identical(customized_blocks$evidence, reference_blocks$evidence)
  expect_identical(customized_blocks$context, reference_blocks$context)
  expect_identical(customized_blocks$question, reference_blocks$question)
  expect_identical(customized_blocks$output, reference_blocks$output)
  expect_identical(nail_evidence(reference), nail_evidence(customized))
  expect_identical(
    nail_prompt_blocks(customized, select = "interpretation")$portfolio,
    customized_blocks$interpretation
  )
})


test_that("TEXTUAL prompt overrides validate blocks, values, and default_blocks", {
  dat <- make_textual_prompt_override_test_data()
  call <- function(overrides, ...) {
    nail_textual(
      dat,
      num.var = 1,
      num.text = 2,
      prompt_overrides = overrides,
      generate = FALSE,
      ...
    )
  }

  expect_error(call(list()), "non-empty named list")
  expect_error(call(stats::setNames(list("x"), "")), "non-empty names")
  expect_error(call(list(reading = "x", interpretation = "y"),
                    default_blocks = "reading"),
               "disabled")
  expect_error(call(list(context = "x")), "Protected")
  expect_error(call(list(local_task = "x")), "Protected")
  expect_error(call(list(unknown = "x")), "Unknown")
  expect_error(call(list(reading = NULL)), "one non-empty")
  expect_error(call(list(reading = "")), "one non-empty")
  expect_error(call(list(reading = "   ")), "one non-empty")
  expect_error(call(list(reading = NA_character_)), "one non-empty")
  expect_error(call(list(reading = c("x", "y"))), "one non-empty")
  expect_error(call(list(reading = 1)), "one non-empty")
  expect_error(call(list(reading = "x", reading = "y")), "duplicated")
})


test_that("generated TEXTUAL results use the overridden prompt", {
  dat <- make_textual_prompt_override_test_data()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L

  testthat::local_mocked_bindings(
    .call_llm_base = function(provider, model, prompt, output, llm_api_options) {
      calls$n <- calls$n + 1L
      data.frame(
        model = model,
        response = "not a canonical structured response",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  result <- nail_textual(
    dat,
    num.var = 1,
    num.text = 2,
    isolate.groups = FALSE,
    prompt_overrides = list(
      interpretation = "Use the supplied responses to identify themes."
    ),
    model = "mock-model",
    generate = TRUE
  )

  expect_identical(calls$n, 1L)
  expect_identical(
    nail_prompt_blocks(result)$portfolio$interpretation,
    "Use the supplied responses to identify themes."
  )
  expect_identical(
    nail_prompt(result, print = FALSE),
    attr(result, "llm_io", exact = TRUE)$prompts$portfolio
  )
})


test_that("textual default blocks follow prompt_style and text_role", {
  detailed <- nail_textual_default_blocks(
    prompt_style = "detailed",
    text_role = "responses"
  )
  compact <- nail_textual_default_blocks(
    prompt_style = "compact",
    text_role = "verbatims"
  )

  expect_false(identical(detailed, compact))
  expect_match(compact$reading, "raw verbatims", fixed = TRUE)
  expect_identical(
    nail_textual_default_blocks(
      prompt_style = "detailed",
      text_role = "responses"
    ),
    detailed
  )
})
