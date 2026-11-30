.qda_prompt_override_test_data <- function() {
  design <- expand.grid(
    Product = factor(c("A", "B", "C"), levels = c("A", "B", "C")),
    Panelist = factor(seq_len(12))
  )

  p <- as.character(design$Product)
  p_num <- as.numeric(design$Product)
  j <- as.numeric(design$Panelist)

  design$Sweet <- c(A = 8, B = 5, C = 2)[p] + j * 0.01 +
    ((p_num * j) %% 5 - 2) * 0.06
  design$Bitter <- c(A = 2, B = 5, C = 8)[p] + j * 0.01 +
    ((p_num * (j + 2)) %% 7 - 3) * 0.05
  design$Creamy <- c(A = 8, B = 3, C = 5)[p] + j * 0.01 +
    (((p_num + 1) * j) %% 6 - 2.5) * 0.05
  design$Acidic <- c(A = 2, B = 7, C = 5)[p] + j * 0.01 +
    (((p_num + 2) * (j + 1)) %% 8 - 3.5) * 0.04

  design
}


.qda_prompt_override_test_args <- function(...) {
  c(
    list(
      dataset = .qda_prompt_override_test_data(),
      formul = "~ Product + Panelist",
      firstvar = 3,
      lastvar = 6
    ),
    list(...)
  )
}


test_that("QDA default block helper returns the exact guide blocks", {
  args <- .qda_prompt_override_test_args(
    proba = 0.05,
    sample.pct = 0.5,
    sample.method = "top",
    drop.negative = TRUE,
    prompt_style = "compact",
    product_knowledge = "unknown"
  )

  result <- do.call(nail_qda, c(args, list(generate = FALSE)))
  explicit_null <- do.call(
    nail_qda,
    c(args, list(generate = FALSE, prompt_overrides = NULL))
  )
  expected <- nail_qda_default_blocks(
    proba = 0.05,
    sample.pct = 0.5,
    sample.method = "top",
    drop.negative = TRUE,
    prompt_style = "compact",
    product_knowledge = "unknown"
  )

  expect_identical(
    attr(result, "qda_prompt_blocks", exact = TRUE)$portfolio[
      c("reading", "interpretation")
    ],
    expected
  )
  expect_named(expected, c("reading", "interpretation"))
  expect_identical(
    nail_prompt(result, print = FALSE),
    nail_prompt(explicit_null, print = FALSE)
  )
  expect_identical(nail_evidence(result), nail_evidence(explicit_null))
})


test_that("QDA prompt overrides replace complete blocks in joint and local modes", {
  overrides <- list(
    reading = "CUSTOM QDA READING BLOCK",
    interpretation = "CUSTOM QDA INTERPRETATION BLOCK"
  )

  joint <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(),
      list(
        prompt_overrides = overrides,
        isolate.groups = FALSE,
        generate = FALSE
      )
    )
  )
  local <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(),
      list(
        prompt_overrides = overrides,
        isolate.groups = TRUE,
        generate = FALSE
      )
    )
  )

  joint_blocks <- attr(joint, "qda_prompt_blocks", exact = TRUE)$portfolio
  local_blocks <- attr(local, "qda_prompt_blocks", exact = TRUE)$A

  expect_identical(joint_blocks$reading, overrides$reading)
  expect_identical(joint_blocks$interpretation, overrides$interpretation)
  expect_identical(local_blocks$reading, overrides$reading)
  expect_identical(local_blocks$interpretation, overrides$interpretation)
  expect_named(
    joint_blocks,
    c(
      "context", "reading", "question", "interpretation",
      "local_task", "evidence", "reusable", "output"
    )
  )
  expect_false(
    grepl(
      "The R-derived facts below come from",
      nail_prompt(joint, print = FALSE),
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "Build an overall sensory interpretation",
      nail_prompt(joint, print = FALSE),
      fixed = TRUE
    )
  )
  expect_true(
    grepl(overrides$reading, nail_prompt(joint, print = FALSE), fixed = TRUE)
  )
  expect_true(
    grepl(
      overrides$interpretation,
      nail_prompt(joint, print = FALSE),
      fixed = TRUE
    )
  )
  expect_true(
    grepl(
      overrides$reading,
      nail_prompt(local, select = "A", print = FALSE),
      fixed = TRUE
    )
  )
})


test_that("QDA overrides leave other blocks, identifiers, and evidence unchanged", {
  args <- .qda_prompt_override_test_args(isolate.groups = FALSE)
  base <- do.call(nail_qda, c(args, list(generate = FALSE)))
  reading <- do.call(
    nail_qda,
    c(
      args,
      list(
        prompt_overrides = list(reading = "READING ONLY"),
        generate = FALSE
      )
    )
  )
  interpretation <- do.call(
    nail_qda,
    c(
      args,
      list(
        prompt_overrides = list(interpretation = "INTERPRETATION ONLY"),
        generate = FALSE
      )
    )
  )
  both <- do.call(
    nail_qda,
    c(
      args,
      list(
        prompt_overrides = list(
          reading = "READING BOTH",
          interpretation = "INTERPRETATION BOTH"
        ),
        generate = FALSE
      )
    )
  )

  base_blocks <- attr(base, "qda_prompt_blocks", exact = TRUE)$portfolio
  for (candidate in list(reading, interpretation, both)) {
    candidate_blocks <- attr(candidate, "qda_prompt_blocks", exact = TRUE)$portfolio
    expect_identical(
      candidate_blocks[c("context", "question", "local_task", "evidence", "reusable", "output")],
      base_blocks[c("context", "question", "local_task", "evidence", "reusable", "output")]
    )
    expect_identical(nail_evidence(candidate), nail_evidence(base))
    expect_identical(
      attr(candidate, "product_profiles", exact = TRUE),
      attr(base, "product_profiles", exact = TRUE)
    )
    expect_identical(
      names(attr(candidate, "product_profiles", exact = TRUE)$products),
      c("A", "B", "C")
    )
  }

  expect_identical(
    attr(reading, "qda_prompt_blocks", exact = TRUE)$portfolio$interpretation,
    base_blocks$interpretation
  )
  expect_identical(
    attr(interpretation, "qda_prompt_blocks", exact = TRUE)$portfolio$reading,
    base_blocks$reading
  )
  expect_identical(
    attr(both, "qda_prompt_blocks", exact = TRUE)$portfolio$reading,
    "READING BOTH"
  )
  expect_identical(
    attr(both, "qda_prompt_blocks", exact = TRUE)$portfolio$interpretation,
    "INTERPRETATION BOTH"
  )
})


test_that("QDA overrides work with known and unknown product knowledge", {
  known <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(
        product_knowledge = "known",
        isolate.groups = TRUE
      ),
      list(
        prompt_overrides = list(interpretation = "KNOWN OVERRIDE"),
        generate = FALSE
      )
    )
  )
  unknown <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(
        product_knowledge = "unknown",
        isolate.groups = TRUE
      ),
      list(
        prompt_overrides = list(interpretation = "UNKNOWN OVERRIDE"),
        generate = FALSE
      )
    )
  )

  expect_identical(
    attr(known, "qda_prompt_blocks", exact = TRUE)$A$interpretation,
    "KNOWN OVERRIDE"
  )
  expect_identical(
    attr(unknown, "qda_prompt_blocks", exact = TRUE)$A$interpretation,
    "UNKNOWN OVERRIDE"
  )
  expect_match(
    attr(known, "qda_prompt_blocks", exact = TRUE)$A$local_task,
    "product",
    fixed = TRUE
  )
  expect_match(
    attr(unknown, "qda_prompt_blocks", exact = TRUE)$A$local_task,
    "stimulus",
    fixed = TRUE
  )
  expect_identical(nail_evidence(known), nail_evidence(unknown))
})


test_that("QDA new-signature positional calls agree with named calls", {
  dat <- .qda_prompt_override_test_data()
  target_positional <- nail_qda(
    dat,
    "~ Product + Panelist",
    3,
    6,
    NULL,
    NULL,
    NULL,
    "known",
    FALSE,
    0.05,
    1,
    "top",
    FALSE,
    "compact",
    c("reading", "interpretation", "local_task"),
    NULL,
    "ollama",
    "llama3",
    FALSE
  )
  named <- nail_qda(
    dataset = dat,
    formul = "~ Product + Panelist",
    firstvar = 3,
    lastvar = 6,
    sample.method = "top",
    prompt_style = "compact",
    product_knowledge = "known",
    provider = "ollama",
    model = "llama3",
    generate = FALSE
  )

  expect_identical(
    nail_prompt(target_positional, print = FALSE),
    nail_prompt(named, print = FALSE)
  )
  expect_identical(nail_evidence(target_positional), nail_evidence(named))
})


test_that("QDA prompt overrides preserve canonical evidence and support both prompt styles", {
  args <- .qda_prompt_override_test_args()
  detailed <- do.call(
    nail_qda,
    c(args, list(generate = FALSE, prompt_style = "detailed"))
  )
  compact <- do.call(
    nail_qda,
    c(
      args,
      list(
        generate = FALSE,
        prompt_style = "compact",
        prompt_overrides = list(
          reading = "REPLACED READING",
          interpretation = "REPLACED INTERPRETATION"
        )
      )
    )
  )

  expect_identical(
    nail_evidence(detailed),
    nail_evidence(compact)
  )
  expect_identical(
    attr(compact, "product_profiles", exact = TRUE),
    attr(detailed, "product_profiles", exact = TRUE)
  )
  expect_identical(
    attr(compact, "qda_prompt_blocks", exact = TRUE)$portfolio$reading,
    "REPLACED READING"
  )
  expect_identical(
    attr(compact, "qda_prompt_blocks", exact = TRUE)$portfolio$interpretation,
    "REPLACED INTERPRETATION"
  )
  expect_false(
    grepl(
      "The R-derived facts below come from",
      nail_prompt(compact, print = FALSE),
      fixed = TRUE
    )
  )
})


test_that("QDA prompt override validation rejects malformed and disabled overrides", {
  args <- .qda_prompt_override_test_args(generate = FALSE)

  expect_silent(do.call(nail_qda, c(args, list(prompt_overrides = NULL))))
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(unknown = "x")))),
    "Unknown QDA prompt override"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = "x", reading = "y")))),
    "duplicated block names"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list("x")))),
    "named list"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = c("x", "y"))))),
    "non-empty single character"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = "")))),
    "non-empty single character"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = "   ")))),
    "non-empty single character"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = NA_character_)))),
    "non-empty single character"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = 1)))),
    "non-empty single character"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = "x"), default_blocks = "interpretation"))),
    "disabled default block"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(interpretation = "x"), default_blocks = "reading"))),
    "disabled default block"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = character()))),
    "non-empty named list"
  )
  expect_error(
    do.call(nail_qda, c(args, list(prompt_overrides = list(reading = c("x", NA_character_))))),
    "non-empty single character"
  )
})


test_that("QDA prompt overrides are transmitted unchanged by generated calls", {
  captured_prompt <- NULL
  overrides <- list(
    reading = "MOCK READING BLOCK",
    interpretation = "MOCK INTERPRETATION BLOCK"
  )

  testthat::local_mocked_bindings(
    .call_llm_base = function(provider,
                              model,
                              prompt,
                              output,
                              llm_api_options) {
      captured_prompt <<- prompt
      data.frame(
        model = model,
        response = "MOCK QDA RESPONSE",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  generated <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(
        prompt_overrides = overrides,
        isolate.groups = FALSE,
        model = "mock-model",
        provider = "ollama",
        generate = TRUE
      )
    )
  )
  preview <- do.call(
    nail_qda,
    c(
      .qda_prompt_override_test_args(
        prompt_overrides = overrides,
        isolate.groups = FALSE,
        generate = FALSE
      )
    )
  )

  expect_type(captured_prompt, "character")
  expect_length(captured_prompt, 1L)
  expect_identical(captured_prompt, nail_prompt(generated, print = FALSE))
  expect_identical(captured_prompt, nail_prompt(preview, print = FALSE))
  expect_identical(
    nail_response(generated, print = FALSE),
    "MOCK QDA RESPONSE"
  )
  expect_identical(
    nail_evidence(generated),
    nail_evidence(preview)
  )
})
