test_that("nail_prompt_blocks returns the exact retained CORE5 structures", {
  data(decathlon, package = "FactoMineR")
  decathlon_perf <- decathlon[, c(1:10, 12)]
  condes <- nail_condes(decathlon_perf, num.var = 11, generate = FALSE)

  data(iris, package = "datasets")
  catdes_joint <- nail_catdes(
    iris,
    num.var = 5,
    isolate.groups = FALSE,
    generate = FALSE
  )
  catdes_local <- nail_catdes(
    iris,
    num.var = 5,
    isolate.groups = TRUE,
    generate = FALSE
  )

  data(chocolates, package = "SensoMineR")
  qda_joint <- nail_qda(
    sensochoc,
    "~Product+Panelist",
    5,
    18,
    isolate.groups = FALSE,
    generate = FALSE
  )
  qda_local <- nail_qda(
    sensochoc,
    "~Product+Panelist",
    5,
    18,
    isolate.groups = TRUE,
    generate = FALSE
  )

  data(fabric, package = "NaileR")
  textual_joint <- nail_textual(
    fabric,
    num.var = 4,
    num.text = 3,
    isolate.groups = FALSE,
    generate = FALSE
  )
  textual_local <- nail_textual(
    fabric,
    num.var = 4,
    num.text = 3,
    isolate.groups = TRUE,
    generate = FALSE
  )

  cases <- list(
    condes = condes,
    catdes_joint = catdes_joint,
    catdes_local = catdes_local,
    qda_joint = qda_joint,
    qda_local = qda_local,
    textual_joint = textual_joint,
    textual_local = textual_local
  )

  for (case in cases) {
    attribute_names <- c(
      "condes_prompt_blocks",
      "catdes_prompt_blocks",
      "qda_prompt_blocks",
      "textual_prompt_blocks"
    )
    attribute_name <- attribute_names[vapply(
      attribute_names,
      function(attribute) !is.null(attr(case, attribute, exact = TRUE)),
      logical(1)
    )][[1L]]
    expected <- attr(
      case,
      which = attribute_name,
      exact = TRUE
    )
    expect_identical(nail_prompt_blocks(case), expected)
  }

  condes_blocks <- attr(condes, "condes_prompt_blocks", exact = TRUE)
  expect_identical(nail_prompt_blocks(condes, select = "reading"), condes_blocks$reading)

  catdes_blocks <- attr(catdes_local, "catdes_prompt_blocks", exact = TRUE)
  expect_identical(names(nail_prompt_blocks(catdes_local)), names(catdes_blocks))
  expect_identical(
    names(nail_prompt_blocks(catdes_local, select = "reading")),
    names(catdes_blocks)
  )
  expect_identical(
    nail_prompt_blocks(catdes_local, select = "reading"),
    lapply(catdes_blocks, `[[`, "reading")
  )

  expect_identical(
    names(nail_prompt_blocks(qda_joint, select = "reusable")),
    "portfolio"
  )
  textual_blocks <- attr(textual_local, "textual_prompt_blocks", exact = TRUE)
  expect_identical(
    nail_prompt_blocks(textual_local, select = "local_task"),
    lapply(textual_blocks, `[[`, "local_task")
  )
})


test_that("nail_prompt_blocks preserves optional blocks and unit identity", {
  data(chocolates, package = "SensoMineR")
  result <- nail_qda(
    sensochoc,
    "~Product+Panelist",
    5,
    18,
    default_blocks = "local_task",
    generate = FALSE
  )
  blocks <- attr(result, "qda_prompt_blocks", exact = TRUE)

  expect_identical(nail_prompt_blocks(result), blocks)
  expect_null(blocks$portfolio$reading)
  expect_identical(
    nail_prompt_blocks(result, select = "reading"),
    setNames(list(NULL), "portfolio")
  )
  expect_identical(
    nail_prompt_blocks(result, select = "local_task"),
    setNames(list(blocks$portfolio$local_task), "portfolio")
  )
})


test_that("nail_prompt_blocks validates selection and reports unavailable blocks", {
  data(decathlon, package = "FactoMineR")
  result <- nail_condes(decathlon[, c(1:10, 12)], num.var = 11, generate = FALSE)

  expect_error(nail_prompt_blocks(result, select = 1), "select")
  expect_error(nail_prompt_blocks(result, select = NA_character_), "select")
  expect_error(nail_prompt_blocks(result, select = ""), "select")
  expect_error(
    nail_prompt_blocks(result, select = c("reading", "evidence")),
    "select"
  )
  expect_error(
    nail_prompt_blocks(result, select = "not_a_block"),
    "Available block names"
  )
})


test_that("nail_prompt_blocks handles historical results explicitly", {
  historical <- structure(list(prompt = "legacy prompt"), class = "legacy_nailer_result")
  expect_error(nail_prompt_blocks(historical), "structured prompt blocks")

  data(beard_cont, package = "NaileR")
  descfreq <- nail_descfreq(
    beard_cont,
    interpretation_mode = "description",
    isolate.groups = TRUE,
    generate = FALSE
  )
  expect_identical(
    nail_prompt_blocks(descfreq),
    attr(descfreq, "descfreq_prompt_blocks", exact = TRUE)
  )
})


test_that("nail_prompt_blocks is read-only and does not invoke preparation or an LLM", {
  data(iris, package = "datasets")
  result <- nail_catdes(iris, num.var = 5, generate = FALSE)
  before <- result

  testthat::local_mocked_bindings(
    nail_catdes_prep = function(...) stop("statistical preparation was called"),
    .call_llm_base = function(...) stop("LLM was called"),
    .package = "NaileR"
  )

  expect_identical(nail_prompt_blocks(result), attr(result, "catdes_prompt_blocks", exact = TRUE))
  expect_identical(result, before)
})


test_that("nail_prompt_blocks works on a generated result with a simulated backend", {
  captured_calls <- 0L
  testthat::local_mocked_bindings(
    .call_llm_base = function(provider, model, prompt, output, llm_api_options) {
      captured_calls <<- captured_calls + 1L
      data.frame(
        model = model,
        created_at = as.POSIXct("2026-01-01", tz = "UTC"),
        response = "mock response",
        done = TRUE,
        prompt = prompt,
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  data(iris, package = "datasets")
  generated <- nail_catdes(
    iris,
    num.var = 5,
    provider = "ollama",
    model = "mock-model",
    generate = TRUE
  )

  expect_gt(captured_calls, 0L)
  expect_identical(
    nail_prompt_blocks(generated),
    attr(generated, "catdes_prompt_blocks", exact = TRUE)
  )
  expect_identical(
    nail_prompt_blocks(generated, select = "evidence"),
    setNames(
      list(attr(generated, "catdes_prompt_blocks", exact = TRUE)$portfolio$evidence),
      "portfolio"
    )
  )
})
