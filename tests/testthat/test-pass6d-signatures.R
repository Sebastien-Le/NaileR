test_that("CORE5 signatures use the PASS 6D order", {
  expected <- list(
    nail_catdes = c(
      "dataset", "num.var", "x", "num.textual", "introduction",
      "request", "conclusion", "interpretation_mode", "isolate.groups",
      "proba", "row.w", "quali.sample", "quanti.sample", "drop.negative",
      "textual.sample", "textual.seed", "prompt_overrides", "provider",
      "model", "generate", "..."
    ),
    nail_condes = c(
      "dataset", "num.var", "introduction", "request", "conclusion",
      "interpretation_mode", "target_concept", "target_label",
      "quanti.threshold", "quanti.cat", "weights", "proba", "sample.pct",
      "sample.method", "prompt_overrides", "provider", "model",
      "generate", "..."
    ),
    nail_descfreq = c(
      "dataset", "introduction", "request", "conclusion",
      "interpretation_mode", "rows_are_ordered", "explicit_row_labels",
      "isolate.groups", "by.quali", "proba", "sample.pct", "drop.negative",
      "prompt_overrides", "provider", "model", "generate", "..."
    ),
    nail_qda = c(
      "dataset", "formul", "firstvar", "lastvar", "introduction", "request",
      "conclusion", "product_knowledge", "isolate.groups", "proba",
      "sample.pct", "sample.method", "drop.negative", "prompt_style",
      "default_blocks", "prompt_overrides", "provider", "model", "generate",
      "..."
    ),
    nail_textual = c(
      "dataset", "num.var", "num.text", "introduction", "request", "conclusion",
      "isolate.groups", "text_role", "sample.pct", "seed", "prompt_style",
      "default_blocks", "prompt_overrides", "provider", "model", "generate",
      "..."
    )
  )

  for (name in names(expected)) {
    expect_identical(names(formals(get(name, asNamespace("NaileR")))), expected[[name]])
    expect_identical(length(formals(get(name, asNamespace("NaileR")))), length(expected[[name]]))
  }
})

test_that("CORE5 generation controls follow provider then model then generate", {
  core5 <- c("nail_catdes", "nail_condes", "nail_descfreq", "nail_qda", "nail_textual")
  for (name in core5) {
    formal_names <- names(formals(get(name, asNamespace("NaileR"))))
    provider_position <- match("provider", formal_names)
    generation_names <- formal_names[provider_position:(provider_position + 2L)]
    expect_identical(generation_names, c("provider", "model", "generate"))
    expect_identical(tail(formal_names, 1L), "...")
  }
})

test_that("CORE5 default expressions remain invariant to the baseline", {
  fixture <- testthat::test_path(
    "fixtures",
    "pass6e_formal_defaults.tsv"
  )
  expected <- read.delim(
    fixture,
    sep = "\t",
    quote = "",
    comment.char = "",
    na.strings = character(0),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  core5 <- c(
    "nail_catdes",
    "nail_condes",
    "nail_descfreq",
    "nail_qda",
    "nail_textual"
  )

  actual_for <- function(name) {
    f <- formals(get(name, asNamespace("NaileR")))
    rows <- lapply(names(f), function(argument) {
      if (identical(argument, "...")) {
        return(data.frame(
          `function` = name,
          argument = argument,
          kind = "dots",
          expression = "<none>",
          check.names = FALSE,
          stringsAsFactors = FALSE
        ))
      }
      if (rlang::is_missing(f[[argument]])) {
        return(data.frame(
          `function` = name,
          argument = argument,
          kind = "required",
          expression = "<none>",
          check.names = FALSE,
          stringsAsFactors = FALSE
        ))
      }
      data.frame(
        `function` = name,
        argument = argument,
        kind = "default",
        expression = paste(
          deparse(f[[argument]], width.cutoff = 500L),
          collapse = " "
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, rows)
  }

  actual <- do.call(rbind, lapply(core5, actual_for))
  expect_identical(nrow(actual), 94L)
  expect_identical(nrow(expected), 94L)
  for (name in core5) {
    expected_name <- expected[expected[["function"]] == name, , drop = FALSE]
    actual_name <- actual[actual[["function"]] == name, , drop = FALSE]
    expected_name <- expected_name[order(expected_name$argument), , drop = FALSE]
    actual_name <- actual_name[order(actual_name$argument), , drop = FALSE]
    expect_identical(actual_name$argument, expected_name$argument)
    expect_identical(actual_name$kind, expected_name$kind)
    expect_identical(actual_name$expression, expected_name$expression)
  }
})

test_that("new-signature positional calls agree with named calls", {
  data(decathlon, package = "FactoMineR")
  data(children, package = "FactoMineR")
  children_table <- as.data.frame(t(children[1:14, 1:5, drop = FALSE]))
  condes_positional <- nail_condes(decathlon, 12, NULL, NULL, NULL, "standard",
                                   "the target concept", NULL, 1, c(
                                     "Above-average value", "Below-average value",
                                     "Intermediate value"
                                   ), NULL, 0.05, 1, c("stratified", "top"),
                                   NULL, "ollama", "llama3", FALSE)
  condes_named <- nail_condes(
    dataset = decathlon,
    num.var = 12,
    interpretation_mode = "standard",
    model = "llama3",
    provider = "ollama",
    generate = FALSE
  )
  expect_identical(nail_evidence(condes_positional), nail_evidence(condes_named))
  expect_identical(nail_prompt(condes_positional, print = FALSE),
                   nail_prompt(condes_named, print = FALSE))

  descfreq_positional <- nail_descfreq(children_table, NULL, NULL, NULL,
                                       "comparison", FALSE, FALSE, FALSE,
                                       NULL, 0.05, 1, FALSE, NULL, "ollama",
                                       "llama3", FALSE)
  descfreq_named <- nail_descfreq(
    dataset = children_table,
    interpretation_mode = "comparison",
    model = "llama3",
    provider = "ollama",
    generate = FALSE
  )
  expect_identical(nail_evidence(descfreq_positional), nail_evidence(descfreq_named))
  expect_identical(nail_prompt(descfreq_positional, print = FALSE),
                   nail_prompt(descfreq_named, print = FALSE))
})

test_that("pre-migration long positional calls are rejected explicitly", {
  data(qda_strawberries, package = "NaileR")
  expect_error(
    nail_catdes(
      iris, 5, NULL, NULL, "llama3", "ollama", FALSE, 1, 1,
      FALSE, 0.05, NULL, "standard", FALSE, NULL
    ),
    regexp = "must be NULL|match.arg|interpretation_mode"
  )
  expect_error(
    nail_qda(
      qda_strawberries, "~Product+Panelist+Session", 4, 13,
      NULL, NULL, NULL, "llama3", "ollama", FALSE, FALSE, 0.05,
      1, "stratified", "detailed", "unknown", FALSE,
      c("reading", "interpretation", "local_task")
    ),
    regexp = NULL
  )
})
