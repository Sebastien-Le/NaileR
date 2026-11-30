.descfreq_overrides_test_table <- function() {
  data.frame(
    sweet = c(30, 5, 10),
    bitter = c(5, 30, 10),
    neutral = c(10, 10, 30),
    row.names = c("A", "B", "C")
  )
}


.descfreq_overrides_legacy_guide <- function(mode, ordered, labels) {
  lines <- c(
    "## How to Read the Evidence",
    "The source is a contingency table: rows are the entities or categories to interpret, and columns are frequency attributes.",
    "For each row, FactoMineR identifies attributes whose relative frequency differs statistically from the overall table profile.",
    "The factual statements below report the retained direction and the row-versus-global relative frequencies.",
    "They are statistical characterizations, not causal explanations.",
    "A higher relative frequency means that an attribute is over-represented in that row relative to the global table profile.",
    "A lower relative frequency means that an attribute is under-represented.",
    "Technical p-values and v-tests remain available in `nail_evidence()` for audit but are deliberately not used as semantic content in this prompt.",
    "Prioritize coherent configurations of several attributes over isolated single signals.",
    "A higher-level substantive characterization may synthesize several displayed frequency facts, but it is an interpretation of the profile rather than an additional measured frequency.",
    "Build the main interpretation and any descriptive name primarily from the strongest coherent pattern. Rare or sparsely represented attributes may provide secondary contextual nuance, but they should not drive the descriptive name unless supported by several convergent signals."
  )
  if (identical(mode, "comparison")) {
    lines <- c(
      lines,
      "When several rows are shown together, comparisons may be made directly from their displayed statistical facts."
    )
  }
  if (isTRUE(ordered)) {
    lines <- c(
      lines,
      "Row order is contextual information supplied by the analyst; it is not statistical evidence by itself."
    )
  }
  if (isTRUE(labels)) {
    lines <- c(
      lines,
      "Existing row labels carry user-supplied meaning and must be preserved."
    )
  }
  paste(lines, collapse = "\n")
}


.descfreq_overrides_legacy_prompt <- function(
    x, context, request, conclusion, mode, ordered, labels, isolate) {
  guide <- .descfreq_overrides_legacy_guide(mode, ordered, labels)
  rows <- attr(x, "semantic_facing_evidence", exact = TRUE)$rows
  data_blocks <- vapply(
    names(rows),
    function(row_name) {
      paste(
        paste0("## Row '", row_name, "'"),
        "",
        "### Retained relative-frequency facts",
        "",
        rows[[row_name]]$text,
        sep = "\n"
      )
    },
    character(1)
  )
  data_text <- if (isTRUE(isolate)) {
    data_blocks
  } else {
    paste(data_blocks, collapse = "\n\n---\n\n")
  }
  historical_introduction <- paste(
    context,
    guide,
    sep = "\n\n---\n\n"
  )
  vapply(
    data_text,
    function(data) {
      build_standard_prompt(
        introduction = historical_introduction,
        request = request,
        data = data,
        conclusion = conclusion
      )
    },
    character(1)
  )
}


test_that("DESCFREQ exposes default prompt blocks without calculating evidence", {
  defaults <- nail_descfreq_default_blocks(
    interpretation_mode = "comparison",
    rows_are_ordered = TRUE,
    explicit_row_labels = TRUE
  )

  expect_named(defaults, c("reading", "interpretation"))
  expect_true(all(vapply(defaults, is.character, logical(1))))
  expect_match(
    defaults$interpretation,
    "comparisons may be made directly",
    fixed = TRUE
  )
  expect_match(
    defaults$interpretation,
    "Row order is contextual information",
    fixed = TRUE
  )
  expect_match(
    defaults$interpretation,
    "Existing row labels carry user-supplied meaning",
    fixed = TRUE
  )
})


test_that("DESCFREQ overrides preserve defaults, evidence, and row identity", {
  tab <- .descfreq_overrides_test_table()
  before <- tab
  overrides <- list(
    reading = "Read each retained frequency fact literally.",
    interpretation = "Synthesize convergent attributes and report limits."
  )

  for (mode in c("description", "comparison")) {
    for (isolate in c(FALSE, TRUE)) {
      args <- list(
        dataset = tab,
        interpretation_mode = mode,
        isolate.groups = isolate,
        rows_are_ordered = TRUE,
        explicit_row_labels = TRUE,
        generate = FALSE
      )
      reference <- do.call(nail_descfreq, args)
      customized <- do.call(
        nail_descfreq,
        c(args, list(prompt_overrides = overrides))
      )

      reference_blocks <- nail_prompt_blocks(reference)
      customized_blocks <- nail_prompt_blocks(customized)
      expect_identical(names(customized_blocks), names(reference_blocks))

      units <- names(reference_blocks)
      for (unit in units) {
        expect_identical(customized_blocks[[unit]]$reading, overrides$reading)
        expect_identical(
          customized_blocks[[unit]]$interpretation,
          overrides$interpretation
        )
        for (protected in c("context", "question", "evidence", "output")) {
          expect_identical(
            customized_blocks[[unit]][[protected]],
            reference_blocks[[unit]][[protected]],
            info = paste(mode, isolate, unit, protected, sep = ":")
          )
        }
      }

      expect_identical(nail_evidence(reference), nail_evidence(customized))
      expect_false(identical(
        nail_prompt(reference, print = FALSE),
        nail_prompt(customized, print = FALSE)
      ))
    }
  }

  expect_identical(tab, before)
})


test_that("DESCFREQ default prompts remain byte-identical to the historical renderer", {
  tab <- .descfreq_overrides_test_table()
  cases <- list(
    list(mode = "description", isolate = FALSE),
    list(mode = "comparison", isolate = FALSE, ordered = TRUE, labels = TRUE),
    list(mode = "description", isolate = TRUE),
    list(mode = "comparison", isolate = TRUE, ordered = TRUE, labels = TRUE)
  )

  for (case in cases) {
    args <- list(
      dataset = tab,
      interpretation_mode = case$mode,
      isolate.groups = case$isolate,
      rows_are_ordered = isTRUE(case$ordered),
      explicit_row_labels = isTRUE(case$labels),
      generate = FALSE
    )
    result <- do.call(nail_descfreq, args)
    expected <- .descfreq_overrides_legacy_prompt(
      result,
      context = paste(
        "The table analyzed here is a contingency table.",
        "Each row is interpreted through column attributes whose relative",
        "frequency differs from the overall table profile."
      ),
      request = build_request_descfreq(
        isolate.groups = case$isolate,
        interpretation_mode = case$mode,
        rows_are_ordered = isTRUE(case$ordered),
        explicit_row_labels = isTRUE(case$labels)
      ),
      conclusion = build_conclusion_descfreq(
        isolate.groups = case$isolate,
        interpretation_mode = case$mode,
        rows_are_ordered = isTRUE(case$ordered),
        explicit_row_labels = isTRUE(case$labels)
      ),
      mode = case$mode,
      ordered = isTRUE(case$ordered),
      labels = isTRUE(case$labels),
      isolate = case$isolate
    )
    expected <- if (isTRUE(case$isolate)) {
      stats::setNames(as.list(expected), rownames(tab))
    } else {
      expected[[1L]]
    }
    expect_identical(
      nail_prompt(result, print = FALSE),
      expected
    )
  }
})


test_that("DESCFREQ overrides work with ordered rows and explicit labels", {
  defaults <- nail_descfreq_default_blocks(
    interpretation_mode = "comparison",
    rows_are_ordered = TRUE,
    explicit_row_labels = TRUE
  )
  result <- nail_descfreq(
    .descfreq_overrides_test_table(),
    interpretation_mode = "comparison",
    rows_are_ordered = TRUE,
    explicit_row_labels = TRUE,
    prompt_overrides = list(interpretation = defaults$interpretation),
    generate = FALSE
  )

  expect_identical(
    nail_prompt_blocks(result)$all_rows$interpretation,
    defaults$interpretation
  )
  expect_identical(
    nail_prompt_blocks(result, select = "interpretation")$all_rows,
    defaults$interpretation
  )
})


test_that("DESCFREQ overrides remain available when no evidence is selected", {
  result <- nail_descfreq(
    .descfreq_overrides_test_table(),
    sample.pct = 0,
    isolate.groups = TRUE,
    prompt_overrides = list(reading = "No selected facts are available."),
    generate = FALSE
  )

  blocks <- nail_prompt_blocks(result)
  expect_identical(names(blocks), rownames(.descfreq_overrides_test_table()))
  expect_true(all(vapply(blocks, function(unit) {
    identical(unit$reading, "No selected facts are available.") &&
      grepl("No retained statistical attribute", unit$evidence, fixed = TRUE)
  }, logical(1))))
  expect_identical(
    nail_prompt(result, print = FALSE),
    attr(result, "llm_io", exact = TRUE)$prompts
  )
})


test_that("generated DESCFREQ results use the overridden prompt", {
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  testthat::local_mocked_bindings(
    .call_llm_base = function(provider, model, prompt, output, llm_api_options) {
      calls$n <- calls$n + 1L
      data.frame(
        model = model,
        response = paste("mock response", calls$n),
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  overrides <- list(
    reading = "Use only the displayed frequencies.",
    interpretation = "Offer a cautious synthesis."
  )
  preview <- nail_descfreq(
    .descfreq_overrides_test_table(),
    isolate.groups = FALSE,
    prompt_overrides = overrides,
    generate = FALSE
  )
  generated <- nail_descfreq(
    .descfreq_overrides_test_table(),
    isolate.groups = FALSE,
    provider = "ollama",
    model = "mock-model",
    prompt_overrides = overrides,
    generate = TRUE
  )

  expect_identical(calls$n, 1L)
  expect_identical(
    nail_prompt(preview, print = FALSE),
    nail_prompt(generated, print = FALSE)
  )
  expect_identical(
    nail_evidence(preview),
    nail_evidence(generated)
  )
  expect_match(nail_response(generated, print = FALSE), "mock response", fixed = TRUE)
})


test_that("DESCFREQ validates override names and values", {
  tab <- .descfreq_overrides_test_table()
  call <- function(overrides) {
    nail_descfreq(tab, prompt_overrides = overrides, generate = FALSE)
  }

  expect_error(call(list()), "non-empty named list")
  expect_error(call(stats::setNames(list("x"), "")), "non-empty names")
  expect_error(call(list(unknown = "x")), "Unknown")
  expect_error(call(list(context = "x")), "Protected")
  expect_error(call(list(question = "x")), "Protected")
  expect_error(call(list(evidence = "x")), "Protected")
  expect_error(call(list(output = "x")), "Protected")
  expect_error(call(list(reading = NULL)), "one non-empty")
  expect_error(call(list(reading = "")), "one non-empty")
  expect_error(call(list(reading = "   ")), "one non-empty")
  expect_error(call(list(reading = NA_character_)), "one non-empty")
  expect_error(call(list(reading = c("x", "y"))), "one non-empty")
  expect_error(call(list(reading = 1)), "one non-empty")
  expect_error(
    call(structure(list("x", "y"), names = c("reading", "reading"))),
    "duplicated"
  )
})


test_that("DESCFREQ rejects unknown provider options in preview", {
  expect_error(
    nail_descfreq(
      .descfreq_overrides_test_table(),
      prompt_style = "detailed",
      generate = FALSE
    ),
    "Unknown"
  )
})
