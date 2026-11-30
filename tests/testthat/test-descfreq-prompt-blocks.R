.descfreq_test_table <- function() {
  data.frame(
    sweet = c(30, 5, 10),
    bitter = c(5, 30, 10),
    neutral = c(10, 10, 30),
    row.names = c("A", "B", "C")
  )
}


.legacy_descfreq_guide <- function(interpretation_mode,
                                   rows_are_ordered,
                                   explicit_row_labels) {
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

  if (identical(interpretation_mode, "comparison")) {
    lines <- c(
      lines,
      "When several rows are shown together, comparisons may be made directly from their displayed statistical facts."
    )
  }
  if (isTRUE(rows_are_ordered)) {
    lines <- c(
      lines,
      "Row order is contextual information supplied by the analyst; it is not statistical evidence by itself."
    )
  }
  if (isTRUE(explicit_row_labels)) {
    lines <- c(
      lines,
      "Existing row labels carry user-supplied meaning and must be preserved."
    )
  }

  paste(lines, collapse = "\n")
}


.legacy_descfreq_prompt <- function(x,
                                    context,
                                    request,
                                    conclusion,
                                    mode,
                                    ordered,
                                    labels,
                                    isolate) {
  guide <- .legacy_descfreq_guide(mode, ordered, labels)
  data_blocks <- vapply(
    names(attr(x, "semantic_facing_evidence", exact = TRUE)$rows),
    function(row_name) {
      row <- attr(x, "semantic_facing_evidence", exact = TRUE)$rows[[row_name]]
      paste(
        paste0("## Row '", row_name, "'"),
        "",
        "### Retained relative-frequency facts",
        "",
        row$text,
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
  introduction <- paste(context, guide, sep = "\n\n---\n\n")
  vapply(
    data_text,
    function(data) {
      build_standard_prompt(
        introduction = introduction,
        request = request,
        data = data,
        conclusion = conclusion
      )
    },
    character(1)
  )
}


test_that("DESCFREQ retains ordered six-block structures", {
  tab <- .descfreq_test_table()

  joint <- nail_descfreq(
    tab,
    interpretation_mode = "comparison",
    rows_are_ordered = TRUE,
    explicit_row_labels = TRUE,
    generate = FALSE
  )
  local <- nail_descfreq(
    tab,
    interpretation_mode = "description",
    isolate.groups = TRUE,
    generate = FALSE
  )

  expected_names <- c(
    "context", "reading", "question", "interpretation", "evidence", "output"
  )
  joint_blocks <- nail_prompt_blocks(joint)
  local_blocks <- nail_prompt_blocks(local)

  expect_identical(names(joint_blocks), "all_rows")
  expect_identical(names(joint_blocks$all_rows), expected_names)
  expect_identical(names(local_blocks), rownames(tab))
  expect_true(all(vapply(local_blocks, function(x) {
    identical(names(x), expected_names)
  }, logical(1))))

  guide <- paste(
    c(
      "## How to Read the Evidence",
      joint_blocks$all_rows$reading,
      joint_blocks$all_rows$interpretation
    ),
    collapse = "\n"
  )
  expect_identical(
    guide,
    build_guide_descfreq(
      interpretation_mode = "comparison",
      rows_are_ordered = TRUE,
      explicit_row_labels = TRUE
    )
  )
  expect_identical(
    nail_prompt_blocks(joint, select = "interpretation")$all_rows,
    joint_blocks$all_rows$interpretation
  )
  expect_identical(
    names(nail_prompt_blocks(local, select = "reading")),
    rownames(tab)
  )
})


test_that("DESCFREQ prompt rendering remains byte-for-byte historical", {
  tab <- .descfreq_test_table()
  cases <- list(
    joint_description = list(
      mode = "description", ordered = FALSE, labels = FALSE,
      isolate = FALSE, context = NULL, request = NULL, conclusion = NULL
    ),
    joint_comparison_ordered = list(
      mode = "comparison", ordered = TRUE, labels = TRUE,
      isolate = FALSE, context = "Custom context", request = "Custom request",
      conclusion = "Custom output"
    ),
    local_description = list(
      mode = "description", ordered = FALSE, labels = FALSE,
      isolate = TRUE, context = NULL, request = NULL, conclusion = NULL
    ),
    local_comparison = list(
      mode = "comparison", ordered = FALSE, labels = FALSE,
      isolate = TRUE, context = "Another context", request = "Another request",
      conclusion = "Another output"
    )
  )

  for (case_name in names(cases)) {
    case <- cases[[case_name]]
    args <- list(
      dataset = tab,
      interpretation_mode = case$mode,
      rows_are_ordered = case$ordered,
      explicit_row_labels = case$labels,
      isolate.groups = case$isolate,
      introduction = case$context,
      request = case$request,
      conclusion = case$conclusion,
      generate = FALSE
    )
    result <- do.call(nail_descfreq, args)
    settings <- attr(result, "descfreq_settings", exact = TRUE)
    context <- if (is.null(case$context)) {
      paste(
        "The table analyzed here is a contingency table.",
        "Each row is interpreted through column attributes whose relative",
        "frequency differs from the overall table profile."
      )
    } else {
      case$context
    }
    request <- if (is.null(case$request)) {
      build_request_descfreq(
        isolate.groups = case$isolate,
        interpretation_mode = case$mode,
        rows_are_ordered = case$ordered,
        explicit_row_labels = case$labels
      )
    } else {
      case$request
    }
    conclusion <- if (is.null(case$conclusion)) {
      build_conclusion_descfreq(
        isolate.groups = case$isolate,
        interpretation_mode = case$mode,
        rows_are_ordered = case$ordered,
        explicit_row_labels = case$labels
      )
    } else {
      case$conclusion
    }
    expected <- .legacy_descfreq_prompt(
      result,
      context = context,
      request = request,
      conclusion = conclusion,
      mode = case$mode,
      ordered = case$ordered,
      labels = case$labels,
      isolate = case$isolate
    )
    actual <- nail_prompt(result, print = FALSE)
    expected_prompt <- if (isTRUE(case$isolate)) {
      stats::setNames(as.list(expected), rownames(tab))
    } else {
      expected[[1L]]
    }
    expect_identical(
      actual,
      expected_prompt,
      info = paste("case:", case_name)
    )
    expect_identical(
      attr(result, "llm_io", exact = TRUE)$prompts,
      if (isTRUE(case$isolate)) actual else list(all_rows = actual)
    )
    expect_identical(settings$interpretation_mode, case$mode)
  }
})


test_that("DESCFREQ preserves evidence and input across prompt variants", {
  tab <- .descfreq_test_table()
  before <- tab
  first <- nail_descfreq(
    tab,
    interpretation_mode = "description",
    isolate.groups = FALSE,
    sample.pct = 1,
    drop.negative = FALSE,
    generate = FALSE
  )
  second <- nail_descfreq(
    tab,
    interpretation_mode = "comparison",
    isolate.groups = TRUE,
    sample.pct = 1,
    drop.negative = FALSE,
    rows_are_ordered = TRUE,
    explicit_row_labels = TRUE,
    introduction = "A different context",
    request = "A different question",
    conclusion = "A different output",
    generate = FALSE
  )

  expect_identical(tab, before)
  expect_identical(
    attr(first, "frequency_profiles", exact = TRUE),
    attr(second, "frequency_profiles", exact = TRUE)
  )
  expect_identical(
    attr(first, "interpretation_evidence", exact = TRUE),
    attr(second, "interpretation_evidence", exact = TRUE)
  )
  expect_identical(
    attr(first, "semantic_facing_evidence", exact = TRUE),
    attr(second, "semantic_facing_evidence", exact = TRUE)
  )
  expect_identical(nail_evidence(first), nail_evidence(second))
  expect_identical(
    names(attr(first, "frequency_profiles", exact = TRUE)$rows),
    rownames(tab)
  )
})


test_that("DESCFREQ blocks remain available with empty selected evidence", {
  result <- nail_descfreq(
    .descfreq_test_table(),
    sample.pct = 0,
    isolate.groups = TRUE,
    generate = FALSE
  )

  blocks <- nail_prompt_blocks(result)
  expect_identical(names(blocks), rownames(.descfreq_test_table()))
  expect_true(all(vapply(blocks, function(unit) {
    grepl("No retained statistical attribute", unit$evidence, fixed = TRUE)
  }, logical(1))))
  expect_identical(
    nail_prompt(result, print = FALSE),
    attr(result, "llm_io", exact = TRUE)$prompts
  )
})


test_that("DESCFREQ generated results retain the same blocks and evidence", {
  calls <- 0L
  testthat::local_mocked_bindings(
    .call_llm_base = function(provider, model, prompt, output, llm_api_options) {
      calls <<- calls + 1L
      paste0("mock response ", calls)
    },
    .package = "NaileR"
  )

  tab <- .descfreq_test_table()
  preview <- nail_descfreq(tab, isolate.groups = FALSE, generate = FALSE)
  expect_identical(calls, 0L)
  generated <- nail_descfreq(
    tab,
    isolate.groups = FALSE,
    provider = "ollama",
    model = "mock-model",
    generate = TRUE
  )

  expect_identical(calls, 1L)
  expect_identical(
    attr(preview, "frequency_profiles", exact = TRUE),
    attr(generated, "frequency_profiles", exact = TRUE)
  )
  expect_identical(
    attr(preview, "interpretation_evidence", exact = TRUE),
    attr(generated, "interpretation_evidence", exact = TRUE)
  )
  expect_identical(
    nail_prompt_blocks(preview),
    nail_prompt_blocks(generated)
  )
  expect_identical(
    nail_prompt(preview, print = FALSE),
    nail_prompt(generated, print = FALSE)
  )
  expect_match(nail_response(generated, print = FALSE), "mock response", fixed = TRUE)
})


test_that("DESCFREQ real examples preserve row identity in prompt blocks", {
  data(beard_cont, package = "NaileR")
  beard <- nail_descfreq(
    beard_cont,
    interpretation_mode = "description",
    isolate.groups = TRUE,
    generate = FALSE
  )
  expect_identical(names(nail_prompt_blocks(beard)), rownames(beard_cont))

  data(children, package = "FactoMineR")
  children_table <- children[1:14, 1:5] |> t() |> as.data.frame()
  rownames(children_table) <- c(
    "No education", "Elementary school", "Middle school",
    "High school", "University"
  )
  children_result <- nail_descfreq(
    children_table,
    interpretation_mode = "comparison",
    isolate.groups = FALSE,
    generate = FALSE
  )
  expect_identical(names(nail_prompt_blocks(children_result)), "all_rows")
  expect_identical(
    names(attr(children_result, "frequency_profiles", exact = TRUE)$rows),
    rownames(children_table)
  )
})
