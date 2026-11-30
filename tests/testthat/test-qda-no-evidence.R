qda_no_evidence_block <- function(product,
                                   core = "none",
                                   dominant = "none",
                                   secondary = "none",
                                   distinctive = "none",
                                   descriptive = "none") {
  paste(
    "<!-- NAILER_PRODUCT_INTERPRETATION",
    paste0("product: ", product),
    paste0("core_profile: ", core),
    paste0("dominant_configuration: ", dominant),
    paste0("secondary_configuration: ", secondary),
    paste0("distinctive_interpretation: ", distinctive),
    paste0("descriptive_name: ", descriptive),
    "END_NAILER_PRODUCT_INTERPRETATION -->",
    sep = "\n"
  )
}


test_that("QDA local no-evidence output is an explicit abstention", {
  data(qda_melons, package = "NaileR")

  x <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = TRUE,
    product_knowledge = "unknown",
    generate = FALSE
  )

  prompt <- nail_prompt(x, select = "DAI", print = FALSE)

  expect_match(
    prompt,
    "No sensory characteristics are provided for this item",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "write `none` for core_profile",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "no evidence-based sensory profile can be given",
    fixed = TRUE
  )
  expect_false(grepl(
    "Core sensory profile** - one concise synthesis of the stimulus",
    prompt,
    fixed = TRUE
  ))

  dhl_prompt <- nail_prompt(x, select = "DHL", print = FALSE)
  expect_false(grepl(
    "no evidence-based sensory profile can be given",
    dhl_prompt,
    fixed = TRUE
  ))
  expect_match(
    dhl_prompt,
    "R-derived facts retained for this stimulus",
    fixed = TRUE
  )
})


test_that("QDA filtering distinguishes unavailable from excluded evidence", {
  data(qda_strawberries, package = "NaileR")

  x <- nail_qda(
    qda_strawberries,
    "~Product+Panelist+Session",
    4,
    13,
    drop.negative = TRUE,
    isolate.groups = TRUE,
    product_knowledge = "known",
    generate = FALSE
  )

  semantic <- attr(x, "semantic_facing_evidence", exact = TRUE)
  expect_identical(
    semantic$products[["FRAISE D"]]$status,
    "no_eligible_markers"
  )

  prompt <- nail_prompt(x, select = "FRAISE D", print = FALSE)
  expect_match(prompt, "No sensory characteristics are provided", fixed = TRUE)
  expect_false(grepl("negative-marker policy", prompt, fixed = TRUE))
  expect_false(grepl(
    "no marker meeting the current significance threshold",
    prompt,
    fixed = TRUE
  ))
})


test_that("QDA joint prompts allow one item to abstain while others are described", {
  data(qda_melons, package = "NaileR")

  x <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = FALSE,
    product_knowledge = "unknown",
    generate = FALSE
  )

  prompt <- nail_prompt(x, print = FALSE)
  expect_match(prompt, "Stimulus 'DAI'", fixed = TRUE)
  expect_match(prompt, "Stimulus 'DHL'", fixed = TRUE)
  expect_match(
    prompt,
    "no evidence-based sensory profile can be given",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "A short profile of each stimulus with sensory evidence",
    fixed = TRUE
  )
})


test_that("QDA no-evidence metadata is parsed as a valid abstention", {
  parser <- getFromNamespace(
    ".qda_parse_response_interpretations",
    "NaileR"
  )
  parsed <- parser(
    text = qda_no_evidence_block("DAI"),
    product_names = "DAI",
    response_key = "DAI",
    single_product_fallback = "DAI"
  )

  expect_true(is.na(parsed$DAI$core_profile))
  expect_length(parsed$DAI$dominant_configuration, 0L)
  expect_true(is.na(parsed$DAI$distinctive_interpretation))
  expect_true(is.na(parsed$DAI$descriptive_name))
})


test_that("QDA no-evidence status distinguishes abstention from parsing failure", {
  block_parser <- getFromNamespace(
    ".qda_parse_interpretation_block",
    "NaileR"
  )
  filler <- getFromNamespace(
    ".qda_fill_product_interpretation",
    "NaileR"
  )

  valid_block <- qda_no_evidence_block("DAI")
  valid <- filler(
    parsed = block_parser(valid_block),
    product_name = "DAI",
    evidence_ids = "QDA_DAI_NONE",
    response_key = "DAI",
    evidence_status = "no_available_markers"
  )
  expect_identical(valid$status, "insufficient_evidence")
  expect_identical(valid$evidence_status, "no_available_markers")
  expect_identical(valid$response_key, "DAI")
  expect_identical(valid$raw_block, valid_block)

  incomplete <- filler(
    parsed = block_parser(
      qda_no_evidence_block("DAI", dominant = "crisp")
    ),
    product_name = "DAI",
    evidence_ids = "QDA_DAI_NONE",
    response_key = "DAI",
    evidence_status = "no_available_markers"
  )
  expect_identical(incomplete$status, "parse_failed")
  expect_identical(incomplete$evidence_status, "no_available_markers")

  invented <- filler(
    parsed = block_parser(
      qda_no_evidence_block(
        "DAI",
        core = "fresh and crisp",
        dominant = "crisp; firm",
        distinctive = "DAI is more crisp than average."
      )
    ),
    product_name = "DAI",
    evidence_ids = "QDA_DAI_NONE",
    response_key = "DAI",
    evidence_status = "no_available_markers"
  )
  expect_identical(invented$status, "parse_failed")
  expect_identical(invented$evidence_status, "no_available_markers")
})


test_that("QDA missing metadata blocks are parse failures", {
  data(qda_melons, package = "NaileR")

  x <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = TRUE,
    product_knowledge = "unknown",
    generate = FALSE
  )

  builder <- getFromNamespace(
    ".build_product_interpretations_qda",
    "NaileR"
  )
  interpretations <- builder(
    responses = list(DAI = "A response without a metadata block."),
    semantic_facing_evidence = attr(
      x,
      "semantic_facing_evidence",
      exact = TRUE
    ),
    product_profiles = attr(x, "product_profiles", exact = TRUE),
    scope = "product"
  )
  dai <- interpretations$products[["DAI"]]

  expect_identical(dai$status, "parse_failed")
  expect_identical(dai$evidence_status, "no_available_markers")
  expect_identical(dai$response_key, "DAI")
  expect_true(is.na(dai$raw_block))
  expect_identical(interpretations$metadata$n_insufficient_evidence, 0L)
  expect_identical(interpretations$metadata$n_parse_failed, 6L)

  product_interpretation <- getFromNamespace(
    ".qda_space_product_interpretation",
    "NaileR"
  )
  expect_null(product_interpretation(interpretations, "DAI"))
})


test_that("QDA selection-empty status is explicit and non-inferential", {
  instruction <- getFromNamespace(
    ".build_qda_product_interpretation_instruction",
    "NaileR"
  )
  output_instruction <- getFromNamespace(
    ".qda_no_evidence_output_instruction",
    "NaileR"
  )

  reusable <- instruction(
    product_knowledge = "unknown",
    evidence_status = "selection_empty"
  )
  output <- output_instruction(
    output = "End with a profile.",
    evidence_status = "selection_empty",
    isolate_groups = TRUE,
    product_knowledge = "unknown"
  )

  expect_match(reusable, "no sensory characteristics are provided", fixed = TRUE)
  expect_match(reusable, "infer a sensory profile from absent information", fixed = TRUE)
  expect_match(output, "no evidence-based sensory profile", fixed = TRUE)
  expect_match(output, "none", fixed = TRUE)
  expect_false(grepl("End with a profile", output, fixed = TRUE))
})


test_that("QDA generated no-evidence responses are not reusable profiles", {
  data(qda_melons, package = "NaileR")

  testthat::local_mocked_bindings(
    .call_llm_base = function(provider,
                              model,
                              prompt,
                              output,
                              llm_api_options) {
      product <- sub(
        "(?s).*?This prompt addresses only stimulus \\\"([^\\\"]+)\\\".*",
        "\\1",
        prompt,
        perl = TRUE
      )
      response <- if (identical(product, "DAI")) {
        qda_no_evidence_block(product)
      } else {
        qda_no_evidence_block(
          product,
          core = paste(product, "has a supported sensory profile."),
          dominant = "crisp; firm",
          secondary = "none",
          distinctive = paste(product, "is more crisp than average."),
          descriptive = "none"
        )
      }
      data.frame(
        model = model,
        response = response,
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  x <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = TRUE,
    product_knowledge = "unknown",
    model = "mock-model",
    generate = TRUE
  )

  interpretations <- attr(
    x,
    "product_interpretations",
    exact = TRUE
  )
  dai <- interpretations$products[["DAI"]]
  dhl <- interpretations$products[["DHL"]]

  expect_identical(dai$status, "insufficient_evidence")
  expect_identical(dai$evidence_status, "no_available_markers")
  expect_true(is.na(dai$core_profile))
  expect_length(dai$dominant_configuration, 0L)
  expect_identical(dhl$status, "available")
  expect_identical(interpretations$metadata$n_insufficient_evidence, 1L)
  expect_identical(interpretations$metadata$n_available, 5L)

  product_interpretation <- getFromNamespace(
    ".qda_space_product_interpretation",
    "NaileR"
  )
  expect_null(
    product_interpretation(interpretations, "DAI")
  )
  expect_identical(
    product_interpretation(interpretations, "DHL")$status,
    "available"
  )

  updated <- nail_qda_interpretation(
    x,
    product = "DAI",
    core_profile = "Expert-retained profile",
    dominant_configuration = "supported sensory fact",
    print = FALSE
  )
  updated_interpretations <- attr(
    updated,
    "product_interpretations",
    exact = TRUE
  )
  expect_identical(
    updated_interpretations$metadata$n_insufficient_evidence,
    0L
  )
  expect_identical(updated_interpretations$metadata$n_available, 6L)
})


test_that("QDA no-evidence protection survives block selection and overrides", {
  data(qda_melons, package = "NaileR")

  x <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = TRUE,
    default_blocks = "reading",
    prompt_overrides = list(
      reading = "Use only the displayed sensory facts."
    ),
    product_knowledge = "unknown",
    generate = FALSE
  )

  prompt <- nail_prompt(x, select = "DAI", print = FALSE)
  expect_match(
    prompt,
    "Use only the displayed sensory facts",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "no evidence-based sensory profile can be given",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "write `none` for core_profile",
    fixed = TRUE
  )
})
