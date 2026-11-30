make_qda_space_condes_test_object <- function() {
  products <- paste0("choc", 1:6)
  attributes <- c(
    "CocoaF",
    "MilkF",
    "Sweetness",
    "Bitterness",
    "Crunchy",
    "Melting"
  )

  means <- rbind(
    choc1 = c(8.2, 2.0, 3.0, 8.0, 4.0, 3.0),
    choc2 = c(7.2, 2.6, 4.0, 7.0, 7.4, 4.0),
    choc3 = c(3.0, 8.2, 8.0, 2.0, 2.2, 8.0),
    choc4 = c(6.2, 3.2, 3.6, 6.4, 5.0, 3.6),
    choc5 = c(7.6, 3.1, 4.3, 6.0, 8.0, 4.2),
    choc6 = c(4.2, 6.2, 7.0, 3.0, 8.0, 5.2)
  )
  colnames(means) <- attributes

  marker_table <- function(product,
                           rows,
                           product_index) {
    if (length(rows) == 0L) {
      return(
        NaileR:::.empty_qda_marker_table()
      )
    }

    out <- data.frame(
      evidence_id = sprintf(
        "QDAP%03dE%03d",
        product_index,
        seq_along(rows)
      ),
      product = product,
      attribute = vapply(
        rows,
        `[[`,
        character(1),
        "attribute"
      ),
      direction = vapply(
        rows,
        `[[`,
        character(1),
        "direction"
      ),
      coefficient = NA_real_,
      adjusted_mean = vapply(
        rows,
        `[[`,
        numeric(1),
        "mean"
      ),
      p_value = seq(
        0.001,
        0.001 * length(rows),
        length.out = length(rows)
      ),
      v_test = vapply(
        rows,
        function(z) {
          if (z$direction == "higher") 5 else -5
        },
        numeric(1)
      ),
      rank = seq_along(rows),
      stringsAsFactors = FALSE
    )

    out
  }

  profile_rows <- list(
    choc1 = list(
      list(attribute = "CocoaF", direction = "higher", mean = 8.2),
      list(attribute = "Bitterness", direction = "higher", mean = 8.0),
      list(attribute = "MilkF", direction = "lower", mean = 2.0),
      list(attribute = "Sweetness", direction = "lower", mean = 3.0)
    ),
    choc2 = list(
      list(attribute = "CocoaF", direction = "higher", mean = 7.2),
      list(attribute = "Crunchy", direction = "higher", mean = 7.4),
      list(attribute = "MilkF", direction = "lower", mean = 2.6)
    ),
    choc3 = list(
      list(attribute = "MilkF", direction = "higher", mean = 8.2),
      list(attribute = "Sweetness", direction = "higher", mean = 8.0),
      list(attribute = "Melting", direction = "higher", mean = 8.0),
      list(attribute = "CocoaF", direction = "lower", mean = 3.0),
      list(attribute = "Bitterness", direction = "lower", mean = 2.0)
    ),
    choc4 = list(
      list(attribute = "Bitterness", direction = "higher", mean = 6.4),
      list(attribute = "Sweetness", direction = "lower", mean = 3.6)
    ),
    choc5 = list(
      list(attribute = "CocoaF", direction = "higher", mean = 7.6),
      list(attribute = "Crunchy", direction = "higher", mean = 8.0)
    ),
    choc6 = list(
      list(attribute = "Sweetness", direction = "higher", mean = 7.0),
      list(attribute = "Crunchy", direction = "higher", mean = 8.0)
    )
  )

  pp <- list(
    products = stats::setNames(
      lapply(
        seq_along(products),
        function(i) {
          p <- products[[i]]
          markers <- marker_table(
            p,
            profile_rows[[p]],
            i
          )

          list(
            product = p,
            adjusted_means = data.frame(
              attribute = attributes,
              adjusted_mean =
                as.numeric(means[p, ]),
              stringsAsFactors = FALSE
            ),
            retained_markers = markers,
            above_average = markers[
              markers$direction == "higher",
              ,
              drop = FALSE
            ],
            below_average = markers[
              markers$direction == "lower",
              ,
              drop = FALSE
            ],
            metrics = list(
              n_attributes_total =
                length(attributes),
              n_markers_retained =
                nrow(markers)
            )
          )
        }
      ),
      products
    ),
    evidence_registry =
      NaileR:::.empty_qda_marker_table(),
    settings = list(),
    metadata = list()
  )
  class(pp) <- c(
    "nail_qda_product_profiles",
    "list"
  )

  pi <- list(
    products = stats::setNames(
      lapply(
        products,
        function(p) {
          list(
            product = p,
            status = "available",
            source = if (p %in%
                         c("choc3", "choc6")) {
              "expert"
            } else {
              "llm_pass1"
            },
            core_profile = paste(
              "Retained sensory interpretation for",
              p
            ),
            dominant_configuration = c(
              paste("dominant", p)
            ),
            secondary_configuration = c(
              paste("secondary", p)
            ),
            distinctive_interpretation =
              paste("distinctive", p),
            descriptive_name =
              NA_character_,
            evidence_ids =
              pp$products[[p]]$
                retained_markers$
                evidence_id,
            response_key = p,
            raw_block =
              paste("raw", p)
          )
        }
      ),
      products
    ),
    metadata = list(
      n_available = length(products)
    )
  )
  class(pi) <- c(
    "nail_qda_product_interpretations",
    "list"
  )

  x <- list(
    placeholder = TRUE
  )
  attr(x, "product_profiles") <- pp
  attr(x, "product_interpretations") <- pi
  x
}


test_that("qda_space really uses nail_condes latent profiles", {
  qda <- make_qda_space_condes_test_object()

  space <- nail_qda_space(
    qda,
    ncp = 1,
    scale.unit = TRUE,
    min_inertia_pct = 0,
    top_n_var = 6,
    top_n_products = 3,
    generate = FALSE
  )

  evidence <- attr(
    space,
    "qda_space_evidence",
    exact = TRUE
  )
  axis_condes <- attr(
    space,
    "axis_condes",
    exact = TRUE
  )

  expect_s3_class(
    evidence,
    "nail_qda_space_evidence"
  )
  expect_named(
    evidence$axes,
    "Dim1"
  )
  expect_named(
    axis_condes,
    "Dim1"
  )

  condes_profile <- attr(
    axis_condes$Dim1,
    "continuous_profile",
    exact = TRUE
  )

  expect_s3_class(
    condes_profile,
    "nail_condes_continuous_profile"
  )

  expect_identical(
    attr(
      axis_condes$Dim1,
      "condes_settings",
      exact = TRUE
    )$interpretation_mode,
    "latent"
  )

  expect_true(
    is.list(condes_profile$end_profiles)
  )

  structure <- evidence$axes$Dim1$
    sensory_structure

  if (nrow(structure) > 0L) {
    expect_true(all(
      grepl(
        "^CONDQ",
        structure$evidence_id
      )
    ))
  }

  expect_identical(
    evidence$settings$
      axis_characterization,
    "nail_condes_latent"
  )
})


test_that("qda_space prompt is analyst-facing, not implementation-facing", {
  qda <- make_qda_space_condes_test_object()

  space <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    top_n_var = 6,
    top_n_products = 3,
    generate = FALSE
  )

  prompt <- nail_prompt(
    space,
    select = "Dim1",
    print = FALSE
  )

  expect_match(
    prompt,
    "Sensory contrasts defining the dimension",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "Products representing the higher/positive end",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "Product sensory summary",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "Retained sensory interpretation for choc3",
    fixed = TRUE
  )
  expect_match(
    prompt,
    "expert-edited interpretation",
    fixed = TRUE
  )

  expect_false(
    grepl(
      "nail_condes",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "nail_qda",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "Intermediate value",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "End-profile evidence",
      prompt,
      fixed = TRUE
    )
  )
})


test_that("qda_space preserves full condes end profiles outside final prompt", {
  qda <- make_qda_space_condes_test_object()

  space <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )

  axis_condes <- attr(
    space,
    "axis_condes",
    exact = TRUE
  )

  cp <- attr(
    axis_condes$Dim1,
    "continuous_profile",
    exact = TRUE
  )

  expect_true(
    is.data.frame(cp$end_profiles$low)
  )
  expect_true(
    is.data.frame(cp$end_profiles$high)
  )

  prompt <- nail_prompt(
    space,
    select = "Dim1",
    print = FALSE
  )

  expect_false(
    grepl(
      "Above-average value",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "Below-average value",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "Intermediate value",
      prompt,
      fixed = TRUE
    )
  )
})


test_that("qda_space reuses expert-edited product interpretations", {
  qda <- make_qda_space_condes_test_object()

  qda <- nail_qda_interpretation(
    qda,
    product = "choc3",
    core_profile =
      "Expert sensory profile retained for choc3.",
    dominant_configuration =
      c("milky", "sweet"),
    secondary_configuration =
      c("lower cocoa"),
    print = FALSE
  )

  space <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    top_n_products = 3,
    generate = FALSE
  )

  prompt <- nail_prompt(
    space,
    select = "Dim1",
    print = FALSE
  )

  expect_match(
    prompt,
    "Expert sensory profile retained for choc3.",
    fixed = TRUE
  )
  expect_false(
    grepl(
      "Dominant configuration:",
      prompt,
      fixed = TRUE
    )
  )
  expect_false(
    grepl(
      "Secondary configuration:",
      prompt,
      fixed = TRUE
    )
  )
  expect_match(
    prompt,
    "expert-edited interpretation",
    fixed = TRUE
  )
})


test_that("qda_space does not alter canonical QDA product profiles", {
  qda <- make_qda_space_condes_test_object()

  before <- attr(
    qda,
    "product_profiles",
    exact = TRUE
  )

  space <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )

  expect_identical(
    attr(
      space,
      "product_profiles",
      exact = TRUE
    ),
    before
  )
})


test_that("qda_space final generation calls LLM only at the axis stage", {
  qda <- make_qda_space_condes_test_object()
  call_count <- 0L

  testthat::local_mocked_bindings(
    .call_llm_base = function(
        provider,
        model,
        prompt,
        output,
        llm_api_options) {
      call_count <<- call_count + 1L

      data.frame(
        model = model,
        response =
          "Final sensory interpretation of Dim1.",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  warnings <- character()
  space <- withCallingHandlers(
    nail_qda_space(
      qda,
      ncp = 1,
      min_inertia_pct = 0,
      generate = TRUE,
      model = "mock-model"
    ),
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )

  # nail_condes() is always generate = FALSE internally,
  # so only the final axis interpretation calls the backend.
  expect_identical(
    call_count,
    1L
  )
  expect_length(warnings, 1L)
  expect_match(
    warnings[[1L]],
    "original QDA and PCA/CONDES statistical evidence",
    fixed = TRUE
  )

  expect_identical(
    nail_response(
      space,
      select = "Dim1",
      print = FALSE
    ),
    "Final sensory interpretation of Dim1."
  )
})


test_that("qda_space does not warn for expert-only interpretations", {
  qda <- make_qda_space_condes_test_object()
  interpretations <- attr(
    qda,
    "product_interpretations",
    exact = TRUE
  )
  interpretations$products <- lapply(
    interpretations$products,
    function(item) {
      item$source <- "expert"
      item
    }
  )
  attr(qda, "product_interpretations") <- interpretations

  testthat::local_mocked_bindings(
    .call_llm_base = function(
        provider,
        model,
        prompt,
        output,
        llm_api_options) {
      data.frame(
        model = model,
        response = "Final sensory interpretation of Dim1.",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  expect_no_warning(
    nail_qda_space(
      qda,
      ncp = 1,
      min_inertia_pct = 0,
      generate = TRUE,
      model = "mock-model"
    )
  )
})


test_that("qda_space does not warn without reusable interpretations", {
  qda <- make_qda_space_condes_test_object()
  interpretations <- attr(
    qda,
    "product_interpretations",
    exact = TRUE
  )
  interpretations$products <- lapply(
    interpretations$products,
    function(item) {
      item$status <- "not_generated"
      item$core_profile <- NA_character_
      item
    }
  )
  attr(qda, "product_interpretations") <- interpretations

  testthat::local_mocked_bindings(
    .call_llm_base = function(
        provider,
        model,
        prompt,
        output,
        llm_api_options) {
      data.frame(
        model = model,
        response = "Final sensory interpretation of Dim1.",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  expect_no_warning(
    nail_qda_space(
      qda,
      ncp = 1,
      min_inertia_pct = 0,
      generate = TRUE,
      model = "mock-model"
    )
  )
})


test_that("qda_space defaults to a scaled PCA in rebuilt workflow", {
  qda <- make_qda_space_condes_test_object()

  space <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )

  evidence <- attr(
    space,
    "qda_space_evidence",
    exact = TRUE
  )

  expect_true(
    isTRUE(evidence$settings$scale_unit)
  )
})


test_that("qda_space rejects invalid input and non-finite or constant profiles", {
  qda <- make_qda_space_condes_test_object()

  expect_error(
    nail_qda_space(qda, ncp = 0, generate = FALSE),
    "ncp.*integer >= 1"
  )

  constant_qda <- qda
  constant_profiles <- attr(
    constant_qda,
    "product_profiles",
    exact = TRUE
  )
  constant_profiles$products <- lapply(
    constant_profiles$products,
    function(item) {
      item$adjusted_means$adjusted_mean[
        item$adjusted_means$attribute == "CocoaF"
      ] <- 1
      item
    }
  )
  attr(constant_qda, "product_profiles") <- constant_profiles

  expect_error(
    nail_qda_space(constant_qda, generate = FALSE),
    "constant sensory attribute"
  )

  nonfinite_qda <- qda
  nonfinite_profiles <- attr(
    nonfinite_qda,
    "product_profiles",
    exact = TRUE
  )
  nonfinite_profiles$products[[1L]]$adjusted_means$adjusted_mean[[1L]] <- NA_real_
  attr(nonfinite_qda, "product_profiles") <- nonfinite_profiles

  expect_error(
    nail_qda_space(nonfinite_qda, generate = FALSE),
    "non-finite"
  )

  invalid_name_qda <- qda
  invalid_name_profiles <- attr(
    invalid_name_qda,
    "product_profiles",
    exact = TRUE
  )
  names(invalid_name_profiles$products)[[1L]] <- ""
  attr(invalid_name_qda, "product_profiles") <- invalid_name_profiles

  expect_error(
    nail_qda_space(invalid_name_qda, generate = FALSE),
    "invalid product names"
  )
})


test_that("qda_space documents no retained axes and the accessor contract", {
  qda <- make_qda_space_condes_test_object()

  space <- nail_qda_space(
    qda,
    ncp = 2,
    min_inertia_pct = 100,
    generate = FALSE
  )
  evidence <- nail_evidence(space)

  expect_true(is.character(space))
  expect_identical(evidence$retained_axes, integer(0))
  expect_length(evidence$axes, 0L)
  expect_identical(evidence$metadata$n_retained_axes, 0L)
  expect_match(
    nail_prompt(space, print = FALSE),
    "No PCA dimension reached the minimum inertia threshold",
    fixed = TRUE
  )
  expect_error(
    nail_response(space, print = FALSE),
    "No LLM response is available"
  )
})


test_that("qda_space caps ncp and supports a single dimension", {
  qda <- make_qda_space_condes_test_object()

  capped <- nail_qda_space(
    qda,
    ncp = 99,
    min_inertia_pct = 0,
    generate = FALSE
  )
  capped_evidence <- nail_evidence(capped)

  expect_identical(capped_evidence$settings$ncp_requested, 99L)
  expect_identical(capped_evidence$settings$ncp_computed, 5L)
  expect_length(capped_evidence$retained_axes, 5L)

  one_axis <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )
  one_axis_evidence <- nail_evidence(one_axis)

  expect_identical(one_axis_evidence$settings$ncp_computed, 1L)
  expect_identical(one_axis_evidence$retained_axes, 1L)
  expect_named(one_axis_evidence$axes, "Dim1")
})


test_that("qda_space classifies reinforcing, conflicting and additional markers", {
  markers <- data.frame(
    attribute = c("CocoaF", "MilkF", "Crunchy"),
    direction = c("higher", "lower", "higher"),
    stringsAsFactors = FALSE
  )
  associations <- data.frame(
    variable = c("CocoaF", "MilkF"),
    correlation = c(0.8, 0.8),
    stringsAsFactors = FALSE
  )

  roles <- NaileR:::.qda_space_classify_product_markers(
    markers = markers,
    axis_associations = associations,
    side = "positive",
    top_n_profile_markers = 5
  )

  expect_identical(roles$reinforcing$attribute, "CocoaF")
  expect_identical(roles$conflicting$attribute, "MilkF")
  expect_identical(roles$additional$attribute, "Crunchy")
})


test_that("qda_space accepts canonical and historical adjusted-mean inputs", {
  qda <- make_qda_space_condes_test_object()

  canonical <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )
  canonical_evidence <- nail_evidence(canonical)

  adjusted_means <- canonical_evidence$adjusted_means
  raw_decat <- list(adjmean = adjusted_means)
  historical <- nail_qda_space(
    raw_decat,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )
  historical_evidence <- nail_evidence(historical)

  expect_identical(
    historical_evidence$settings$input_source,
    "raw_decat_adjmean"
  )
  expect_identical(
    historical_evidence$metadata$n_products,
    canonical_evidence$metadata$n_products
  )
  expect_identical(
    historical_evidence$metadata$n_attributes,
    canonical_evidence$metadata$n_attributes
  )
})


test_that("qda_space exposes backend failure without changing statistical evidence", {
  qda <- make_qda_space_condes_test_object()
  before <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    generate = FALSE
  )
  before_evidence <- nail_evidence(before)

  testthat::local_mocked_bindings(
    .call_llm_base = function(...) {
      stop("mock backend unavailable", call. = FALSE)
    },
    .package = "NaileR"
  )

  expect_error(
    suppressWarnings(
      nail_qda_space(
        qda,
        ncp = 1,
        min_inertia_pct = 0,
        generate = TRUE,
        model = "mock-model"
      )
    ),
    "mock backend unavailable"
  )
  expect_identical(before_evidence$metadata$n_products, 6L)
  expect_identical(before_evidence$metadata$n_attributes, 6L)
})


test_that("qda_space warns only when a selected extreme reuses llm_pass1", {
  qda <- make_qda_space_condes_test_object()
  preview <- nail_qda_space(
    qda,
    ncp = 1,
    min_inertia_pct = 0,
    top_n_products = 1,
    generate = FALSE
  )
  preview_evidence <- nail_evidence(preview)
  selected <- unlist(
    lapply(
      preview_evidence$axes$Dim1$products,
      names
    ),
    use.names = FALSE
  )
  nonselected <- setdiff(
    names(attr(qda, "product_interpretations", exact = TRUE)$products),
    selected
  )[[1L]]

  interpretations <- attr(
    qda,
    "product_interpretations",
    exact = TRUE
  )
  interpretations$products <- lapply(
    interpretations$products,
    function(item) {
      item$source <- "expert"
      item
    }
  )
  interpretations$products[[nonselected]]$source <- "llm_pass1"
  attr(qda, "product_interpretations") <- interpretations

  testthat::local_mocked_bindings(
    .call_llm_base = function(
        provider,
        model,
        prompt,
        output,
        llm_api_options) {
      data.frame(
        model = model,
        response = "Final sensory interpretation of Dim1.",
        stringsAsFactors = FALSE
      )
    },
    .package = "NaileR"
  )

  expect_no_warning(
    nail_qda_space(
      qda,
      ncp = 1,
      min_inertia_pct = 0,
      top_n_products = 1,
      generate = TRUE,
      model = "mock-model"
    )
  )
})
