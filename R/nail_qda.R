#' @importFrom stats as.formula terms median setNames
#' @importFrom SensoMineR decat

# ===========================================================================
# Validation
# ===========================================================================

validate_qda_inputs <- function(dataset, formul, firstvar, lastvar,
                                isolate.groups, drop.negative,
                                proba, generate, sample.pct, sample.method,
                                prompt_style, product_knowledge) {
  if (!is.data.frame(dataset)) {
    stop("`dataset` must be a data frame.", call. = FALSE)
  }

  if (ncol(dataset) < 2L) {
    stop("`dataset` must contain at least two columns.", call. = FALSE)
  }

  assert_index_range(firstvar, lastvar, ncol(dataset))
  assert_proportion(proba, "proba")
  assert_proportion(sample.pct, "sample.pct")
  if (!sample.method %in% c("stratified", "top")) {
    stop("`sample.method` must be one of: 'stratified', 'top'.", call. = FALSE)
  }
  assert_single_logical(isolate.groups, "isolate.groups")
  assert_single_logical(drop.negative, "drop.negative")
  assert_single_logical(generate, "generate")

  if (!prompt_style %in% c("detailed", "compact")) {
    stop("`prompt_style` must be one of: 'detailed', 'compact'.", call. = FALSE)
  }

  if (!product_knowledge %in% c("known", "unknown")) {
    stop("`product_knowledge` must be one of: 'known', 'unknown'.", call. = FALSE)
  }

  if (missing(formul) || is.null(formul) ||
      !nzchar(trimws(paste(formul, collapse = " ")))) {
    stop("`formul` must be provided and non-empty.", call. = FALSE)
  }

  formula_obj <- tryCatch(
    stats::as.formula(paste(formul, collapse = " ")),
    error = function(e) {
      stop("`formul` could not be parsed as a valid formula.", call. = FALSE)
    }
  )

  rhs_terms <- attr(stats::terms(formula_obj), "term.labels")

  if (length(rhs_terms) < 1L) {
    stop("`formul` must contain at least one right-hand-side term.", call. = FALSE)
  }

  product_var <- trimws(rhs_terms[1L])

  if (!product_var %in% colnames(dataset)) {
    stop(
      sprintf(
        "The first right-hand-side term in `formul` ('%s') was not found in `dataset`.",
        product_var
      ),
      call. = FALSE
    )
  }

  product_col <- dataset[[product_var]]
  if (!is.factor(product_col)) {
    product_col <- as.factor(product_col)
  }

  if (nlevels(product_col) < 2L) {
    stop(
      sprintf(
        "The product factor '%s' must have at least 2 levels.",
        product_var
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


validate_qda_default_blocks <- function(default_blocks) {
  allowed <- c("reading", "interpretation", "local_task")

  if (!is.character(default_blocks) || anyNA(default_blocks)) {
    stop(
      "`default_blocks` must be a character vector containing only: reading, interpretation, local_task.",
      call. = FALSE
    )
  }

  unknown <- setdiff(default_blocks, allowed)
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        "Unknown QDA default block(s): %s. Allowed blocks are: %s.",
        paste(sprintf("'%s'", unknown), collapse = ", "),
        paste(allowed, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(default_blocks)) {
    stop("`default_blocks` must not contain duplicated block names.", call. = FALSE)
  }

  default_blocks
}


validate_qda_prompt_overrides <- function(prompt_overrides, default_blocks) {
  if (is.null(prompt_overrides)) {
    return(NULL)
  }

  if (!is.list(prompt_overrides) || length(prompt_overrides) == 0L) {
    stop(
      "`prompt_overrides` must be NULL or a non-empty named list.",
      call. = FALSE
    )
  }

  block_names <- names(prompt_overrides)
  if (is.null(block_names) || anyNA(block_names) ||
      any(!nzchar(trimws(block_names)))) {
    stop(
      "`prompt_overrides` must be a named list with non-empty names.",
      call. = FALSE
    )
  }

  if (anyDuplicated(block_names)) {
    stop(
      "`prompt_overrides` must not contain duplicated block names.",
      call. = FALSE
    )
  }

  allowed <- c("reading", "interpretation")
  unknown <- setdiff(block_names, allowed)
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        "Unknown QDA prompt override block(s): %s. Allowed blocks are: %s.",
        paste(sprintf("'%s'", unknown), collapse = ", "),
        paste(allowed, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  valid_text <- vapply(
    prompt_overrides,
    function(value) {
      is.character(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        nzchar(trimws(value))
    },
    logical(1)
  )
  if (any(!valid_text)) {
    invalid <- names(prompt_overrides)[!valid_text]
    stop(
      sprintf(
        "QDA prompt overrides must be non-empty single character strings: %s.",
        paste(sprintf("'%s'", invalid), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  disabled <- setdiff(block_names, default_blocks)
  if (length(disabled) > 0L) {
    stop(
      sprintf(
        "QDA prompt override(s) target disabled default block(s): %s.",
        paste(sprintf("'%s'", disabled), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  prompt_overrides
}


# ===========================================================================
# Mechanical helpers
# ===========================================================================

.standardize_qda_result_names <- function(df) {
  if (is.null(df) || ncol(df) == 0L) {
    return(df)
  }

  nms <- colnames(df)
  nms[nms %in% c("Adjust.mean", "Adjust mean")] <- "Adjust mean"
  nms[nms %in% c("P-value", "P.value", "p.value")] <- "p.value"
  nms[nms %in% c("Vtest", "v.test")] <- "v.test"
  nms[nms %in% c("Coefficient", "Coeff")] <- "Coeff"
  colnames(df) <- nms
  df
}


.extract_qda_product_variable <- function(formul) {
  formula_obj <- stats::as.formula(paste(formul, collapse = " "))
  rhs_terms <- attr(stats::terms(formula_obj), "term.labels")
  trimws(rhs_terms[1L])
}


.qda_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}


.empty_qda_marker_table <- function() {
  data.frame(
    evidence_id = character(0),
    product = character(0),
    attribute = character(0),
    direction = character(0),
    coefficient = numeric(0),
    adjusted_mean = numeric(0),
    p_value = numeric(0),
    v_test = numeric(0),
    rank = integer(0),
    stringsAsFactors = FALSE
  )
}


.order_qda_markers <- function(markers) {
  if (!is.data.frame(markers) || nrow(markers) == 0L) {
    return(markers)
  }

  p <- markers$p_value
  p[!is.finite(p)] <- Inf

  v <- abs(markers$v_test)
  v[!is.finite(v)] <- -Inf

  attribute <- as.character(markers$attribute)
  attribute[is.na(attribute)] <- ""

  markers[
    order(p, -v, attribute, na.last = TRUE),
    ,
    drop = FALSE
  ]
}


.qda_adjusted_means_for_product <- function(adjmean,
                                             product_name,
                                             attribute_names) {
  values <- rep(NA_real_, length(attribute_names))

  if (is.data.frame(adjmean) &&
      nrow(adjmean) > 0L &&
      product_name %in% rownames(adjmean)) {
    common <- intersect(attribute_names, colnames(adjmean))
    if (length(common) > 0L) {
      row <- adjmean[product_name, common, drop = FALSE]
      values[match(common, attribute_names)] <- vapply(
        row,
        function(x) .qda_numeric(x)[1L],
        numeric(1)
      )
    }
  }

  data.frame(
    attribute = attribute_names,
    adjusted_mean = values,
    stringsAsFactors = FALSE
  )
}


.qda_markers_for_product <- function(res_cd,
                                     product_name,
                                     product_index,
                                     proba) {
  if (!"quanti" %in% names(res_cd) ||
      is.null(res_cd$quanti[[product_name]])) {
    return(.empty_qda_marker_table())
  }

  raw <- as.data.frame(res_cd$quanti[[product_name]])
  raw <- .standardize_qda_result_names(raw)

  if (nrow(raw) == 0L) {
    return(.empty_qda_marker_table())
  }

  attribute <- rownames(raw)
  if (is.null(attribute) || any(!nzchar(attribute))) {
    attribute <- as.character(seq_len(nrow(raw)))
  }

  get_num <- function(name) {
    if (!name %in% names(raw)) {
      return(rep(NA_real_, nrow(raw)))
    }
    .qda_numeric(raw[[name]])
  }

  coefficient <- get_num("Coeff")
  adjusted_mean <- get_num("Adjust mean")
  p_value <- get_num("p.value")
  v_test <- get_num("v.test")

  keep <- rep(TRUE, nrow(raw))
  finite_p <- is.finite(p_value)
  keep[finite_p] <- p_value[finite_p] <= proba

  direction <- ifelse(
    is.finite(v_test) & v_test > 0,
    "higher",
    ifelse(
      is.finite(v_test) & v_test < 0,
      "lower",
      ifelse(
        is.finite(coefficient) & coefficient > 0,
        "higher",
        ifelse(
          is.finite(coefficient) & coefficient < 0,
          "lower",
          "undetermined"
        )
      )
    )
  )

  markers <- data.frame(
    evidence_id = rep(NA_character_, nrow(raw)),
    product = rep(product_name, nrow(raw)),
    attribute = as.character(attribute),
    direction = direction,
    coefficient = coefficient,
    adjusted_mean = adjusted_mean,
    p_value = p_value,
    v_test = v_test,
    rank = rep(NA_integer_, nrow(raw)),
    stringsAsFactors = FALSE
  )

  markers <- markers[keep, , drop = FALSE]
  markers <- .order_qda_markers(markers)

  if (nrow(markers) == 0L) {
    return(.empty_qda_marker_table())
  }

  markers$rank <- seq_len(nrow(markers))
  markers$evidence_id <- sprintf(
    "QDAP%03dE%03d",
    as.integer(product_index),
    markers$rank
  )
  rownames(markers) <- NULL
  markers
}


.build_product_profiles_qda <- function(res_cd,
                                        dataset,
                                        formul,
                                        firstvar,
                                        lastvar,
                                        proba) {
  attribute_names <- colnames(dataset)[seq.int(firstvar, lastvar)]
  product_variable <- .extract_qda_product_variable(formul)

  adjmean <- if (!is.null(res_cd$adjmean)) {
    as.data.frame(res_cd$adjmean)
  } else {
    data.frame()
  }

  product_names <- rownames(adjmean)
  product_names <- product_names[
    !is.na(product_names) & nzchar(product_names)
  ]

  quanti_names <- if ("quanti" %in% names(res_cd)) {
    names(res_cd$quanti)
  } else {
    character(0)
  }
  quanti_names <- quanti_names[
    !is.na(quanti_names) & nzchar(quanti_names)
  ]

  product_names <- unique(c(product_names, quanti_names))

  if (length(product_names) == 0L) {
    source_products <- unique(as.character(dataset[[product_variable]]))
    source_products <- source_products[
      !is.na(source_products) & nzchar(source_products)
    ]
    product_names <- source_products
  }

  if (length(product_names) == 0L) {
    stop(
      "No products could be identified from the QDA result.",
      call. = FALSE
    )
  }

  products <- stats::setNames(
    vector("list", length(product_names)),
    product_names
  )

  registry_parts <- vector("list", length(product_names))

  for (i in seq_along(product_names)) {
    product_name <- product_names[[i]]

    adjusted_means <- .qda_adjusted_means_for_product(
      adjmean = adjmean,
      product_name = product_name,
      attribute_names = attribute_names
    )

    markers <- .qda_markers_for_product(
      res_cd = res_cd,
      product_name = product_name,
      product_index = i,
      proba = proba
    )

    above <- markers[
      markers$direction == "higher",
      ,
      drop = FALSE
    ]
    below <- markers[
      markers$direction == "lower",
      ,
      drop = FALSE
    ]

    products[[product_name]] <- list(
      product = product_name,
      adjusted_means = adjusted_means,
      retained_markers = markers,
      above_average = above,
      below_average = below,
      metrics = list(
        n_attributes_total = as.integer(length(attribute_names)),
        n_markers_retained = as.integer(nrow(markers)),
        n_above_average = as.integer(nrow(above)),
        n_below_average = as.integer(nrow(below))
      )
    )

    registry_parts[[i]] <- markers
  }

  non_empty <- registry_parts[
    vapply(registry_parts, nrow, integer(1)) > 0L
  ]

  evidence_registry <- if (length(non_empty) == 0L) {
    .empty_qda_marker_table()
  } else {
    do.call(rbind, non_empty)
  }
  rownames(evidence_registry) <- NULL

  out <- list(
    products = products,
    evidence_registry = evidence_registry,
    settings = list(
      formula = paste(formul, collapse = " "),
      product_variable = product_variable,
      firstvar = as.integer(firstvar),
      lastvar = as.integer(lastvar),
      proba = proba
    ),
    metadata = list(
      schema = "NaileR::qda_product_profiles",
      schema_version = "1.0.0",
      n_products = as.integer(length(products)),
      n_attributes = as.integer(length(attribute_names)),
      n_retained_evidence = as.integer(nrow(evidence_registry)),
      evidence_source = "SensoMineR::decat"
    )
  )

  class(out) <- c("nail_qda_product_profiles", "list")
  out
}


.is_product_profiles_qda <- function(x) {
  inherits(x, "nail_qda_product_profiles") &&
    is.list(x) &&
    is.list(x$products) &&
    is.data.frame(x$evidence_registry) &&
    is.list(x$settings) &&
    is.list(x$metadata)
}


.validate_product_profiles_qda <- function(x) {
  if (!.is_product_profiles_qda(x)) {
    stop("Invalid QDA `product_profiles` object.", call. = FALSE)
  }

  product_names <- names(x$products)
  if (length(product_names) == 0L ||
      is.null(product_names) ||
      anyNA(product_names) ||
      any(!nzchar(product_names)) ||
      anyDuplicated(product_names)) {
    stop(
      "`product_profiles$products` must be a non-empty uniquely named list.",
      call. = FALSE
    )
  }

  required_marker_cols <- names(.empty_qda_marker_table())

  for (product_name in product_names) {
    item <- x$products[[product_name]]

    if (!is.list(item) ||
        !is.data.frame(item$adjusted_means) ||
        !is.data.frame(item$retained_markers) ||
        !is.data.frame(item$above_average) ||
        !is.data.frame(item$below_average)) {
      stop(
        paste0(
          "Product '", product_name,
          "' contains an invalid QDA profile."
        ),
        call. = FALSE
      )
    }

    if (length(setdiff(required_marker_cols, names(item$retained_markers))) > 0L) {
      stop(
        paste0(
          "Product '", product_name,
          "' contains an incomplete retained-marker table."
        ),
        call. = FALSE
      )
    }
  }

  if (anyDuplicated(x$evidence_registry$evidence_id)) {
    stop(
      "`product_profiles$evidence_registry$evidence_id` must be unique.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# ===========================================================================
# Deprecated compatibility view
# ===========================================================================

.profile_strength_label <- function(vtests) {
  if (length(vtests) == 0L) {
    return("weak")
  }

  med <- stats::median(abs(vtests), na.rm = TRUE)

  if (!is.finite(med)) {
    return("weak")
  }
  if (med >= 5) {
    return("strong")
  }
  if (med >= 3) {
    return("moderate")
  }
  "weak"
}


.build_profile_summary_compat_qda <- function(product_profiles,
                                              drop.negative = FALSE,
                                              top_n = 5L) {
  .validate_product_profiles_qda(product_profiles)

  out <- lapply(product_profiles$products, function(item) {
    above <- utils::head(
      item$above_average$attribute,
      top_n
    )

    below <- if (isTRUE(drop.negative)) {
      character(0)
    } else {
      utils::head(
        item$below_average$attribute,
        top_n
      )
    }

    list(
      above = above,
      below = below,
      n_sig = nrow(item$retained_markers),
      # Compatibility only. This field is deliberately absent from the
      # canonical product_profiles object and will disappear when
      # nail_qda_space() is rebuilt.
      profile_strength = .profile_strength_label(
        item$retained_markers$v_test
      )
    )
  })

  names(out) <- names(product_profiles$products)
  out
}


# ===========================================================================
# Prompt-selection evidence
# ===========================================================================

.select_qda_markers <- function(markers,
                                sample_pct,
                                drop_negative,
                                sample_method = c("stratified", "top")) {
  sample_method <- match.arg(sample_method)

  if (!is.data.frame(markers) || nrow(markers) == 0L) {
    return(.empty_qda_marker_table())
  }

  ordered <- .order_qda_markers(markers)

  eligible <- if (isTRUE(drop_negative)) {
    ordered[
      ordered$direction != "lower",
      ,
      drop = FALSE
    ]
  } else {
    ordered
  }

  n_available <- nrow(eligible)

  if (n_available == 0L || sample_pct <= 0) {
    return(eligible[0, , drop = FALSE])
  }

  n_keep <- if (sample_pct >= 1) {
    n_available
  } else {
    ceiling(n_available * sample_pct)
  }

  n_keep <- min(n_keep, n_available)

  if (n_keep >= n_available) {
    return(eligible)
  }

  if (identical(sample_method, "top")) {
    return(
      eligible[
        seq_len(n_keep),
        ,
        drop = FALSE
      ]
    )
  }

  # With one or two available slots, preserve the statistical backbone only.
  # Exploration becomes useful once at least three markers can be displayed.
  if (n_keep <= 2L) {
    return(
      eligible[
        seq_len(n_keep),
        ,
        drop = FALSE
      ]
    )
  }

  # Anchor + exploration strategy.
  # Around 60% of the available prompt slots are reserved for the strongest
  # retained markers. The remaining slots explore lower-ranked retained
  # evidence without jumping automatically to the tail of the distribution.
  n_anchor <- min(
    n_keep - 1L,
    max(2L, ceiling(0.60 * n_keep))
  )
  n_explore <- n_keep - n_anchor

  anchor_idx <- seq_len(n_anchor)
  remaining_idx <- setdiff(seq_len(n_available), anchor_idx)
  explore_idx <- integer(0)

  # If the statistical backbone contains only one direction and the opposite
  # direction exists, reserve one exploration slot for its strongest retained
  # marker. This adds a potentially important sensory nuance without replacing
  # any anchor evidence.
  if (!isTRUE(drop_negative) && n_explore > 0L) {
    anchor_directions <- unique(as.character(eligible$direction[anchor_idx]))
    available_directions <- intersect(
      c("higher", "lower"),
      unique(as.character(eligible$direction))
    )
    missing_directions <- setdiff(
      available_directions,
      anchor_directions
    )

    if (length(missing_directions) > 0L) {
      opposite_idx <- which(
        eligible$direction %in% missing_directions &
          seq_len(n_available) %in% remaining_idx
      )[1L]

      if (length(opposite_idx) > 0L && !is.na(opposite_idx)) {
        explore_idx <- c(explore_idx, opposite_idx)
      }
    }
  }

  slots_left <- n_explore - length(explore_idx)

  if (slots_left > 0L) {
    exploration_pool <- setdiff(remaining_idx, explore_idx)

    if (length(exploration_pool) <= slots_left) {
      explore_idx <- c(explore_idx, exploration_pool)
    } else {
      # Select internal quantiles of the remaining ranked evidence. Using
      # internal rather than endpoint quantiles avoids automatically selecting
      # the weakest retained marker simply because stratification is requested.
      probs <- seq_len(slots_left) / (slots_left + 1)
      pool_positions <- unique(as.integer(round(
        1 + probs * (length(exploration_pool) - 1)
      )))
      pool_positions <- pmax(1L, pmin(length(exploration_pool), pool_positions))

      # Rounding can occasionally collapse two positions. Complete the set
      # deterministically with the strongest still-unselected pool positions.
      if (length(pool_positions) < slots_left) {
        missing_positions <- setdiff(
          seq_along(exploration_pool),
          pool_positions
        )
        pool_positions <- c(
          pool_positions,
          utils::head(
            missing_positions,
            slots_left - length(pool_positions)
          )
        )
      }

      explore_idx <- c(
        explore_idx,
        exploration_pool[
          sort(unique(pool_positions))[seq_len(slots_left)]
        ]
      )
    }
  }

  selected_idx <- sort(unique(c(anchor_idx, explore_idx)))

  # Defensive completion: preserve exactly n_keep markers if an edge case in
  # index construction ever leaves an empty slot.
  if (length(selected_idx) < n_keep) {
    completion <- setdiff(seq_len(n_available), selected_idx)
    selected_idx <- c(
      selected_idx,
      utils::head(completion, n_keep - length(selected_idx))
    )
  }

  selected_idx <- sort(unique(selected_idx))[seq_len(n_keep)]
  selected <- eligible[selected_idx, , drop = FALSE]
  selected <- .order_qda_markers(selected)
  rownames(selected) <- NULL
  selected
}


.build_interpretation_evidence_qda <- function(product_profiles,
                                               sample_pct = 1,
                                               drop_negative = FALSE,
                                               sample_method = c(
                                                 "stratified",
                                                 "top"
                                               )) {
  sample_method <- match.arg(sample_method)
  .validate_product_profiles_qda(product_profiles)

  product_names <- names(product_profiles$products)
  products <- stats::setNames(
    vector("list", length(product_names)),
    product_names
  )

  selected_ids <- character(0)

  for (product_name in product_names) {
    profile <- product_profiles$products[[product_name]]
    markers <- profile$retained_markers

    selected <- .select_qda_markers(
      markers = markers,
      sample_pct = sample_pct,
      drop_negative = drop_negative,
      sample_method = sample_method
    )

    negative_ids <- markers$evidence_id[
      markers$direction == "lower"
    ]

    n_eligible <- if (isTRUE(drop_negative)) {
      sum(markers$direction != "lower")
    } else {
      nrow(markers)
    }

    status <- if (nrow(markers) == 0L) {
      "no_available_markers"
    } else if (n_eligible == 0L) {
      "no_eligible_markers"
    } else if (nrow(selected) == 0L) {
      "selection_empty"
    } else {
      "ready"
    }

    products[[product_name]] <- list(
      product = product_name,
      status = status,
      selected_markers = selected,
      selected_evidence_ids = selected$evidence_id,
      excluded_negative_evidence_ids = if (isTRUE(drop_negative)) {
        negative_ids
      } else {
        character(0)
      },
      metrics = list(
        n_markers_available = as.integer(nrow(markers)),
        n_markers_eligible = as.integer(n_eligible),
        n_markers_selected = as.integer(nrow(selected)),
        n_negative_available = as.integer(
          sum(markers$direction == "lower")
        ),
        n_negative_excluded_by_policy = as.integer(
          if (isTRUE(drop_negative)) length(negative_ids) else 0L
        )
      )
    )

    selected_ids <- c(
      selected_ids,
      products[[product_name]]$selected_evidence_ids
    )
  }

  registry <- product_profiles$evidence_registry

  selected_registry <- if (length(selected_ids) == 0L) {
    registry[0, , drop = FALSE]
  } else {
    positions <- match(selected_ids, registry$evidence_id)

    if (anyNA(positions)) {
      stop(
        "Internal error: selected QDA evidence is absent from the central registry.",
        call. = FALSE
      )
    }

    registry[positions, , drop = FALSE]
  }

  rownames(selected_registry) <- NULL

  out <- list(
    products = products,
    selected_evidence_registry = selected_registry,
    settings = list(
      sample_pct = sample_pct,
      sample_method = sample_method,
      drop_negative = drop_negative,
      selection_rule = if (identical(sample_method, "top")) {
        paste(
          "Order deterministic retained markers by p.value, absolute v.test,",
          "and attribute name; retain the strongest ceiling(n * sample.pct)",
          "markers after applying the negative-marker policy."
        )
      } else {
        paste(
          "Order deterministic retained markers by p.value, absolute v.test,",
          "and attribute name; retain ceiling(n * sample.pct) markers using",
          "an anchor + exploration strategy. Around 60% of the prompt slots",
          "preserve the strongest retained markers, while the remaining slots",
          "sample lower-ranked retained evidence. If the anchor contains only",
          "one direction, prioritize the strongest opposite-direction marker",
          "as exploratory evidence when available."
        )
      },
      zero_proportion_rule = "A zero proportion selects no marker.",
      full_proportion_rule = "A proportion of one selects every eligible marker."
    ),
    metadata = list(
      schema = "NaileR::qda_interpretation_evidence",
      schema_version = "1.0.0",
      n_products = as.integer(length(products)),
      n_selected_evidence = as.integer(nrow(selected_registry)),
      n_ready_products = as.integer(sum(vapply(
        products,
        function(x) identical(x$status, "ready"),
        logical(1)
      )))
    )
  )

  class(out) <- c("nail_qda_interpretation_evidence", "list")
  out
}


# ===========================================================================
# Semantic-facing factual evidence
# ===========================================================================

.qda_display_label <- function(x) {
  x <- as.character(x)[1L]

  if (length(x) == 0L || is.na(x)) {
    return("<missing>")
  }

  x <- gsub("[._]+", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}


.qda_format_number <- function(x, digits = 2L) {
  value <- suppressWarnings(as.numeric(x)[1L])

  if (length(value) == 0L || !is.finite(value)) {
    return("NA")
  }

  formatC(
    value,
    digits = digits,
    format = "f"
  )
}


.qda_format_p <- function(x) {
  value <- suppressWarnings(as.numeric(x)[1L])

  if (length(value) == 0L || !is.finite(value)) {
    return("NA")
  }

  if (value < 0.001) {
    return("<0.001")
  }

  formatC(
    value,
    digits = 3L,
    format = "f"
  )
}


.qda_marker_fact <- function(row) {
  direction_word <- if (identical(row$direction, "higher")) {
    "HIGHER"
  } else if (identical(row$direction, "lower")) {
    "LOWER"
  } else {
    "DIFFERENT"
  }

  paste0(
    'Attribute "', .qda_display_label(row$attribute), '" is ',
    direction_word,
    " than for the average product ",
    "(adjusted mean=", .qda_format_number(row$adjusted_mean),
    "; v.test=", .qda_format_number(row$v_test),
    "; p.value=", .qda_format_p(row$p_value),
    ")."
  )
}


.build_semantic_facing_evidence_qda <- function(interpretation_evidence,
                                                product_knowledge = c(
                                                  "known",
                                                  "unknown"
                                                )) {
  product_knowledge <- match.arg(product_knowledge)

  product_names <- names(interpretation_evidence$products)
  products <- stats::setNames(
    vector("list", length(product_names)),
    product_names
  )

  unit <- if (product_knowledge == "known") {
    "Product"
  } else {
    "Stimulus"
  }

  total_facts <- 0L

  for (product_name in product_names) {
    selected <- interpretation_evidence$products[[product_name]]
    markers <- selected$selected_markers

    if (nrow(markers) == 0L) {
      facts <- data.frame(
        evidence_id = character(0),
        attribute = character(0),
        direction = character(0),
        text = character(0),
        stringsAsFactors = FALSE
      )

      status_text <- switch(
        selected$status,
        no_available_markers = "No sensory characteristics are provided for this item. Do not infer a sensory profile from absent information.",
        no_eligible_markers = "No sensory characteristics are provided for this item. Do not infer a sensory profile from absent information.",
        selection_empty = "No sensory characteristics are provided for this item. Do not infer a sensory profile from absent information.",
        "No sensory characteristics are provided for this item. Do not infer a sensory profile from absent information."
      )

      prompt_text <- paste0(
        "## ", unit, " '", product_name, "'\n\n",
        status_text
      )
    } else {
      fact_text <- vapply(
        seq_len(nrow(markers)),
        function(i) .qda_marker_fact(markers[i, , drop = FALSE]),
        character(1)
      )

      facts <- data.frame(
        evidence_id = markers$evidence_id,
        attribute = markers$attribute,
        direction = markers$direction,
        text = fact_text,
        stringsAsFactors = FALSE
      )

      prompt_text <- paste(
        paste0("## ", unit, " '", product_name, "'"),
        "",
        paste0(
          "R-derived facts retained for this ",
          tolower(unit),
          ":"
        ),
        paste0("- ", fact_text, collapse = "\n"),
        sep = "\n"
      )

      total_facts <- total_facts + nrow(facts)
    }

    products[[product_name]] <- list(
      product = product_name,
      status = selected$status,
      facts = facts,
      prompt_text = normalize_blank_lines(prompt_text),
      selected_evidence_ids = selected$selected_evidence_ids
    )
  }

  out <- list(
    products = products,
    settings = list(
      product_knowledge = product_knowledge
    ),
    metadata = list(
      schema = "NaileR::qda_semantic_facing_evidence",
      schema_version = "1.0.0",
      n_products = as.integer(length(products)),
      n_facts = as.integer(total_facts)
    )
  )

  class(out) <- c("nail_qda_semantic_facing_evidence", "list")
  out
}


# ===========================================================================
# Prompt builders
# ===========================================================================

.build_qda_guide_blocks <- function(proba = 0.05,
                                    sample.pct = 1,
                                    sample.method = c("stratified", "top"),
                                    drop.negative = FALSE,
                                    prompt_style = c("detailed", "compact"),
                                    product_knowledge = c("known", "unknown")) {
  prompt_style <- match.arg(prompt_style)
  product_knowledge <- match.arg(product_knowledge)
  sample.method <- match.arg(sample.method)

  unit <- if (product_knowledge == "known") {
    "product"
  } else {
    "stimulus"
  }

  common <- c(
    "## How to Read the Evidence",
    paste0(
      "The R-derived facts below come from `SensoMineR::decat()` under the ",
      "current significance threshold (p <= ", proba, ")."
    ),
    paste0(
      "For each sensory attribute, the evaluated ", unit,
      " is characterized relative to the average product, defined by the ",
      "average product profile for that attribute across the evaluated set."
    ),
    "The average product is a statistical reference profile, not an actual evaluated product.",
    "Understanding the statistical information:",
    paste0(
      "- HIGHER indicates that the adjusted score of the evaluated ", unit,
      " is significantly higher than that of the average product for the named attribute."
    ),
    paste0(
      "- LOWER indicates that the adjusted score is significantly lower than that of the ",
      "average product for the named attribute."
    ),
    paste0(
      "- The adjusted mean is the model-adjusted sensory score for the evaluated ",
      unit, " and attribute. It is not the deviation from the average product."
    ),
    "- The v.test is a signed standardized test statistic. It provides information about the statistical deviation, not sensory intensity or practical importance.",
    "- The p.value quantifies statistical evidence against the corresponding null hypothesis. It does not measure sensory intensity or substantive importance.",
    paste0(
      "Each comparison concerns one sensory attribute. Do not compare adjusted means across different attributes as though they were measurements of the same sensory characteristic."
    ),
    "Role of the study context:",
    "The introduction provides the scientific and experimental context for interpreting the results.",
    "It may inform the substantive meaning of the sensory characteristics but does not provide additional statistical evidence.",
    "The statistical results establish how the product differs from the average product; the study context helps interpret what those differences mean."
  )

  selection <- c(
    "An attribute not shown in the evidence must not automatically be interpreted as absent, average, unimportant, or non-discriminating.",
    "Do not infer a sensory profile from absent information.",
    "When the sensory scoring scale is not specified, use relative interpretations rather than unsupported absolute intensity categories."
  )

  epistemic <- c(
    "Build an overall sensory interpretation from the retained attributes together instead of merely listing them.",
    "Identify meaningful relationships among their sensory meanings and propose an overall description supported by the displayed results.",
    "Where relevant, distinguish or connect sensory dimensions such as taste, aroma, and texture.",
    "A higher-level sensory concept is allowed when it is a reasonable synthesis of several displayed attributes; present this broader sensory characterization as an interpretation, not as a directly measured attribute or an additional measured attribute.",
    "Do not force a single unifying concept when the evidence is limited or heterogeneous.",
    "Do not invent sensory notes or unsupported sensory descriptors, change the technical meaning of an attribute, or present a synthesis as a directly measured sensory fact.",
    "Do not equate statistical significance with sensory intensity, sensory importance, or practical importance.",
    "Adapt the specificity of the synthesis to the quantity and coherence of the available information.",
    "Do not claim a multivariate statistical association that was not analyzed.",
    "Do not infer unsupported hedonic, evaluative, marketing, positioning, or causal claims, including unsupported liking, preference, quality, composition, manufacturing, or market-positioning claims, from the displayed evidence.",
    "If you move beyond direct sensory description, make clear that you are offering an interpretation or hypothesis."
  )

  relative_interpretation <- c(
    "Interpret every HIGHER/LOWER result relative to the average product.",
    "Prefer:",
    "- \"more marked by [attribute]\" for HIGHER;",
    "- \"less marked by [attribute]\" for LOWER.",
    "Preserve this relative meaning when building the overall sensory interpretation."
  )

  labels <- if (product_knowledge == "known") {
    paste(
      "Product labels are meaningful identifiers. Preserve them as identifiers.",
      "A descriptive name may supplement the identifier when requested, but it must not replace the original product label."
    )
  } else {
    "Stimulus labels are identifiers only. A short descriptive name may be proposed when the sensory evidence is sufficiently coherent."
  }

  reading <- if (prompt_style == "compact") {
    c(common[-1L], selection)
  } else {
    c(common[-1L], "", selection)
  }

  interpretation <- if (prompt_style == "compact") {
    c(epistemic[1:4], relative_interpretation, labels)
  } else {
    c(epistemic, relative_interpretation, labels)
  }

  list(
    reading = paste(reading, collapse = "\n"),
    interpretation = paste(interpretation, collapse = "\n")
  )
}


#' Return the default QDA reading and interpretation blocks
#'
#' This helper exposes the exact `reading` and `interpretation` text that
#' [nail_qda()] would construct for the supplied prompt settings. It is useful
#' when preparing a complete replacement with `prompt_overrides`.
#'
#' @param proba Significance threshold used in the reading instructions.
#' @param sample.pct Proportion of retained markers shown to the LLM.
#' @param sample.method Marker-selection strategy, either `"stratified"` or
#'   `"top"`.
#' @param drop.negative Whether lower-than-average markers are excluded from
#'   the LLM evidence.
#' @param prompt_style Either `"detailed"` or `"compact"`.
#' @param product_knowledge Either `"known"` for meaningful product labels or
#'   `"unknown"` for anonymous stimulus labels.
#' @return A named list with the character elements `reading` and
#'   `interpretation`.
#' @examples
#' qda_defaults <- nail_qda_default_blocks(
#'   proba = 0.05,
#'   sample.pct = 1,
#'   sample.method = "stratified",
#'   product_knowledge = "known"
#' )
#' names(qda_defaults)
#' cat(substr(qda_defaults$reading, 1, 300), "\n")
#' @export
nail_qda_default_blocks <- function(proba = 0.05,
                                    sample.pct = 1,
                                    sample.method = c("stratified", "top"),
                                    drop.negative = FALSE,
                                    prompt_style = c("detailed", "compact"),
                                    product_knowledge = c("known", "unknown")) {
  assert_proportion(proba, "proba")
  assert_proportion(sample.pct, "sample.pct")
  assert_single_logical(drop.negative, "drop.negative")

  sample.method <- match.arg(sample.method)
  prompt_style <- match.arg(prompt_style)
  product_knowledge <- match.arg(product_knowledge)

  .build_qda_guide_blocks(
    proba = proba,
    sample.pct = sample.pct,
    sample.method = sample.method,
    drop.negative = drop.negative,
    prompt_style = prompt_style,
    product_knowledge = product_knowledge
  )[c("reading", "interpretation")]
}
build_guide_qda <- function(proba = 0.05,
                            sample.pct = 1,
                            sample.method = c("stratified", "top"),
                            drop.negative = FALSE,
                            prompt_style = c("detailed", "compact"),
                            product_knowledge = c("known", "unknown")) {
  blocks <- .build_qda_guide_blocks(
    proba = proba,
    sample.pct = sample.pct,
    sample.method = sample.method,
    drop.negative = drop.negative,
    prompt_style = prompt_style,
    product_knowledge = product_knowledge
  )

  paste(
    c(
      "## How to Read the Evidence",
      blocks$reading,
      "",
      blocks$interpretation
    ),
    collapse = "\n"
  )
}


build_request_qda <- function(isolate_groups = FALSE,
                              prompt_style = c("detailed", "compact"),
                              product_knowledge = c("known", "unknown")) {
  prompt_style <- match.arg(prompt_style)
  product_knowledge <- match.arg(product_knowledge)

  if (isolate_groups) {
    if (product_knowledge == "known") {
      return(
        paste(
          "Using only the evidence below, interpret this product as a coherent relative sensory profile.",
          "Identify the dominant sensory pattern, distinguish central from secondary evidence, and explain what makes the product distinctive relative to the average product profile.",
          "Preserve the product label as its identifier; a descriptive name, when requested, supplements rather than replaces it.",
          "Do not claim specific pairwise differences that are not shown.",
          sep = "\n"
        )
      )
    }

    return(
      paste(
        "Using only the evidence below, interpret this stimulus as a coherent relative sensory profile.",
        "Identify the dominant sensory pattern, distinguish central from secondary evidence, and explain what makes the stimulus distinctive relative to the average stimulus profile.",
        "If the pattern is sufficiently coherent, you may propose a short descriptive name.",
        "Do not claim specific pairwise differences that are not shown.",
        sep = "\n"
      )
    )
  }

  if (product_knowledge == "known") {
    return(
      paste(
        "Using only the evidence below, interpret the sensory profiles of the products jointly.",
        "For each product, identify the coherent sensory pattern formed by its retained attributes and distinguish central from secondary evidence.",
        "Then identify the main contrasts, similarities, or product families that emerge across the full set.",
        "Preserve the product names and do not invent pairwise differences that are not supported by the evidence.",
        sep = "\n"
      )
    )
  }

  paste(
    "Using only the evidence below, interpret the sensory profiles of the stimuli jointly.",
    "For each stimulus, identify the coherent sensory pattern formed by its retained attributes and distinguish central from secondary evidence.",
    "Then identify the main contrasts, similarities, or families that emerge across the full set.",
    "If useful and sufficiently supported, propose short descriptive names for the stimuli.",
    "Do not invent pairwise differences that are not supported by the evidence.",
    sep = "\n"
  )
}


build_conclusion_qda <- function(isolate_groups = FALSE,
                                 product_knowledge = c("known", "unknown")) {
  product_knowledge <- match.arg(product_knowledge)

  if (isolate_groups) {
    if (product_knowledge == "known") {
      return(
        paste(
          "# Final Summary Task",
          "End with:",
          "1. **Core sensory profile** - one concise synthesis of the product.",
          "2. **Main supporting evidence** - the most important retained sensory facts.",
          "3. **Distinctive interpretation** - what this profile suggests relative to the evaluated set, without replacing the product identifier.",
          "",
          "# Output format",
          "Your output must be **formatted using valid Quarto Markdown**.",
          sep = "\n"
        )
      )
    }

    return(
      paste(
        "# Final Summary Task",
        "End with:",
        "1. **Core sensory profile** - one concise synthesis of the stimulus.",
        "2. **Main supporting evidence** - the most important retained sensory facts.",
        "3. **Descriptive name** - only if the sensory pattern is sufficiently coherent.",
        "",
        "# Output format",
        "Your output must be **formatted using valid Quarto Markdown**.",
        sep = "\n"
      )
    )
  }

  if (product_knowledge == "known") {
    return(
      paste(
        "# Final Summary Task",
        "End with:",
        "1. **A short profile of each product**.",
        "2. **The main contrasts and similarities across products**.",
        "3. **Any coherent product families or sensory poles**, only when supported by the evidence.",
        "",
        "# Output format",
        "Your output must be **formatted using valid Quarto Markdown**.",
        sep = "\n"
      )
    )
  }

  paste(
    "# Final Summary Task",
    "End with:",
    "1. **A short profile of each stimulus**.",
    "2. **The main contrasts and similarities across stimuli**.",
    "3. **Any coherent families or sensory poles**, only when supported by the evidence.",
    "4. **Descriptive names**, when justified by the evidence.",
    "",
    "# Output format",
    "Your output must be **formatted using valid Quarto Markdown**.",
    sep = "\n"
  )
}


.build_qda_local_task <- function(product_name = NULL,
                                  isolate_groups = FALSE,
                                  product_knowledge = c("known", "unknown"),
                                  evidence_status = NULL,
                                  no_evidence_products = character(0)) {
  product_knowledge <- match.arg(product_knowledge)

  if (!isTRUE(isolate_groups)) {
    lines <- c(
        "This prompt addresses the complete evaluated set of products or stimuli shown below.",
        "Interpret the complete set as coherent sensory profiles and compare their supported patterns.",
        "Do not treat this as a single-product prompt."
    )
    if (length(no_evidence_products) > 0L) {
      lines <- c(
        lines,
        paste0(
          "No sensory characteristics are provided for: ",
          paste(sprintf('"%s"', no_evidence_products), collapse = ", "),
          ". Do not infer a sensory profile from absent information."
        )
      )
    }
    return(paste(lines, collapse = "\n"))
  }

  unit <- if (identical(product_knowledge, "known")) {
    "product"
  } else {
    "stimulus"
  }

  identifier_rule <- if (identical(product_knowledge, "known")) {
    paste0("Preserve \"", product_name, "\" as its product identifier.")
  } else {
    paste0(
      "Treat \"", product_name,
      "\" as an identifier; propose a descriptive sensory name only if supported."
    )
  }

  lines <- c(
    paste0(
      "This prompt addresses only ", unit, " \"", product_name,
      "\" as part of the overall analytical request."
    ),
    paste0(
      "Describe its sensory profile relative to the average product using the evidence provided.",
      " Do not describe other products whose evidence is not shown."
    ),
    identifier_rule
  )

  if (length(evidence_status) == 1L &&
      !identical(unname(evidence_status[[1L]]), "ready")) {
    lines <- c(
      lines,
      "No sensory characteristics are provided for this item. Do not infer a sensory profile from absent information."
    )
  }

  paste(lines, collapse = "\n")
}


.format_qda_output_block <- function(conclusion,
                                     conclusion_supplied = FALSE) {
  if (is.null(conclusion) || !nzchar(trimws(conclusion))) {
    stop("QDA final interpretation requirements cannot be empty.", call. = FALSE)
  }

  body <- conclusion
  if (!isTRUE(conclusion_supplied)) {
    body <- sub("^# Final Summary Task\\s*", "", body)
  }

  body
}


.qda_no_evidence_output_instruction <- function(output,
                                                evidence_status,
                                                isolate_groups = FALSE,
                                                product_knowledge = c(
                                                  "known",
                                                  "unknown"
                                                ),
                                                conclusion_supplied = FALSE) {
  product_knowledge <- match.arg(product_knowledge)
  evidence_status <- as.character(evidence_status)

  if (length(evidence_status) == 0L ||
      all(!is.na(evidence_status) & evidence_status == "ready")) {
    return(output)
  }

  if (!isTRUE(conclusion_supplied) && isTRUE(isolate_groups)) {
    unit <- if (identical(product_knowledge, "known")) {
      "product"
    } else {
      "stimulus"
    }

    return(
      paste(
        paste0(
          "For this ", unit,
          ", do not provide a sensory profile when no sensory characteristics",
          " are provided."
        ),
        "End with:",
        "1. **Evidence status** - state that no evidence-based sensory profile can be given from the displayed information and repeat the reason shown in the evidence.",
        "2. **Main supporting evidence** - state that no sensory characteristics are provided.",
        "3. **Descriptive name** - `none`.",
        "",
        "# Output format",
        "Your output must be **formatted using valid Quarto Markdown**.",
        sep = "\n"
      )
    )
  }

  if (!isTRUE(conclusion_supplied) && !isTRUE(isolate_groups)) {
    output_lines <- strsplit(output, "\n", fixed = TRUE)[[1L]]
    profile_line <- grep(
      "^1[.] \\*\\*A short profile of each (product|stimulus)\\*\\*[.]$",
      output_lines,
      perl = TRUE
    )
    if (length(profile_line) == 1L) {
      unit <- if (grepl("product", output_lines[[profile_line]])) {
        "product"
      } else {
        "stimulus"
      }
      output_lines[[profile_line]] <- paste0(
        "1. **A short profile of each ", unit,
        " with sensory evidence**; for an item without provided sensory characteristics,",
        " state that no evidence-based sensory profile can be given from the displayed information and use `none`."
      )
      output <- paste(output_lines, collapse = "\n")
    }
  }

  paste(
    output,
    "",
    "For any item whose evidence section says that no sensory characteristics are provided, state that no evidence-based sensory profile can be given from the displayed information instead of providing a sensory profile, distinctive interpretation, or descriptive name. This exception takes precedence over the corresponding profile item above.",
    "Use `none` for the corresponding reusable metadata fields.",
    sep = "\n"
  )
}


.render_qda_prompt_blocks <- function(blocks,
                                      isolate_groups = FALSE) {
  section_values <- list(
    c("# Introduction", blocks$context),
    if (!is.null(blocks$reading)) {
      c("## How to Read the Evidence", blocks$reading)
    },
    c("# Analytical Question", blocks$question),
    if (!is.null(blocks$interpretation)) {
      c("## Interpretation Rules", blocks$interpretation)
    },
    if (!is.null(blocks$local_task)) {
      c(
        if (isTRUE(isolate_groups)) "# Local Task" else "# Global Task",
        blocks$local_task
      )
    },
    c("# Data", blocks$evidence),
    c("## Reusable NaileR Metadata", blocks$reusable),
    c("# Final Interpretation Requirements", blocks$output)
  )

  section_values <- Filter(
    function(value) !is.null(value) && length(value) > 0L,
    section_values
  )

  normalize_blank_lines(
    paste(
      vapply(
        section_values,
        function(value) paste(value, collapse = "\n\n"),
        character(1)
      ),
      collapse = "\n\n---\n\n"
    )
  )
}


.build_qda_prompt_bundle <- function(semantic_facing_evidence,
                                     context,
                                     question,
                                     interpretation,
                                     reusable,
                                     output,
                                     isolate_groups = FALSE,
                                     product_knowledge = c("known", "unknown"),
                                     default_blocks = c(
                                       "reading",
                                       "interpretation",
                                       "local_task"
                                     )) {
  product_knowledge <- match.arg(product_knowledge)
  default_blocks <- validate_qda_default_blocks(default_blocks)
  product_names <- names(semantic_facing_evidence$products)

  evidence_status <- stats::setNames(
    vapply(
      semantic_facing_evidence$products,
      function(product) product$status,
      character(1)
    ),
    product_names
  )
  no_evidence_products <- names(evidence_status)[evidence_status != "ready"]

  if (length(product_names) == 0L) {
    stop(
      "No QDA product evidence is available for prompt construction.",
      call. = FALSE
    )
  }

  reusable_for <- function(unit_name) {
    value <- if (is.list(reusable)) {
      reusable[[unit_name]]
    } else {
      reusable
    }

    sub(
      "^## Reusable product interpretation metadata\\s*",
      "",
      value
    )
  }

  output_for <- function(unit_name) {
    if (is.list(output)) {
      output[[unit_name]]
    } else {
      output
    }
  }

  make_blocks <- function(product_name, evidence) {
    blocks <- list(
      context = context,
      reading = if ("reading" %in% default_blocks) interpretation$reading else NULL,
      question = question,
      interpretation = if ("interpretation" %in% default_blocks) {
        interpretation$interpretation
      } else {
        NULL
      },
      local_task = if ("local_task" %in% default_blocks) {
        .build_qda_local_task(
          product_name = product_name,
          isolate_groups = isolate_groups,
          product_knowledge = product_knowledge,
          evidence_status = if (is.null(product_name)) {
            evidence_status
          } else {
            evidence_status[[product_name]]
          },
          no_evidence_products = no_evidence_products
        )
      } else {
        NULL
      },
      evidence = evidence,
      reusable = reusable_for(
        if (is.null(product_name)) "portfolio" else product_name
      ),
      output = output_for(
        if (is.null(product_name)) "portfolio" else product_name
      )
    )

    blocks
  }

  if (!isTRUE(isolate_groups)) {
    evidence <- paste(
      vapply(
        product_names,
        function(product_name) {
          semantic_facing_evidence$products[[product_name]]$prompt_text
        },
        character(1)
      ),
      collapse = "\n\n---\n\n"
    )
    blocks <- list(
      portfolio = make_blocks(
        product_name = NULL,
        evidence = evidence
      )
    )
  } else {
    blocks <- stats::setNames(
      lapply(
        product_names,
        function(product_name) {
          make_blocks(
            product_name = product_name,
            evidence = semantic_facing_evidence$products[[product_name]]$prompt_text
          )
        }
      ),
      product_names
    )
  }

  prompts <- lapply(
    blocks,
    .render_qda_prompt_blocks,
    isolate_groups = isolate_groups
  )

  list(
    blocks = blocks,
    prompts = prompts
  )
}


get_prompt_qda <- function(semantic_facing_evidence,
                           introduction,
                           request,
                           conclusion,
                           isolate_groups = FALSE) {
  product_names <- names(semantic_facing_evidence$products)

  if (length(product_names) == 0L) {
    stop(
      "No QDA product evidence is available for prompt construction.",
      call. = FALSE
    )
  }

  if (!isolate_groups) {
    data_text <- paste(
      vapply(
        product_names,
        function(product_name) {
          semantic_facing_evidence$products[[product_name]]$prompt_text
        },
        character(1)
      ),
      collapse = "\n\n---\n\n"
    )

    return(
      build_standard_prompt(
        introduction = introduction,
        request = request,
        data = data_text,
        conclusion = conclusion
      )
    )
  }

  out <- lapply(
    product_names,
    function(product_name) {
      build_standard_prompt(
        introduction = introduction,
        request = request,
        data = semantic_facing_evidence$products[[product_name]]$prompt_text,
        conclusion = conclusion
      )
    }
  )
  names(out) <- product_names
  out
}


# ===========================================================================
# LLM IO and artifact attachment
# ===========================================================================

.qda_backend_response_text <- function(x) {
  if (is.data.frame(x) &&
      "response" %in% names(x) &&
      nrow(x) > 0L) {
    return(paste(as.character(x$response), collapse = "\n"))
  }

  if (is.list(x) && !is.null(x$response)) {
    return(paste(as.character(x$response), collapse = "\n"))
  }

  if (is.character(x)) {
    return(paste(x, collapse = "\n"))
  }

  stop(
    "The QDA LLM backend result does not contain a readable raw response.",
    call. = FALSE
  )
}


.attach_qda_artifacts <- function(x,
                                  product_profiles,
                                  interpretation_evidence,
                                  semantic_facing_evidence,
                                  prompt_blocks,
                                  prompts,
                                  responses,
                                  decat_result,
                                  profile_summary,
                                  qda_settings,
                                  scope) {
  prompt_list <- if (is.character(prompts) && length(prompts) == 1L) {
    list(portfolio = prompts)
  } else {
    prompts
  }

  if (!is.list(prompt_list)) {
    stop(
      "Internal error: QDA prompts must be a string or a named list.",
      call. = FALSE
    )
  }

  product_interpretations <- .build_product_interpretations_qda(
    responses = responses,
    semantic_facing_evidence = semantic_facing_evidence,
    product_profiles = product_profiles,
    scope = scope
  )

  attr(x, "product_profiles") <- product_profiles
  attr(x, "product_interpretations") <- product_interpretations
  attr(x, "interpretation_evidence") <- interpretation_evidence
  attr(x, "semantic_facing_evidence") <- semantic_facing_evidence
  attr(x, "qda_prompt_blocks") <- prompt_blocks
  attr(x, "qda_prompts") <- prompt_list

  # Temporary compatibility views for the current qda_space implementation.
  attr(x, "profile_summary") <- profile_summary
  attr(x, "decat_result") <- decat_result

  attr(x, "qda_settings") <- qda_settings
  attr(x, "llm_io") <- .new_nail_llm_io(
    stage = "interpretation",
    prompts = prompt_list,
    responses = responses,
    metadata = list(
      analysis = "nail_qda",
      scope = scope,
      provider = qda_settings$provider,
      model = qda_settings$model,
      product_knowledge = qda_settings$product_knowledge
    )
  )

  x
}


# ===========================================================================
# Main
# ===========================================================================

#' Describe and compare sensory profiles
#'
#' `nail_qda()` helps you understand **which sensory characteristics distinguish products**. It first calculates the sensory profiles in R with `SensoMineR::decat()`. It then prepares a prompt so a large language model (LLM) can describe each product or compare several products. The LLM interprets the results calculated by R; it does not calculate the sensory statistics.
#' @param dataset Data frame containing product IDs, panel/design factors and numeric sensory scores.
#' @param formul Model applied to each sensory score, for example `"~Product+Panelist"`. The first right-hand-side term must be the product factor.
#' @param firstvar Column number of the first sensory score.
#' @param lastvar Column number of the last sensory score. Sensory columns must be consecutive.
#' @param introduction Study context added to the prompt, such as products, panel and scale. Default context when `NULL`.
#' @param request What you want to understand about the sensory profiles. A default question is provided when `NULL`.
#' @param conclusion Instructions for the final answer. Default instructions are provided when `NULL`.
#' @param product_knowledge `"known"`: meaningful product labels (default); `"unknown"`: anonymous stimulus identifiers. This changes instructions, not statistical evidence.
#' @param isolate.groups `FALSE` (default): one prompt comparing products; `TRUE`: a separate prompt for each product.
#' @param proba Significance threshold passed to `SensoMineR::decat()`, default `0.05`.
#' @param sample.pct Share of eligible sensory markers sent to the LLM, default `1` (all eligible markers). Does not sample data rows.
#' @param sample.method `"stratified"` (default) combines strong and some lower-ranked markers; `"top"` retains the strongest markers.
#' @param drop.negative `TRUE` excludes below-reference sensory markers from the prompt, not from `product_profiles`. Default `FALSE`.
#' @param prompt_style `"detailed"` (default) or `"compact"` LLM instructions. Does not change the sensory statistics.
#' @param default_blocks Optional instruction blocks: `"reading"`, `"interpretation"`, `"local_task"`; all three are enabled by default.
#' @param prompt_overrides Advanced named list replacing a complete enabled `reading` and/or `interpretation` block; the defaults are not automatically retained.
#' @param provider LLM provider: `"ollama"` (default) or `"gemini"`.
#' @param model LLM name. When omitted, `"llama3"` for Ollama or `"gemini-2.5-flash"` for Gemini. Explicit model names are respected.
#' @param generate `FALSE` (default): prepare prompts only; `TRUE`: ask the LLM to interpret.
#' @param ... Extra provider-specific generation options. Unknown or incompatible options cause an error even in preview mode.
#' @details
#' ## What it does
#'
#' Start with a data frame containing the products or stimuli, the people who assessed them, any relevant design factors (such as the session), and their **numeric sensory ratings**. For example, panelists might rate the sweetness, bitterness, firmness and aroma of several chocolates.
#'
#' For every sensory attribute, NaileR uses the model specified in `formul` and calls [SensoMineR::decat()] to obtain **adjusted means** and the characteristics associated with each product. The complete result is kept in `product_profiles`, even when you choose to show the LLM only part of it.
#'
#' This is a **sensory description**, not a preference test. A chocolate with a higher bitterness score is not necessarily a better or worse chocolate.
#'
#' ## Describe the study design
#'
#' Three arguments identify the data to analyse:
#'
#' - `dataset`: your data frame, with product and panel information and sensory measurements.
#' - `formul`: the model for each sensory attribute. For example, `"~Product+Panelist"` includes the product and panelist effects; `"~Product+Panelist+Session"` also accounts for a session factor. **The first term on the right-hand side must be the product factor.** Choose the model to match your actual experimental design.
#' - `firstvar` and `lastvar`: the numbers of the first and last **sensory measurement columns**. These columns must be consecutive; `lastvar` defaults to the last column.
#'
#' The formula is used for statistical estimation in R, not as instructions to the LLM.
#'
#' ## How to read the sensory evidence
#'
#' - **Adjusted means**: the estimated average score for each product and sensory attribute, taking into account the factors in the model.
#' - **Higher or lower characteristics**: a product may have a higher or lower adjusted score for an attribute than the reference mean across the studied products. These are **relative descriptions**, not claims about quality or preference.
#' - **Statistically selected characteristics**: `decat()` identifies the descriptors retained under the chosen significance threshold (`proba`, default `0.05`). A small p-value is not a measure of how important an attribute is to consumers.
#'
#' For example, “Product A is more bitter and less sweet” describes a pattern of measured sensory intensities. It does **not** show that people dislike A, explain why it tastes that way, or prove that bitterness causes a preference.
#'
#' ## Describe products separately or together
#'
#' - `isolate.groups = FALSE` (default): prepare **one joint prompt** with the selected sensory characteristics of all products. This is useful for comparisons.
#' - `isolate.groups = TRUE`: prepare **one prompt per product**, so the LLM can describe each product without seeing the other products' detailed profiles in that prompt.
#'
#' This choice changes the interpretation, **not the statistical results**. A joint interpretation is one LLM request, not a combination of separately generated descriptions.
#'
#' ## How much evidence should the LLM see?
#'
#' - `proba` sets the significance threshold used by `decat()` **when calculating the statistical profiles**.
#' - `sample.pct` (default `1`) sets the share of **eligible sensory markers** sent to the LLM. It does **not** sample panelists or product rows.
#' - `sample.method = "top"` keeps the strongest eligible markers. `"stratified"` (default) keeps strong markers and includes some lower-ranked ones, potentially from the opposite direction.
#' - `drop.negative = TRUE` hides **below-reference** sensory markers from the prompt. It does not erase these results from `product_profiles`. Keeping both higher and lower characteristics is often important for a balanced description.
#'
#' `sample.pct`, `sample.method` and `drop.negative` affect the **evidence shown to the LLM**, not the complete statistical profile. The retained markers originate from `decat()`; NaileR does not ask the LLM to estimate them.
#'
#' ## Explain the context without imposing an interpretation
#'
#' - `introduction` explains the products, evaluation scale, panel and study context.
#' - `request` states the scientific question, such as “Describe the sensory differences among the chocolates.”
#' - `conclusion` specifies the expected form of the answer.
#' - `product_knowledge = "known"` (default) means product labels are meaningful names. With `"unknown"`, labels are treated as **anonymous stimulus IDs**; any descriptive nickname suggested by the LLM must be supported by the displayed sensory pattern. Neither setting gives the model additional verified product knowledge.
#' - `prompt_style` chooses `"detailed"` (default) or `"compact"` instructions.
#'
#' Context helps the LLM understand the study; **it is not statistical evidence**. The model must not invent descriptors, product ingredients, causes or preferences that the data do not establish.
#'
#' For advanced use, `default_blocks` selects optional prompt instructions (`reading`, `interpretation`, `local_task`). `prompt_overrides` **replaces** the complete `reading` and/or `interpretation` block when enabled. Replacing a block can remove safeguards. Use [nail_qda_default_blocks()] to retrieve and extend the default wording instead of silently losing it.
#'
#' ## Preview the analysis before asking an LLM
#'
#' With `generate = FALSE` (default), no LLM is contacted: NaileR prepares the prompts and keeps the complete statistical evidence for inspection. Use [nail_evidence()] to inspect the evidence, [nail_prompt()] to read the exact prompt, and [nail_prompt_blocks()] to inspect its instructions. With `generate = TRUE`, it sends the prompt to the selected provider and model; use [nail_response()] to read the LLM response.
#'
#' An interpretation generated by an LLM is a proposal to review against the measured results. Its wording does not constitute a new statistical test or proof of scientific validity.
#' @return The main result depends on the two options `generate` and `isolate.groups`:
#'
#' - With `generate = FALSE`, a **named list of prompts**: one entry named `portfolio` when all products are considered together, or one entry per product when analysed separately.
#' - With `generate = TRUE`, a **single backend data frame** for a joint interpretation, or a **named list of backend data frames** for separate interpretations.
#'
#' In both cases, the result also carries useful **attributes**, rather than ordinary `$` columns:
#'
#' - `product_profiles`: **complete sensory evidence** computed in R, with adjusted means for all selected sensory attributes and retained markers from `decat()` (including p-values and `v.test` when supplied).
#' - `interpretation_evidence`: the subset of sensory markers chosen for the prompt.
#' - `semantic_facing_evidence`: plain-language statements based on those selected markers.
#' - `product_interpretations`: structured product interpretations and their status. Without generation, the status is `"not_generated"`; a failed parse or insufficient evidence is identified rather than presented as a validated description.
#' - `qda_prompt_blocks`: ordered instruction blocks used to build the prompts.
#' - `llm_io`: exact prompts and raw responses, if generated.
#' - `decat_result`: retained original statistical result.
#' - `qda_settings`: settings used for the analysis.
#' - `profile_summary`: older compatibility view; not the canonical statistical evidence.
#'
#' Use [nail_evidence()] to inspect the statistical evidence, [nail_prompt()] to inspect the prompt, [nail_prompt_blocks()] to inspect its instructions, and [nail_response()] after generation. The `product_interpretations` attribute is intended for use in subsequent workflows, but its content must still be checked against the statistical evidence.
#' @seealso [SensoMineR::decat()], [nail_qda_default_blocks()], [nail_qda_interpretation()], [nail_qda_space()], [nail_evidence()], [nail_prompt()], [nail_prompt_blocks()], [nail_response()]
#' @export
#' @examples
#' # The examples below build previews only: no LLM call is made.
#'
#' ## 1. Chocolates: compare sensory profiles
#' # Question: which sensory descriptors distinguish each product from the
#' # mean profile of the products?
#' data(chocolates, package = "SensoMineR")
#'
#' chocolate_preview <- nail_qda(
#'   dataset = sensochoc,
#'   formul = "~Product+Panelist",
#'   firstvar = 5,
#'   lastvar = 18,
#'   isolate.groups = TRUE,
#'   sample.pct = 1,
#'   generate = FALSE
#' )
#'
#' chocolate_evidence <- nail_evidence(chocolate_preview)
#' chocolate_prompt <- nail_prompt(chocolate_preview, print = FALSE)
#' chocolate_evidence
#' chocolate_prompt
#'
#' # HIGHER and LOWER are relative to the product mean. They are not
#' # overall quality scores.
#'
#' ## 2. Chocolates: prepare one joint prompt
#' chocolate_joint <- nail_qda(
#'   dataset = sensochoc,
#'   formul = "~Product+Panelist",
#'   firstvar = 5,
#'   lastvar = 18,
#'   isolate.groups = FALSE,
#'   sample.pct = 1,
#'   generate = FALSE
#' )
#' nail_evidence(chocolate_joint)
#' nail_prompt(chocolate_joint, print = FALSE)
#' # The joint option keeps the same sensory evidence in one prompt.
#'
#' ## 3. Strawberries: a repeated-panel design and a joint prompt
#' data(qda_strawberries)
#' strawberry_preview <- nail_qda(
#'   dataset = qda_strawberries,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 13,
#'   product_knowledge = "unknown",
#'   isolate.groups = FALSE,
#'   generate = FALSE
#' )
#' nail_evidence(strawberry_preview)
#' cat(substr(nail_prompt(strawberry_preview, print = FALSE), 1, 700), "\n")
#'
#' ## 4. Apples: preserve clarified skin descriptor labels
#' data(qda_apples)
#' apple_preview <- nail_qda(
#'   dataset = qda_apples,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 27,
#'   product_knowledge = "unknown",
#'   generate = FALSE
#' )
#' apple_evidence <- nail_evidence(apple_preview)
#' apple_prompt <- nail_prompt(apple_preview, print = FALSE)
#' apple_attributes <- apple_evidence$products[[1L]]$adjusted_means$attribute
#' stopifnot("Texture_SkinResistance" %in% apple_attributes,
#'           "Texture_SkinThickness" %in% apple_attributes)
#' cat(substr(apple_prompt, 1, 700), "\n")
#'
#' ## 5. Perfumes: inspect product names after Latin-1 decoding
#' data(qda_perfumes)
#' perfume_preview <- nail_qda(
#'   dataset = qda_perfumes,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 15,
#'   product_knowledge = "known",
#'   drop.negative = TRUE,
#'   generate = FALSE
#' )
#' nail_evidence(perfume_preview)
#' cat(substr(nail_prompt(perfume_preview, print = FALSE), 1, 700), "\n")
#'
#' ## 6. Melons: no artificial Session factor
#' data(qda_melons)
#' melon_preview <- nail_qda(
#'   dataset = qda_melons,
#'   formul = "~Product+Panelist",
#'   firstvar = 3,
#'   lastvar = 12,
#'   product_knowledge = "unknown",
#'   isolate.groups = TRUE,
#'   generate = FALSE
#' )
#' melon_product <- names(nail_evidence(melon_preview)$products)[[1L]]
#' nail_evidence(melon_preview, select = melon_product)
#' cat(substr(nail_prompt(melon_preview, select = melon_product, print = FALSE),
#'           1, 700), "\n")
#'
#' ## 7. Add scientific context without changing the evidence
#' strawberry_context <- paste(
#'   "This sensory study compares four strawberry products evaluated by a panel",
#'   "over two observed sessions. The descriptors cover appearance, odor,",
#'   "texture, taste, and flavor."
#' )
#' strawberry_context_preview <- nail_qda(
#'   dataset = qda_strawberries,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 13,
#'   introduction = strawberry_context,
#'   request = paste(
#'     "Describe the overall sensory profile of each strawberry product by",
#'     "grouping related attributes together. Keep HIGHER and LOWER relative",
#'     "to the mean profile of the products and do not infer preference or cause."
#'   ),
#'   generate = FALSE
#' )
#' identical(
#'   nail_evidence(strawberry_preview),
#'   nail_evidence(strawberry_context_preview)
#' )
#'
#' ## 8. Generate and inspect a response when a backend is configured
#' \dontrun{
#' strawberry_generated <- nail_qda(
#'   dataset = qda_strawberries,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 13,
#'   introduction = strawberry_context,
#'   request = "Describe each product from the displayed evidence.",
#'   provider = "ollama",
#'   model = "mistral-small3.2",
#'   isolate.groups = TRUE,
#'   generate = TRUE
#' )
#' nail_response(strawberry_generated, print = FALSE)
#' nail_prompt(strawberry_generated, print = FALSE)
#' nail_evidence(strawberry_generated)
#' }
#'
#' ## 9. Keep product identities when product knowledge is unknown
#' unknown_product_preview <- nail_qda(
#'   dataset = qda_perfumes,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 15,
#'   product_knowledge = "unknown",
#'   isolate.groups = TRUE,
#'   generate = FALSE
#' )
#' names(nail_evidence(unknown_product_preview)$products)
#'
#' ## 10. Compare local and joint prompt contracts
#' local_strawberry <- nail_qda(
#'   dataset = qda_strawberries,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 13,
#'   isolate.groups = TRUE,
#'   generate = FALSE
#' )
#' joint_strawberry <- nail_qda(
#'   dataset = qda_strawberries,
#'   formul = "~Product+Panelist+Session",
#'   firstvar = 4,
#'   lastvar = 13,
#'   isolate.groups = FALSE,
#'   generate = FALSE
#' )
#' length(nail_prompt(local_strawberry, print = FALSE))
#' length(nail_prompt(joint_strawberry, print = FALSE))
#'
#' ## 11. The melons are retained as a complementary small study
#' melon_evidence <- nail_evidence(melon_preview)
#' c("DAI", "DHL", "HL", "KS", "TAKI", "TL3") %in%
#'   names(melon_evidence$products)
#'
#' ## 12. Optional Gemini generation for the chocolate study
#' # The sensory panel has six products; local generation makes one request
#' # per product. This opt-in block requires a user-managed GEMINI_API_KEY.
#' \dontrun{
#' chocolate_gemini <- nail_qda(
#'   dataset = sensochoc,
#'   formul = "~Product+Panelist",
#'   firstvar = 5,
#'   lastvar = 18,
#'   isolate.groups = TRUE,
#'   provider = "gemini",
#'   model = "gemini-2.5-flash",
#'   generate = TRUE
#' )
#' nail_evidence(chocolate_gemini)
#' chocolate_group <- names(nail_evidence(chocolate_gemini)$products)[[1L]]
#' nail_prompt(chocolate_gemini, select = chocolate_group, print = FALSE)
#' nail_response(chocolate_gemini, select = chocolate_group, print = FALSE)
#' }
nail_qda <- function(dataset, formul, firstvar,
                     lastvar = length(colnames(dataset)),
                     introduction = NULL,
                     request = NULL,
                     conclusion = NULL,
                     product_knowledge = c("known", "unknown"),
                     isolate.groups = FALSE,
                     proba = 0.05,
                     sample.pct = 1,
                     sample.method = c("stratified", "top"),
                     drop.negative = FALSE,
                     prompt_style = c("detailed", "compact"),
                     default_blocks = c(
                       "reading",
                       "interpretation",
                       "local_task"
                     ),
                     prompt_overrides = NULL,
                     provider = c("ollama", "gemini"),
                     model = "llama3",
                     generate = FALSE,
                     ...) {
  model_missing <- missing(model)
  prompt_style <- match.arg(prompt_style)
  product_knowledge <- match.arg(product_knowledge)
  provider <- match.arg(provider)
  model <- .resolve_llm_model(model, provider, model_missing)
  llm_api_options <- list(...)
  .validate_llm_api_options(llm_api_options, provider)
  sample.method <- match.arg(sample.method)
  default_blocks <- validate_qda_default_blocks(default_blocks)
  prompt_overrides <- validate_qda_prompt_overrides(
    prompt_overrides,
    default_blocks
  )

  conclusion_supplied <- !is.null(conclusion)

  validate_qda_inputs(
    dataset = dataset,
    formul = formul,
    firstvar = firstvar,
    lastvar = lastvar,
    isolate.groups = isolate.groups,
    drop.negative = drop.negative,
    proba = proba,
    generate = generate,
    sample.pct = sample.pct,
    sample.method = sample.method,
    prompt_style = prompt_style,
    product_knowledge = product_knowledge
  )

  if (is.null(introduction)) {
    introduction <- if (product_knowledge == "known") {
      paste(
        "Several products were evaluated by panelists using a common set",
        "of sensory or perceptual attributes."
      )
    } else {
      paste(
        "Several stimuli were evaluated by panelists using a common set",
        "of sensory or perceptual attributes."
      )
    }
  }

  if (is.null(request)) {
    request <- build_request_qda(
      isolate_groups = isolate.groups,
      prompt_style = prompt_style,
      product_knowledge = product_knowledge
    )
  }

  if (is.null(conclusion)) {
    conclusion <- build_conclusion_qda(
      isolate_groups = isolate.groups,
      product_knowledge = product_knowledge
    )
  }

  res_cd <- SensoMineR::decat(
    dataset,
    formul = formul,
    firstvar = firstvar,
    lastvar = lastvar,
    proba = proba,
    graph = FALSE
  )

  if (!"quanti" %in% names(res_cd) && "resT" %in% names(res_cd)) {
    names(res_cd)[names(res_cd) == "resT"] <- "quanti"
  }

  if ("quanti" %in% names(res_cd)) {
    for (i in seq_along(res_cd$quanti)) {
      res_cd$quanti[[i]] <- .standardize_qda_result_names(
        res_cd$quanti[[i]]
      )
    }
  }

  product_profiles <- .build_product_profiles_qda(
    res_cd = res_cd,
    dataset = dataset,
    formul = formul,
    firstvar = firstvar,
    lastvar = lastvar,
    proba = proba
  )

  interpretation_evidence <- .build_interpretation_evidence_qda(
    product_profiles = product_profiles,
    sample_pct = sample.pct,
    drop_negative = drop.negative,
    sample_method = sample.method
  )

  semantic_facing_evidence <- .build_semantic_facing_evidence_qda(
    interpretation_evidence = interpretation_evidence,
    product_knowledge = product_knowledge
  )

  guide_blocks <- .build_qda_guide_blocks(
    proba = proba,
    sample.pct = sample.pct,
    sample.method = sample.method,
    drop.negative = drop.negative,
    prompt_style = prompt_style,
    product_knowledge = product_knowledge
  )
  if (!is.null(prompt_overrides)) {
    guide_blocks[names(prompt_overrides)] <- prompt_overrides
  }

  evidence_status <- stats::setNames(
    vapply(
      semantic_facing_evidence$products,
      function(product) product$status,
      character(1)
    ),
    names(semantic_facing_evidence$products)
  )

  reusable_instruction <- .build_qda_product_interpretation_instruction(
    product_knowledge = product_knowledge,
    evidence_status = evidence_status
  )

  output_instruction <- .qda_no_evidence_output_instruction(
    .format_qda_output_block(
      conclusion,
      conclusion_supplied = conclusion_supplied
    ),
    evidence_status = evidence_status,
    isolate_groups = isolate.groups,
    product_knowledge = product_knowledge,
    conclusion_supplied = conclusion_supplied
  )

  if (isTRUE(isolate.groups)) {
    reusable_instructions <- stats::setNames(
      lapply(
        names(evidence_status),
        function(product_name) {
          .build_qda_product_interpretation_instruction(
            product_knowledge = product_knowledge,
            evidence_status = evidence_status[[product_name]]
          )
        }
      ),
      names(evidence_status)
    )
    output_instructions <- stats::setNames(
      lapply(
        names(evidence_status),
        function(product_name) {
          .qda_no_evidence_output_instruction(
            .format_qda_output_block(
              conclusion,
              conclusion_supplied = conclusion_supplied
            ),
            evidence_status = evidence_status[[product_name]],
            isolate_groups = TRUE,
            product_knowledge = product_knowledge,
            conclusion_supplied = conclusion_supplied
          )
        }
      ),
      names(evidence_status)
    )
  } else {
    reusable_instructions <- list(
      portfolio = reusable_instruction
    )
    output_instructions <- list(
      portfolio = output_instruction
    )
  }

  prompt_blocks <- .build_qda_prompt_bundle(
    semantic_facing_evidence = semantic_facing_evidence,
    context = introduction,
    question = request,
    interpretation = guide_blocks,
    reusable = reusable_instructions,
    output = output_instructions,
    isolate_groups = isolate.groups,
    product_knowledge = product_knowledge,
    default_blocks = default_blocks
  )

  prompts <- prompt_blocks$prompts

  profile_summary <- .build_profile_summary_compat_qda(
    product_profiles = product_profiles,
    drop.negative = drop.negative,
    top_n = 5L
  )

  qda_settings <- list(
    formula = paste(formul, collapse = " "),
    product_variable = .extract_qda_product_variable(formul),
    firstvar = as.integer(firstvar),
    lastvar = as.integer(lastvar),
    proba = proba,
    sample_pct = sample.pct,
    sample_method = sample.method,
    drop_negative = drop.negative,
    isolate_groups = isolate.groups,
    prompt_style = prompt_style,
    product_knowledge = product_knowledge,
    default_blocks = default_blocks,
    generate = generate,
    provider = provider,
    model = model
  )

  scope <- if (isolate.groups) {
    "product"
  } else {
    "portfolio"
  }

  if (!generate) {
    return(
      .attach_qda_artifacts(
        x = prompts,
        product_profiles = product_profiles,
        interpretation_evidence = interpretation_evidence,
        semantic_facing_evidence = semantic_facing_evidence,
        prompt_blocks = prompt_blocks$blocks,
        prompts = prompts,
        responses = NULL,
        decat_result = res_cd,
        profile_summary = profile_summary,
        qda_settings = qda_settings,
        scope = scope
      )
    )
  }

  .call_llm <- function(prompt) {
    backend <- .call_llm_base(
      provider = provider,
      model = model,
      prompt = prompt,
      output = "df",
      llm_api_options = llm_api_options
    )

    backend$prompt <- prompt
    backend
  }

  if (!isolate.groups) {
    # `prompts` is kept as a named list for the public/accessor contract,
    # but the backend receives the single joint prompt as a character scalar.
    result <- .call_llm(prompts[[1L]])

    return(
      .attach_qda_artifacts(
        x = result,
        product_profiles = product_profiles,
        interpretation_evidence = interpretation_evidence,
        semantic_facing_evidence = semantic_facing_evidence,
        prompt_blocks = prompt_blocks$blocks,
        prompts = prompts,
        responses = list(
          portfolio = .qda_backend_response_text(result)
        ),
        decat_result = res_cd,
        profile_summary = profile_summary,
        qda_settings = qda_settings,
        scope = scope
      )
    )
  }

  result <- lapply(prompts, .call_llm)
  names(result) <- names(prompts)

  raw_responses <- lapply(
    result,
    .qda_backend_response_text
  )
  names(raw_responses) <- names(result)

  .attach_qda_artifacts(
    x = result,
    product_profiles = product_profiles,
    interpretation_evidence = interpretation_evidence,
    semantic_facing_evidence = semantic_facing_evidence,
    prompt_blocks = prompt_blocks$blocks,
    prompts = prompts,
    responses = raw_responses,
    decat_result = res_cd,
    profile_summary = profile_summary,
    qda_settings = qda_settings,
    scope = scope
  )
}
