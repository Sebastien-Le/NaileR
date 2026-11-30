#' @importFrom dplyr mutate across where case_when filter desc arrange
#' @importFrom glue glue
#' @importFrom tibble rownames_to_column column_to_rownames
#' @importFrom dplyr slice_sample group_by select ungroup
#' @importFrom stats quantile
#' @importFrom FactoMineR condes
#' @importFrom rlang .data

# ===========================================================================
# Validation
# ===========================================================================

validate_condes_inputs <- function(dataset,
                                   num.var,
                                   quanti.threshold = 1,
                                   quanti.cat = c(
                                     "Above-average value",
                                     "Below-average value",
                                     "Intermediate value"
                                   ),
                                   sample.pct = 1,
                                   sample.method = c("stratified", "top"),
                                   weights = NULL,
                                   proba = 0.05,
                                   generate = FALSE,
                                   interpretation_mode = c(
                                     "standard",
                                     "latent"
                                   )) {
  interpretation_mode <- match.arg(interpretation_mode)
  sample.method <- match.arg(sample.method)

  assert_data_frame(dataset, "dataset")

  if (ncol(dataset) < 2L) {
    stop(
      "`dataset` must contain at least two columns.",
      call. = FALSE
    )
  }

  assert_column_index(num.var, ncol(dataset), "num.var")

  if (!is.numeric(dataset[[num.var]])) {
    stop(
      paste(
        "`num.var` must refer to a numeric target variable",
        "for `FactoMineR::condes()`."
      ),
      call. = FALSE
    )
  }

  assert_numeric_scalar(
    quanti.threshold,
    "quanti.threshold",
    lower = 0,
    inclusive = TRUE
  )

  if (!is.character(quanti.cat) ||
      length(quanti.cat) != 3L ||
      any(is.na(quanti.cat)) ||
      any(!nzchar(quanti.cat))) {
    stop(
      paste(
        "`quanti.cat` must be a character vector of exactly",
        "three non-empty labels."
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(quanti.cat)) {
    stop(
      "`quanti.cat` must contain three distinct labels.",
      call. = FALSE
    )
  }

  assert_proportion(sample.pct, "sample.pct")
  assert_proportion(proba, "proba")
  assert_single_logical(generate, "generate")

  if (!is.null(weights)) {
    if (!is.numeric(weights) ||
        length(weights) != nrow(dataset) ||
        any(is.na(weights)) ||
        any(weights < 0) ||
        sum(weights) <= 0) {
      stop(
        paste(
          "`weights` must be NULL or a non-negative numeric vector",
          "with one non-missing value per row and a positive sum."
        ),
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}


# ===========================================================================
# Mechanical helpers
# ===========================================================================

.condes_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}


.condes_p_text <- function(p) {
  if (length(p) == 0L || is.na(p) || !is.finite(p)) {
    return("NA")
  }

  if (p < 0.001) {
    return("<0.001")
  }

  sprintf("%.3f", p)
}


.condes_standardize <- function(x, weights = NULL) {
  x <- .condes_numeric(x)
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)

  if (!any(ok)) {
    return(out)
  }

  if (is.null(weights)) {
    if (sum(ok) <= 1L) {
      out[ok] <- 0
      return(out)
    }

    s <- stats::sd(x[ok])

    if (!is.finite(s) || s == 0) {
      out[ok] <- 0
      return(out)
    }

    out[ok] <- (x[ok] - mean(x[ok])) / s
    return(out)
  }

  w <- as.numeric(weights)
  ok <- ok & is.finite(w) & w > 0

  if (!any(ok)) {
    return(out)
  }

  mu <- stats::weighted.mean(x[ok], w[ok])
  variance <- sum(w[ok] * (x[ok] - mu)^2) / sum(w[ok])
  s <- sqrt(variance)

  if (!is.finite(s) || s == 0) {
    out[ok] <- 0
    return(out)
  }

  out[ok] <- (x[ok] - mu) / s
  out
}


# Historical helper retained for compatibility. Missing quantitative values
# remain missing instead of being silently classified as intermediate.
get_bins <- function(dataset,
                     keep,
                     quanti.threshold,
                     quanti.cat,
                     weights = NULL) {
  dta <- dataset

  for (j in seq_along(dta)) {
    if (!is.numeric(dta[[j]])) {
      next
    }

    z <- .condes_standardize(dta[[j]], weights = weights)

    state <- rep(NA_character_, length(z))
    state[!is.na(z) & z >= quanti.threshold] <- quanti.cat[[1L]]
    state[!is.na(z) & z <= -quanti.threshold] <- quanti.cat[[2L]]
    state[
      !is.na(z) &
        is.na(state)
    ] <- quanti.cat[[3L]]

    dta[[j]] <- factor(
      state,
      levels = quanti.cat
    )
  }

  cbind(
    dataset[, keep, drop = FALSE],
    dta
  )
}


.build_condes_augmented_data <- function(dataset,
                                         num.var,
                                         quanti.threshold,
                                         quanti.cat,
                                         weights = NULL) {
  predictor_index <- setdiff(seq_along(dataset), num.var)

  out <- data.frame(
    NCONDTARGET = dataset[[num.var]],
    check.names = FALSE
  )

  variable_map_parts <- list()
  category_map_parts <- list()

  for (k in seq_along(predictor_index)) {
    j <- predictor_index[[k]]
    variable <- colnames(dataset)[[j]]
    x <- dataset[[j]]

    if (is.numeric(x)) {
      continuous_name <- sprintf("NCONDQ%03d", k)
      state_name <- sprintf("NCONDS%03d", k)

      out[[continuous_name]] <- x

      variable_map_parts[[length(variable_map_parts) + 1L]] <- data.frame(
        condes_variable = continuous_name,
        variable = variable,
        source_type = "quantitative",
        stringsAsFactors = FALSE
      )

      z <- .condes_standardize(
        x,
        weights = weights
      )

      state <- rep(NA_character_, length(z))
      state[!is.na(z) & z >= quanti.threshold] <- quanti.cat[[1L]]
      state[!is.na(z) & z <= -quanti.threshold] <- quanti.cat[[2L]]
      state[!is.na(z) & is.na(state)] <- quanti.cat[[3L]]

      level_id <- sprintf(
        "NCONDC%03d",
        seq_along(quanti.cat)
      )
      names(level_id) <- quanti.cat

      coded_value <- unname(
        level_id[
          match(state, names(level_id))
        ]
      )
      coded_value[is.na(state)] <- NA_character_

      out[[state_name]] <- factor(
        coded_value,
        levels = unname(level_id)
      )

      variable_map_parts[[length(variable_map_parts) + 1L]] <- data.frame(
        condes_variable = state_name,
        variable = variable,
        source_type = "technical_state",
        stringsAsFactors = FALSE
      )

      category_map_parts[[length(category_map_parts) + 1L]] <- data.frame(
        condes_variable = state_name,
        condes_level = unname(level_id),
        condes_rowname = paste0(
          state_name,
          "=",
          unname(level_id)
        ),
        variable = variable,
        category = quanti.cat,
        source_type = "quantitative",
        stringsAsFactors = FALSE
      )

      next
    }

    factor_name <- sprintf("NCONDF%03d", k)
    x_chr <- as.character(x)

    raw_levels <- if (is.factor(x)) {
      levels(x)
    } else {
      unique(x_chr[!is.na(x_chr)])
    }

    raw_levels <- raw_levels[
      !is.na(raw_levels) &
        nzchar(raw_levels)
    ]

    level_id <- sprintf(
      "NCONDC%03d",
      seq_along(raw_levels)
    )
    names(level_id) <- raw_levels

    coded_value <- unname(
      level_id[
        match(x_chr, names(level_id))
      ]
    )
    coded_value[is.na(x_chr)] <- NA_character_

    out[[factor_name]] <- factor(
      coded_value,
      levels = unname(level_id)
    )

    variable_map_parts[[length(variable_map_parts) + 1L]] <- data.frame(
      condes_variable = factor_name,
      variable = variable,
      source_type = "qualitative",
      stringsAsFactors = FALSE
    )

    category_map_parts[[length(category_map_parts) + 1L]] <- data.frame(
      condes_variable = factor_name,
      condes_level = unname(level_id),
      condes_rowname = paste0(
        factor_name,
        "=",
        unname(level_id)
      ),
      variable = variable,
      category = raw_levels,
      source_type = "qualitative",
      stringsAsFactors = FALSE
    )
  }

  variable_map <- if (length(variable_map_parts) == 0L) {
    data.frame(
      condes_variable = character(0),
      variable = character(0),
      source_type = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    do.call(rbind, variable_map_parts)
  }

  category_map <- if (length(category_map_parts) == 0L) {
    data.frame(
      condes_variable = character(0),
      condes_level = character(0),
      condes_rowname = character(0),
      variable = character(0),
      category = character(0),
      source_type = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    do.call(rbind, category_map_parts)
  }

  rownames(variable_map) <- NULL
  rownames(category_map) <- NULL

  list(
    data = out,
    variable_map = variable_map,
    category_map = category_map
  )
}

.empty_condes_quantitative <- function() {
  data.frame(
    evidence_id = character(0),
    variable = character(0),
    correlation = numeric(0),
    abs_correlation = numeric(0),
    direction = character(0),
    p_value = numeric(0),
    rank = integer(0),
    stringsAsFactors = FALSE
  )
}


.empty_condes_qualitative <- function() {
  data.frame(
    evidence_id = character(0),
    variable = character(0),
    r2 = numeric(0),
    p_value = numeric(0),
    rank = integer(0),
    stringsAsFactors = FALSE
  )
}


.empty_condes_end_profile <- function() {
  data.frame(
    evidence_id = character(0),
    variable = character(0),
    category = character(0),
    source_type = character(0),
    estimate = numeric(0),
    abs_estimate = numeric(0),
    side = character(0),
    p_value = numeric(0),
    rank = integer(0),
    stringsAsFactors = FALSE
  )
}


.build_condes_quantitative <- function(res_cd,
                                        variable_map) {
  raw <- res_cd$quanti

  if (is.null(raw) || nrow(as.data.frame(raw)) == 0L) {
    return(.empty_condes_quantitative())
  }

  raw <- as.data.frame(raw)
  raw_variable <- rownames(raw)
  map_index <- match(
    raw_variable,
    variable_map$condes_variable
  )

  keep <- !is.na(map_index) &
    variable_map$source_type[map_index] == "quantitative"

  if (!any(keep)) {
    return(.empty_condes_quantitative())
  }

  raw <- raw[keep, , drop = FALSE]
  map_index <- map_index[keep]

  correlation <- .condes_numeric(raw[["correlation"]])

  out <- data.frame(
    evidence_id = NA_character_,
    variable = variable_map$variable[map_index],
    correlation = correlation,
    abs_correlation = abs(correlation),
    direction = ifelse(
      correlation >= 0,
      "positive",
      "negative"
    ),
    p_value = .condes_numeric(raw[["p.value"]]),
    rank = NA_integer_,
    stringsAsFactors = FALSE
  )

  out <- out[
    order(
      out$p_value,
      -out$abs_correlation,
      out$variable,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]

  out$rank <- seq_len(nrow(out))
  out$evidence_id <- sprintf(
    "CONDQ%03d",
    out$rank
  )
  rownames(out) <- NULL
  out
}

.build_condes_qualitative <- function(res_cd,
                                       variable_map) {
  raw <- res_cd$quali

  if (is.null(raw) || nrow(as.data.frame(raw)) == 0L) {
    return(.empty_condes_qualitative())
  }

  raw <- as.data.frame(raw)
  raw_variable <- rownames(raw)
  map_index <- match(
    raw_variable,
    variable_map$condes_variable
  )

  keep <- !is.na(map_index) &
    variable_map$source_type[map_index] == "qualitative"

  if (!any(keep)) {
    return(.empty_condes_qualitative())
  }

  raw <- raw[keep, , drop = FALSE]
  map_index <- map_index[keep]

  out <- data.frame(
    evidence_id = NA_character_,
    variable = variable_map$variable[map_index],
    r2 = .condes_numeric(raw[["R2"]]),
    p_value = .condes_numeric(raw[["p.value"]]),
    rank = NA_integer_,
    stringsAsFactors = FALSE
  )

  out <- out[
    order(
      out$p_value,
      -out$r2,
      out$variable,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]

  out$rank <- seq_len(nrow(out))
  out$evidence_id <- sprintf(
    "CONDF%03d",
    out$rank
  )
  rownames(out) <- NULL
  out
}

.build_condes_end_profiles <- function(res_cd,
                                      category_map) {
  raw <- res_cd$category

  if (is.null(raw) || nrow(as.data.frame(raw)) == 0L) {
    return(
      list(
        low = .empty_condes_end_profile(),
        high = .empty_condes_end_profile()
      )
    )
  }

  raw <- as.data.frame(raw)
  full_label <- rownames(raw)

  # FactoMineR prefixes each modality with its source variable name.
  # Match robustly without depending on the exact separator used internally.
  map_index <- vapply(
    full_label,
    function(label) {
      hits <- which(
        startsWith(
          label,
          category_map$condes_variable
        ) &
          endsWith(
            label,
            category_map$condes_level
          )
      )

      if (length(hits) == 1L) {
        return(as.integer(hits))
      }

      NA_integer_
    },
    integer(1)
  )

  estimate <- .condes_numeric(raw[["Estimate"]])
  p_value <- .condes_numeric(raw[["p.value"]])

  all_profiles <- data.frame(
    evidence_id = NA_character_,
    variable = category_map$variable[map_index],
    category = category_map$category[map_index],
    source_type = category_map$source_type[map_index],
    estimate = estimate,
    abs_estimate = abs(estimate),
    side = ifelse(
      estimate < 0,
      "low",
      ifelse(
        estimate > 0,
        "high",
        "neutral"
      )
    ),
    p_value = p_value,
    rank = NA_integer_,
    stringsAsFactors = FALSE
  )

  mapped <- !is.na(map_index)
  all_profiles <- all_profiles[
    mapped &
      all_profiles$side %in% c("low", "high"),
    ,
    drop = FALSE
  ]

  build_side <- function(side_name,
                         prefix) {
    out <- all_profiles[
      all_profiles$side == side_name,
      ,
      drop = FALSE
    ]

    if (nrow(out) == 0L) {
      return(.empty_condes_end_profile())
    }

    out <- out[
      order(
        out$p_value,
        -out$abs_estimate,
        out$variable,
        out$category,
        na.last = TRUE
      ),
      ,
      drop = FALSE
    ]

    out$rank <- seq_len(nrow(out))
    out$evidence_id <- sprintf(
      "%s%03d",
      prefix,
      out$rank
    )
    rownames(out) <- NULL
    out
  }

  list(
    low = build_side(
      "low",
      "CONDL"
    ),
    high = build_side(
      "high",
      "CONDH"
    )
  )
}

.build_condes_registry <- function(quantitative,
                                   qualitative,
                                   end_profiles) {
  registry_parts <- list()

  if (nrow(quantitative) > 0L) {
    registry_parts[[length(registry_parts) + 1L]] <- data.frame(
      evidence_id = quantitative$evidence_id,
      family = "quantitative_association",
      variable = quantitative$variable,
      category = NA_character_,
      direction = quantitative$direction,
      statistic = quantitative$correlation,
      statistic_name = "correlation",
      p_value = quantitative$p_value,
      rank = quantitative$rank,
      stringsAsFactors = FALSE
    )
  }

  if (nrow(qualitative) > 0L) {
    registry_parts[[length(registry_parts) + 1L]] <- data.frame(
      evidence_id = qualitative$evidence_id,
      family = "qualitative_association",
      variable = qualitative$variable,
      category = NA_character_,
      direction = "global",
      statistic = qualitative$r2,
      statistic_name = "R2",
      p_value = qualitative$p_value,
      rank = qualitative$rank,
      stringsAsFactors = FALSE
    )
  }

  for (side_name in c("low", "high")) {
    x <- end_profiles[[side_name]]

    if (nrow(x) == 0L) {
      next
    }

    registry_parts[[length(registry_parts) + 1L]] <- data.frame(
      evidence_id = x$evidence_id,
      family = "end_profile",
      variable = x$variable,
      category = x$category,
      direction = side_name,
      statistic = x$estimate,
      statistic_name = "Estimate",
      p_value = x$p_value,
      rank = x$rank,
      stringsAsFactors = FALSE
    )
  }

  if (length(registry_parts) == 0L) {
    return(
      data.frame(
        evidence_id = character(0),
        family = character(0),
        variable = character(0),
        category = character(0),
        direction = character(0),
        statistic = numeric(0),
        statistic_name = character(0),
        p_value = numeric(0),
        rank = integer(0),
        stringsAsFactors = FALSE
      )
    )
  }

  out <- do.call(rbind, registry_parts)
  rownames(out) <- NULL
  out
}


.build_continuous_profile_condes <- function(res_cd,
                                             augmented,
                                             dataset,
                                             num.var,
                                             proba,
                                             quanti.threshold,
                                             quanti.cat,
                                             weights = NULL) {
  quantitative <- .build_condes_quantitative(
    res_cd = res_cd,
    variable_map = augmented$variable_map
  )

  qualitative <- .build_condes_qualitative(
    res_cd = res_cd,
    variable_map = augmented$variable_map
  )

  end_profiles <- .build_condes_end_profiles(
    res_cd = res_cd,
    category_map = augmented$category_map
  )

  registry <- .build_condes_registry(
    quantitative = quantitative,
    qualitative = qualitative,
    end_profiles = end_profiles
  )

  target_variable <- if (is.null(colnames(dataset))) {
    paste0("V", num.var)
  } else {
    colnames(dataset)[[num.var]]
  }

  out <- list(
    target = list(
      variable = target_variable,
      index = as.integer(num.var)
    ),
    quantitative_associations = quantitative,
    qualitative_associations = qualitative,
    end_profiles = end_profiles,
    evidence_registry = registry,
    metrics = list(
      n_quantitative_associations = as.integer(nrow(quantitative)),
      n_qualitative_associations = as.integer(nrow(qualitative)),
      n_low_end_profiles = as.integer(nrow(end_profiles$low)),
      n_high_end_profiles = as.integer(nrow(end_profiles$high))
    ),
    settings = list(
      num_var = as.integer(num.var),
      proba = proba,
      quanti_threshold = quanti.threshold,
      quanti_cat = quanti.cat,
      weights_supplied = !is.null(weights),
      statistical_source = "single_condes_on_augmented_data"
    ),
    metadata = list(
      n_observations = as.integer(nrow(dataset)),
      n_variables = as.integer(ncol(dataset))
    )
  )

  class(out) <- c(
    "nail_condes_continuous_profile",
    "list"
  )
  out
}

.validate_continuous_profile_condes <- function(x) {
  required <- c(
    "target",
    "quantitative_associations",
    "qualitative_associations",
    "end_profiles",
    "evidence_registry",
    "settings",
    "metadata"
  )

  if (!is.list(x) || !all(required %in% names(x))) {
    stop(
      "Invalid internal `continuous_profile` object.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# ===========================================================================
# Deterministic interpretation selection
# ===========================================================================

.select_condes_ranked <- function(df,
                                  sample_pct,
                                  sample_method = c(
                                    "stratified",
                                    "top"
                                  ),
                                  preserve_direction = FALSE) {
  sample_method <- match.arg(sample_method)

  if (!is.data.frame(df) || nrow(df) == 0L) {
    return(df)
  }

  n_available <- nrow(df)

  if (sample_pct <= 0) {
    return(df[0, , drop = FALSE])
  }

  n_keep <- if (sample_pct >= 1) {
    n_available
  } else {
    ceiling(n_available * sample_pct)
  }

  n_keep <- min(n_keep, n_available)

  if (n_keep >= n_available) {
    return(df)
  }

  if (identical(sample_method, "top") || n_keep <= 2L) {
    return(
      df[
        seq_len(n_keep),
        ,
        drop = FALSE
      ]
    )
  }

  n_anchor <- min(
    n_keep - 1L,
    max(2L, ceiling(0.60 * n_keep))
  )
  n_explore <- n_keep - n_anchor

  anchor_idx <- seq_len(n_anchor)
  remaining_idx <- setdiff(
    seq_len(n_available),
    anchor_idx
  )
  explore_idx <- integer(0)

  if (isTRUE(preserve_direction) &&
      "direction" %in% names(df) &&
      n_explore > 0L) {
    anchor_direction <- unique(
      as.character(df$direction[anchor_idx])
    )
    available_direction <- intersect(
      c("positive", "negative"),
      unique(as.character(df$direction))
    )
    missing_direction <- setdiff(
      available_direction,
      anchor_direction
    )

    if (length(missing_direction) > 0L) {
      opposite_idx <- which(
        df$direction %in% missing_direction &
          seq_len(n_available) %in% remaining_idx
      )[1L]

      if (length(opposite_idx) > 0L &&
          !is.na(opposite_idx)) {
        explore_idx <- c(
          explore_idx,
          opposite_idx
        )
      }
    }
  }

  slots_left <- n_explore - length(explore_idx)

  if (slots_left > 0L) {
    exploration_pool <- setdiff(
      remaining_idx,
      explore_idx
    )

    if (length(exploration_pool) <= slots_left) {
      explore_idx <- c(
        explore_idx,
        exploration_pool
      )
    } else {
      probs <- seq_len(slots_left) / (slots_left + 1)
      pool_positions <- unique(
        as.integer(
          round(
            1 + probs * (length(exploration_pool) - 1)
          )
        )
      )

      pool_positions <- pmax(
        1L,
        pmin(
          length(exploration_pool),
          pool_positions
        )
      )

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

  selected_idx <- sort(
    unique(
      c(anchor_idx, explore_idx)
    )
  )

  if (length(selected_idx) < n_keep) {
    completion <- setdiff(
      seq_len(n_available),
      selected_idx
    )
    selected_idx <- c(
      selected_idx,
      utils::head(
        completion,
        n_keep - length(selected_idx)
      )
    )
  }

  selected_idx <- sort(
    unique(selected_idx)
  )[seq_len(n_keep)]

  out <- df[
    selected_idx,
    ,
    drop = FALSE
  ]
  rownames(out) <- NULL
  out
}


.build_interpretation_evidence_condes <- function(continuous_profile,
                                                  sample_pct = 1,
                                                  sample_method = c(
                                                    "stratified",
                                                    "top"
                                                  )) {
  sample_method <- match.arg(sample_method)
  .validate_continuous_profile_condes(continuous_profile)

  quantitative <- .select_condes_ranked(
    continuous_profile$quantitative_associations,
    sample_pct = sample_pct,
    sample_method = sample_method,
    preserve_direction = TRUE
  )

  qualitative <- .select_condes_ranked(
    continuous_profile$qualitative_associations,
    sample_pct = sample_pct,
    sample_method = sample_method,
    preserve_direction = FALSE
  )

  low <- .select_condes_ranked(
    continuous_profile$end_profiles$low,
    sample_pct = sample_pct,
    sample_method = sample_method,
    preserve_direction = FALSE
  )

  high <- .select_condes_ranked(
    continuous_profile$end_profiles$high,
    sample_pct = sample_pct,
    sample_method = sample_method,
    preserve_direction = FALSE
  )

  out <- list(
    target = continuous_profile$target,
    quantitative_associations = quantitative,
    qualitative_associations = qualitative,
    end_profiles = list(
      low = low,
      high = high
    ),
    selected_evidence_ids = c(
      quantitative$evidence_id,
      qualitative$evidence_id,
      low$evidence_id,
      high$evidence_id
    ),
    settings = list(
      sample_pct = sample_pct,
      sample_method = sample_method,
      selection_rule = if (identical(sample_method, "top")) {
        paste(
          "Within each evidence family, retain the strongest",
          "ceiling(n * sample.pct) items."
        )
      } else {
        paste(
          "Within each evidence family, preserve a statistical anchor",
          "and deterministically explore lower-ranked retained evidence."
        )
      }
    )
  )

  class(out) <- c(
    "nail_condes_interpretation_evidence",
    "list"
  )
  out
}


# ===========================================================================
# Semantic-facing evidence
# ===========================================================================

.condes_quantitative_fact <- function(row,
                                      target_label) {
  direction_word <- if (identical(row$direction, "positive")) {
    "POSITIVELY"
  } else {
    "NEGATIVELY"
  }

  paste0(
    'Variable "', row$variable, '" is ', direction_word,
    ' associated with "', target_label, '"',
    " (correlation=", sprintf("%.2f", row$correlation),
    "; p.value=", .condes_p_text(row$p_value), ")."
  )
}


.condes_qualitative_fact <- function(row,
                                     target_label) {
  paste0(
    'Qualitative variable "', row$variable,
    '" is globally associated with "', target_label, '"',
    " (R2=", sprintf("%.2f", row$r2),
    "; p.value=", .condes_p_text(row$p_value), ")."
  )
}


.condes_end_fact <- function(row,
                             target_label) {
  side_word <- if (identical(row$side, "low")) {
    "LOWER"
  } else {
    "HIGHER"
  }

  if (identical(row$source_type, "quantitative")) {
    return(
      paste0(
        'For variable "', row$variable, '", the state "',
        row$category, '" is associated with the ', side_word,
        ' end of "', target_label, '"',
        " (Estimate=", sprintf("%.2f", row$estimate),
        "; p.value=", .condes_p_text(row$p_value), ")."
      )
    )
  }

  paste0(
    'Category "', row$category, '" of variable "',
    row$variable, '" is associated with the ', side_word,
    ' end of "', target_label, '"',
    " (Estimate=", sprintf("%.2f", row$estimate),
    "; p.value=", .condes_p_text(row$p_value), ")."
  )
}


.condes_fact_lines <- function(df,
                               FUN,
                               target_label,
                               empty_text) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    return(empty_text)
  }

  paste0(
    "- ",
    vapply(
      seq_len(nrow(df)),
      function(i) {
        FUN(
          df[i, , drop = FALSE],
          target_label = target_label
        )
      },
      character(1)
    )
  )
}


.build_semantic_facing_evidence_condes <- function(interpretation_evidence,
                                                   target_label) {
  quantitative_lines <- .condes_fact_lines(
    interpretation_evidence$quantitative_associations,
    FUN = .condes_quantitative_fact,
    target_label = target_label,
    empty_text = "*No retained continuous-variable association is available.*"
  )

  qualitative_lines <- .condes_fact_lines(
    interpretation_evidence$qualitative_associations,
    FUN = .condes_qualitative_fact,
    target_label = target_label,
    empty_text = "*No retained global qualitative-variable association is available.*"
  )

  low_lines <- .condes_fact_lines(
    interpretation_evidence$end_profiles$low,
    FUN = .condes_end_fact,
    target_label = target_label,
    empty_text = "*No retained low-end profile is available.*"
  )

  high_lines <- .condes_fact_lines(
    interpretation_evidence$end_profiles$high,
    FUN = .condes_end_fact,
    target_label = target_label,
    empty_text = "*No retained high-end profile is available.*"
  )

  prompt_text <- paste(
    "## Variable-level evidence",
    "",
    "### Continuous variables",
    paste(quantitative_lines, collapse = "\n"),
    "",
    "### Qualitative variables",
    paste(qualitative_lines, collapse = "\n"),
    "",
    "## End-profile evidence",
    "",
    "### Lower end",
    paste(low_lines, collapse = "\n"),
    "",
    "### Higher end",
    paste(high_lines, collapse = "\n"),
    sep = "\n"
  )

  out <- list(
    target_label = target_label,
    quantitative_facts = quantitative_lines,
    qualitative_facts = qualitative_lines,
    low_end_facts = low_lines,
    high_end_facts = high_lines,
    prompt_text = prompt_text
  )

  class(out) <- c(
    "nail_condes_semantic_facing_evidence",
    "list"
  )
  out
}


# ===========================================================================
# Prompt builders
# ===========================================================================

build_guide_condes <- function(mode = c("standard", "latent"),
                               target_label = "the target variable",
                               proba = 0.05,
                               sample.pct = 1,
                               sample.method = c("stratified", "top"),
                               quanti.threshold = 1,
                               quanti.cat = c("Above-average value", "Below-average value", "Intermediate value")) {
  mode <- match.arg(mode)
  sample.method <- match.arg(sample.method)

  paste(
    "The results come from `FactoMineR::condes()` and describe the associations of one quantitative target with other variables. R has performed the statistical calculations; interpret the displayed evidence without inventing additional findings.",
    "For quantitative predictors, a POSITIVE correlation means that higher predictor values tend to accompany higher target values; a NEGATIVE correlation means that higher predictor values tend to accompany lower target values. The absolute correlation indicates the strength of the linear association. Interpret directions according to the meaning and orientation of each variable's scale.",
    "For qualitative predictors, R\u00B2 describes the overall association between the variable and the target. It has no direction and does not identify the contribution of any particular category.",
    "A positive or negative Estimate indicates that a category is associated with higher or lower target values, respectively, relative to the reference of the fitted one-factor model (sum-to-zero coding). Estimate is expressed in the target's units. It is not necessarily a difference from the overall sample mean or an effect adjusted for other predictors.",
    paste0("Derived states use the labels \"", quanti.cat[[1L]], "\" for high values, \"", quanti.cat[[2L]], "\" for low values, and \"", quanti.cat[[3L]], "\" for intermediate values. They come from the original quantitative predictors. They are not independent measurements. Use them to illustrate or qualify the continuous associations, not as separate confirmations."),
    "Statistical significance does not measure association strength or substantive importance.",
    "Preserve the meaning of variables and categories, including negations and reverse-worded labels. Use the study context to understand the measurements, without treating that context as additional statistical evidence. Do not infer causality from these associations.",
    sep = "\n\n"
  )
}

build_request_condes <- function(
    mode = c("standard", "latent"),
    target_concept = "the target concept",
    target_label = "the target variable") {
  mode <- match.arg(mode)

  if (mode == "standard") {
    return(
      paste0(
        'Interpret the observed continuous variable "',
        target_label,
        '".'
      )
    )
  }

  paste0(
    'Interpret "',
    target_label,
    '" as one continuous latent or synthetic dimension.'
  )
}


.build_condes_interpretation <- function(
    mode = c("standard", "latent"),
    target_concept = "the target concept",
    target_label = "the target variable",
    source_target = target_label) {
  mode <- match.arg(mode)

  # The approved scientific interpretation applies to both modes.
  core <- paste(
    "Interpret the quantitative target by considering its statistical associations jointly, rather than describing variables one by one. Identify meaningful patterns associated with lower and higher target values, and develop a substantive synthesis of what emerges from their combination.",
    "Use the study context to connect findings conceptually, while grounding your interpretation in the provided evidence. Do not present these connections as statistically demonstrated relationships between predictors or causal mechanisms. When the results reveal several distinct aspects of the target, describe them without forcing a single overarching interpretation.",
    sep = "\n\n"
  )

  identity <- if (identical(mode, "standard")) {
    paste(
      "The target is an observed quantitative variable. Preserve its original name and measured meaning.",
      "Interpret how the displayed associations characterize its lower and higher values. A broader substantive interpretation may emerge from these associations, but do not replace the observed variable with an inferred latent construct.",
      sep = "\n\n"
    )
  } else {
    paste(
      "The target is a constructed quantitative dimension whose substantive meaning must be inferred from its statistical associations. Its original identifier must be preserved.",
      "Interpret the contrast between lower and higher values to identify what the dimension represents. When the numerical orientation is arbitrary, describe the direction as a property of the dimension rather than as an evaluative judgment.",
      "When supported by the evidence, propose a concise, meaningful name that captures the dimension's main interpretation. Keep the original identifier alongside the proposed name.",
      "Do not force a single name or interpretation when the associations are too heterogeneous or insufficiently informative.",
      sep = "\n\n"
    )
  }

  # Preserve the pre-existing public target_concept semantics when supplied:
  # it is interpretive context, not a statistical fact or mandatory name.
  if (identical(mode, "latent") &&
      !identical(target_concept, "the target concept")) {
    identity <- paste(
      identity,
      paste0(
        'Use "', target_concept,
        '" only as contextual guidance; do not force that label if the evidence supports a more precise or different continuum.'
      ),
      sep = "\n\n"
    )
  }

  # A caller can provide a display label distinct from the actual R variable.
  # Preserve both identities without changing canonical target metadata.
  if (!identical(source_target, target_label)) {
    identity <- paste(
      identity,
      paste0(
        'Original data-variable identifier: "', source_target,
        '". Analyst-provided display label: "', target_label,
        '". Preserve the original identifier alongside the display label.'
      ),
      sep = "\n\n"
    )
  }

  task <- paste0(
    'Interpret the quantitative target "', target_label,
    '" using the displayed statistical evidence and the user\'s analytical request.'
  )

  paste(
    core,
    "### Target Identity",
    identity,
    "### Task",
    task,
    sep = "\n\n"
  )
}

.build_condes_prompt_blocks <- function(context,
                                         reading,
                                         question,
                                         interpretation,
                                         evidence,
                                         output) {
  blocks <- list(
    context = context,
    reading = reading,
    question = question,
    interpretation = interpretation,
    evidence = evidence,
    output = output
  )

  expected_names <- c(
    "context",
    "reading",
    "question",
    "interpretation",
    "evidence",
    "output"
  )

  if (!identical(names(blocks), expected_names)) {
    stop(
      "Internal CONDES prompt blocks do not have the expected names.",
      call. = FALSE
    )
  }

  blocks
}


.render_condes_prompt <- function(blocks) {
  expected_names <- c(
    "context",
    "reading",
    "question",
    "interpretation",
    "evidence",
    "output"
  )

  if (!is.list(blocks) || !identical(names(blocks), expected_names)) {
    stop(
      paste(
        "`blocks` must be the ordered six-block CONDES prompt object",
        "with names context, reading, question, interpretation, evidence, output."
      ),
      call. = FALSE
    )
  }

  headings <- c(
    context = "# Introduction",
    reading = "## How to Read the Evidence",
    question = "# Analytical Question",
    interpretation = "## Interpretation Rules",
    evidence = "# Data",
    output = "# Final Output Requirements"
  )

  sections <- vapply(
    expected_names,
    function(name) {
      value <- blocks[[name]]
      if (is.null(value) || length(value) == 0L) {
        return("")
      }
      if (!is.character(value) || length(value) != 1L) {
        stop(
          paste0(
            "CONDES prompt block `",
            name,
            "` must be NULL, empty, or one character string."
          ),
          call. = FALSE
        )
      }
      if (!nzchar(trimws(value))) {
        return("")
      }
      paste(headings[[name]], value, sep = "\n\n")
    },
    character(1)
  )

  sections <- sections[nzchar(sections)]
  normalize_blank_lines(
    paste(sections, collapse = "\n\n---\n\n")
  )
}


build_conclusion_condes <- function(
    mode = c("standard", "latent"),
    target_label = "the target variable",
    evidence_available = TRUE) {
  mode <- match.arg(mode)

  lines <- c(
    "Write a clear, substantive interpretation of the quantitative target. Present the main characteristics associated with its lower and higher values, and explain the overall contrast they suggest.",
    "Support your interpretation with the most relevant statistical findings, while acknowledging important limitations. Favor a meaningful synthesis over repetitive numerical reporting."
  )

  if (!isTRUE(evidence_available)) {
    lines <- c(
      lines,
      "No retained statistical evidence is available under the current threshold and selection settings. State this limitation explicitly and do not characterize the target beyond the absence of displayed evidence."
    )
  }

  paste(lines, collapse = "\n\n")
}


.validate_condes_prompt_overrides <- function(prompt_overrides) {
  if (is.null(prompt_overrides)) {
    return(NULL)
  }

  if (!is.list(prompt_overrides)) {
    stop("`prompt_overrides` must be a named list.", call. = FALSE)
  }

  block_names <- names(prompt_overrides)
  if (length(prompt_overrides) == 0L ||
      is.null(block_names) ||
      anyNA(block_names) ||
      any(!nzchar(block_names))) {
    stop("`prompt_overrides` must be a named list.", call. = FALSE)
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
      paste0(
        "Unknown `prompt_overrides` block(s): ",
        paste(unknown, collapse = ", "),
        ". Allowed blocks are: ",
        paste(allowed, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  invalid <- vapply(
    prompt_overrides,
    function(value) {
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(trimws(value))
    },
    logical(1)
  )
  if (any(invalid)) {
    stop(
      paste0(
        "Each `prompt_overrides` block must be one non-empty, non-NA character string; invalid block(s): ",
        paste(names(prompt_overrides)[invalid], collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  prompt_overrides
}


#' Return the approved default CONDES prompt blocks
#'
#' @param interpretation_mode Either `"standard"` for an observed quantitative
#'   target or `"latent"` for a constructed dimension.
#' @param target_label Display label used in the prompt. It must not duplicate
#'   the name of a predictor when it differs from the analyzed target name;
#'   such a collision would make the semantic evidence ambiguous and is
#'   rejected explicitly.
#' @param target_concept Optional contextual guidance used in latent mode.
#' @param source_target Original data-variable identifier. Use this when
#'   `target_label` differs from the column name.
#' @param proba Statistical threshold used in the surrounding CONDES call.
#' @param sample.pct Proportion of evidence selected for the prompt.
#' @param sample.method Evidence selection method used in the surrounding call.
#' @param quanti.threshold Threshold used for derived quantitative states.
#' @return A named list containing the default `reading` and `interpretation`
#'   blocks. The blocks do not contain dataset-specific evidence.
#' @examples
#' condes_defaults <- nail_condes_default_blocks(
#'   interpretation_mode = "latent",
#'   target_label = "first PCA dimension",
#'   source_target = "Dim1"
#' )
#' names(condes_defaults)
#' cat(substr(condes_defaults$reading, 1, 300), "\n")
#' @export
nail_condes_default_blocks <- function(
    interpretation_mode = c("standard", "latent"),
    target_label = "the target variable",
    target_concept = "the target concept",
    source_target = target_label,
    proba = 0.05,
    sample.pct = 1,
    sample.method = c("stratified", "top"),
    quanti.threshold = 1) {
  interpretation_mode <- match.arg(interpretation_mode)
  sample.method <- match.arg(sample.method)

  character_arguments <- c(
    target_label = target_label,
    target_concept = target_concept,
    source_target = source_target
  )
  invalid_character <- vapply(
    character_arguments,
    function(value) {
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(trimws(value))
    },
    logical(1)
  )
  if (any(invalid_character)) {
    stop(
      paste0(
        "`target_label`, `target_concept`, and `source_target` must be one non-empty, non-NA character string; invalid argument(s): ",
        paste(names(character_arguments)[invalid_character], collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  list(
    reading = build_guide_condes(
      mode = interpretation_mode,
      target_label = target_label,
      proba = proba,
      sample.pct = sample.pct,
      sample.method = sample.method,
      quanti.threshold = quanti.threshold,
      quanti.cat = c("Above-average value", "Below-average value", "Intermediate value")
    ),
    interpretation = .build_condes_interpretation(
      mode = interpretation_mode,
      target_concept = target_concept,
      target_label = target_label,
      source_target = source_target
    )
  )
}

# ===========================================================================
# LLM IO and artifact attachment
# ===========================================================================

.condes_backend_response_text <- function(x) {
  if (is.data.frame(x) &&
      "response" %in% names(x) &&
      nrow(x) > 0L) {
    return(
      paste(
        as.character(x$response),
        collapse = "\n"
      )
    )
  }

  if (is.list(x) && !is.null(x$response)) {
    return(
      paste(
        as.character(x$response),
        collapse = "\n"
      )
    )
  }

  if (is.character(x)) {
    return(
      paste(
        x,
        collapse = "\n"
      )
    )
  }

  stop(
    paste(
      "The condes LLM backend result does not contain",
      "a readable raw response."
    ),
    call. = FALSE
  )
}


.attach_condes_artifacts <- function(x,
                                     continuous_profile,
                                     interpretation_evidence,
                                     semantic_facing_evidence,
                                     prompt_blocks,
                                     prompt,
                                     response,
                                     condes_result,
                                     condes_profile_result,
                                     condes_settings,
                                     target_label) {
  prompt_list <- stats::setNames(
    list(prompt),
    target_label
  )

  response_list <- if (is.null(response)) {
    NULL
  } else {
    stats::setNames(
      list(response),
      target_label
    )
  }

  attr(x, "continuous_profile") <- continuous_profile
  attr(x, "interpretation_evidence") <- interpretation_evidence
  attr(x, "semantic_facing_evidence") <- semantic_facing_evidence
  attr(x, "condes_prompt_blocks") <- prompt_blocks
  attr(x, "condes_prompt") <- prompt

  # Historical raw objects retained as compatibility/direct-evidence views.
  attr(x, "condes_result") <- condes_result
  # Deprecated compatibility alias. Both attributes contain the same single
  # `FactoMineR::condes()` result; no second statistical analysis is run.
  attr(x, "condes_profile_result") <- condes_profile_result

  attr(x, "condes_settings") <- condes_settings
  attr(x, "llm_io") <- .new_nail_llm_io(
    stage = "interpretation",
    prompts = prompt_list,
    responses = response_list,
    metadata = list(
      analysis = "nail_condes",
      scope = "continuous_target",
      provider = condes_settings$provider,
      model = condes_settings$model,
      interpretation_mode = condes_settings$interpretation_mode,
      target_label = target_label
    )
  )

  x
}


# ===========================================================================
# Main
# ===========================================================================

#' Describe a numeric variable
#'
#' @description
#' `nail_condes()` starts with one numeric variable (the **target**) and
#' finds the other variables statistically associated with it. It can be a
#' measured value (such as a sensory liking score) or a constructed score
#' (such as a PCA or MCA dimension).
#'
#' R does the calculations in a single call to [FactoMineR::condes()].
#' NaileR organizes the results into a prompt for an optional written
#' interpretation by a language model (LLM). The LLM does not perform
#' or check the statistical calculations.
#'
#' @details
#' ## Two modes
#'
#' - `"standard"` (default): interpret an observed target while keeping its
#'   original measured meaning. Describe its lower and higher values.
#' - `"latent"`: interpret the two ends of a constructed dimension to
#'   understand what it may represent. Positive axis values are not
#'   necessarily better or more desirable.
#'
#' Use the meaning and units of each variable when interpreting directions.
#' For example, a shorter running time may indicate a better performance,
#' while a longer jump may do so. Whether a higher or lower value is better
#' depends on what the variable measures and its units.
#' Associations are not proof of cause. Answers about attitudes should not
#' be presented as observed behavior.
#'
#' ## Reading the results
#'
#' - For numeric explanatory variables, a correlation shows direction
#'   (its sign) and linear strength (its absolute value).
#' - For categorical explanatory variables, `R2` describes the overall
#'   association with the target, not the role of any one category.
#' - A category may be associated with higher or lower target values.
#'   Its `Estimate` indicates direction and size in target units. It is
#'   calculated from a separate one-factor model with sum-to-zero coding,
#'   so it is not necessarily a difference from the overall mean and is
#'   not adjusted for other predictors.
#' - A small p-value does not necessarily mean a large or important effect.
#'
#' To help describe the ends of the target, NaileR also creates low,
#' intermediate, and high states from **numeric explanatory variables**.
#' With `quanti.threshold = 1`, low and high start one standard deviation
#' below or above the explanatory variable's mean. These states describe
#' the predictors, not the target, and are not independent evidence.
#'
#' ## Selecting what the LLM sees
#'
#' R first calculates the statistical results and keeps the complete statistical
#' profile. `proba` sets the statistical significance threshold and may change
#' which results are available. `sample.pct` controls how many eligible results
#' are shown to the LLM, separately within each family of results: it does
#' **not** select data rows or people. With `sample.pct < 1`, `"top"` keeps
#' the highest-ranked results; `"stratified"` (default) keeps strong results
#' and includes some lower-ranked ones in a repeatable, non-random way.
#' Unlike `proba`, neither `sample.pct` nor `sample.method` changes the
#' full statistical profile (`continuous_profile`).
#'
#' ## Talking to the LLM
#'
#' NaileR prepares six prompt parts: `context`, `reading`, `question`,
#' `interpretation`, `evidence`, and `output`.
#' - `introduction`: describe the study, the meaning and units of variables.
#' - `request`: ask the question the interpretation should answer.
#' - `conclusion`: say how the final answer should be written.
#'
#' These texts provide context, **not additional statistical results**.
#' `target_label` optionally replaces the target's displayed name, without
#' changing the data. In latent mode, `target_concept` can suggest a theme
#' to examine but must not force a predefined meaning.
#'
#' For advanced use, `prompt_overrides` replaces the complete `reading`
#' and/or `interpretation` prompt part, including its scientific safeguards.
#' To add to the safeguards instead, use [nail_condes_default_blocks()].
#'
#' With `generate = FALSE` (default), no LLM is contacted: NaileR returns
#' the prompt. With `generate = TRUE`, it sends the prompt to the selected
#' LLM. The statistical results are available in both cases.
#'
#' @param dataset Data frame with a numeric target and at least one other
#'   variable. Each row represents one observation or unit of analysis.
#' @param num.var Column number of the numeric target.
#' @param introduction Optional study context, such as the population,
#'   the meaning and units of variables or the direction of their scales.
#'   When `NULL`, NaileR prepares a default introduction.
#' @param request Optional analytical question for the LLM. When `NULL`,
#'   NaileR prepares a default question for the selected mode.
#' @param conclusion Optional instructions for the final interpretation.
#'   When `NULL`, default output instructions are used.
#' @param interpretation_mode `"standard"` (default) for an observed target,
#'   or `"latent"` for a score whose meaning must be interpreted.
#' @param target_concept Optional theme suggested in latent mode. It is
#'   not statistical evidence or a name that the LLM must use. The default
#'   (`"the target concept"`) does not add a theme.
#' @param target_label Optional target name shown in the prompt. When `NULL`,
#'   the original column name is used. The name must not match another
#'   explanatory variable. The target's statistical identity is unchanged.
#' @param quanti.threshold Non-negative threshold (standard deviation units)
#'   for creating low/high states of numeric predictors. At `1`, low is at
#'   most -1 SD and high is at least +1 SD; other finite values are intermediate.
#' @param quanti.cat Exactly three distinct labels, in the order high, low,
#'   intermediate, for the derived states of numeric predictors. Defaults to
#'   `c("Above-average value", "Below-average value", "Intermediate value")`.
#' @param weights Optional non-negative weights, one per data row, passed
#'   to [FactoMineR::condes()] and used to standardize numeric predictors.
#'   Their statistical interpretation depends on the weighting scheme.
#' @param proba Significance threshold used by [FactoMineR::condes()]
#'   (default `0.05`).
#' @param sample.pct Share of eligible results shown to the LLM within
#'   each family of evidence (default `1`). It does **not** sample data rows.
#' @param sample.method How to select results when `sample.pct < 1`:
#'   `"stratified"` (default) or `"top"`. This changes only the evidence
#'   shown to the LLM, not `continuous_profile`.
#' @param prompt_overrides Optional named list replacing the complete
#'   `reading` and/or `interpretation` prompt part. Each value must be one
#'   non-empty string. Replacing a block also removes its safeguards.
#'   Use [nail_condes_default_blocks()] to extend a block instead.
#' @param provider LLM service, `"ollama"` (default) or `"gemini"`.
#' @param model Model name. If omitted, use `"llama3"` for Ollama or
#'   `"gemini-2.5-flash"` for Gemini. Explicit choices are respected.
#' @param generate `FALSE` (default) returns the prompt without calling
#'   an LLM; `TRUE` requests the LLM's interpretation.
#' @param ... Additional provider-specific model options. Invalid or
#'   incompatible options cause an error.
#'
#' @return
#' With `generate = FALSE`, a text prompt (character string); with
#' `generate = TRUE`, the backend response data frame. Statistical results
#' and other details are stored as **attributes** of this result, not
#' as `$` components:
#'
#' - `continuous_profile`: complete statistical results from R, with
#'   associations, end profiles, p-values, and stable evidence identifiers.
#' - `interpretation_evidence`: results selected for the LLM.
#' - `semantic_facing_evidence`: factual statements built from these results.
#' - `llm_io`: exact prompt and, after generation, raw LLM response.
#' - `condes_result`: original result from the single `condes()` calculation.
#' - `condes_profile_result`: deprecated alias of `condes_result`.
#' - `condes_settings`: settings used for the analysis.
#'
#' Use [nail_evidence()] to inspect the statistical evidence,
#' [nail_prompt()] to read the prompt, [nail_prompt_blocks()] to inspect its
#' instructions, and [nail_response()] to read the LLM response after
#' generation.
#'
#' @seealso [FactoMineR::condes()], [nail_condes_default_blocks()],
#'   [nail_qda_space()], [nail_evidence()], [nail_prompt()],
#'   [nail_prompt_blocks()], [nail_response()]
#'
#' @export
#' @examples
#' ## 1. Decathlon: characterize an observed performance variable
#' # Question: which event measurements are associated with the observed rank?
#' data(decathlon, package = "FactoMineR")
#' decathlon_introduction <- paste(
#'   "This example uses observed decathlon performance variables.",
#'   "Rank is the observed target; the other event variables are quantitative",
#'   "measurements used to characterize its profile."
#' )
#' decathlon_request <- paste(
#'   "Describe the quantitative associations with observed Rank values.",
#'   "Use the retained evidence, distinguish observations from hypotheses,",
#'   "and do not infer causes or athletic ability beyond these data."
#' )
#' condes_preview <- nail_condes(
#'   dataset = decathlon,
#'   num.var = 11,
#'   interpretation_mode = "standard",
#'   introduction = decathlon_introduction,
#'   request = decathlon_request,
#'   generate = FALSE
#' )
#' condes_evidence <- nail_evidence(condes_preview)
#' condes_prompt <- nail_prompt(condes_preview, print = FALSE)
#' condes_evidence
#' condes_prompt
#'
#' # Extend the default latent interpretation rules explicitly.
#' latent_defaults <- nail_condes_default_blocks(
#'   interpretation_mode = "latent",
#'   target_label = "Points",
#'   source_target = "Points"
#' )
#' condes_custom <- nail_condes(
#'   dataset = decathlon,
#'   num.var = 12,
#'   interpretation_mode = "latent",
#'   prompt_overrides = list(
#'     interpretation = paste(
#'       latent_defaults$interpretation,
#'       "Pay particular attention to the asymmetry between the two ends.",
#'       sep = "\n\n"
#'     )
#'   ),
#'   generate = FALSE
#' )
#' nail_prompt(condes_custom, print = FALSE)
#'
#' # The evidence is the retained quantitative profile. The prompt is the
#' # exact request prepared for an optional interpretation.
#'
#' ## 2. A constructed score should be interpreted in latent mode.
#' pca <- FactoMineR::PCA(
#'   decathlon[, 1:10],
#'   scale.unit = TRUE,
#'   graph = FALSE
#' )
#' decathlon_dim1 <- data.frame(
#'   Dim1 = pca$ind$coord[, 1],
#'   decathlon[, 1:10],
#'   check.names = FALSE
#' )
#' condes_latent <- nail_condes(
#'   decathlon_dim1,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   generate = FALSE
#' )
#' nail_evidence(condes_latent)
#' cat(substr(nail_prompt(condes_latent, print = FALSE), 1, 600), "\n")
#'
#' # A first ACM dimension: agribusiness expectations.
#' data(agri_studies, package = "NaileR")
#' agri_mca <- FactoMineR::MCA(
#'   agri_studies,
#'   quali.sup = 39:42,
#'   graph = FALSE
#' )
#' agri_work <- data.frame(
#'   Dim1 = agri_mca$ind$coord[, 1],
#'   agri_studies,
#'   check.names = FALSE
#' )
#' agri_condes <- nail_condes(
#'   agri_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   introduction = paste(
#'     "Students ranked 38 statements about agribusiness studies and then",
#'     "answered four personal questions. The first ACM dimension is a",
#'     "constructed contrast in these reported expectations."
#'   ),
#'   request = paste(
#'     "Interpret the opposition between the two ends of Dim1 using the",
#'     "retained associations. Do not infer causes or general abilities from",
#'     "these reported expectations."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(agri_condes)
#' cat(substr(nail_prompt(agri_condes, print = FALSE), 1, 600), "\n")
#'
#' # A second ACM dimension example: perceptions of public speaking.
#' data(glossophobia, package = "NaileR")
#' gloss_mca <- FactoMineR::MCA(
#'   glossophobia,
#'   quali.sup = 26:41,
#'   graph = FALSE
#' )
#' gloss_work <- data.frame(
#'   Dim1 = gloss_mca$ind$coord[, 1],
#'   glossophobia,
#'   check.names = FALSE
#' )
#' gloss_condes <- nail_condes(
#'   gloss_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   introduction = paste(
#'     "Participants ranked 25 descriptions of speaking in public and",
#'     "answered personal questions. Dim1 is a constructed contrast in",
#'     "these reported perceptions, not a clinical diagnosis."
#'   ),
#'   request = paste(
#'     "Describe the opposition between lower and higher Dim1 values from",
#'     "the displayed evidence, preserving uncertainty and avoiding causal",
#'     "or psychological claims not contained in the survey."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(gloss_condes)
#' cat(substr(nail_prompt(gloss_condes, print = FALSE), 1, 600), "\n")
#'
#' # An AFC dimension: row profiles of the beard contingency table.
#' # The profile columns are derived from the same table and are not treated
#' # as independent individual-level measurements.
#' data(beard_cont, package = "NaileR")
#' beard_ca <- FactoMineR::CA(beard_cont, graph = FALSE)
#' beard_profiles <- sweep(
#'   as.matrix(beard_cont),
#'   1,
#'   rowSums(beard_cont),
#'   "/"
#' )
#' beard_work <- data.frame(
#'   Dim1 = beard_ca$row$coord[, 1],
#'   beard_profiles,
#'   check.names = FALSE
#' )
#' beard_condes <- nail_condes(
#'   beard_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   introduction = paste(
#'     "The rows are eight observed beard types and the columns are words",
#'     "used to describe them. Row profiles from this same contingency table",
#'     "are used to characterize the first correspondence dimension."
#'   ),
#'   request = paste(
#'     "Describe the opposition between the two ends of the first AFC",
#'     "dimension from the displayed row-profile evidence. Do not treat it",
#'     "as an individual-level survey or infer causes."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(beard_condes)
#' cat(substr(nail_prompt(beard_condes, print = FALSE), 1, 600), "\n")
#'
#' # MASHS / local_food: 45 active assertions and 18 supplementary variables.
#' data(local_food, package = "NaileR")
#' food_mca <- FactoMineR::MCA(
#'   local_food,
#'   quali.sup = 46:63,
#'   ncp = 100,
#'   graph = FALSE
#' )
#' food_work <- data.frame(
#'   Dim1 = food_mca$ind$coord[, 1],
#'   local_food,
#'   check.names = FALSE
#' )
#' food_condes <- nail_condes(
#'   food_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   target_concept = "sustainable food-system representations",
#'   introduction = paste(
#'     "Participants rated 45 statements about a sustainable food system",
#'     "and answered additional opinion and contextual questions. Dim1 is a",
#'     "constructed contrast in declared representations, not behaviour."
#'   ),
#'   request = paste(
#'     "Interpret both ends of Dim1 from the retained evidence. Distinguish",
#'     "active statements that construct the ACM from supplementary variables",
#'     "and do not infer causal mechanisms."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(food_condes)
#' cat(substr(nail_prompt(food_condes, print = FALSE), 1, 600), "\n")
#'
#' # IRTSAT: all 48 ordered assertions are active in this illustrative ACM.
#' # MCA treats their levels as categorical; it is not an IRT analysis.
#' data(irtsat_items_2024_2025, package = "NaileR")
#' irtsat_mca <- FactoMineR::MCA(
#'   irtsat_items_2024_2025,
#'   ncp = 5,
#'   graph = FALSE
#' )
#' irtsat_work <- data.frame(
#'   Dim1 = irtsat_mca$ind$coord[, 1],
#'   irtsat_items_2024_2025,
#'   check.names = FALSE
#' )
#' irtsat_condes <- nail_condes(
#'   irtsat_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   target_concept = "local-food representations",
#'   introduction = paste(
#'     "This 48-item instrument covers six blocks of local-food attitudes",
#'     "and practices. The ordered Likert items are treated as categorical",
#'     "by MCA, with no join to the separate 529-row profile table."
#'   ),
#'   request = paste(
#'     "Interpret Dim1 as a descriptive contrast in the item responses.",
#'     "Use the retained evidence, not an IRT interpretation, and do not",
#'     "infer behaviour or causality."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(irtsat_condes)
#' cat(substr(nail_prompt(irtsat_condes, print = FALSE), 1, 600), "\n")
#'
#' # Distinction: six coherent assertion blocks, with context and open text
#' # excluded from the active ACM. The distributed object has 47 such fields.
#' data(distinction, package = "NaileR")
#' distinction_labels <- utils::read.csv(
#'   system.file("extdata", "distinction_assertion_labels.csv", package = "NaileR"),
#'   check.names = FALSE,
#'   stringsAsFactors = FALSE,
#'   fileEncoding = "UTF-8"
#' )
#' distinction_active <- c(
#'   grep("^assertion_q17_", names(distinction), value = TRUE),
#'   grep("^assertion_q2[1-5]_", names(distinction), value = TRUE)
#' )
#' distinction_rows <- match(distinction_active, distinction_labels$technical_name)
#' stopifnot(
#'   length(distinction_active) == 47L,
#'   all(!is.na(distinction_rows)),
#'   !anyDuplicated(distinction_labels$label_en[distinction_rows])
#' )
#' distinction_assertions <- distinction[, distinction_active, drop = FALSE]
#' names(distinction_assertions) <- distinction_labels$label_en[distinction_rows]
#' distinction_mca <- FactoMineR::MCA(
#'   distinction_assertions,
#'   ncp = 5,
#'   graph = FALSE
#' )
#' distinction_work <- data.frame(
#'   Dim1 = distinction_mca$ind$coord[, 1],
#'   distinction_assertions,
#'   check.names = FALSE
#' )
#' distinction_condes <- nail_condes(
#'   distinction_work,
#'   num.var = 1,
#'   interpretation_mode = "latent",
#'   target_label = "Dim1",
#'   target_concept = "food-transition representations",
#'   introduction = paste(
#'     "This survey records reported food, territory and food-choice",
#'     "attitudes. The active variables cover local-food representations,",
#'     "literacy, social context, place confidence, cooking time and health."
#'   ),
#'   request = paste(
#'     "Interpret the opposition between the two ends of Dim1 from the",
#'     "retained evidence. Keep reported attitudes distinct from observed",
#'     "behaviour, and do not use the open response as an active ACM variable."
#'   ),
#'   generate = FALSE
#' )
#' nail_evidence(distinction_condes)
#' cat(substr(nail_prompt(distinction_condes, print = FALSE), 1, 600), "\n")
#'
#' # Optional Gemini generation: one response for the observed Decathlon target.
#' # This opt-in block requires a user-managed GEMINI_API_KEY.
#' \dontrun{
#' decathlon_gemini <- nail_condes(
#'   decathlon, num.var = 12, interpretation_mode = "standard",
#'   provider = "gemini", model = "gemini-2.5-flash", generate = TRUE
#' )
#' nail_evidence(decathlon_gemini)
#' nail_prompt(decathlon_gemini, print = FALSE)
#' nail_response(decathlon_gemini, print = FALSE)
#' }
nail_condes <- function(dataset,
                        num.var,
                        introduction = NULL,
                        request = NULL,
                        conclusion = NULL,
                        interpretation_mode = c(
                          "standard",
                          "latent"
                        ),
                        target_concept = "the target concept",
                        target_label = NULL,
                        quanti.threshold = 1,
                        quanti.cat = c(
                          "Above-average value",
                          "Below-average value",
                          "Intermediate value"
                        ),
                        weights = NULL,
                        proba = 0.05,
                        sample.pct = 1,
                        sample.method = c(
                          "stratified",
                          "top"
                        ),
                        prompt_overrides = NULL,
                        provider = c("ollama", "gemini"),
                        model = "llama3",
                        generate = FALSE,
                        ...) {
  model_missing <- missing(model)
  dots_call <- match.call(expand.dots = FALSE)[["..."]]
  if (!is.null(dots_call) &&
      "prompt_style" %in% names(dots_call)) {
    stop(
      paste(
        "`prompt_style` was removed from `nail_condes()` because the",
        "CONDES prompt is now a single stable six-block specification.",
        "Remove this argument from the call."
      ),
      call. = FALSE
    )
  }

  interpretation_mode <- match.arg(
    interpretation_mode
  )
  provider <- match.arg(provider)
  model <- .resolve_llm_model(model, provider, model_missing)
  sample.method <- match.arg(sample.method)
  llm_api_options <- list(...)
  .validate_llm_api_options(llm_api_options, provider)
  prompt_overrides <- .validate_condes_prompt_overrides(prompt_overrides)

  validate_condes_inputs(
    dataset = dataset,
    num.var = num.var,
    quanti.threshold = quanti.threshold,
    quanti.cat = quanti.cat,
    sample.pct = sample.pct,
    sample.method = sample.method,
    weights = weights,
    proba = proba,
    generate = generate,
    interpretation_mode = interpretation_mode
  )

  target_variable <- if (is.null(colnames(dataset))) {
    paste0("V", num.var)
  } else {
    colnames(dataset)[[num.var]]
  }

  if (is.null(target_label)) {
    target_label <- target_variable
  }

  if (!is.character(target_label) ||
      length(target_label) != 1L ||
      is.na(target_label) ||
      !nzchar(trimws(target_label))) {
    stop(
      "`target_label` must be NULL or one non-empty character string.",
      call. = FALSE
    )
  }

  predictor_names <- setdiff(names(dataset), target_variable)
  if (target_label %in% predictor_names) {
    stop(
      paste0(
        "`target_label` ('", target_label,
        "') collides with the predictor variable of the same name. ",
        "Use the analyzed target name ('", target_variable,
        "') or a distinct display label."
      ),
      call. = FALSE
    )
  }

  if (!is.character(target_concept) ||
      length(target_concept) != 1L ||
      is.na(target_concept) ||
      !nzchar(trimws(target_concept))) {
    stop(
      "`target_concept` must be one non-empty character string.",
      call. = FALSE
    )
  }

  if (is.null(introduction)) {
    introduction <- if (interpretation_mode == "standard") {
      paste0(
        'The continuous variable analyzed here is "',
        target_label,
        '".'
      )
    } else {
      paste0(
        'The continuous score analyzed here is "',
        target_label,
        '". Its substantive meaning may need to be reconstructed',
        " from the variables associated with its two ends."
      )
    }
  }

  if (is.null(request)) {
    request <- build_request_condes(
      mode = interpretation_mode,
      target_concept = target_concept,
      target_label = target_label
    )
  }

  canonical_conclusion_requested <- is.null(conclusion)

  augmented <- .build_condes_augmented_data(
    dataset = dataset,
    num.var = num.var,
    quanti.threshold = quanti.threshold,
    quanti.cat = quanti.cat,
    weights = weights
  )

  # One canonical statistical analysis. Original quantitative predictors are
  # kept continuous, while technical categorical copies provide end-profile
  # information in the same `condes()` result.
  res_cd <- FactoMineR::condes(
    augmented$data,
    num.var = 1,
    weights = weights,
    proba = proba
  )

  continuous_profile <- .build_continuous_profile_condes(
    res_cd = res_cd,
    augmented = augmented,
    dataset = dataset,
    num.var = num.var,
    proba = proba,
    quanti.threshold = quanti.threshold,
    quanti.cat = quanti.cat,
    weights = weights
  )

  interpretation_evidence <- .build_interpretation_evidence_condes(
    continuous_profile = continuous_profile,
    sample_pct = sample.pct,
    sample_method = sample.method
  )

  if (canonical_conclusion_requested) {
    conclusion <- build_conclusion_condes(
      mode = interpretation_mode,
      target_label = target_label,
      evidence_available = length(interpretation_evidence$selected_evidence_ids) > 0L
    )
  }

  semantic_facing_evidence <- .build_semantic_facing_evidence_condes(
    interpretation_evidence = interpretation_evidence,
    target_label = target_label
  )

  default_blocks <- nail_condes_default_blocks(
    interpretation_mode = interpretation_mode,
    target_label = target_label,
    target_concept = target_concept,
    source_target = target_variable,
    proba = proba,
    sample.pct = sample.pct,
    sample.method = sample.method,
    quanti.threshold = quanti.threshold
  )
  default_blocks$reading <- build_guide_condes(
    mode = interpretation_mode,
    target_label = target_label,
    proba = proba,
    sample.pct = sample.pct,
    sample.method = sample.method,
    quanti.threshold = quanti.threshold,
    quanti.cat = quanti.cat
  )

  if (length(interpretation_evidence$selected_evidence_ids) == 0L &&
      is.null(prompt_overrides$interpretation)) {
    default_blocks$interpretation <- paste(
      default_blocks$interpretation,
      "No retained statistical evidence is available under the current threshold and selection settings. State this limitation explicitly and do not characterize the target beyond the absence of displayed evidence.",
      sep = "\n\n"
    )
  }
  default_blocks[names(prompt_overrides)] <- prompt_overrides

  prompt_blocks <- .build_condes_prompt_blocks(
    context = introduction,
    reading = default_blocks$reading,
    question = request,
    interpretation = default_blocks$interpretation,
    evidence = semantic_facing_evidence$prompt_text,
    output = conclusion
  )

  final_prompt <- .render_condes_prompt(prompt_blocks)

  condes_settings <- list(
    num_var = as.integer(num.var),
    target_variable = target_variable,
    target_label = target_label,
    quanti_threshold = quanti.threshold,
    quanti_cat = quanti.cat,
    sample_pct = sample.pct,
    sample_method = sample.method,
    weights_supplied = !is.null(weights),
    proba = proba,
    statistical_source = "single_condes_on_augmented_data",
    interpretation_mode = interpretation_mode,
    target_concept = target_concept,
    generate = generate,
    provider = provider,
    model = model
  )

  if (!generate) {
    return(
      .attach_condes_artifacts(
        x = final_prompt,
        continuous_profile = continuous_profile,
        interpretation_evidence = interpretation_evidence,
        semantic_facing_evidence = semantic_facing_evidence,
        prompt_blocks = prompt_blocks,
        prompt = final_prompt,
        response = NULL,
        condes_result = res_cd,
        condes_profile_result = res_cd,
        condes_settings = condes_settings,
        target_label = target_label
      )
    )
  }

  res_llm <- .call_llm_base(
    provider = provider,
    model = model,
    prompt = final_prompt,
    output = "df",
    llm_api_options = llm_api_options
  )

  res_llm$prompt <- final_prompt
  raw_response <- .condes_backend_response_text(
    res_llm
  )

  .attach_condes_artifacts(
    x = res_llm,
    continuous_profile = continuous_profile,
    interpretation_evidence = interpretation_evidence,
    semantic_facing_evidence = semantic_facing_evidence,
    prompt_blocks = prompt_blocks,
    prompt = final_prompt,
    response = raw_response,
    condes_result = res_cd,
    condes_profile_result = res_cd,
    condes_settings = condes_settings,
    target_label = target_label
  )
}
