

# ===========================================================================
# UTILS — vocabulary helpers
# ===========================================================================
# All the mode-dependent vocabulary is centralised here.
# Every other function calls these helpers instead of duplicating strings.

.unit_noun <- function(mode, plural = FALSE) {
  if (mode == "standard") {
    if (plural) "categories" else "category"
  } else {
    if (plural) "groups" else "group"
  }
}

.unit_label <- function(mode) {
  if (mode == "standard") "Category" else "Group"
}

.groups_description <- function(mode, plural = FALSE, target_label = "the target variable") {
  if (mode == "standard") {
    unit <- .unit_noun(mode, plural)
    if (plural) {
      paste0("The ", unit, " below correspond to the explicit ", unit, " of '", target_label, "'.")
    } else {
      paste0("The ", unit, " below is one of the explicit ", unit, " of '", target_label, "'.")
    }
  } else {
    if (plural) {
      paste(
        "The groups below correspond to constructed profiles or latent classes.",
        "The group labels are only identifiers and should not be treated as the interpretation of the groups.",
        sep = "\n"
      )
    } else {
      paste(
        "The group below corresponds to a constructed profile or latent class.",
        "The group label is only an identifier and should not be treated as the interpretation of the group.",
        sep = "\n"
      )
    }
  }
}

.groups_instruction <- function(mode, plural = FALSE) {
  if (mode == "standard") {
    if (plural) {
      "Use the results to understand what characterizes each category and what distinguishes it from the others."
    } else {
      "Use the results to understand what characterizes this category."
    }
  } else {
    if (plural) {
      "Use the results to infer what characterizes each group and how the groups differ from one another."
    } else {
      "Use the results to infer what characterizes this group and how it differs from the overall dataset."
    }
  }
}

.quali_title <- function(mode) {
  if (mode == "standard") {
    "Characteristic qualitative variables for this category"
  } else {
    "Characteristic qualitative variables for this group"
  }
}

.quanti_title <- function(mode) {
  if (mode == "standard") {
    "Characteristic quantitative variables for this category"
  } else {
    "Characteristic quantitative variables for this group"
  }
}


# ===========================================================================
# UTILS — shared loop body for get_sentences_quali / get_sentences_quanti
# ===========================================================================

.sort_stats_rows <- function(df, sort_col = "v.test") {
  if (
    !is.null(sort_col) &&
    sort_col %in% colnames(df) &&
    is.numeric(df[[sort_col]])
  ) {
    ord <- order(df[[sort_col]], decreasing = TRUE, na.last = TRUE)
    return(df[ord, , drop = FALSE])
  }

  df
}

.sample_stats_rows <- function(df, sample_pct = 1, sort_col = "v.test", bins = 5) {
  if (!is.data.frame(df) || nrow(df) == 0) {
    return(df)
  }

  sample_pct <- as.numeric(sample_pct)[1]

  if (is.na(sample_pct) || sample_pct < 0 || sample_pct > 1) {
    stop("`sample_pct` must be a single number between 0 and 1.", call. = FALSE)
  }

  if (sample_pct >= 1) {
    return(df)
  }

  if (sample_pct <= 0) {
    return(df[0, , drop = FALSE])
  }

  n <- nrow(df)
  n_keep <- max(1L, ceiling(n * sample_pct))

  if (n_keep >= n) {
    return(df)
  }

  x <- NULL
  if (
    !is.null(sort_col) &&
    sort_col %in% colnames(df) &&
    is.numeric(df[[sort_col]])
  ) {
    x <- df[[sort_col]]
  } else {
    is_num_col <- vapply(df, is.numeric, logical(1))
    if (any(is_num_col)) {
      x <- df[[which(is_num_col)[1]]]
    }
  }

  if (is.null(x) || all(!is.finite(x))) {
    idx <- sample(seq_len(n), n_keep)
    return(.sort_stats_rows(df[idx, , drop = FALSE], sort_col = sort_col))
  }

  ok <- is.finite(x)
  ranks <- rep(NA_real_, n)
  ranks[ok] <- rank(x[ok], ties.method = "random")

  n_bins <- min(as.integer(bins), sum(ok), n_keep)
  n_bins <- max(1L, n_bins)

  bin_id <- rep(n_bins + 1L, n)
  if (any(ok)) {
    bin_id[ok] <- pmin(
      n_bins,
      pmax(1L, ceiling(ranks[ok] / max(ranks[ok]) * n_bins))
    )
  }

  ids_by_bin <- split(seq_len(n), bin_id)
  idx <- unlist(
    lapply(ids_by_bin, function(ids) {
      k <- max(1L, ceiling(length(ids) * sample_pct))
      k <- min(length(ids), k)
      sample(ids, k)
    }),
    use.names = FALSE
  )

  idx <- unique(idx)

  if (length(idx) > n_keep) {
    idx <- sample(idx, n_keep)
  }

  if (length(idx) < n_keep) {
    remaining <- setdiff(seq_len(n), idx)
    idx <- c(idx, sample(remaining, n_keep - length(idx)))
  }

  .sort_stats_rows(df[idx, , drop = FALSE], sort_col = sort_col)
}

.prepare_stats_df <- function(res_mat, group_name, cols_to_show,
                              sample_pct, entity) {
  if (!is.data.frame(res_mat) || nrow(res_mat) == 0 || ncol(res_mat) == 0) {
    message(glue::glue("Skipping group {group_name}: empty or invalid data ({entity})."))
    return(NULL)
  }

  is_num_col <- sapply(res_mat, is.numeric)
  if (!any(is_num_col)) {
    message(glue::glue("Skipping group {group_name}: no numeric column found ({entity})."))
    return(NULL)
  }

  sort_col <- if ("v.test" %in% colnames(res_mat) && is.numeric(res_mat[["v.test"]])) {
    "v.test"
  } else {
    colnames(res_mat)[which(is_num_col)[1]]
  }

  df <- .sample_stats_rows(
    res_mat,
    sample_pct = sample_pct,
    sort_col   = sort_col,
    bins       = 5
  )

  cols_exist <- cols_to_show[cols_to_show %in% colnames(df)]
  if (length(cols_exist) == 0 || !"v.test" %in% colnames(df)) {
    message(glue::glue("Skipping group {group_name}: no standard stat/v.test columns found ({entity})."))
    return(NULL)
  }

  df[, cols_exist, drop = FALSE]
}

# ---------------------------------------------------------------------------
# get_sentences_quali
# ---------------------------------------------------------------------------
get_sentences_quali <- function(res_cd, quali.sample, drop.negative,
                                interpretation_mode = c("standard", "latent")) {
  interpretation_mode <- match.arg(interpretation_mode)
  res_cd <- res_cd$category
  ppts   <- list()

  cols_to_show <- c("Cla/Mod", "Mod/Cla", "Global", "p.value", "v.test")

  for (i in seq_along(res_cd)) {
    group_name <- names(res_cd)[i]
    res_mat    <- as.data.frame(res_cd[[i]])

    df <- .prepare_stats_df(res_mat, group_name, cols_to_show,
                            sample_pct = quali.sample, entity = "quali")
    if (is.null(df)) { ppts[[group_name]] <- ""; next }

    if (isTRUE(drop.negative)) df <- dplyr::filter(df, .data$v.test > 0)

    ppts[[group_name]] <- format_stats_as_markdown(
      df_stats = df,
      title    = .quali_title(interpretation_mode)
    )
  }
  ppts
}

# ---------------------------------------------------------------------------
# get_sentences_quanti
# ---------------------------------------------------------------------------
get_sentences_quanti <- function(res_cd, quanti.sample, drop.negative,
                                 interpretation_mode = c("standard", "latent")) {
  interpretation_mode <- match.arg(interpretation_mode)
  res_cd <- res_cd$quanti
  ppts   <- list()

  cols_to_show <- c("Mean in category", "Overall mean",
                    "sd in category",   "Overall sd",
                    "p.value",          "v.test")

  for (i in seq_along(res_cd)) {
    group_name <- names(res_cd)[i]
    res_mat    <- as.data.frame(res_cd[[i]])

    df <- .prepare_stats_df(res_mat, group_name, cols_to_show,
                            sample_pct = quanti.sample, entity = "quanti")
    if (is.null(df)) { ppts[[group_name]] <- ""; next }

    if (isTRUE(drop.negative)) df <- dplyr::filter(df, .data$v.test > 0)

    ppts[[group_name]] <- format_stats_as_markdown(
      df_stats = df,
      title    = .quanti_title(interpretation_mode)
    )
  }
  ppts
}


# ===========================================================================
# UTILS — shared block builder for get_prompt_catdes
# ===========================================================================

.build_data_intro <- function(interpretation_mode, isolate_groups,
                              target_label, prompt_style) {
  plural <- !isolate_groups
  desc   <- .groups_description(interpretation_mode, plural, target_label)
  instr  <- .groups_instruction(interpretation_mode, plural)
  paste0(desc, "
", instr, "
")
}

.build_group_block <- function(qual_text, quant_text) {
  qual  <- if (!is.null(qual_text)  && nzchar(trimws(qual_text)))  qual_text  else NULL
  quant <- if (!is.null(quant_text) && nzchar(trimws(quant_text))) quant_text else NULL
  parts <- c(qual, quant)
  paste(parts[!sapply(parts, is.null)], collapse = "\n\n")
}


# ---------------------------------------------------------------------------
# get_prompt_catdes
# ---------------------------------------------------------------------------
get_prompt_catdes <- function(res_cd, introduction, request, isolate.groups,
                              quali.sample, quanti.sample, drop.negative,
                              interpretation_mode = c("standard", "latent"),
                              target_label = "the target variable",
                              prompt_style = c("detailed", "compact")) {

  interpretation_mode <- match.arg(interpretation_mode)
  prompt_style        <- match.arg(prompt_style)

  stces_quali  <- if ("category" %in% names(res_cd))
    get_sentences_quali( res_cd, quali.sample,  drop.negative, interpretation_mode)
  else list()

  stces_quanti <- if ("quanti" %in% names(res_cd))
    get_sentences_quanti(res_cd, quanti.sample, drop.negative, interpretation_mode)
  else list()

  if (length(stces_quali) == 0 && length(stces_quanti) == 0)
    stop("No significant differences between groups, execution was halted.")

  all_groups <- union(names(stces_quali), names(stces_quanti))
  grp_label  <- .unit_label(interpretation_mode)

  data_intro <- .build_data_intro(interpretation_mode, isolate.groups,
                                  target_label, prompt_style)

  header <- glue::glue(
    "# Introduction\n\n{introduction}\n\n",
    "# Task\n\n{request}\n\n",
    "# Data\n\n{data_intro}\n\n"
  )

  # ── non-isolated: one single prompt ────────────────────────────────────────
  if (!isolate.groups) {
    stces <- character(0)
    for (grp in all_groups) {
      block <- .build_group_block(stces_quali[[grp]], stces_quanti[[grp]])
      if (nzchar(block))
        stces <- c(stces, glue::glue('## {grp_label} "{grp}":\n\n{block}'))
    }
    body <- paste(stces, collapse = "\n\n")
    out  <- paste(header, body, sep = "\n\n")
    return(normalize_blank_lines(out))
  }

  # ── isolated: one prompt per group ─────────────────────────────────────────
  prompts <- list()
  for (grp in all_groups) {
    block <- .build_group_block(stces_quali[[grp]], stces_quanti[[grp]])
    if (nzchar(block)) {
      prompt_i <- paste(
        glue::glue("# Introduction\n\n{introduction}"),
        glue::glue("# Task\n\n{request}"),
        glue::glue("# Data\n\n{data_intro}\n\n## {grp_label} \"{grp}\":\n\n{block}"),
        sep = "\n\n"
      )
      prompts[[grp]] <- normalize_blank_lines(prompt_i)
    }
  }
  prompts
}


# ===========================================================================
# UTILS — shared table-column definitions for build_guide_catdes
# ===========================================================================

.guide_quali_columns <- function(mode = c("standard", "latent")) {
  mode <- match.arg(mode)

  if (mode == "standard") {
    return(paste(
      "### Characteristic Qualitative Variables",
      "* **Cla/Mod**: Percentage of individuals who selected this modality AND belong to this category.",
      "* **Mod/Cla**: Percentage of individuals WITHIN this category who selected this modality.",
      "* **Global**: Overall percentage of individuals (all categories) who selected this modality.",
      "* **p.value**: Significance level of the test.",
      "* **v.test**: Test value. A positive value means the modality is overrepresented. A negative value means it is underrepresented.",
      sep = "
"
    ))
  }

  paste(
    "### Characteristic Qualitative Variables",
    "* **Cla/Mod**: Percentage of individuals who selected this modality AND belong to this group.",
    "* **Mod/Cla**: Percentage of individuals WITHIN this group who selected this modality.",
    "* **Global**: Overall percentage of individuals (all groups) who selected this modality.",
    "* **p.value**: Significance level of the test.",
    "* **v.test**: Test value. A positive value means the modality is overrepresented. A negative value means it is underrepresented.",
    sep = "
"
  )
}

.guide_quanti_columns <- function(mode = c("standard", "latent")) {
  mode <- match.arg(mode)

  if (mode == "standard") {
    return(paste(
      "### Characteristic Quantitative Variables",
      "* **Mean in category**: The average value of the variable for this category.",
      "* **Overall mean**: The average value of the variable for the entire dataset.",
      "* **sd in category**: The standard deviation of the variable for this category.",
      "* **Overall sd**: The standard deviation of the variable for the entire dataset.",
      "* **p.value**: Significance level of the test.",
      "* **v.test**: A positive value means the category has a significantly higher mean. A negative value means a significantly lower mean.",
      sep = "
"
    ))
  }

  paste(
    "### Characteristic Quantitative Variables",
    "* **Mean in category**: The average value of the variable for this group.",
    "* **Overall mean**: The average value of the variable for the entire dataset.",
    "* **sd in category**: The standard deviation of the variable for this group.",
    "* **Overall sd**: The standard deviation of the variable for the entire dataset.",
    "* **p.value**: Significance level of the test.",
    "* **v.test**: A positive value means the group has a significantly higher mean. A negative value means a significantly lower mean.",
    sep = "
"
  )
}

.guide_compact_vtest <- function() {
  paste(
    "### Reading the results",
    "- For qualitative variables, a positive v.test means that the modality is overrepresented in the category/group; a negative v.test means that it is underrepresented.",
    "- For quantitative variables, a positive v.test means that the category/group has a higher mean than the overall mean; a negative v.test means that it has a lower mean.",
    "- Smaller p.values and larger absolute v.tests indicate stronger evidence.",
    "- Larger p.values or smaller absolute v.tests should be treated as weaker or more tentative tendencies.",
    sep = "\n"
  )
}

# ---------------------------------------------------------------------------
# build_guide_catdes
# ---------------------------------------------------------------------------
build_guide_catdes <- function(interpretation_mode = c("standard", "latent"),
                               target_label  = "the target variable",
                               prompt_style  = c("detailed", "compact"),
                               isolate_groups = FALSE) {

  isolate_groups      <- isTRUE(isolate_groups)
  interpretation_mode <- match.arg(interpretation_mode)
  prompt_style        <- match.arg(prompt_style)

  plural <- !isolate_groups
  desc   <- .groups_description(interpretation_mode, plural, target_label)
  instr  <- .groups_instruction(interpretation_mode, plural)

  header <- paste("## How to Read the Tables", desc, instr, sep = "\n")

  if (prompt_style == "compact") {
    return(paste(header, "", .guide_compact_vtest(), sep = "\n"))
  }

  # ── detailed ───────────────────────────────────────────────────────────────
  # Additional lines that differ between standard and latent
  if (interpretation_mode == "standard") {
    no_rename <- if (plural)
      "Do not reinterpret the categories as latent profiles and do not rename them."
    else
      "Do not reinterpret it as a latent profile and do not rename it."

    closing <- if (plural)
      paste(
        "Use the tables as evidence to clarify the meaning of each category.",
        "Use positive and negative v.tests to understand what is overrepresented, underrepresented, higher, or lower in each category.",
        sep = "\n"
      )
    else
      paste(
        "Use the tables as evidence to clarify the meaning of this category.",
        "Use positive and negative v.tests to understand what is overrepresented, underrepresented, higher, or lower in this category.",
        sep = "\n"
      )

    return(paste(
      header, no_rename, "",
      .guide_quali_columns(interpretation_mode), "",
      .guide_quanti_columns(interpretation_mode), "",
      closing,
      sep = "\n"
    ))
  }

  # latent / detailed
  extra_desc <- if (!plural)
    "The group may correspond to a constructed profile or latent class whose meaning must be inferred from the results.\nThe group label is only an identifier and should not be treated as the interpretation of the group.\nUse the results to understand what characterizes this group, what makes it distinctive, and how it differs from the overall dataset."
  else
    "The groups may correspond to constructed profiles or latent classes whose meaning must be inferred from the results.\nThe group labels are only identifiers and should not be treated as the interpretation of the groups.\nUse the results to understand what characterizes each group, what makes it distinctive, and how the groups differ from one another."

  closing <- if (!plural)
    paste(
      "Use the tables as evidence to infer the meaning of this group.",
      "Use positive and negative v.tests to understand what is overrepresented, underrepresented, higher, or lower in this group.",
      sep = "\n"
    )
  else
    paste(
      "Use the tables as evidence to infer the meaning of each group.",
      "Use positive and negative v.tests to understand what is overrepresented, underrepresented, higher, or lower in each group.",
      sep = "\n"
    )

  paste(
    paste("## How to Read the Tables", extra_desc, sep = "\n"), "",
    .guide_quali_columns(interpretation_mode), "",
    .guide_quanti_columns(interpretation_mode), "",
    closing,
    sep = "\n"
  )
}


# ---------------------------------------------------------------------------
# build_request_catdes
# ---------------------------------------------------------------------------
build_request_catdes <- function(interpretation_mode = c("standard", "latent"),
                                 isolate_groups = FALSE) {
  interpretation_mode <- match.arg(interpretation_mode)
  plural <- !isolate_groups

  if (interpretation_mode == "standard") {
    if (plural) {
      return(paste(
        "Based on the results, describe what characterizes each category and what distinguishes it from the others.",
        "Use the results to clarify the meaning of each category, not to rename it.",
        "For each category, identify its main coherent characteristics and distinguish the central interpretive pattern from more secondary displayed characteristics, and comment on whether the main differences seem expected, unexpected, or mixed given the apparent meaning of the categories.",
        "You may synthesize several displayed characteristics into a higher-level interpretation when the connection is reasonable and traceable; do not present that synthesis as a new statistical fact.",
        "If some categories are more clearly defined than others, say so explicitly.",
        sep = "\n"
      ))
    } else {
      return(paste(
        "Based on the results, describe what characterizes this category.",
        "Use the results to clarify the meaning of this category, not to rename it.",
        "Identify its main coherent characteristics and distinguish the central interpretive pattern from more secondary displayed characteristics, and comment on whether its main characteristics seem expected, unexpected, or mixed given the apparent meaning of the category.",
        "You may synthesize several displayed characteristics into a higher-level interpretation when the connection is reasonable and traceable; do not present that synthesis as a new statistical fact.",
        "If the evidence is weak, ambiguous, or only moderately distinctive, say so explicitly.",
        sep = "\n"
      ))
    }
  }

  # latent: one approved default request
  if (plural) {
    paste(
      "Based on the results, describe what characterizes each group and what sets it apart from the other groups.",
      "For each group, identify its main coherent characteristics and distinguish the central interpretive pattern from more secondary displayed characteristics, and comment on whether some groups seem more clearly defined or more ambiguous than others.",
      "If a group's profile is sufficiently coherent and informative, propose a meaningful name for it; otherwise, retain its original identifier and explain why no additional name is warranted.",
      sep = "\n"
    )
  } else {
    paste(
      "Based on the results shown here, describe what characterizes this group and what makes it distinctive.",
      "Do not treat the group label as the interpretation of the group.",
      "Identify its main coherent characteristics and distinguish the central interpretive pattern from more secondary displayed characteristics, and comment on whether the group appears clearly defined or somewhat ambiguous.",
      "If this group's profile is sufficiently coherent and informative, propose a meaningful name; otherwise, retain its original identifier and explain why no additional name is warranted.",
      sep = "\n"
    )
  }
}



# ---------------------------------------------------------------------------
# Validation
# ---------------------------------------------------------------------------



# ===========================================================================
# MODERN MECHANICAL CORE — statistical_profiles as canonical source
# ===========================================================================

.is_statistical_profiles_nail_catdes <- function(x) {
  inherits(x, "statistical_profiles") &&
    is.list(x) &&
    is.list(x$groups) &&
    is.data.frame(x$evidence_registry) &&
    is.list(x$settings) &&
    is.list(x$metadata)
}

.validate_statistical_profiles_nail_catdes <- function(x) {
  if (!.is_statistical_profiles_nail_catdes(x)) {
    stop(
      paste(
        "`x` must be a valid `statistical_profiles` object, an object",
        "carrying a `statistical_profiles` attribute, or a supported",
        "catdes-compatible object."
      ),
      call. = FALSE
    )
  }

  group_names <- names(x$groups)
  if (length(x$groups) == 0L || is.null(group_names) ||
      anyNA(group_names) || any(!nzchar(group_names)) ||
      anyDuplicated(group_names)) {
    stop(
      "`statistical_profiles$groups` must be a non-empty uniquely named list.",
      call. = FALSE
    )
  }

  required_registry <- c(
    "evidence_id", "group", "marker_type", "direction", "rank"
  )
  missing_registry <- setdiff(required_registry, names(x$evidence_registry))
  if (length(missing_registry) > 0L) {
    stop(
      paste0(
        "`statistical_profiles$evidence_registry` is missing: ",
        paste(missing_registry, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(x$evidence_registry$evidence_id)) {
    stop(
      "`statistical_profiles$evidence_registry$evidence_id` must be unique.",
      call. = FALSE
    )
  }

  qualitative_columns <- c(
    "evidence_id", "group", "variable", "modality", "direction",
    "percentage_in_group", "percentage_in_modality",
    "global_percentage", "v_test", "p_value", "rank"
  )
  quantitative_columns <- c(
    "evidence_id", "group", "variable", "direction", "group_mean",
    "overall_mean", "standard_deviation",
    "overall_standard_deviation", "v_test", "p_value", "rank"
  )

  for (group_name in group_names) {
    group <- x$groups[[group_name]]
    if (!is.list(group) ||
        !is.data.frame(group$qualitative_markers) ||
        !is.data.frame(group$quantitative_markers)) {
      stop(
        paste0(
          "Group '", group_name,
          "' must contain qualitative and quantitative marker tables."
        ),
        call. = FALSE
      )
    }

    missing_quali <- setdiff(
      qualitative_columns,
      names(group$qualitative_markers)
    )
    missing_quanti <- setdiff(
      quantitative_columns,
      names(group$quantitative_markers)
    )
    if (length(missing_quali) > 0L || length(missing_quanti) > 0L) {
      stop(
        paste0(
          "Group '", group_name,
          "' contains incomplete statistical marker tables."
        ),
        call. = FALSE
      )
    }

    group_ids <- c(
      group$qualitative_markers$evidence_id,
      group$quantitative_markers$evidence_id
    )
    if (any(!group_ids %in% x$evidence_registry$evidence_id)) {
      stop(
        paste0(
          "Group '", group_name,
          "' contains evidence IDs absent from the central registry."
        ),
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}

.muffle_catdes_prep_dataset_deprecation <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      message <- conditionMessage(w)
      if (grepl(
        "dataset`/`num.var` interface of `nail_catdes_prep", message,
        fixed = TRUE
      )) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

.extract_target_label_nail_catdes <- function(profiles, dataset = NULL,
                                               num.var = NULL) {
  if (!is.null(dataset) && !is.null(num.var) &&
      !is.null(colnames(dataset)) &&
      num.var >= 1L && num.var <= ncol(dataset)) {
    return(colnames(dataset)[num.var])
  }

  input <- attr(profiles, "catdes_input", exact = TRUE)
  if (is.null(input) && is.list(profiles$metadata$input)) {
    input <- profiles$metadata$input
  }

  if (is.list(input) && is.character(input$group_variable) &&
      length(input$group_variable) == 1L &&
      !is.na(input$group_variable) && nzchar(input$group_variable)) {
    return(input$group_variable)
  }

  "the target variable"
}

.canonicalize_raw_profiles_nail_catdes <- function(profiles, proba) {

  input <- attr(profiles, "catdes_input", exact = TRUE)

  if (is.null(input) && is.list(profiles$metadata$input)) {
    input <- profiles$metadata$input
  }

  group_variable <- NULL

  if (is.list(input) &&
      is.character(input$group_variable) &&
      length(input$group_variable) == 1L &&
      !is.na(input$group_variable) &&
      nzchar(input$group_variable)) {
    group_variable <- input$group_variable
  }

  canonical_input <- list(
    source = "x",
    proba_applied_by_function = FALSE,
    declared_proba = proba,
    group_variable = group_variable
  )

  profiles$settings$proba_applied_by_function <- FALSE
  profiles$metadata$input <- canonical_input
  attr(profiles, "catdes_input") <- canonical_input
  attr(profiles, "catdes_settings") <- profiles$settings
  profiles
}

.normalize_nail_catdes_input <- function(x = NULL,
                                         dataset = NULL,
                                         num.var = NULL,
                                         proba = 0.05,
                                         row.w = NULL) {
  if (!is.null(x) && !is.null(dataset)) {
    stop("Provide only one of `x` and `dataset`.", call. = FALSE)
  }
  if (is.null(x) && is.null(dataset)) {
    stop("Provide either `x` or `dataset`.", call. = FALSE)
  }

  if (!is.null(x)) {
    if (!is.null(num.var)) {
      stop("`num.var` cannot be used when `x` is supplied.", call. = FALSE)
    }
    if (!is.null(row.w)) {
      stop("`row.w` cannot be used when `x` is supplied.", call. = FALSE)
    }

    if (.is_statistical_profiles_nail_catdes(x)) {
      profiles <- x
      source_type <- "statistical_profiles"
      preparation_performed <- FALSE
    } else {
      attached <- attr(x, "statistical_profiles", exact = TRUE)
      if (.is_statistical_profiles_nail_catdes(attached)) {
        profiles <- attached
        source_type <- "statistical_profiles_attribute"
        preparation_performed <- FALSE
      } else {
        profiles <- tryCatch(
          nail_catdes_prep(x = x, proba = proba),
          error = function(e) {
            stop(
              paste0(
                "`x` must be a valid `statistical_profiles` object, an object ",
                "carrying a `statistical_profiles` attribute, or a supported ",
                "catdes-compatible object. Original error: ",
                conditionMessage(e)
              ),
              call. = FALSE
            )
          }
        )
        source_type <- "catdes_compatible_x"
        preparation_performed <- TRUE
      }
    }

    .validate_statistical_profiles_nail_catdes(profiles)

    return(list(
      statistical_profiles = profiles,
      catdes_result = attr(profiles, "catdes_result", exact = TRUE),
      source_type = source_type,
      preparation_performed = preparation_performed,
      target_label = .extract_target_label_nail_catdes(profiles),
      metadata = list(
        source_type = source_type,
        nail_catdes_prep_calls = as.integer(preparation_performed),
        raw_dataset_supplied = FALSE
      )
    ))
  }

  profiles <- .muffle_catdes_prep_dataset_deprecation(
    nail_catdes_prep(
      dataset = dataset,
      num.var = num.var,
      proba = proba,
      row.w = row.w
    )
  )
  .validate_statistical_profiles_nail_catdes(profiles)
  preparation_input <- attr(profiles, "catdes_input", exact = TRUE)
  profiles <- .canonicalize_raw_profiles_nail_catdes(profiles, proba = proba)

  list(
    statistical_profiles = profiles,
    catdes_result = attr(profiles, "catdes_result", exact = TRUE),
    source_type = "dataset",
    preparation_performed = TRUE,
    target_label = .extract_target_label_nail_catdes(
      profiles,
      dataset = dataset,
      num.var = num.var
    ),
    metadata = list(
      source_type = "dataset",
      nail_catdes_prep_calls = 1L,
      raw_dataset_supplied = TRUE,
      preparation_input = preparation_input,
      statistical_profiles_canonicalized = TRUE
    )
  )
}

# ---------------------------------------------------------------------------
# Deterministic prompt-selection evidence
# ---------------------------------------------------------------------------

.empty_selected_registry_nail_catdes <- function(registry) {
  out <- registry[0, , drop = FALSE]
  out$selection_order <- integer(0)
  out
}

.order_markers_for_nail_catdes <- function(markers) {
  if (!is.data.frame(markers) || nrow(markers) == 0L) {
    return(markers)
  }

  rank_value <- suppressWarnings(as.numeric(markers$rank))
  rank_value[!is.finite(rank_value)] <- Inf
  evidence_id <- as.character(markers$evidence_id)
  evidence_id[is.na(evidence_id)] <- ""

  markers[order(rank_value, evidence_id, na.last = TRUE), , drop = FALSE]
}

.select_markers_for_nail_catdes <- function(markers,
                                            proportion,
                                            drop_negative,
                                            negative_directions) {
  if (!is.data.frame(markers) || nrow(markers) == 0L) {
    return(markers)
  }

  ordered <- .order_markers_for_nail_catdes(markers)
  eligible <- if (isTRUE(drop_negative)) {
    ordered[!(ordered$direction %in% negative_directions), , drop = FALSE]
  } else {
    ordered
  }

  n_available <- nrow(eligible)
  if (n_available == 0L || proportion <= 0) {
    return(eligible[0, , drop = FALSE])
  }

  n_selected <- if (proportion >= 1) {
    n_available
  } else {
    ceiling(n_available * proportion)
  }

  eligible[seq_len(min(n_selected, n_available)), , drop = FALSE]
}

.build_interpretation_evidence_nail_catdes <- function(statistical_profiles,
                                                        quali_sample = 1,
                                                        quanti_sample = 1,
                                                        drop_negative = FALSE) {
  .validate_statistical_profiles_nail_catdes(statistical_profiles)

  group_names <- names(statistical_profiles$groups)
  groups <- stats::setNames(vector("list", length(group_names)), group_names)
  selected_ids <- character(0)

  for (group_name in group_names) {
    profile <- statistical_profiles$groups[[group_name]]
    qualitative <- profile$qualitative_markers
    quantitative <- profile$quantitative_markers

    if (!is.data.frame(qualitative) || !is.data.frame(quantitative)) {
      stop(
        paste0(
          "Group '", group_name,
          "' does not contain valid qualitative and quantitative marker tables."
        ),
        call. = FALSE
      )
    }

    qualitative_selected <- .select_markers_for_nail_catdes(
      qualitative,
      proportion = quali_sample,
      drop_negative = drop_negative,
      negative_directions = "underrepresented"
    )
    quantitative_selected <- .select_markers_for_nail_catdes(
      quantitative,
      proportion = quanti_sample,
      drop_negative = drop_negative,
      negative_directions = "lower"
    )

    all_negative <- c(
      qualitative$evidence_id[
        qualitative$direction %in% "underrepresented"
      ],
      quantitative$evidence_id[
        quantitative$direction %in% "lower"
      ]
    )
    selected_negative <- c(
      qualitative_selected$evidence_id[
        qualitative_selected$direction %in% "underrepresented"
      ],
      quantitative_selected$evidence_id[
        quantitative_selected$direction %in% "lower"
      ]
    )

    n_available <- nrow(qualitative) + nrow(quantitative)
    n_eligible <- if (isTRUE(drop_negative)) {
      n_available - length(all_negative)
    } else {
      n_available
    }
    n_selected <- nrow(qualitative_selected) + nrow(quantitative_selected)

    status <- if (n_available == 0L) {
      "no_available_markers"
    } else if (n_eligible == 0L) {
      "no_eligible_markers"
    } else if (n_selected == 0L) {
      "selection_empty"
    } else {
      "ready"
    }

    groups[[group_name]] <- list(
      group = group_name,
      status = status,
      qualitative_markers = qualitative_selected,
      quantitative_markers = quantitative_selected,
      selected_evidence_ids = c(
        qualitative_selected$evidence_id,
        quantitative_selected$evidence_id
      ),
      excluded_negative_evidence_ids = if (isTRUE(drop_negative)) {
        setdiff(all_negative, selected_negative)
      } else {
        character(0)
      },
      metrics = list(
        n_qualitative_available = as.integer(nrow(qualitative)),
        n_qualitative_selected = as.integer(nrow(qualitative_selected)),
        n_quantitative_available = as.integer(nrow(quantitative)),
        n_quantitative_selected = as.integer(nrow(quantitative_selected)),
        n_negative_available = as.integer(length(all_negative)),
        n_negative_selected = as.integer(length(selected_negative)),
        n_negative_excluded_by_policy = as.integer(
          if (isTRUE(drop_negative)) length(all_negative) else 0L
        )
      )
    )

    selected_ids <- c(
      selected_ids,
      groups[[group_name]]$selected_evidence_ids
    )
  }

  registry <- statistical_profiles$evidence_registry
  if (length(selected_ids) == 0L) {
    selected_registry <- .empty_selected_registry_nail_catdes(registry)
  } else {
    positions <- match(selected_ids, registry$evidence_id)
    if (anyNA(positions)) {
      stop(
        "Internal error: selected evidence is absent from the full registry.",
        call. = FALSE
      )
    }
    selected_registry <- registry[positions, , drop = FALSE]
    selected_registry$selection_order <- seq_len(nrow(selected_registry))
    rownames(selected_registry) <- NULL
  }

  out <- list(
    groups = groups,
    selected_evidence_registry = selected_registry,
    settings = list(
      proba = statistical_profiles$settings$proba,
      quali_sample = quali_sample,
      quanti_sample = quanti_sample,
      drop_negative = drop_negative,
      qualitative_selection_rule = paste(
        "Filter negative directions only when requested; order by the",
        "precomputed rank and evidence_id; retain ceiling(n * quali_sample)."
      ),
      quantitative_selection_rule = paste(
        "Filter negative directions only when requested; order by the",
        "precomputed rank and evidence_id; retain ceiling(n * quanti_sample)."
      ),
      zero_proportion_rule = "A zero proportion selects no marker.",
      full_proportion_rule = "A proportion of one selects every eligible marker."
    ),
    metadata = list(
      schema = "NaileR::catdes_interpretation_evidence",
      schema_version = "1.0.0",
      source_schema = statistical_profiles$metadata$schema,
      n_groups = as.integer(length(groups)),
      n_selected_evidence = as.integer(nrow(selected_registry)),
      n_ready_groups = as.integer(sum(vapply(
        groups,
        function(group) identical(group$status, "ready"),
        logical(1)
      )))
    )
  )
  class(out) <- c("nail_catdes_interpretation_evidence", "list")
  out
}


# ---------------------------------------------------------------------------
# Semantic-facing factual representation
# ---------------------------------------------------------------------------
# `interpretation_evidence` remains the canonical selected statistical subset.
# This layer converts it into plain-language factual statements before any LLM
# call. Evidence IDs remain available for audit but are deliberately not shown
# in the semantic prompt.

.format_catdes_plain_number <- function(x, digits = 2L) {
  value <- suppressWarnings(as.numeric(x)[1L])
  if (length(value) == 0L || is.na(value) || !is.finite(value)) {
    return("NA")
  }
  formatC(value, digits = digits, format = "f")
}

.format_catdes_plain_percent <- function(x) {
  value <- suppressWarnings(as.numeric(x)[1L])
  if (length(value) == 0L || is.na(value) || !is.finite(value)) {
    return("NA")
  }
  paste0(.format_catdes_plain_number(value, 2L), "%")
}

.clean_catdes_plain_text <- function(x) {
  x <- as.character(x)[1L]
  if (length(x) == 0L || is.na(x)) {
    return("<missing>")
  }
  x <- gsub("[\r\n]+", " ", x)
  trimws(x)
}

.display_variable_label_nail_catdes <- function(x) {
  x <- .clean_catdes_plain_text(x)
  if (identical(x, "<missing>")) {
    return(x)
  }

  # Variable names can originate from syntactic names created by R
  # (e.g. "Petal.Length" or a full questionnaire item with dots).
  # Humanise them only for the semantic-facing prompt; the canonical
  # statistical objects keep the original variable name unchanged.
  x <- gsub("[._]+", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  x <- sub("[[:space:]]+$", "", x)
  x
}

.normalize_display_key_nail_catdes <- function(x) {
  x <- tolower(.clean_catdes_plain_text(x))
  gsub("[^[:alnum:]]+", "", x)
}

.display_modality_label_nail_catdes <- function(modality, variable) {
  modality <- .clean_catdes_plain_text(modality)
  if (identical(modality, "<missing>")) {
    return(modality)
  }

  variable_display <- .display_variable_label_nail_catdes(variable)

  # FactoMineR row names for questionnaire items can encode the whole
  # proposition in the modality, e.g.
  # "Question text._Totally acceptable".
  # Strip that duplicated prefix only when it clearly matches the variable.
  underscore_positions <- gregexpr("_", modality, fixed = TRUE)[[1L]]
  if (length(underscore_positions) > 0L && underscore_positions[1L] != -1L) {
    pos <- tail(underscore_positions, 1L)
    prefix <- substr(modality, 1L, pos - 1L)
    suffix <- substr(modality, pos + 1L, nchar(modality))

    if (nzchar(suffix) &&
        identical(
          .normalize_display_key_nail_catdes(prefix),
          .normalize_display_key_nail_catdes(variable_display)
        )) {
      return(trimws(suffix))
    }
  }

  modality
}

.qualitative_frequency_word_nail_catdes <- function(direction) {
  direction <- tolower(as.character(direction)[1L])
  if (identical(direction, "overrepresented")) {
    return("MORE FREQUENT")
  }
  if (identical(direction, "underrepresented")) {
    return("LESS FREQUENT")
  }
  "DIFFERENT IN FREQUENCY"
}

.quantitative_mean_word_nail_catdes <- function(direction) {
  direction <- tolower(as.character(direction)[1L])
  if (identical(direction, "higher")) {
    return("HIGHER")
  }
  if (identical(direction, "lower")) {
    return("LOWER")
  }
  "DIFFERENT"
}

.source_data_from_profiles_nail_catdes <- function(statistical_profiles) {
  catdes_result <- attr(statistical_profiles, "catdes_result", exact = TRUE)
  if (!is.null(catdes_result) &&
      !is.null(catdes_result$call) &&
      !is.null(catdes_result$call$X)) {
    return(catdes_result$call$X)
  }
  NULL
}

.is_binary_qualitative_variable_nail_catdes <- function(statistical_profiles,
                                                          variable) {
  variable <- as.character(variable)[1L]
  source_data <- .source_data_from_profiles_nail_catdes(statistical_profiles)

  if (!is.null(source_data) && variable %in% colnames(source_data)) {
    values <- unique(as.character(source_data[[variable]][!is.na(source_data[[variable]])]))
    return(length(values) == 2L)
  }

  all_qualitative <- lapply(
    statistical_profiles$groups,
    function(group) group$qualitative_markers
  )
  all_qualitative <- all_qualitative[vapply(all_qualitative, is.data.frame, logical(1))]
  if (length(all_qualitative) == 0L) {
    return(FALSE)
  }

  all_qualitative <- dplyr::bind_rows(all_qualitative)
  if (nrow(all_qualitative) == 0L || !"variable" %in% names(all_qualitative)) {
    return(FALSE)
  }

  rows <- all_qualitative[
    as.character(all_qualitative$variable) == variable,
    ,
    drop = FALSE
  ]
  if (nrow(rows) == 0L) {
    return(FALSE)
  }

  modalities <- unique(as.character(rows$modality))
  modalities <- modalities[!is.na(modalities)]
  length(modalities) == 2L
}

.qualitative_fact_text_nail_catdes <- function(row) {
  variable_label <- .display_variable_label_nail_catdes(row$variable)
  modality_label <- .display_modality_label_nail_catdes(
    row$modality,
    row$variable
  )

  paste0(
    'The response/modality "', modality_label,
    '" for variable/proposition "', variable_label,
    '" is ', .qualitative_frequency_word_nail_catdes(row$direction),
    ' in this group than in the full sample ',
    '(group=', .format_catdes_plain_percent(row$percentage_in_group),
    '; full sample=', .format_catdes_plain_percent(row$global_percentage), ').'
  )
}

.qualitative_prompt_line_nail_catdes <- function(row) {
  modality_label <- .display_modality_label_nail_catdes(
    row$modality,
    row$variable
  )

  paste0(
    'The response/modality "', modality_label,
    '" is ', .qualitative_frequency_word_nail_catdes(row$direction),
    ' in this group than in the full sample ',
    '(group=', .format_catdes_plain_percent(row$percentage_in_group),
    '; full sample=', .format_catdes_plain_percent(row$global_percentage), ').'
  )
}

.quantitative_fact_text_nail_catdes <- function(row) {
  paste0(
    'The mean of "', .display_variable_label_nail_catdes(row$variable), '" is ',
    .quantitative_mean_word_nail_catdes(row$direction),
    ' in this group than in the full sample ',
    '(group mean=', .format_catdes_plain_number(row$group_mean),
    '; full-sample mean=', .format_catdes_plain_number(row$overall_mean), ').'
  )
}

.build_semantic_facing_evidence_nail_catdes <- function(statistical_profiles,
                                                         interpretation_evidence) {
  .validate_statistical_profiles_nail_catdes(statistical_profiles)

  group_names <- names(interpretation_evidence$groups)
  groups <- stats::setNames(vector("list", length(group_names)), group_names)
  n_displayed <- 0L
  n_added_binary <- 0L

  for (group_name in group_names) {
    selected <- interpretation_evidence$groups[[group_name]]
    qualitative_selected <- .order_markers_for_nail_catdes(selected$qualitative_markers)
    quantitative_selected <- .order_markers_for_nail_catdes(selected$quantitative_markers)

    fact_tables <- list()
    fact_text <- character(0)
    k <- 0L

    if (is.data.frame(qualitative_selected) && nrow(qualitative_selected) > 0L) {
      selected_variables <- unique(as.character(qualitative_selected$variable))
      full_qualitative <- statistical_profiles$groups[[group_name]]$qualitative_markers

      for (variable in selected_variables) {
        selected_block <- qualitative_selected[
          as.character(qualitative_selected$variable) == variable,
          ,
          drop = FALSE
        ]
        selected_block <- .order_markers_for_nail_catdes(selected_block)

        binary <- .is_binary_qualitative_variable_nail_catdes(
          statistical_profiles,
          variable
        )

        if (isTRUE(binary)) {
          block <- full_qualitative[
            as.character(full_qualitative$variable) == variable,
            ,
            drop = FALSE
          ]
          if (isTRUE(interpretation_evidence$settings$drop_negative)) {
            block <- block[
              !(block$direction %in% "underrepresented"),
              ,
              drop = FALSE
            ]
          }
          block <- .order_markers_for_nail_catdes(block)
          if (nrow(block) == 0L) {
            block <- selected_block
          }
          block_type <- "binary_complete_contrast"
        } else {
          block <- selected_block
          block_type <- "multilevel_selected_only"
        }

        block$display_origin <- ifelse(
          block$evidence_id %in% selected_block$evidence_id,
          "selected",
          "completed_binary_contrast"
        )
        block$representation_block <- block_type
        block$factual_statement <- vapply(
          seq_len(nrow(block)),
          function(i) .qualitative_fact_text_nail_catdes(block[i, , drop = FALSE]),
          character(1)
        )
        block$prompt_statement <- vapply(
          seq_len(nrow(block)),
          function(i) .qualitative_prompt_line_nail_catdes(block[i, , drop = FALSE]),
          character(1)
        )

        fact_text <- c(
          fact_text,
          paste0('- For variable/proposition "', .display_variable_label_nail_catdes(variable), '":'),
          paste0("  - ", block$prompt_statement)
        )

        k <- k + 1L
        fact_tables[[k]] <- block
      }
    }

    if (is.data.frame(quantitative_selected) && nrow(quantitative_selected) > 0L) {
      block <- quantitative_selected
      block$display_origin <- "selected"
      block$representation_block <- "quantitative_selected"
      block$factual_statement <- vapply(
        seq_len(nrow(block)),
        function(i) .quantitative_fact_text_nail_catdes(block[i, , drop = FALSE]),
        character(1)
      )
      fact_text <- c(fact_text, paste0("- ", block$factual_statement))
      k <- k + 1L
      fact_tables[[k]] <- block
    }

    displayed <- if (length(fact_tables) > 0L) {
      dplyr::bind_rows(fact_tables)
    } else {
      interpretation_evidence$selected_evidence_registry[0, , drop = FALSE]
    }

    added_binary <- if (is.data.frame(displayed) && nrow(displayed) > 0L) {
      sum(displayed$display_origin == "completed_binary_contrast", na.rm = TRUE)
    } else {
      0L
    }

    status <- selected$status
    text <- if (length(fact_text) == 0L) {
      "*No selected statistical evidence for this group.*"
    } else {
      paste(fact_text, collapse = "\n")
    }

    groups[[group_name]] <- list(
      group = group_name,
      status = status,
      selected_evidence_ids = selected$selected_evidence_ids,
      displayed_evidence = displayed,
      text = text,
      metrics = list(
        n_selected = as.integer(length(selected$selected_evidence_ids)),
        n_displayed = as.integer(if (is.data.frame(displayed)) nrow(displayed) else 0L),
        n_added_binary_contrast = as.integer(added_binary)
      )
    )

    n_displayed <- n_displayed + groups[[group_name]]$metrics$n_displayed
    n_added_binary <- n_added_binary + groups[[group_name]]$metrics$n_added_binary_contrast
  }

  out <- list(
    groups = groups,
    settings = list(
      representation = "hybrid_plain",
      qualitative_binary_rule = paste(
        "When a selected qualitative variable is binary, display every",
        "significant modality available for that variable in the group."
      ),
      qualitative_multilevel_rule = paste(
        "For multi-level qualitative variables, display only modalities",
        "selected by the deterministic sampling step."
      ),
      quantitative_rule = paste(
        "Display selected quantitative markers as plain-language higher/lower",
        "mean facts."
      ),
      llm_exposes_evidence_ids = FALSE,
      llm_exposes_p_values = FALSE,
      llm_exposes_v_tests = FALSE
    ),
    metadata = list(
      schema = "NaileR::catdes_semantic_facing_evidence",
      schema_version = "1.0.0",
      source_schema = interpretation_evidence$metadata$schema,
      n_groups = as.integer(length(groups)),
      n_selected_evidence = as.integer(
        interpretation_evidence$metadata$n_selected_evidence
      ),
      n_displayed_evidence = as.integer(n_displayed),
      n_added_binary_contrast = as.integer(n_added_binary)
    )
  )
  class(out) <- c("nail_catdes_semantic_facing_evidence", "list")
  out
}

.catdes_approved_reading_nail_catdes <- function() {
  paste(
    "The results come from `FactoMineR::catdes()`. Each qualitative finding compares the frequency of a response modality within a group with its frequency in the full analyzed sample.",
    "MORE FREQUENT indicates statistical overrepresentation; LESS FREQUENT indicates statistical underrepresentation. The full sample is the reference, not another group.",
    "Overrepresentation does not necessarily imply a majority within the group. Interpret each direction together with the reported group and full-sample percentages.",
    "Interpret each response modality according to its actual meaning, including negation and, when relevant, its position on an ordered scale. Do not infer the distribution of unreported modalities from a single displayed result.",
    "Each quantitative finding compares a variable's mean within a group with its mean in the full analyzed sample. HIGHER and LOWER indicate that the group mean is statistically higher or lower, respectively.",
    "Read each difference according to what the variable measures, its unit when known, and the meaning of high and low values. Do not assume that higher means better or lower means worse.",
    "If the variable's meaning, scale, or unit is unclear, do not invent it. Do not compare means of unrelated variables as if they were measured on the same scale.",
    "Base your analysis on the provided statistical evidence. Do not make assumptions about variables or modalities that are not shown.",
    sep = "\n"
  )
}

.catdes_approved_interpretation_nail_catdes <- function(interpretation_mode) {
  shared <- paste(
    "Interpret each group by considering its statistical characteristics jointly, rather than describing variables one by one. Identify meaningful patterns and distinctive configurations, and develop a substantive synthesis that reveals what emerges from their combination.",
    "Use the study context to connect characteristics conceptually, while grounding your interpretation in the provided evidence. Do not present these connections as statistically demonstrated relationships or causal mechanisms. Preserve important nuances and ambiguities, without forcing an artificial coherence.",
    sep = "\n"
  )

  identity <- if (identical(interpretation_mode, "standard")) {
    paste(
      "Each group corresponds to an observed category defined by a specific variable and one of its response modalities. All group members share this modality.",
      "Use the meaning of both the defining variable and its modality to guide the interpretation of the group's statistical characteristics. Explain how the displayed findings characterize this category, combining its known identity with the multidimensional profile emerging from the evidence.",
      "Preserve the original category name. You may develop a higher-level interpretation, but do not replace the observed category with an invented identity.",
      sep = "\n"
    )
  } else {
    paste(
      "In latent interpretation mode, each group label is an identifier; do not infer how the groups were formed from the label alone.",
      "Use the supplied study context and data to determine whether the groups are constructed profiles, observed categories used as a latent-style exercise, or another analyst-defined partition. Interpret each group's combined statistical characteristics to identify what makes it distinctive.",
      "When supported by the evidence, propose a concise, meaningful name that captures the group's overall profile. Keep the original identifier alongside the proposed name.",
      "Do not force a label when the profile is too heterogeneous or insufficiently informative.",
      sep = "\n"
    )
  }

  paste(shared, identity, sep = "\n")
}

.catdes_approved_output_nail_catdes <- function() {
  "Write a clear, substantive interpretation highlighting the central profile, its main supporting statistical characteristics, and important nuances or exceptions. Favor meaningful synthesis over repetitive numerical reporting."
}

.validate_catdes_prompt_overrides <- function(prompt_overrides) {
  if (is.null(prompt_overrides)) {
    return(NULL)
  }
  if (!is.list(prompt_overrides)) {
    stop("prompt_overrides must be a named list.", call. = FALSE)
  }
  block_names <- names(prompt_overrides)
  if (length(prompt_overrides) == 0L ||
      is.null(block_names) ||
      anyNA(block_names) ||
      any(!nzchar(block_names))) {
    stop("prompt_overrides must be a named list.", call. = FALSE)
  }
  if (anyDuplicated(block_names)) {
    stop("prompt_overrides must not contain duplicated block names.", call. = FALSE)
  }

  allowed <- c("reading", "interpretation", "output")
  unknown <- setdiff(block_names, allowed)
  if (length(unknown) > 0L) {
    stop(
      paste0(
        "Unknown prompt_overrides block(s): ",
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
        "Each prompt_overrides block must be one non-empty, non-NA character string; invalid block(s): ",
        paste(names(prompt_overrides)[invalid], collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  prompt_overrides
}


.validate_catdes_conclusion <- function(conclusion) {
  if (is.null(conclusion)) {
    return(NULL)
  }

  if (!is.character(conclusion) ||
      length(conclusion) != 1L ||
      is.na(conclusion) ||
      !nzchar(trimws(conclusion))) {
    stop(
      "`conclusion` must be one non-empty, non-NA character string.",
      call. = FALSE
    )
  }

  conclusion
}

#' Return the approved default CATDES prompt blocks
#'
#' @param interpretation_mode Either "standard" for observed categories or
#'   "latent" for interpreting groups whose substantive meaning may be inferred
#'   from their statistical profile. In latent mode, group provenance must come
#'   from the supplied context and data; it is not inferred from a label alone.
#' @param isolate.groups Logical indicating local (TRUE) or joint (FALSE)
#'   interpretation scope. The editable blocks are shared across scopes; the
#'   protected task block is selected by nail_catdes().
#' @return A named list with reading, interpretation, and output.
#'   The texts are independent of statistical data and do not expose evidence.
#' @examples
#' catdes_defaults <- nail_catdes_default_blocks(
#'   interpretation_mode = "latent",
#'   isolate.groups = TRUE
#' )
#' names(catdes_defaults)
#' cat(substr(catdes_defaults$interpretation, 1, 300), "\n")
#' @export
nail_catdes_default_blocks <- function(
    interpretation_mode = c("standard", "latent"),
    isolate.groups = TRUE) {
  interpretation_mode <- match.arg(interpretation_mode)
  assert_single_logical(isolate.groups, "isolate.groups")

  list(
    reading = .catdes_approved_reading_nail_catdes(),
    interpretation = .catdes_approved_interpretation_nail_catdes(
      interpretation_mode
    ),
    output = .catdes_approved_output_nail_catdes()
  )
}

.catdes_prompt_blocks_with_overrides <- function(
    interpretation_mode,
    isolate_groups,
    prompt_overrides) {
  defaults <- nail_catdes_default_blocks(
    interpretation_mode = interpretation_mode,
    isolate.groups = isolate_groups
  )
  if (is.null(prompt_overrides) || length(prompt_overrides) == 0L) {
    return(defaults)
  }
  defaults[names(prompt_overrides)] <- prompt_overrides
  defaults
}

.catdes_dynamic_identity_nail_catdes <- function(interpretation_mode,
                                                 target_label,
                                                 group_name,
                                                 joint = FALSE) {
  if (identical(interpretation_mode, "standard")) {
    if (isTRUE(joint)) {
      return(paste0(
        "The displayed observed categories are response modalities of the grouping variable '",
        target_label,
        "'. Preserve each category's original name."
      ))
    }
    return(paste0(
      "The observed category shown below is the response modality '",
      group_name,
      "' of the grouping variable '",
      target_label,
      "'. Preserve its original name."
    ))
  }

  if (isTRUE(joint)) {
    return(
      "In latent interpretation mode, the displayed group identifiers are labels in the headings. Do not infer how the groups were formed from the labels alone; use the supplied study context and data. Keep each original identifier alongside any proposed interpretive name."
    )
  }

  paste0(
    "In latent interpretation mode, the group identifier shown below is '",
    group_name,
    "'. Do not infer how the group was formed from this label alone; use the supplied study context and data. Keep this original identifier alongside any proposed interpretive name."
  )
}

.local_task_nail_catdes <- function(interpretation_mode,
                                    joint = FALSE,
                                    target_label = "the target variable",
                                    group_name = NULL,
                                    evidence_status = NULL) {
  task <- if (isTRUE(joint)) {
    task <- "Interpret each displayed group, then provide an overall synthesis of meaningful similarities, contrasts, and configurations across groups. Do not present descriptive contrasts as statistically demonstrated pairwise differences."
    if (length(evidence_status) > 0L &&
        any(evidence_status != "ready")) {
      no_evidence_groups <- names(evidence_status)[evidence_status != "ready"]
      task <- paste(
        task,
        paste0(
          "For the displayed group(s) without retained statistical evidence (",
          paste(no_evidence_groups, collapse = ", "),
          "), state that no evidence-based characterization is supported and do not invent a profile."
        ),
        sep = "\n"
      )
    }
    task
  } else {
    task <- "Interpret only the selected group using its displayed statistical evidence. Do not describe groups whose profiles have not been provided."
    if (length(evidence_status) == 1L &&
        !identical(unname(evidence_status[[1L]]), "ready")) {
      task <- paste(
        task,
        "No retained statistical evidence is available for this group under the current settings. State this limitation explicitly and do not invent a profile.",
        sep = "\n"
      )
    }
    task
  }

  identity <- .catdes_dynamic_identity_nail_catdes(
    interpretation_mode = interpretation_mode,
    target_label = target_label,
    group_name = group_name,
    joint = joint
  )
  paste(task, identity, sep = "\n")
}
.build_catdes_prompt_blocks_nail_catdes <- function(semantic_facing_evidence,
                                                    introduction,
                                                    request,
                                                    interpretation_mode,
                                                    target_label,
                                                    isolate_groups = TRUE,
                                                    prompt_overrides = NULL) {
  group_names <- names(semantic_facing_evidence$groups)
  defaults <- .catdes_prompt_blocks_with_overrides(
    interpretation_mode = interpretation_mode,
    isolate_groups = isolate_groups,
    prompt_overrides = prompt_overrides
  )

  evidence_status <- stats::setNames(
    vapply(
      semantic_facing_evidence$groups,
      function(group) group$status,
      character(1)
    ),
    group_names
  )

  if (any(evidence_status != "ready") &&
      is.null(prompt_overrides$output)) {
    defaults$output <- paste(
      defaults$output,
      "For any displayed group without retained statistical evidence, state that no evidence-based characterization is supported under the current settings and do not invent one.",
      sep = "\n\n"
    )
  }

  if (!isTRUE(isolate_groups)) {
    group_label <- .unit_label(interpretation_mode)
    evidence <- vapply(group_names, function(group_name) {
      paste0(
        "## ", group_label, " \"", group_name, "\"\n\n",
        semantic_facing_evidence$groups[[group_name]]$text
      )
    }, character(1))

    return(list(
      portfolio = list(
        context = introduction,
        reading = defaults$reading,
        question = request,
        interpretation = defaults$interpretation,
        local_task = .local_task_nail_catdes(
          interpretation_mode,
          joint = TRUE,
          target_label = target_label,
          evidence_status = evidence_status
        ),
        evidence = paste(evidence, collapse = "\n\n---\n\n"),
        output = defaults$output
      )
    ))
  }

  stats::setNames(lapply(group_names, function(group_name) {
    group <- semantic_facing_evidence$groups[[group_name]]
    list(
      context = introduction,
      reading = defaults$reading,
      question = request,
      interpretation = defaults$interpretation,
      local_task = .local_task_nail_catdes(
        interpretation_mode,
        target_label = target_label,
        group_name = group_name,
        evidence_status = evidence_status[[group_name]]
      ),
      evidence = group$text,
      output = defaults$output
    )
  }), group_names)
}

.render_catdes_prompt_blocks_nail_catdes <- function(blocks,
                                                     group_label = NULL,
                                                     group_name = NULL) {
  data_block <- if (is.null(group_name)) {
    blocks$evidence
  } else {
    paste0(
      "## ", group_label, " \"", group_name, "\"\n\n",
      blocks$evidence
    )
  }

  parts <- c(
    "# Introduction",
    blocks$context,
    "---",
    "## How to Read the Statistical Evidence",
    blocks$reading,
    "# Overall Analytical Request",
    blocks$question,
    "## Interpretation Rules",
    blocks$interpretation,
    if (is.null(group_name)) "# Global Task" else "# Local Task",
    blocks$local_task,
    "# Data",
    data_block
  )

  if (!is.null(blocks$output) && nzchar(trimws(blocks$output))) {
    parts <- c(
      parts,
      "# Output",
      blocks$output
    )
  }

  normalize_blank_lines(paste(parts, collapse = "\n\n"))
}

.build_local_semantic_prompts_nail_catdes <- function(semantic_facing_evidence,
                                                       introduction,
                                                       request,
                                                       interpretation_mode,
                                                       target_label,
                                                       prompt_overrides = NULL) {
  prompt_blocks <- .build_catdes_prompt_blocks_nail_catdes(
    semantic_facing_evidence = semantic_facing_evidence,
    introduction = introduction,
    request = request,
    interpretation_mode = interpretation_mode,
    target_label = target_label,
    isolate_groups = TRUE,
    prompt_overrides = prompt_overrides
  )

  prompts <- lapply(
    names(prompt_blocks),
    function(group_name) {
      .render_catdes_prompt_blocks_nail_catdes(
        blocks = prompt_blocks[[group_name]],
        group_label = .unit_label(interpretation_mode),
        group_name = group_name
      )
    }
  )
  names(prompts) <- names(prompt_blocks)
  attr(prompts, "catdes_prompt_blocks") <- prompt_blocks

  prompts
}

.build_semantic_profiles_nail_catdes <- function(local_results,
                                                  local_prompts,
                                                  semantic_facing_evidence,
                                                  interpretation_mode,
                                                  target_label,
                                                  generated,
                                                  architecture = "local") {
  group_names <- names(semantic_facing_evidence$groups)
  groups <- stats::setNames(vector("list", length(group_names)), group_names)

  for (group_name in group_names) {
    evidence_group <- semantic_facing_evidence$groups[[group_name]]
    result_group <- if (!is.null(local_results)) local_results[[group_name]] else NULL

    response <- NULL
    if (is.data.frame(result_group) && "response" %in% names(result_group) && nrow(result_group) > 0L) {
      response <- as.character(result_group$response[[1L]])
    }

    groups[[group_name]] <- list(
      group = group_name,
      status = if (!identical(evidence_group$status, "ready")) {
        evidence_group$status
      } else if (identical(architecture, "joint") && isTRUE(generated)) {
        "joint_response_not_stored"
      } else if (isTRUE(generated) && is.null(response)) {
        "generation_missing"
      } else if (isTRUE(generated)) {
        "generated"
      } else {
        "prompt_ready"
      },
      prompt = local_prompts[[group_name]],
      response = response,
      backend_result = result_group,
      prompt_role = if (identical(architecture, "joint")) {
        "local_audit_only"
      } else {
        "generation_prompt"
      },
      selected_evidence_ids = evidence_group$selected_evidence_ids,
      n_selected_evidence = evidence_group$metrics$n_selected,
      n_displayed_evidence = evidence_group$metrics$n_displayed
    )
  }

  out <- list(
    groups = groups,
    settings = list(
      interpretation_mode = interpretation_mode,
      target_label = target_label,
      architecture = architecture,
      global_synthesis_performed = FALSE,
      local_responses_generated = identical(architecture, "local") &&
        isTRUE(generated)
    ),
    metadata = list(
      schema = "NaileR::catdes_semantic_profiles",
      schema_version = "0.1.0",
      n_groups = as.integer(length(groups)),
      n_generated = as.integer(sum(vapply(
        groups,
        function(group) identical(group$status, "generated"),
        logical(1)
      )))
    )
  )
  class(out) <- c("nail_catdes_semantic_profiles", "list")
  out
}

# ---------------------------------------------------------------------------
# Validation and compatibility artifacts
# ---------------------------------------------------------------------------
.validate_zero_one_nail_catdes <- function(x, argument) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x < 0 || x > 1) {
    stop(
      sprintf("`%s` must be a single numeric value in [0, 1].", argument),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

validate_catdes_inputs <- function(dataset = NULL,
                                   num.var = NULL,
                                   x = NULL,
                                   isolate.groups = FALSE,
                                   quali.sample = 1,
                                   quanti.sample = 1,
                                   drop.negative = FALSE,
                                   proba = 0.05,
                                   generate = FALSE,
                                   interpretation_mode = c("standard", "latent")) {
  match.arg(interpretation_mode)

  if (!is.null(x) && !is.null(dataset)) {
    stop("Provide only one of `x` and `dataset`.", call. = FALSE)
  }
  if (is.null(x) && is.null(dataset)) {
    stop("Provide either `x` or `dataset`.", call. = FALSE)
  }

  if (!is.null(dataset)) {
    assert_data_frame(dataset, "dataset")
    if (ncol(dataset) < 2L) {
      stop("`dataset` must contain at least two columns.", call. = FALSE)
    }
    assert_column_index(num.var, ncol(dataset), "num.var")
  } else if (!is.null(num.var)) {
    stop("`num.var` cannot be used when `x` is supplied.", call. = FALSE)
  }

  assert_single_logical(isolate.groups, "isolate.groups")
  assert_single_logical(drop.negative, "drop.negative")
  assert_single_logical(generate, "generate")
  .validate_zero_one_nail_catdes(quali.sample, "quali.sample")
  .validate_zero_one_nail_catdes(quanti.sample, "quanti.sample")

  if (!is.numeric(proba) || length(proba) != 1L || is.na(proba) ||
      !is.finite(proba) || proba <= 0 || proba > 1) {
    stop("`proba` must be a single numeric value in (0, 1].", call. = FALSE)
  }

  invisible(TRUE)
}

.catdes_no_results_data_frame <- function(model, prompt,
                                           response = "No significant differences found.") {
  data.frame(
    model = model,
    created_at = Sys.time(),
    response = response,
    done = TRUE,
    prompt = prompt,
    stringsAsFactors = FALSE
  )
}

.catdes_backend_response_text <- function(x) {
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

  NULL
}

.catdes_llm_responses <- function(local_results,
                                  interpretation_evidence) {
  if (is.null(local_results) ||
      length(local_results) == 0L) {
    return(NULL)
  }

  ready_names <- names(interpretation_evidence$groups)[
    vapply(
      interpretation_evidence$groups,
      function(group) identical(group$status, "ready"),
      logical(1)
    )
  ]

  if (length(ready_names) == 0L) {
    return(NULL)
  }

  out <- lapply(
    local_results[ready_names],
    .catdes_backend_response_text
  )
  keep <- !vapply(out, is.null, logical(1))
  out <- out[keep]

  if (length(out) == 0L) {
    return(NULL)
  }

  out
}

.attach_nail_catdes_artifacts <- function(result,
                                          normalized,
                                          interpretation_evidence,
                                          semantic_facing_evidence,
                                          local_prompts,
                                          prompt_blocks,
                                          semantic_profiles,
                                          catdes_settings,
                                          llm_io,
                                          catdes_textual_enrichment = NULL) {
  attr(result, "statistical_profiles") <- normalized$statistical_profiles
  attr(result, "interpretation_evidence") <- interpretation_evidence
  attr(result, "semantic_facing_evidence") <- semantic_facing_evidence
  attr(result, "local_prompts") <- local_prompts
  attr(result, "catdes_prompt_blocks") <- prompt_blocks
  attr(result, "semantic_profiles") <- semantic_profiles
  if (!is.null(normalized$catdes_result)) {
    attr(result, "catdes_result") <- normalized$catdes_result
  }
  attr(result, "catdes_settings") <- catdes_settings
  attr(result, "llm_io") <- llm_io
  if (!is.null(catdes_textual_enrichment)) {
    attr(result, "catdes_textual_enrichment") <- catdes_textual_enrichment
  }
  result
}


#' Describe and interpret groups
#'
#' Find out what makes each group distinctive. `nail_catdes()` first uses R to identify the variables and categories associated with each group. It then prepares those results for an optional written interpretation by a language model (LLM). The LLM does not calculate or change the statistics.
#' @param dataset A data frame with one group variable and at least one variable describing the groups. Use this for the usual workflow; `NULL` when supplying `x`.
#' @param num.var Column number of the group variable when using `dataset`.
#' @param x Advanced alternative to `dataset`: already prepared `statistical_profiles`, an object carrying them, or a supported existing CATDES result. Do not supply `x` and `dataset` together.
#' @param num.textual Optional column number of individual written comments in `dataset`. The column is excluded from CATDES and used for a second interpretation pass. Not available with prepared `x`.
#' @param introduction Study context for the LLM: the population, the measurements and their meaning. A default is used when `NULL`; this text is not statistical evidence.
#' @param request The question you want the LLM to answer. A default suited to the mode and group scope is used when `NULL`.
#' @param conclusion Instructions for the final written answer, replacing the default `output` block. Cannot be combined with `prompt_overrides$output`.
#' @param interpretation_mode `"standard"` (default): observed groups with known names; `"latent"`: groups constructed by a method such as clustering, whose meaning can be explored.
#' @param isolate.groups `FALSE` (default): one prompt comparing all groups; `TRUE`: one separate prompt and interpretation per group.
#' @param proba Significance threshold (default `0.05`) when preparing statistical profiles. Already prepared `statistical_profiles` are not filtered again.
#' @param row.w Optional weights for individual rows, used with raw `dataset` only (`NULL` by default).
#' @param quali.sample Proportion of eligible qualitative findings shown to the LLM, between `0` and `1` (`1` by default).
#' @param quanti.sample Proportion of eligible quantitative findings shown to the LLM, between `0` and `1` (`1` by default).
#' @param drop.negative If `TRUE`, do not show underrepresented categories or lower quantitative findings to the LLM; the complete statistical profile is unchanged. Default: `FALSE`.
#' @param textual.sample Proportion of non-empty comments sampled within each group for textual enrichment, greater than `0` and at most `1` (`1` by default). No effect without `num.textual`.
#' @param textual.seed Optional random seed for reproducible selection of comments (`NULL` by default). It does not change the caller’s global random-number state. No effect without `num.textual`.
#' @param prompt_overrides Advanced named list replacing the whole `reading`, `interpretation` and/or `output` block. Unspecified blocks stay unchanged; replacement may remove scientific cautions.
#' @param provider LLM provider, `"ollama"` (default) or `"gemini"`.
#' @param model Model to use for generation. When omitted, the provider’s default is `"llama3"` for Ollama or `"gemini-2.5-flash"` for Gemini. A model specified explicitly is respected.
#' @param generate `FALSE` (default): prepare prompts only; `TRUE`: request an interpretation from the LLM.
#' @param ... Extra options for the chosen LLM provider. Unknown or incompatible options cause an error, even in preview mode. For textual enrichment, validated options apply to both passes.
#' @details
#' ## What it does
#'
#' Start with a data frame containing a group variable and the variables used to describe the groups. Groups can already exist in your data (for example, species or customer segments), or they can have been built by another method (for example, MCA followed by clustering). `nail_catdes()` **describes existing groups; it does not create the groups**.
#'
#' With raw data, NaileR runs [FactoMineR::catdes()] once through [nail_catdes_prep()]. With a prepared profile, it reuses the stored statistical results. In both cases, the complete statistical evidence is kept separate from the smaller set of findings shown to the LLM.
#'
#' ## Observed groups or constructed groups?
#'
#' - Use `interpretation_mode = "standard"` (the default) for groups whose names already have a clear meaning, such as iris species. The LLM should describe these groups without inventing a new identity for them.
#' - Use `interpretation_mode = "latent"` for groups built by a statistical method, such as clusters from MCA and HCPC. The LLM can suggest what distinguishes each group, but must keep its original identifier. A proposed name is an interpretation, not a statistical result.
#'
#' ## Compare the groups or describe them one by one?
#'
#' - `isolate.groups = FALSE` (the default): prepare **one joint prompt** containing the selected findings for all groups. The LLM can compare them in one response.
#' - `isolate.groups = TRUE`: prepare **one prompt per group**. Each prompt contains only that group's findings and is suited to a stand-alone portrait.
#'
#' This choice changes the scope of the interpretation, **not** the statistical calculations. Joint mode may also keep local prompts for inspection; those are not additional LLM calls.
#'
#' ## How to read the findings
#'
#' - **Categories:** a group can contain a category more often, or less often, than expected from its presence in the full data. These findings help distinguish groups; they do not prove why the differences exist.
#' - **Numeric variables:** a group can have higher or lower values of a measurement than the overall reference used by CATDES. Check the meaning and direction of the scale before describing a difference as favorable or unfavorable.
#' - **Statistical significance:** a small p-value is evidence of an association under the statistical model; it does not tell us how important that difference is in practice.
#'
#' The full statistical results retain the tests, p-values, v-tests and identifiers needed for checking the analysis. The prompt presents selected findings as clear factual statements, without asking the LLM to calculate statistics. Several findings may be considered together for interpretation, but this does not establish relationships **between** the descriptive variables or causal mechanisms.
#'
#' ## Choose which findings the LLM receives
#'
#' - `proba` sets the significance threshold when statistical profiles are calculated or prepared from raw results. It does **not** re-filter a `statistical_profiles` object already supplied through `x`.
#' - `quali.sample` and `quanti.sample` choose the share of ranked qualitative and quantitative findings shown to the LLM, respectively. A value of `1` keeps all eligible findings; `0` keeps none; values in between keep the highest-ranked findings.
#' - `drop.negative = TRUE` hides underrepresented qualitative categories and lower quantitative findings **from the prompt**. They are still present in the full statistical results.
#'
#' These sampling options select **statistical findings, not rows or participants**. Reducing the prompt can make it easier to read, but it can also hide useful contrasts.
#'
#' ## Tell the LLM what you want to understand
#'
#' - `introduction`: describe the study, who or what was observed, the meaning of measurements, and relevant context.
#' - `request`: state the question you want answered. For example, ask for a portrait of each constructed group rather than a list of variables.
#' - `conclusion`: specify how the final answer should be written. It replaces the complete default `output` block.
#' - `prompt_overrides` (advanced): replace one or more complete `reading`, `interpretation`, or `output` instruction blocks. **Replacing a block also removes its built-in scientific cautions.** To add your own guidance while keeping the defaults, first retrieve them with [nail_catdes_default_blocks()]. Do not provide `conclusion` and `prompt_overrides$output` together.
#'
#' Context and user requests help the LLM understand the study; **they are not additional statistical evidence**.
#'
#' ## Add open-ended comments when available
#'
#' If `num.textual` identifies a column of individual comments, NaileR keeps that column out of the CATDES calculation and prepares an optional **two-pass interpretation**:
#'
#' 1. Interpret the statistical group profiles.
#' 2. Use selected comments to revisit, enrich or qualify that initial interpretation.
#'
#' `textual.sample` chooses the share of non-empty comments within each group. `textual.seed` makes this choice reproducible. Neither changes the full statistical profile or the complete register of comments.
#'
#' With `generate = FALSE`, the first prompt and selected comments are available, but the second prompt cannot be finalized without the first LLM response. With `generate = TRUE`, both passes are recorded for inspection through [nail_catdes_enrichment()]. After a successful second pass, [nail_prompt()] and [nail_response()] expose the enriched interpretation. The initial interpretation remains available in the enrichment record. Comments can provide perspective, but they do not change the statistical findings or prove causal explanations.
#'
#' ## Preview before generating
#'
#' `generate = FALSE` (the default) prepares the prompt or prompts without contacting an LLM. Use [nail_evidence()] to inspect the statistical evidence, [nail_prompt()] to read the exact prompt, and [nail_prompt_blocks()] to inspect its instructions. With `generate = TRUE`, NaileR sends the prompt to the selected provider and model; use [nail_response()] to read the LLM response.
#' @return With `generate = FALSE`, the main result is one character prompt when `isolate.groups = FALSE`, or named prompts when `isolate.groups = TRUE`. With `generate = TRUE`, it is one backend data frame (joint mode) or named backend results (separate mode).
#'
#' Statistical evidence and supporting details are stored as **attributes**, rather than as `$` fields:
#'
#' - `statistical_profiles`: the complete group descriptions calculated or reused by R.
#' - `interpretation_evidence`: the findings selected for the LLM.
#' - `semantic_facing_evidence`: clear factual statements based on those findings.
#' - `local_prompts`, `catdes_prompt_blocks`: prompts and instruction blocks kept for checking.
#' - `semantic_profiles`: structured interpretation records or generation status.
#' - `catdes_result`: the original FactoMineR result, when available.
#' - `catdes_settings`: analysis, selection and generation settings.
#' - `llm_io`: exact prompts and raw responses, when available.
#'
#' If `num.textual` is used, [nail_catdes_enrichment()] gives access to the full comment record and the two interpretation passes. [nail_evidence()] still returns the statistical group profiles. The separate [nail_catdes_textual()] workflow remains available for compatibility.
#'
#' The default final-answer instruction allows free-form writing; it does not impose JSON or a reporting template.
#' Use [nail_evidence()] to inspect the statistical evidence, [nail_prompt()] to
#' read the prompt, [nail_prompt_blocks()] to inspect its instructions, and
#' [nail_response()] to read the LLM response after generation.
#' @seealso [FactoMineR::catdes()], [nail_catdes_prep()], [nail_catdes_ground()], [nail_catdes_textual()], [nail_catdes_enrichment()], [nail_catdes_default_blocks()], [nail_evidence()], [nail_prompt()], [nail_prompt_blocks()], [nail_response()]
#' @importFrom dplyr mutate filter arrange desc pull select slice_sample group_by n ungroup
#' @importFrom glue glue
#' @importFrom tibble rownames_to_column column_to_rownames
#' @importFrom stats quantile
#' @importFrom rlang sym
#' @importFrom FactoMineR catdes
#' @export
#' @examples
#' # All examples below are previews: generate = FALSE never contacts an LLM.
#' # Inspect the evidence and prompt before requesting any interpretation.
#'
#' data(iris)
#'
#' ## 1. Iris: characterize the observed species
#' # Question: which measurements differ across the observed species?
#' iris_preview <- nail_catdes(
#'   dataset = iris,
#'   num.var = 5,
#'   interpretation_mode = "standard",
#'   isolate.groups = TRUE,
#'   generate = FALSE
#' )
#' iris_evidence <- nail_evidence(iris_preview)
#' iris_prompt <- nail_prompt(iris_preview, print = FALSE)
#' iris_evidence
#' iris_prompt
#'
#' # The evidence is the complete canonical CATDES object. The prompt is
#' # the exact request prepared for one prompt per observed species.
#'
#' ## 2. Iris: use one joint prompt
#' iris_joint <- nail_catdes(
#'   dataset = iris,
#'   num.var = 5,
#'   interpretation_mode = "standard",
#'   isolate.groups = FALSE,
#'   generate = FALSE
#' )
#' nail_evidence(iris_joint)
#' nail_prompt(iris_joint, print = FALSE)
#' # The joint option compares the same evidence in one prompt.
#'
#' # 3. A custom analytical request changes the question, not the evidence.
#' iris_custom <- nail_catdes(
#'   iris, num.var = 5, interpretation_mode = "standard",
#'   isolate.groups = TRUE,
#'   request = "Describe the main morphological distinctions.",
#'   generate = FALSE
#' )
#' identical(nail_evidence(iris_preview), nail_evidence(iris_custom))
#' nail_prompt(iris_custom, print = FALSE)
#'
#' # 4. Replace only the final output instruction with the common interface.
#' iris_conclusion <- nail_catdes(
#'   dataset = iris, num.var = 5,
#'   conclusion = "Provide a concise synthesis of the displayed profiles.",
#'   generate = FALSE
#' )
#' nail_prompt(iris_conclusion, print = FALSE)
#'
#' # 5. Food-waste survey: MCA/HCPC creates the groups and the public
#' #    nail_catdes() entry point computes and interprets their CATDES markers.
#' data(waste)
#' waste <- waste[-14]
#' set.seed(1)
#' waste_mca <- FactoMineR::MCA(
#'   waste, quali.sup = c(1, 2, 50:76), ncp = 35,
#'   level.ventil = 0.05, graph = FALSE
#' )
#' waste_hcpc <- FactoMineR::HCPC(waste_mca, nb.clust = 3, graph = FALSE)
#' waste_data <- waste_hcpc$data.clust
#' waste_preview <- nail_catdes(
#'   dataset = waste_data, num.var = ncol(waste_data),
#'   interpretation_mode = "latent",
#'   introduction = paste(
#'     "This survey describes reported food-waste practices and related",
#'     "attitudes. The groups were constructed from the questionnaire",
#'     "responses; the interpretation should summarize displayed associations,",
#'     "not explain their causes or rank participants morally."
#'   ),
#'   request = paste(
#'     "For each constructed group, describe the coherent configuration of",
#'     "reported practices and attitudes supported by the CATDES evidence.",
#'     "Keep the group identifier and distinguish observations from hypotheses.",
#'     "Do not infer causes or assign a normative wastefulness score."
#'   ),
#'   isolate.groups = TRUE, generate = FALSE
#' )
#' waste_group <- names(nail_evidence(waste_preview)$groups)[[1L]]
#' nail_evidence(waste_preview, select = waste_group)
#' cat(substr(nail_prompt(waste_preview, select = waste_group,
#'                        print = FALSE), 1, 700), "\n")
#'
#' # 6. Sustainable food systems: declared positions, not observed behaviour.
#' #    ncp = 100 matches the reference C01 MCA/HCPC protocol; changing it
#' #    can change the HCPC partition and therefore does not reproduce C01.
#' data(local_food)
#' set.seed(1)
#' food_mca <- FactoMineR::MCA(
#'   local_food, quali.sup = 46:63, ncp = 100,
#'   level.ventil = 0.05, graph = FALSE
#' )
#' food_hcpc <- FactoMineR::HCPC(food_mca, nb.clust = 3, graph = FALSE)
#' food_data <- food_hcpc$data.clust
#' food_preview <- nail_catdes(
#'   dataset = food_data, num.var = ncol(food_data),
#'   interpretation_mode = "latent",
#'   introduction = paste(
#'     "This survey concerns declared positions about sustainable food",
#'     "systems. Participants evaluated food-system statements and reported",
#'     "agreement with additional statements; the resulting groups describe",
#'     "configurations of responses rather than observed behaviour."
#'   ),
#'   request = paste(
#'     "Describe each constructed group as a configuration of declared",
#'     "positions, using several CATDES findings together when possible.",
#'     "Keep the group identifier, distinguish displayed facts from hypotheses,",
#'     "and do not infer behaviour or causality."
#'   ),
#'   isolate.groups = TRUE, drop.negative = TRUE, generate = FALSE
#' )
#' food_group <- names(nail_evidence(food_preview)$groups)[[1L]]
#' nail_evidence(food_preview, select = food_group)
#' cat(substr(nail_prompt(food_preview, select = food_group,
#'                        print = FALSE), 1, 700), "\n")
#'
#' # 7. Constructed transition groups: keep numeric identifiers in latent mode.
#' data(atomic_habit_clust)
#' atomic_latent <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, interpretation_mode = "latent",
#'   isolate.groups = TRUE,
#'   introduction = paste(
#'     "This survey records perceived ability and perceived restrictiveness",
#'     "for possible changes in everyday practices. The displayed responses",
#'     "describe perceptions about these changes, not verified behaviour or",
#'     "the causes of adoption."
#'   ),
#'   request = paste(
#'     "Describe the configuration of displayed responses for each constructed",
#'     "group, combining related findings where the evidence supports it.",
#'     "Do not call perceived ability observed behaviour or infer causal",
#'     "mechanisms from the group profile."
#'   ),
#'   generate = FALSE
#' )
#' atomic_group <- names(nail_evidence(atomic_latent)$groups)[[1L]]
#' nail_evidence(atomic_latent, select = atomic_group)
#' cat(substr(nail_prompt(atomic_latent, select = atomic_group,
#'                        print = FALSE), 1, 700), "\n")
#'
#' # 8. Selection controls do not alter canonical evidence.
#' atomic_full <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, interpretation_mode = "latent",
#'   isolate.groups = TRUE, generate = FALSE
#' )
#' atomic_reduced <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, interpretation_mode = "latent",
#'   isolate.groups = TRUE, quali.sample = 0.5, quanti.sample = 0.5,
#'   drop.negative = TRUE, generate = FALSE
#' )
#' identical(nail_evidence(atomic_full), nail_evidence(atomic_reduced))
#' !identical(nail_prompt(atomic_full, print = FALSE),
#'            nail_prompt(atomic_reduced, print = FALSE))
#'
#' # 9. Reuse a prepared profile through the public preparation function.
#' atomic_catdes <- FactoMineR::catdes(
#'   atomic_habit_clust[, c(1:20, 51)], num.var = 21, proba = 0.05
#' )
#' atomic_profiles <- nail_catdes_prep(x = atomic_catdes)
#' atomic_from_profiles <- nail_catdes(
#'   x = atomic_profiles, interpretation_mode = "latent",
#'   isolate.groups = FALSE, generate = FALSE
#' )
#' nail_evidence(atomic_from_profiles)
#' cat(substr(nail_prompt(atomic_from_profiles, print = FALSE),
#'           1, 900), "\n")
#'
#' # 10. Customize context, request, and one complete approved block.
#' blocks <- nail_catdes_default_blocks("latent", isolate.groups = TRUE)
#' customized <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, interpretation_mode = "latent",
#'   introduction = "The study concerns perceived feasibility of food and mobility changes.",
#'   request = "Summarize the displayed configuration and label it cautiously.",
#'   prompt_overrides = list(
#'     interpretation = paste(
#'       blocks$interpretation,
#'       "Keep every synthesis traceable to several displayed facts."
#'     )
#'   ),
#'   isolate.groups = TRUE, generate = FALSE
#' )
#' customized_group <- names(nail_evidence(customized)$groups)[[1L]]
#' cat(substr(nail_prompt(customized, select = customized_group,
#'                        print = FALSE), 1, 800), "\n")
#'
#' # 11. Real generation is intentionally kept outside ordinary checks.
#' \dontrun{
#' generated <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, interpretation_mode = "latent",
#'   isolate.groups = TRUE, provider = "ollama", model = "llama3",
#'   generate = TRUE
#' )
#' generated_group <- names(nail_evidence(generated)$groups)[[1L]]
#' nail_evidence(generated, select = generated_group)
#' cat(substr(nail_prompt(generated, select = generated_group,
#'                        print = FALSE), 1, 800), "\n")
#' nail_response(generated, select = generated_group, print = FALSE)
#' }
#'
#' # Optional Gemini generation: one joint Iris request.
#' # This is opt-in and requires a user-managed GEMINI_API_KEY; it is not run
#' # by ordinary package checks. A joint call produces one response containing
#' # the observed species together.
#' \dontrun{
#' iris_gemini <- nail_catdes(
#'   iris, num.var = 5, interpretation_mode = "standard",
#'   isolate.groups = FALSE,
#'   provider = "gemini", model = "gemini-2.5-flash", generate = TRUE
#' )
#' nail_evidence(iris_gemini)
#' nail_prompt(iris_gemini, print = FALSE)
#' nail_response(iris_gemini, print = FALSE)
#' }
#'
#' # 12. Prepare a two-pass CATDES enrichment without contacting an LLM.
#' #     The second prompt cannot be final until the first response exists.
#' data(atomic_habit_clust, package = "NaileR")
#' car_enriched_preview <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, num.textual = 31,
#'   textual.sample = 0.5, textual.seed = 123,
#'   interpretation_mode = "latent",
#'   isolate.groups = FALSE,
#'   generate = FALSE
#' )
#' nail_evidence(car_enriched_preview)
#' nail_prompt(car_enriched_preview, print = FALSE)
#' nail_catdes_enrichment(car_enriched_preview)$second_pass$status
#'
#' \dontrun{
#' car_enriched <- nail_catdes(
#'   atomic_habit_clust, num.var = 51, num.textual = 31,
#'   textual.sample = 0.5, textual.seed = 123,
#'   interpretation_mode = "latent",
#'   isolate.groups = FALSE,
#'   provider = "gemini", model = "gemini-2.5-flash", generate = TRUE
#' )
#' # nail_response() exposes the enriched second-pass response after a
#' # successful enrichment. The first-pass response is in the enrichment
#' # record, alongside the second-pass response.
#' nail_response(car_enriched, print = FALSE) # enriched second-pass response
#' nail_catdes_enrichment(car_enriched)$second_pass$responses
#' }
#'
#' # 13. Two-pass textual enrichment on the public Breton subset.
#' #     The ACM--HCPC profiles are exploratory; comments supplement, but do
#' #     not change, the CATDES evidence. This preview never contacts an LLM.
#' data(bretons, package = "NaileR")
#' breton_assertions <- c(
#'   grep("^assertion_q17_", names(bretons), value = TRUE),
#'   grep("^assertion_q2[1-5]_", names(bretons), value = TRUE)
#' )
#' set.seed(1)
#' breton_mca <- FactoMineR::MCA(bretons[breton_assertions], ncp = 10,
#'                               graph = FALSE)
#' breton_hcpc <- FactoMineR::HCPC(breton_mca, nb.clust = 3, graph = FALSE)
#' stopifnot(identical(rownames(bretons), rownames(breton_hcpc$data.clust)))
#' breton_data <- data.frame(
#'   bretons[breton_assertions],
#'   quality_food_open = as.character(bretons$quality_food_open),
#'   profile = factor(breton_hcpc$data.clust[[ncol(breton_hcpc$data.clust)]]),
#'   check.names = FALSE
#' )
#' intro_breton <- paste(
#'   "This exploratory survey examines declared positions about an ideal food",
#'   "system among respondents living in administrative Brittany.",
#'   "The profiles describe configurations of assertions; comments are not",
#'   "observed behaviour and do not support causal or regional generalisation."
#' )
#' request_breton <- paste(
#'   "Describe the exploratory groups using several CATDES findings and, when",
#'   "available, the selected comments. Keep group identifiers, distinguish",
#'   "facts from hypotheses, and do not infer causes or regional differences."
#' )
#' breton_result <- nail_catdes(
#'   dataset = breton_data, num.var = 49, num.textual = 48,
#'   textual.sample = 0.5, textual.seed = 123,
#'   interpretation_mode = "latent", isolate.groups = FALSE,
#'   drop.negative = FALSE, introduction = intro_breton,
#'   request = request_breton, generate = FALSE
#' )
#' nail_evidence(breton_result)
#' nail_prompt(breton_result, print = FALSE)
#' nail_catdes_enrichment(breton_result)$selected_texts[, c("text_id", "group")]
#'
#' \dontrun{
#' # The second response is created only when generation is requested and
#' # the first generation succeeds; it is not run by package checks.
#' breton_generated <- nail_catdes(
#'   dataset = breton_data, num.var = 49, num.textual = 48,
#'   textual.sample = 0.5, textual.seed = 123,
#'   interpretation_mode = "latent", isolate.groups = FALSE,
#'   drop.negative = FALSE, introduction = intro_breton,
#'   request = request_breton, provider = "gemini",
#'   model = "gemini-2.5-flash", max_output_tokens = 32768L,
#'   max_tries = 1L, timeout = 120, generate = TRUE
#' )
#' audit <- nail_catdes_enrichment(breton_generated)
#' nail_response(breton_generated, print = FALSE)
#' audit$first_pass$responses
#' audit$second_pass$responses
#' }
nail_catdes <- function(dataset = NULL,
                        num.var = NULL,
                        x = NULL,
                        num.textual = NULL,
                        introduction = NULL,
                        request = NULL,
                        conclusion = NULL,
                        interpretation_mode = c("standard", "latent"),
                        isolate.groups = FALSE,
                        proba = 0.05,
                        row.w = NULL,
                        quali.sample = 1,
                        quanti.sample = 1,
                        drop.negative = FALSE,
                        textual.sample = 1,
                        textual.seed = NULL,
                        prompt_overrides = NULL,
                        provider = c("ollama", "gemini"),
                        model = "llama3",
                        generate = FALSE,
                        ...) {
  dots_call <- match.call(expand.dots = FALSE)[["..."]]
  if (!is.null(dots_call) && "prompt_style" %in% names(dots_call)) {
    stop(
      "`prompt_style` was removed from `nail_catdes()`. Use `request` or `prompt_overrides` to customize the prompt.",
      call. = FALSE
    )
  }
  model_missing <- missing(model)
  interpretation_mode <- match.arg(interpretation_mode)
  provider <- match.arg(provider)
  model <- .resolve_llm_model(model, provider, model_missing)
  llm_api_options <- list(...)
  .validate_llm_api_options(llm_api_options, provider)
  conclusion <- .validate_catdes_conclusion(conclusion)
  prompt_overrides <- .validate_catdes_prompt_overrides(prompt_overrides)
  if (!is.null(conclusion) && "output" %in% names(prompt_overrides)) {
    stop(
      "`conclusion` and `prompt_overrides$output` cannot both be supplied; choose one.",
      call. = FALSE
    )
  }
  prompt_overrides_for_prompt <- prompt_overrides
  if (!is.null(conclusion)) {
    prompt_overrides_for_prompt <- c(
      prompt_overrides,
      list(output = conclusion)
    )
  }

  textual_spec <- .validate_catdes_textual_arguments(
    dataset = dataset,
    x = x,
    num.var = num.var,
    num.textual = num.textual,
    textual.sample = textual.sample,
    textual.seed = textual.seed
  )
  statistical_input <- .prepare_catdes_statistical_dataset(
    dataset = dataset,
    num.var = if (is.null(textual_spec)) num.var else textual_spec$num.var,
    num.textual = if (is.null(textual_spec)) NULL else textual_spec$num.textual
  )

  validate_catdes_inputs(
    dataset = statistical_input$dataset,
    num.var = statistical_input$num.var,
    x = x,
    isolate.groups = isolate.groups,
    quali.sample = quali.sample,
    quanti.sample = quanti.sample,
    drop.negative = drop.negative,
    proba = proba,
    generate = generate,
    interpretation_mode = interpretation_mode
  )

  normalized <- .normalize_nail_catdes_input(
    x = x,
    dataset = statistical_input$dataset,
    num.var = statistical_input$num.var,
    proba = proba,
    row.w = row.w
  )
  profiles <- normalized$statistical_profiles

  interpretation_evidence <- .build_interpretation_evidence_nail_catdes(
    statistical_profiles = profiles,
    quali_sample = quali.sample,
    quanti_sample = quanti.sample,
    drop_negative = drop.negative
  )

  semantic_facing_evidence <- .build_semantic_facing_evidence_nail_catdes(
    statistical_profiles = profiles,
    interpretation_evidence = interpretation_evidence
  )

  if (is.null(introduction)) {
    introduction <- if (interpretation_mode == "standard") {
      "For this study, observations were described according to an explicit categorical variable."
    } else {
      "The displayed groups are interpreted from their statistical profiles; their provenance is defined by the supplied data and analysis."
    }
  }

  if (is.null(request)) {
    request <- build_request_catdes(
      interpretation_mode = interpretation_mode,
      isolate_groups = isolate.groups
    )
  }

  local_prompts <- .build_local_semantic_prompts_nail_catdes(
    semantic_facing_evidence = semantic_facing_evidence,
    introduction = introduction,
    request = request,
    interpretation_mode = interpretation_mode,
    target_label = normalized$target_label,
    prompt_overrides = prompt_overrides_for_prompt
  )
  local_prompt_blocks <- attr(local_prompts, "catdes_prompt_blocks", exact = TRUE)

  if (isTRUE(isolate.groups)) {
    prompt_blocks <- local_prompt_blocks
    actual_prompt <- NULL
  } else {
    prompt_blocks <- .build_catdes_prompt_blocks_nail_catdes(
      semantic_facing_evidence = semantic_facing_evidence,
      introduction = introduction,
      request = request,
      interpretation_mode = interpretation_mode,
      target_label = normalized$target_label,
      isolate_groups = FALSE,
      prompt_overrides = prompt_overrides_for_prompt
    )
    actual_prompt <- .render_catdes_prompt_blocks_nail_catdes(
      blocks = prompt_blocks$portfolio
    )
  }

  n_ready_groups <- interpretation_evidence$metadata$n_ready_groups
  n_selected <- interpretation_evidence$metadata$n_selected_evidence
  generation_architecture <- if (isTRUE(isolate.groups)) "local" else "joint"
  llm_calls <- if (!isTRUE(generate)) {
    0L
  } else if (isTRUE(isolate.groups)) {
    as.integer(n_ready_groups)
  } else if (n_selected > 0L) {
    1L
  } else {
    0L
  }

  catdes_settings <- list(
    source_type = normalized$source_type,
    preparation_performed = normalized$preparation_performed,
    nail_catdes_prep_calls = normalized$metadata$nail_catdes_prep_calls,
    direct_catdes_calls_in_nail_catdes = 0L,
    proba = profiles$settings$proba,
    requested_proba = proba,
    proba_reapplied_to_prepared_profiles = FALSE,
    interpretation_mode = interpretation_mode,
    isolate_groups = isolate.groups,
    quali_sample = quali.sample,
    quanti_sample = quanti.sample,
    drop_negative = drop.negative,
    generate = generate,
    provider = provider,
    model = model,
    llm_calls = llm_calls,
    target_label = normalized$target_label,
    preparation_input = normalized$metadata$preparation_input,
    statistical_profiles_canonicalized = isTRUE(
      normalized$metadata$statistical_profiles_canonicalized
    ),
    semantic_representation = "hybrid_plain",
    generation_architecture = generation_architecture,
    prompt_scope = generation_architecture,
    local_prompts_for_audit_only = !isTRUE(isolate.groups),
    global_synthesis_performed = FALSE,
    n_selected_evidence = as.integer(n_selected),
    n_displayed_evidence = as.integer(
      semantic_facing_evidence$metadata$n_displayed_evidence
    ),
    n_added_binary_contrast = as.integer(
      semantic_facing_evidence$metadata$n_added_binary_contrast
    )
  )

  if (!is.null(textual_spec)) {
    catdes_settings$textual_enrichment <- TRUE
    catdes_settings$num_textual <- as.integer(textual_spec$num.textual)
    catdes_settings$textual_sample <- textual_spec$textual.sample
    catdes_settings$textual_seed <- textual_spec$textual.seed
    catdes_settings$first_pass_llm_calls <- as.integer(llm_calls)
    catdes_settings$second_pass_llm_calls <- 0L
  }

  semantic_profiles <- .build_semantic_profiles_nail_catdes(
    local_results = NULL,
    local_prompts = local_prompts,
    semantic_facing_evidence = semantic_facing_evidence,
    interpretation_mode = interpretation_mode,
    target_label = normalized$target_label,
    generated = FALSE,
    architecture = generation_architecture
  )

  active_prompts <- if (isTRUE(isolate.groups)) {
    local_prompts
  } else {
    stats::setNames(list(actual_prompt), "portfolio")
  }

  textual_prepared <- if (is.null(textual_spec)) {
    NULL
  } else {
    .prepare_catdes_textual_enrichment(
      dataset = dataset,
      num.var = textual_spec$num.var,
      num.textual = textual_spec$num.textual,
      textual.sample = textual_spec$textual.sample,
      textual.seed = textual_spec$textual.seed
    )
  }

  llm_io <- .new_nail_llm_io(
    stage = "interpretation",
    prompts = active_prompts,
    responses = NULL,
    metadata = list(
      analysis = "nail_catdes",
      scope = generation_architecture,
      architecture = generation_architecture,
      provider = provider,
      model = model,
      interpretation_mode = interpretation_mode,
      local_prompts_for_audit_only = !isTRUE(isolate.groups)
    )
  )

  if (!isTRUE(generate)) {
    result <- if (isTRUE(isolate.groups)) {
      local_prompts
    } else {
      actual_prompt
    }

    enrichment <- if (is.null(textual_prepared)) {
      NULL
    } else {
      first_responses <- if (isTRUE(isolate.groups)) {
        stats::setNames(
          vector("list", length(active_prompts)),
          names(active_prompts)
        )
      } else {
        list(portfolio = NULL)
      }
      .new_catdes_textual_enrichment(
        textual_evidence = textual_prepared$textual_evidence,
        interpretation_input = textual_prepared$interpretation_input,
        selected_texts = textual_prepared$selected_texts,
        semantic_facing_evidence = semantic_facing_evidence,
        interpretation_evidence = interpretation_evidence,
        num.textual = textual_spec$num.textual,
        first_prompts = active_prompts,
        first_responses = first_responses,
        isolate.groups = isolate.groups,
        textual.sample = textual_spec$textual.sample,
        textual.seed = textual_spec$textual.seed,
        generate = FALSE
      )
    }

    return(.attach_nail_catdes_artifacts(
      result,
      normalized,
      interpretation_evidence,
      semantic_facing_evidence,
      local_prompts,
      prompt_blocks,
      semantic_profiles,
      catdes_settings,
      llm_io,
      catdes_textual_enrichment = enrichment
    ))
  }

  call_llm <- function(prompt) {
    response <- .call_llm_base(
      provider = provider,
      model = model,
      prompt = prompt,
      output = "df",
      llm_api_options = llm_api_options
    )
    response$prompt <- prompt
    response
  }

  if (isTRUE(isolate.groups)) {
    local_results <- stats::setNames(
      vector("list", length(local_prompts)),
      names(local_prompts)
    )

    for (group_name in names(local_prompts)) {
      group_evidence <- interpretation_evidence$groups[[group_name]]
      local_results[[group_name]] <- if (identical(group_evidence$status, "ready")) {
        call_llm(local_prompts[[group_name]])
      } else {
        .catdes_no_results_data_frame(
          model = model,
          prompt = local_prompts[[group_name]],
          response = paste0(
            "No selected statistical evidence found for group '",
            group_name,
            "'."
          )
        )
      }
    }

    semantic_profiles <- .build_semantic_profiles_nail_catdes(
      local_results = local_results,
      local_prompts = local_prompts,
      semantic_facing_evidence = semantic_facing_evidence,
      interpretation_mode = interpretation_mode,
      target_label = normalized$target_label,
      generated = TRUE,
      architecture = "local"
    )
    llm_io <- .new_nail_llm_io(
      stage = "interpretation",
      prompts = local_prompts,
      responses = .catdes_llm_responses(
        local_results,
        interpretation_evidence
      ),
      metadata = list(
        analysis = "nail_catdes",
        scope = "local",
        architecture = "local",
        provider = provider,
        model = model,
        interpretation_mode = interpretation_mode,
        local_prompts_for_audit_only = FALSE
      )
    )
    result <- local_results
  } else {
    result <- if (n_selected == 0L) {
      message("Execution halted: No selected statistical evidence. Nothing to generate.")
      .catdes_no_results_data_frame(
        model = model,
        prompt = actual_prompt,
        response = "No selected statistical evidence found."
      )
    } else {
      call_llm(actual_prompt)
    }

    semantic_profiles <- .build_semantic_profiles_nail_catdes(
      local_results = NULL,
      local_prompts = local_prompts,
      semantic_facing_evidence = semantic_facing_evidence,
      interpretation_mode = interpretation_mode,
      target_label = normalized$target_label,
      generated = TRUE,
      architecture = "joint"
    )
    joint_response <- if (n_selected > 0L) {
      .catdes_backend_response_text(result)
    } else {
      NULL
    }
    llm_io <- .new_nail_llm_io(
      stage = "interpretation",
      prompts = stats::setNames(list(actual_prompt), "portfolio"),
      responses = if (is.null(joint_response)) {
        NULL
      } else {
        stats::setNames(list(joint_response), "portfolio")
      },
      metadata = list(
        analysis = "nail_catdes",
        scope = "joint",
        architecture = "joint",
        provider = provider,
        model = model,
        interpretation_mode = interpretation_mode,
        local_prompts_for_audit_only = TRUE
      )
    )
  }

  enrichment <- if (is.null(textual_prepared)) {
    NULL
  } else {
    first_responses <- .catdes_textual_first_responses(
      local_results = if (isTRUE(isolate.groups)) local_results else NULL,
      result = result,
      interpretation_evidence = interpretation_evidence,
      isolate.groups = isolate.groups,
      n_selected = n_selected
    )
    enrichment <- .run_catdes_textual_enrichment(
      prepared = textual_prepared,
      semantic_facing_evidence = semantic_facing_evidence,
      interpretation_evidence = interpretation_evidence,
      num.textual = textual_spec$num.textual,
      first_prompts = active_prompts,
      first_responses = first_responses,
      introduction = introduction,
      isolate.groups = isolate.groups,
      textual.sample = textual_spec$textual.sample,
      textual.seed = textual_spec$textual.seed,
      provider = provider,
      model = model,
      llm_api_options = llm_api_options
    )
  }

  if (!is.null(enrichment)) {
    second_status <- enrichment$second_pass$status
    n_second_calls <- sum(second_status %in% c("generated", "generation_failed"))
    catdes_settings$textual_enrichment <- TRUE
    catdes_settings$num_textual <- as.integer(textual_spec$num.textual)
    catdes_settings$textual_sample <- textual_spec$textual.sample
    catdes_settings$textual_seed <- textual_spec$textual.seed
    catdes_settings$first_pass_llm_calls <- as.integer(llm_calls)
    catdes_settings$second_pass_llm_calls <- as.integer(n_second_calls)
    catdes_settings$llm_calls <- as.integer(llm_calls + n_second_calls)
  }

  .attach_nail_catdes_artifacts(
    result,
    normalized,
    interpretation_evidence,
    semantic_facing_evidence,
    local_prompts,
    prompt_blocks,
    semantic_profiles,
    catdes_settings,
    llm_io,
    catdes_textual_enrichment = enrichment
  )
}
