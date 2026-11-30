# ---------------------------------------------------------------------------
# Canonical textual evidence and semantic profiles
# ---------------------------------------------------------------------------

.build_textual_evidence <- function(dataset, num.var, num.text) {
  group_name <- names(dataset)[[num.var]]
  text_name <- names(dataset)[[num.text]]

  group_raw <- dataset[[num.var]]
  group_factor <- if (is.factor(group_raw)) {
    droplevels(group_raw)
  } else {
    factor(group_raw)
  }

  text_raw <- as.character(dataset[[num.text]])
  text_raw[is.na(text_raw)] <- ""
  text_raw <- trimws(text_raw)

  valid_group <- !is.na(group_factor)
  valid_text <- nzchar(text_raw)
  source_row <- seq_len(nrow(dataset))
  registry_rows <- valid_group & valid_text

  text_registry <- data.frame(
    text_id = sprintf("TXT%06d", source_row[registry_rows]),
    group = as.character(group_factor[registry_rows]),
    source_row = as.integer(source_row[registry_rows]),
    text = text_raw[registry_rows],
    stringsAsFactors = FALSE
  )

  group_names <- levels(group_factor)
  group_names <- group_names[
    vapply(
      group_names,
      function(g) any(valid_group & as.character(group_factor) == g),
      logical(1)
    )
  ]

  groups <- stats::setNames(vector("list", length(group_names)), group_names)

  for (g in group_names) {
    in_group <- valid_group & as.character(group_factor) == g
    reg_g <- text_registry[text_registry$group == g, , drop = FALSE]
    lengths <- nchar(reg_g$text)
    n_group_rows <- sum(in_group)
    n_texts <- nrow(reg_g)

    groups[[g]] <- list(
      group = g,
      text_ids = reg_g$text_id,
      metrics = list(
        n_group_rows = as.integer(n_group_rows),
        n_texts = as.integer(n_texts),
        response_rate = if (n_group_rows > 0L) {
          as.numeric(n_texts / n_group_rows)
        } else {
          NA_real_
        },
        n_unique_texts = as.integer(length(unique(reg_g$text))),
        total_chars = as.integer(sum(lengths)),
        median_chars = if (length(lengths) > 0L) {
          as.numeric(stats::median(lengths))
        } else {
          NA_real_
        }
      )
    )
  }

  out <- list(
    text_registry = text_registry,
    groups = groups,
    settings = list(
      grouping_variable = group_name,
      text_variable = text_name
    ),
    metadata = list(
      schema = "NaileR::textual_evidence",
      schema_version = "0.1.0",
      n_rows = as.integer(nrow(dataset)),
      n_groups = as.integer(length(groups)),
      n_texts = as.integer(nrow(text_registry))
    )
  )

  class(out) <- c("nail_textual_evidence", "list")
  out
}


.build_textual_compatibility_summary <- function(textual_evidence) {
  groups <- lapply(textual_evidence$groups, function(group) {
    ids <- group$text_ids
    registry <- textual_evidence$text_registry
    rows <- match(ids, registry$text_id)
    lengths <- nchar(registry$text[rows])
    n_texts <- length(ids)
    median_length <- if (length(lengths) > 0L) {
      stats::median(lengths)
    } else {
      NA_real_
    }

    list(
      n_texts = n_texts,
      median_length = median_length,
      max_length = if (length(lengths) > 0L) max(lengths) else NA_real_,
      min_length = if (length(lengths) > 0L) min(lengths) else NA_real_,
      evidence_strength = .textual_strength_label(
        n_texts = n_texts,
        median_length = median_length
      )
    )
  })

  names(groups) <- names(textual_evidence$groups)
  groups
}


.build_textual_interpretation_input <- function(textual_evidence,
                                                sample.pct = 1,
                                                seed = NULL) {
  group_names <- names(textual_evidence$groups)
  registry <- textual_evidence$text_registry

  groups <- .with_preserved_seed(seed, {
    out <- stats::setNames(vector("list", length(group_names)), group_names)

    for (g in group_names) {
      available_ids <- textual_evidence$groups[[g]]$text_ids
      n_available <- length(available_ids)

      selected_ids <- if (n_available == 0L) {
        character(0)
      } else if (sample.pct >= 1) {
        available_ids
      } else {
        n_selected <- max(1L, as.integer(round(n_available * sample.pct)))
        sample(available_ids, size = n_selected, replace = FALSE)
      }

      selected_texts <- if (length(selected_ids) == 0L) {
        registry[FALSE, , drop = FALSE]
      } else {
        registry[
          match(selected_ids, registry$text_id),
          ,
          drop = FALSE
        ]
      }

      n_shown <- length(selected_ids)

      out[[g]] <- list(
        group = g,
        status = if (n_available == 0L) "no_texts" else "ready",
        selected_text_ids = selected_ids,
        selected_texts = selected_texts,
        metrics = list(
          n_available_texts = as.integer(n_available),
          n_shown_texts = as.integer(n_shown),
          interpretation_coverage = if (n_available > 0L) {
            as.numeric(n_shown / n_available)
          } else {
            NA_real_
          }
        )
      )
    }

    out
  })

  out <- list(
    groups = groups,
    settings = list(
      sample_pct = sample.pct,
      seed = seed
    ),
    metadata = list(
      schema = "NaileR::textual_interpretation_input",
      schema_version = "0.1.0",
      n_groups = as.integer(length(groups)),
      n_ready_groups = as.integer(sum(vapply(
        groups,
        function(group) identical(group$status, "ready"),
        logical(1)
      )))
    )
  )

  class(out) <- c("nail_textual_interpretation_input", "list")
  out
}


.textual_default_introduction <- function() {
  paste(
    "For this study, observations are grouped by a categorical variable",
    "and each observation may contain an open-ended textual response.",
    "The grouping variable is supplied independently of this textual interpretation."
  )
}


.textual_default_request <- function(prompt_style = c("detailed", "compact")) {
  prompt_style <- match.arg(prompt_style)

  if (identical(prompt_style, "compact")) {
    return(paste(
      "Ground your characterization in the texts shown for this group and make its support traceable to recurring themes or texts.",
      "Identify the main recurring themes, assess whether a common interpretive",
      "frame is present, and report meaningful internal diversity or tensions.",
      "When several texts or themes support the same pattern, you may offer a higher-level contextual interpretation and label it as an interpretation rather than a literal statement by respondents."
    ))
  }

  paste(
    "Ground your characterization in the texts shown for this group and make its support traceable to recurring themes or texts.",
    "Identify the core textual profile and the dominant recurring themes.",
    "Assess whether a common interpretive frame structures the responses.",
    "Distinguish a shared frame with variations from the coexistence of several",
    "different frames, and report meaningful internal diversity or tensions.",
    "When several texts or themes support the same pattern, you may offer a higher-level contextual interpretation and label it as an interpretation rather than a literal statement by respondents.",
    "Do not infer hidden motives, personality traits, moral qualities,",
    "or attitudes that are not expressed in the corpus."
  )
}


.textual_canonical_conclusion <- function(isolate.groups = TRUE,
                                          n_groups = NULL) {
  if (!isTRUE(isolate.groups)) {
    if (identical(as.integer(n_groups), 1L)) {
      return(paste(
        "# Required output",
        "",
        "Your answer must contain exactly these fields and nothing else:",
        "",
        "Comparative textual synthesis:",
        "[One concise statement describing the textual configuration within the single displayed group.]",
        "",
        "Common themes:",
        "[1 to 5 recurring themes within the group, separated by semicolons. If unclear, write: unclear.]",
        "",
        "Group differences:",
        "[Write: not applicable: one group only. Do not invent intergroup differences.]",
        "",
        "Internal tensions and limits:",
        "[Describe internal diversity, tensions, weak documentation, or limits of the selected corpus.]",
        "",
        "Referenced text IDs:",
        "[Supplied text IDs separated by semicolons. Use only IDs shown in the data.]",
        sep = "\n"
      ))
    }

    return(paste(
      "# Required output",
      "",
      "Your answer must contain exactly these fields and nothing else:",
      "",
      "Comparative textual synthesis:",
      "[One concise statement describing the overall configuration across groups.]",
      "",
      "Common themes:",
      "[1 to 5 short themes shared across several groups, separated by semicolons. If unclear, write: unclear.]",
      "",
      "Group differences:",
      "[Describe the most informative contrasts between groups, preserving their exact identifiers.]",
      "",
      "Internal tensions and limits:",
      "[Describe tensions, heterogeneity, weak documentation, or limits of the selected corpus.]",
      "",
      "Referenced text IDs:",
      "[Supplied text IDs separated by semicolons. Use only IDs shown in the data.]",
      sep = "\n"
    ))
  }

  paste(
    "# Required output",
    "",
    "Your answer must contain exactly these fields and nothing else:",
    "",
    "Core textual profile:",
    "[One concise statement describing what mainly characterizes the discourse.]",
    "",
    "Dominant themes:",
    "[1 to 5 short themes separated by semicolons.]",
    "",
    "Within-group coherence:",
    "[Describe the common patterns, internal diversity and possible tensions within the group. Do not force a single interpretation.]",
    "",
    "Internal diversity:",
    "[One concise statement describing meaningful variations, tensions, minority positions, or the absence of clear internal diversity.]",
    "",
    "Representative text IDs:",
    "[1 to 3 supplied text IDs separated by semicolons.]",
    "",
    "Tension text IDs:",
    "[0 to 3 supplied text IDs separated by semicolons, or none.]",
    sep = "\n"
  )
}


.textual_joint_default_request <- function(
    prompt_style = c("detailed", "compact"),
    n_groups = NULL) {
  prompt_style <- match.arg(prompt_style)

  if (identical(as.integer(n_groups), 1L)) {
    if (identical(prompt_style, "compact")) {
      return(paste(
        "Using only the raw texts shown for this group, describe its textual configuration and the most informative recurring themes.",
        "Preserve the group identifier, distinguish observations from interpretations, and mention important internal tensions or limits.",
        sep = "\n"
      ))
    }

    return(paste(
      "Using only the raw texts shown for this group, produce an interpretation of its textual configuration.",
      "Identify recurring themes, internal diversity, tensions, and limits of the selected corpus.",
      "Preserve the group identifier and distinguish what respondents literally express from higher-level interpretations.",
      "Do not infer hidden motives, personality traits, moral qualities, or causal effects.",
      sep = "\n"
    ))
  }

  if (identical(prompt_style, "compact")) {
    return(paste(
      "Using only the raw texts shown for all groups, describe the common themes and the most informative differences between the groups.",
      "Preserve each group identifier, distinguish observations from interpretations, and mention important tensions or limits.",
      sep = "\n"
    ))
  }

  paste(
    "Using only the raw texts shown for all groups, produce a comparative interpretation.",
    "Identify themes shared across groups and the most informative differences between their textual configurations.",
    "Preserve each group identifier and distinguish what respondents literally express from higher-level interpretations.",
    "Report tensions, heterogeneity, weak documentation, and limits of the selected corpus when relevant.",
    "Do not infer hidden motives, personality traits, moral qualities, or causal effects.",
    sep = "\n"
  )
}


.validate_textual_default_blocks <- function(default_blocks) {
  allowed <- c("reading", "interpretation", "local_task")

  if (!is.character(default_blocks) || anyNA(default_blocks)) {
    stop(
      "`default_blocks` must be a character vector without NA values.",
      call. = FALSE
    )
  }

  unknown <- setdiff(default_blocks, allowed)
  if (length(unknown) > 0L) {
    stop(
      paste0(
        "Unknown TEXTUAL default block(s): ",
        paste(sprintf('"%s"', unknown), collapse = ", "),
        ". Allowed blocks are: ",
        paste(allowed, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(default_blocks)) {
    stop(
      "`default_blocks` must not contain duplicate block names.",
      call. = FALSE
    )
  }

  default_blocks
}

.validate_textual_prompt_overrides <- function(prompt_overrides,
                                               default_blocks) {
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
  if (is.null(block_names) ||
      length(block_names) != length(prompt_overrides) ||
      anyNA(block_names) ||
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

  replaceable <- c("reading", "interpretation")
  protected <- c(
    "context", "question", "local_task", "joint_task", "evidence", "output"
  )
  unknown <- setdiff(block_names, c(replaceable, protected))
  if (length(unknown) > 0L) {
    stop(
      paste0(
        "Unknown `prompt_overrides` block(s): ",
        paste(sprintf('"%s"', unknown), collapse = ", "),
        ". Allowed replaceable blocks are: ",
        paste(replaceable, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  protected_requested <- intersect(block_names, protected)
  if (length(protected_requested) > 0L) {
    stop(
      paste0(
        "Protected TEXTUAL prompt block(s) cannot be overridden: ",
        paste(sprintf('"%s"', protected_requested), collapse = ", "),
        ". Use `introduction`, `request`, or `conclusion` for the corresponding public blocks."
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
        paste(sprintf('"%s"', block_names[invalid]), collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  disabled <- setdiff(block_names, default_blocks)
  if (length(disabled) > 0L) {
    stop(
      paste0(
        "Cannot override disabled TEXTUAL prompt block(s): ",
        paste(sprintf('"%s"', disabled), collapse = ", "),
        ". Include the block in `default_blocks` first."
      ),
      call. = FALSE
    )
  }

  prompt_overrides
}


.build_textual_guide_blocks <- function(
    prompt_style = c("detailed", "compact"),
    text_role = c("responses", "comments", "verbatims")) {
  prompt_style <- match.arg(prompt_style)
  text_role <- match.arg(text_role)
  unit <- .text_unit_word(text_role, plural = TRUE)

  core <- c(
    paste0("The evidence below consists of raw ", unit, "."),
    "Each displayed text has a mechanically assigned ID that refers to an exact observation.",
    "Do not assume that a statistical or observed group necessarily has a homogeneous discourse.",
    "Base the interpretation on recurring patterns across several texts.",
    "A shared discourse may consist of a common interpretive frame even when positions vary within that frame.",
    "When several texts or themes support the same pattern, you may offer a higher-level contextual interpretation.",
    "Distinguish that interpretation from what respondents literally expressed, and do not present it as a direct quotation or empirical fact stated by them.",
    "Do not treat the absence of a theme as evidence that the group rejects or ignores it.",
    "Do not infer hidden motives, personality traits, or moral qualities.",
    "Representative and tension texts must be referenced only by supplied text IDs."
  )

  if (identical(prompt_style, "compact")) {
    reading <- core[c(1, 2, 3, 8)]
    interpretation <- core[4]
  } else {
    reading <- core[c(1, 2, 3, 8, 10)]
    interpretation <- core[c(4, 5, 6, 7, 9)]
  }

  list(
    reading = paste(reading, collapse = "\n"),
    interpretation = paste(interpretation, collapse = "\n")
  )
}

#' Inspect default TEXTUAL prompt instructions
#'
#' Return the exact default `reading` and `interpretation` instructions used by
#' [nail_textual()]. The function uses the same internal constructor as the
#' TEXTUAL prompt builders and does not build a complete prompt or call an LLM.
#'
#' @param prompt_style Either `"detailed"` (default) or `"compact"`.
#' @param text_role Either `"responses"` (default), `"comments"`, or
#'   `"verbatims"`.
#' @return A named list containing the default `reading` and `interpretation`
#'   instruction blocks.
#' @examples
#' textual_defaults <- nail_textual_default_blocks(
#'   prompt_style = "compact",
#'   text_role = "comments"
#' )
#' names(textual_defaults)
#' cat(substr(textual_defaults$reading, 1, 300), "\n")
#' @export
nail_textual_default_blocks <- function(
    prompt_style = c("detailed", "compact"),
    text_role = c("responses", "comments", "verbatims")) {
  prompt_style <- match.arg(prompt_style)
  text_role <- match.arg(text_role)

  .build_textual_guide_blocks(
    prompt_style = prompt_style,
    text_role = text_role
  )
}


.textual_semantic_guide <- function(prompt_style = c("detailed", "compact"),
                                    text_role = c("responses", "comments", "verbatims")) {
  blocks <- .build_textual_guide_blocks(
    prompt_style = prompt_style,
    text_role = text_role
  )

  paste(
    blocks$reading,
    blocks$interpretation,
    sep = "\n"
  )
}


.textual_group_data_block <- function(textual_evidence,
                                      interpretation_input,
                                      group_name,
                                      text_role = c("responses", "comments", "verbatims")) {
  text_role <- match.arg(text_role)
  input_group <- interpretation_input$groups[[group_name]]
  im <- input_group$metrics

  corpus_info <- paste0(
    "Number of ",
    .text_unit_word(text_role, plural = TRUE),
    " provided: ",
    im$n_shown_texts,
    "."
  )

  text_lines <- if (nrow(input_group$selected_texts) == 0L) {
    "*No non-empty texts are available for this group.*"
  } else {
    paste0(
      "[",
      input_group$selected_texts$text_id,
      "] ",
      input_group$selected_texts$text,
      collapse = "\n\n"
    )
  }

  paste0(
    "## Group \"", group_name, "\"\n\n",
    "### Corpus information\n\n",
    corpus_info,
    "\n\n### Texts\n\n",
    text_lines
  )
}


.textual_joint_data_block <- function(textual_evidence,
                                      interpretation_input,
                                      text_role = c("responses", "comments", "verbatims")) {
  text_role <- match.arg(text_role)
  group_names <- names(textual_evidence$groups)
  blocks <- vapply(
    group_names,
    function(group_name) {
      .textual_group_data_block(
        textual_evidence = textual_evidence,
        interpretation_input = interpretation_input,
        group_name = group_name,
        text_role = text_role
      )
    },
    character(1)
  )

  paste(
    "## Groups and selected textual evidence",
    paste(blocks, collapse = "\n\n---\n\n"),
    sep = "\n\n"
  )
}


.render_textual_prompt_blocks <- function(blocks) {
  sections <- list(
    c("# Introduction", blocks$context),
    if (!is.null(blocks$reading)) {
      c("## How to Read the Textual Evidence", blocks$reading)
    },
    c("# Overall Analytical Request", blocks$question),
    if (!is.null(blocks$interpretation)) {
      c("## Interpretation Rules", blocks$interpretation)
    },
    if (!is.null(blocks$local_task)) {
      c("# Local Task", blocks$local_task)
    },
    if (!is.null(blocks$joint_task)) {
      c("# Comparative Task", blocks$joint_task)
    },
    c("# Data", blocks$evidence),
    blocks$output
  )

  sections <- Filter(
    function(section) !is.null(section) && length(section) > 0L,
    sections
  )

  normalize_blank_lines(
    paste(
      vapply(
        sections,
        function(section) paste(section, collapse = "\n\n"),
        character(1)
      ),
      collapse = "\n\n---\n\n"
    )
  )
}


.build_joint_textual_prompt_bundle <- function(
    textual_evidence,
    interpretation_input,
    introduction,
    request,
    conclusion,
    prompt_style,
    text_role,
    default_blocks,
    prompt_overrides = NULL,
    n_groups = NULL) {
  default_blocks <- .validate_textual_default_blocks(default_blocks)
  guide_blocks <- .build_textual_guide_blocks(
    prompt_style = prompt_style,
    text_role = text_role
  )
  if (!is.null(prompt_overrides)) {
    guide_blocks[names(prompt_overrides)] <- prompt_overrides
  }

  group_names <- names(textual_evidence$groups)
  shown_ids <- unique(unlist(
    lapply(
      interpretation_input$groups,
      function(group) group$selected_text_ids
    ),
    use.names = FALSE
  ))

  joint_task <- if (identical(as.integer(n_groups), 1L)) {
    paste(
      "Interpret the single displayed group from the selected texts shown below.",
      paste0("The group included in this pass is: \"", group_names[[1L]], "\"."),
      "Preserve its identifier and do not claim intergroup differences or compare it with absent groups.",
      "Identify recurring themes, internal contrasts, tensions, and limits in the textual configuration.",
      "Every referenced text ID must belong to the selected texts shown below.",
      sep = "\n"
    )
  } else {
    paste(
      "Interpret all groups jointly from the selected texts shown below.",
      paste0("The groups included in this comparative pass are: ",
             paste(sprintf('"%s"', group_names), collapse = ", "), "."),
      "Compare only groups whose texts are displayed, preserve their identifiers, and do not turn this response into separate local profiles.",
      "Identify common themes, contrasts, tensions, and meaningful differences in the textual configurations.",
      "Every referenced text ID must belong to the selected texts shown below.",
      sep = "\n"
    )
  }

  blocks <- list(
    context = introduction,
    reading = if ("reading" %in% default_blocks) guide_blocks$reading else NULL,
    question = request,
    interpretation = if ("interpretation" %in% default_blocks) {
      guide_blocks$interpretation
    } else {
      NULL
    },
    joint_task = if ("local_task" %in% default_blocks) joint_task else NULL,
    evidence = .textual_joint_data_block(
      textual_evidence = textual_evidence,
      interpretation_input = interpretation_input,
      text_role = text_role
    ),
    output = conclusion
  )

  list(
    blocks = blocks,
    prompt = .render_textual_prompt_blocks(blocks),
    selected_text_ids = shown_ids
  )
}


.build_textual_prompt_bundle <- function(
    textual_evidence,
    interpretation_input,
    group_name,
    introduction,
    request,
    conclusion,
    prompt_style,
    text_role,
    default_blocks,
    prompt_overrides = NULL) {
  default_blocks <- .validate_textual_default_blocks(default_blocks)
  guide_blocks <- .build_textual_guide_blocks(
    prompt_style = prompt_style,
    text_role = text_role
  )
  if (!is.null(prompt_overrides)) {
    guide_blocks[names(prompt_overrides)] <- prompt_overrides
  }

  local_task <- if (identical(
    interpretation_input$groups[[group_name]]$status,
    "ready"
  )) {
    paste(
      "Interpret only the group shown below.",
      "Do not compare it with groups whose texts are not shown.",
      "Address the overall analytical request while respecting the evidence rules."
    )
  } else {
    paste(
      "This group has no non-empty textual response.",
      "Do not invent a textual profile for it."
    )
  }

  blocks <- list(
    context = introduction,
    reading = if ("reading" %in% default_blocks) {
      guide_blocks$reading
    } else {
      NULL
    },
    question = request,
    interpretation = if ("interpretation" %in% default_blocks) {
      guide_blocks$interpretation
    } else {
      NULL
    },
    local_task = if ("local_task" %in% default_blocks) {
      local_task
    } else {
      NULL
    },
    evidence = .textual_group_data_block(
      textual_evidence = textual_evidence,
      interpretation_input = interpretation_input,
      group_name = group_name,
      text_role = text_role
    ),
    output = conclusion
  )

  list(
    blocks = blocks,
    prompt = .render_textual_prompt_blocks(blocks)
  )
}


.build_local_textual_prompt_bundles <- function(textual_evidence,
                                                interpretation_input,
                                                introduction,
                                                request,
                                                conclusion,
                                                prompt_style,
                                                text_role,
                                                default_blocks,
                                                prompt_overrides = NULL) {
  group_names <- names(textual_evidence$groups)
  bundles <- stats::setNames(vector("list", length(group_names)), group_names)

  for (g in group_names) {
    bundles[[g]] <- .build_textual_prompt_bundle(
      textual_evidence = textual_evidence,
      interpretation_input = interpretation_input,
      group_name = g,
      introduction = introduction,
      request = request,
      conclusion = conclusion,
      prompt_style = prompt_style,
      text_role = text_role,
      default_blocks = default_blocks,
      prompt_overrides = prompt_overrides
    )
  }

  bundles
}


.build_local_textual_prompts <- function(textual_evidence,
                                         interpretation_input,
                                         introduction,
                                         request,
                                         conclusion,
                                         prompt_style,
                                         text_role,
                                         default_blocks = c(
                                           "reading",
                                           "interpretation",
                                           "local_task"
                                         ),
                                         prompt_overrides = NULL) {
  bundles <- .build_local_textual_prompt_bundles(
    textual_evidence = textual_evidence,
    interpretation_input = interpretation_input,
    introduction = introduction,
    request = request,
    conclusion = conclusion,
    prompt_style = prompt_style,
    text_role = text_role,
    default_blocks = default_blocks,
    prompt_overrides = prompt_overrides
  )

  lapply(bundles, function(bundle) bundle$prompt)
}


.combine_local_textual_prompt_preview <- function(local_prompts) {
  parts <- vapply(names(local_prompts), function(group_name) {
    paste0(
      "## Local prompt for group \"",
      group_name,
      "\"\n\n",
      local_prompts[[group_name]]
    )
  }, character(1))

  normalize_blank_lines(paste0(
    "# Local-first textual interpretation plan\n\n",
    "Each group will be interpreted independently. ",
    "No group receives texts from another group during this first semantic pass.\n\n",
    paste(parts, collapse = "\n\n---\n\n")
  ))
}


.extract_textual_backend_response <- function(result) {
  if (is.data.frame(result) &&
      "response" %in% names(result) &&
      nrow(result) > 0L) {
    return(as.character(result$response[[1L]]))
  }

  if (is.list(result) && !is.null(result$response)) {
    value <- result$response
    if (length(value) > 0L && !is.na(value[[1L]])) {
      return(as.character(value[[1L]]))
    }
  }

  NULL
}


.split_text_ids_textual <- function(x, allow_none = FALSE) {
  if (is.na(x) || !nzchar(trimws(x))) {
    return(character(0))
  }

  values <- unlist(strsplit(x, ";|,|\\n", perl = TRUE))
  values <- trimws(values)
  values <- gsub("^[-*+]\\s*", "", values)
  values <- gsub("^[[:punct:][:space:]]+", "", values)
  values <- gsub("[[:punct:][:space:]]+$", "", values)
  values <- trimws(values)
  values <- values[nzchar(values)]

  if (isTRUE(allow_none)) {
    none_tokens <- c("none", "no", "none identified")
    values <- values[!tolower(values) %in% none_tokens]
  }

  unique(values)
}


.normalize_textual_coherence <- function(x) {
  if (is.na(x) || !nzchar(trimws(x))) {
    return(NA_character_)
  }

  original <- trimws(x)
  x <- tolower(original)

  for (level in c("strong", "moderate", "mixed", "weak")) {
    if (startsWith(x, level)) {
      return(level)
    }
  }

  original
}


.parse_textual_profile_response <- function(text, allowed_text_ids) {
  text <- paste(text, collapse = "\n")
  text <- gsub("\r\n", "\n", text, fixed = TRUE)
  text <- gsub("\r", "\n", text, fixed = TRUE)

  field_order <- c(
    "Core textual profile",
    "Dominant themes",
    "Within-group coherence",
    "Internal diversity",
    "Representative text IDs",
    "Tension text IDs"
  )

  get_block <- function(field) {
    index <- match(field, field_order)
    next_fields <- if (index < length(field_order)) {
      field_order[(index + 1L):length(field_order)]
    } else {
      NULL
    }

    .extract_field_block_textual(
      text,
      field,
      next_fields = next_fields
    )
  }

  core_textual_profile <- .clean_field_textual(
    get_block("Core textual profile")
  )
  dominant_themes <- .split_field_textual(
    get_block("Dominant themes")
  )
  within_group_coherence <- .normalize_textual_coherence(
    .clean_field_textual(get_block("Within-group coherence"))
  )
  internal_diversity <- .clean_field_textual(
    get_block("Internal diversity")
  )
  representative_text_ids <- .split_text_ids_textual(
    get_block("Representative text IDs")
  )
  tension_text_ids <- .split_text_ids_textual(
    get_block("Tension text IDs"),
    allow_none = TRUE
  )

  issues <- character(0)

  if (is.na(core_textual_profile)) {
    issues <- c(issues, "missing_core_textual_profile")
  }
  if (length(dominant_themes) == 0L) {
    issues <- c(issues, "missing_dominant_themes")
  }
  if (is.na(within_group_coherence)) {
    issues <- c(issues, "invalid_within_group_coherence")
  }
  if (is.na(internal_diversity)) {
    issues <- c(issues, "missing_internal_diversity")
  }
  if (length(representative_text_ids) == 0L) {
    issues <- c(issues, "missing_representative_text_ids")
  }

  invalid_representative <- setdiff(
    representative_text_ids,
    allowed_text_ids
  )
  invalid_tension <- setdiff(
    tension_text_ids,
    allowed_text_ids
  )

  if (length(invalid_representative) > 0L) {
    issues <- c(issues, "unknown_representative_text_ids")
  }
  if (length(invalid_tension) > 0L) {
    issues <- c(issues, "unknown_tension_text_ids")
  }

  list(
    status = if (length(issues) == 0L) "available" else "parse_failed",
    core_textual_profile = core_textual_profile,
    dominant_themes = dominant_themes,
    within_group_coherence = within_group_coherence,
    internal_diversity = internal_diversity,
    representative_text_ids = representative_text_ids,
    tension_text_ids = tension_text_ids,
    parse_issues = unique(issues)
  )
}


.parse_joint_textual_response <- function(text, allowed_text_ids) {
  text <- paste(text, collapse = "\n")
  text <- gsub("\r\n", "\n", text, fixed = TRUE)
  text <- gsub("\r", "\n", text, fixed = TRUE)

  fields <- c(
    "Comparative textual synthesis",
    "Common themes",
    "Group differences",
    "Internal tensions and limits",
    "Referenced text IDs"
  )

  get_block <- function(field) {
    index <- match(field, fields)
    next_fields <- if (index < length(fields)) {
      fields[(index + 1L):length(fields)]
    } else {
      NULL
    }

    .extract_field_block_textual(
      text,
      field,
      next_fields = next_fields
    )
  }

  comparative_textual_synthesis <- .clean_field_textual(
    get_block("Comparative textual synthesis")
  )
  common_themes <- .split_field_textual(
    get_block("Common themes"),
    none_words = "unclear"
  )
  group_differences <- .clean_field_textual(
    get_block("Group differences")
  )
  internal_tensions_and_limits <- .clean_field_textual(
    get_block("Internal tensions and limits")
  )
  referenced_text_ids <- .split_text_ids_textual(
    get_block("Referenced text IDs")
  )

  issues <- character(0)
  if (is.na(comparative_textual_synthesis)) {
    issues <- c(issues, "missing_comparative_textual_synthesis")
  }
  if (length(common_themes) == 0L) {
    issues <- c(issues, "missing_common_themes")
  }
  if (is.na(group_differences)) {
    issues <- c(issues, "missing_group_differences")
  }
  if (is.na(internal_tensions_and_limits)) {
    issues <- c(issues, "missing_internal_tensions_and_limits")
  }
  if (length(referenced_text_ids) == 0L) {
    issues <- c(issues, "missing_referenced_text_ids")
  }

  unknown_ids <- setdiff(referenced_text_ids, allowed_text_ids)
  if (length(unknown_ids) > 0L) {
    issues <- c(issues, "unknown_referenced_text_ids")
  }

  list(
    status = if (length(issues) == 0L) "available" else "parse_failed",
    comparative_textual_synthesis = comparative_textual_synthesis,
    common_themes = common_themes,
    group_differences = group_differences,
    internal_tensions_and_limits = internal_tensions_and_limits,
    referenced_text_ids = referenced_text_ids,
    parse_issues = unique(issues)
  )
}


.empty_textual_profile <- function(status,
                                   prompt,
                                   selected_text_ids,
                                   response = NULL,
                                   backend_result = NULL,
                                   parse_issues = character(0)) {
  list(
    status = status,
    core_textual_profile = NA_character_,
    dominant_themes = character(0),
    within_group_coherence = NA_character_,
    internal_diversity = NA_character_,
    representative_text_ids = character(0),
    tension_text_ids = character(0),
    parse_issues = parse_issues,
    selected_text_ids = selected_text_ids,
    prompt = prompt,
    response = response,
    backend_result = backend_result
  )
}


.build_textual_profiles <- function(local_results,
                                    local_prompts,
                                    interpretation_input,
                                    generated) {
  group_names <- names(interpretation_input$groups)
  groups <- stats::setNames(vector("list", length(group_names)), group_names)

  for (g in group_names) {
    input_group <- interpretation_input$groups[[g]]
    result_group <- if (!is.null(local_results)) local_results[[g]] else NULL
    response <- .extract_textual_backend_response(result_group)

    if (identical(input_group$status, "no_texts")) {
      groups[[g]] <- .empty_textual_profile(
        status = "no_texts",
        prompt = local_prompts[[g]],
        selected_text_ids = character(0),
        response = response,
        backend_result = result_group
      )
      next
    }

    if (!isTRUE(generated)) {
      groups[[g]] <- .empty_textual_profile(
        status = "prompt_ready",
        prompt = local_prompts[[g]],
        selected_text_ids = input_group$selected_text_ids
      )
      next
    }

    if (is.null(response)) {
      groups[[g]] <- .empty_textual_profile(
        status = "generation_missing",
        prompt = local_prompts[[g]],
        selected_text_ids = input_group$selected_text_ids,
        backend_result = result_group,
        parse_issues = "missing_backend_response"
      )
      next
    }

    parsed <- .parse_textual_profile_response(
      response,
      allowed_text_ids = input_group$selected_text_ids
    )

    groups[[g]] <- c(
      parsed,
      list(
        selected_text_ids = input_group$selected_text_ids,
        prompt = local_prompts[[g]],
        response = response,
        backend_result = result_group
      )
    )
  }

  out <- list(
    groups = groups,
    settings = list(
      architecture = "local_first",
      global_synthesis_performed = FALSE
    ),
    metadata = list(
      schema = "NaileR::textual_profiles",
      schema_version = "0.1.0",
      n_groups = as.integer(length(groups)),
      n_available = as.integer(sum(vapply(
        groups,
        function(group) identical(group$status, "available"),
        logical(1)
      ))),
      n_parse_failed = as.integer(sum(vapply(
        groups,
        function(group) identical(group$status, "parse_failed"),
        logical(1)
      )))
    )
  )

  class(out) <- c("nail_textual_profiles", "list")
  out
}


.empty_joint_textual_profile <- function(status,
                                         prompt,
                                         selected_text_ids,
                                         response = NULL,
                                         backend_result = NULL,
                                         parse_issues = character(0)) {
  list(
    status = status,
    comparative_textual_synthesis = NA_character_,
    common_themes = character(0),
    group_differences = NA_character_,
    internal_tensions_and_limits = NA_character_,
    referenced_text_ids = character(0),
    parse_issues = parse_issues,
    selected_text_ids = selected_text_ids,
    prompt = prompt,
    response = response,
    backend_result = backend_result
  )
}


.build_joint_textual_profile <- function(result,
                                         prompt,
                                         interpretation_input,
                                         generated) {
  selected_text_ids <- unique(unlist(
    lapply(
      interpretation_input$groups,
      function(group) group$selected_text_ids
    ),
    use.names = FALSE
  ))
  response <- .extract_textual_backend_response(result)

  if (!isTRUE(generated)) {
    profile <- .empty_joint_textual_profile(
      status = "prompt_ready",
      prompt = prompt,
      selected_text_ids = selected_text_ids
    )
  } else if (is.null(response)) {
    profile <- .empty_joint_textual_profile(
      status = "generation_missing",
      prompt = prompt,
      selected_text_ids = selected_text_ids,
      backend_result = result,
      parse_issues = "missing_backend_response"
    )
  } else {
    parsed <- .parse_joint_textual_response(
      response,
      allowed_text_ids = selected_text_ids
    )
    profile <- c(
      parsed,
      list(
        selected_text_ids = selected_text_ids,
        prompt = prompt,
        response = response,
        backend_result = result
      )
    )
  }

  out <- list(
    scope = "joint",
    groups = list(),
    joint = profile,
    group_names = names(interpretation_input$groups),
    settings = list(
      architecture = "joint",
      global_synthesis_performed = TRUE
    ),
    metadata = list(
      schema = "NaileR::textual_profiles",
      schema_version = "0.2.0",
      scope = "joint",
      n_groups = as.integer(length(interpretation_input$groups)),
      n_available = as.integer(identical(profile$status, "available")),
      n_parse_failed = as.integer(identical(profile$status, "parse_failed"))
    )
  )

  class(out) <- c("nail_textual_profiles", "list")
  out
}


.textual_no_results_data_frame <- function(model, prompt, group_name) {
  data.frame(
    model = model,
    created_at = Sys.time(),
    response = paste0(
      "No textual data found for group '",
      group_name,
      "'."
    ),
    done = TRUE,
    prompt = prompt,
    stringsAsFactors = FALSE
  )
}


.combine_local_textual_results <- function(local_results,
                                           combined_prompt,
                                           model) {
  responses <- vapply(names(local_results), function(group_name) {
    response <- .extract_textual_backend_response(
      local_results[[group_name]]
    )

    if (is.null(response)) {
      response <- "No local textual interpretation was generated."
    }

    paste0(
      "## Group \"",
      group_name,
      "\"\n\n",
      response
    )
  }, character(1))

  data.frame(
    model = model,
    created_at = Sys.time(),
    response = paste(responses, collapse = "\n\n"),
    done = TRUE,
    prompt = combined_prompt,
    stringsAsFactors = FALSE
  )
}


.textual_llm_responses <- function(local_results,
                                             interpretation_input) {
  if (is.null(local_results) || length(local_results) == 0L) {
    return(NULL)
  }

  ready_names <- names(interpretation_input$groups)[
    vapply(
      interpretation_input$groups,
      function(group) identical(group$status, "ready"),
      logical(1)
    )
  ]

  if (length(ready_names) == 0L) {
    return(NULL)
  }

  out <- lapply(
    local_results[ready_names],
    .extract_textual_backend_response
  )
  keep <- !vapply(out, is.null, logical(1))
  out <- out[keep]

  if (length(out) == 0L) {
    return(NULL)
  }

  out
}


.attach_nail_textual_artifacts <- function(result,
                                           textual_evidence,
                                           interpretation_input,
                                           prompt_blocks,
                                           local_prompts,
                                           textual_profiles,
                                           textual_settings,
                                           textual_data_summary,
                                           llm_io) {
  attr(result, "textual_evidence") <- textual_evidence
  attr(result, "interpretation_input") <- interpretation_input
  attr(result, "textual_prompt_blocks") <- prompt_blocks
  attr(result, "local_prompts") <- local_prompts
  attr(result, "textual_profiles") <- textual_profiles
  attr(result, "textual_settings") <- textual_settings
  attr(result, "textual_data_summary") <- textual_data_summary
  attr(result, "llm_io") <- llm_io
  result
}
