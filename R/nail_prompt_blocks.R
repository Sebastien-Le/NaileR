#' Inspect structured prompt blocks retained in a NaileR result
#'
#' `nail_prompt_blocks()` is a read-only accessor for the prompt blocks that
#' were actually constructed and stored by a supported NaileR workflow. It
#' never rebuilds a prompt, recomputes evidence, or calls an LLM.
#'
#' @param x A result returned by a supported structured-prompt workflow.
#' @param select `NULL` to return all retained blocks, or one non-empty block
#'   name such as `"reading"` or `"interpretation"`. A selected block is
#'   returned as text for one prompt, or as a named list for several prompts.
#' @return The exact stored block structure. For a result with one prompt this
#'   is a named list of blocks. For local or joint results represented by
#'   several units, it is a named list of unit-specific block lists. With
#'   `select`, the exact selected text is returned for a single prompt, or a
#'   named list preserving all unit names and their order for multiple prompts.
#'   Missing blocks in some units are returned as `NULL` rather than silently
#'   removing those units.
#' @details
#' The accessor currently supports the structured blocks retained by
#' `nail_condes()`, `nail_catdes()`, `nail_descfreq()`, `nail_qda()`, and
#' `nail_textual()`. Historical objects without a structured block attribute
#' produce an explicit error; their rendered Markdown prompt is not parsed
#' retrospectively.
#'
#' The returned values are the blocks actually used for the result, not the
#' package defaults. Optional blocks may therefore be absent or `NULL`.
#'
#' @examples
#' data(iris)
#' iris_preview <- nail_catdes(
#'   iris,
#'   num.var = 5,
#'   interpretation_mode = "standard",
#'   generate = FALSE
#' )
#'
#' all_blocks <- nail_prompt_blocks(iris_preview)
#' names(all_blocks)
#' interpretation_block <- nail_prompt_blocks(
#'   iris_preview,
#'   select = "interpretation"
#' )
#' cat(substr(interpretation_block, 1, 300), "\n")
#'
#' @export
nail_prompt_blocks <- function(x, select = NULL) {
  if (!is.null(select) &&
      (!is.character(select) || length(select) != 1L ||
       is.na(select) || !nzchar(trimws(select)))) {
    stop(
      "`select` must be NULL or one non-empty character block name.",
      call. = FALSE
    )
  }

  attribute_names <- c(
    "condes_prompt_blocks",
    "catdes_prompt_blocks",
    "descfreq_prompt_blocks",
    "qda_prompt_blocks",
    "textual_prompt_blocks"
  )
  candidates <- lapply(
    attribute_names,
    function(attribute_name) attr(x, attribute_name, exact = TRUE)
  )
  present <- !vapply(candidates, is.null, logical(1))

  if (!any(present)) {
    stop(
      paste(
        "This result does not contain structured prompt blocks.",
        "Historical prompts are not parsed retrospectively."
      ),
      call. = FALSE
    )
  }
  if (sum(present) > 1L) {
    stop(
      "This result contains more than one structured prompt-block attribute.",
      call. = FALSE
    )
  }

  blocks <- candidates[[which(present)[[1L]]]]
  .validate_nail_prompt_blocks_structure(blocks)

  if (is.null(select)) {
    return(blocks)
  }

  if (.is_nail_prompt_block_list(blocks)) {
    if (!(select %in% names(blocks))) {
      stop(
        .nail_prompt_blocks_unknown_message(select, names(blocks)),
        call. = FALSE
      )
    }
    return(blocks[[select]])
  }

  available <- unique(unlist(
    lapply(blocks, names),
    use.names = FALSE
  ))
  if (!(select %in% available)) {
    stop(
      .nail_prompt_blocks_unknown_message(select, available),
      call. = FALSE
    )
  }

  selected <- lapply(
    blocks,
    function(unit) {
      if (select %in% names(unit)) unit[[select]] else NULL
    }
  )
  names(selected) <- names(blocks)
  selected
}


.is_nail_prompt_block_value <- function(value) {
  is.null(value) ||
    (is.character(value) && length(value) == 1L && !is.na(value))
}


.is_nail_prompt_block_list <- function(blocks) {
  is.list(blocks) &&
    !is.null(names(blocks)) &&
    length(blocks) > 0L &&
    all(vapply(blocks, .is_nail_prompt_block_value, logical(1)))
}


.validate_nail_prompt_blocks_structure <- function(blocks) {
  if (!is.list(blocks) || is.null(names(blocks)) ||
      length(blocks) == 0L || anyNA(names(blocks)) ||
      any(!nzchar(names(blocks)))) {
    stop(
      "The stored prompt blocks are malformed: expected a named non-empty list.",
      call. = FALSE
    )
  }

  if (.is_nail_prompt_block_list(blocks)) {
    return(invisible(blocks))
  }

  valid_units <- vapply(
    blocks,
    function(unit) {
      is.list(unit) && !is.null(names(unit)) &&
        length(unit) > 0L && !anyNA(names(unit)) &&
        all(nzchar(names(unit))) &&
        all(vapply(unit, .is_nail_prompt_block_value, logical(1)))
    },
    logical(1)
  )
  if (!all(valid_units)) {
    stop(
      paste(
        "The stored prompt blocks are malformed:",
        "expected either one named block list or named units",
        "containing named block lists."
      ),
      call. = FALSE
    )
  }

  invisible(blocks)
}


.nail_prompt_blocks_unknown_message <- function(select, available) {
  available <- available[nzchar(available)]
  available_text <- if (length(available) == 0L) {
    "none"
  } else {
    paste(sprintf("'%s'", available), collapse = ", ")
  }
  sprintf(
    "Unknown prompt block '%s'. Available block names: %s.",
    select,
    available_text
  )
}
