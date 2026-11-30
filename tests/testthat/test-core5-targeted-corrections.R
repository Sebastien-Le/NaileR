test_that("QDA uses relative no-information wording without selection metadata", {
  data(qda_melons, package = "NaileR")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  excluded <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    sample.pct = 0.1,
    drop.negative = TRUE,
    isolate.groups = TRUE,
    generate = FALSE
  )
  excluded_prompt <- nail_prompt(excluded, select = "DAI", print = FALSE)

  expect_match(excluded_prompt, "No sensory characteristics are provided", fixed = TRUE)
  expect_match(excluded_prompt, "Do not infer a sensory profile from absent information", fixed = TRUE)
  expect_false(grepl("sample.pct", excluded_prompt, fixed = TRUE))
  expect_false(grepl("drop.negative", excluded_prompt, fixed = TRUE))
  expect_false(grepl("negative-marker policy", excluded_prompt, fixed = TRUE))

  data(qda_strawberries, package = "NaileR")
  absent <- nail_qda(
    qda_strawberries,
    "~Product+Panelist+Session",
    4,
    13,
    proba = 1e-12,
    generate = FALSE
  )
  expect_match(
    nail_prompt(absent, print = FALSE),
    "No sensory characteristics are provided for:",
    fixed = TRUE
  )
})

test_that("CONDES uses custom quantitative-state labels consistently", {
  data(decathlon, package = "FactoMineR")
  custom <- nail_condes(
    decathlon,
    num.var = 11,
    quanti.cat = c("CUSTOM_HIGH", "CUSTOM_LOW", "CUSTOM_MIDDLE"),
    generate = FALSE
  )
  custom_prompt <- nail_prompt(custom, print = FALSE)

  expect_match(custom_prompt, "CUSTOM_HIGH", fixed = TRUE)
  expect_match(custom_prompt, "CUSTOM_LOW", fixed = TRUE)
  expect_match(custom_prompt, "CUSTOM_MIDDLE", fixed = TRUE)
  expect_false(grepl("Above-average value", custom_prompt, fixed = TRUE))
  expect_false(grepl("Below-average value", custom_prompt, fixed = TRUE))

  defaults <- nail_condes(decathlon, num.var = 11, generate = FALSE)
  default_prompt <- nail_prompt(defaults, print = FALSE)
  expect_match(default_prompt, "Above-average value", fixed = TRUE)
})

test_that("DESCFREQ keeps sample.pct zero as an abstention", {
  tab <- data.frame(
    Descriptor_A = c(10, 1),
    Descriptor_B = c(1, 10),
    row.names = c("Group_A", "Group_B")
  )
  result <- nail_descfreq(tab, sample.pct = 0, generate = FALSE)
  expect_true(all(vapply(
    nail_prompt_blocks(result),
    function(unit) grepl("No retained statistical attribute", unit$evidence, fixed = TRUE),
    logical(1)
  )))
})

test_that("TEXTUAL prep asks for qualitative within-group consistency", {
  data(fabric, package = "NaileR")
  prompts <- nail_textual_prep(
    fabric,
    num.var = 4,
    num.text = 3,
    generate = FALSE
  )
  prompt_text <- paste(unname(prompts), collapse = "\n")

  expect_match(
    prompt_text,
    "Describe the main patterns connecting the group's characteristics",
    fixed = TRUE
  )
  expect_false(grepl("Choose exactly one: strong / moderate / mixed / weak", prompt_text, fixed = TRUE))
  expect_identical(
    NaileR:::parse_textual_prep_response("Intra-group consistency:\nmoderate")$intra_group_consistency,
    "moderate"
  )
})

test_that("TEXTUAL prompts expose only supplied text counts", {
  dat <- data.frame(
    group = factor(c("A", "A", "A", "B", "B")),
    comments = c("a one", "a two", "a three", "", ""),
    stringsAsFactors = FALSE
  )

  full <- nail_textual(
    dat, num.var = 1, num.text = 2, text_role = "comments",
    sample.pct = 1, isolate.groups = TRUE, seed = 11, generate = FALSE
  )
  partial <- nail_textual(
    dat, num.var = 1, num.text = 2, text_role = "comments",
    sample.pct = 0.5, isolate.groups = TRUE, seed = 11, generate = FALSE
  )
  joint <- nail_textual(
    dat, num.var = 1, num.text = 2, text_role = "comments",
    sample.pct = 0.5, isolate.groups = FALSE, seed = 11, generate = FALSE
  )

  prompt_text <- function(x) paste(nail_prompt(x, print = FALSE), collapse = "\n")
  expect_match(prompt_text(full), "Number of comments provided: 3.", fixed = TRUE)
  expect_match(prompt_text(full), "Number of comments provided: 0.", fixed = TRUE)
  expect_match(prompt_text(partial), "Number of comments provided: 2.", fixed = TRUE)
  expect_match(prompt_text(partial), "Number of comments provided: 0.", fixed = TRUE)
  expect_match(prompt_text(joint), "Number of comments provided: 2.", fixed = TRUE)
  expect_false(grepl("sample[.]pct|Texts shown for this interpretation|[0-9]+ out of [0-9]+|Response coverage|Non-empty textual responses|Distinct textual responses|Individuals/observations", prompt_text(joint), ignore.case = TRUE))

  selected <- attr(partial, "interpretation_input", exact = TRUE)$groups
  expect_identical(length(selected$A$selected_text_ids), 2L)
  expect_identical(length(selected$B$selected_text_ids), 0L)
})

test_that("TEXTUAL core coherence prompt is qualitative and legacy labels remain readable", {
  dat <- data.frame(
    group = factor(c("A", "A")),
    text = c("shared pattern", "different nuance"),
    stringsAsFactors = FALSE
  )
  result <- nail_textual(dat, 1, 2, generate = FALSE)
  prompt <- paste(nail_prompt(result, print = FALSE), collapse = "\n")

  expect_match(prompt, "Within-group coherence:", fixed = TRUE)
  expect_match(prompt, "internal diversity", ignore.case = TRUE)
  expect_match(prompt, "Do not force a single interpretation", fixed = TRUE)
  expect_false(grepl("Choose exactly one: strong / moderate / mixed / weak", prompt, fixed = TRUE))
  expect_identical(NaileR:::.normalize_textual_coherence("moderate"), "moderate")
  expect_identical(NaileR:::.normalize_textual_coherence("Several themes coexist."), "Several themes coexist.")
})
