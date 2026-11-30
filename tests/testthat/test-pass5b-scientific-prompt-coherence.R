test_that("CONDES rejects ambiguous target display labels", {
  data(decathlon, package = "FactoMineR")

  expect_error(
    nail_condes(
      decathlon,
      num.var = 12,
      interpretation_mode = "standard",
      target_label = "Rank",
      generate = FALSE
    ),
    "collides with the predictor variable"
  )
  expect_error(
    nail_condes(
      decathlon,
      num.var = 12,
      interpretation_mode = "latent",
      target_label = "Rank",
      generate = FALSE
    ),
    "collides with the predictor variable"
  )

  standard <- nail_condes(
    decathlon,
    num.var = 12,
    target_label = "Performance score",
    generate = FALSE
  )
  latent <- nail_condes(
    decathlon,
    num.var = 12,
    interpretation_mode = "latent",
    target_label = "Performance score",
    generate = FALSE
  )

  expect_match(
    nail_prompt(standard, print = FALSE),
    'Variable "Rank" is',
    fixed = TRUE
  )
  expect_match(
    nail_prompt(standard, print = FALSE),
    'associated with "Performance score"',
    fixed = TRUE
  )
  expect_match(
    nail_prompt(latent, print = FALSE),
    'Interpret "Performance score" as one continuous latent or synthetic dimension.',
    fixed = TRUE
  )
  expect_identical(
    nail_evidence(standard),
    nail_evidence(latent)
  )
})


test_that("CONDES no-evidence prompts prohibit unsupported characterization", {
  data(decathlon, package = "FactoMineR")
  x <- nail_condes(
    decathlon,
    num.var = 12,
    proba = 1e-12,
    generate = FALSE
  )

  expect_length(
    attr(x, "interpretation_evidence", exact = TRUE)$selected_evidence_ids,
    0L
  )
  prompt <- nail_prompt(x, print = FALSE)
  expect_match(prompt, "No retained statistical evidence is available", fixed = TRUE)
  expect_match(prompt, "do not characterize the target", fixed = TRUE)
})


test_that("CATDES latent prompts do not infer group provenance from labels", {
  data(iris)
  x <- nail_catdes(
    iris,
    num.var = 5,
    interpretation_mode = "latent",
    isolate.groups = TRUE,
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(x)$setosa

  expect_match(blocks$interpretation, "group label is an identifier", fixed = TRUE)
  expect_match(blocks$interpretation, "do not infer how the groups were formed", fixed = TRUE)
  expect_match(blocks$local_task, "Do not infer how the group was formed", fixed = TRUE)
  expect_false(grepl("Each group is a constructed group", blocks$interpretation, fixed = TRUE))
})


test_that("CATDES no-evidence groups are explicitly marked", {
  data(iris)
  x <- nail_catdes(
    iris,
    num.var = 5,
    isolate.groups = FALSE,
    proba = 1e-12,
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(x)$portfolio

  expect_match(blocks$local_task, "without retained statistical evidence", fixed = TRUE)
  expect_match(blocks$output, "no evidence-based characterization is supported", fixed = TRUE)
})


test_that("DESCFREQ comparison prompts state the row-global comparison limit", {
  data(beard_cont, package = "NaileR")
  comparison <- nail_descfreq(
    beard_cont,
    interpretation_mode = "comparison",
    isolate.groups = FALSE,
    generate = FALSE
  )
  description <- nail_descfreq(
    beard_cont,
    interpretation_mode = "description",
    isolate.groups = FALSE,
    generate = FALSE
  )

  expect_match(
    nail_prompt(comparison, print = FALSE),
    "no direct pairwise significance test between rows is supplied",
    fixed = TRUE
  )
  expect_false(grepl(
    "no direct pairwise significance test between rows is supplied",
    nail_prompt(description, print = FALSE),
    fixed = TRUE
  ))
})


test_that("DESCFREQ no-evidence output rejects profile invention", {
  data(beard_cont, package = "NaileR")
  x <- nail_descfreq(
    beard_cont,
    proba = 1e-12,
    generate = FALSE
  )

  expect_match(
    nail_prompt(x, print = FALSE),
    "no evidence-based characterization is supported",
    fixed = TRUE
  )
})


test_that("QDA marks products without retained sensory evidence", {
  data(qda_melons, package = "NaileR")
  # SensoMineR::decat() calls graphics::par() even with graph = FALSE.
  # Keep that call on a null device so headless tests do not create Rplots.pdf.
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  local <- nail_qda(
    qda_melons,
    "~Product+Panelist",
    3,
    12,
    isolate.groups = TRUE,
    product_knowledge = "unknown",
    generate = FALSE
  )
  dai_prompt <- nail_prompt(local, select = "DAI", print = FALSE)
  dhl_prompt <- nail_prompt(local, select = "DHL", print = FALSE)

  expect_match(dai_prompt, "No sensory characteristics are provided", fixed = TRUE)
  expect_match(dai_prompt, "Do not infer a sensory profile from absent information", fixed = TRUE)
  expect_false(grepl("No sensory characteristics are provided", dhl_prompt, fixed = TRUE))

  data(qda_strawberries, package = "NaileR")
  no_markers <- nail_qda(
    qda_strawberries,
    "~Product+Panelist+Session",
    4,
    13,
    proba = 1e-12,
    generate = FALSE
  )
  expect_match(
    nail_prompt(no_markers, print = FALSE),
    "No sensory characteristics are provided for:",
    fixed = TRUE
  )
})


test_that("TEXTUAL joint mode adapts its task to one effective group", {
  data(distinction, package = "NaileR")
  one_group <- data.frame(
    respondent_scope = factor("All respondents"),
    quality_food_open = distinction$quality_food_open,
    check.names = FALSE
  )
  x <- nail_textual(
    one_group,
    num.var = 1,
    num.text = 2,
    isolate.groups = FALSE,
    sample.pct = 0.1,
    seed = 20261027,
    text_role = "comments",
    generate = FALSE
  )
  blocks <- nail_prompt_blocks(x)$portfolio
  prompt <- nail_prompt(x, print = FALSE)

  expect_match(blocks$question, "this group", fixed = TRUE)
  expect_match(blocks$joint_task, "single displayed group", fixed = TRUE)
  expect_match(blocks$joint_task, "do not claim intergroup differences", fixed = TRUE)
  expect_match(blocks$output, "not applicable: one group only", fixed = TRUE)
  expect_false(grepl("themes shared across groups", prompt, fixed = TRUE))
  expect_false(grepl("meaningful differences in the textual configurations", prompt, fixed = TRUE))

  data(fabric, package = "NaileR")
  two_groups <- nail_textual(
    fabric,
    num.var = 4,
    num.text = 3,
    isolate.groups = FALSE,
    generate = FALSE
  )
  two_blocks <- nail_prompt_blocks(two_groups)$portfolio
  expect_match(two_blocks$joint_task, "Interpret all groups jointly", fixed = TRUE)
  expect_match(two_blocks$joint_task, "meaningful differences", fixed = TRUE)
})
