test_that("CATDES default prompts are unchanged when conclusion is NULL", {
  for (mode in c("standard", "latent")) {
    for (isolated in c(FALSE, TRUE)) {
      baseline <- nail_catdes(
        iris,
        num.var = 5,
        interpretation_mode = mode,
        isolate.groups = isolated,
        generate = FALSE
      )
      explicit_null <- nail_catdes(
        iris,
        num.var = 5,
        interpretation_mode = mode,
        isolate.groups = isolated,
        conclusion = NULL,
        generate = FALSE
      )

      expect_identical(
        nail_prompt(explicit_null, print = FALSE),
        nail_prompt(baseline, print = FALSE)
      )
      expect_identical(nail_evidence(explicit_null), nail_evidence(baseline))
      expect_identical(
        attr(explicit_null, "statistical_profiles", exact = TRUE),
        attr(baseline, "statistical_profiles", exact = TRUE)
      )
    }
  }
})

test_that("conclusion replaces only the output block in joint and local prompts", {
  conclusion <- "Provide a concise synthesis of the displayed profiles."

  for (mode in c("standard", "latent")) {
    for (isolated in c(FALSE, TRUE)) {
      baseline <- nail_catdes(
        iris,
        num.var = 5,
        interpretation_mode = mode,
        isolate.groups = isolated,
        generate = FALSE
      )
      simple <- nail_catdes(
        iris,
        num.var = 5,
        interpretation_mode = mode,
        isolate.groups = isolated,
        conclusion = conclusion,
        generate = FALSE
      )
      advanced <- nail_catdes(
        iris,
        num.var = 5,
        interpretation_mode = mode,
        isolate.groups = isolated,
        prompt_overrides = list(output = conclusion),
        generate = FALSE
      )

      simple_blocks <- attr(simple, "catdes_prompt_blocks", exact = TRUE)
      baseline_blocks <- attr(baseline, "catdes_prompt_blocks", exact = TRUE)
      advanced_blocks <- attr(advanced, "catdes_prompt_blocks", exact = TRUE)

      expect_identical(simple_blocks, advanced_blocks)
      expect_identical(
        nail_prompt(simple, print = FALSE),
        nail_prompt(advanced, print = FALSE)
      )
      expect_identical(nail_evidence(simple), nail_evidence(baseline))
      expect_identical(
        attr(simple, "statistical_profiles", exact = TRUE),
        attr(baseline, "statistical_profiles", exact = TRUE)
      )

      for (group_name in names(simple_blocks)) {
        expect_identical(
          simple_blocks[[group_name]]$output,
          conclusion
        )
        for (block_name in setdiff(names(simple_blocks[[group_name]]), "output")) {
          expect_identical(
            simple_blocks[[group_name]][[block_name]],
            baseline_blocks[[group_name]][[block_name]]
          )
        }
      }
    }
  }
})

test_that("conclusion validates its input and conflicts explicitly with output overrides", {
  invalid <- list(1, c("one", "two"), NA_character_, "", "   ")
  for (value in invalid) {
    expect_error(
      nail_catdes(iris, num.var = 5, conclusion = value, generate = FALSE),
      "conclusion"
    )
  }

  expect_error(
    nail_catdes(
      iris,
      num.var = 5,
      conclusion = "Simple output.",
      prompt_overrides = list(output = "Detailed output."),
      generate = FALSE
    ),
    "cannot both be supplied"
  )
})

test_that("conclusion reaches only the first CATDES pass of textual enrichment", {
  data(atomic_habit_clust, package = "NaileR")
  conclusion <- "Provide a concise synthesis of the displayed profiles."

  baseline <- nail_catdes(
    atomic_habit_clust,
    num.var = 51,
    num.textual = 31,
    textual.sample = 0.2,
    textual.seed = 123,
    interpretation_mode = "latent",
    isolate.groups = FALSE,
    generate = FALSE
  )
  enriched <- nail_catdes(
    atomic_habit_clust,
    num.var = 51,
    num.textual = 31,
    textual.sample = 0.2,
    textual.seed = 123,
    interpretation_mode = "latent",
    isolate.groups = FALSE,
    conclusion = conclusion,
    generate = FALSE
  )

  expect_identical(nail_evidence(enriched), nail_evidence(baseline))
  expect_identical(
    nail_catdes_enrichment(enriched)$selected_texts,
    nail_catdes_enrichment(baseline)$selected_texts
  )
  expect_match(
    nail_catdes_enrichment(enriched)$first_pass$prompts$portfolio,
    conclusion,
    fixed = TRUE
  )
  expect_identical(
    nail_catdes_enrichment(enriched)$second_pass$status,
    c(portfolio = "pending_first_pass")
  )
  expect_null(nail_catdes_enrichment(enriched)$second_pass$prompts)
})

test_that("named CATDES arguments keep their meaning after migration", {
  migrated <- nail_catdes(
    iris,
    num.var = 5,
    model = "llama3",
    provider = "ollama",
    interpretation_mode = "standard",
    generate = FALSE
  )
  named <- nail_catdes(
    iris,
    num.var = 5,
    model = "llama3",
    provider = "ollama",
    interpretation_mode = "standard",
    generate = FALSE
  )

  expect_identical(
    nail_prompt(migrated, print = FALSE),
    nail_prompt(named, print = FALSE)
  )
  expect_identical(nail_evidence(migrated), nail_evidence(named))
})
