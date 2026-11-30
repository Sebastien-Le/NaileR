#' NaileR - LLM-assisted interpretation of statistical profiles and latent dimensions
#'
#' NaileR supports large language model (LLM)-assisted interpretation of
#' statistical profiles, observed categories, constructed groups, numerical
#' and factorial dimensions, and textual evidence.
#'
#' Statistical characterization is carried out in R, building in particular
#' on **FactoMineR** methods and **SensoMineR** sensory analysis. NaileR
#' structures the evidence and analytical context in a prompt, then optionally
#' generates an interpretation. A factorial axis may receive a substantive
#' interpretation without necessarily representing a latent variable in a
#' formal statistical model.
#'
#' Statistical evidence, prompts, and model responses are preserved separately
#' for inspection and critical assessment. Model output does not replace
#' statistical results or expert judgment.
#'
#' ## Choose your analysis
#'
#' Start with the question you want to answer:
#'
#' \itemize{
#'   \item \code{\link[=nail_catdes]{nail_catdes()}} - What characterizes my
#'   groups or clusters?
#'   \item \code{\link[=nail_condes]{nail_condes()}} - What characterizes a
#'   continuous variable or dimension?
#'   \item \code{\link[=nail_qda]{nail_qda()}} - What distinguishes products in
#'   a sensory study?
#'   \item \code{\link[=nail_descfreq]{nail_descfreq()}} - How can I describe
#'   frequency profiles?
#'   \item \code{\link[=nail_textual]{nail_textual()}} - What do respondents say
#'   in their open-ended comments?
#'   \item \code{\link[=nail_qda_space]{nail_qda_space()}} - How can I interpret
#'   the main dimensions of a sensory product space?
#' }
#'
#' These questions are only starting points. Read the help page for the chosen
#' function to see its data format, options and limits.
#'
#' ## Inspect your results
#'
#' All main workflows provide the same three useful accessors:
#'
#' \itemize{
#'   \item \code{\link[=nail_evidence]{nail_evidence()}} shows the factual
#'   evidence kept by the analysis.
#'   \item \code{\link[=nail_prompt]{nail_prompt()}} shows the exact prompt
#'   built from that evidence.
#'   \item \code{\link[=nail_response]{nail_response()}} shows the raw LLM
#'   response after generation.
#' }
#'
#' Use \code{generate = FALSE} to prepare the analysis and its prompt without
#' contacting a model. \code{nail_response()} cannot return a response that has
#' not been generated.
#'
#' ## A first example
#'
#' This small example uses the built-in \code{iris} data. It prepares a CATDES
#' analysis but does not contact an LLM.
#'
#' ## Go further
#'
#' ### Textual enrichment
#'
#' Use \code{nail_catdes(..., num.textual = ...)} when groups have individual
#' comments. NaileR first reads the group profiles, then uses selected comments
#' to enrich or qualify that reading. Use
#' \code{\link[=nail_catdes_enrichment]{nail_catdes_enrichment()}} to inspect the
#' two passes and \code{\link[=nail_catdes_enrichment_retry]{nail_catdes_enrichment_retry()}}
#' to retry unfinished second passes.
#'
#' ### Critical review and grounding
#'
#' \code{\link[=nail_catdes_ground]{nail_catdes_ground()}} is an optional review
#' of an interpretation against its local evidence. It helps separate direct
#' facts, restatements, interpretations and claims that go beyond the data. It
#' does not guarantee that an interpretation is scientifically valid.
#'
#' ### Expert intervention
#'
#' \code{\link[=nail_qda_interpretation]{nail_qda_interpretation()}} lets an
#' expert add or integrate a human interpretation in a QDA workflow.
#'
#' ### Prompt customization
#'
#' The method-specific default-block helpers, such as
#' \code{\link[=nail_catdes_default_blocks]{nail_catdes_default_blocks()}}, let
#' advanced users inspect or customize prompt instructions. They are optional;
#' they are not needed for a first analysis.
#'
#' ### Advanced composition and compatibility
#'
#' NaileR also keeps functions for composition, data preparation and search.
#' For example, \code{\link[=nail_catdes_textual]{nail_catdes_textual()}},
#' \code{\link[=nail_catdes_prep]{nail_catdes_prep()}},
#' \code{\link[=nail_textual_prep]{nail_textual_prep()}}, and
#' \code{\link[=nail_sort]{nail_sort()}} support advanced or compatible
#' workflows. Their individual help pages explain when they are useful.
#'
#' ## Datasets and worked examples
#'
#' NaileR includes data sets used in examples and demonstrations. Some useful
#' starting points are \code{atomic_habit_clust}, \code{fabric},
#' \code{qda_apples}, and \code{bretons}. See their help pages for details.
#'
#' The main vignette gives a longer tour of the package:
#'
#' \preformatted{
#' vignette(package = "NaileR")
#' vignette("NaileR-vignette", package = "NaileR")
#' }
#'
#' The optional CATDES evidence review is described in:
#'
#' \preformatted{
#' vignette("nail-catdes-grounding", package = "NaileR")
#' }
#'
#' ## Getting help
#'
#' Use the package page for an overview, a function page for one method, and
#' the package index for the complete list of help topics:
#'
#' \preformatted{
#' ?NaileR
#' ?nail_catdes
#' ?nail_evidence
#' help(package = "NaileR")
#' }
#'
#' @examples
#' data(iris)
#'
#' res <- nail_catdes(
#'   dataset = iris,
#'   num.var = 5,
#'   isolate.groups = TRUE,
#'   generate = FALSE
#' )
#'
#' nail_evidence(res, select = "setosa")
#' nail_prompt(res, select = "setosa")
#'
#' @keywords package
#' @name NaileR
#' @aliases NaileR-package
"_PACKAGE"
