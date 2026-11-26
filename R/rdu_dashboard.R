#' Dashboard to inspect the processing steps and fine-tune the templates
#'
#' Start a shiny dashboard to inspect the processing of a batch of receipts, and to
#' edit the templates and parameters.
#'
#' The dashboard has three tabs:
#' * **Batch**: the input folder, templates folder and parameters file (by default the ones passed on to this function). Click *Run* to process all receipts. The table shows per receipt the outcome, the stages that were passed, and, if available, the production result. Click a row to inspect that receipt.
#' * **Receipt**: the processing steps of one receipt: the original receipt, the plot of the selected stage (see [plot.rdu()]), annotated (template columns, sum check, discount links), and the output of that stage (e.g. the OCR words, the shop detection scores (see [rdu_shop_scores()]), or the extracted table).
#' * **Templates**: edit a template or the parameters. *Apply* uses the edited version in the dashboard session only (the Receipt tab is updated immediately; on the Batch tab click *Run* again); *Save* writes it to its file (so the change can be committed in the templates git repository); *Revert* restores the saved version.
#'
#' @param input_dir folder with the receipts, in one of three layouts:
#'   * flat: for each receipt `<id>.jpg` (or `.png`) and `<id>.tsv` (OCR output), and optionally `<id>_engine-result.json` (the production result)
#'   * production (an unzipped benchmark run): for each receipt a subfolder `<key>/` with `<key>.jpg` (or `.png`) and `traditioneel/receipt.tsv` (and optionally `traditioneel/engine-result.json`), optionally with a `manifest.json` (the production status per receipt). The long keys are shortened to the shortest unique prefix (at least 4 characters); the full key is shown on the Receipt tab.
#'   * PaddleOCR export: `input/<key>.jpg` (or `.png`) and `raw/<key>.json` (native PaddleOCR output, see [rdu_paddle_to_ocr()])
#' @param templates_dir folder with one yaml file per template, see [rdu_read_templates()]
#' @param params_file the parameters yaml file (`du_params.yaml`)
#'
#' If `input_dir`, `templates_dir` or `params_file` are not specified, the examples of this package are used (`inst/examples`). Note that *Save* on the Templates tab then writes to these example files. The folders can also be changed (or browsed to) on the Batch tab.
#' @param launch.browser passed on to [shiny::runApp()]
#' @param ... passed on to [shiny::runApp()]
#' @examples
#' \dontrun{
#' # package examples
#' rdu_dashboard()
#'
#' rdu_dashboard(input_dir = "local/input/br1",
#'               templates_dir = "local/config/templates",
#'               params_file = "local/config/du_params.yaml")
#' }
#' @export
rdu_dashboard = function(input_dir = NULL, templates_dir = NULL, params_file = NULL, launch.browser = TRUE, ...) {
  pkgs = c("shiny", "bslib", "DT")
  missing_pkgs = pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_pkgs)) cli_abort("Please install {.pkg {missing_pkgs}}")

  defaults = c(input_dir = is.null(input_dir), templates_dir = is.null(templates_dir), params_file = is.null(params_file))
  if (is.null(input_dir)) input_dir = system.file("examples", "inputs", package = "rdu")
  if (is.null(templates_dir)) templates_dir = system.file("examples", "config", "templates", package = "rdu")
  if (is.null(params_file)) params_file = system.file("examples", "config", "du_params.yaml", package = "rdu")
  if (any(defaults)) cli_inform(c("i" = "Using the package examples for {.arg {names(defaults)[defaults]}}"))

  if (!dir.exists(input_dir)) cli_abort("{.path {input_dir}} not found")
  if (!dir.exists(templates_dir)) cli_abort("{.path {templates_dir}} not found (should be a folder with one yaml file per template)")
  templates_dir = templates_folder(templates_dir)
  if (!file.exists(params_file)) cli_abort("{.path {params_file}} not found")

  options(rdu.dashboard = list(input_dir = normalizePath(input_dir),
                               templates_dir = normalizePath(templates_dir),
                               params_file = normalizePath(params_file),
                               examples = names(defaults)[defaults],
                               wd = getwd()))
  shiny::runApp(system.file("dashboard", package = "rdu"), launch.browser = launch.browser, ...)
}
