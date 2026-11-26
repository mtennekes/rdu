rdu_stages = function() {
  list(
    check_image           = function(r, templates, params) rdu_check_image(r),
    check_OCR             = function(r, templates, params) rdu_check_OCR(r),
    filter_cpl            = function(r, templates, params) rdu_filter_cpl(r, params),
    compute_line_numbers  = function(r, templates, params) rdu_compute_line_numbers(r),
    create_lines          = function(r, templates, params) rdu_create_lines(r),
    detect_shop           = function(r, templates, params) rdu_detect_shop(r, templates, params),
    match_product_anchors = function(r, templates, params) rdu_match_product_anchors(r, templates, params),
    get_product_lines     = function(r, templates, params) rdu_get_product_lines(r),
    extract_table         = function(r, templates, params) rdu_extract_table(r, templates, params),
    process_table         = function(r, templates, params) rdu_process_table(r),
    check_table           = function(r, templates, params) rdu_check_table(r, params)
  )
}

#' Run the processing stages
#'
#' Run the processing stages on an `rdu` object (from [rdu_init()]), from
#' [rdu_check_image()] up to [rdu_check_table()]. Processing stops at the first stage
#' that aborts.
#'
#' The name of the last stage that was run is stored in the attribute `"stage"`. In case
#' of a failure, the attribute `"error"` contains the message, formatted as
#' `"[stage] message"`.
#'
#' @param r `rdu` object
#' @param templates the shop templates, see [rdu_read_templates()]
#' @param params the parameters object
#' @param from first stage to run (by default the first one). See details for the stage names.
#' @param until stop *before* this stage (by default all stages are run). Useful for debugging a stage, e.g. with [debugonce()].
#' @param catch should R errors be caught? If `TRUE`, an R error is treated as an abort of that stage (message prefixed by `"R error:"`)
#' @return an rdu object
#' @details Stage names: `check_image`, `check_OCR`, `filter_cpl`, `compute_line_numbers`, `create_lines`, `detect_shop`, `match_product_anchors`, `get_product_lines`, `extract_table`, `process_table`, `check_table`
#' @examples
#' templates = rdu_read_templates(system.file("examples/config/templates", package = "rdu"))
#' params = yaml::read_yaml(system.file("examples/config/du_params.yaml", package = "rdu"))
#' r = rdu_init(file_image = system.file("examples/inputs/receipt_plus.png", package = "rdu"),
#'              file_OCR = system.file("examples/inputs/receipt_plus.tsv", package = "rdu"))
#' r = rdu_run(r, templates, params)
#' attr(r, "error")
#' r$table_processed
#' @export
rdu_run = function(r, templates, params, from = NULL, until = NULL, catch = TRUE) {
  stages = rdu_stages()
  nms = names(stages)
  i_from = if (is.null(from)) 1L else match(from, nms)
  i_until = if (is.null(until)) length(nms) else match(until, nms) - 1L
  if (is.na(i_from) || is.na(i_until)) cli_abort("Unknown stage. Options: {.str {nms}}")

  for (i in seq.int(i_from, length.out = max(0L, i_until - i_from + 1L))) {
    stage = nms[i]
    attr(r, "stage") = stage
    if (catch) {
      r = tryCatch(stages[[stage]](r, templates, params), error = function(e) {
        r$abort = paste("R error:", conditionMessage(e))
        r
      })
    } else {
      r = stages[[stage]](r, templates, params)
    }
    if (!is.null(r$abort) && stage == "detect_shop" && !isFALSE(params$shop_fallback)) {
      shop = shop_fallback(r, templates, params, catch = catch)
      if (!is.null(shop)) {
        sc = rdu_shop_scores(r, templates, params)
        r$abort = NULL
        r$shop = shop
        r$throughput$shop_detection = "fallback"
        r$scores$shop_match_required = as.list(stats::setNames(sc$required, sc$shop))
        r$scores$shop_match_unique = as.list(stats::setNames(sc$unique, sc$shop))
      }
    }
    if (!is.null(r$abort)) {
      attr(r, "error") = sprintf("[%s] %s", stage, r$abort)
      # quality: status failed (for a complete run, see rdu_quality)
      if (is.null(until)) r = rdu_quality(r, params)
      break
    }
  }
  r
}

# Fallback for the shop detection: the shops of which a unique keyword is found (score <=
# match_tolerance_unique) or of which the required keywords score is just at the threshold (<=
# match_tolerance_required) are tried; the one with the most products with a price is chosen,
# with at least 3 products with a price. Returns the shop name, or NULL. (Trying all templates
# was tested: on receipts with a known shop, the template with the best extraction is the right
# shop in only 19% of the cases, since the templates are similar.)
shop_fallback = function(r, templates, params, catch = TRUE) {
  if (is.null(r$throughput$text_lines)) return(NULL)
  sc = rdu_shop_scores(r, templates, params)
  cand = sc$shop[sc$unique <= params$match_tolerance_unique | sc$required <= params$match_tolerance_required]
  best = NULL
  best_n = 2
  for (s in cand) {
    r2 = r
    r2$abort = NULL
    r2$shop = s
    r2 = rdu_run(r2, templates, params, from = "match_product_anchors", catch = catch)
    if (!is.null(attr(r2, "error"))) next
    t = r2$table_processed
    n = if (is.data.frame(t)) sum(!is.na(t$price) & !is.na(t$ln)) else 0
    if (n > best_n) {
      best = s
      best_n = n
    }
  }
  best
}

#' Shop detection scores
#'
#' Shop detection scores per template, as computed by [rdu_detect_shop()]. These can also be computed for receipts for which the shop detection failed (as long as [rdu_create_lines()] has been run), which is useful to fine-tune the templates.
#'
#' For each keyword, the distance is the fuzzy substring distance to the best matching text line. The `required` score of a shop is the mean distance of its `detect_shop_required` keywords; a shop is a candidate if this is smaller than `params$match_tolerance_required`. The `unique` score is the minimum distance of its `detect_shop_unique` keywords, where a distance of at most 10% of the keyword length (`params$match_tolerance_unique_rel`) counts as 0; it is also 0 if at least `params$brand_min_lines` (default 3) lines start with a word of `detect_shop_brand` (e.g. "AH" for product names such as "AH KWARK"). If the unique score is smaller than `params$match_tolerance_unique` for any shop, the candidates are restricted to those shops. For a shop with a matching unique keyword, the looser threshold `params$match_tolerance_required_unique` (by default twice `match_tolerance_required`) applies to the `required` score. Of the candidates, the one with the lowest `required` score is chosen (ties: the lowest `unique` score).
#'
#' @details With `detail = TRUE`, the column `score` is the distance as used in the scores (for `brand`, `dist` is the number of lines).
#'
#' @param r `rdu` object
#' @param templates the shop templates, see [rdu_read_templates()]
#' @param params the parameters object
#' @param detail return keyword-level details instead of the summary per shop?
#' @return a data.frame. For `detail = FALSE` one row per shop, sorted by the required score. For `detail = TRUE` one row per keyword, with the line number and text of the best matching line.
#' @export
rdu_shop_scores = function(r, templates, params, detail = FALSE) {
  txts = r$throughput$text_lines
  if (is.null(txts)) cli_abort("No text lines found. Run {.fun rdu_create_lines} first")
  det = shop_keyword_details(txts, templates, params)
  if (detail) return(det)
  res = shop_summary(det, params)
  res = res[order(res$required, res$unique), ]
  rownames(res) = NULL
  res
}
