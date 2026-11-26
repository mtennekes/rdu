# Quality indicators
#
# The decisive indicator is the sum check: when the net prices (plus deposits etc.) add up to the
# total paid, to the cent, the prices have almost certainly been read correctly. The other
# indicators do not predict this well (tested on a benchmark of 156 production receipts), but
# they tell where to look when the sum check fails or cannot be done.

# Estimated OCR error rate on known text: the fuzzy substring distance of the template keywords
# (shop detection keywords, product anchors and total keywords) to the best matching line,
# relative to their length (a keyword that is not found counts as all characters wrong)
known_text_error = function(txts, tp) {
  if (is.null(txts) || !length(txts) || is.null(tp)) return(NA_real_)
  kws = unique(c(unlist(tp$detect_shop_required), vapply(tp$product_anchors, function(a) a$text, character(1)),
                 tp$total_discount$text, tp$total_no_discount$text))
  kws = kws[!is.na(kws) & nchar(kws) > 0]
  if (!length(kws)) return(NA_real_)
  d = vapply(kws, function(k) min(fuzzy_substring_distance(txts, k, ignore_case = TRUE)), numeric(1))
  round(sum(pmin(d, nchar(kws))) / sum(nchar(kws)), 3)
}

# Prices that are certainly or very probably misread (e.g. "3,156,30" read as 3156.30):
# * more than twice the total paid (or the subtotal), while the other prices together are not (much)
#   higher than the total (otherwise the total itself is probably misread), or
# * at least 100 and more than 10 times the median price
price_outliers = function(price, totals) {
  p = price
  tot = suppressWarnings(max(totals, na.rm = TRUE))
  others = sum(p, na.rm = TRUE) - ifelse(is.na(p), 0, p)
  above_total = if (is.finite(tot)) !is.na(p) & p > 2 * tot & others <= 1.1 * tot else rep(FALSE, length(p))
  med = stats::median(p, na.rm = TRUE)
  extreme = !is.na(p) & p >= 100 & p > 10 * med
  above_total | extreme
}

#' Quality of the processing of a receipt
#'
#' Derives a quality status, the reasons for it, indicators and flags per product line. This is
#' done by [rdu_check_table()] (and by [rdu_run()] for receipts for which the processing
#' failed), and stored in `r$quality`.
#'
#' Status:
#' * `"verified"`: the sum of the net prices (plus deposits and other amounts that count for the
#'   total) equals the total paid, or the sum of the prices equals the subtotal, to the cent.
#'   The prices have almost certainly been read correctly (the product names are not checked).
#' * `"unverified"`: no total readable, but all products have a price. Spot check.
#' * `"check"`: the total is read but does not add up, or there are products without a price.
#'   Manual check.
#' * `"failed"`: the processing stopped (see `attr(r, "error")`).
#'
#' Reasons (`code`, with a `message`): `no_products`, `price_outlier` (a price more than twice the
#' total while the other prices add up to at most the total, or a price of at least 100 and more
#' than 10 times the median price: an OCR error), `prices_missing`, `total_missing`,
#' `total_mismatch` (the difference as an amount, with a hint: the product line with exactly that
#' amount, the product without a price, or based on the size of the difference), `subtotal_only` (only the
#' subtotal adds up, so the discounts are not verified), `total_alternative` (the total is taken
#' from another reading, e.g. the payment section), `shop_fallback`, `product_block_uncertain`,
#' `sign_fixed` (discount lines of which the minus sign was not read, confirmed by the total
#' discount on the receipt), `rows_realigned` (folded or bent receipt: amounts linked to their product row by position),
#' `calculated_values` (prices calculated or corrected, e.g. weight x price per kg, or the euro
#' sign read as a digit in a total), `unassigned_discount` and `ocr_quality`. Reasons such as
#' `calculated_values` can also apply to verified receipts.
#'
#' Flags per product line (`rows`): `no_price`, `price_outlier`, `price_calculated`, `price_low_conf` and
#' `name_low_conf` (OCR confidence below `params$quality$low_conf`, default 60).
#'
#' @param r `rdu` object
#' @param params the parameters object (optional: `params$quality$low_conf`)
#' @return an rdu object, with `r$quality`: a list with `status`, `reasons` (data.frame with
#'   `code` and `message`), `indicators` (a list) and `rows` (data.frame with `ln` and `flags`)
#' @export
rdu_quality = function(r, params = NULL) {
  low_conf = if (is.null(params$quality$low_conf)) 60 else params$quality$low_conf
  num = function(x) {
    x = suppressWarnings(as.numeric(unlist(x)))
    if (length(x)) x[1] else NA_real_
  }
  value = function(tot) if (is.data.frame(tot) && nrow(tot)) num(tot$value) else NA_real_
  reasons = list()
  add = function(code, message) reasons[[length(reasons) + 1]] <<- data.frame(code = code, message = message)

  tp = r$throughput
  tab = r$table_processed
  prods = if (is.data.frame(tab)) tab[!is.na(tab$ln), ] else NULL
  n = if (is.null(prods)) 0L else nrow(prods)
  n_no_price = if (is.null(prods)) 0L else sum(is.na(prods$price))
  td = value(r$total_discount)
  tnd = value(r$total_no_discount)
  diff = round(num(r$scores$total_diff), 2)
  diff_nd = round(num(r$scores$total_no_discount_diff), 2)
  ok_td = !is.na(diff) && abs(diff) < 0.005
  ok_tnd = !is.na(diff_nd) && abs(diff_nd) < 0.005

  # total: source and number of readings that agree
  alt = tp$total_alternatives
  src = if (is.na(td)) NA_character_ else "total line"
  readings = if (is.na(td)) 0L else 1L
  if (is.data.frame(alt) && nrow(alt) && !is.na(td)) {
    if (any(alt$chosen)) src = alt$source[alt$chosen][1]
    readings = sum(abs(alt$value - td) < 0.005) + if (any(alt$chosen)) 0L else 1L
  }

  # OCR
  o = tp$ocr_filter
  blk = if (!is.null(o) && !is.null(r$meta$ln_prod_start)) o[o$ln >= r$meta$ln_prod_start & o$ln <= r$meta$ln_prod_end, ] else NULL
  conf_mean = if (!is.null(blk) && nrow(blk)) round(mean(blk$conf, na.rm = TRUE), 1) else NA_real_
  low_share = if (!is.null(blk) && nrow(blk)) round(mean(blk$conf < low_conf, na.rm = TRUE), 3) else NA_real_
  kte = if (is.null(tp$known_text_error)) NA_real_ else tp$known_text_error

  # anchors
  an = tp$product_anchors
  anchors_found = if (is.data.frame(an)) sum(!is.na(an$ln)) else 0L
  anchors_n = if (is.data.frame(an)) nrow(an) else 0L
  anchor_dist = if (anchors_found) round(mean(an$dist, na.rm = TRUE), 2) else NA_real_
  no_start = is.data.frame(an) && all(is.na(an$ln_prod_start)) && any(!is.na(an$items_start))

  # per line
  lc = tp$line_conf
  calc = tp$prices_calculated
  outlier = if (n) price_outliers(prods$price, c(td, tnd)) else logical(0)
  rows = if (n) {
    cf = function(col) if (is.data.frame(lc) && nrow(lc)) lc[[col]][match(prods$ln, lc$ln)] else rep(NA_real_, n)
    fl = lapply(seq_len(n), function(i) c(if (is.na(prods$price[i])) "no_price",
                                         if (outlier[i]) "price_outlier",
                                         if (prods$ln[i] %in% calc) "price_calculated",
                                         if (!is.na(prods$price[i]) && !is.na(cf("conf_price")[i]) && cf("conf_price")[i] < low_conf) "price_low_conf",
                                         if (!is.na(cf("conf_product")[i]) && cf("conf_product")[i] < low_conf) "name_low_conf"))
    data.frame(ln = prods$ln, flags = vapply(fl, paste, character(1), collapse = ","),
               conf_product = round(cf("conf_product"), 1), conf_price = round(cf("conf_price"), 1))
  } else data.frame(ln = integer(), flags = character(), conf_product = numeric(), conf_price = numeric())
  names_low = if (n) round(mean(grepl("name_low_conf", rows$flags)), 3) else NA_real_
  unassigned = if (is.data.frame(tab)) sum(tab$discount[is.na(tab$ln)], na.rm = TRUE) else 0

  failed = !is.null(r$abort)
  if (failed) {
    status = "failed"
    add("failed", sub("^[a-z_]+: ", "", r$abort))
  } else {
    if (!n) add("no_products", "No products found")
    if (any(outlier)) add("price_outlier", sprintf("Price probably misread (more than twice the total, or far higher than the other prices): %s",
                                                   paste(sprintf("line %d (\"%s\") %.2f", prods$ln[outlier], prods$product[outlier], prods$price[outlier]), collapse = ", ")))
    if (n_no_price) add("prices_missing", sprintf("%d of %d products without a price", n_no_price, n))
    if (is.na(td) && is.na(tnd)) add("total_missing", "Total not readable: the prices cannot be checked")
    else if (is.na(td)) add("total_missing", "Total paid not readable (only the subtotal)")
    if (!ok_td && !ok_tnd) {
      d = if (!is.na(diff)) diff else diff_nd
      if (!is.na(d)) {
        hint = if (abs(d) < 1) "probably one misread digit" else if (abs(d) <= 5) "a misread price or a missed small item" else "probably a missing, extra or misread product"
        # sum too high: a product line with exactly the difference is probably not a product
        eq = if (d < 0 && n) which(!is.na(prods$price_net) & abs(prods$price_net + d) < 0.005) else integer(0)
        if (length(eq)) hint = sprintf("line %s (%s) has exactly this amount: probably not a product, or counted twice",
                                       paste(prods$ln[eq], collapse = ", "), paste0("\"", prods$product[eq], "\"", collapse = ", "))
        # sum too low and one product without a price: probably its price
        if (d > 0 && n_no_price == 1) {
          i = which(is.na(prods$price))
          hint = sprintf("line %d (\"%s\") has no price: with a price of %.2f the receipt adds up", prods$ln[i], prods$product[i], d)
        }
        add("total_mismatch", sprintf("Sum of the prices is %.2f %s than the %s on the receipt: %s", abs(d),
                                      if (d < 0) "higher" else "lower", if (!is.na(diff)) "total paid" else "subtotal", hint))
      }
    }
    if (ok_tnd && !ok_td) add("subtotal_only", "Only the subtotal adds up: the discounts are not verified")
    if (!is.na(src) && src != "total line") add("total_alternative", sprintf("Total paid taken from another reading (%s)", src))
    if (identical(tp$shop_detection, "fallback")) add("shop_fallback", "Shop detected by the fallback (shop keywords poorly readable)")
    if (isTRUE(tp$product_block_fallback) || no_start) add("product_block_uncertain", "Start of the product table not found (start at line 1)")
    else if (!is.na(anchor_dist) && anchor_dist >= 2) add("product_block_uncertain", "Product table anchors (headers, footer) poorly readable")
    n_calc = length(calc)
    if (n_calc || length(tp$euro_fix)) add("calculated_values", paste0(
      if (n_calc) sprintf("%d price(s) calculated or corrected (weight or quantity, one-digit correction)", n_calc),
      if (n_calc && length(tp$euro_fix)) "; ",
      if (length(tp$euro_fix)) "euro sign read as a digit in the total"))
    sf = tp$sign_fixed
    if (is.data.frame(sf) && nrow(sf)) add("sign_fixed", sprintf("Minus sign not read: %s used as discount (confirmed by the total discount on the receipt)",
                                                             paste(sprintf("line %d (\"%s\") %.2f", sf$ln, sf$product, sf$amount), collapse = ", ")))
    ra = tp$row_alignment
    n_realigned = if (is.data.frame(ra)) sum(ra$ln != ra$ln_ocr) else 0L
    if (n_realigned) add("rows_realigned", sprintf("Receipt folded or bent: %d amount(s) linked to their product row by position (shift up to %.1f lines)",
                                                n_realigned, max(abs(ra$shift)) / (if (is.null(tp$row_alignment_h)) NA else tp$row_alignment_h)))
    if (unassigned >= 0.005) add("unassigned_discount", sprintf("%.2f discount not assigned to products", unassigned))
    if ((!is.na(low_share) && low_share > 0.2) || (!is.na(kte) && kte > 0.1))
      add("ocr_quality", sprintf("Poor OCR: %s of the words in the product table with low confidence, %s errors in the known text (headers)",
                                 if (is.na(low_share)) "?" else paste0(round(100 * low_share), "%"),
                                 if (is.na(kte)) "?" else paste0(round(100 * kte), "%")))
    status = if (ok_td || ok_tnd) "verified" else if (n && !n_no_price && !any(outlier) && is.na(td) && is.na(tnd)) "unverified" else "check"
  }

  r$quality = list(
    status = status,
    reasons = if (length(reasons)) do.call(rbind, reasons) else data.frame(code = character(), message = character()),
    indicators = list(n_products = n, n_no_price = n_no_price,
                      total = td, total_source = src, total_readings = readings, subtotal = tnd,
                      total_diff = diff, total_no_discount_diff = diff_nd,
                      shop_fallback = identical(tp$shop_detection, "fallback"),
                      anchors_found = anchors_found, anchors = anchors_n, anchor_dist = anchor_dist,
                      product_block_fallback = isTRUE(tp$product_block_fallback),
                      rows_realigned = if (is.data.frame(tp$row_alignment)) sum(tp$row_alignment$ln != tp$row_alignment$ln_ocr) else 0L,
                      n_prices_calculated = length(calc),
                      n_sign_fixed = if (is.data.frame(tp$sign_fixed)) nrow(tp$sign_fixed) else 0L, euro_fix = length(tp$euro_fix) > 0,
                      unassigned_discount = round(unassigned, 2),
                      ocr_conf_mean = conf_mean, ocr_low_conf_share = low_share,
                      known_text_error = kte, names_low_conf_share = names_low),
    rows = rows)
  r
}
