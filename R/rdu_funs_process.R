#' Filter on characters per line
#'
#' Remove the OCR words of which the text size, expressed as the number of characters that would fit on one line (cpl: the image width divided by the width per character), is outside the range `params$chars_per_line$max` - `params$chars_per_line$min`.
#'
#' @param r `rdu` object
#' @param params the parameters object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_filter_cpl = function(r, params) {
  if ("abort" %in% names(r)) return(r)

  #width, df, template) {
  ##### step 2: compute cpl (characters per line) and filter on it

  width = r$meta$image_dim[2]

  ocr = r$ocr

  ocr$cpl = width / (ocr$width / nchar(ocr$text))

  df = ocr %>%
    mutate(too_large = cpl < params$chars_per_line$max,
           too_small = cpl > params$chars_per_line$min)

  cpl_too_small = round(sum(df$too_small) / nrow(df), 3)
  cpl_too_large = round(sum(df$too_large) / nrow(df), 3)

  df = df %>%
    filter(!too_large, !too_small) %>%
    mutate(too_large = NULL, too_small = NULL)


  r$throughput$ocr_filter = df


  if (nrow(df) < 2) {
    r$abort = "filter_cpl: ocr data contains 0 or 1 rows"
    return(r)
  }

  r$scores = c(r$scores, list(cpl_too_small = cpl_too_small,
                              cpl_too_large = cpl_too_large))
  r
}

# Not used anymore: now the cpl is calculated for general upper and lowerbound (du_params) instead of per shop.
# Why? In order to detect the shop, this filter should ideally already be applied. It is possible, because there is hardly any differences between supermarkts

# # Compute
# rdu_filter_cpl2 = function(r, templates) {
#   #width, df, template) {
#   ##### step 2: compute cpl (characters per line) and filter on it
#
#   width = r$meta$image_dim[2]
#
#   r$ocr$cpl = width / (r$ocr$width / nchar(r$ocr$text))
#
#   # determine median cpl
#   cpl_peak = round(find_kde_peak(r$ocr$cpl)$peak_x, 3)
#
#   # shop template
#   tp = templates[[r$shop]]
#
#   # indicator: cpl correction: should be close to 1
#   cpl_peak_rel = round(cpl_peak / tp$chars_per_line$std, 3)
#
#   df = r$ocr %>%
#     mutate(too_large = cpl < tp$chars_per_line$max,
#            too_small = cpl > tp$chars_per_line$min)
#
#   cpl_too_small = round(sum(df$too_small) / nrow(df), 3)
#   cpl_too_large = round(sum(df$too_large) / nrow(df), 3)
#
#   df = df %>%
#     filter(!too_large, !too_small)
#
#   r$throughput$ocr_filter = df
#   r$scores = c(r$scores, list(cpl_peak = cpl_peak,          # cpl peak (ab)
#                   cpl_peak_rel = cpl_peak_rel, # cpl peak (rel w.r.t. template std cpl)
#                   cpl_too_small = cpl_too_small,
#                   cpl_too_large = cpl_too_large))
#
#   r
# }

#' Compute line numbers
#'
#' Compute line numbers
#'
#' @param r `rdu` object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_compute_line_numbers = function(r) {
  if ("abort" %in% names(r)) return(r)

  ocr = r$throughput$ocr_filter
  # use ocr line numbers (for the time being)

  if (all(c("block_num", "par_num") %in% names(ocr))) {
    ocr$lns_unique = ocr$block_num * 1e6 + ocr$par_num * 1e3 + ocr$line_num

    # make sure line numbers are 1, 2, ...
    ocr$ln = as.integer(factor(ocr$lns_unique))
    ocr$lns_unique = NULL
  } else {
    ocr_ln = ocr$line_num
  }


  r$throughput$ocr_filter = ocr
  r
}

#' Create lines
#'
#' Create lines
#'
#' @param r `rdu` object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_create_lines = function(r) {
  if ("abort" %in% names(r)) return(r)

  ocr = r$throughput$ocr_filter
  if (!"ln" %in% names(ocr)) cli_warn("Line numbers couldn't be generated because the column {.str ln} is missing. Run {.fun rdu_compute_line_numbers} first")

  text_per_line = split(ocr$text, ocr$ln)
  r$throughput$text_lines = unname(sapply(text_per_line, paste, collapse = " "))
  r
}

# Keyword details for the shop detection, per shop and keyword (data.frame with shop, type,
# keyword, dist, score, ln, line):
# * required (detect_shop_required): fuzzy substring distance to the best matching line. The
#   required score of a shop is the mean. (Leaving out the worst keyword, e.g. an unreadable
#   column header, was tested: it leads to wrong shops, since the remaining keywords are too
#   general, e.g. Plus "Bedrag" and "Totaal", Lidl "EUR" and "art".)
# * unique (detect_shop_unique): distance of the best matching line; a distance of at most
#   10% of the keyword length (params$match_tolerance_unique_rel) counts as 0 (e.g. "Daar houder"
#   for "Daar houden").
# * brand (detect_shop_brand): number of lines (ln column) that start with this word, e.g.
#   product names such as "AH KWARK"; at least params$brand_min_lines (default 3) lines count as
#   a unique keyword match (score 0). The word must match exactly (case sensitive), so a single
#   OCR error does not count.
shop_keyword_details = function(txts, templates, params) {
  rel = if (is.null(params$match_tolerance_unique_rel)) 0.1 else params$match_tolerance_unique_rel
  brand_min = if (is.null(params$brand_min_lines)) 3 else params$brand_min_lines
  kw_df = function(kw, shop, type) {
    kw = unlist(kw)
    if (!length(kw)) return(NULL)
    do.call(rbind, lapply(kw, function(k) {
      if (type == "brand") {
        n = sum(grepl(paste0("^\\W*([0-9]+\\s*[xX]?\\s+)?", k, "\\s"), txts))
        return(data.frame(shop = shop, type = type, keyword = k, dist = n, score = if (n >= brand_min) 0 else Inf,
                          ln = NA_integer_, line = sprintf("%d lines", n)))
      }
      d = fuzzy_substring_distance(txts, k)
      i = which.min(d)
      sc = d[i]
      if (type == "unique" && d[i] <= floor(nchar(k) * rel)) sc = 0
      data.frame(shop = shop, type = type, keyword = k, dist = d[i], score = sc, ln = i, line = txts[i])
    }))
  }
  do.call(rbind, lapply(names(templates), function(shop) {
    tp = templates[[shop]]
    rbind(kw_df(tp$detect_shop_required, shop, "required"),
          kw_df(tp$detect_shop_unique, shop, "unique"),
          kw_df(tp$detect_shop_brand, shop, "brand"))
  }))
}

# Summary per shop of shop_keyword_details: required and unique score (see there)
shop_summary = function(det, params) {
  if (is.null(det) || !nrow(det)) return(data.frame(shop = character(), required = numeric(), required_ok = logical(), unique = numeric(), unique_ok = logical()))
  shops = unique(det$shop)
  res = do.call(rbind, lapply(shops, function(shop) {
    req = det$score[det$shop == shop & det$type == "required"]
    uni = det$score[det$shop == shop & det$type %in% c("unique", "brand")]
    req = if (length(req)) mean(req) else Inf
    uni = if (length(uni)) min(uni) else Inf
    data.frame(shop = shop, required = round(req, 2), unique = uni)
  }))
  res$unique_ok = res$unique < params$match_tolerance_unique
  res$required_ok = res$required < params$match_tolerance_required |
    (res$unique_ok & res$required < tolerance_required_unique(params))
  res[, c("shop", "required", "required_ok", "unique", "unique_ok")]
}

#' Detect shop
#'
#' Detect shop
#'
#' @param r `rdu` object
#' @param templates the shop templates
#' @param params the parameters object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_detect_shop = function(r, templates, params) {
  if ("abort" %in% names(r)) return(r)
  if (!is.na(r$shop)) return(r)

  txts = r$throughput$text_lines

  # keyword scores per shop (see shop_keyword_details): x = required score, y = unique score
  det = shop_keyword_details(txts, templates, params)
  sm = shop_summary(det, params)
  x = stats::setNames(sm$required, sm$shop)
  y = stats::setNames(sm$unique, sm$shop)

  x_pool = names(x)[x < params$match_tolerance_required]
  y_pool = names(y)[y < params$match_tolerance_unique]

  # if a unique keyword is found, a looser threshold for the required keywords is used for that shop
  # (the OCR of e.g. the column headers is often poor)
  x_pool = union(x_pool, intersect(y_pool, names(x)[x < tolerance_required_unique(params)]))

  # best: lowest required score, ties: lowest unique score
  best_of = function(shops) shops[order(x[shops], y[shops])][1]
  if (!length(x_pool)) {
    r$abort = "detect shop: keywords of detect_shop_required didn't meet the threshold match_tolerance_required"
    return(r)
  } else if (length(y_pool)) {
    if (!length(intersect(x_pool, y_pool))) {
      r$abort = "detect shop: keywords of detect_shop_unique found, but for the corresponding shop(s) the keywords of detect_shop_required didn't meet the threshold match_tolerance_required"
      return(r)
    }
    shop = best_of(intersect(x_pool, y_pool))
  } else {
    shop = best_of(x_pool)
  }

  kw_dist = function(type) lapply(stats::setNames(names(templates), names(templates)), function(s) {
    d = det[det$shop == s & det$type == type, ]
    stats::setNames(d$dist, d$keyword)
  })
  r$throughput$detect_required = kw_dist("required")
  r$throughput$detect_unique = kw_dist("unique")

  r$scores$shop_match_required = as.list(x)
  r$scores$shop_match_unique = as.list(y)

  r$shop = shop

  r
}

#' Match product anchors
#'
#' Match product anchors
#'
#' @param r `rdu` object
#' @param templates the shop templates
#' @param params the parameters object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_match_product_anchors = function(r, templates, params) {
  if ("abort" %in% names(r)) return(r)

  # anchor_tolerance parameter: the string dist threshold: every match below is considered successfull

  # shop template
  tp = templates[[r$shop]]

  kw = tp$product_anchors

  # all lines that match (at most 5 per anchor, best first): candidates for rdu_get_product_lines
  cands = list()
  kw = lapply(kw, function(kwi) {
    # use fuzzy substring machting: e.g. "OMSCHRIJVING" is almost a substring in the line "OMSCHRI JVING %$#T^#$"
    fsd = fuzzy_substring_distance(r$throughput$text_lines, kwi$text, ignore_case = TRUE)
    i = which.min(fsd)
    tol = kw_tolerance(kwi$text, params$anchor_tolerance)
    if (fsd[i] <= tol) {
      kwi$ln = i
      kwi$dist = min(fsd)
      ok = which(fsd <= tol)
      ok = utils::head(ok[order(fsd[ok], ok)], 5)
      cands[[length(cands) + 1]] <<- data.frame(text = kwi$text, ln = ok, dist = fsd[ok],
        offset = if (!is.null(kwi$items_start)) kwi$items_start else kwi$items_end,
        type = if (!is.null(kwi$items_start)) "start" else "end")
    }
    kwi
  })
  r$throughput$product_anchor_candidates = if (length(cands)) do.call(rbind, cands) else NULL

  kw_df = bind_rows(kw)

  # in case there are no keywords that mark the end or start (like Jumbo-kort), set it to NA (and consider the start line 1 in rdu_get_product_lines)
  if (!("items_start" %in% names(kw_df))) kw_df$items_start = NA_integer_
  if (!("items_end" %in% names(kw_df))) kw_df$items_end = NA_integer_
  # none of the anchors matched
  if (!("ln" %in% names(kw_df))) kw_df$ln = NA_integer_
  if (!("dist" %in% names(kw_df))) kw_df$dist = NA_real_

  kw_df = kw_df %>%
    mutate(ln_prod_start = ln + items_start,
           ln_prod_end = ln + items_end)

  r$throughput$product_anchors = kw_df
  r
}



#' Get product lines
#'
#' Get product lines
#'
#' @param r `rdu` object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_get_product_lines = function(r) {
  if ("abort" %in% names(r)) return(r)

  lns = r$throughput$text_lines

  if (all(is.na(r$throughput$product_anchors$ln_prod_end))) {
    r$abort = "get_product_lines: product block cannot be found because no keywords found that indicate the end"
    return(r)
  }

  cand = r$throughput$product_anchor_candidates
  if (!is.null(cand)) {
    # start: the first line after the best match of the start anchors (1 if none). End: per end
    # anchor its best match that is not above the start; the first of these. So an end anchor
    # that matches a line above the products (e.g. "Aantal" for "Plastic draagtas") is not used.
    # If the block has no price at all, the start anchor is probably wrong (e.g. "Aant" matching
    # a line below the products): start 1 is used instead, if that block has prices.
    has_price = grepl("[0-9][.,] ?[0-9]{2}", lns)
    pa = r$throughput$product_anchors
    en = cand[cand$type == "end", ]
    # a line that matches a longer anchor that contains this one at least as well (e.g.
    # "Subtotaal" for the anchor "Totaal") is a match of that longer anchor only
    longer = vapply(seq_len(nrow(en)), function(i) {
      any(cand$ln == en$ln[i] & cand$dist <= en$dist[i] & nchar(cand$text) > nchar(en$text[i]) &
            grepl(tolower(en$text[i]), tolower(cand$text), fixed = TRUE))
    }, logical(1))
    en = en[!longer, ]
    en$e = en$ln + en$offset
    en = en[order(en$dist, en$e), ]
    first_end = function(s) {
      ok = en[en$e >= s & en$e <= length(lns), ]
      if (!nrow(ok)) return(NA)
      min(ok$e[!duplicated(ok$text)])
    }
    start = if (all(is.na(pa$ln_prod_start))) 1 else min(pa$ln_prod_start, na.rm = TRUE)
    # column headers split over two lines (e.g. a folded receipt: "BEDRAG" one line above
    # "OMSCHRIJVING"): the products start after the last of them
    if (start > 1) {
      s2 = pa$ln_prod_start[!is.na(pa$ln_prod_start) & pa$ln_prod_start <= start + 1]
      start = max(s2)
    }
    end = first_end(start)
    if (start > 1 && (is.na(end) || !any(has_price[start:end]))) {
      end1 = first_end(1)
      if (!is.na(end1) && any(has_price[1:end1])) {
        start = 1
        end = end1
        r$throughput$product_block_fallback = TRUE
      }
    }
    if (is.na(end)) end = min(pa$ln_prod_end, na.rm = TRUE)
  } else {
    start = if (all(is.na(r$throughput$product_anchors$ln_prod_start))) 1 else min(r$throughput$product_anchors$ln_prod_start, na.rm = TRUE)
    end = min(r$throughput$product_anchors$ln_prod_end, na.rm = TRUE)
  }


  r$meta$ln_prod_start = start
  r$meta$ln_prod_end = end

  if (start > end) {
    r$abort = "get_product_lines: product block cannot be found because start and end line numbers are not correct"
    return(r)
  }
  r$throughput$text_lines_prod = lns[start:end]
  r
}


#' Extract table
#'
#' Extract the product lines (product and price), the discounts and the totals.
#'
#' Folded or bent receipts: the amounts can be shifted vertically with respect to the product
#' names, so that an OCR line combines a product with the amount of another one. The amounts are
#' then linked to the product rows by their vertical position (the shift is estimated per receipt
#' and may vary along it); see `r$throughput$row_alignment`. This can be switched off with
#' `params$realign_rows: false`.
#'
#' Template fields for discounts:
#' * `discount`: inline discounts in the product block. `text`: one or more keywords; `method`:
#'   `"subtract"` (discount line below the product; lines with a negative amount are discount
#'   lines as well), `"nextline"` (the price is on the next line), `"link"` (a marker such as
#'   the AH "B" for products with a discount in the discount block) or `"none"`.
#' * `discount_block` (optional): the discount lines between the subtotal and the total, e.g.
#'   Plus "1X ACTIE AVOCADO -0,48" or AH "BONUS AHNECTARINE -1,10". `discount`: keywords of
#'   discount lines (lines with a negative amount are discount lines as well); `ignore`: keywords
#'   of lines to ignore (e.g. "JOUW VOORDEEL"); `end`: keywords of the line where the block ends
#'   (by default the total); lines with an amount between that line and the total (e.g. AH
#'   "KOOPZEGELS") are included in the total check. Other lines with an amount (e.g. Plus
#'   "PLUSPunten") are not discounts, but are included in the total check.
#' * `skip`: lines that are not products. With `in_total: true` (e.g. STATIEGELD), the amount is
#'   included in the total check (negative for returns). With `ignore_case: true`, the text is
#'   matched case insensitive.
#'
#' Other template fields:
#' * `layout` (optional): typical positions of the price column (`price_right`, right edge), the
#'   product names (`product_left`) and the product anchors (`anchors`, left edges), see
#'   [rdu_calibrate_layout()]. With these, the columns are aligned per receipt: shift, scale and
#'   rotation of the photo are estimated from the price column, the product names and the column
#'   headers and footer. The estimate is stored in `r$meta$layout`.
#' * `total_discount$alternatives` (optional): other readings of the total paid, used when the
#'   total cannot be read, or when at least two of them agree on another amount. Each has a
#'   `text`, and optionally `unit` (e.g. `"EUR"`: the amount is followed by it), `sum` (the sum of
#'   the last two amounts, e.g. the VAT summary "TOTAAL 16,28 1,46") and `after` (only lines
#'   after this text). `total_discount$discount_total` (optional): the keyword of the total
#'   discount (e.g. AH "VOORDEEL"): the subtotal minus this amount is another reading. The
#'   readings are stored in `r$throughput$total_alternatives`.
#'
#' Quantity lines ("0,612 kg X 2,25€/kg", "2 X 1,99") are merged with the product line above them;
#' lines without a readable price and without a word of 4 or more letters (OCR noise) are
#' removed. A line with a readable price and a word of 4 or more letters in the product column is
#' a product, also if its name does not start at the product column (start not read). Notes such
#' as "INCL.HEF.SUP 0,01" (sugar tax, included in the price above) are skipped. A skip keyword
#' only skips a line with a readable price if it matches well (at most 1 character off), so that
#' e.g. "WENSKAART" is not taken for "BONUSKAART".
#'
#' The discounts are linked to the products in [rdu_process_table()].
#'
#' @param r `rdu` object
#' @param templates the shop templates
#' @param params the parameters object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_extract_table = function(r, templates, params) {
  if ("abort" %in% names(r)) return(r)

  # shop template
  tp = templates[[r$shop]]

  # column alignment (shift, scale and rotation of the receipt), if the template has a layout
  # field: x positions are converted to template coordinates (see estimate_layout)
  layout = estimate_layout(r, tp)
  r$meta$layout = if (layout$n > 0) layout
  if (layout$n == 0) layout = NULL

  # folded or bent receipts: amounts shifted with respect to the product names are moved to
  # their product row (see realign_rows)
  if (!isFALSE(params$realign_rows)) r = realign_rows(r, tp, params, layout)

  x_prod_from = tp$products$from
  x_prod_to = tp$products$to

  x_price_from = tp$prices$from
  x_price_to = tp$prices$to

  start = r$meta$ln_prod_start
  end = r$meta$ln_prod_end

  dm = r$meta$image_dim

  # subset product block (line numbers)
  # derive variables
  df = r$throughput$ocr_filter %>%
    filter(ln >= start, ln <= end)
  df = df %>%
    mutate(x = layout_x(df, dm, layout),
           text_num = convert_to_numeric(text),
           nchar = nchar(text))



  # all text lines (products, but also other text lines)
  df_txt = df %>%
    subset_df(x_prod_from - params$products_pos_diff, x_prod_to) %>%
    group_by(ln) %>%
    reframe(x = min(x)) %>%
    ungroup() %>%
    filter(abs(x - x_prod_from) <= params$products_pos_diff)
  lns_text = df_txt$ln
  tdf_all = create_lines(subset_df(df, x_prod_from - params$products_pos_diff, x_prod_to, lns_text))

  # amounts in the price column (all lines)
  # (words that start just after the column are included: the second part of a price that the
  # OCR split, e.g. "5" "89")
  tdf_price_all = df %>%
    subset_df(x_price_from - params$price_pos_diff, x_price_to + 0.03) %>%
    create_price_lines()

  # filter out 'skip' keywords
  # skip entries with in_total: true (e.g. STATIEGELD) are not products, but their amounts are
  # included in the total (see rdu_check_table)
  skip_lns = integer(0)
  skip_in_total = integer(0)
  for (ts in tp$skip) {
    d = fuzzy_substring_distance(tdf_all$text, ts$text, ignore_case = isTRUE(ts$ignore_case))
    # a product with a similar name (e.g. "WENSKAART" for "BONUSKAART"): a line with a readable
    # amount is only skipped if it matches well (unless its amount counts for the total)
    priced = tdf_all$ln %in% tdf_price_all$ln[!is.na(edit_price_vec(tdf_price_all$text))]
    l = tdf_all$ln[d <= kw_tolerance(ts$text, params$skip_tolerance) & (d <= 1 | !priced | isTRUE(ts$in_total))]
    skip_lns = c(skip_lns, l)
    if (isTRUE(ts$in_total)) skip_in_total = c(skip_in_total, l)
  }
  # notes (e.g. "INCL.HEF.SUP 0,01": sugar tax, included in the price of the product above)
  skip_lns = c(skip_lns, tdf_all$ln[grepl("^\\W*(nl\\W*)?incl\\b", tdf_all$text, ignore.case = TRUE, perl = TRUE)])
  # quantity lines (e.g. "2 X 0,10", or "0,10 0,20": unit price and amount) directly below a
  # skipped line are skipped as well; these can start in the price column (so all lines)
  tl_all = r$throughput$text_lines
  qty_lns = union(tdf_all$ln[is_quantity_line(tdf_all$text)], which(is_quantity_line(tl_all)))
  qty_after = intersect(qty_lns, skip_lns + 1L)
  skip_in_total = unique(c(skip_in_total, intersect(qty_after, skip_in_total + 1L)))
  skip_lns = unique(c(skip_lns, qty_after))

  # OCR confidence per line (quality indicators, see rdu_quality): the mean confidence of the
  # words in the product column and the lowest confidence of the words with a digit in the price
  # column
  conf_of = function(d, f) vapply(split(d$conf, d$ln), f, numeric(1))
  dp = subset_df(df, x_prod_from - params$products_pos_diff, x_prod_to)
  dq = subset_df(df, x_price_from - params$price_pos_diff, x_price_to + 0.03)
  dq = dq[grepl("[0-9]", dq$text), ]
  cp = conf_of(dp, mean)
  cq = conf_of(dq, min)
  lc = sort(unique(as.integer(c(names(cp), names(cq)))))
  line_conf = data.frame(ln = lc, conf_product = unname(cp[as.character(lc)]), conf_price = unname(cq[as.character(lc)]))

  # inline discount lines: lines (not skipped) with a discount keyword (template discount$text,
  # one or more keywords; matched case insensitive to the text line, of which the first word should
  # be near discount$from), or with a negative amount
  lns_discount = integer(0)
  lns_discounted_prods = integer(0)
  tdf_desc = tdf_all # descriptions of the discount lines (for linking)
  if (tp$discount$method %in% c("subtract", "nextline")) {
    cand = tdf_all[!(tdf_all$ln %in% skip_lns), ]
    first_x = df_txt$x[match(cand$ln, df_txt$ln)]
    kw_match = vapply(cand$text, match_any, logical(1), kws = tp$discount$text, tol = params$discount_tolerance)
    lns_discount = cand$ln[kw_match & abs(first_x - tp$discount$from) <= params$discount_pos_diff]
    if (tp$discount$method == "subtract") {
      neg = tdf_price_all$ln[grepl("-\\s*[^0-9\\s]?\\s*[0-9]", tdf_price_all$text, perl = TRUE)]
      lns_discount = union(lns_discount, intersect(neg, cand$ln))
      # indented discount lines (e.g. Lidl "    Lidl Plus korting   -1,80"): their first word is
      # not near the start of the product column, so they are not text lines; lines with a
      # discount keyword and a negative amount are discount lines nonetheless
      ind = setdiff(unique(df$ln[df$x >= x_prod_from - params$products_pos_diff & df$x <= x_prod_to]), c(tdf_all$ln, skip_lns))
      ind = intersect(ind, neg)
      if (length(ind)) {
        tdf_ind = create_lines(subset_df(df, x_prod_from - params$products_pos_diff, x_prod_to, ind))
        tdf_ind = tdf_ind[vapply(tdf_ind$text, match_any, logical(1), kws = tp$discount$text, tol = params$discount_tolerance), ]
        lns_discount = union(lns_discount, tdf_ind$ln)
        tdf_desc = rbind(tdf_desc, tdf_ind[, names(tdf_desc)])
      }
    }
  } else if (tp$discount$method == "link") {
    # marker (e.g. "B") of discounted products: a single word, so a reduced tolerance
    kw = tolower(tp$discount$text)
    d = stringdist::stringdist(tolower(df$text), kw)
    lns_discounted_prods = unique(df$ln[d <= kw_tolerance(kw, params$discount_tolerance) & abs(df$x - tp$discount$from) <= params$discount_pos_diff])
  }

  # the amount of a discount line can be on the next line (e.g. Hoogvliet "KORTING STARBERRY
  # AARDBEIEN" / "-0,90"): a discount line without an amount takes the amount of the next line, if
  # that line has no text in the product column
  lns_discount_next = integer(0)
  if (tp$discount$method == "subtract") {
    has_amount = tdf_price_all$ln[!is.na(edit_price_vec(tdf_price_all$text))]
    for (l in setdiff(lns_discount, has_amount)) {
      if ((l + 1L) %in% has_amount && !((l + 1L) %in% c(tdf_all$ln, skip_lns, lns_discount))) lns_discount_next = c(lns_discount_next, l + 1L)
    }
  }

  tdf_product = tdf_all %>%
    filter(!(ln %in% c(skip_lns, lns_discount))) %>%
    rename("product" = "text")

  # amounts of skipped lines that count for the total (if a line and its quantity line below it both have an amount, the last one is used)
  tdf_skipped = tdf_price_all %>%
    filter(ln %in% skip_in_total) %>%
    # (negative amounts, e.g. returned deposit "R STATIEGELD -2,85", reduce the total)
    mutate(group = cumsum(!(ln %in% qty_after & (ln - 1L) %in% ln)),
           price = edit_price_vec(text) * ifelse(grepl("-\\s*[^0-9\\s]?\\s*[0-9]", text), -1, 1)) %>%
    filter(!is.na(price)) %>%
    group_by(group) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    select(ln, text, price)
  # quantity x unit price check (e.g. Hoogvliet "108 Kooppunten 0,01 1,98": 1,08)
  if (nrow(tdf_skipped)) tdf_skipped$price = fix_price_qty(tdf_skipped$price, r$throughput$text_lines[tdf_skipped$ln])

  # (method nextline: the price is on the discount line, e.g. Spar "Actieprijs 5,98")
  tdf_price = tdf_price_all %>%
    filter(!(ln %in% c(skip_lns, if (tp$discount$method == "subtract") c(lns_discount, lns_discount_next)))) %>%
    rename("price" = "text")

  # inline discounts: linked to a product by name (strong match only), otherwise to the
  # preceding product line with a price
  priced_prods = intersect(tdf_product$ln, tdf_price$ln)
  tdf_discount = df %>%
    subset_df(x_price_from - params$discount_pos_diff, x_price_to, lnset = c(lns_discount, lns_discount_next)) %>%
    create_price_lines()
  tdf_discount$ln[tdf_discount$ln %in% lns_discount_next] = tdf_discount$ln[tdf_discount$ln %in% lns_discount_next] - 1L
  if (nrow(tdf_discount)) {
    # a discount cannot be larger than the price: if the product found has a lower price (e.g. a
    # voucher line "WBON BEN&JERRY 0,00" for "GRATIS BEN&JERRY'S -7,49"), the nearest preceding
    # product with a price that is high enough is taken
    pp = edit_price_vec(tdf_price$price[match(priced_prods, tdf_price$ln)])
    amount = edit_price_vec(tdf_discount$text, keep_0 = TRUE)
    ln_src = tdf_discount$ln
    tdf_discount$ln = vapply(seq_len(nrow(tdf_discount)), function(k) {
      l = tdf_discount$ln[k]
      desc = tdf_desc$text[tdf_desc$ln == l]
      i = link_discount(desc, tdf_product$product, max_rel = 0.15)
      target = if (length(i) == 1) tdf_product$ln[i] else {
        p = priced_prods[priced_prods < l]
        if (length(p)) max(p) else l - 1L
      }
      a = amount[k]
      pt = pp[match(target, priced_prods)]
      if (!is.na(a) && !is.na(pt) && pt < a - 0.005) {
        alt = priced_prods[priced_prods < l & !is.na(pp) & pp >= a - 0.005]
        if (length(alt)) target = max(alt)
      }
      as.integer(target)
    }, integer(1))
    # links of the inline discount lines to their products (shown by plot.rdu)
    discount_links = data.frame(ln = ln_src, ln_product = tdf_discount$ln, amount = amount)
  } else {
    discount_links = NULL
  }
  tdf_discount = tdf_discount %>%
    group_by(ln) %>%
    summarise(discount = sprintf("%.2f", sum(edit_price_vec(text, keep_0 = TRUE)))) %>%
    ungroup()

  if (tp$discount$method == "nextline") {
    tdf3 = tdf_product
    tdf3$price = ""

    # find the price number one line about the next product line
    # e.g.
    # 1 APPELS
    # 2 aanbieding      2,99
    # 3 BANANEN         1,99
    # Line 1 in tdf_product should correspond to line 2 for the prices

    # (the last line with a price before the next product line, so that skipped lines in
    # between, e.g. "Statiegeld 0.15 0.30", are passed over)
    lns = c(tdf3$ln, end+1L)
    lns_match = vapply(head(lns, -1), function(l) {
      nxt = lns[which(lns > l)[1]]
      cand = tdf_price$ln[tdf_price$ln >= l & tdf_price$ln < nxt & !is.na(edit_price_vec(tdf_price$price))]
      if (length(cand)) max(cand) else nxt - 1L
    }, integer(1))

    tdf_price2 = tdf_price %>%
      filter(ln %in% lns_match)

    tdf3$price[match(tdf_price2$ln, lns_match)] = tdf_price2$price
    tdf3$discount = 0
  } else {
    tdf3 = tdf_product %>%
      left_join(tdf_price, by = "ln") %>%
      left_join(tdf_discount %>% mutate(.matched = TRUE), by = "ln") %>%
      mutate(discount = ifelse(is.na(.matched), 0, discount)) %>%
      select(-.matched)

    # quantity lines, e.g. "2 X 1,99   3,98" or "0,680 kg x 1,49 EUR" below the product name:
    # the price belongs to the preceding product line (if that one has no price)
    tdf3 = merge_quantity_lines(tdf3)

    # quantity lines of which the quantity was not read (e.g. "2 X 5,99  11,98" read as
    # "5,99  11,98": the narrow "2" and "X" are removed by rdu_filter_cpl): an amount on a line
    # without product text, of which the text left of the price column is only a number, belongs
    # to the product line directly above it (if that one has no price)
    orphan = setdiff(tdf_price$ln, c(tdf3$ln, quantity_lines_of(tdf3)))
    added = list()
    for (l in orphan) {
      lt = df$text[df$ln == l & df$x < x_price_from - params$price_pos_diff]
      i = which(tdf3$ln == l - 1L)
      if (length(i) == 1 && is.na(edit_price_vec(tdf3$price[i])) && length(lt) && is_quantity_line(paste(lt, collapse = " "))) {
        tdf3$price[i] = tdf_price$price[tdf_price$ln == l]
        ql = attr(tdf3, "quantity_lines")
        attr(tdf3, "quantity_lines") = rbind(ql, data.frame(ln = l - 1L, ln_qty = l))
      } else if (!is.na(edit_price_vec(tdf_price$price[tdf_price$ln == l][1]))) {
        # product name of which the start was not read (e.g. "GELE CURRY PASTA" read as "PASTA"),
        # so it does not start at the product column: a line with a readable amount and a word
        # of 4 or more letters in the product column is a product as well
        lp = df[df$ln == l & df$x >= x_prod_from - params$products_pos_diff & df$x < x_prod_to, ]
        lp = lp[order(lp$x), ]
        txt = paste(lp$text, collapse = " ")
        if (nrow(lp) && grepl("[[:alpha:]]{4}", txt) && !is_quantity_line(txt)) {
          added[[length(added) + 1]] = data.frame(ln = l, product = txt, price = tdf_price$price[tdf_price$ln == l][1], discount = "0")
        }
      }
    }
    if (length(added)) {
      ql = attr(tdf3, "quantity_lines")
      nw = do.call(rbind, added)
      if (is.numeric(tdf3$discount)) nw$discount = 0
      tdf3 = rbind(tdf3, nw[, names(tdf3)])
      tdf3 = tdf3[order(tdf3$ln), ]
      attr(tdf3, "quantity_lines") = ql
    }
  }
  quantity_lines = attr(tdf3, "quantity_lines")
  attr(tdf3, "quantity_lines") = NULL

  # OCR noise: lines without a readable price and without a word of 4 or more letters (e.g.
  # "LEE ET Oe", "ade") are not products
  noise = is.na(edit_price_vec(tdf3$price)) & !grepl("[[:alpha:]]{4}", tdf3$product) & is.na(quantity_amount(tdf3$product))
  tdf3 = tdf3[!noise, ]


  # needed to find discounts blocks and totals
  df_all = r$throughput$ocr_filter
  df_all = df_all %>%
    mutate(x = layout_x(df_all, dm, layout),
           text_num = convert_to_numeric(text),
           nchar = nchar(text))


  # totals: only after the start of the product block
  df_all$xr = layout_x(df_all, dm, layout, right = TRUE)
  min_ln = r$meta$ln_prod_start

  # total price (no discount)
  if ("total_no_discount" %in% names(tp)) {
    tnd = find_total(df_all, tp$total_no_discount, params, min_ln = min_ln, exclude = tp$total_discount$text, first = TRUE)
    ln_tnd = tnd$ln
    df_tnd = tnd$df
  } else {
    ln_tnd = numeric(0)
    df_tnd = NULL
  }

  # total price (discount): lines that match the total without discount keyword better are skipped
  # (not if it was specified in rdu_init)
  td_read = identical(is.na(r$total_discount), TRUE)
  if (td_read) {
    td = find_total(df_all, tp$total_discount, params, min_ln = min_ln, exclude = tp$total_no_discount$text)
    ln_td = td$ln
    df_td = td$df

    r$total_no_discount = df_tnd
    r$total_discount = df_td
  } else {
    ln_td = NA
  }

  # discount block: the lines between the subtotal (or the end of the product block) and the total
  if (!is.null(tp$discount_block)) {
    # (some receipts have a second subtotal after the discounts, e.g. AH: subtotal lines in the
    # block are ignored)
    blk_start = if (length(ln_tnd) && !is.na(ln_tnd[1])) min(ln_tnd[1], end + 1L) else end
    # the block ends at the total, or at the first line with an end keyword (discount_block$end,
    # e.g. AH "VOORDEEL"), or, if the total is not found, at the first line that matches the total
    # keyword; at most 25 lines
    tl = r$throughput$text_lines
    after = seq_along(tl) > blk_start
    # subtotal lines (matching the subtotal keyword at least as well as the total keyword) are not the end
    is_sub = if (is.null(tp$total_no_discount$text)) rep(FALSE, length(tl)) else
      fuzzy_substring_distance(tl, tp$total_no_discount$text, ignore_case = TRUE) <= fuzzy_substring_distance(tl, tp$total_discount$text, ignore_case = TRUE)
    # (the total keyword only if the total was not found: a loose match such as "DIGITAAL" for
    # "Totaal" would end the block too early)
    has_td = length(ln_td) && !is.na(ln_td[1])
    end_kws = c(tp$discount_block$end, if (!has_td) tp$total_discount$text)
    ends = c(if (has_td) ln_td[1],
             if (length(end_kws)) which(after & vapply(tl, match_any, logical(1), kws = end_kws, tol = params$total_tolerance$dist) & !is_sub),
             blk_start + 26L)
    blk_end = min(ends[ends > blk_start])
    blk_lns = seq_len(max(0L, blk_end - blk_start - 1L)) + blk_start
    cfg = tp$discount_block
    cfg$ignore = c(cfg$ignore, tp$total_no_discount$text)
    blk = parse_discount_block(df_all, blk_lns, cfg, params)
    # the block ended before the total (end keyword, e.g. AH "JOUW VOORDEEL"): amounts between
    # the end and the total (e.g. AH "69 KOOPZEGELS 6,90" after a second subtotal) count for the
    # total as well; they are only discounts when negative
    if (length(ln_td) && !is.na(ln_td[1]) && blk_end < ln_td[1]) {
      cfg2 = cfg
      cfg2$discount = NULL
      cfg2$ignore = c(cfg$ignore, cfg$end)
      blk = rbind(blk, parse_discount_block(df_all, seq.int(blk_end, ln_td[1] - 1L), cfg2, params))
    }
    # a (sub)total in the block is not an extra amount (e.g. "Subtoteel 11.53": the subtotal
    # keyword misread by more than the ignore tolerance): lines of kind "other" that match the
    # subtotal or total keyword with the total tolerance, or of which the amount equals the
    # subtotal or the total paid, are removed
    if (nrow(blk)) {
      kws = c(tp$total_no_discount$text, tp$total_discount$text)
      # (matched to whole words: "DIGITAAL" in "PLUSPunten DIGITAAL" is not "Totaal")
      tot_like = vapply(blk$text, function(t) {
        w = tolower(strsplit(t, "\\s+")[[1]])
        any(vapply(kws, function(k) any(stringdist::stringdist(w, tolower(k)) <= kw_tolerance(k, params$total_tolerance$dist)), logical(1)))
      }, logical(1))
      tv = c(if (is.data.frame(r$total_no_discount)) suppressWarnings(as.numeric(r$total_no_discount$value)),
             if (is.data.frame(r$total_discount)) suppressWarnings(as.numeric(r$total_discount$value)))
      tv = tv[!is.na(tv)]
      eq_tot = vapply(blk$amount, function(a) !is.na(a) && any(abs(a - tv) < 0.005), logical(1))
      blk = blk[!(blk$kind == "other" & (tot_like | eq_tot)), ]
    }
    r$throughput$discount_block = blk
  } else {
    r$throughput$discount_block = NULL
  }

  # euro sign read as a digit (see euro_digit_fix), checked with the sum of the prices
  sum_prices = sum(edit_price_vec(tdf3$price), na.rm = TRUE)
  for (nm in c("total_no_discount", "total_discount")) {
    if (td_read && is.data.frame(r[[nm]]) && nrow(r[[nm]])) {
      v = suppressWarnings(as.numeric(r[[nm]]$value[1]))
      r[[nm]]$value[1] = euro_digit_fix(v, sum_prices)
      if (!identical(v, r[[nm]]$value[1])) r$throughput$euro_fix = c(r$throughput$euro_fix, nm)
    }
  }

  # other readings of the total paid (template total_discount$alternatives and discount_total),
  # used if the total cannot be read, or to correct it (see choose_total)
  if (td_read && (!is.null(tp$total_discount$alternatives) || !is.null(tp$total_discount$discount_total))) {
    blk = r$throughput$discount_block
    other_blk = if (is.null(blk)) 0 else sum(blk$amount[blk$kind == "other"], na.rm = TRUE)
    tnd_value = if (is.data.frame(r$total_no_discount) && nrow(r$total_no_discount)) suppressWarnings(as.numeric(r$total_no_discount$value[1])) else NA
    td_value = if (is.data.frame(r$total_discount) && nrow(r$total_discount)) suppressWarnings(as.numeric(r$total_discount$value[1])) else NA
    # (payment section: after the total line, if found)
    from_ln = max(end, if (length(ln_td) && !is.na(ln_td[1])) ln_td[1] else end)
    alt = total_alternatives(r$throughput$text_lines, tp$total_discount, tnd = tnd_value, other = other_blk,
                             from_ln = from_ln, disc_from_ln = end, tol = params$total_tolerance$dist)
    i = choose_total(td_value, alt, tnd = tnd_value, other = other_blk,
                     sum_prices = sum_prices)
    alt$chosen = seq_len(nrow(alt)) %in% i
    r$throughput$total_alternatives = alt
    if (!is.na(i) && i > 0) {
      r$total_discount = data.frame(ln = alt$ln[i], text = alt$text[i], value = alt$value[i])
      ln_td = alt$ln[i]
    }
  }

  r$meta$lns = list(products = tdf_product$ln,
               prices = tdf_price$ln,
               total_no_discount = ln_tnd,
               total_discount = ln_td,
               discounts = c(lns_discount, lns_discount_next, r$throughput$discount_block$ln[r$throughput$discount_block$kind == "discount"]))

  r$table_raw = tdf3
  r$throughput$skipped_in_total = tdf_skipped
  r$throughput$lns_marked = lns_discounted_prods
  r$throughput$discount_links = discount_links
  r$throughput$quantity_lines = quantity_lines
  r$throughput$line_conf = line_conf
  r$throughput$known_text_error = known_text_error(r$throughput$text_lines, tp)
  r
}



#' Process table
#'
#' Convert the prices and apply the discounts, so that `price_net` is the amount paid per product.
#'
#' Discounts are linked to products by matching their description to the product names
#' (e.g. "BONUS AHNECTARINE" to "NECTARINES"). Inline discounts that cannot be linked belong to
#' the preceding product. Discounts in the discount block that cannot be linked are distributed
#' over the products with a discount marker (AH "B"), proportionally to the price. If both totals
#' are known, the part of the total discount that could not be read is distributed in the same
#' way. A product never gets more discount than its price, and deposit lines (statiegeld) never
#' get a discount. The discount that cannot be assigned to products is put in a separate row with
#' product `"(korting niet toegewezen)"` (`ln` `NA`, `price` 0), so that the net prices add up
#' to the total paid. How each discount was assigned is stored in `r$throughput$discounts`.
#'
#' @param r `rdu` object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_process_table = function(r) {
  if ("abort" %in% names(r)) return(r)
  if (!"table_raw" %in% names(r)) cli::cli_abort("no {.str table_raw} found. Please run {.fun rdu_extract_table} first")
  tab = r$table_raw

  tab$price = edit_price_vec(tab$price)
  price_read = tab$price
  tl = r$throughput$text_lines
  if (!is.null(tl) && nrow(tab)) {
    tab$price = fix_price_qty(tab$price, tl[tab$ln])
    # weights and quantities (on the product line or on the quantity line below it), with the
    # price per kg possibly on the next line
    ql = r$throughput$quantity_lines
    lq = tab$ln
    if (!is.null(ql) && nrow(ql)) lq[match(ql$ln, tab$ln)] = ql$ln_qty
    tab$price = fix_price_weight(tab$price, tl[lq], tl[pmin(lq + 1L, length(tl))])
  }
  tab$discount = edit_price_vec(tab$discount, keep_0 = TRUE)

  # discount NA: products marked as discounted (method "link", e.g. the AH "B" marker); other NA
  # (unreadable inline discount): 0
  # an inline discount larger than the price is an OCR error (e.g. "74,00"): not used
  tab$discount[!is.na(tab$discount) & !is.na(tab$price) & tab$discount > tab$price + 0.005] = 0
  marked = tab$ln %in% r$throughput$lns_marked
  tab$discount[is.na(tab$discount) & !marked] = 0
  tab$discount[marked] = NA

  # discount lines of which the minus sign was not read (see fix_lost_signs)
  tab = fix_lost_signs(tab, r)
  r$throughput$sign_fixed = attr(tab, "sign_fixed")
  attr(tab, "sign_fixed") = NULL
  price_read = price_read[match(tab$ln, r$table_raw$ln)]

  # discounts of the discount block, and the part of the total discount that could not be read
  # (see apply_discounts)
  num = function(x) {
    x = suppressWarnings(as.numeric(x))
    if (length(x)) x[1] else NA_real_
  }
  # prices that were calculated or corrected (quality indicators, see rdu_quality)
  calc = (is.na(price_read) & !is.na(tab$price)) | (!is.na(price_read) & !is.na(tab$price) & abs(price_read - tab$price) > 0.005)
  r$throughput$prices_calculated = tab$ln[calc]

  # inline discounts (in the product block, so included in the subtotal)
  r$throughput$discount_inline = round(sum(tab$discount, na.rm = TRUE), 2)
  tab = apply_discounts(tab, r$throughput$discount_block, tnd = num(r$total_no_discount$value), td = num(r$total_discount$value))
  r$throughput$discounts = attr(tab, "discounts")
  attr(tab, "discounts") = NULL

  tab$price_net = tab$price - tab$discount

  r$table_processed = tab
  r
}

#' Check table
#'
#' Check table: do the prices add up to the totals on the receipt? The subtotal is compared with
#' the sum of everything in the product block: the prices minus the inline discounts plus the
#' deposits etc. (or, if that one matches, the sum without the inline discounts). The total paid
#' is compared with the sum of the net prices plus deposits and other amounts in the discount block.
#'
#' @param r `rdu` object
#' @param params the parameters object (optional, for [rdu_quality()])
#' @return an rdu object, with the scores and the quality (`r$quality`, see [rdu_quality()]). In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_check_table = function(r, params = NULL) {
  if ("abort" %in% names(r)) return(r)

  if (!"table_processed" %in% names(r)) cli::cli_abort("no {.str table_processed} found. Please run {.fun rdu_process_table} first")
  tab = r$table_processed

  # the row with the unassigned discount is not a product
  prods = !(tab$product %in% unassigned_discount_label)
  n = sum(prods)

  prods_no_price = sum(is.na(tab$price[prods]))
  prods_price_perc = round((n - prods_no_price) / n * 100, 3)

  # amounts of skipped lines that count for the total (skip entries with in_total: true, e.g. STATIEGELD)
  # and other amounts in the discount block (e.g. Plus "PLUSPunten"), for the total only
  other = sum(r$throughput$skipped_in_total$price, na.rm = TRUE)
  blk = r$throughput$discount_block
  other_blk = if (is.null(blk)) 0 else sum(blk$amount[blk$kind == "other"], na.rm = TRUE)

  tot = sum(tab$price, na.rm = TRUE) + other
  tot_net = sum(tab$price_net, na.rm = TRUE) + other + other_blk

  # the subtotal is the sum of everything in the product block: the prices minus the inline
  # discounts plus deposits; for receipts with a subtotal before the inline discounts, the sum
  # without the inline discounts is used if that one matches
  inline = r$throughput$discount_inline
  if (is.null(inline) || is.na(inline)) inline = 0
  tnd = suppressWarnings(as.numeric(r$total_no_discount$value))
  d_incl = tnd - (tot - inline)
  d_excl = tnd - tot
  subtotal_inline = !(length(tnd) && inline >= 0.005 && !isTRUE(abs(d_incl) < 0.005) && isTRUE(abs(d_excl) < 0.005))
  total_no_discount_diff = if (subtotal_inline) d_incl else d_excl
  total_diff = as.numeric(r$total_discount$value) - tot_net


  #ind_no_discount = sum(is.na(tab$discount))
  #ind_no_discount_frac = ind_no_discount_num / n

  r$scores = c(r$scores, list(prods_no_price = prods_no_price,
                              prods_price_perc = prods_price_perc,
                              sum_prices = round(sum(tab$price, na.rm = TRUE), 2),
                              sum_discount = round(sum(tab$price, na.rm = TRUE) - sum(tab$price_net, na.rm = TRUE), 2),
                              sum_discount_inline = if (subtotal_inline) inline else 0,
                              other_in_total = round(other, 2),
                              other_discount_block = round(other_blk, 2),
                              total_no_discount_diff = total_no_discount_diff,
                              total_diff = total_diff))
  rdu_quality(r, params)
}
