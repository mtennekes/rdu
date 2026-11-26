# Row alignment of folded or bent receipts
#
# On a folded or bent receipt the right part (the amounts) can be shifted vertically with respect
# to the left part (the product names), by up to one or two lines, and the shift varies along the
# receipt. The OCR lines then combine a product name with the amount of the line above or below.
#
# realign_rows() links the amounts to the product rows by their vertical position instead:
# * the product rows: the lines of the product block (plus the footer line) with words
#   in the product column, with their vertical position (pixels);
# * the amounts: the words in the price column (right aligned, with a digit), per OCR line;
# * the shift between the two (right minus left) is known at the column headers (e.g. "BEDRAG"
#   and "OMSCHRIJVING" are on the same row) and at the footer line (e.g. "SUBTOTAAL" and its
#   amount, the largest amount near it); the starting values are interpolated between these;
# * the amounts are aligned to the rows in order (dynamic programming: each amount to at most one
#   row, rows without an amount are cheap, amounts without a row are expensive, and the shift
#   should change smoothly: a jump of a whole line is expensive).
# If the alignment is not clearly better than the OCR lines (cost lower by at least 1), or the
# shift is small everywhere (less than 0.4 line), nothing is changed. Otherwise the amounts
# (and the other words to the right of the product column) are moved to their product row: the
# line numbers of the words in r$throughput$ocr_filter are changed and the text lines are
# recreated. The result is stored in r$throughput$row_alignment.

# Monotone alignment of amounts (vertical positions ya) to rows (positions yl), in which the shift
# (ya - yl of the matched pairs) changes smoothly. Dynamic programming over the matched pairs:
# skipping a row costs skip_row (products without an amount on their line are common), skipping
# an amount costs skip_amount, and a change of the shift between consecutive pairs costs
# lambda * (change / h)^2, so a jump of a whole line is more expensive than skipping. The shift
# at the start and the end (d_start, d_end: from the column headers and the footer line, NA if
# unknown) count in the same way. Returns per amount the index of the row, or NA.
align_rows_dp = function(ya, yl, h, d_start = NA, d_end = NA, skip_row = 0.25, skip_amount = 1, lambda = 2,
                         max_row_gap = 4L, max_amount_gap = 3L) {
  n = length(ya)
  m = length(yl)
  d = outer(yl, ya, function(l, a) a - l) # m x n: shift if row i and amount j are matched
  far = abs(d) > 3 * h
  dev = function(x, ref) if (is.na(ref)) 0 else lambda * ((x - ref) / h)^2
  D = matrix(Inf, m, n)
  Bi = Bj = matrix(0L, m, n)
  for (i in seq_len(m)) for (j in seq_len(n)) {
    if (far[i, j]) next
    best = skip_row * (i - 1) + skip_amount * (j - 1) + dev(d[i, j], d_start)
    bi = bj = 0L
    for (i0 in max(1L, i - max_row_gap):(i - 1L)) {
      if (i0 < 1L || i0 >= i) next
      for (j0 in max(1L, j - max_amount_gap):(j - 1L)) {
        if (j0 < 1L || j0 >= j || !is.finite(D[i0, j0])) next
        v = D[i0, j0] + skip_row * (i - i0 - 1) + skip_amount * (j - j0 - 1) + lambda * ((d[i, j] - d[i0, j0]) / h)^2
        if (v < best) { best = v; bi = i0; bj = j0 }
      }
    }
    D[i, j] = best
    Bi[i, j] = bi
    Bj[i, j] = bj
  }
  # end: remaining rows and amounts skipped
  tot = D + outer(skip_row * (m - seq_len(m)), skip_amount * (n - seq_len(n)), "+") +
    (if (is.na(d_end)) 0 else lambda * ((d - d_end) / h)^2)
  res = rep(NA_integer_, n)
  if (!any(is.finite(tot))) return(res)
  k = which(tot == min(tot), arr.ind = TRUE)[1, ]
  i = k[1]
  j = k[2]
  while (i > 0 && j > 0) {
    res[j] = i
    i2 = Bi[i, j]
    j = Bj[i, j]
    i = i2
  }
  res
}

# Cost of an assignment of amounts to rows (index of the row per amount, NA if none), with the
# same costs as align_rows_dp (without the start and end shifts)
align_rows_cost = function(m, ya, yl, h, skip_row = 0.25, skip_amount = 1, lambda = 2) {
  ok = !is.na(m)
  d = ya[ok] - yl[m[ok]]
  skip_amount * sum(!ok) + skip_row * (length(yl) - length(unique(m[ok]))) + lambda * sum((diff(d) / h)^2)
}

# Vertical shift between the right and left column headers (pixels): list(y, shift), or NULL
header_shift = function(r, o, left) {
  an = r$throughput$product_anchors
  if (!is.data.frame(an) || !nrow(an)) return(NULL)
  an = an[!is.na(an$ln) & !is.na(an$items_start), ]
  y_left = y_right = numeric(0)
  for (i in seq_len(nrow(an))) {
    kw = strsplit(an$text[i], " +")[[1]][1]
    w = which(o$ln == an$ln[i])
    if (!length(w)) next
    dist = stringdist::stringdist(tolower(o$text[w]), tolower(kw))
    k = which.min(dist)
    if (dist[k] > kw_tolerance(kw, 2)) next
    if (left[w[k]]) y_left = c(y_left, o$yc[w[k]]) else y_right = c(y_right, o$yc[w[k]])
  }
  if (length(y_left) && length(y_right)) list(y = stats::median(y_right), shift = stats::median(y_right) - stats::median(y_left)) else NULL
}

# Vertical shift at the footer line (e.g. "SUBTOTAAL", the line after the product block): its
# amount is the largest amount near it. Returns list(y, shift), or NULL
footer_shift = function(items, ya, o, rows, end, h) {
  fr = which(rows$ln == end + 1L)
  if (length(fr) != 1) return(NULL)
  ln_items = as.integer(names(items))
  val = vapply(items, function(i) max(suppressWarnings(as.numeric(edit_price_vec(o$text[i]))), -Inf, na.rm = TRUE), numeric(1))
  near = which(ln_items >= end - 1L & ln_items <= end + 2L & is.finite(val))
  if (!length(near)) return(NULL)
  j = near[which.max(val[near])]
  # the subtotal or total is the largest amount
  if (val[j] < max(val[is.finite(val)])) return(NULL)
  shift = ya[j] - rows$y[fr]
  if (abs(shift) > 2.5 * h) return(NULL)
  list(y = ya[j], shift = shift)
}

realign_rows = function(r, tp, params, layout) {
  o = r$throughput$ocr_filter
  dm = r$meta$image_dim
  start = r$meta$ln_prod_start
  end = r$meta$ln_prod_end
  if (is.null(o) || !nrow(o) || is.null(start) || is.null(end) || is.null(tp$products$to) || is.null(tp$prices$from)) return(r)

  o$x = layout_x(o, dm, layout)
  o$xr = layout_x(o, dm, layout, right = TRUE)
  o$yc = o$top + o$height / 2
  left = o$x < tp$products$to

  # product rows (including the footer line; the header line gets no amount)
  wl = which(left & o$ln >= start & o$ln <= end + 1)
  if (length(unique(o$ln[wl])) < 4) return(r)
  rows = stats::aggregate(list(y = o$yc[wl]), list(ln = o$ln[wl]), stats::median)
  rows = rows[order(rows$y), ]
  h = stats::median(diff(rows$y))
  if (!is.finite(h) || h <= 0) return(r)

  # amounts: words in the price column with a digit, right aligned (the main cluster of right edges)
  wa = which(!left & o$x >= tp$prices$from - params$price_pos_diff & o$x <= tp$prices$to + 0.03 &
               grepl("[0-9]", o$text) & o$ln >= start - 3 & o$ln <= end + 3)
  if (length(wa) < 3) return(r)
  wa = wa[abs(o$xr[wa] - layout_mode(o$xr[wa])) <= 0.04]
  if (length(wa) < 3) return(r)
  items = split(wa, o$ln[wa])
  ya = vapply(items, function(i) mean(o$yc[i]), numeric(1))
  ord = order(ya)
  items = items[ord]
  ya = ya[ord]

  # alignment, with the shift at the column headers and at the footer line as start and end
  hs = header_shift(r, o, left)
  fs = footer_shift(items, ya, o, rows, end, h)
  m = align_rows_dp(ya, rows$y, h, d_start = if (is.null(hs)) NA else hs$shift, d_end = if (is.null(fs)) NA else fs$shift)
  ok = !is.na(m)
  if (sum(ok) < 3) return(r)
  # the OCR lines are kept, unless the alignment is clearly better (e.g. receipts where the
  # OCR lines are fine, but the shift at the headers or the footer is not read well)
  m_ocr = match(as.integer(names(items)), rows$ln)
  m_ocr[duplicated(m_ocr) & !is.na(m_ocr)] = NA
  if (align_rows_cost(m, ya, rows$y, h) > align_rows_cost(m_ocr, ya, rows$y, h) - 1) return(r)
  delta = stats::approx(ya[ok], ya[ok] - rows$y[m[ok]], xout = ya, rule = 2, ties = mean)$y
  if (max(abs(delta)) < 0.4 * h) return(r)

  # move the amounts to their row
  ln_new = o$ln
  ln_old_items = as.integer(names(items))
  for (j in which(!is.na(m))) ln_new[items[[j]]] = rows$ln[m[j]]
  # other words to the right of the product column (unit prices, discount markers): nearest row
  # after correcting for the shift, if close enough
  wo = setdiff(which(!left & o$ln >= start & o$ln <= end), wa)
  if (length(wo)) {
    dl = stats::approx(ya, delta, xout = o$yc[wo], rule = 2, ties = mean)$y
    for (k in seq_along(wo)) {
      dist = abs(o$yc[wo[k]] - dl[k] - rows$y)
      if (min(dist) <= 0.6 * h) ln_new[wo[k]] = rows$ln[which.min(dist)]
    }
  }
  moved = sum(ln_new != o$ln)
  if (!moved) return(r)

  tl_n = length(r$throughput$text_lines)
  o$ln = ln_new
  o = o[order(o$ln, o$left), ]
  o$x = o$xr = o$yc = NULL
  r$throughput$ocr_filter = o
  r$throughput$text_lines = vapply(seq_len(max(tl_n, max(o$ln))), function(l) paste(o$text[o$ln == l], collapse = " "), character(1))
  r$throughput$row_alignment = data.frame(ln_ocr = ln_old_items, ln = ifelse(is.na(m), ln_old_items, rows$ln[m]),
                                          y = round(ya), shift = round(delta), matched = !is.na(m))
  r$throughput$rows_moved = moved
  r$throughput$row_alignment_h = h
  r
}

# line numbers of the quantity lines merged into the product lines (see merge_quantity_lines)
quantity_lines_of = function(tab) {
  ql = attr(tab, "quantity_lines")
  if (is.null(ql)) integer(0) else ql$ln_qty
}
