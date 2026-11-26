# Column alignment per receipt
#
# The column positions in a template (products$from, prices$from, ...) are fractions of the image
# width. On a photo, the receipt can be shifted (cropping), scaled (the receipt takes up more or
# less of the image width) and slightly rotated. The layout of a receipt is estimated from
# positions that are known for the shop (template field layout, see rdu_calibrate_layout):
# * price_right: the right edge of the price column (prices are right aligned),
# * product_left: the left edge of the product names,
# * anchors: the left edge of the product anchor keywords, e.g. the column headers
#   ("OMSCHRIJVING", "BEDRAG") and the footer ("SUBTOTAAL").
#
# Model: x_obs = a + b * x_template + s * (y - y0), where y is the vertical position (relative to
# the image width, so s is the tangent of the rotation angle). The words are transformed back to
# template coordinates with layout_x().

# Observed layout positions of a receipt (raw x positions, relative to the image width)
# returns data.frame(type, key, x, y) with type "price_right", "product_left" or "anchor"
layout_observations = function(r) {
  empty = data.frame(type = character(), key = character(), x = numeric(), y = numeric())
  dm = r$meta$image_dim
  o = r$throughput$ocr_filter
  if (is.null(o) || is.null(r$meta$ln_prod_start) || is.null(dm)) return(empty)
  o$xl = o$left / dm[2]
  o$xr = (o$left + o$width) / dm[2]
  o$y = (o$top + o$height / 2) / dm[2]
  blk = o[o$ln >= r$meta$ln_prod_start & o$ln <= r$meta$ln_prod_end, ]
  res = list(empty)

  # rightmost price per line, in the main cluster (the price column)
  p = blk[grepl("[0-9][.,][0-9]{2}$", blk$text), ]
  if (nrow(p)) {
    p = p[order(p$ln, -p$xr), ]
    p = p[!duplicated(p$ln), ]
    p = p[abs(p$xr - layout_mode(p$xr)) <= 0.04, ]
    res[[length(res) + 1]] = data.frame(type = rep("price_right", nrow(p)), key = rep("", nrow(p)), x = p$xr, y = p$y)
  }

  # first word with letters per line, in the main cluster (the start of the product names)
  w = blk[grepl("[A-Za-z]{3,}", blk$text), ]
  if (nrow(w)) {
    w = w[order(w$ln, w$xl), ]
    w = w[!duplicated(w$ln), ]
    w = w[abs(w$xl - layout_mode(w$xl)) <= 0.03, ]
    res[[length(res) + 1]] = data.frame(type = rep("product_left", nrow(w)), key = rep("", nrow(w)), x = w$xl, y = w$y)
  }

  # anchor keywords (column headers and footer): the word that matches the (first word of the)
  # keyword best
  an = r$throughput$product_anchors
  if (is.data.frame(an) && nrow(an)) {
    for (i in which(!is.na(an$ln))) {
      kw = strsplit(an$text[i], " +")[[1]][1]
      d = o[o$ln == an$ln[i], ]
      if (!nrow(d)) next
      dist = stringdist::stringdist(tolower(d$text), tolower(kw))
      j = which.min(dist)
      if (dist[j] > kw_tolerance(kw, 2)) next
      res[[length(res) + 1]] = data.frame(type = "anchor", key = an$text[i], x = d$xl[j], y = d$y[j])
    }
  }
  do.call(rbind, res)
}

# Mode of x (kernel density, bandwidth 0.01)
layout_mode = function(x) {
  if (length(x) < 3) return(stats::median(x))
  d = stats::density(x, bw = 0.01)
  d$x[which.max(d$y)]
}

# Theil-Sen slope of x on y, using pairs within the same group only
layout_slope = function(x, y, group) {
  s = unlist(lapply(split(seq_along(x), group), function(i) {
    if (length(i) < 2) return(NULL)
    cmb = utils::combn(i, 2)
    dy = y[cmb[2, ]] - y[cmb[1, ]]
    ok = abs(dy) > 0.02
    (x[cmb[2, ok]] - x[cmb[1, ok]]) / dy[ok]
  }))
  if (length(s) < 10) return(0)
  stats::median(s)
}

# Estimate the layout of a receipt. tp$layout: expected positions (template coordinates)
# returns list(a, b, s, y0, n) (identity: a = 0, b = 1, s = 0)
estimate_layout = function(r, tp) {
  id = list(a = 0, b = 1, s = 0, y0 = 0, n = 0L)
  lay = tp$layout
  if (is.null(lay)) return(id)
  ob = layout_observations(r)
  ob$exp = NA_real_
  if (!is.null(lay$price_right)) ob$exp[ob$type == "price_right"] = lay$price_right
  if (!is.null(lay$product_left)) ob$exp[ob$type == "product_left"] = lay$product_left
  ia = which(ob$type == "anchor")
  ob$exp[ia] = vapply(ob$key[ia], function(k) if (is.null(lay$anchors[[k]])) NA_real_ else lay$anchors[[k]], numeric(1))
  ob = ob[!is.na(ob$exp), ]
  if (sum(ob$type == "price_right") < 4) return(id)

  # rotation: from the price and product columns (many points, spread over the product block)
  col = ob$type != "anchor"
  y0 = stats::median(ob$y[col])
  s = layout_slope(ob$x[col], ob$y[col], ob$type[col])
  if (abs(s) > tan(6 * pi / 180)) s = 0
  xc = ob$x - s * (ob$y - y0)

  # shift and scale: weighted least squares on the medians per position (the price and product
  # columns count as 5 points each, an anchor as 1)
  g = split(seq_len(nrow(ob)), paste(ob$type, ob$key))
  med = data.frame(type = vapply(g, function(i) ob$type[i[1]], character(1)),
                   exp = vapply(g, function(i) ob$exp[i[1]], numeric(1)),
                   obs = vapply(g, function(i) stats::median(xc[i]), numeric(1)),
                   w = vapply(g, function(i) if (ob$type[i[1]] == "anchor") 1 else 5, numeric(1)))
  # anchors that deviate much from the price column shift are probably mismatched
  shift_p = med$obs[med$type == "price_right"] - med$exp[med$type == "price_right"]
  med = med[abs((med$obs - med$exp) - shift_p) <= 0.15, ]
  # positions that do not fit (residual > 0.015, e.g. a receipt with indented product names) are
  # removed one by one, as long as 3 positions remain
  fit_ab = function(med) {
    b = 1
    if (nrow(med) >= 2 && diff(range(med$exp)) >= 0.25) {
      fit = stats::lm.wfit(cbind(1, med$exp), med$obs, med$w)
      b = unname(fit$coefficients[2])
      if (!is.finite(b) || b < 0.8 || b > 1.25) b = 1
    }
    c(a = sum(med$w * (med$obs - b * med$exp)) / sum(med$w), b = b)
  }
  # robust start: the median of the scales between pairs of positions (at least 0.25 apart)
  b0 = 1
  if (nrow(med) >= 2) {
    cmb = utils::combn(nrow(med), 2)
    de = med$exp[cmb[2, ]] - med$exp[cmb[1, ]]
    ok = abs(de) >= 0.25
    if (any(ok)) b0 = stats::median((med$obs[cmb[2, ok]] - med$obs[cmb[1, ok]]) / de[ok])
    if (!is.finite(b0) || b0 < 0.8 || b0 > 1.25) b0 = 1
  }
  a0 = stats::median(med$obs - b0 * med$exp)
  keep = abs(med$obs - a0 - b0 * med$exp) <= 0.015
  if (sum(keep) >= 2 && any(med$type[keep] == "price_right")) med = med[keep, ]
  ab = fit_ab(med)
  a = unname(ab["a"])
  b = unname(ab["b"])
  list(a = a, b = b, s = s, y0 = y0, n = nrow(ob))
}

# Template coordinates of OCR words (x: left edge, xr: right edge), using the layout
layout_x = function(ocr, dm, layout = NULL, right = FALSE) {
  x = (if (right) ocr$left + ocr$width else ocr$left) / dm[2]
  if (is.null(layout)) return(x)
  y = (ocr$top + ocr$height / 2) / dm[2]
  (x - layout$a - layout$s * (y - layout$y0)) / layout$b
}

# Image coordinates (relative to the width) of template position x at height y (relative to
# the width); the inverse of layout_x
layout_inverse = function(x, y, layout) {
  layout$a + layout$b * x + layout$s * (y - layout$y0)
}

#' Calibrate the column layout of the templates
#'
#' Computes the typical positions of the price column, the product names and the product anchor
#' keywords per shop, from a set of processed receipts. These are used as template field
#' `layout`, with which the columns are aligned per receipt (correcting shifts, scale
#' differences and small rotations of the photo).
#'
#' @param results list of `rdu` objects (processed with [rdu_run()])
#' @return a named list (per shop) with `price_right`, `product_left` and `anchors` (a named list), to be used as the `layout` field of the template
#' @export
rdu_calibrate_layout = function(results) {
  ob = do.call(rbind, lapply(results, function(r) {
    if (is.null(r$shop) || is.na(r$shop)) return(NULL)
    o = layout_observations(r)
    if (!nrow(o)) return(NULL)
    # per receipt: the median per position
    m = stats::aggregate(x ~ type + key, o, stats::median)
    m$shop = r$shop
    m
  }))
  if (is.null(ob)) return(list())
  lapply(split(ob, ob$shop), function(d) {
    md = function(type, key = "") {
      v = d$x[d$type == type & d$key == key]
      if (length(v) >= 3) round(stats::median(v), 3) else NULL
    }
    keys = unique(d$key[d$type == "anchor"])
    anchors = stats::setNames(lapply(keys, function(k) md("anchor", k)), keys)
    anchors = anchors[!vapply(anchors, is.null, logical(1))]
    res = list(price_right = md("price_right"), product_left = md("product_left"))
    if (length(anchors)) res$anchors = anchors
    res[!vapply(res, is.null, logical(1))]
  })
}
