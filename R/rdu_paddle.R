#' Convert PaddleOCR output to the Tesseract format
#'
#' Convert the native JSON output of PaddleOCR (PaddleOCR 3.x, the result of `predict()`
#' saved with `save_to_json()`, with `return_word_box = True`) to a word-level data frame
#' with the columns of the Tesseract TSV output, which is what rdu works with. [rdu_check_OCR()]
#' calls this function when the OCR file is a json file.
#'
#' PaddleOCR detects text segments (`rec_texts`, with a rotated box `rec_polys` and a
#' confidence `rec_scores`), not lines: the product name and the price on a receipt are
#' usually two segments. The segments are grouped into visual lines: two segments are on
#' the same line if their vertical offset, corrected for the local skew of the text, is at
#' most `line_tol` times the text height, and they do not overlap horizontally. Each
#' segment is split into words on white space (as Tesseract does). The word boxes are taken
#' from the character boxes (`text_word_boxes`), or, if these are missing, estimated from
#' the segment box.
#'
#' @param x path to the PaddleOCR json file, or the json content as a list (see [jsonlite::read_json()])
#' @param file optional path of a TSV file to write the result to
#' @param line_tol maximum vertical offset of two segments on the same line, relative to the text height
#' @return data frame with one row per word and the Tesseract columns `level` (always 5: word), `page_num`, `block_num`, `par_num` (always 1), `line_num`, `word_num`, `left`, `top`, `width`, `height`, `conf` (0-100, the confidence of the segment) and `text`, plus the extra columns `seg_num` (number of the PaddleOCR segment) and `angle` (angle of the segment in degrees, clockwise)
#' @examples
#' \dontrun{
#' ocr = rdu_paddle_to_ocr("paddle/raw/receipt.json")
#'
#' # or write it as a Tesseract-like TSV file
#' rdu_paddle_to_ocr("paddle/raw/receipt.json", file = "receipt.tsv")
#' }
#' @export
rdu_paddle_to_ocr = function(x, file = NULL, line_tol = 0.5) {
  j = if (is.character(x)) jsonlite::read_json(x) else x
  if (!is.null(j$res)) j = j$res # output of PaddleX / json written by save_to_json() from a pipeline
  missings = setdiff(c("rec_texts", "rec_scores", "rec_polys"), names(j))
  if (length(missings)) cli_abort("Not a PaddleOCR result: missing {.field {missings}}")

  texts = vapply(j$rec_texts, function(t) if (is.null(t)) "" else as.character(t), character(1))
  n = length(texts)
  if (!n) {
    df = paddle_ocr_df(integer(0), integer(0), numeric(0), numeric(0), numeric(0), numeric(0), numeric(0), character(0), integer(0), numeric(0))
  } else {
    scores = vapply(j$rec_scores, function(s) as.numeric(s)[1], numeric(1))
    polys = lapply(j$rec_polys, function(p) matrix(as.numeric(unlist(p)), ncol = 2, byrow = TRUE)) # TL, TR, BR, BL

    seg = paddle_segments(polys)
    seg$ln = paddle_group_lines(seg, line_tol)

    # order: lines from top to bottom, segments from left to right
    o = order(seg$ln, seg$xmin)

    words = lapply(o, function(k) {
      w = paddle_words(texts[k], j$text_word[[k]], j$text_word_boxes[[k]], seg[k, ])
      if (!nrow(w)) return(NULL)
      w$seg_num = k
      w
    })
    words = do.call(rbind, words)
    words$line_num = seg$ln[words$seg_num]
    words$word_num = stats::ave(seq_len(nrow(words)), words$line_num, FUN = seq_along)

    df = paddle_ocr_df(words$line_num, words$word_num, words$left, words$top, words$width, words$height,
                       round(scores[words$seg_num] * 100, 2), words$text, words$seg_num,
                       round(seg$angle[words$seg_num] * 180 / pi, 2))
  }

  if (!is.null(file)) {
    out = df
    out$text = gsub("[\t\r\n]", " ", out$text)
    utils::write.table(out, file, sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  }
  df
}

paddle_ocr_df = function(line_num, word_num, left, top, width, height, conf, text, seg_num, angle) {
  tibble::tibble(level = rep(5L, length(text)), page_num = 1L, block_num = 1L, par_num = 1L,
                 line_num = as.integer(line_num), word_num = as.integer(word_num),
                 left = as.integer(round(left)), top = as.integer(round(top)),
                 width = as.integer(round(width)), height = as.integer(round(height)),
                 conf = conf, text = text, seg_num = as.integer(seg_num), angle = angle)
}

# geometry of the segments (rotated boxes): center, width, height, angle, x range
paddle_segments = function(polys) {
  d = function(p, a, b) sqrt(sum((p[a, ] - p[b, ])^2))
  seg = data.frame(
    cx = vapply(polys, function(p) mean(p[, 1]), numeric(1)),
    cy = vapply(polys, function(p) mean(p[, 2]), numeric(1)),
    w = vapply(polys, function(p) (d(p, 1, 2) + d(p, 4, 3)) / 2, numeric(1)),
    h = vapply(polys, function(p) (d(p, 1, 4) + d(p, 2, 3)) / 2, numeric(1)),
    angle = vapply(polys, function(p) atan2(p[2, 2] - p[1, 2] + p[3, 2] - p[4, 2], p[2, 1] - p[1, 1] + p[3, 1] - p[4, 1]), numeric(1)),
    xmin = vapply(polys, function(p) min(p[, 1]), numeric(1)),
    xmax = vapply(polys, function(p) max(p[, 1]), numeric(1)),
    ymin = vapply(polys, function(p) min(p[, 2]), numeric(1)),
    ymax = vapply(polys, function(p) max(p[, 2]), numeric(1))
  )
  seg$h = pmax(seg$h, 1)

  # local skew: the angle of short segments (e.g. prices) is unreliable, so use the median
  # slope of the wide segments nearby (vertically), or else of all wide segments
  wide = seg$w > 3 * seg$h
  slope = tan(seg$angle)
  hm = stats::median(seg$h)
  slope_global = if (any(wide)) stats::median(slope[wide]) else 0
  seg$slope = vapply(seq_len(nrow(seg)), function(i) {
    near = wide & abs(seg$cy - seg$cy[i]) < 10 * hm
    if (sum(near) >= 3) stats::median(slope[near]) else slope_global
  }, numeric(1))
  seg
}

# group segments into lines; returns line numbers 1, 2, ... (top to bottom)
paddle_group_lines = function(seg, line_tol) {
  n = nrow(seg)
  comp = seq_len(n)
  if (n > 1) {
    # vertical offset between the segments, corrected for the skew, relative to the text height
    s = outer(seg$slope, seg$slope, "+") / 2
    off = abs(outer(seg$cy, seg$cy, "-") - s * outer(seg$cx, seg$cx, "-")) / (outer(seg$h, seg$h, "+") / 2)

    # horizontal overlap relative to the narrowest segment: segments that overlap are not on the same line
    ov = pmax(outer(seg$xmax, seg$xmax, pmin) - outer(seg$xmin, seg$xmin, pmax), 0) /
      pmax(outer(seg$xmax - seg$xmin, seg$xmax - seg$xmin, pmin), 1)
    conflict = ov > 0.3

    cand = which(upper.tri(off) & off <= line_tol & !conflict, arr.ind = TRUE)
    cand = cand[order(off[cand]), , drop = FALSE]

    # greedy: merge the closest pairs first, unless the lines would overlap horizontally
    for (k in seq_len(nrow(cand))) {
      a = comp[cand[k, 1]]
      b = comp[cand[k, 2]]
      if (a == b) next
      ia = which(comp == a)
      ib = which(comp == b)
      if (any(conflict[ia, ib])) next
      comp[ib] = a
    }
  }

  # order of the lines: skew-corrected vertical position
  x0 = stats::median(seg$cx)
  y = seg$cy - seg$slope * (seg$cx - x0)
  ly = tapply(y, comp, mean)
  match(comp, as.integer(names(ly))[order(ly)])
}

# split a segment into words (on white space) with their boxes
paddle_words = function(text, tokens, token_boxes, seg) {
  chars = strsplit(text, "")[[1]]
  nc = length(chars)
  if (!nc) return(data.frame())

  tokens = if (is.null(tokens)) NULL else vapply(tokens, as.character, character(1))
  boxes = if (is.null(token_boxes)) NULL else lapply(token_boxes, function(b) as.numeric(unlist(b)))
  use_tokens = length(tokens) && length(tokens) == length(boxes) &&
    identical(paste0(tokens, collapse = ""), text) && all(lengths(boxes) == 4)

  if (use_tokens) {
    # character boxes: each token box divided equally over its characters
    cb = do.call(rbind, lapply(seq_along(tokens), function(i) {
      m = nchar(tokens[i])
      b = boxes[[i]]
      if (!m) return(NULL)
      cbind(b[1] + (0:(m - 1)) * (b[3] - b[1]) / m, b[2], b[1] + (1:m) * (b[3] - b[1]) / m, b[4])
    }))
  } else {
    # estimate: segment box divided equally over the characters
    cb = cbind(seg$xmin + (0:(nc - 1)) * (seg$xmax - seg$xmin) / nc, seg$ymin,
               seg$xmin + (1:nc) * (seg$xmax - seg$xmin) / nc, seg$ymax)
  }

  space = grepl("^\\s$", chars)
  if (all(space)) return(data.frame())
  wid = cumsum(!space & c(TRUE, space[-nc]))
  wid[space] = NA
  ids = unique(stats::na.omit(wid))

  # the boxes of PaddleOCR are tight around the glyphs, so short words get a box that is much
  # smaller than their number of characters times the character width (e.g. "AH": 35 pixels, while
  # the characters are 25 pixels wide). As the font size is derived from the width per character
  # (rdu_filter_cpl), such words would be removed. Words of 2 or more characters are therefore at
  # least 0.8 times their number of characters the mean character width of the segment wide.
  # (Single characters, e.g. the quantity "1", are left as they are.)
  cw = (seg$xmax - seg$xmin) / nc
  do.call(rbind, lapply(ids, function(i) {
    s = which(wid == i)
    left = min(cb[s, 1])
    right = max(cb[s, 3])
    wmin = if (length(s) >= 2) 0.8 * length(s) * cw else 0
    if (right - left < wmin) {
      mid = (left + right) / 2
      left = mid - wmin / 2
      right = mid + wmin / 2
    }
    top = min(cb[s, 2])
    data.frame(text = paste0(chars[s], collapse = ""), left = left, top = top,
               width = right - left, height = max(cb[s, 4]) - top)
  }))
}
