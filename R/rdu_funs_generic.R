#' Print an rdu object
#'
#' Print an rdu object
#'
#' @param x `rdu` object
#' @param ... not used
#' @export
print.rdu = function(x, ...) {
  lobstr::tree(x)
}

#' Plot an rdu object
#'
#' Plot an rdu object
#'
#' From stage 4 on, the product block is shown with a border, and the subtotal and total with a
#' green border. In stage 5 (after [rdu_extract_table()]) the result is annotated:
#' * text colors: product (with its price), discount, subtotal / total, problem (a price without a
#'   product, a product without a price, or a misread price) and other text;
#' * at the right, the sum check: a bracket with a symbol for every amount that is summed in the
#'   subtotal (dot: price, square: deposit etc., triangle: inline discount), and boxes with the
#'   computed sums next to the subtotal and the total on the receipt, with the difference (or a
#'   check mark);
#' * connectors from each discount line to the product(s) it is assigned to: inline discounts
#'   just left of the amounts, discounts of the discount block left of the product block (dashed: spread over the products marked as discounted; a red cross: not
#'   assigned);
#' * words with a low OCR confidence are underlined, and amounts that were moved to another row
#'   (folded receipt, see [rdu_extract_table()]) get a small arrow.
#'
#' @param x receipt object
#' @param stage stage of the processing. By default 0, meaning the latest.
#' @param file output file
#' @param image should the image be plotted?
#' @param ocr_alpha alpha transparency for ocr text when plotted on top of the image
#' @param width_ext extention of the width
#' @param templates the shop templates (see [rdu_read_templates()]). If specified, the columns of the detected shop template (products, prices and discount) are shown as dashed borders (stages 4 and 5)
#' @param removed for stage 1, after [rdu_filter_cpl()] has been run: should the OCR words that were removed (because the font size is too small or too large) be shown, in red? If `FALSE`, only the remaining words are shown.
#' @param annotate stage 5: should the sum check and the discount links be shown?
#' @param low_conf stage 5: words with an OCR confidence below this value are underlined
#' @param ... not used
#' @export
plot.rdu = function(x, stage = 0, file = NULL, image = FALSE, ocr_alpha = 1, width_ext = 1.5, templates = NULL, removed = TRUE, annotate = TRUE, low_conf = 60, ...) {
  dm = x$meta$image_dim

  meta = x$meta

  if (is.null(dm) || !("image_dim" %in% names(meta))) cli::cli_abort("Run {.fun rdu_check_image} and {.fun rdu_check_OCR} first")

  if (stage == 0) {
    if ("lns" %in% names(meta)) {
      stage = 5#prods, discounts, totals
    } else if ("ln_prod_start" %in% names(meta)) {
      stage = 4#"prod_block"
    } else if ("product_anchors" %in% names(x$throughput)) {
      stage = 3#"keywords"
    } else if ("ln" %in% names(x$throughput$ocr_filter)) {
      stage = 2#"lines"
    } else {
      stage = 1#"raw"
    }
  }

  if (is.null(x$throughput$ocr_filter)) {
    df = x$ocr
    df$removed = FALSE
  } else if (stage == 1 && removed) {
    # all words; flag the ones removed by rdu_filter_cpl()
    df = x$ocr
    key = function(d) paste(d$block_num, d$par_num, d$line_num, d$left, d$top, d$width, d$text)
    df$removed = !(key(df) %in% key(x$throughput$ocr_filter))
  } else {
    df = x$throughput$ocr_filter
    df$removed = FALSE
  }


  if (stage == 1) width_ext = 1
  if (stage > 1) image = FALSE
  annotate = annotate && stage >= 5

  # x range (native units: pixels of the image). From stage 2 on only the text is shown (the
  # background of the photo is cropped), with room for the annotations in stage 5: discount
  # links at the left and the sum check at the right
  if (stage > 1) {
    x0 = min(df$left)
    x1 = max(df$left + df$width)
    w = x1 - x0
    xr = c(x0 - w * if (annotate) 0.12 else 0.03, x1 + w * if (annotate) 0.5 else 0.03)
  } else {
    xr = c(0, dm[2])
  }
  asp_img = (diff(xr) / dm[1]) * width_ext

  if (!is.null(file)) {
    png(file, width = diff(xr) * width_ext, height = dm[1])
    grid.newpage()
  } else {
    grid.newpage()
    asp_dev = dev.size()[1] / dev.size()[2]
    if (asp_img < asp_dev) {
      # height will be opupied
      vp = viewport(width = unit(asp_img / asp_dev, "npc"), height = unit(1, "npc"))
    } else {
      # (at the top of the device, not centered)
      vp = viewport(width = unit(1, "npc"), height = unit(asp_dev / asp_img, "npc"), y = unit(1, "npc"), just = c("centre", "top"))
    }
    pushViewport(vp)
  }


  if (stage > 1) {
    # line level (only if rdu_compute_line_numbers is executed)
    mx = max(df$ln)
    yscale = c(-.5, mx + 1.5)
  } else {
    # pixel level
    yscale = c(0,dm[1])
  }


  vp2 = viewport(xscale = xr, yscale = yscale)
  pushViewport(vp2)

  if (stage > 1) {
    # plot all text equally large
    nlines_fit = convertHeight(unit(1, "npc"), "lines", valueOnly = TRUE)
    df$cex = nlines_fit / mx
  } else {
    # plot text based on OCR read size
    df$str_width = as.numeric(convertWidth(stringWidth(df$text), unitTo = "native"))
    df$cex = df$width / df$str_width
  }

  pc = rdu_colors
  if (stage >= 3) {
    df$hasKW = df$ln %in% x$throughput$product_anchors$ln
    if (stage >= 4) df$isPROD = df$ln >= meta$ln_prod_start & df$ln <= meta$ln_prod_end
    if (stage == 3) {
      df$col = ifelse(df$hasKW, pc["anchor"], pc["other"])
    } else if (stage == 4) {
      df$col = ifelse(df$hasKW, pc["anchor"], ifelse(df$isPROD, pc["product"], pc["other"]))
    } else {
      ro = line_roles(x)
      df$col = ifelse(df$ln %in% ro$problem, pc["problem"],
               ifelse(df$ln %in% ro$product, pc["product"],
               ifelse(df$ln %in% ro$discount, pc["discount"],
               ifelse(df$ln %in% ro$total, pc["total"], pc["other"]))))
    }
  } else {
    df$col = ifelse(df$removed, rdu_colors["removed"], rdu_colors["word"])
  }
  df$col = unname(df$col)
  # subtotal and total in bold
  df$face = ifelse(df$col == pc[["total"]] & stage >= 5, 2L, 1L)

  if (stage > 1) {
    g_txt = textGrob(df$text, x = unit(df$left, "native"), y = unit(mx - df$ln, "native"), just = c("left", "top"), gp=gpar(cex = df$cex, col = df$col, fontface = df$face))
  } else {
    g_txt = textGrob(df$text, x = unit(df$left, "native"), y = unit(dm[1] - df$top, "native"), just = c("left", "top"), gp=gpar(cex = df$cex, col = df$col, alpha = ocr_alpha))
  }


  if (image) {
    img = rdu_check_image(x, include_image = TRUE)$image
    g_img = rasterGrob(img)
    grid.draw(g_img)
  }

  # geometry of the lines (stage 4 and 5): left and right of the text as drawn
  if (stage >= 4) {
    cex = df$cex[1]
    df$wd = as.numeric(convertWidth(stringWidth(df$text), "native")) * cex
    g = list(mx = mx, cex = cex,
             charw = as.numeric(convertWidth(stringWidth("0"), "native")) * cex,
             # height of the digits: the text is drawn from the top of its line
             th = as.numeric(convertHeight(stringHeight("0"), "native")) * cex,
             left = tapply(df$left, df$ln, min),
             right = tapply(df$left + df$wd, df$ln, max))
    # left of the amount (the rightmost word with a digit) per line
    dg = df[grepl("[0-9]", df$text), ]
    g$amount = if (nrow(dg)) tapply(dg$left, dg$ln, max) else numeric(0)
    g$a = function(l) unname(g$amount[as.character(l)])
    # center of the text of line l
    g$y = function(l) mx - l - g$th / 2
    g$l = function(l) unname(g$left[as.character(l)])
    g$r = function(l) unname(g$right[as.character(l)])
    blk = has_block(meta, df)
    if (blk) {
      lb = seq.int(meta$ln_prod_start, meta$ln_prod_end)
      lb = lb[as.character(lb) %in% names(g$left)]
      g$blk = c(left = min(g$l(lb)) - g$charw, right = max(g$r(lb)) + g$charw,
                top = mx - meta$ln_prod_start + 0.15, bottom = mx - meta$ln_prod_end - g$th - 0.15)
    }
  }

  if (!is.null(templates) && stage >= 4 && !is.na(x$shop) && x$shop %in% names(templates)) {
    # with a column alignment (r$meta$layout, see rdu_extract_table), the columns follow the
    # shift, scale and rotation of the receipt
    lines = NULL
    if (!is.null(meta$layout)) {
      yy = (df$top + df$height / 2) / dm[2]
      lines = data.frame(ln = sort(unique(df$ln)))
      lines$y = vapply(lines$ln, function(l) stats::median(yy[df$ln == l]), numeric(1))
      lines$yplot = mx - lines$ln - 0.5
    }
    draw_template_columns(templates[[x$shop]], dm, layout = meta$layout, lines = lines,
                          block = if (stage >= 4 && blk) c(meta$ln_prod_start, meta$ln_prod_end), mx = if (stage > 1) mx)
  }

  if (stage >= 4) {
    # product block and totals
    if (blk) grid.rect(x = unit(g$blk["left"], "native"), y = unit(g$blk["bottom"], "native"),
                       width = unit(g$blk["right"] - g$blk["left"], "native"), height = unit(g$blk["top"] - g$blk["bottom"], "native"),
                       just = c("left", "bottom"), gp = gpar(col = pc[["block"]], fill = NA, lwd = 1.5))
    if (stage >= 5) {
      for (l in unlist(meta$lns[c("total_no_discount", "total_discount")])) {
        if (!(as.character(l) %in% names(g$left))) next
        grid.rect(x = unit(g$l(l) - 0.6 * g$charw, "native"), y = unit(g$y(l), "native"),
                  width = unit(g$r(l) - g$l(l) + 1.2 * g$charw, "native"), height = unit(g$th + 0.3, "native"),
                  just = c("left", "centre"), gp = gpar(col = pc[["total"]], fill = NA, lwd = 1.5))
      }
    }
  }

  if (annotate) {
    # words with a low OCR confidence (product block)
    if (!is.null(df$conf) && blk) {
      lc = df$isPROD & !is.na(df$conf) & df$conf < low_conf
      if (any(lc)) grid.segments(x0 = unit(df$left[lc], "native"), x1 = unit(df$left[lc] + df$wd[lc], "native"),
                                 y0 = unit(mx - df$ln[lc] - 1.02, "native"), y1 = unit(mx - df$ln[lc] - 1.02, "native"),
                                 gp = gpar(col = pc[["problem"]], lty = "11", lwd = 1.2))
    }
    if (blk) {
      draw_discount_links(x, g)
      draw_sum_check(x, g)
    }
  }

  grid.draw(g_txt)

  if (!is.null(file)) dev.off()

}

# Colors used in plot.rdu (also used for the legend in the dashboard)
rdu_colors = c(
  word              = "#000000", # OCR word
  removed           = "#cc2222", # OCR word removed (font size)
  other             = "#808080", # line without a role in this stage
  anchor            = "#0e8a8a", # line with a product anchor
  product           = "#2357c4", # product line (with its price) / product block
  discount          = "#b85a00", # discount line, discount link, discount column
  total             = "#1e8449", # subtotal and total (paid)
  problem           = "#cc2222", # price without product, product without price, misread price
  block             = "#5b6675", # border of the product block
  column            = "#8a95a3", # border of the template columns products and prices
  link              = "#8a95a3"  # connectors of the sum check
)

# Has the product block been found (and is it on the plot)?
has_block = function(meta, df) {
  !is.null(meta$ln_prod_start) && !is.null(meta$ln_prod_end) && !is.na(meta$ln_prod_start) && !is.na(meta$ln_prod_end) &&
    any(df$ln >= meta$ln_prod_start & df$ln <= meta$ln_prod_end)
}

# Role of the lines in stage 5: product (a product with its price, including the quantity line
# with the price), discount, total (subtotal and total paid) and problem (a price without a
# product, a product without a price, or a misread price)
line_roles = function(x) {
  lns = x$meta$lns
  tab = if (is.data.frame(x$table_processed)) x$table_processed else x$table_raw
  tab = if (is.data.frame(tab)) tab[!is.na(tab$ln), ] else data.frame(ln = integer(), price = numeric())
  price = if (is.character(tab$price)) edit_price_vec(tab$price) else tab$price
  ql = x$throughput$quantity_lines
  ln_price = tab$ln
  if (is.data.frame(ql) && nrow(ql)) ln_price[tab$ln %in% ql$ln] = ql$ln_qty[match(tab$ln[tab$ln %in% ql$ln], ql$ln)]
  qr = x$quality$rows
  outlier = if (is.data.frame(qr) && nrow(qr)) qr$ln[grepl("price_outlier", qr$flags)] else integer(0)
  priced = !is.na(price)
  orphan_prices = setdiff(lns$prices, c(tab$ln, ln_price, lns$products, x$throughput$skipped_in_total$ln))
  list(product = unique(c(tab$ln[priced], ln_price[priced])),
       discount = lns$discounts,
       total = c(lns$total_no_discount, lns$total_discount),
       problem = unique(c(outlier, ln_price[tab$ln %in% outlier], tab$ln[!priced], orphan_prices)))
}

# Columns of a template as dashed borders (x positions relative to the image width), within the
# product block (block: first and last line) or over the full height
# layout: column alignment (see estimate_layout); lines: data.frame(ln, y (relative to the image
# width), yplot (native y of the plot)): the columns are drawn as polygons through the lines
draw_template_columns = function(tp, dm, layout = NULL, lines = NULL, block = NULL, mx = NULL) {
  cols = list(products = list(tp$products, rdu_colors[["column"]]),
              prices = list(tp$prices, rdu_colors[["column"]]),
              discount = list(tp$discount, rdu_colors[["discount"]]))
  if (!is.null(block) && !is.null(mx)) {
    ytop = mx - block[1] + 0.1
    ybot = mx - block[2] - 0.8
  } else {
    ytop = NULL
  }
  for (nm in names(cols)) {
    pos = cols[[nm]][[1]]
    col = cols[[nm]][[2]]
    if (is.null(pos$from) || is.null(pos$to)) next
    gp = gpar(col = col, fill = NA, lty = "22", lwd = 1.2)
    if (!is.null(layout) && !is.null(lines) && nrow(lines) >= 2) {
      lines = lines[order(lines$yplot), ]
      if (!is.null(ytop)) {
        lines = lines[lines$ln >= block[1] & lines$ln <= block[2], ]
        if (nrow(lines) < 2) next
        # extend to the borders of the block
        lines = rbind(lines[1, ], lines, lines[nrow(lines), ])
        lines$yplot[1] = ybot
        lines$yplot[nrow(lines)] = ytop
      }
      xl = layout_inverse(pos$from, lines$y, layout) * dm[2]
      xr = layout_inverse(pos$to, lines$y, layout) * dm[2]
      grid.polygon(x = unit(c(xl, rev(xr)), "native"), y = unit(c(lines$yplot, rev(lines$yplot)), "native"), gp = gp)
      x_lab = if (nm != "discount") xl[length(xl)] else xl[1]
    } else {
      if (!is.null(ytop)) {
        grid.rect(x = unit(pos$from * dm[2], "native"), width = unit((pos$to - pos$from) * dm[2], "native"),
                  y = unit(ybot, "native"), height = unit(ytop - ybot, "native"), just = c("left", "bottom"), gp = gp)
      } else {
        grid.rect(x = unit(pos$from * dm[2], "native"), width = unit((pos$to - pos$from) * dm[2], "native"),
                  y = unit(0, "npc"), height = unit(1, "npc"), just = c("left", "bottom"), gp = gp)
      }
      x_lab = pos$from * dm[2]
    }
    # label at the top (discount at the bottom, since it often overlaps with products)
    top = nm != "discount"
    grid.text(nm, x = unit(x_lab, "native") + unit(2, "mm"),
              y = if (top) unit(1, "npc") - unit(2, "mm") else unit(2, "mm"),
              just = c("left", if (top) "top" else "bottom"), gp = gpar(col = col, fontface = "bold"))
  }
}

# Connectors from each discount line to the product(s) it is assigned to: horizontal to a vertical
# lane, vertical to the product, horizontal to the product. Inline discounts (in the product block)
# are linked at the amounts (just left of them), discounts of the discount block at the product
# names (left of the product block). Connectors that overlap vertically get different lanes (the
# shortest closest to the text); where a horizontal line crosses another lane it makes a small
# bridge. g: geometry of the lines (see plot.rdu)
draw_discount_links = function(x, g) {
  links = list()
  add = function(from, to, lty = "solid", side = "amount") {
    if (length(from) && !is.na(from) && length(to)) links[[length(links) + 1]] <<- data.frame(from = from, to = to, lty = lty, side = side)
  }
  # inline discounts (rdu_extract_table)
  dl = x$throughput$discount_links
  if (is.data.frame(dl)) for (k in seq_len(nrow(dl))) if (dl$ln[k] != dl$ln_product[k]) add(dl$ln[k], dl$ln_product[k])
  # discounts read without minus sign (rdu_process_table)
  sf = x$throughput$sign_fixed
  if (is.data.frame(sf)) for (k in seq_len(nrow(sf))) add(sf$ln[k], sf$ln_product[k], lty = "22")
  # discount block (rdu_process_table)
  ds = x$throughput$discounts
  unassigned = integer(0)
  if (is.data.frame(ds) && !is.null(ds$ln_discount)) {
    for (k in seq_len(nrow(ds))) {
      if (is.na(ds$ln_discount[k])) next
      if (ds$how[k] == "unassigned") {
        unassigned = c(unassigned, ds$ln_discount[k])
      } else {
        to = suppressWarnings(as.integer(strsplit(ds$ln[k], ",")[[1]]))
        add(ds$ln_discount[k], to[!is.na(to)], lty = if (ds$how[k] == "marked") "22" else "solid", side = "name")
      }
    }
  }
  col = rdu_colors[["discount"]]
  # the line with the amount: the amount of a discount line can be on the next line
  amount_ln = function(l) ifelse(is.na(g$a(l)) & !is.na(g$a(l + 1L)), l + 1L, l)
  # x of the end points: just left of the amount, or just left of the text
  x_amount = function(l) {
    v = g$a(l)
    ifelse(is.na(v), g$r(l) + 0.5 * g$charw, v) - 0.3 * g$charw
  }
  x_name = function(l) g$l(l) - 0.3 * g$charw

  # x_lim: the lanes are left of this x as well; gap: between the lanes
  draw_lanes = function(lk, xt, x_lim, gap) {
    grp = split(lk, paste(lk$from, lk$lty))
    span = vapply(grp, function(d) diff(range(g$y(c(d$from, d$to)))), numeric(1))
    grp = grp[order(span)]
    lanes = list()
    lane = integer(length(grp))
    for (k in seq_along(grp)) {
      r = range(g$y(c(grp[[k]]$from, grp[[k]]$to)))
      j = 1L
      while (j <= length(lanes) && any(vapply(lanes[[j]], function(o) r[1] <= o[2] + 0.4 && r[2] >= o[1] - 0.4, logical(1)))) j = j + 1L
      if (j > length(lanes)) lanes[[j]] = list()
      lanes[[j]] = c(lanes[[j]], list(r))
      lane[k] = j
    }
    # the lanes start just left of the text of the connectors that overlap vertically (clusters),
    # so that a connector far from the others is not pushed to the left by them
    rg = lapply(grp, function(d) range(g$y(c(d$from, d$to))))
    cl = seq_along(grp)
    for (it in seq_along(grp)) for (a in seq_along(grp)) for (b in seq_along(grp)) {
      if (rg[[a]][1] <= rg[[b]][2] + 0.4 && rg[[a]][2] >= rg[[b]][1] - 0.4) cl[a] = cl[b] = min(cl[a], cl[b])
    }
    x_txt = vapply(grp, function(d) min(xt(unique(c(d$from, d$to)))), numeric(1))
    x_base = vapply(cl, function(c0) min(c(x_txt[cl == c0], x_lim)), numeric(1)) - 0.5 * g$charw
    xl = x_base - (lane - 1) * gap
    vint = lapply(seq_along(grp), function(k) c(x = xl[k], range(g$y(c(grp[[k]]$from, grp[[k]]$to)))))
    # horizontal line from x0 to x1 (x0 < x1) at y, with bridges over the other lanes
    hline = function(x0, x1, y, k, arr) {
      cr = vapply(vint[-k], function(v) if (v[1] > x0 + 1e-6 && v[1] < x1 - 1e-6 && y > v[2] + 0.05 && y < v[3] - 0.05) v[1] else NA_real_, numeric(1))
      cr = sort(cr[!is.na(cr)])
      rx = 0.3 * g$charw
      th = seq(pi, 0, length.out = 8)
      px = x0
      py = y
      for (c0 in cr) {
        px = c(px, c0 + rx * cos(th))
        py = c(py, y + 0.35 * sin(th))
      }
      px = c(px, x1)
      py = c(py, y)
      grid.lines(x = unit(px, "native"), y = unit(py, "native"),
                 arrow = if (arr) arrow(angle = 25, length = unit(1.8, "mm"), type = "closed"),
                 gp = gpar(col = col, fill = col, lty = grp[[k]]$lty[1], lwd = 2, linejoin = "mitre"))
    }
    for (k in seq_along(grp)) {
      d = grp[[k]]
      v = vint[[k]]
      grid.segments(x0 = unit(xl[k], "native"), x1 = unit(xl[k], "native"), y0 = unit(v[2], "native"), y1 = unit(v[3], "native"),
                    gp = gpar(col = col, lty = d$lty[1], lwd = 2, lineend = "square"))
      hline(xl[k], xt(d$from[1]), g$y(d$from[1]), k, FALSE)
      for (t in unique(d$to)) hline(xl[k], xt(t), g$y(t), k, TRUE)
    }
  }

  if (length(links)) {
    lk = do.call(rbind, links)
    lk = lk[as.character(lk$from) %in% names(g$left) & as.character(lk$to) %in% names(g$left), ]
    # at the amounts
    la = lk[lk$side == "amount", ]
    if (nrow(la)) {
      la$from = amount_ln(la$from)
      la$to = amount_ln(la$to)
      draw_lanes(la, x_amount, Inf, 0.7 * g$charw)
    }
    # at the product names: left of the product block
    ln = lk[lk$side == "name", ]
    if (nrow(ln)) {
      draw_lanes(ln, x_name, g$blk[["left"]], 1.5 * g$charw)
    }
  }
  # discounts that could not be assigned to a product
  for (l in unique(unassigned)) {
    if (!(as.character(l) %in% names(g$left))) next
    grid.points(x = unit(x_name(l) - 0.5 * g$charw, "native"), y = unit(g$y(l), "native"), pch = 4, size = unit(0.8 * g$cex, "char"),
                gp = gpar(col = rdu_colors[["problem"]], lwd = 2))
  }
}

# Sum check (at the right of the product block): a bracket with a dot for every amount that is
# summed, and boxes with the computed sums next to the subtotal and total on the receipt.
# g: geometry of the lines (see plot.rdu)
draw_sum_check = function(x, g) {
  pc = rdu_colors
  tab = if (is.data.frame(x$table_processed)) x$table_processed else x$table_raw
  if (!is.data.frame(tab)) return(invisible())
  tab = tab[!is.na(tab$ln), ]
  price = if (is.character(tab$price)) edit_price_vec(tab$price) else tab$price
  ql = x$throughput$quantity_lines
  ln_price = tab$ln
  if (is.data.frame(ql) && nrow(ql)) ln_price[tab$ln %in% ql$ln] = ql$ln_qty[match(tab$ln[tab$ln %in% ql$ln], ql$ln)]
  qr = x$quality$rows
  outlier = if (is.data.frame(qr) && nrow(qr)) tab$ln %in% qr$ln[grepl("price_outlier", qr$flags)] else rep(FALSE, nrow(tab))
  sk = x$throughput$skipped_in_total
  num = function(v) { v = suppressWarnings(as.numeric(unlist(v))); if (length(v)) v[1] else NA_real_ }
  sc = x$scores
  si = num(sc$sum_discount_inline)
  if (is.na(si)) si = 0
  # inline discounts: summed in the subtotal (see rdu_check_table)
  dl = x$throughput$discount_links
  sf = x$throughput$sign_fixed
  ln_disc = if (si > 0) c(if (is.data.frame(dl)) dl$ln, if (is.data.frame(sf)) sf$ln) else integer(0)
  ln_disc = ifelse(is.na(g$a(ln_disc)) & !is.na(g$a(ln_disc + 1L)), ln_disc + 1L, ln_disc)
  dots = rbind(data.frame(ln = ln_price, type = ifelse(is.na(price), "missing", ifelse(outlier, "outlier", "price"))),
               if (is.data.frame(sk) && nrow(sk)) data.frame(ln = sk$ln, type = "other"),
               if (length(ln_disc)) data.frame(ln = ln_disc, type = "discount"))
  dots = dots[as.character(dots$ln) %in% names(g$left), ]
  if (!nrow(dots)) return(invisible())

  # amounts moved to another row (folded receipt): a small arrow from the OCR line
  ra = x$throughput$row_alignment
  if (is.data.frame(ra)) {
    mv = ra[ra$ln != ra$ln_ocr & as.character(ra$ln) %in% names(g$left), ]
    for (k in seq_len(nrow(mv))) {
      xm = g$r(mv$ln[k]) + 0.4 * g$charw
      grid.segments(x0 = unit(xm, "native"), x1 = unit(xm, "native"), y0 = unit(g$y(mv$ln_ocr[k]), "native"), y1 = unit(g$y(mv$ln[k]), "native"),
                    arrow = arrow(angle = 25, length = unit(1.2, "mm"), type = "closed"), gp = gpar(col = pc[["link"]], fill = pc[["link"]], lwd = 1))
    }
  }

  val = function(d) if (is.data.frame(d) && nrow(d)) num(d$value) else NA_real_
  ln_nd = x$meta$lns$total_no_discount[1]
  ln_td = x$meta$lns$total_discount[1]
  if (!length(ln_nd) || !(as.character(ln_nd) %in% names(g$left))) ln_nd = NA
  if (!length(ln_td) || !(as.character(ln_td) %in% names(g$left))) ln_td = NA

  sp = num(sc$sum_prices)
  if (is.na(sp)) sp = sum(price, na.rm = TRUE)
  oi = num(sc$other_in_total)
  if (is.na(oi)) oi = if (is.data.frame(sk)) sum(sk$price, na.rm = TRUE) else 0
  sd = num(sc$sum_discount)
  ob = num(sc$other_discount_block)
  if (is.na(ob)) ob = 0
  d_nd = round(val(x$total_no_discount) - (sp + oi - si), 2)
  d_td = if (is.na(sd)) NA_real_ else round(val(x$total_discount) - (sp + oi - sd + ob), 2)
  ok = function(d) !is.na(d) && abs(d) < 0.005
  ok_td = ok(d_td)

  eur = function(v) sub("-", "\u2212", sprintf("%.2f", v))
  delta = function(d, decisive = TRUE) {
    if (is.na(d)) return(NULL)
    if (ok(d)) return(list(list("check", pc[["total"]], 2)))
    list(list(paste0("\u0394 ", sub("^([0-9])", "+\\1", eur(d))), if (decisive) pc[["problem"]] else pc[["other"]], 2))
  }

  # bracket
  xb = g$blk[["right"]] + 1.2 * g$charw
  xbox = xb + 2.5 * g$charw
  ys = g$y(dots$ln)
  y_sum = if (!is.na(ln_nd)) g$y(ln_nd) else {
    # no subtotal: below the bracket, but above the box of the total
    yb = min(ys) - 1.5
    if (!is.na(ln_td) && !is.na(sd)) max(yb, g$y(ln_td) + 2.8) else yb
  }
  gp_link = gpar(col = pc[["link"]], lwd = 1.8)
  grid.segments(x0 = unit(xb, "native"), x1 = unit(xb, "native"), y0 = unit(max(ys), "native"), y1 = unit(min(c(ys, y_sum)), "native"), gp = gp_link)
  grid.segments(x0 = unit(xb, "native"), x1 = unit(xbox, "native"), y0 = unit(y_sum, "native"), y1 = unit(y_sum, "native"), gp = gp_link)
  if (!is.na(ln_nd)) grid.segments(x0 = unit(g$r(ln_nd) + 0.5 * g$charw, "native"), x1 = unit(xb, "native"), y0 = unit(y_sum, "native"), y1 = unit(y_sum, "native"), gp = gpar(col = pc[["total"]], lwd = 1.8))
  # symbols: price (dot), deposit etc. (square), inline discount (triangle down), misread price
  # (red dot), product without a price (open red circle)
  dcol = c(price = pc[["product"]], other = pc[["other"]], discount = pc[["discount"]], outlier = pc[["problem"]], missing = pc[["problem"]])
  dpch = c(price = 19, other = 15, discount = 25, outlier = 19, missing = 1)
  dsz = c(price = 0.85, other = 0.8, discount = 0.85, outlier = 0.85, missing = 0.85)
  grid.points(x = unit(rep(xb, nrow(dots)), "native"), y = unit(ys, "native"), pch = dpch[dots$type],
              size = unit(dsz[dots$type] * g$cex, "char"), gp = gpar(col = dcol[dots$type], fill = dcol[dots$type]))

  # box with the sum (and the subtotal check)
  n_items = sum(!is.na(price))
  b1 = draw_box(list(list(list(paste0("\u03A3 ", eur(sp + oi - si)), "#222222", 2)),
                     if (!is.na(ln_nd)) delta(d_nd, decisive = !ok_td)),
                x = xbox, y = y_sum, g = g,
                border = if (is.na(ln_nd)) pc[["link"]] else if (ok(d_nd)) pc[["total"]] else if (ok_td) pc[["link"]] else pc[["problem"]])

  # box with the total
  if (is.na(sd)) return(invisible())
  y_tot = if (!is.na(ln_td)) g$y(ln_td) else b1$bottom - 2
  terms = list(list(paste0("\u2212", eur(sd - si)), pc[["discount"]], 1))
  if (abs(ob) >= 0.005) terms = c(terms, list(list(paste0(" ", if (ob > 0) "+" else "\u2212", eur(abs(ob))), pc[["other"]], 1)))
  # no discounts outside the product block: only the result
  if (abs(sd - si) < 0.005 && abs(ob) < 0.005) terms = NULL
  rows = list(terms, list(list(paste0("= ", eur(sp + oi - sd + ob)), "#222222", 2)),
              if (!is.na(ln_td)) delta(d_td) else list(list("total ?", pc[["problem"]], 2)))
  y_tot = min(y_tot, b1$bottom - length(rows) / 2 - 0.8)
  b2 = draw_box(rows, x = xbox, y = y_tot, g = g,
                border = if (is.na(ln_td)) pc[["problem"]] else if (ok_td) pc[["total"]] else pc[["problem"]])
  xc = xbox + 1.2 * g$charw
  grid.segments(x0 = unit(xc, "native"), x1 = unit(xc, "native"), y0 = unit(b1$bottom, "native"), y1 = unit(b2$top, "native"), gp = gp_link)
  if (!is.na(ln_td)) grid.segments(x0 = unit(g$r(ln_td) + 0.5 * g$charw, "native"), x1 = unit(xbox, "native"), y0 = unit(g$y(ln_td), "native"), y1 = unit(y_tot, "native"), gp = gpar(col = pc[["total"]], lwd = 1.8))
  # other amounts of the discount block (e.g. PLUSPunten): to the connector
  blk = x$throughput$discount_block
  if (is.data.frame(blk)) {
    lo = blk$ln[blk$kind == "other" & !is.na(blk$amount)]
    lo = lo[as.character(lo) %in% names(g$left)]
    for (l in lo) {
      yl = g$y(l)
      if (yl > b1$top || yl < b2$bottom) next
      # next to one of the boxes: to the edge of that box, else to the connector between them
      xe = if (yl > b1$bottom || yl < b2$top) xbox else xc
      grid.segments(x0 = unit(g$r(l) + 0.5 * g$charw, "native"), x1 = unit(xe, "native"), y0 = unit(yl, "native"), y1 = unit(yl, "native"),
                    gp = gpar(col = pc[["link"]], lwd = 1, lty = "22"))
      grid.points(x = unit(xe, "native"), y = unit(yl, "native"), pch = 19, size = unit(0.45 * g$cex, "char"), gp = gpar(col = pc[["link"]]))
    }
  }
  invisible()
}

# Box with rows of text, left aligned at x and vertically centered at y (native units; one line
# of the receipt is 1). rows: list of rows, each a list of segments list(text, color, fontface)
draw_box = function(rows, x, y, g, border) {
  rows = Filter(Negate(is.null), rows)
  n = length(rows)
  pad = 0.6 * g$charw
  # "check": a check mark (drawn, since not all fonts have one)
  wd = function(s) if (s[[1]] == "check") 1.6 * g$charw else as.numeric(convertWidth(stringWidth(s[[1]]), "native")) * g$cex * if (s[[3]] == 2) 1.08 else 1
  widths = vapply(rows, function(r) sum(vapply(r, wd, numeric(1))), numeric(1))
  h = n * 1.15 + 0.4
  top = y + h / 2
  grid.roundrect(x = unit(x, "native"), y = unit(top, "native"), width = unit(max(widths) + 2 * pad, "native"), height = unit(h, "native"),
                 just = c("left", "top"), r = unit(2, "pt"), gp = gpar(col = border, fill = "white", lwd = 1.5))
  for (i in seq_len(n)) {
    xi = x + pad
    yi = top - 0.2 - (i - 0.5) * 1.15
    for (s in rows[[i]]) {
      if (s[[1]] == "check") {
        grid.lines(x = unit(xi + c(0.1, 0.5, 1.4) * g$charw, "native"), y = unit(yi + c(0, -0.35, 0.4), "native"),
                   gp = gpar(col = s[[2]], lwd = 2.5))
        xi = xi + wd(s)
        next
      }
      grid.text(s[[1]], x = unit(xi, "native"), y = unit(yi, "native"), just = c("left", "centre"),
                gp = gpar(col = s[[2]], cex = g$cex, fontface = s[[3]]))
      xi = xi + wd(s)
    }
  }
  invisible(list(top = top, bottom = top - h))
}
