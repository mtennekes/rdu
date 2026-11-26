# Discounts
#
# Discounts appear in two places on a receipt:
# * inline, in the product block, e.g. "KORTING PUNTJES EN BOLLEN -0,58" (Hoogvliet) or
#   "Lidl Plus korting -1,00": lines with a discount keyword (template: discount$text) or with a
#   negative amount;
# * in a discount block between the subtotal and the total, e.g. "1X ACTIE AVOCADO €-0,48" (Plus)
#   or "BONUS AHNECTARINE -1,10" (AH). Configured in the template with discount_block.
#
# Each discount is linked to the product(s) it belongs to by matching its description to the
# product names (see link_discount). Inline discounts that cannot be linked belong to the
# preceding product. Block discounts that cannot be linked are distributed over the products
# marked as discounted (e.g. the AH "B" marker), proportionally to their price. Finally, when both
# totals are known, the part of the total discount that could not be read (total without
# discount + other amounts - total - discounts read) is distributed in the same way.
#
# A product never gets more discount than its price, and deposit lines (statiegeld) never get a
# discount. What cannot be assigned (no link and no marked products, or more than the products
# can take) is put in a separate row of the product table (product unassigned_discount_label,
# price 0), so the net prices still add up to the total paid, without lowering the prices of
# products that were not discounted.

# Words that are removed from descriptions before linking (generic words in discount lines and
# brand names that occur in many product names)
discount_stopwords = c("ACTIE", "BONUS", "ZEGEL", "ZEGELS", "KORTING", "ALLE", "AH", "JUMBO", "PLUS",
                       "LIDL", "HOOGVLIET", "VOOR", "PER", "STUKS", "STUK", "VAN", "DE", "HET", "EN",
                       "IN", "OP", "PRIJS", "VERLAAGD", "GRATIS", "EXTRA", "BOX", "VOORDEEL", "EUR",
                       "VOUCHER", "COUPON", "DIGITAAL", "SPAARACTIE")

# Discount keywords that are also removed when misread by one character (e.g. "ATIE", "B0NUS"):
# a misread "ACTIE" would otherwise be linked to "STATIEGELD"
discount_stopwords_fuzzy = c("ACTIE", "BONUS", "ZEGEL", "ZEGELS", "KORTING", "COUPON", "VOORDEEL", "SPAARACTIE")

# Label of the row with the discount that cannot be assigned to products
unassigned_discount_label = "(korting niet toegewezen)"

# Is the product a deposit line (statiegeld, emballage)?
is_deposit = function(products) {
  p = gsub("[^A-Z]", "", toupper(products))
  vapply(p, function(x) {
    nchar(x) >= 5 && (fuzzy_substring_distance(x, "STATIEGELD") <= 2 || fuzzy_substring_distance(x, "EMBALLAGE") <= 2)
  }, logical(1), USE.NAMES = FALSE)
}

# Words (letters only, upper case, at least 3 characters) of a description, without stopwords
desc_words = function(x, stop = discount_stopwords) {
  x = toupper(x)
  x = gsub("[^A-Z]+", " ", x)
  w = strsplit(trimws(x), " +")[[1]]
  w = w[nchar(w) >= 3 & !(w %in% stop)]
  if (!length(w)) return(w)
  near = vapply(w, function(t) nchar(t) >= 4 && any(stringdist::stringdist(t, discount_stopwords_fuzzy, method = "osa") <= 1), logical(1))
  w[!near]
}

# Link a discount description to products: the index of the best matching product(s) (ties: all),
# or integer(0) when no product matches well enough. Words of 4 or more characters of the
# description are looked up in the product name (with spaces removed) and vice versa, as fuzzy
# substrings, allowing floor((nchar - 1) / 4) errors (so 0 for 4 letters, 2 for 9 letters); the
# score is the distance relative to the length of the word. Matching both ways
# is needed for abbreviated, concatenated descriptions such as "AHNECTARINE" (product
# "NECTARINES") or "ALLEMILKACHO" (product "MILKA CHOC").
link_discount = function(desc, products, max_rel = 0.25, stop = discount_stopwords) {
  score = function(text, words) {
    vapply(words, function(t) {
      d = fuzzy_substring_distance(text, t)
      if (d <= (nchar(t) - 1) %/% 4) d / nchar(t) else Inf
    }, numeric(1))
  }
  dw = desc_words(desc, stop)
  if (!length(dw) || !length(products)) return(integer(0))
  dc = paste(dw, collapse = "")
  sc = vapply(products, function(p) {
    pw = desc_words(p, stop)
    if (!length(pw)) return(Inf)
    pc = paste(pw, collapse = "")
    d4 = dw[nchar(dw) >= 4]
    p4 = pw[nchar(pw) >= 4]
    s1 = score(pc, d4)
    s2 = score(dc, p4)
    min(c(s1, s2, Inf))
  }, numeric(1))
  if (!is.finite(min(sc)) || min(sc) > max_rel) return(integer(0))
  which(sc <= min(sc) + 1e-9)
}

# Distribute an amount over products proportionally to their prices (equally if no prices)
distribute = function(amount, prices) {
  w = ifelse(is.na(prices) | prices < 0, 0, prices)
  if (sum(w) <= 0) w = rep(1, length(prices))
  amount * w / sum(w)
}

# Does the text match one of the keywords (fuzzy substring, case insensitive)?
match_any = function(text, kws, tol) {
  if (!length(kws)) return(FALSE)
  any(vapply(kws, function(k) fuzzy_substring_distance(text, k, ignore_case = TRUE) <= kw_tolerance(k, tol), logical(1)))
}

# Amount of a line: the last price in the words (joined without spaces), and whether it is negative
line_amount = function(d) {
  if (!nrow(d)) return(list(value = NA_real_, neg = FALSE))
  txt = d$text[order(d$x)]
  joined = gsub("[\u201a\u201e]", ",", paste(txt, collapse = ""))
  m = regmatches(joined, gregexpr("-?[^0-9-]{0,2}[0-9]+[.,] ?[0-9]{2}(?![0-9])", joined, perl = TRUE))[[1]]
  if (!length(m)) {
    # decimal separator not recognized, at the end of the line: "£-0 48"
    spaced = paste(txt, collapse = " ")
    m = regmatches(spaced, regexpr("-?[^0-9 -]{0,2}[0-9]{1,3} [0-9]{2}\\s*$", spaced))
    m = sub(" ([0-9]{2})\\s*$", ",\\1", m)
  }
  if (!length(m)) return(list(value = NA_real_, neg = FALSE))
  last = m[length(m)]
  list(value = edit_price_vec(sub("^-?[^0-9]*", "", last)), neg = grepl("^-", last))
}

# Parse the discount block: lines lns of the OCR words df (columns ln, text, x)
# cfg: template discount_block (discount: keywords of discount lines; ignore: keywords of lines to ignore)
# returns data.frame(ln, text, desc, amount, kind) with kind "discount" or "other" (amount NA:
# a discount line of which the amount could not be read)
parse_discount_block = function(df, lns, cfg, params) {
  empty = data.frame(ln = integer(), text = character(), desc = character(), amount = numeric(), kind = character())
  if (is.null(cfg) || !length(lns)) return(empty)
  tol = params$discount_tolerance
  rows = list()
  prev_desc = NULL
  for (l in lns) {
    d = df[df$ln == l, ]
    if (!nrow(d)) next
    d = d[order(d$x), ]
    text = paste(d$text, collapse = " ")
    if (match_any(text, cfg$ignore, 1)) {
      prev_desc = NULL
      next
    }
    a = line_amount(d)
    desc = text
    # description on the previous line (e.g. "1x VOUCHER DAGJEUIT" / "SALADES €-2,28"), when this
    # line has no description of its own
    if (!is.null(prev_desc) && !length(desc_words(desc))) desc = paste(prev_desc, desc)
    is_disc = match_any(desc, cfg$discount, tol) || a$neg
    if (is.na(a$value)) {
      # no amount: may be the description of the next line
      prev_desc = text
      if (is_disc) rows[[length(rows) + 1]] = data.frame(ln = l, text = text, desc = desc, amount = NA_real_, kind = "discount")
      next
    }
    prev_desc = NULL
    rows[[length(rows) + 1]] = data.frame(ln = l, text = text, desc = desc, amount = a$value, kind = if (is_disc) "discount" else "other")
  }
  if (!length(rows)) return(empty)
  out = do.call(rbind, rows)
  # a discount line without amount that is the description of the next line is not a separate discount
  out[!(is.na(out$amount) & (out$ln + 1L) %in% out$ln[!is.na(out$amount)]), ]
}

# Apply the discounts (see the top of this file) to the product table
# tab: data.frame with ln, product, price, discount (NA = marked as discounted, amount unknown);
# inline discounts are already in tab$discount
# returns tab (with a row unassigned_discount_label if needed), with attribute "discounts": per
# (part of a) discount the amount, the products it is assigned to (ln) and how: "name" (linked
# by name), "marked" (spread over the marked products) or "unassigned", and the line of the
# discount (ln_discount; NA for the part of the total discount that could not be read)
apply_discounts = function(tab, block, tnd = NA, td = NA) {
  marked = is.na(tab$discount)
  tab$discount[marked] = 0
  log = list()
  if (!nrow(tab)) return(tab)
  deposit = is_deposit(tab$product)
  marked = marked & !deposit
  linked = rep(FALSE, nrow(tab))
  unassigned = 0

  # assign amount to products idx, proportionally to the price, but at most up to the price;
  # returns the rest
  assign = function(desc, amount, idx, how, src = NA_integer_) {
    idx = idx[!deposit[idx]]
    room = pmax(0, ifelse(is.na(tab$price[idx]), 0, tab$price[idx]) - tab$discount[idx])
    idx = idx[room > 0.005]
    room = room[room > 0.005]
    if (!length(idx) || amount < 0.005) return(amount)
    a = min(amount, sum(room))
    tab$discount[idx] <<- tab$discount[idx] + a * room / sum(room)
    log[[length(log) + 1]] <<- data.frame(desc = desc, amount = round(a, 2), ln = paste(tab$ln[idx], collapse = ","), how = how, ln_discount = src)
    amount - a
  }
  # assign to idx (linked by name), then the marked products, the rest is unassigned
  # a linked product without price (not readable) gets the rest of the amount: it is known to
  # belong to that product (its net price is unknown as well)
  assign_all = function(desc, amount, idx, src = NA_integer_) {
    rest = assign(desc, amount, idx, "name", src)
    np = idx[is.na(tab$price[idx]) & !deposit[idx]]
    if (length(np) && rest >= 0.005) {
      tab$discount[np] <<- tab$discount[np] + rest / length(np)
      log[[length(log) + 1]] <<- data.frame(desc = desc, amount = round(rest, 2), ln = paste(tab$ln[np], collapse = ","), how = "name", ln_discount = src)
      rest = 0
    }
    rest = assign(desc, rest, which(marked & !linked), "marked", src)
    rest = assign(desc, rest, which(marked), "marked", src)
    if (rest >= 0.005) {
      unassigned <<- unassigned + rest
      log[[length(log) + 1]] <<- data.frame(desc = desc, amount = round(rest, 2), ln = "", how = "unassigned", ln_discount = src)
    }
  }

  unread_targets = integer(0)
  if (!is.null(block) && nrow(block)) {
    ks = which(block$kind == "discount")
    # implausible amount (larger than the sum of the prices): not used
    ks = ks[is.na(block$amount[ks]) | block$amount[ks] <= sum(tab$price, na.rm = TRUE)]
    links = lapply(ks, function(k) which(!deposit)[link_discount(block$desc[k], tab$product[!deposit])])
    for (j in seq_along(ks)) linked[links[[j]]] = TRUE
    # first the discounts linked by name, so that the marked products are still available for
    # them, then the others
    for (j in order(!lengths(links))) {
      k = ks[j]
      if (is.na(block$amount[k])) {
        unread_targets = c(unread_targets, links[[j]])
        next
      }
      assign_all(block$desc[k], block$amount[k], links[[j]], block$ln[k])
    }
  }
  # part of the total discount that could not be read
  if (!is.na(tnd) && !is.na(td)) {
    other = if (is.null(block)) 0 else sum(block$amount[block$kind == "other"], na.rm = TRUE)
    read = if (is.null(block)) 0 else sum(block$amount[block$kind == "discount"], na.rm = TRUE)
    R = round(tnd + other - td - read, 2)
    # only when it is known that there is a discount that could not be read: unreadable discount
    # lines or marked products that did not get a discount yet
    if (R > 0.005 && R < tnd && (any(block$kind == "discount" & is.na(block$amount)) || any(marked & !linked))) {
      assign_all("(not readable: total without discount - total - discounts read)", R, unique(unread_targets))
    }
  }
  tab$discount = round(tab$discount, 2)
  if (unassigned >= 0.005) {
    row = tab[1, , drop = FALSE]
    row[1, ] = NA
    row$product = unassigned_discount_label
    row$price = 0
    row$discount = round(unassigned, 2)
    tab = rbind(tab, row)
  }
  attr(tab, "discounts") = if (length(log)) do.call(rbind, log) else NULL
  tab
}

# Amounts read without their minus sign (e.g. "-18,99" read as "18,99"): such a discount line then
# looks like a product. If the sum of the prices is too high by exactly twice the amount of one or
# two product lines, and this is confirmed by the total discount on the receipt (a line after the
# product block with "korting" or "voordeel" and an amount equal to these amounts, possibly plus
# the discounts that were read), these lines are discounts. They are linked to a product by name,
# or else to the preceding product with a price that is high enough, and removed from the table.
# tab: product table (numeric price and discount); returns tab with attribute "sign_fixed"
# (data.frame(ln, product, amount, ln_product)), or tab unchanged
fix_lost_signs = function(tab, r, max_k = 2L) {
  num = function(x) {
    x = suppressWarnings(as.numeric(unlist(x)))
    if (length(x)) x[1] else NA_real_
  }
  td = if (is.data.frame(r$total_discount) && nrow(r$total_discount)) num(r$total_discount$value) else NA_real_
  if (is.na(td) || !nrow(tab) || any(is.na(tab$price))) return(tab)
  blk = r$throughput$discount_block
  blk_disc = if (is.null(blk)) 0 else sum(blk$amount[blk$kind == "discount"], na.rm = TRUE)
  blk_other = if (is.null(blk)) 0 else sum(blk$amount[blk$kind == "other"], na.rm = TRUE)
  other = sum(r$throughput$skipped_in_total$price, na.rm = TRUE)
  disc_read = sum(tab$discount, na.rm = TRUE) + blk_disc
  excess = sum(tab$price) - disc_read + other + blk_other - td
  if (excess < 0.01) return(tab)

  cand = which(tab$price > 0 & !is.na(tab$discount) & tab$discount == 0 & !is_deposit(tab$product))
  hits = NULL
  for (k in seq_len(min(max_k, length(cand)))) {
    cmb = utils::combn(length(cand), k)
    ok = which(abs(2 * colSums(matrix(tab$price[cand[cmb]], nrow = k)) - excess) < 0.005)
    if (length(ok)) {
      hits = if (length(ok) == 1) cand[cmb[, ok]] else NULL
      break
    }
  }
  if (is.null(hits)) return(tab)

  # confirmation: the total discount on the receipt
  x = sum(tab$price[hits])
  tl = r$throughput$text_lines
  after = seq_along(tl) > (if (is.null(r$meta$ln_prod_end)) 0 else r$meta$ln_prod_end)
  disc_lines = tl[after & grepl("korting|voordeel", tl, ignore.case = TRUE)]
  amounts = as.numeric(gsub(",", ".", unlist(regmatches(disc_lines, gregexpr("[0-9]+[.,][0-9]{2}", disc_lines)))))
  if (!any(abs(amounts - x) < 0.005 | abs(amounts - x - disc_read) < 0.005)) return(tab)

  others = setdiff(seq_len(nrow(tab)), hits)
  fixed = do.call(rbind, lapply(hits, function(i) {
    a = tab$price[i]
    j = link_discount(tab$product[i], tab$product[others], max_rel = 0.15)
    target = if (length(j) == 1) others[j] else {
      prev = others[others < i & tab$price[others] >= a - 0.005]
      if (length(prev)) max(prev) else NA_integer_
    }
    data.frame(i = i, ln = tab$ln[i], product = tab$product[i], amount = a, target = target)
  }))
  if (any(is.na(fixed$target))) return(tab)
  for (k in seq_len(nrow(fixed))) {
    t = fixed$target[k]
    tab$discount[t] = (if (is.na(tab$discount[t])) 0 else tab$discount[t]) + fixed$amount[k]
  }
  fixed$ln_product = tab$ln[fixed$target]
  tab = tab[-hits, ]
  attr(tab, "sign_fixed") = fixed[, c("ln", "product", "amount", "ln_product")]
  tab
}
