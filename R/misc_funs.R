find_kde_peak <- function(x, bandwidth = NULL, grid_size = 1024) {
  print("x")
  print(x)
  print("END x")
  # Check if x is numeric
  if (!is.numeric(x)) {
    stop("Input 'x' must be a numeric vector.")
  }

  # Remove NA values
  x <- na.omit(x)

  # If no bandwidth is provided, use the default (Sheather-Jones)
  if (is.null(bandwidth)) {
    bandwidth <- "SJ"  # Could also use "nrd0" (Silverman's rule), "ucv", "bcv", or "SJ-ste"
  }

  # Perform Kernel Density Estimation
  print(x)
  print(bandwidth)
  print(grid_size)
  dens <- density(x, bw = bandwidth, n = grid_size)

  # Find the x-value corresponding to the maximum density
  peak_x <- dens$x[which.max(dens$y)]
  peak_y <- max(dens$y)

  # Return a list containing the peak x-value, the density object, and the peak density
  return(list(peak_x = peak_x, density = dens, peak_y = peak_y))
}

#' Fuzzy substring distance
#'
#' Fuzzy substring distance
#'
#' @param texts vector of texts
#' @param pattern pattern to look for
#' @param ignore_case should the matching be case insensitive?
#' @param ... arguments passed on to `stringdist::stringdist()`
#' @return distance per text
fuzzy_substring_distance <- function(texts, pattern, ignore_case = FALSE, ...) {
  if (ignore_case) {
    texts <- tolower(texts)
    pattern <- tolower(pattern)
  }
  n <- nchar(pattern)
  result <- numeric(length(texts))
  for (i in seq_along(texts)) {
    txt <- texts[i]
    m <- nchar(txt)
    if (m < n) {
      result[i] <- stringdist::stringdist(txt, pattern, ...)
    } else {
      starts <- 1:(m - n + 1)
      ends <- n:(m)
      substrings <- mapply(substr, txt, starts, ends)
      distances <- stringdist::stringdist(substrings, pattern, ...)
      result[i] <- min(distances)
    }
  }
  return(result)
}



# Tolerance (maximum string distance) for a keyword: at most tol, and at most a third of the
# number of characters, so that short keywords (e.g. "B" or "Klant") do not match almost anything
kw_tolerance = function(kw, tol) min(tol, nchar(kw) %/% 3)

# Threshold for the required keywords of a shop of which a unique keyword is found
tolerance_required_unique = function(params) {
  if (is.null(params$match_tolerance_required_unique)) 2 * params$match_tolerance_required else params$match_tolerance_required_unique
}

count_letters <- function(x) nchar(gsub("[^a-zA-Z]", "", x))
count_numbers <- function(x) nchar(gsub("[^0-9]", "", x))

# Heuristieken -----------------------------------------------------------------

# Regular expression to match numbers with optional minus sign,
# commas or dots as decimal separators, and thousands separators.
# Handles variations like "-123.45", "123,456.78", "-1.234,56"
regex_numeric <- "^-?\\d{1,3}(?:[.,]\\d{3})*(?:[.,]\\d+)?$"
regex_uppercase <- "^[A-Z]+$"
regex_multiplier <- "^\\d+\\s*[Xx]$"
regex_special <- "^[^a-zA-Z0-9]+$"
regex_any_letter <- "[a-zA-Z]"
regex_any_number <- "[0-9]"

only_uppercase <- function(x) grepl(regex_uppercase, x)
no_lowercase <- function(x) x == toupper(x)

is_number <- function(x) {
  n_numbers <- count_numbers(x)

  !is.na(x) & n_numbers > 0 & (n_numbers > (nchar(x) - 3))
}
is_multiplier <- function(x) grepl(regex_multiplier, x)
is_special <- function(x) grepl(regex_special, x)
contains_letter <- function(x) grepl(regex_any_letter, x)
contains_number <- function(x) grepl(regex_any_number, x)



# convert a string to numeric:
# - anything is accept that contains at least one number and at most one , or . inside the string (otherwise it is not clear where the decimal symbol would be)
# - note: heading/training decimals symbols will be disregarded, because these only would appear if there is a number next to it. In case of two neighboring numbers, the second one is regarded as number behind the decimal symbol
convert_to_numeric <- function(x) {
  x <- gsub(",", ".", x)
  x <- gsub("^[.]+|[.]+$", "", x) # remove head/trail .
  x <- gsub("[^0-9.]", "", x) # Remove non-number characters (except .)
  y = suppressWarnings(as.numeric(x))
  ifelse(is.na(y), NA_character_, x)
}

convert_multi = function(x) {

  if (length(x) > 1) {
    x = sapply(x, convert_to_numeric)
    y = as.numeric(x)
    if (any(is.na(y)) | any(y != round(y))) {
      paste0(x, collapse = "")
    } else {
      paste0(x, collapse = ".")
    }
  } else {
    convert_to_numeric(x)
  }
}

multiplier_values <- function(x) {
  ifelse(
    is_multiplier(x),
    gsub("X", "", x), # Remove "X" and convert to numeric
    NA_character_
  ) |>
    as.integer()
}


subset_df = function(df, xmin, xmax, lnset = NULL) {
  if (is.null(lnset)) {
    df %>%
      filter(x >= xmin,
             x <= xmax)
  } else {
    df %>%
      filter(x >= xmin,
             x <= xmax,
             ln %in% lnset)
  }
}

create_lines = function(df) {
  df_set = split(df, df$ln)
  txts = lapply(df_set, function(d) {
    x = paste(arrange(d, x)$text, collapse = " ")
    gsub("(\\d)([.,])\\s+(\\d)", "\\1\\2\\3", x)
  })
  if (length(txts)) {
    txts_vec = unname(unlist(txts))
  } else {
    txts_vec = character(0)
  }
  data.frame(ln = as.integer(names(txts)),
             text = txts_vec)
}


edit_price_vec = function(prijzen, keep_0 = FALSE) {
  # Stap 0: gemaskeerde nummers (bonuskaart, pinpas: "xX3334", "xxxx1075") zijn geen prijs
  masked = grepl("[xX\u00d7*]{2,}[0-9]{2,}", prijzen)

  # Stap 1: Vervang () door 0
  prijzen <- gsub("\\(\\)", "0", prijzen)

  # Stap 1b: lage aanhalingstekens (OCR van een komma) worden een komma
  prijzen <- gsub("[\u201a\u201e]", ",", prijzen)

  # Stap 1c: twee aan elkaar geplakte bedragen (stukprijs en bedrag, "3,156,30" = 3,15 en 6,30): het laatste
  prijzen <- sub("^(.*[^0-9])?[0-9]+[.,][0-9]{2}([0-9]{1,3}[.,][0-9]{2})$", "\\2", prijzen)

  # Stap 1d: btw-code direct achter het bedrag, als cijfer gelezen (Lidl "4,69 B" -> "4.698",
  # Hoogvliet "1,28 1" -> "1,281"): bedragen hebben twee decimalen, een derde vervalt
  prijzen <- sub("^(.*[0-9][.,][0-9]{2})[0-9]$", "\\1", prijzen)

  # Stap 2: Verwijder ongeldige tekens zoals € en -
  prijzen <- gsub("[^0-9.,]", "", prijzen)  # Verwijder alles behalve cijfers, komma en punt

  # Stap 3: Vervang komma door punt
  prijzen <- gsub(",", ".", prijzen)

  # Stap 4a: verwijder punten aan begin/eind en, bij meerdere punten, alle behalve de laatste
  prijzen <- gsub("^[.]+|[.]+$", "", prijzen)
  prijzen <- gsub("[.](?=.*[.])", "", prijzen, perl = TRUE)

  # Stap 4b: Zet getallen (zonder decimaalteken) met 3 of meer cijfers om naar x.xx
  prijzen <- gsub("^(\\d+)(\\d{2})$", "\\1.\\2", prijzen)

  # Stap 5: Zet "89" om naar "0.89"
  prijzen <- gsub("^([0-9]{2})$", "0.\\1", prijzen)

  # Stap 6: Zet lege of ongeldige waarden om naar NA
  if (keep_0) {
    prijzen <- ifelse(prijzen == "0", "0", ifelse(prijzen == "" | !grepl("^\\d+\\.\\d{2}$", prijzen), NA, prijzen))
  } else {
    prijzen <- ifelse(prijzen == "" | !grepl("^\\d+\\.\\d{2}$", prijzen), NA, prijzen)
  }
  prijzen[masked] <- NA


  # Stap 7: Converteer naar numerieke waarden (optioneel)
  prijzen_num <- as.numeric(prijzen)
  prijzen_num
}

# Pick the price of a line from the words in the price column (data.frame with columns x and
# text, all on the same line). Prices are right aligned, so the rightmost price-like word is
# taken (e.g. "2 x 1,29  2,58": the amount 2,58, not the unit price 1,29). When the OCR split
# a price into two words (e.g. "2," "58"), the last two words are combined.
pick_price = function(d) {
  txt = d$text[order(d$x)]
  # trailing words without digits (markers such as "B" or "*") are ignored
  while (length(txt) > 1 && !grepl("[0-9]", txt[length(txt)])) txt = txt[-length(txt)]
  n = length(txt)
  if (!n) return(NA_character_)
  is_price = function(x) grepl("[0-9][.,][0-9]{2}([^0-9]|$)", x) & !grepl("[0-9][.,][0-9]{3}", x)
  # 1) the rightmost word is a price
  if (is_price(txt[n])) return(txt[n])
  # (with a VAT code read as a digit directly after it, e.g. Hoogvliet "2,721": see edit_price_vec)
  if (grepl("[0-9][.,][0-9]{3}$", txt[n]) && !grepl("[0-9][.,][0-9]{4}", txt[n])) return(txt[n])
  # 2) the last two words form a price (e.g. "2," "58" or "5" ",94")
  if (n >= 2) {
    merged = gsub("([0-9])\\s*([.,])\\s*([0-9])", "\\1\\2\\3", paste(txt[n - 1], txt[n]))
    if (!grepl(" ", merged) && is_price(merged)) return(merged)
    # decimal separator not recognized (e.g. "4" "09")
    prev = gsub("[^0-9]", "", txt[n - 1])
    if (grepl("^[0-9]{1,3}$", prev) && !grepl("[0-9][.,][0-9]", txt[n - 1]) && grepl("^[0-9]{2}$", txt[n])) return(paste0(prev, ",", txt[n]))
  }
  # 3) another word (from right to left) is a price
  ok = which(is_price(txt))
  if (length(ok)) return(txt[max(ok)])
  # 4) the rightmost word with a digit
  has_digit = which(grepl("[0-9]", txt))
  if (length(has_digit)) return(txt[max(has_digit)])
  paste(txt, collapse = " ")
}

# Apply pick_price per line; returns data.frame(ln, text)
create_price_lines = function(df) {
  if (!nrow(df)) return(data.frame(ln = integer(), text = character()))
  s = split(df, df$ln)
  data.frame(ln = as.integer(names(s)), text = vapply(s, pick_price, character(1)), row.names = NULL)
}

# Find a total (e.g. "Totaal" or "Totale bedrag") and its amount.
#
# The keyword is matched (case insensitive) against sequences of words with the same number of
# words, and also against those sequences with the spaces removed, so that "T otaaL" matches
# "Totaal". The tolerance is reduced for short keywords. Lines that match `exclude` better
# (e.g. "Subtotaal" when looking for "Totaal") are skipped. Only lines from `min_ln` onwards are
# considered. Candidates are ranked as before: string distance, distance to the expected x
# position and to the expected chars_per_line (weights params$total_weights). The amount is the
# rightmost price on the line to the right of the keyword, or else on the next line.
#
# df: OCR words (with columns ln, text, x, xr (right edge) and cpl)
# first: take the first matching line instead of the best one
# returns list(ln, df = data.frame(ln, text, value)) (ln = integer(0) when not found)
find_total = function(df, spec, params, min_ln = 1, exclude = NULL, first = FALSE) {
  none = list(ln = integer(0), df = data.frame(ln = integer(), text = character(), value = numeric()))
  if (is.null(spec$text) || !nrow(df)) return(none)
  kw = tolower(spec$text)
  k = length(strsplit(kw, " +")[[1]])
  tol = kw_tolerance(kw, params$total_tolerance$dist)
  df = df[order(df$ln, df$x), ]
  s = split(df, df$ln)
  cand = do.call(rbind, lapply(s, function(d) {
    n = nrow(d)
    if (d$ln[1] < min_ln) return(NULL)
    words = tolower(d$text)
    do.call(rbind, lapply(seq_len(n), function(i) {
      res = NULL
      for (m in unique(c(k, k + 1L))) {
        j = i + m - 1L
        if (j > n) next
        phrase = paste(words[i:j], collapse = " ")
        dist = min(stringdist::stringdist(phrase, kw), if (m > 1) stringdist::stringdist(gsub(" ", "", phrase), gsub(" ", "", kw)) else Inf)
        if (!is.null(exclude) && stringdist::stringdist(phrase, tolower(exclude)) <= dist) next
        res = rbind(res, data.frame(ln = d$ln[1], i = i, j = j, dist = dist, x = d$x[i], xr = d$xr[j], cpl = mean(d$cpl[i:j])))
      }
      res
    }))
  }))
  if (is.null(cand)) return(none)
  cand = cand[cand$dist <= tol, ]
  if (!nrow(cand)) return(none)

  # amount: on the same line, to the right of the keyword, or else on the next line. The words
  # are joined without spaces first (OCR splits like "E63 , 27"); a total requires a decimal
  # separator (so "E15" is not read as 0,15)
  amount_text = function(d) {
    if (!nrow(d)) return(NA_character_)
    joined = gsub("[\u201a\u201e]", ",", paste(d$text[order(d$x)], collapse = ""))
    m = regmatches(joined, gregexpr("[0-9]+[.,][0-9]{2}(?![0-9])", joined, perl = TRUE))[[1]]
    if (length(m)) return(m[length(m)])
    txt = pick_price(d)
    if (grepl("[0-9][.,] ?[0-9]{2}", txt)) txt else NA_character_
  }
  amount = function(cd) {
    d = s[[as.character(cd$ln)]]
    txt = amount_text(d[d$x > cd$xr - 0.005, ])
    val = edit_price_vec(txt)
    if (is.na(val)) {
      nxt = s[[as.character(cd$ln + 1L)]]
      if (!is.null(nxt) && !any(grepl("[a-zA-Z]{3,}", nxt$text))) {
        txt2 = amount_text(nxt)
        val2 = edit_price_vec(txt2)
        if (!is.na(val2)) return(data.frame(ln = cd$ln + 1L, text = txt2, value = val2))
      }
    }
    data.frame(ln = cd$ln, text = if (is.na(txt)) "" else txt, value = val)
  }

  # all readings of the total (also the ones that do not meet the position / font size criteria,
  # e.g. "Totaal: 13,89 EUR" in the payment section), used to verify the selected one
  cand1 = cand[order(cand$dist), ]
  cand1 = cand1[!duplicated(cand1$ln), ]
  readings = vapply(seq_len(nrow(cand1)), function(i) amount(cand1[i, ])$value, numeric(1))

  cpl_exp = if (is.null(spec$chars_per_line)) cand$cpl else spec$chars_per_line
  pos_exp = if (is.null(spec$from)) cand$x else spec$from
  cand$cpl_d = abs(cand$cpl - cpl_exp)
  cand$pos_d = abs(cand$x - pos_exp)
  sel = cand$pos_d <= params$total_tolerance$pos & cand$cpl_d < params$total_tolerance$cpl
  cand = cand[sel, ]
  if (!nrow(cand)) return(none)
  w = params$total_weights
  cand$z = cand$dist * w$dist + cand$pos_d * w$pos + cand$cpl_d * w$cpl
  # first = TRUE: the first line (e.g. the subtotal directly below the products; AH receipts
  # can have a second subtotal after the discounts)
  cand = if (first) cand[order(cand$ln, cand$z), ] else cand[order(cand$z), ]

  # the best candidate with an amount; otherwise the best candidate
  res = NULL
  for (i in seq_len(nrow(cand))) {
    a = amount(cand[i, ])
    if (!is.na(a$value)) {
      res = list(ln = cand$ln[i], df = a)
      break
    }
  }
  if (is.null(res)) return(list(ln = cand$ln[1], df = amount(cand[1, ])))

  # verification with the other readings: if the amount is read only once, but another amount is
  # read at least twice, or the amount without its first digit (6 or 8) is read elsewhere (the euro
  # sign is often read as a digit, e.g. "€13,89" as "613,89"), the latter is used
  v = res$df$value
  readings = readings[!is.na(readings)]
  if (sum(abs(readings - v) < 0.005) <= 1) {
    digits = gsub("[^0-9]", "", sprintf("%.2f", v))
    v_drop = if (nchar(digits) >= 4 && substr(digits, 1, 1) %in% c("6", "8")) as.numeric(substring(digits, 2)) / 100 else NA
    tab = table(sprintf("%.2f", readings))
    if (!is.na(v_drop) && any(abs(readings - v_drop) < 0.005)) {
      res$df$value = v_drop
    } else if (any(tab >= 2)) {
      res$df$value = as.numeric(names(tab)[which.max(tab)])
    }
  }
  res
}

# Other readings of the total paid, from the template field total_discount$alternatives, e.g. the
# payment section ("PINNEN 17,74", "Totaal: 14,29 EUR") or the VAT summary ("TOTAAL 16,28 1,46":
# excl. VAT + VAT), and from total_discount$discount_total: the subtotal minus the total discount
# (e.g. AH "JOUW VOORDEEL 1,52", Plus "DE TOTALE KORTING IS €3,57"), plus other amounts in the
# discount block. Alternatives: list of (text, unit (optional, e.g. "EUR": the amount is followed
# by it), sum (optional: the sum of the last two amounts), after (optional: only lines after the
# first line with this text)).
# Short keywords (4 characters or less, e.g. "PIN") should match a whole word exactly (case
# insensitive). Lines with a negative amount (discounts) are skipped.
# tl: text lines, from_ln: only lines after this one; disc_from_ln: idem for discount_total
# returns data.frame(source, ln, text, value)
total_alternatives = function(tl, spec, tnd = NA, other = 0, from_ln = 0, disc_from_ln = from_ln, tol = 3) {
  rows = list()
  matches = function(txt, kw) {
    if (nchar(kw) <= 4) grepl(paste0("(?i)(^|[^[:alpha:]])", kw, "([^[:alpha:]]|$)"), txt, perl = TRUE) else match_any(txt, kw, tol)
  }
  amounts = function(txt, unit = NULL) {
    pat = if (is.null(unit)) "[0-9]{1,4}[.,] ?[0-9]{2}(?![0-9])" else paste0("[0-9]{1,4}[.,] ?[0-9]{2}(?= ?", unit, ")")
    a = regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
    as.numeric(sub(",", ".", gsub(" ", "", a)))
  }
  lns = which(seq_along(tl) > from_ln)
  txts = gsub("[\u201a\u201e]", ",", tl)
  for (a in spec$alternatives) {
    l0 = from_ln
    if (!is.null(a$after)) {
      m = lns[vapply(txts[lns], match_any, logical(1), kws = a$after, tol = tol)]
      if (!length(m)) next
      l0 = m[1]
    }
    for (l in lns[lns > l0]) {
      if (!matches(txts[l], a$text) || grepl("-\\s*\\D?\\s*[0-9]+[.,]", txts[l])) next
      v = amounts(txts[l], a$unit)
      if (isTRUE(a$sum)) {
        if (length(v) < 2) next
        val = sum(utils::tail(v, 2))
      } else {
        if (!length(v)) next
        val = utils::tail(v, 1)
      }
      src = paste0(a$text, if (!is.null(a$unit)) paste0(" (", a$unit, ")"), if (isTRUE(a$sum)) " (sum)")
      rows[[length(rows) + 1]] = data.frame(source = src, ln = l, text = tl[l], value = round(val, 2))
    }
  }
  if (!is.null(spec$discount_total) && !is.na(tnd)) {
    for (l in which(seq_along(tl) > disc_from_ln)) {
      if (!matches(txts[l], spec$discount_total)) next
      v = amounts(txts[l])
      if (!length(v)) next
      rows[[length(rows) + 1]] = data.frame(source = "subtotal - discount", ln = l, text = tl[l],
                                            value = round(tnd + other - utils::tail(v, 1), 2))
    }
  }
  if (!length(rows)) return(data.frame(source = character(), ln = integer(), text = character(), value = numeric()))
  out = do.call(rbind, rows)
  out[out$value > 0 & out$value < 5000, ]
}

# Choose the total paid from the reading of the total line (value, NA if not readable) and the
# alternatives (see total_alternatives): the reading of the total line is kept, unless it is not
# readable or at least two alternatives agree on another amount while none agrees with it.
# Otherwise the amount with the most readings (ties: the first alternative). Implausible
# alternatives are not used: less than 40% of the reference (the subtotal, or else the sum of the
# prices), or more than the reference plus other amounts (only for the subtotal).
# returns the index of the chosen alternative, 0 for the total line, NA if none
choose_total = function(value, alt, tnd = NA, other = 0, sum_prices = NA) {
  ref = if (!is.na(tnd)) tnd else sum_prices
  ok = rep(TRUE, nrow(alt))
  if (!is.na(ref) && ref > 0) ok = alt$value >= 0.4 * ref
  if (!is.na(tnd)) ok = ok & alt$value <= tnd + max(other, 0) + 0.005
  idx = which(ok)
  alt = alt[idx, , drop = FALSE]
  if (!nrow(alt)) return(if (is.na(value)) NA_integer_ else 0L)
  key = sprintf("%.2f", alt$value)
  votes = table(factor(key, levels = unique(key)))
  if (!is.na(value)) {
    if (any(abs(alt$value - value) < 0.005)) return(0L)
    if (max(votes) < 2) return(0L)
  }
  best = names(votes)[which.max(votes)]
  idx[match(best, key)]
}

# The euro sign is often read as a 6 or 8 ("€13,47" as "613,47"): if the amount is much larger
# than the reference (e.g. the sum of the prices) and the amount without its first digit is
# close to it, the latter is used
euro_digit_fix = function(value, ref) {
  if (is.na(value) || is.na(ref) || ref <= 0 || value < 100 || value < 3 * ref) return(value)
  digits = gsub("[^0-9]", "", sprintf("%.2f", value))
  if (!substr(digits, 1, 1) %in% c("6", "8")) return(value)
  v = as.numeric(substring(digits, 2)) / 100
  if (v >= 0.5 * ref && v <= 2 * ref) v else value
}

# Is the text a quantity line, such as "2 X 1,99", "3X 0,72", "0,680 kg x 1,49 EUR" or an offer
# "Van 4,99 voor 3,99" (DekaMarkt)?
# (only numbers, multiplication signs and units; no other words, apart from at most 2 characters
# of OCR noise, e.g. "ve 2x 1,89")
is_quantity_line = function(x) {
  rest = gsub("(?i)\\b(x|kg|g|st|stuks?|eur|euro|van|voor)\\b|[0-9.,x%\u20ac*/ ]", "", x, perl = TRUE)
  grepl("[0-9]", x) & nchar(rest) <= 2 & !grepl("[A-Za-z]{3}", rest)
}

# Merge quantity lines (e.g. "0,612 kg X 2,25€/kg" or "2 X 1,99") into the product line directly
# above them: the price is the one of the product line, or else the one of the quantity line
# (if that one is not readable, it is computed from the quantity line in rdu_process_table, see
# quantity_amount). Returns the table, with attribute "quantity_lines":
# data.frame(ln = product line, ln_qty = quantity line)
merge_quantity_lines = function(tab) {
  attr(tab, "quantity_lines") = data.frame(ln = integer(), ln_qty = integer())
  if (nrow(tab) < 2) return(tab)
  no_price = function(p) is.na(p) | is.na(edit_price_vec(p))
  drop = integer(0)
  for (i in 2:nrow(tab)) {
    if (is_quantity_line(tab$product[i]) && !((i - 1) %in% drop) && tab$ln[i] == tab$ln[i - 1] + 1L &&
        !is_quantity_line(tab$product[i - 1])) {
      if (no_price(tab$price[i - 1])) {
        tab$price[i - 1] = tab$price[i]
        if (!identical(tab$discount[i], 0) && !is.na(tab$discount[i])) tab$discount[i - 1] = tab$discount[i]
      }
      drop = c(drop, i)
    }
  }
  ql = data.frame(ln = tab$ln[drop - 1L], ln_qty = tab$ln[drop])
  if (length(drop)) tab = tab[-drop, ]
  attr(tab, "quantity_lines") = ql
  tab
}

# Amount computed from a weight or quantity: "0,612 kg X 2,25€/kg" (0,612 x 2,25 = 1,38),
# "Croissant ham/kaas 2x 0,89" (1,78), or a weight with the price per kg on the next line (AH:
# "0,274kg FILETBLOKJES" / "Prijs per kg 27,96"). NA if not found. Amounts from a number of items
# ("2x 0,89") are returned negative, to distinguish them from amounts from a weight.
quantity_amount = function(line, next_line = NA_character_) {
  num = function(int, dec) as.numeric(paste0(int, ".", dec))
  vapply(seq_along(line), function(i) {
    txt = gsub("[\u201a\u201e]", ",", line[i])
    if (is.na(txt)) return(NA_real_)
    w = regmatches(txt, regexec("([0-9]+)[,.] ?([0-9]{3}) ?[kK][gGq9]", txt))[[1]]
    if (length(w)) {
      u = regmatches(txt, regexec("[xX\u00d7*] ?([0-9]{1,3})[,.] ?([0-9]{2})(?![0-9])", txt, perl = TRUE))[[1]]
      if (!length(u)) u = regmatches(txt, regexec("([0-9]{1,3})[,.] ?([0-9]{2}) ?(\u20ac|EUR|E|C|6)? ?/ ?[kK]", txt))[[1]]
      nx = next_line[min(i, length(next_line))]
      if (!length(u) && !is.na(nx) && grepl("(?i)\\bp\\w{0,4}\\s+(per|pe\\w|p\\w?r)\\s+k", nx, perl = TRUE)) {
        u = regmatches(nx, regexec("([0-9]{1,3})[,. ] ?([0-9]{2})\\D*$", nx))[[1]]
      }
      if (length(u)) return(round(num(w[2], w[3]) * num(u[2], u[3]) + 1e-9, 2))
      return(NA_real_)
    }
    q = regmatches(txt, regexec("(^|\\s)([0-9]{1,2}) ?[xX\u00d7] ?([0-9]{1,3})[,.]([0-9]{2})(?![0-9])", txt, perl = TRUE))[[1]]
    if (length(q)) {
      n = as.integer(q[3])
      if (n >= 2) return(-round(n * num(q[4], q[5]) + 1e-9, 2))
    }
    NA_real_
  }, numeric(1))
}

# Use the amount computed from the weight or quantity (quantity_amount) when the price is not
# readable, or (weights only) differs from it in one character (an OCR error)
fix_price_weight = function(price, line, next_line) {
  a = quantity_amount(line, next_line)
  vapply(seq_along(price), function(i) {
    p = price[i]
    if (is.na(a[i])) return(p)
    # number of items: only used if the price is not readable (if the amount differs, it is
    # unknown whether the unit price or the amount was misread)
    weight = a[i] > 0
    ai = abs(a[i])
    if (ai <= 0 || ai > 500) return(p)
    if (is.na(p)) return(ai)
    if (abs(p - ai) < 0.005) return(p)
    if (weight && stringdist::stringdist(sprintf("%.2f", ai), sprintf("%.2f", p)) == 1) return(ai)
    p
  }, numeric(1))
}

# Correct OCR errors in the price using quantity x unit price.
# For lines like "3 BEEMSTER KAASBROODJE 0,98 2,94" or "2X KOMKOMMER 1,05 2,10": if the price
# (amount) differs from quantity x unit price in exactly one character, the OCR most likely
# misread one digit of the amount (e.g. "108 Kooppunten 0,01 1,98" -> 1,08), so the computed
# amount is used.
fix_price_qty = function(price, line) {
  vapply(seq_along(price), function(i) {
    p = price[i]
    txt = line[i]
    if (is.na(p) || is.na(txt)) return(p)
    m = regmatches(txt, regexec("^\\W*([0-9]{1,3})\\s*[xX]?\\s", txt))[[1]]
    if (length(m) < 2) return(p)
    q = as.integer(m[2])
    if (is.na(q) || q < 2) return(p)
    nums = regmatches(txt, gregexpr("[0-9]+[.,][0-9]{2}(?![0-9])", txt, perl = TRUE))[[1]]
    if (!length(nums)) return(p)
    if (length(nums) == 1) {
      # only the unit price could be read, followed by an unreadable amount (e.g. "2 KARNEMELK 0,98 1. 9641"):
      # amount = quantity x unit price
      u = as.numeric(sub(",", ".", nums))
      after = sub(".*[0-9]+[.,][0-9]{2}", "", txt)
      return(if (abs(u - p) < 0.005 && grepl("[0-9]", after)) round(q * u, 2) else p)
    }
    u = as.numeric(sub(",", ".", nums[length(nums) - 1]))
    a = round(q * u, 2)
    if (abs(a - p) < 0.005) return(p)
    if (stringdist::stringdist(sprintf("%.2f", a), sprintf("%.2f", p)) == 1) a else p
  }, numeric(1))
}
