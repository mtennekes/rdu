# rdu dashboard: inspect the processing steps and fine-tune the templates.
# Start with rdu::rdu_dashboard(), which sets the folders via options(rdu.dashboard = ...)

library(shiny)
library(bslib)
if (!"package:rdu" %in% search()) library(rdu)

# Make sure the shiny versions are used: e.g. jsonlite::validate() (imported by rdu) can
# mask shiny::validate() when rdu is loaded with pkgload::load_all() after shiny
validate = shiny::validate
need = shiny::need
req = shiny::req

cfg = getOption("rdu.dashboard")
if (is.null(cfg)) stop("Please start the dashboard with rdu::rdu_dashboard()")


# ---- stages ------------------------------------------------------------------
# name: stage name used by rdu_run(); plot: corresponding stage of plot.rdu()

stages = data.frame(
	name = c("check_image", "check_OCR", "filter_cpl", "compute_line_numbers", "create_lines", "detect_shop",
			 "match_product_anchors", "get_product_lines", "extract_table", "process_table", "check_table"),
	label = c("Check image", "Check OCR", "Filter on font size", "Compute line numbers", "Create lines", "Detect shop",
			  "Match product anchors", "Get product lines", "Extract table", "Process table", "Check table"),
	short = c("image", "OCR", "font", "line nrs", "lines", "shop", "anchors", "product lines", "extract", "process", "check"),
	plot = c(1, 1, 1, 2, 2, 2, 3, 4, 5, 5, 5)
)
stages$col = sprintf("%d %s", seq_len(nrow(stages)), stages$short)
n_stages = nrow(stages)

# legend per plot stage: the colors as used in plot.rdu (names of rdu_colors)
pc = rdu:::rdu_colors
legend_items = list(
	`1` = list(c("word", "OCR word")),
	`2` = list(c("word", "OCR word")),
	`3` = list(c("anchor", "product anchor"), c("other", "other")),
	`4` = list(c("anchor", "product anchor"), c("product", "product block"), c("other", "other")),
	`5` = list(c("product", "product"), c("discount", "discount"), c("total", "subtotal / total"),
			   c("problem", "problem"), c("other", "other"))
)
legend_cpl = list(c("word", "kept"), c("removed", "removed (font size)"))
# marks (plot.rdu): name = label; the icon is drawn by legend_icon()
legend_marks = list(
	`4` = c(block = "product block", columns = "template columns"),
	`5` = c(block = "product block", columns = "template columns", totals = "subtotal / total",
			sum_price = "summed: price", sum_deposit = "summed: deposit etc.", sum_discount = "summed: discount",
			arrow = "discount \u2192 product", cross = "discount not assigned",
			lowconf = "low OCR confidence", moved = "amount moved (folded)")
)


# ---- helpers -------------------------------------------------------------------

# natural order for ids like r1, r2, ..., r10; otherwise alphabetical
natural_order = function(x) {
	if (all(grepl("^[A-Za-z_]*[0-9]+$", x))) order(as.numeric(gsub("\\D", "", x)), x) else order(x)
}

# Shortest prefixes (at least min_chars characters) that are unique
short_keys = function(keys, min_chars = 4) {
	if (!length(keys)) return(keys)
	n = min(min_chars, max(nchar(keys)))
	while (anyDuplicated(substr(keys, 1, n)) && n < max(nchar(keys))) n = n + 1
	k = substr(keys, 1, n)
	if (anyDuplicated(k)) keys else k
}

first_file = function(files) if (length(files)) files[1] else NA_character_

# The receipts in the input folder: a data.frame with id (shown in the dashboard), key (full name),
# image, tsv (OCR) and engine (production result, NA if not available). Two layouts are supported:
# * flat: <id>.jpg (or .png), <id>.tsv and optionally <id>_engine-result.json
# * production (benchmark run): <key>/<key>.jpg (or .png) and <key>/traditioneel/receipt.tsv
#   (and engine-result.json), optionally with a manifest.json. The keys are shortened to the
#   shortest unique prefix.
# * PaddleOCR export: input/<key>.jpg (or .png) and raw/<key>.json (native PaddleOCR output).
#   The keys are shortened as well.
list_receipts = function(dir) {
	empty = data.frame(id = character(), key = character(), image = character(), tsv = character(), engine = character())
	tsvs = list.files(dir, pattern = "\\.tsv$", full.names = TRUE)
	if (dir.exists(file.path(dir, "raw")) && dir.exists(file.path(dir, "input"))) {
		jsons = list.files(file.path(dir, "raw"), pattern = "\\.json$", full.names = TRUE)
		keys = sub("\\.json$", "", basename(jsons))
		img = vapply(keys, function(k) first_file(list.files(file.path(dir, "input"), pattern = paste0("^", k, "\\.(jpe?g|png)$"), ignore.case = TRUE, full.names = TRUE)), character(1))
		keep = !is.na(img)
		if (!any(keep)) return(empty)
		rec = data.frame(id = short_keys(keys[keep]), key = keys[keep], image = unname(img[keep]), tsv = jsons[keep], engine = NA_character_)
	} else if (length(tsvs)) {
		keys = sub("\\.tsv$", "", basename(tsvs))
		img = vapply(keys, function(k) first_file(list.files(dir, pattern = paste0("^", k, "\\.(jpe?g|png)$"), ignore.case = TRUE, full.names = TRUE)), character(1))
		eng = file.path(dir, paste0(keys, "_engine-result.json"))
		rec = data.frame(id = keys, key = keys, image = unname(img), tsv = tsvs, engine = ifelse(file.exists(eng), eng, NA_character_))
	} else {
		keys = basename(list.dirs(dir, recursive = FALSE))
		subdir = file.path(dir, keys)
		tsv = vapply(subdir, function(d) first_file(list.files(file.path(d, "traditioneel"), pattern = "\\.tsv$", full.names = TRUE)), character(1))
		keep = !is.na(tsv)
		if (!any(keep)) return(empty)
		keys = keys[keep]; subdir = subdir[keep]; tsv = tsv[keep]
		img = vapply(seq_along(keys), function(i) {
			f = list.files(subdir[i], pattern = "\\.(jpe?g|png)$", ignore.case = TRUE, full.names = TRUE)
			same = f[tools::file_path_sans_ext(basename(f)) == keys[i]]
			first_file(c(same, f))
		}, character(1))
		eng = file.path(subdir, "traditioneel", "engine-result.json")
		rec = data.frame(id = short_keys(keys), key = keys, image = img, tsv = unname(tsv), engine = ifelse(file.exists(eng), eng, NA_character_))
	}
	rec = rec[natural_order(rec$id), ]
	rownames(rec) = rec$id
	rec
}

receipt_files = function(id, rec) {
	i = match(id, rec$id)
	if (is.na(i)) stop("Receipt ", id, " not found")
	as.list(rec[i, ])
}

image_file = function(id, rec) receipt_files(id, rec)$image

read_text = function(file) paste(readLines(file, warn = FALSE), collapse = "\n")

# (files that are not templates, e.g. a parameters file in the same folder, are skipped)
read_saved_templates = function(dir) {
	files = list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
	txt = lapply(files, read_text)
	names(txt) = tools::file_path_sans_ext(basename(files))
	ok = vapply(txt, function(x) {
		tp = tryCatch(yaml::yaml.load(x), error = function(e) NULL)
		is.null(tp) || rdu:::is_template(tp)
	}, logical(1))
	txt = txt[ok]
	txt[order(names(txt))]
}

template_file = function(name, dir) {
	f = list.files(dir, pattern = paste0("^", name, "\\.ya?ml$"), full.names = TRUE)
	if (length(f)) f[1] else file.path(dir, paste0(name, ".yaml"))
}

# Error message from the R output of a production run
production_error = function(x) {
	if (is.null(x)) return(NA_character_)
	lns = strsplit(x, "\n", fixed = TRUE)[[1]]
	i = grep("^Error", lns)
	if (length(i)) sub("^Error( in [^:]*)?: ", "", lns[i[1]]) else NA_character_
}

# Production result (status and error message), if available
read_production = function(file) {
	if (is.na(file) || !file.exists(file)) return(list(status = NA_character_, error = NA_character_))
	j = jsonlite::read_json(file)
	list(status = j$status %||% NA_character_, error = production_error(j$failureReason))
}

# Run a receipt; until = stop before this stage (NULL: all stages)
run_receipt = function(id, rec, templates, params, shop = NA, until = NULL) {
	f = receipt_files(id, rec)
	r = rdu_init(file_image = f$image, file_OCR = f$tsv)
	if (!is.na(shop)) r$shop = shop
	suppressMessages(suppressWarnings(rdu_run(r, templates, params, until = until)))
}

# Index of the last stage that was run, and whether it failed
stage_reached = function(r) {
	list(i = match(attr(r, "stage"), stages$name), failed = !is.null(attr(r, "error")))
}

# Status per stage: "ok", "failed" or "" (not reached)
stage_status = function(r) {
	s = stage_reached(r)
	st = rep("", n_stages)
	st[seq_len(s$i)] = "ok"
	if (s$failed) st[s$i] = "failed"
	st
}

`%|NA|%` = function(a, b) if (is.null(a) || !length(a) || is.na(a[1])) b else a

num1 = function(x) {
	x = suppressWarnings(as.numeric(unlist(x)))
	if (length(x)) x[1] else NA_real_
}

short_error = function(e) {
	e = sub("^\\[[^]]+\\] ", "", e)
	e = sub("detect shop: keywords of detect_shop_required didn't meet the threshold match_tolerance_required", "no shop meets match_tolerance_required", e)
	sub("get_product_lines: product block cannot be found because ", "", e)
}

total_paid = function(r) if (is.data.frame(r$total_discount)) num1(r$total_discount$value) else NA_real_

# Check table (stage 11): quality indicators per group: name = c(label, type, explanation).
# type: n (count), eur, pct (fraction shown as %), lgl (yes/no), txt, conf (0-100)
quality_groups = list(
	"Products" = list(
		n_products = c("products", "n", "number of product lines"),
		n_no_price = c("without a price", "n", "product lines for which no price could be read"),
		n_prices_calculated = c("prices calculated", "n", "prices calculated or corrected: weight x price per kg, quantity x unit price, or a one-digit correction"),
		n_sign_fixed = c("minus sign restored", "n", "discount lines of which the minus sign was not read (e.g. -18,99 read as 18,99), confirmed by the total discount on the receipt"),
		unassigned_discount = c("discount not assigned", "eur", "discount that could not be linked to a product (separate row in the product table)")),
	"Totals" = list(
		total = c("total paid", "eur", "total paid as read from the receipt"),
		total_source = c("read from", "txt", "where the total paid was read: the total line, or another reading (payment section, VAT summary)"),
		total_readings = c("readings that agree", "n", "number of readings of the total paid (total line, payment section, ...) with the same amount"),
		subtotal = c("subtotal", "eur", "total without discount, as read from the receipt"),
		euro_fix = c("euro sign fixed", "lgl", "the euro sign was read as a digit in the total (e.g. 613,89 for 13,89) and removed")),
	"Shop and product table" = list(
		shop_fallback = c("shop by fallback", "lgl", "the shop keywords were poorly readable; the shop was chosen by the fallback"),
		anchors_found = c("anchors found", "n", "number of product anchors (column headers, footer) found, out of the anchors of the template"),
		anchor_dist = c("anchor reading errors", "num", "mean number of wrong characters in the anchors found (0 = read perfectly)"),
		product_block_fallback = c("start not found", "lgl", "the start of the product table was not found, so it starts at line 1"),
		rows_realigned = c("amounts realigned", "n", "folded or bent receipt: amounts that were on another OCR line than their product, linked to their product row by position")),
	"OCR" = list(
		ocr_conf_mean = c("mean confidence", "conf", "mean OCR confidence of the words in the product table (0-100)"),
		ocr_low_conf_share = c("words low confidence", "pct", "share of the words in the product table with low OCR confidence (below quality$low_conf)"),
		names_low_conf_share = c("names low confidence", "pct", "share of the product names with low OCR confidence"),
		known_text_error = c("errors in known text", "pct", "share of wrong characters in the known text: the template keywords (shop keywords, anchors, total)"),
		cpl_too_small = c("words removed: too small", "pct", "share of the OCR words removed in stage 3 because the font is too small"),
		cpl_too_large = c("words removed: too large", "pct", "share of the OCR words removed in stage 3 because the font is too large"))
)

# is the value of a quality indicator a point of attention? (same thresholds as rdu_quality)
quality_warn = function(name, v, ind) {
	if (is.null(v) || length(v) != 1 || is.na(v)) return(name %in% c("total", "total_source"))
	switch(name,
		n_products = v == 0, n_no_price = v > 0, n_prices_calculated = v > 0, n_sign_fixed = v > 0, unassigned_discount = v >= 0.005,
		total_source = v != "total line", total_readings = v <= 1, euro_fix = isTRUE(v),
		shop_fallback = isTRUE(v), anchors_found = v < (ind$anchors %||% 0), anchor_dist = v >= 2,
		product_block_fallback = isTRUE(v), rows_realigned = v > 0, ocr_low_conf_share = v > 0.2, known_text_error = v > 0.1,
		names_low_conf_share = v > 0, FALSE)
}

format_indicator = function(v, type) {
	if (is.null(v) || !length(v) || is.na(v[1])) return("–")
	v = v[1]
	switch(type,
		eur = sprintf("%.2f", as.numeric(v)),
		pct = paste0(round(100 * as.numeric(v), 1), "%"),
		lgl = if (isTRUE(as.logical(v))) "yes" else "no",
		conf = sprintf("%.1f", as.numeric(v)),
		num = as.character(round(as.numeric(v), 2)),
		as.character(v))
}

# quality status (rdu_quality) and its colour
quality_cols = c(verified = "#1e8449", unverified = "#a85c00", check = "#c0392b", failed = "#6c757d")
quality_status = function(r) if (is.null(r$quality)) NA_character_ else unlist(r$quality$status)[1]

summarise_receipt = function(id, r) {
	err = attr(r, "error")
	tab = r$table_processed
	st = stage_status(r)
	st = ifelse(st == "ok", "✓", ifelse(st == "failed", "✗", ""))
	stage_cols = as.data.frame(as.list(setNames(st, stages$col)), check.names = FALSE)
	cbind(data.frame(id = id,
					 status = if (is.null(err)) "Succeeded" else "Failed",
					 quality = quality_status(r) %||% "",
					 shop = if (is.na(r$shop)) "" else r$shop,
					 error = if (is.null(err)) "" else short_error(err)),
		  stage_cols,
		  # (the row of the discount that is not assigned to a product is not a product)
		  data.frame(`products (n)` = if (is.null(tab)) NA_integer_ else sum(!is.na(tab$ln)),
		  		     `priced (%)` = round(num1(r$scores$prods_price_perc), 1),
		  		     `total (€)` = round(total_paid(r), 2),
		  		     `total diff (€)` = round(num1(r$scores$total_diff), 2),
		  		     # discount that could not be assigned to a product: in the total, but the products
		  		     # it belongs to are valued too high
		  		     `not assigned (€)` = if (is.null(tab)) NA_real_ else round(sum(tab$discount[is.na(tab$ln)], na.rm = TRUE), 2),
		  		     reasons = if (is.null(r$quality)) "" else paste(r$quality$reasons$code, collapse = ", "),
		  		     check.names = FALSE))
}

run_batch = function(ids, rec, templates, params) {
	results = lapply(ids, function(id) {
		incProgress(1 / length(ids), detail = id)
		run_receipt(id, rec, templates, params)
	})
	names(results) = ids
	tab = do.call(rbind, Map(summarise_receipt, ids, results))
	rownames(tab) = NULL
	list(results = results, table = tab)
}

check_template = function(x) {
	if (!is.list(x) || is.null(names(x))) return("The template should be a yaml mapping (key: value)")
	req = c("detect_shop_required", "product_anchors", "products", "prices", "discount", "total_discount", "price_discount")
	miss = setdiff(req, names(x))
	if (length(miss)) return(paste("Missing:", paste(miss, collapse = ", ")))
	NULL
}

check_params = function(x) {
	req = c("chars_per_line", "match_tolerance_required", "match_tolerance_unique", "anchor_tolerance")
	miss = setdiff(req, names(x))
	if (length(miss)) return(paste("Missing:", paste(miss, collapse = ", ")))
	NULL
}

dt = function(df, page_length = 100, selection = "single", ...) {
	DT::datatable(df, rownames = FALSE, selection = selection, class = "compact stripe hover",
				  options = list(pageLength = page_length, dom = if (nrow(df) > page_length) "ftip" else "ft", scrollX = TRUE), ...)
}

# legend: text colors and the marks of plot.rdu (small svg icons)
legend_icon = function(type) {
	svg = function(...) HTML(sprintf("<svg width='22' height='12' viewBox='0 0 22 12'>%s</svg>", paste0(...)))
	switch(type,
		block = svg(sprintf("<rect x='2' y='1' width='18' height='10' fill='none' stroke='%s' stroke-width='1.5'/>", pc[["block"]])),
		columns = svg(sprintf("<rect x='2' y='1' width='8' height='10' fill='none' stroke='%s' stroke-dasharray='2,2'/><rect x='13' y='1' width='7' height='10' fill='none' stroke='%s' stroke-dasharray='2,2'/>", pc[["column"]], pc[["discount"]])),
		totals = svg(sprintf("<rect x='1' y='3' width='20' height='7' fill='none' stroke='%s' stroke-width='1.5'/>", pc[["total"]])),
		sum_price = svg(sprintf("<line x1='11' y1='0' x2='11' y2='12' stroke='%s'/><circle cx='11' cy='6' r='3' fill='%s'/>", pc[["link"]], pc[["product"]])),
		sum_deposit = svg(sprintf("<line x1='11' y1='0' x2='11' y2='12' stroke='%s'/><rect x='8' y='3' width='6' height='6' fill='%s'/>", pc[["link"]], pc[["other"]])),
		sum_discount = svg(sprintf("<line x1='11' y1='0' x2='11' y2='12' stroke='%s'/><path d='M7.5,3 L14.5,3 L11,9.5 Z' fill='%s'/>", pc[["link"]], pc[["discount"]])),
		arrow = svg(sprintf("<path d='M15,10 L4,10 L4,2 L14,2' fill='none' stroke='%s' stroke-width='1.3'/><path d='M14,0 L18,2 L14,4 Z' fill='%s'/>", pc[["discount"]], pc[["discount"]])),
		cross = svg(sprintf("<path d='M7,2 L15,10 M15,2 L7,10' stroke='%s' stroke-width='2'/>", pc[["problem"]])),
		lowconf = svg(sprintf("<line x1='2' y1='10' x2='20' y2='10' stroke='%s' stroke-width='1.5' stroke-dasharray='1.5,1.5'/>", pc[["problem"]])),
		moved = svg(sprintf("<line x1='11' y1='1' x2='11' y2='8' stroke='%s' stroke-width='1.3'/><path d='M8,7 L11,11 L14,7 Z' fill='%s'/>", pc[["link"]], pc[["link"]])))
}
legend_ui = function(items, marks = NULL) {
	text_item = function(it) div(class = "legend-item",
		span(class = "legend-swatch", style = paste0("background:", pc[[it[1]]])), it[2])
	mark_item = function(nm) div(class = "legend-item", span(class = "legend-icon", legend_icon(nm)), marks[[nm]])
	div(class = "legend",
		div(div(class = "legend-title", "Text"), lapply(items, text_item)),
		if (length(marks)) div(div(class = "legend-title", "Marks"), lapply(names(marks), mark_item)))
}

# short label of a quality reason (rdu_quality), shown as a chip with the full message as tooltip
reason_label = function(code, x) {
	ind = x$quality$indicators
	num = function(v) num1(v)
	eur = function(v) sprintf("%+.2f", v)
	d = num(x$scores$total_diff) %|NA|% num(x$scores$total_no_discount_diff)
	switch(code,
		total_mismatch = paste("\u0394 total", if (is.na(d)) "" else eur(d)),
		price_outlier = "misread price",
		prices_missing = paste(num(ind$n_no_price), "without price"),
		total_missing = "no total",
		subtotal_only = "only subtotal",
		total_alternative = paste("total:", ind$total_source %||% "other"),
		shop_fallback = "shop fallback",
		product_block_uncertain = "block uncertain",
		sign_fixed = paste(num(ind$n_sign_fixed), "minus restored"),
		rows_realigned = paste(num(ind$rows_realigned), "amounts moved"),
		calculated_values = paste(num(ind$n_prices_calculated), "calculated"),
		unassigned_discount = sprintf("%.2f discount \u2717", num(ind$unassigned_discount)),
		ocr_quality = sprintf("OCR %s%% errors", round(100 * num(ind$known_text_error))),
		no_products = "no products",
		failed = "failed",
		code)
}
reason_bad = c("total_mismatch", "price_outlier", "prices_missing", "total_missing", "no_products", "unassigned_discount", "failed")
quality_chips = function(x) {
	q = x$quality
	if (is.null(q)) return(NULL)
	st = quality_status(x)
	rs = as.data.frame(q$reasons)
	div(class = "chips",
		span(class = "chip chip-status", style = sprintf("background:%s;", quality_cols[[st]] %||% "#6c757d"), st),
		lapply(seq_len(nrow(rs)), function(i) span(class = paste("chip", if (rs$code[i] %in% reason_bad) "chip-bad"),
												   title = rs$message[i], reason_label(rs$code[i], x))))
}

numbered_lines = function(txt, idx = seq_along(txt), mark = NULL) {
	if (is.null(mark)) mark = rep("", length(idx))
	paste(sprintf("%3d %s %s", idx, mark, txt[idx]), collapse = "\n")
}

# Production results: from manifest.json (production layout, also contains the failed
# receipts) or else from the engine-result json files
read_productions = function(rec, dir) {
	p = lapply(rec$engine, read_production)
	names(p) = rec$id
	mf = file.path(dir, "manifest.json")
	if (file.exists(mf)) {
		m = tryCatch(jsonlite::read_json(mf)$receipts, error = function(e) NULL)
		for (x in m) {
			i = match(x$item, rec$key)
			if (!is.na(i)) p[[rec$id[i]]] = list(status = x$status %||% NA_character_, error = production_error(x$error))
		}
	}
	p
}

no_receipts_msg = "No receipts found (<id>.tsv files, subfolders <key>/traditioneel/receipt.tsv, or a PaddleOCR export with input/ and raw/) in"

rec0 = list_receipts(cfg$input_dir)
ids0 = rec0$id
if (!length(ids0)) stop(no_receipts_msg, " ", cfg$input_dir)
saved_templates0 = read_saved_templates(cfg$templates_dir)
saved_params0 = read_text(cfg$params_file)

# OCR confidence (Tesseract, 0-100): rounded down
floor_conf = function(d) {
	if ("conf" %in% names(d)) d$conf = as.integer(floor(d$conf))
	d
}

stage_choice_names = function(status = rep("", n_stages)) {
	icon = ifelse(status == "ok", "<span style='color:#1e8449'>&#10003;</span>",
			ifelse(status == "failed", "<span style='color:#c0392b'>&#10007;</span>",
				   "<span style='color:#767676'>&#9675;</span>"))
	lapply(seq_len(n_stages), function(i) HTML(sprintf("%s %d %s", icon[i], i, stages$label[i])))
}


# ---- UI ----------------------------------------------------------------------

# text input with a browse button
path_input = function(id, label, value) {
	div(style = "display:flex; gap:4px; align-items:end;",
		textInput(id, label, value = value, width = "380px"),
		actionButton(paste0("browse_", id), NULL, icon = icon("folder-open"), title = "Browse", style = "margin-bottom:1rem;"))
}

# folder / file browser (runs on the machine of the R session)
browse_entries = function(path, files_pattern = NULL) {
	all = list.files(path, full.names = TRUE, no.. = TRUE)
	all = all[!startsWith(basename(all), ".")]
	is_dir = dir.exists(all)
	dirs = sort(all[is_dir])
	files = if (is.null(files_pattern)) character() else sort(all[!is_dir & grepl(files_pattern, basename(all), ignore.case = TRUE)])
	data.frame(path = c(dirs, files), dir = rep(c(TRUE, FALSE), c(length(dirs), length(files))))
}

ui = page_navbar(
	title = "rdu dashboard", id = "nav", fillable = FALSE,
	# (flatly with darker status colors: white text on them, e.g. the pagination buttons and
	# btn-success, has enough contrast)
	theme = bs_theme(version = 5, preset = "flatly", font_scale = 0.9,
					 success = "#1e8449", info = "#1f6fb2", warning = "#9a6408", danger = "#c0392b", secondary = "#5d6d7e",
					 "pagination-disabled-bg" = "#e9ecef", "pagination-disabled-color" = "#5d6d7e"),
	header = tagList(tags$script(HTML("
		Shiny.addCustomMessageHandler('set_disabled', function(m) {
			var el = document.getElementById(m.id); if (el) el.disabled = m.disabled;
		});")),
	tags$style(HTML("
		#tpl_text { font-family: monospace; font-size: 12px; }
		pre { font-size: 11px; max-height: 70vh; overflow-y: auto; }
		.small-note { color: #666; font-size: 0.85em; }
		.legend { display: flex; gap: 28px; flex-wrap: wrap; margin-bottom: 8px; font-size: 0.85em; color: #444; }
		.legend-title { font-weight: 600; color: #666; margin-bottom: 2px; }
		.legend-item { display: flex; align-items: center; gap: 6px; line-height: 1.5; }
		.legend-swatch { flex: none; width: 10px; height: 10px; border-radius: 2px; }
		.legend-icon { flex: none; display: inline-flex; }
		.chips { display: flex; flex-wrap: wrap; gap: 6px; align-items: center; margin: 4px 0; }
		.chip { border: 1px solid #ccc; border-radius: 10px; padding: 0 8px; font-size: 0.85em; color: #555; cursor: default; white-space: nowrap; }
		.chip-bad { border-color: #cc2222; color: #cc2222; }
		.chip-status { color: white; border: none; font-weight: 600; }
		details.more > summary { cursor: pointer; color: #666; font-size: 0.9em; margin: 8px 0 4px 0; }
		.sumcheck td, .sumcheck th { padding: 1px 10px !important; }
		.browse-list { max-height: 50vh; overflow-y: auto; border: 1px solid #ddd; border-radius: 4px; padding: 4px 0; }
		.browse-list a { display: block; padding: 2px 10px; text-decoration: none; color: inherit; }
		.browse-list a:hover { background: #eef3f8; }
		#stage .radio { margin-bottom: 2px; }
		table.dataTable td { white-space: nowrap; }
		html { overflow-y: scroll; }
		.bslib-grid > * { min-width: 0; }
		.receipt-main .bslib-grid { align-items: start; }
		.receipt-cols { display: flex; gap: 12px; align-items: flex-start; }
		.receipt-ctrl { flex: 0 0 175px; font-size: 0.85em; }
		.receipt-ctrl .card-body { padding: 8px; }
		.receipt-ctrl .btn { white-space: normal; }
		#receipt_img img { width: 100%; height: auto; display: block; }
		.plot-opts .form-group, .plot-opts .shiny-input-container { margin-bottom: 0; }
		.receipt-main { flex: 1 1 0; min-width: 0; }
		.stage-out { overflow-x: auto; }"))),

	nav_panel("Batch",
		card(
			div(style = "display:flex; gap:12px; align-items:end; flex-wrap:wrap;",
				path_input("input_dir", "Input folder (receipts: flat or benchmark run folder)", cfg$input_dir),
				path_input("templates_dir", "Templates folder", cfg$templates_dir),
				path_input("params_file", "Parameters file", cfg$params_file),
				div(style = "margin-bottom:1rem;", actionButton("run", "Run", class = "btn-primary", icon = icon("play")))),
			uiOutput("examples_note"),
			uiOutput("dirs_msg")
		),
		uiOutput("batch_summary"),
		DT::DTOutput("batch_table")
	),

	nav_panel("Receipt",
		layout_sidebar(
			sidebar = sidebar(
				width = 270,
				selectInput("id", "Receipt", choices = ids0),
				imageOutput("receipt_img", height = "auto")
			),
			div(class = "receipt-cols",
				div(class = "receipt-ctrl", card(
					radioButtons("stage", "Stage", choiceNames = stage_choice_names(), choiceValues = seq_len(n_stages), selected = n_stages),
					hr(style = "margin:4px 0;"),
					strong("Shop (stage 6 onwards)"),
					checkboxInput("auto_shop", "Shop detection", value = TRUE),
					selectInput("shop", NULL, choices = c("(not run yet)" = ".auto"), selectize = FALSE),
					div(class = "small-note", "Uncheck 'Shop detection' to choose the shop (template) manually."),
					actionButton("edit_shop_tpl", "Edit template of this receipt", class = "btn-sm btn-outline-primary")
				)),
				div(class = "receipt-main",
					layout_columns(
						col_widths = c(7, 5),
						card(
							fill = FALSE,
							div(class = "plot-opts",
								conditionalPanel("['2','3'].includes(input.stage)",
									checkboxInput("show_image", "Overlay image", value = FALSE)),
								conditionalPanel("['8','9','10','11'].includes(input.stage)",
									checkboxInput("show_columns", "Show template columns", value = TRUE))),
							uiOutput("stage_note"),
							# fixed height (fill = FALSE): otherwise the plot is resized (and redrawn)
							# whenever the height of the output panel next to it changes
							plotOutput("plot", height = "1100px", fill = FALSE)
						),
						card(
							uiOutput("legend"),
							uiOutput("receipt_status"),
							uiOutput("stage_header"),
							div(class = "stage-out", uiOutput("stage_output"))
						)
					)
				)
			)
		)
	),

	nav_panel("Templates",
		uiOutput("config_status"),
		layout_columns(
			col_widths = c(6, 6),
			card(
				card_header("Edit"),
				selectInput("tpl", NULL, choices = c("du_params (parameters)" = ".params", names(saved_templates0)), width = "100%"),
				textAreaInput("tpl_text", NULL, value = "", rows = 38, width = "100%", resize = "vertical"),
				div(style = "display:flex; gap:8px; flex-wrap:wrap;",
					actionButton("apply", "Apply (this session)", class = "btn-primary btn-sm"),
					actionButton("revert", "Revert to saved", class = "btn-sm"),
					actionButton("save", "Save to file", class = "btn-success btn-sm")),
				div(style = "display:flex; gap:8px; margin-top:10px; align-items:end;",
					textInput("new_name", "Copy this template as new template", placeholder = "e.g. Plus_v2"),
					actionButton("new_tpl", "Create", class = "btn-sm")),
				uiOutput("tpl_msg")
			),
			card(
				card_header("How it works"),
				div(class = "small-note",
					tags$ul(
						tags$li(strong("Apply"), ": use the edited version in this dashboard session only. The Receipt tab is updated immediately; on the Batch tab, click Run to process all receipts again."),
						tags$li(strong("Revert to saved"), ": restore the version on disk."),
						tags$li(strong("Save to file"), ": write the edited version to its yaml file, so it can be committed in the templates git repository."),
						tags$li(strong("Copy as new template"), ": start a new template from the selected one (applied, not saved).")))
			)
		)
	)
)


# ---- server ------------------------------------------------------------------

server = function(input, output, session) {

	# --- config state: text of saved (on disk) and working versions
	saved_templates = reactiveVal(saved_templates0)
	work_templates = reactiveVal(saved_templates0)
	saved_params = reactiveVal(saved_params0)
	work_params = reactiveVal(saved_params0)

	templates = reactive(lapply(work_templates(), yaml::yaml.load))
	params = reactive(yaml::yaml.load(work_params()))

	# folders (can be changed on the Batch tab) and the receipts in the input folder
	dirs = reactiveVal(cfg)
	rec = reactiveVal(rec0)
	ids = reactive(rec()$id)
	production = reactiveVal(read_productions(rec0, cfg$input_dir))

	# batch results: only computed when Run is clicked
	batch = reactiveVal(NULL)

	modified = reactive({
		w = work_templates(); s = saved_templates()
		m = names(w)[vapply(names(w), function(n) !identical(w[[n]], s[[n]]), logical(1))]
		if (!identical(work_params(), saved_params())) m = c("du_params", m)
		m
	})

	update_template_choices = function(selected = input$tpl) {
		nms = names(work_templates())
		updateSelectInput(session, "tpl", choices = c("du_params (parameters)" = ".params", nms), selected = selected)
		if (!isTRUE(input$auto_shop)) updateSelectInput(session, "shop", choices = nms, selected = input$shop)
	}

	# note when (some of) the package examples are used
	output$examples_note = renderUI({
		ex = cfg$examples
		ex = ex[vapply(ex, function(x) identical(dirs()[[x]], cfg[[x]]), logical(1))]
		if (!length(ex)) return(NULL)
		lbl = c(input_dir = "input folder", templates_dir = "templates folder", params_file = "parameters file")[ex]
		div(class = "small-note", style = "margin-bottom:6px;",
			sprintf("Using the package examples for the %s.", paste(lbl, collapse = ", ")),
			if (any(c("templates_dir", "params_file") %in% ex)) "Note: Save on the Templates tab writes to these example files.")
	})

	# --- browse: a modal to pick a folder (input_dir, templates_dir) or a yaml file (params_file)
	browse = reactiveValues(target = NULL, path = NULL)
	browse_start = function(target) {
		p = path.expand(trimws(input[[target]]))
		if (target == "params_file") p = dirname(p)
		while (!dir.exists(p) && dirname(p) != p) p = dirname(p)
		if (!dir.exists(p)) p = path.expand("~")
		browse$target = target
		browse$path = normalizePath(p)
		file_mode = target == "params_file"
		showModal(modalDialog(
			title = if (file_mode) "Select the parameters file (yaml)" else "Select a folder",
			div(style = "display:flex; gap:6px; margin-bottom:8px;",
				actionButton("browse_up", "Up", icon = icon("arrow-up"), class = "btn-sm"),
				actionButton("browse_home", "Home", icon = icon("house"), class = "btn-sm"),
				actionButton("browse_wd", "Working dir", class = "btn-sm")),
			div(class = "small-note", style = "margin-bottom:4px; word-break:break-all;", textOutput("browse_path", inline = TRUE)),
			uiOutput("browse_list"),
			div(class = "small-note", style = "margin-top:6px;",
				if (file_mode) "Click a folder to open it; click a yaml file to select it." else "Click a folder to open it."),
			footer = tagList(modalButton("Cancel"),
							 if (!file_mode) actionButton("browse_select", "Select this folder", class = "btn-primary")),
			easyClose = TRUE, size = "l"))
	}
	observeEvent(input$browse_input_dir, browse_start("input_dir"))
	observeEvent(input$browse_templates_dir, browse_start("templates_dir"))
	observeEvent(input$browse_params_file, browse_start("params_file"))

	browse_list = reactive({
		req(browse$path)
		browse_entries(browse$path, if (identical(browse$target, "params_file")) "\\.ya?ml$")
	})
	output$browse_path = renderText(browse$path)
	output$browse_list = renderUI({
		e = browse_list()
		if (!nrow(e)) return(div(class = "browse-list small-note", style = "padding:6px 10px;", "(empty)"))
		div(class = "browse-list", lapply(seq_len(nrow(e)), function(i) {
			tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('browse_click', %d, {priority: 'event'}); return false;", i),
				   icon(if (e$dir[i]) "folder" else "file"), " ", basename(e$path[i]))
		}))
	})
	observeEvent(input$browse_up, browse$path <- dirname(browse$path))
	observeEvent(input$browse_home, browse$path <- normalizePath("~"))
	observeEvent(input$browse_wd, browse$path <- cfg$wd %||% normalizePath("~"))
	browse_done = function(p) {
		updateTextInput(session, browse$target, value = p)
		removeModal()
	}
	observeEvent(input$browse_click, {
		e = browse_list()
		i = input$browse_click
		req(i <= nrow(e))
		if (e$dir[i]) browse$path = e$path[i] else browse_done(e$path[i])
	})
	observeEvent(input$browse_select, browse_done(browse$path))

	dirs_msg = reactiveVal(NULL)
	output$dirs_msg = renderUI(dirs_msg())

	# Run: (re)load the folders if they were changed, and process all receipts
	observeEvent(input$run, {
		d = list(input_dir = trimws(input$input_dir), templates_dir = trimws(input$templates_dir), params_file = trimws(input$params_file))
		problems = c(if (!dir.exists(d$input_dir)) paste("Input folder not found:", d$input_dir),
					 if (!dir.exists(d$templates_dir)) paste("Templates folder not found:", d$templates_dir),
					 if (!file.exists(d$params_file)) paste("Parameters file not found:", d$params_file))
		new_rec = if (dir.exists(d$input_dir)) list_receipts(d$input_dir) else NULL
		new_ids = new_rec$id
		if (!length(problems) && !length(new_ids)) problems = paste(no_receipts_msg, d$input_dir)
		if (length(problems)) {
			dirs_msg(div(style = "color:#c0392b", HTML(paste(problems, collapse = "<br>"))))
			return()
		}
		# a configuration folder with a templates subfolder: the subfolder is used
		d$templates_dir = rdu:::templates_folder(d$templates_dir)
		if (d$templates_dir != trimws(input$templates_dir)) updateTextInput(session, "templates_dir", value = d$templates_dir)
		d = lapply(d, normalizePath)
		old = dirs()
		notes = character()
		if (d$input_dir != old$input_dir) {
			rec(new_rec)
			production(read_productions(new_rec, d$input_dir))
			updateSelectInput(session, "id", choices = new_ids)
			notes = c(notes, sprintf("Input folder changed: %d receipts.", length(new_ids)))
		} else if (!identical(new_rec, rec())) {
			rec(new_rec)
			production(read_productions(new_rec, d$input_dir))
			updateSelectInput(session, "id", choices = new_ids, selected = input$id)
		}
		if (d$templates_dir != old$templates_dir) {
			tp = read_saved_templates(d$templates_dir)
			if (!length(tp)) {
				dirs_msg(div(style = "color:#c0392b", "No yaml files found in ", d$templates_dir))
				return()
			}
			saved_templates(tp); work_templates(tp)
			notes = c(notes, "Templates folder changed: templates (re)loaded, unsaved changes discarded.")
		}
		if (d$params_file != old$params_file) {
			pr = read_text(d$params_file)
			saved_params(pr); work_params(pr)
			notes = c(notes, "Parameters file changed: parameters (re)loaded, unsaved changes discarded.")
		}
		dirs(d)
		update_template_choices()
		dirs_msg(if (length(notes)) div(class = "small-note", paste(notes, collapse = " ")))

		tps = lapply(work_templates(), yaml::yaml.load)
		prs = yaml::yaml.load(work_params())
		res = withProgress(message = "Running batch", run_batch(ids(), rec(), tps, prs))
		res$config = list(work_templates(), work_params())
		batch(res)
	})

	# --- batch
	summary_counts = function(tab) {
		c(succeeded = sum(tab$status == "Succeeded"),
		  total_ok = sum(abs(tab[["total diff (€)"]]) < 0.01, na.rm = TRUE),
		  vapply(names(quality_cols), function(q) sum(tab$quality == q, na.rm = TRUE), numeric(1)))
	}

	output$batch_summary = renderUI({
		b = batch()
		if (is.null(b)) return(div(class = "small-note", style = "margin:8px 0;", sprintf("%d receipts found. Click Run to process them.", length(ids()))))
		tab = b$table
		cnt = summary_counts(tab)
		prod = vapply(production()[tab$id], function(p) as.character(p$status %||% NA), character(1))
		prod_txt = if (any(!is.na(prod))) sprintf(" (production: %d)", sum(prod != "Failed", na.rm = TRUE)) else ""
		unsaved = if (length(modified())) span(style = "color:#c0392b", " - using applied, unsaved changes: ", paste(modified(), collapse = ", ")) else NULL
		outdated = if (!identical(b$config, list(work_templates(), work_params())))
			div(style = "color:#c0392b", "Templates or parameters have been changed since this run. Click Run to update.")
		tagList(
			div(style = "font-size:1.1em; margin:8px 0;",
				sprintf("%d receipts: %d succeeded%s, %d with total diff = 0", nrow(tab), cnt["succeeded"], prod_txt, cnt["total_ok"]),
				unsaved, outdated),
			div(style = "margin-bottom:6px;", strong("Quality: "),
				lapply(names(quality_cols), function(q) span(style = sprintf("color:%s; margin-right:14px;", quality_cols[[q]]),
					sprintf("%s %d", q, cnt[[q]])))),
			div(class = "small-note", style = "margin-bottom:8px;",
				HTML("Stage columns: &#10003; = passed, &#10007; = failed, empty = not reached.
					  <b>products</b>: number of extracted products;
					  <b>priced</b>: percentage of products with a price;
					  <b>total</b>: total paid, as read from the receipt;
					  <b>total diff</b>: total minus the sum of the net product prices (0 = all prices add up);
					  <b>not assigned</b>: discount that could not be linked to a product (included in the total, so the products it belongs to are valued too high).
					  <b>quality</b>: <i>verified</i> = the prices add up to the total (accept),
					  <i>unverified</i> = no total readable but all products have a price (spot check),
					  <i>check</i> = the total does not add up or prices are missing (manual check),
					  <i>failed</i> = processing stopped; <b>reasons</b>: details on the Receipt tab.
					  Use the filters above the columns to select receipts, e.g. quality = check.
					  Click a row to inspect the receipt.")))
	})

	output$batch_table = DT::renderDT({
		tab = req(batch())$table
		tab$quality = factor(tab$quality, levels = names(quality_cols))
		d = dt(tab, filter = "top")
		d = DT::formatStyle(d, "status", color = DT::styleEqual(c("Succeeded", "Failed"), c("#1e8449", "#c0392b")))
		d = DT::formatStyle(d, "quality", color = DT::styleEqual(names(quality_cols), unname(quality_cols)), fontWeight = "bold")
		d = DT::formatStyle(d, stages$col, textAlign = "center",
							color = DT::styleEqual(c("✓", "✗"), c("#1e8449", "#c0392b")),
							backgroundColor = DT::styleEqual("✗", "#fdecea"))
		d = DT::formatStyle(d, "not assigned (€)", color = DT::styleInterval(0.004, c("#767676", "#c0392b")))
		DT::formatStyle(d, "total diff (€)", backgroundColor = DT::styleInterval(c(-0.01, 0.01), c("#fdecea", "#e8f6ec", "#fdecea")))
	})

	observeEvent(input$batch_table_rows_selected, {
		updateSelectInput(session, "id", selected = batch()$table$id[input$batch_table_rows_selected])
		nav_select("nav", "Receipt")
	})

	# --- receipt: full run, and the state after the selected stage
	# shop: NA = automatic detection; otherwise the manually chosen template
	shop_sel = reactive({
		if (isTRUE(input$auto_shop) || is.null(input$shop) || !(input$shop %in% names(templates()))) NA else input$shop
	})

	# automatic: the shop selector (disabled) shows the detected shop
	observe({
		req(isTRUE(input$auto_shop))
		x = r_full()
		lab = if (!is.na(x$shop)) paste(x$shop, "(detected)")
			  else if (stage_reached(x)$i < match("detect_shop", stages$name)) "(not reached)"
			  else "(detection failed)"
		updateSelectInput(session, "shop", choices = setNames(".auto", lab), selected = ".auto")
		session$sendCustomMessage("set_disabled", list(id = "shop", disabled = TRUE))
	})

	# manual: enable the selector, starting with the detected (or best scoring) shop
	observeEvent(input$auto_shop, {
		if (input$auto_shop) return()
		x = isolate(r_full())
		s = x$shop
		if (is.na(s) && !is.null(x$throughput$text_lines)) s = rdu_shop_scores(x, templates(), params())$shop[1]
		nms = names(templates())
		if (is.na(s) || !(s %in% nms)) s = nms[1]
		updateSelectInput(session, "shop", choices = nms, selected = s)
		session$sendCustomMessage("set_disabled", list(id = "shop", disabled = FALSE))
	}, ignoreInit = TRUE)

	r_full = reactive({
		req(input$id)
		req(input$id %in% ids())
		run_receipt(input$id, rec(), templates(), params(), shop = shop_sel())
	})

	output$receipt_img = renderImage({
		req(input$id %in% ids())
		f = image_file(input$id, rec())
		req(!is.na(f))
		list(src = f, contentType = if (grepl("png$", f, ignore.case = TRUE)) "image/png" else "image/jpeg", alt = input$id)
	}, deleteFile = FALSE)

	# update the status icons of the stages; when another receipt (or shop) is selected,
	# jump to the last stage that was reached
	last_receipt = ""
	observe({
		x = r_full()
		key = paste(input$id, shop_sel())
		sel = if (key != last_receipt) stage_reached(x)$i else isolate(input$stage)
		last_receipt <<- key
		updateRadioButtons(session, "stage", choiceNames = stage_choice_names(stage_status(x)),
						   choiceValues = seq_len(n_stages), selected = sel)
	})

	stage_i = reactive(as.integer(req(input$stage)))

	r_stage = reactive({
		i = stage_i()
		s = stage_reached(r_full())
		if (i >= s$i) return(r_full())
		run_receipt(input$id, rec(), templates(), params(), shop = shop_sel(), until = stages$name[i + 1])
	})

	plot_stage = reactive({
		x = r_stage()
		reached = stage_reached(x)$i
		# a failed stage has no output (yet): show the plot of the stage before
		if (stage_reached(x)$failed && reached > 1) reached = reached - 1
		stages$plot[min(stage_i(), reached)]
	})

	output$stage_note = renderUI({
		i = stage_i()
		s = stage_reached(r_full())
		if (i > s$i) div(class = "small-note", style = "color:#c0392b",
						 sprintf("Stage %d not reached: processing stopped at stage %d (%s)", i, s$i, stages$label[s$i]))
	})

	output$plot = renderPlot({
		x = r_stage()
		validate(need(!is.null(x$meta$image_dim), "Image could not be read"))
		if (is.null(x$ocr)) {
			# stage 1: only the image (OCR not read yet)
			img = rdu_check_image(x, include_image = TRUE)$image
			dm = dim(img)
			grid::grid.newpage()
			asp = dm[2] / dm[1]
			grid::pushViewport(grid::viewport(width = grid::unit(min(1, asp / (dev.size()[1] / dev.size()[2])), "npc"),
											  height = grid::unit(min(1, (dev.size()[1] / dev.size()[2]) / asp), "npc")))
			grid::grid.raster(img)
			return(invisible())
		}
		ps = plot_stage()
		img = input$show_image && ps == 1
		plot(x, stage = ps, image = img, ocr_alpha = if (img) 0.6 else 1, removed = TRUE,
			 templates = if (input$show_columns) templates() else NULL)
	}, res = 72)

	output$legend = renderUI({
		ps = as.character(plot_stage())
		items = if (ps == "1" && !is.null(r_stage()$throughput$ocr_filter)) legend_cpl else legend_items[[ps]]
		marks = legend_marks[[ps]]
		if (!input$show_columns) marks = marks[names(marks) != "columns"]
		legend_ui(items, marks)
	})

	output$receipt_status = renderUI({
		x = r_full()
		err = attr(x, "error")
		prod = production()[[input$id]] %||% list(status = NA, error = NA)
		k = receipt_files(input$id, rec())$key
		tagList(
			div(style = "display:flex; gap:8px; align-items:baseline; flex-wrap:wrap;",
				# the full key of the receipt (file name) as tooltip
				strong(title = paste("key:", k), if (!is.na(x$shop)) x$shop else "no shop"),
				if (!is.null(err)) span(style = "color:#c0392b;", short_error(err)),
				if (!is.na(prod$status)) span(class = "small-note", title = if (!is.na(prod$error)) prod$error, "production:", prod$status),
				NULL),
			quality_chips(x),
			hr(style = "margin:8px 0;")
		)
	})

	output$stage_header = renderUI({
		i = stage_i()
		h5(sprintf("Output of stage %d: %s", i, stages$label[i]),
		   span(class = "small-note", code(paste0("rdu_", stages$name[i], "()"))))
	})

	# --- stage outputs
	output$stage_output = renderUI({
		i = stage_i()
		x = r_stage()
		if (i > stage_reached(x)$i) return(div(class = "small-note", "Stage not reached."))
		err = attr(x, "error")
		failed = if (!is.null(err) && stage_reached(x)$i == i) div(style = "color:#c0392b; margin-bottom:8px;", strong("Failed: "), short_error(err))

		content = switch(stages$name[i],
			check_image = tableOutput("o_image"),
			check_OCR = tagList(uiOutput("o_ocr_note"), DT::DTOutput("o_ocr")),
			filter_cpl = tagList(uiOutput("o_cpl_note"), DT::DTOutput("o_cpl")),
			compute_line_numbers = tagList(div(class = "small-note", "Number of OCR words per line (line number = block, paragraph and line of the OCR output)."),
										   DT::DTOutput("o_lnr")),
			create_lines = verbatimTextOutput("o_lines"),
			detect_shop = tagList(uiOutput("o_shop_note"), uiOutput("o_shop"), uiOutput("o_shop_kw_sel"), uiOutput("o_shop_kw")),
			match_product_anchors = tagList(uiOutput("o_anchor_note"), tableOutput("o_anchors"), verbatimTextOutput("o_anchor_lines")),
			get_product_lines = tagList(uiOutput("o_block_note"), verbatimTextOutput("o_block")),
			extract_table = tagList(
									uiOutput("o_realign_note"), tableOutput("o_raw"), h6("Totals"), tableOutput("o_totals")),
			process_table = tableOutput("o_processed"),
			check_table = tagList(uiOutput("o_sumcheck"),
								  tags$details(class = "more", tags$summary("Product table"), tableOutput("o_processed")),
								  tags$details(class = "more", tags$summary("Indicators"), uiOutput("o_indicators")),
								  tags$details(class = "more", tags$summary("Reasons"), uiOutput("o_reasons"))))
		tagList(failed, content)
	})

	output$o_image = renderTable({
		x = r_stage()
		dm = x$meta$image_dim
		f = x$files$image
		data.frame(property = c("file", "type", "size (kB)", "height (px)", "width (px)", "channels"),
				   value = c(basename(f), tools::file_ext(f), round(file.size(f) / 1024),
				   		  dm[1], dm[2], if (length(dm) == 3) dm[3] else 1))
	})

	output$o_ocr_note = renderUI({
		o = req(r_stage()$ocr)
		div(class = "small-note", sprintf("%d OCR words (with text). conf: confidence as given by the OCR engine (0-100, rounded down). Mean confidence: %.1f.", nrow(o), mean(o$conf, na.rm = TRUE)))
	})
	output$o_ocr = DT::renderDT({
		o = as.data.frame(req(r_stage()$ocr))
		cols = intersect(c("block_num", "par_num", "line_num", "word_num", "left", "top", "width", "height", "conf", "text"), names(o))
		o = floor_conf(o[, cols])
		dt(o, page_length = 25, selection = "none")
	})

	# OCR words with their characters per line (cpl), and whether they were removed
	cpl_table = reactive({
		x = r_stage()
		req(x$ocr)
		p = params()$chars_per_line
		o = floor_conf(as.data.frame(x$ocr))
		o$cpl = round(x$meta$image_dim[2] / (o$width / nchar(o$text)), 1)
		o$result = ifelse(o$cpl < p$max, "removed: font too large",
						  ifelse(o$cpl > p$min, "removed: font too small", "kept"))
		o[, c("text", "cpl", "result", "conf", "left", "top")]
	})
	output$o_cpl_note = renderUI({
		o = cpl_table()
		p = params()$chars_per_line
		div(class = "small-note",
			sprintf("Font size is measured as cpl: the number of characters that would fit on a line of the image width. Words are kept if %s ≤ cpl ≤ %s (du_params: chars_per_line max and min). Kept: %d, removed: %d (font too large: %d, too small: %d).",
					p$max, p$min, sum(o$result == "kept"), sum(o$result != "kept"),
					sum(o$result == "removed: font too large"), sum(o$result == "removed: font too small")))
	})
	output$o_cpl = DT::renderDT({
		o = cpl_table()
		o = o[order(o$result == "kept", o$cpl), ]
		dt(o, page_length = 25, selection = "none") |>
			DT::formatStyle("result", color = DT::styleEqual("kept", "#1e8449", default = "#c0392b"))
	})

	output$o_lnr = DT::renderDT({
		o = r_stage()$throughput$ocr_filter
		req("ln" %in% names(o))
		d = do.call(rbind, lapply(split(o, o$ln), function(g) data.frame(ln = g$ln[1], words = nrow(g), text = paste(g$text, collapse = " "))))
		dt(d, page_length = 50, selection = "none")
	})

	output$o_lines = renderText({
		numbered_lines(req(r_stage()$throughput$text_lines))
	})

	output$o_shop_note = renderUI({
		p = params()
		x = r_stage()
		div(class = "small-note", style = "margin-bottom:8px;",
			sprintf("A template is a candidate if 'required' (mean distance of the required keywords) < match_tolerance_required (%s). If a unique keyword matches (distance < match_tolerance_unique = %s), only those templates are considered, and for these the threshold for 'required' is match_tolerance_required_unique (%s). The candidate with the lowest 'required' score is chosen. Detected: %s",
					p$match_tolerance_required, p$match_tolerance_unique, rdu:::tolerance_required_unique(p),
					if (!is.na(shop_sel())) paste(x$shop, "(set manually; detection skipped)") else if (is.na(x$shop)) "none" else x$shop))
	})
	# keyword distances (best matching line per keyword), for all templates
	shop_detail = reactive({
		x = r_stage()
		req(x$throughput$text_lines)
		rdu_shop_scores(x, templates(), params(), detail = TRUE)
	})

	green = "#d4efdc"
	grey = "#e9ecef"
	fmt = function(v) ifelse(is.finite(v), sprintf("%.2f", v), "")

	output$o_shop = renderUI({
		req(shop_detail())
		sc = rdu_shop_scores(r_stage(), templates(), params())
		any_unique = any(sc$unique_ok)
		rows = lapply(seq_len(nrow(sc)), function(k) {
			bg_row = if (any_unique && !sc$unique_ok[k]) grey else NA
			# background per cell (bootstrap tables set the background on the cells)
			bg = function(ok) { b = if (ok) green else bg_row; if (is.na(b)) "" else paste0("background:", b, ";") }
			cell = function(v, ok) tags$td(style = paste0("text-align:right;", bg(ok)), fmt(v))
			tags$tr(style = if (!is.na(bg_row)) "color:#6c757d;",
					tags$td(style = bg(FALSE), sc$shop[k]), cell(sc$required[k], sc$required_ok[k]), cell(sc$unique[k], sc$unique_ok[k]))
		})
		tagList(
			tags$table(class = "table table-sm", style = "width:auto; min-width:260px; margin-bottom:4px;",
					   tags$thead(tags$tr(tags$th("shop"), tags$th(style = "text-align:right;", "required"), tags$th(style = "text-align:right;", "unique"))),
					   tags$tbody(rows)),
			div(class = "small-note", style = "margin-bottom:12px;",
				span(style = paste0("background:", green, "; padding:0 4px;"), "green"), ": below the tolerance.",
				if (any_unique) tagList(" ", span(style = paste0("background:", grey, "; padding:0 4px;"), "grey"), ": not considered, since another template has a matching unique keyword.")))
	})

	output$o_shop_kw_sel = renderUI({
		x = r_stage()
		req(shop_detail())
		s = x$shop
		if (is.na(s)) s = rdu_shop_scores(x, templates(), params())$shop[1]
		selectInput("shop_kw", "Keywords of template", choices = names(templates()), selected = s, width = "260px")
	})

	output$o_shop_kw = renderUI({
		d = shop_detail()
		req(input$shop_kw)
		p = params()
		d = d[d$shop == input$shop_kw, ]
		kw_table = function(type, tol) {
			dd = d[d$type == type, ]
			if (!nrow(dd)) return(div(class = "small-note", "(none)"))
			tags$table(class = "table table-sm",
				tags$thead(tags$tr(tags$th("keyword / best matching line"), tags$th(style = "text-align:right;", "dist"))),
				tags$tbody(lapply(seq_len(nrow(dd)), function(k) tags$tr(
					tags$td(dd$keyword[k], div(class = "small-note", sprintf("%d: %s", as.integer(dd$ln[k]), dd$line[k]))),
					tags$td(style = paste0("text-align:right;", if (dd$dist[k] < tol) paste0("background:", green, ";")), fmt(dd$dist[k]))))))
		}
		layout_columns(col_widths = c(6, 6),
			div(h6(sprintf("Required (mean < %s)", p$match_tolerance_required)), kw_table("required", p$match_tolerance_required)),
			div(h6(sprintf("Unique (any < %s)", p$match_tolerance_unique)), kw_table("unique", p$match_tolerance_unique)))
	})

	output$o_anchor_note = renderUI({
		div(class = "small-note", sprintf("Template %s: product anchors are matched (case insensitive) to the best line (distance ≤ anchor_tolerance = %s, and at most a third of the number of characters of the anchor). items_start / items_end: offset from the anchor line to the start / end of the product block.",
										  r_stage()$shop, params()$anchor_tolerance))
	})
	output$o_anchors = renderTable({
		a = as.data.frame(req(r_stage()$throughput$product_anchors))
		a$dist = if ("dist" %in% names(a)) a$dist else NA
		a$ln = if ("ln" %in% names(a)) a$ln else NA
		a$found = !is.na(a$ln)
		a[, intersect(c("text", "found", "ln", "dist", "items_start", "items_end", "ln_prod_start", "ln_prod_end"), names(a))]
	}, na = "")
	output$o_anchor_lines = renderText({
		x = r_stage()
		txt = req(x$throughput$text_lines)
		mark = ifelse(seq_along(txt) %in% x$throughput$product_anchors$ln, "A", " ")
		numbered_lines(txt, mark = mark)
	})

	output$o_block_note = renderUI({
		m = r_stage()$meta
		div(class = "small-note", sprintf("Product block: lines %s to %s (the first start line and first end line of the anchors).",
										  m$ln_prod_start %||% "?", m$ln_prod_end %||% "?"))
	})
	output$o_block = renderText({
		x = r_stage()
		txt = req(x$throughput$text_lines)
		m = x$meta
		req(m$ln_prod_start, m$ln_prod_end)
		i = seq.int(max(1, m$ln_prod_start), min(length(txt), m$ln_prod_end))
		mark = ifelse(i %in% x$throughput$product_anchors$ln, "A", "P")
		numbered_lines(txt, idx = i, mark = mark)
	})

	output$o_realign_note = renderUI({
		ra = r_stage()$throughput$row_alignment
		if (!is.data.frame(ra)) return(NULL)
		mv = ra[ra$ln != ra$ln_ocr, ]
		h = r_stage()$throughput$row_alignment_h
		div(class = "chips", span(class = "chip", title = "Folded or bent receipt: amounts moved to their product row",
			sprintf("%d amounts moved: %s", nrow(mv), paste(sprintf("%d\u2192%d", mv$ln_ocr, mv$ln), collapse = ", "))))
	})

	output$o_raw = renderTable({
		tab = r_stage()$table_raw
		validate(need(!is.null(tab) && nrow(tab), "No product lines found"))
		tab = as.data.frame(tab)
		tab$ln = as.integer(tab$ln)
		tab
	}, na = "")
	output$o_totals = renderTable({
		x = r_stage()
		get = function(d) if (is.data.frame(d) && nrow(d)) d$text[1] else NA_character_
		data.frame(total = c("total without discount", "total (paid)"),
				   line = c(paste(x$meta$lns$total_no_discount, collapse = ","), paste(x$meta$lns$total_discount, collapse = ",")),
				   text = c(get(x$total_no_discount), get(x$total_discount)),
				   value = c(if (is.data.frame(x$total_no_discount)) num1(x$total_no_discount$value) else NA, total_paid(x)))
	}, na = "")

	output$o_processed = renderTable({
		x = r_stage()
		tab = as.data.frame(x$table_processed)
		validate(need(nrow(tab) > 0, "No products"))
		tot = data.frame(ln = NA, product = c("sum", "total paid (receipt)"),
						 price = c(sum(tab$price, na.rm = TRUE), NA),
						 discount = c(sum(tab$discount, na.rm = TRUE), NA),
						 price_net = c(sum(tab$price_net, na.rm = TRUE), total_paid(x)))
		tab = rbind(tab[, names(tot)], tot)
		tab$ln = as.integer(tab$ln)
		# flags per product line (rdu_quality, computed in the last stage)
		qr = r_full()$quality$rows
		if (is.data.frame(qr) && nrow(qr)) tab$flags = gsub(",", ", ", qr$flags[match(tab$ln, qr$ln)])
		# misread prices (price_outlier) in red
		out = !is.na(tab$flags) & grepl("price_outlier", tab$flags)
		fmt = function(v) ifelse(is.na(v), "", sprintf("%.2f", v))
		for (col in c("price", "discount", "price_net")) tab[[col]] = fmt(tab[[col]])
		tab$price[out] = sprintf("<span style='color:%s; font-weight:bold;'>%s</span>", pc[["problem"]], tab$price[out])
		tab$product = htmltools::htmlEscape(tab$product)
		# the discount that is not assigned to a product (a separate row) in red
		na_row = is.na(tab$ln) & !(tab$product %in% tot$product)
		for (col in c("product", "discount", "price_net")) tab[[col]][na_row] = sprintf("<span style='color:%s;'>%s</span>", pc[["problem"]], tab[[col]][na_row])
		tab
	}, na = "", sanitize.text.function = function(x) x)

	output$o_reasons = renderUI({
		rs = as.data.frame(r_stage()$quality$reasons)
		validate(need(nrow(rs) > 0, "None"))
		tags$table(class = "table table-sm", style = "width:auto;",
			tags$tbody(lapply(seq_len(nrow(rs)), function(i) tags$tr(
				tags$td(style = "white-space:nowrap;", code(rs$code[i])), tags$td(class = "small-note", rs$message[i])))))
	})

	output$o_sumcheck = renderUI({
		x = r_stage()
		sc = x$scores
		tab = x$table_processed
		validate(need(is.data.frame(tab), "No product table"))
		val = function(d) if (is.data.frame(d) && nrow(d)) num1(d$value) else NA_real_
		lns = function(l) if (length(l)) paste0(" (line ", paste(l, collapse = ", "), ")") else ""
		sp = num1(sc$sum_prices) %|NA|% sum(tab$price, na.rm = TRUE)
		sd = num1(sc$sum_discount) %|NA|% (sum(tab$price, na.rm = TRUE) - sum(tab$price_net, na.rm = TRUE))
		oi = num1(sc$other_in_total) %|NA|% sum(x$throughput$skipped_in_total$price, na.rm = TRUE)
		ob = num1(sc$other_discount_block) %|NA|% 0
		si = num1(sc$sum_discount_inline) %|NA|% 0
		tnd = val(x$total_no_discount)
		td = val(x$total_discount)
		comp_nd = sp + oi - si
		comp_td = sp + oi - sd + ob
		d_nd = round(tnd - comp_nd, 2)
		d_td = round(td - comp_td, 2)
		src = x$quality$indicators$total_source %||% NA
		eur = function(v) if (is.na(v)) "–" else sprintf("%.2f", v)
		diffcell = function(d) {
			if (is.na(d)) return(tags$td("–"))
			ok = abs(d) < 0.005
			tags$td(style = sprintf("font-weight:bold; color:%s;", if (ok) "#1e8449" else "#c0392b"),
					if (ok) "0.00 ✓" else sprintf("%+.2f", d))
		}
		row = function(label, a, b, tip = NULL) tags$tr(title = tip, tags$td(label),
														 tags$td(style = "text-align:right;", a), tags$td(style = "text-align:right;", b))
		n_items = sum(!is.na(tab$ln))
		ln_txt = function(l) if (length(l)) paste0(" (", paste(l, collapse = ","), ")") else ""
		tags$table(class = "table table-sm sumcheck", style = "width:auto;",
			tags$thead(tags$tr(tags$th(""), tags$th(style = "text-align:right;", "subtotal"), tags$th(style = "text-align:right;", "total"))),
			tags$tbody(
				row(sprintf("\u03A3 prices (%d)", n_items), eur(sp), eur(sp), "sum of the prices of the product lines"),
				if (abs(oi) >= 0.005) row("+ deposits etc.", eur(oi), eur(oi), "skip lines with in_total (e.g. STATIEGELD)"),
				if (si >= 0.005) row(span(style = paste0("color:", pc[["discount"]]), "\u2212 discounts (products)"), eur(si), eur(si), "inline discounts (in the product block, so in the subtotal)"),
				row(span(style = paste0("color:", pc[["discount"]]), if (si >= 0.005) "\u2212 discounts (block)" else "\u2212 discounts"), "", eur(sd - si), "discount block (between subtotal and total), incl. not assigned"),
				if (abs(ob) >= 0.005) row("+ other (discount block)", "", eur(ob), "other amounts in the discount block (e.g. PLUSPunten)"),
				row(strong("= computed"), strong(eur(comp_nd)), strong(eur(comp_td))),
				row(span(style = paste0("color:", pc[["total"]]), strong("receipt"), span(class = "small-note", ln_txt(c(x$meta$lns$total_no_discount, x$meta$lns$total_discount)))),
					strong(eur(tnd)), strong(eur(td)), if (!is.na(src) && src != "total line") paste("total read from:", src)),
				tags$tr(title = "receipt \u2212 computed", tags$td(strong("\u0394")), diffcell(d_nd), diffcell(d_td))))
	})

	output$o_indicators = renderUI({
		x = r_stage()
		q = x$quality
		validate(need(!is.null(q), "Not computed"))
		ind = c(q$indicators, x$scores[c("cpl_too_small", "cpl_too_large")])
		rows = unlist(lapply(names(quality_groups), function(g) {
			grp = quality_groups[[g]]
			c(list(tags$tr(tags$th(colspan = 2, style = "background:#f3f3f3;", g))),
			  lapply(names(grp), function(nm) {
			  	v = unlist(ind[[nm]])
			  	info = grp[[nm]]
			  	txt = format_indicator(v, info[2])
			  	if (nm == "anchors_found" && !is.null(ind$anchors)) txt = paste(txt, "of", ind$anchors)
			  	warn = quality_warn(nm, if (length(v)) v[1] else NA, ind)
			  	tags$tr(title = paste0(nm, ": ", info[3]), tags$td(info[1]),
			  			tags$td(style = sprintf("text-align:right; white-space:nowrap;%s", if (warn) " color:#c0392b; font-weight:bold;" else ""), txt))
			  }))
		}), recursive = FALSE)
		tags$table(class = "table table-sm", style = "width:auto;", tags$tbody(rows))
	})

	observeEvent(input$edit_shop_tpl, {
		s = r_full()$shop
		if (is.na(s) && !is.null(r_full()$throughput$text_lines)) s = rdu_shop_scores(r_full(), templates(), params())$shop[1]
		if (!is.na(s)) updateSelectInput(session, "tpl", selected = s)
		nav_select("nav", "Templates")
	})

	# --- template editor
	output$config_status = renderUI({
		m = modified()
		div(class = "small-note", style = "margin:8px 0;",
			strong("Templates: "), dirs()$templates_dir, HTML(" &nbsp; "),
			strong("Parameters: "), dirs()$params_file, br(),
			if (length(m)) span(style = "color:#c0392b", strong("Applied, not saved: "), paste(m, collapse = ", "))
			else "No unsaved changes")
	})

	msg = reactiveVal(NULL)
	output$tpl_msg = renderUI(msg())
	show_msg = function(text, ok = TRUE) msg(div(style = paste0("margin-top:10px; color:", if (ok) "#1e8449" else "#c0392b"), text))

	current_text = function(name) if (name == ".params") work_params() else work_templates()[[name]]

	observeEvent(input$tpl, {
		updateTextAreaInput(session, "tpl_text", value = current_text(input$tpl))
		msg(NULL)
	})

	apply_edit = function() {
		name = input$tpl
		txt = input$tpl_text
		x = tryCatch(yaml::yaml.load(txt), error = function(e) e)
		if (inherits(x, "error")) {
			show_msg(paste("YAML error:", conditionMessage(x)), FALSE)
			return(FALSE)
		}
		problem = if (name == ".params") check_params(x) else check_template(x)
		if (!is.null(problem)) {
			show_msg(problem, FALSE)
			return(FALSE)
		}
		if (name == ".params") {
			work_params(txt)
		} else {
			w = work_templates(); w[[name]] = txt; work_templates(w)
		}
		TRUE
	}

	observeEvent(input$apply, {
		if (apply_edit()) show_msg("Applied (not saved). All results are updated.")
	})

	observeEvent(input$revert, {
		name = input$tpl
		if (name == ".params") {
			work_params(saved_params())
		} else if (name %in% names(saved_templates())) {
			w = work_templates(); w[[name]] = saved_templates()[[name]]; work_templates(w)
		} else {
			show_msg("This template has not been saved yet; nothing to revert to.", FALSE)
			return()
		}
		updateTextAreaInput(session, "tpl_text", value = current_text(name))
		show_msg("Reverted to the saved version.")
	})

	observeEvent(input$save, {
		if (!apply_edit()) return()
		name = input$tpl
		txt = current_text(name)
		file = if (name == ".params") dirs()$params_file else template_file(name, dirs()$templates_dir)
		res = tryCatch(writeLines(txt, file), error = function(e) e)
		if (inherits(res, "error")) {
			show_msg(paste("Could not save:", conditionMessage(res)), FALSE)
			return()
		}
		if (name == ".params") {
			saved_params(txt)
		} else {
			s = saved_templates(); s[[name]] = txt; saved_templates(s)
		}
		show_msg(paste("Saved to", file, "- don't forget to commit the change in the templates repository."))
	})

	observeEvent(input$new_tpl, {
		name = trimws(input$new_name)
		if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", name)) {
			show_msg("Use a name with letters, digits and underscores only, starting with a letter.", FALSE)
			return()
		}
		if (name %in% names(work_templates())) {
			show_msg(paste("Template", name, "already exists."), FALSE)
			return()
		}
		if (input$tpl == ".params") {
			show_msg("Select a template to copy first.", FALSE)
			return()
		}
		w = work_templates(); w[[name]] = input$tpl_text; work_templates(w[order(names(w))])
		update_template_choices(selected = name)
		show_msg(paste("Template", name, "created (applied, not saved). Click 'Save to file' to keep it."))
	})
}

shinyApp(ui, server)
