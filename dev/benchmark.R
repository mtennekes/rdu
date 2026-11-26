# Benchmark: measure the quality of the processing on a batch of receipts
#
# Use this before and after every change in the code (R/) or in the templates, to see what
# the change does on real production data. The key quality measure is consistency: does the
# sum of the extracted prices match the total on the receipt (to the cent)? This needs no
# manually labelled data, and a receipt that is consistent is almost certainly extracted
# correctly.
#
# Usage (from the package folder):
#   Rscript dev/benchmark.R <input_dir> <templates_dir> <params_file> <out.rds> [<previous.rds>]
#
#   input_dir: flat folder (<id>.jpg/.png, <id>.tsv), an unzipped benchmark run from
#              production (<key>/<key>.jpg/.png, <key>/traditioneel/receipt.tsv) or a
#              PaddleOCR export (input/<id>.jpg/.png, raw/<id>.json: native PaddleOCR
#              output, converted with rdu_paddle_to_ocr())
#   previous.rds: output of an earlier run: the receipts that changed are listed
#
# Output per receipt: shop, ok (no abort), error, n (products), priced (% products with a price),
# total (total paid, as read), diff (total minus the sum of the net prices), diff_nd (the same
# for the total without discount), consistent (diff or diff_nd is 0), quality (status of
# rdu_quality: verified, unverified, check or failed) and reasons (codes).

args = commandArgs(trailingOnly = TRUE)
if (length(args) < 4) stop("Usage: Rscript benchmark.R <input_dir> <templates_dir> <params_file> <out.rds> [<previous.rds>]")

suppressMessages(pkgload::load_all(".", quiet = TRUE))

input_dir = args[1]
templates = rdu_read_templates(args[2])
params = yaml::read_yaml(args[3])

# receipts (both layouts)
tsvs = list.files(input_dir, pattern = "\\.tsv$", full.names = TRUE)
if (dir.exists(file.path(input_dir, "raw")) && dir.exists(file.path(input_dir, "input"))) {
	jsons = list.files(file.path(input_dir, "raw"), pattern = "\\.json$", full.names = TRUE)
	keys = sub("\\.json$", "", basename(jsons))
	img = vapply(keys, function(k) list.files(file.path(input_dir, "input"), pattern = paste0("^", k, "\\.(jpe?g|png)$"), ignore.case = TRUE, full.names = TRUE)[1], character(1))
	files = data.frame(key = keys, image = unname(img), tsv = jsons)[!is.na(img), ]
} else if (length(tsvs)) {
	keys = sub("\\.tsv$", "", basename(tsvs))
	img = vapply(keys, function(k) list.files(input_dir, pattern = paste0("^", k, "\\.(jpe?g|png)$"), ignore.case = TRUE, full.names = TRUE)[1], character(1))
	files = data.frame(key = keys, image = unname(img), tsv = tsvs)
} else {
	dirs = list.dirs(input_dir, recursive = FALSE)
	tsv = file.path(dirs, "traditioneel", "receipt.tsv")
	img = vapply(dirs, function(d) list.files(d, pattern = "\\.(jpe?g|png)$", ignore.case = TRUE, full.names = TRUE)[1], character(1))
	files = data.frame(key = basename(dirs), image = unname(img), tsv = tsv)[file.exists(tsv), ]
}
if (!nrow(files)) stop("No receipts found in ", input_dir)

num1 = function(x) {
	x = suppressWarnings(as.numeric(unlist(x)))
	if (length(x)) x[1] else NA_real_
}

run_one = function(i) {
	r = rdu_init(file_image = files$image[i], file_OCR = files$tsv[i])
	suppressMessages(suppressWarnings(rdu_run(r, templates, params)))
}
cores = if (.Platform$OS.type == "unix") max(1L, parallel::detectCores() - 1L) else 1L
res = parallel::mclapply(seq_len(nrow(files)), run_one, mc.cores = cores)
names(res) = files$key

tab = do.call(rbind, lapply(seq_along(res), function(i) {
	r = res[[i]]
	err = attr(r, "error")
	data.frame(key = files$key[i],
			   shop = if (is.na(r$shop)) "" else r$shop,
			   ok = is.null(err),
			   error = if (is.null(err)) "" else err,
			   n = if (is.null(r$table_processed)) NA_integer_ else nrow(r$table_processed),
			   priced = num1(r$scores$prods_price_perc),
			   total = if (is.data.frame(r$total_discount)) num1(r$total_discount$value) else NA_real_,
			   diff = round(num1(r$scores$total_diff), 2),
			   diff_nd = round(num1(r$scores$total_no_discount_diff), 2),
			   quality = if (is.null(r$quality)) NA_character_ else r$quality$status,
			   reasons = if (is.null(r$quality)) "" else paste(r$quality$reasons$code, collapse = ","))
}))
tab$consistent = (!is.na(tab$diff) & abs(tab$diff) < 0.005) | (!is.na(tab$diff_nd) & abs(tab$diff_nd) < 0.005)
saveRDS(list(table = tab, results = res), args[4])

# summary
cat(sprintf("%d receipts: %d processed (%d no shop), %d with a total, %d consistent (sum of prices = total), %d all products priced\n",
			nrow(tab), sum(tab$ok), sum(tab$shop == ""), sum(!is.na(tab$total)), sum(tab$consistent),
			sum(!is.na(tab$priced) & tab$priced >= 100)))
tab$shop2 = ifelse(tab$shop == "", "(none)", tab$shop)
print(aggregate(cbind(receipts = 1, processed = ok, total_found = !is.na(total), consistent) ~ shop2, tab, sum), row.names = FALSE)
cat("\nQuality status:\n")
print(table(factor(tab$quality, levels = c("verified", "unverified", "check", "failed"))))
rc = unlist(strsplit(tab$reasons[tab$reasons != ""], ","))
if (length(rc)) { cat("\nReasons:\n"); print(sort(table(rc), decreasing = TRUE)) }

# comparison with a previous run
if (length(args) >= 5) {
	prev = readRDS(args[5])$table
	m = merge(prev, tab, by = "key", suffixes = c(".prev", ""))
	changed = m[m$shop.prev != m$shop | m$ok.prev != m$ok | m$consistent.prev != m$consistent, ]
	cat(sprintf("\nCompared with %s: consistent %d -> %d\n", args[5], sum(m$consistent.prev), sum(m$consistent)))
	if (nrow(changed)) print(changed[, c("key", "shop.prev", "shop", "ok.prev", "ok", "consistent.prev", "consistent", "diff.prev", "diff")], row.names = FALSE)
}
