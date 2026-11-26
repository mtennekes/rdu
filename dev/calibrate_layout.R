# Calibrate the column layout of the templates (template field "layout", see ?rdu_calibrate_layout)
#
# Usage (from the package folder), with the output of benchmark.R:
#   Rscript dev/calibrate_layout.R <benchmark.rds>
#
# Prints the layout field per shop (YAML), to be added to the templates. Use a run with templates
# without a layout field, or with the current layout: the observed positions are not aligned.

args = commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Usage: Rscript calibrate_layout.R <benchmark.rds>")
suppressMessages(pkgload::load_all(".", quiet = TRUE))
res = readRDS(args[1])$results
cal = rdu_calibrate_layout(res)
for (s in names(cal)) {
	cat("#", s, "\n")
	cat(yaml::as.yaml(list(layout = cal[[s]])), "\n")
}
