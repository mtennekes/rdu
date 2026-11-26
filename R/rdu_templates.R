# A configuration folder with a templates subfolder (e.g. config/templates next to
# config/du_params.yaml): the subfolder, otherwise the folder itself
templates_folder = function(path) {
  sub = file.path(path, "templates")
  if (dir.exists(sub) && length(list.files(sub, pattern = "\\.ya?ml$"))) sub else path
}

# Is the (parsed) yaml a shop template? (and not e.g. the parameters file)
is_template = function(tp) {
  is.list(tp) && any(c("detect_shop_required", "products", "prices") %in% names(tp))
}

#' Read shop templates
#'
#' Read shop templates. The recommended format is a folder with one yaml file per
#' template, e.g. `AH.yaml`, `Plus.yaml`. The file name (without extension) is the
#' template (shop) name. For backward compatibility, a single yaml file that contains
#' all templates (with the template names as top-level keys) is also supported.
#'
#' @param path folder with one yaml file per template, or a single yaml file with all templates
#' @return named list of templates, as used by [rdu_detect_shop()], [rdu_extract_table()], etc.
#' @examples
#' templates = rdu_read_templates(system.file("examples/config/templates", package = "rdu"))
#' names(templates)
#' @seealso [rdu_split_templates()]
#' @export
rdu_read_templates = function(path) {
  if (dir.exists(path)) {
    sub = templates_folder(path)
    if (sub != path) {
      cli_inform("Using the templates in {.path {sub}}")
      return(rdu_read_templates(sub))
    }
    files = list.files(path, pattern = "\\.ya?ml$", full.names = TRUE)
    if (!length(files)) cli_abort("No yaml files found in {.path {path}}")
    templates = lapply(files, yaml::read_yaml)
    names(templates) = tools::file_path_sans_ext(basename(files))
    # files that are not templates (e.g. the parameters file du_params.yaml) are skipped
    is_tpl = vapply(templates, is_template, logical(1))
    if (any(!is_tpl)) cli_warn("Skipped (not a template): {.file {basename(files[!is_tpl])}}")
    templates = templates[is_tpl]
    if (!length(templates)) cli_abort("No templates found in {.path {path}}")
    dupl = names(templates)[duplicated(names(templates))]
    if (length(dupl)) cli_abort("Duplicated template names: {.str {dupl}}")
  } else if (file.exists(path)) {
    templates = yaml::read_yaml(path)
  } else {
    cli_abort("{.path {path}} not found")
  }
  templates[order(names(templates))]
}

#' Split a templates file into one file per template
#'
#' Split a yaml file that contains all templates (with the template names as top-level keys)
#' into a folder with one yaml file per template. The text is copied as is (with one level
#' of indentation removed), so comments and formatting are kept.
#'
#' @param file yaml file with all templates
#' @param dir output folder (created if needed)
#' @param overwrite overwrite existing files?
#' @return the file names, invisibly
#' @seealso [rdu_read_templates()]
#' @export
rdu_split_templates = function(file, dir, overwrite = FALSE) {
  lns = readLines(file, warn = FALSE)
  starts = grep("^[^[:space:]#][^:]*:[[:space:]]*$", lns)
  if (!length(starts)) cli_abort("No top-level template names found in {.path {file}}")
  ends = c(starts[-1] - 1L, length(lns))
  nms = sub(":[[:space:]]*$", "", lns[starts])

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  files = file.path(dir, paste0(nms, ".yaml"))
  if (!overwrite && any(file.exists(files))) cli_abort("Files already exist in {.path {dir}}. Use {.code overwrite = TRUE}")

  for (i in seq_along(nms)) {
    body = lns[seq.int(starts[i] + 1L, length.out = max(0L, ends[i] - starts[i]))]
    ind = regmatches(body, regexpr("^ +", body))
    ind = if (length(ind)) min(nchar(ind)) else 0L
    body = sub(paste0("^ {0,", ind, "}"), "", body)
    while (length(body) && !nzchar(trimws(body[length(body)]))) body = body[-length(body)]
    writeLines(body, files[i])
  }

  # check: same content as the original
  if (!identical(rdu_read_templates(dir)[nms], yaml::read_yaml(file)[nms])) {
    cli_warn("Split templates differ from {.path {file}}; please check")
  }
  invisible(files)
}
