#' Initiate a rdu object
#'
#' Initiate a rdu object
#'
#' @param file_image path the the image file (required)
#' @param file_OCR path the the OCR file (required)
#' @param meta meta information, not used yet
#' @param shop Set the shop template (use `NA` to determine automatically later on with [rdu_detect_shop()])
#' @param templates the shop templates (a named list, see [rdu_read_templates()]). Only required when `shop` is specified, to check whether `shop` is a known template
#' @param total_discount Total price paid, so with discounts already applied. If not specified it is read from the receipt.
#' @return an rdu object
#' @import readr jpeg grid png dplyr tidyr yaml jsonlite
#' @importFrom grDevices png dev.off dev.size
#' @importFrom stats density na.omit median quantile
#' @importFrom utils head
#' @importFrom lobstr tree
#' @importFrom cli cli_warn cli_abort cli_inform
#' @importFrom stringdist stringdist
#' @examples
#' file_image = system.file("examples/inputs/receipt_plus.png", package = "rdu")
#' file_OCR = system.file("examples/inputs/receipt_plus.tsv", package = "rdu")
#' templates = rdu_read_templates(system.file("examples/config/templates", package = "rdu"))
#'
#' # shop detected later on with rdu_detect_shop()
#' r = rdu_init(file_image = file_image, file_OCR = file_OCR)
#'
#' # shop specified: templates required to check the shop name
#' r = rdu_init(file_image = file_image, file_OCR = file_OCR, shop = "Plus", templates = templates)
#' @export
rdu_init = function(file_image, file_OCR, meta = list(), shop = NA, templates = NULL, total_discount = NA) {
  if (!is.na(shop)) {
    if (is.null(templates)) cli_abort("{.arg templates} is required when {.arg shop} is specified")
    if (!(shop %in% names(templates))) cli_abort("shop {.str {shop}} unknown. Options: {.str {names(templates)}}")
  }

  if (missing(file_image)) cli_abort("file_image missing ")
  if (!file.exists(file_image)) cli_abort("file_image incorrect")

  if (missing(file_OCR)) cli_abort("file_OCR missing ")
  if (!file.exists(file_OCR)) cli_abort("file_OCR incorrect")

  if (!is.na(total_discount)) total_discount = data.frame(value = total_discount)

  structure(list(files = list(image = file_image, OCR = file_OCR),
                 ocr = NULL,
                 shop = shop,
                 total_discount = total_discount,
                 meta = meta,
                 throughput = list(),
                 scores = list()),
            class = c("rdu", "list"))
}

#' Check the receipt image
#'
#' Check the receipt image
#'
#' @param r `rdu` object
#' @param include_image should the image itself be included in the returned `rdu` object? `FALSE` by default
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_check_image = function(r, include_image = FALSE) {
  # read image
  is_png = grepl("\\.png$", r$files$image, ignore.case = TRUE)
  is_jpg = grepl("\\.jpe?g$", r$files$image, ignore.case = TRUE)

  if (!is_png && !is_jpg) {
    r$abort = "check_image: unsupported file type"
    return(r)
  }

  tryCatch({
      if (is_png) {
        image = png::readPNG(r$files$image)
      } else if (is_jpg) {
        image = jpeg::readJPEG(r$files$image)
      }
      if (include_image) r$image = image
      r$meta$image_dim = dim(image)
      r
    },
    error = function(e) {
      r$abort = "check_image: corrupt image file"
      r
    }
  )

}

#' Read and check the OCR file
#'
#' Read and check the OCR file. Two formats are supported:
#'
#' * a TSV file in the Tesseract format (columns `text`, `left`, `top`, `width` and `line_num` are required; `block_num` and `par_num` are used if present)
#' * a json file with the native output of PaddleOCR, which is converted to the Tesseract format with [rdu_paddle_to_ocr()]
#'
#' @param r `rdu` object
#' @return an rdu object. In case of an error, the attribute `"abort"` is added, which contains the error message
#' @export
rdu_check_OCR = function(r) {
  if ("abort" %in% names(r)) return(r)

  is_tsv = grepl("\\.tsv$", r$files$OCR, ignore.case = TRUE)
  is_json = grepl("\\.json$", r$files$OCR, ignore.case = TRUE)

  if (is_json) {
    # PaddleOCR output
    df = tryCatch(rdu_paddle_to_ocr(r$files$OCR), error = function(e) conditionMessage(e))
    if (is.character(df)) {
      r$abort = paste0("check_OCR: json file could not be read as PaddleOCR output: ", df)
      return(r)
    }
    r$meta$ocr_engine = "paddle"
  } else if (is_tsv) {
    # read ocr data
    # quote = "": OCR text can contain a single " which would otherwise start a
    # quoted field and swallow all following lines up to the next "
    # na = character(): keep text such as "NA" as is; empty texts are removed below
    df = read_tsv(r$files$OCR, quote = "", na = character(),
                  col_types = cols(text = col_character(), .default = col_guess()),
                  show_col_types = FALSE)
  } else {
    r$abort = "check_OCR: file_OCR should be a tsv file (Tesseract format) or a json file (PaddleOCR output)"
    return(r)
  }

  missings = setdiff(c("text", "left", "top", "width", "line_num"), names(df))
  if (length(missings)) {
    r$abort = paste0("check_OCR: the following columns are missing: ", paste0("\"", missings, "\"", collapse = ", "))
    return(r)
  } else {
    r$ocr = df %>% filter(!is.na(text), text != "")
  }
  r
}
