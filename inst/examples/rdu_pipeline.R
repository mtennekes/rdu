file_image = system.file("examples/inputs/receipt_plus.png", package = "rdu")
file_OCR = system.file("examples/inputs/receipt_plus.tsv", package = "rdu")
params = yaml::read_yaml(system.file("examples/config/du_params.yaml", package = "rdu"))
templates = rdu_read_templates(system.file("examples/config/templates", package = "rdu"))

# shop = NA: the shop is detected by rdu_detect_shop(). To set it manually, use
# e.g. shop = "Plus" (templates is then required to check the shop name)
r = rdu_init(file_image = file_image, file_OCR = file_OCR, shop = NA, templates = templates, total_discount = 44.12) |>
  rdu_check_image() |>
  rdu_check_OCR() |>
  rdu_filter_cpl(params) |>
  rdu_compute_line_numbers() |>
  rdu_create_lines() |>
  rdu_detect_shop(templates, params) |>
  rdu_match_product_anchors(templates, params) |>
  rdu_get_product_lines() |>
  rdu_extract_table(templates, params) |>
  rdu_process_table() |>
  rdu_check_table() |>
  rdu_write(file = "output.json", include_throughput = FALSE)

# Alternative: run all stages at once (stops at the first stage that fails)
r = rdu_init(file_image = file_image, file_OCR = file_OCR, total_discount = 44.12) |>
  rdu_run(templates, params)
attr(r, "error") # NULL if all stages succeeded

# Dashboard to inspect the steps and fine-tune the templates. The input folder should
# contain <id>.jpg (or .png) and <id>.tsv files, the templates folder one yaml file per template
if (interactive()) {
  rdu_dashboard(input_dir = system.file("examples/inputs", package = "rdu"),
                templates_dir = system.file("examples/config/templates", package = "rdu"),
                params_file = system.file("examples/config/du_params.yaml", package = "rdu"))
}
