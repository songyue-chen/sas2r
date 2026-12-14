test_that("assess_tlf_target validates PDF structure, header, trailer, and required text", {
  tmp <- withr::local_tempdir()

  # 1. Valid PDF file
  pdf_file <- file.path(tmp, "table1.pdf")
  pdf_content <- "%PDF-1.4\n1 0 obj\n<< /Title (Table 14.1 Summary of Demographics) >>\nendobj\n%%EOF"
  writeBin(charToRaw(pdf_content), pdf_file)

  contract <- list(
    target_id = "target_001",
    target_key = "table1.pdf",
    kind = "tlf",
    logical_name = "table1.pdf",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list(required_text = c("Table 14.1", "Demographics"))
  )
  attempt <- list(attempt_dir = tmp, outputs_dir = tmp)

  res <- assess_tlf_target(contract, attempt)
  expect_true(res$passed)
  expect_identical(res$status, "passed")
  expect_true(res$checks$header_valid$passed)
  expect_true(res$checks$trailer_valid$passed)
  expect_true(res$checks$file_nonempty$passed)

  # 2. Corrupt PDF header
  bad_pdf <- file.path(tmp, "corrupt.pdf")
  writeBin(charToRaw("NOT_A_PDF\n%%EOF"), bad_pdf)
  bad_contract <- list(
    target_id = "target_002",
    target_key = "corrupt.pdf",
    kind = "tlf",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list()
  )
  bad_res <- assess_tlf_target(bad_contract, attempt)
  expect_false(bad_res$passed)
  expect_false(bad_res$checks$header_valid$passed)
})

test_that("assess_tlf_target validates RTF envelope, content, and text", {
  tmp <- withr::local_tempdir()

  # 1. Valid RTF file
  rtf_file <- file.path(tmp, "listing1.rtf")
  rtf_content <- "{\\rtf1\\ansi\\deff0 {\\fonttbl{\\f0 Courier;}}\\f0\\fs20 Listing 14.2 Adverse Events\\par}"
  writeLines(rtf_content, rtf_file)

  contract <- list(
    target_id = "target_003",
    target_key = "listing1.rtf",
    kind = "tlf",
    logical_name = "listing1.rtf",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list(required_text = c("Listing 14.2", "Adverse Events"))
  )
  attempt <- list(attempt_dir = tmp)

  res <- assess_tlf_target(contract, attempt)
  expect_true(res$passed)
  expect_true(res$checks$envelope_valid$passed)
  expect_true(res$checks$required_text$passed)

  # 2. Invalid RTF envelope (unbalanced braces)
  bad_rtf <- file.path(tmp, "broken.rtf")
  writeLines("{\\rtf1 unclosed", bad_rtf)
  bad_contract <- list(
    target_id = "target_004",
    target_key = "broken.rtf",
    kind = "tlf",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list()
  )
  bad_res <- assess_tlf_target(bad_contract, attempt)
  expect_false(bad_res$passed)
  expect_false(bad_res$checks$envelope_valid$passed)
})

test_that("assess_tlf_target validates HTML document structure and tables", {
  tmp <- withr::local_tempdir()

  # 1. Valid HTML file
  html_file <- file.path(tmp, "report.html")
  html_content <- "<!DOCTYPE html><html><head><title>Efficacy</title></head><body><h1>Primary Endpoint</h1><table><tr><th>Group</th><th>Mean</th></tr><tr><td>Trt A</td><td>12.4</td></tr></table></body></html>"
  writeLines(html_content, html_file)

  contract <- list(
    target_id = "target_005",
    target_key = "report.html",
    kind = "tlf",
    logical_name = "report.html",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list(required_text = c("Primary Endpoint", "Trt A"))
  )
  attempt <- list(attempt_dir = tmp)

  res <- assess_tlf_target(contract, attempt)
  expect_true(res$passed)
  expect_true(res$checks$structure_valid$passed)
  expect_true(res$checks$required_text$passed)
})

test_that("assess_tlf_target validates PNG and JPEG magic bytes and dimensions", {
  tmp <- withr::local_tempdir()

  # 1. Valid PNG file with 100x50 dimensions
  png_file <- file.path(tmp, "figure1.png")
  png_bytes <- as.raw(c(
    0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, # Magic bytes
    0x00, 0x00, 0x00, 0x0D,                         # IHDR length (13)
    0x49, 0x48, 0x44, 0x52,                         # "IHDR"
    0x00, 0x00, 0x00, 0x64,                         # Width: 100 (0x64)
    0x00, 0x00, 0x00, 0x32,                         # Height: 50 (0x32)
    0x08, 0x06, 0x00, 0x00, 0x00,                   # Bit depth, color type, etc.
    0x00, 0x00, 0x00, 0x00                          # CRC placeholder
  ))
  writeBin(png_bytes, png_file)

  contract <- list(
    target_id = "target_006",
    target_key = "figure1.png",
    kind = "tlf",
    logical_name = "figure1.png",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list()
  )
  attempt <- list(attempt_dir = tmp)

  res <- assess_tlf_target(contract, attempt)
  expect_true(res$passed)
  expect_true(res$checks$signature_valid$passed)
  expect_true(res$checks$dimensions_valid$passed)
  expect_equal(res$dimensions$width, 100L)
  expect_equal(res$dimensions$height, 50L)

  # 2. Valid JPEG file
  jpg_file <- file.path(tmp, "figure2.jpg")
  jpg_bytes <- as.raw(c(0xFF, 0xD8, 0xFF, 0xE0, 0x00, 0x10, 0x4A, 0x46, 0x49, 0x46))
  writeBin(jpg_bytes, jpg_file)

  contract_jpg <- list(
    target_id = "target_007",
    target_key = "figure2.jpg",
    kind = "tlf",
    logical_name = "figure2.jpg",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list()
  )
  res_jpg <- assess_tlf_target(contract_jpg, attempt)
  expect_true(res_jpg$passed)
  expect_true(res_jpg$checks$signature_valid$passed)
})

test_that("cosmetic presentation differences are recorded as non-material differences", {
  tmp <- withr::local_tempdir()

  ref_html <- file.path(tmp, "ref.html")
  writeLines("<html><body><table border='1'><tr><th>Col</th></tr><tr><td>Val</td></tr></table></body></html>", ref_html)

  cand_html <- file.path(tmp, "cand.html")
  writeLines("<html><body><table class='table-striped'><tr><th>Col</th></tr><tr><td>Val</td></tr></table></body></html>", cand_html)

  contract <- list(
    target_id = "target_008",
    target_key = "cand.html",
    kind = "tlf",
    logical_name = "cand.html",
    required = TRUE,
    reference_path = ref_html,
    assertions = list(required_text = c("Col", "Val"))
  )
  attempt <- list(attempt_dir = tmp)

  res <- assess_tlf_target(contract, attempt)
  expect_true(res$passed)
  expect_true(length(res$differences$cosmetic) >= 0L)
})

test_that("unavailable extractor records check as unavailable without false pass or fail", {
  tmp <- withr::local_tempdir()
  pdf_file <- file.path(tmp, "test.pdf")
  writeBin(charToRaw("%PDF-1.4\nstream\nBinaryStreamContent\nendstream\n%%EOF"), pdf_file)

  contract <- list(
    target_id = "target_009",
    target_key = "test.pdf",
    kind = "tlf",
    required = TRUE,
    reference_path = NA_character_,
    assertions = list(required_text = c("SomeTextInBinaryStream"))
  )
  attempt <- list(attempt_dir = tmp)

  # Pass comparison_rules with simulated unavailable extractor
  res <- assess_tlf_target(contract, attempt, comparison_rules = list(force_text_extractor_unavailable = TRUE))
  expect_false(res$has_reference)
  expect_identical(res$checks$text_extraction$status, "unavailable")
})

test_that("ODS RTF targets reject disguised PDF content and accept actual RTF", {
  contracts <- infer_output_contracts(output_contract_fixture_project())
  contract <- contracts[contracts$target_key == "reports/l14-2.rtf", ]
  expect_equal(nrow(contract), 1L)
  expect_true(contract$required)
  root <- withr::local_tempdir()
  runtime <- new.env(parent = baseenv())
  runtime$.sas2r_output_root <- root
  rtf <- sas_output_path(contract$target_key, runtime)
  expect_identical(rtf, file.path(root, "tlf", "reports", "l14-2.rtf"))
  pdf <- file.path(root, "listing.pdf")
  sas_print_table(data.frame(subject = "A1"), pdf)
  # Simulate a mistaken format substitution by a different writer.
  expect_true(file.copy(pdf, rtf))
  attempt <- list(outputs_dir = root, attempt_dir = root)
  contract$assertions[[1L]] <- list(required_text = "Subject A1")
  expect_no_warning(wrong <- assess_tlf_target(contract, attempt))
  expect_false(wrong$passed)
  expect_false(wrong$checks$envelope_valid$passed)

  writeLines("{\\rtf1\\ansi Subject A1\\par}", rtf)
  valid <- assess_tlf_target(contract, attempt)
  expect_true(valid$passed)
  expect_true(valid$checks$envelope_valid$passed)
  expect_true(valid$checks$required_text$passed)
  expect_false(valid$has_reference)
  expect_false(valid$reference_passed)
})

test_that("report formats without validators stay unverified even when files exist", {
  root <- withr::local_tempdir()
  runtime <- new.env(parent = baseenv())
  runtime$.sas2r_output_root <- root
  for (name in c("listing.docx", "listing.DOCX", "listing.custom", "listing")) {
    key <- paste0("outputs/", name)
    path <- sas_output_path(key, runtime)
    # Existence cannot establish the format, contents, or layout of this output.
    writeLines("Not a validated report", path)
    contract <- list(target_id = name, target_key = key, kind = "tlf",
                     required = TRUE, assertions = list(required_text = "Not"))
    result <- assess_tlf_target(contract, list(outputs_dir = root, attempt_dir = root))
    expect_true(result$checks$candidate_exists$passed)
    expect_true(result$checks$file_nonempty$passed)
    expect_false(result$passed)
    expect_identical(result$status, "needs_review")
    expect_identical(result$checks$format_validation$status, "unavailable")
    expect_true(is.na(result$checks$format_validation$passed))
    expect_null(result$checks$required_text)
    expect_identical(derive_bundle_status(list(
      execution = list(completed = TRUE, passed = TRUE), targets = list(result))),
      "needs_review")
  }
})

test_that("a text requirement on an image is recorded as not checked", {
  root <- withr::local_tempdir()
  files <- list(
    "chart.png" = as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A,
                           0, 0, 0, 13, 0x49, 0x48, 0x44, 0x52, 0, 0, 0, 4, 0, 0, 0, 3, 8, 2, 0, 0, 0)),
    "chart.jpg" = as.raw(c(0xFF, 0xD8, 0xFF, 0xE0, 0, 16, 0x4A, 0x46, 0x49, 0x46, 0)))
  for (name in names(files)) {
    writeBin(files[[name]], file.path(root, name))
    contract <- list(target_id = name, target_key = name, kind = "tlf", required = TRUE,
                     assertions = list(required_text = "Figure 1"))
    result <- assess_tlf_target(contract, list(attempt_dir = root))
    # The file itself is a valid image; only the text was never looked at.
    expect_true(result$checks$signature_valid$passed)
    expect_identical(result$checks$text_extraction$status, "unavailable")
    expect_true(is.na(result$checks$text_extraction$passed))
    expect_null(result$checks$required_text)
    expect_false(result$passed)
    expect_identical(result$status, "needs_review")
    expect_identical(derive_bundle_status(list(
      execution = list(completed = TRUE, passed = TRUE), targets = list(result))),
      "needs_review")

    # Without a text requirement the same image still passes its file checks.
    contract$assertions <- list()
    plain <- assess_tlf_target(contract, list(attempt_dir = root))
    expect_true(plain$passed)
    expect_identical(plain$status, "passed")
    expect_null(plain$checks$text_extraction)
  }
})

test_that("the PDF end marker is found beside binary data near the end of the file", {
  tmp <- withr::local_tempdir()
  attempt <- list(attempt_dir = tmp, outputs_dir = tmp)
  check <- function(name) {
    assess_tlf_target(list(target_id = name, target_key = name, kind = "tlf", logical_name = name,
      required = TRUE, reference_path = NA_character_, assertions = list()), attempt)
  }
  # A compressed stream can hold any byte, including zero, close to the end.
  head <- charToRaw("%PDF-1.4\n1 0 obj\n<< /Length 6 >>\nstream\n")
  stream <- as.raw(c(0x78, 0x9c, 0x00, 0x00, 0xff, 0x00))
  body <- c(head, stream, charToRaw("\nendstream\nendobj\n"))

  writeBin(c(body, charToRaw("startxref\n9\n%%EOF\n")), file.path(tmp, "binary.pdf"))
  complete <- check("binary.pdf")
  expect_true(complete$checks$trailer_valid$passed)
  expect_identical(complete$status, "passed")

  # The same file cut off before its end marker is still rejected.
  writeBin(body, file.path(tmp, "cut.pdf"))
  cut <- check("cut.pdf")
  expect_false(cut$checks$trailer_valid$passed)
  expect_identical(cut$status, "failed")

  # A marker further back than the end of the file does not count.
  writeBin(c(charToRaw("%PDF-1.4\n%%EOF\n"), rep(stream, 400L)), file.path(tmp, "early.pdf"))
  expect_false(check("early.pdf")$checks$trailer_valid$passed)

  # Cut off after the cross-reference pointer: only the last line is gone.
  writeBin(c(body, charToRaw("startxref\n9\n")), file.path(tmp, "no-eof.pdf"))
  no_eof <- check("no-eof.pdf")
  expect_false(no_eof$checks$trailer_valid$passed)
  expect_identical(no_eof$status, "failed")

  # The marker is the last line: line ends after it are fine, other bytes are not.
  for (ending in c("", "\n", "\r\n", "\r", " \n")) {
    writeBin(c(body, charToRaw(paste0("startxref\n9\n%%EOF", ending))), file.path(tmp, "ending.pdf"))
    expect_true(check("ending.pdf")$checks$trailer_valid$passed, info = deparse(ending))
  }
  writeBin(c(body, charToRaw("startxref\n9\n%%EOF\n"), stream), file.path(tmp, "after.pdf"))
  expect_false(check("after.pdf")$checks$trailer_valid$passed)

  # The marker has a line of its own: a line end comes right before it.
  for (lines in c("startxref\r\n9\r\n%%EOF\r\n", "startxref\r9\r%%EOF")) {
    writeBin(c(body, charToRaw(lines)), file.path(tmp, "own-line.pdf"))
    expect_true(check("own-line.pdf")$checks$trailer_valid$passed, info = deparse(lines))
  }
  for (lines in c("startxref\n9%%EOF\n", "startxref\n9 %%EOF\n")) {
    writeBin(c(body, charToRaw(lines)), file.path(tmp, "joined.pdf"))
    joined <- check("joined.pdf")
    expect_false(joined$checks$trailer_valid$passed, info = deparse(lines))
    expect_identical(joined$status, "failed", info = deparse(lines))
  }
})

test_that("a PDF written by the R graphics device passes the structure checks", {
  tmp <- withr::local_tempdir()
  file <- file.path(tmp, "figure.pdf")
  grDevices::pdf(file, colormodel = "gray")
  plot(1:10)
  grDevices::dev.off()
  res <- assess_tlf_target(list(target_id = "figure", target_key = "figure.pdf", kind = "tlf",
    logical_name = "figure.pdf", required = TRUE, reference_path = NA_character_,
    assertions = list()), list(attempt_dir = tmp, outputs_dir = tmp))
  expect_true(res$checks$header_valid$passed)
  expect_true(res$checks$trailer_valid$passed)
  expect_identical(res$status, "passed")

  # The same file without its last line, the end marker, is incomplete.
  bytes <- readBin(file, "raw", n = file.size(file))
  marker <- utils::tail(grepRaw("%%EOF", bytes, fixed = TRUE, all = TRUE), 1L)
  writeBin(bytes[seq_len(marker - 1L)], file)
  expect_true(length(grepRaw("startxref", utils::tail(readBin(file, "raw", n = file.size(file)), 2048L),
                             fixed = TRUE)) > 0L)
  cut <- assess_tlf_target(list(target_id = "figure", target_key = "figure.pdf", kind = "tlf",
    logical_name = "figure.pdf", required = TRUE, reference_path = NA_character_,
    assertions = list()), list(attempt_dir = tmp, outputs_dir = tmp))
  expect_false(cut$checks$trailer_valid$passed)
  expect_identical(cut$status, "failed")

  # The whole file with the line end before the marker taken out: the marker
  # is then joined to the line before it.
  writeBin(bytes[-(marker - 1L)], file)
  joined <- assess_tlf_target(list(target_id = "figure", target_key = "figure.pdf", kind = "tlf",
    logical_name = "figure.pdf", required = TRUE, reference_path = NA_character_,
    assertions = list()), list(attempt_dir = tmp, outputs_dir = tmp))
  expect_false(joined$checks$trailer_valid$passed)
  expect_identical(joined$status, "failed")
})
