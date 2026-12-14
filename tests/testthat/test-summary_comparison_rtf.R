
base   <- "test_outputs/rtf"
config <- Config$new(FALSE)

################################################################################
# Generic file existence checks
################################################################################

test_that(paste(
  "Returns 'File(s) not available; unable to compare.'",
  "if one file does not exist"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "nonexisting.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "File(s) not available; unable to compare.")
})

################################################################################
# WITHOUT omits
################################################################################

test_that(paste(
  "Returns 'No differences.' for identical files"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "for files with additional line in the content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "for files with additional line in the content"
), {
  file1 <- testthat::test_path(base, "addition_one_row_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with additional line in the footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with additional line in the footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).'",
  "for files with a single different row in content"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "File content has changes in 1 place(s).")
})

test_that(paste(
  "Returns 'No differences.'",
  "for files with a single different row in footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'File content has changes in 2 place(s).'",
  "for files with two different rows in content"
), {
  file1 <- testthat::test_path(base, "changes_two_rows_content.rtf")
  file2 <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "File content has changes in 2 place(s).")
})

test_that(paste(
  "Return 'No differences.'",
  "for files with two different rows in footer"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_two_rows_footer.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, "No differences.")
})

################################################################################
# WITH omits
################################################################################

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' parameter that is not present in either file"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "Nothing")

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Return 'No differences.'",
  "with 'omit' catching the one row cells in changed rows in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' catching the row name cell in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_one_row_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'No differences.'",
  "with 'omit' catching the two row cells in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "unknown")

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'Different number of lines in compared content.'",
  "with 'omit' catching one of the row cells in additional row in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "addition_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "unknown1")

  expect_equal(result, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).'",
  "with 'omit' catching one of the row cells in changed rows in content"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_two_rows_content.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config, omit = "setosa")

  expect_equal(result, "File content has changes in 1 place(s).")
})

################################################################################
# CONTENT comparison with images
################################################################################

test_that(paste(
  "Returns 'No differences. No differences in embedded images.'",
  "for identical files"
), {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  if (requireNamespace("magick", quietly = TRUE)) {
    expect_equal(result, "No differences. No differences in embedded images.")
  } else {
    expect_equal(result, "No differences.")
  }
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s). 1/1 embedded images",
  "have differences.' for files with a single different row in content",
  "and differences in the single embedded image"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  if (requireNamespace("magick", quietly = TRUE)) {
    expect_equal(result, paste(
      "File content has changes in 1 place(s).",
      "1/1 embedded images have differences."
    ))
  } else {
    expect_equal(result, "File content has changes in 1 place(s).")
  }
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s)' for files with",
  "with a single different row in content and differences in the single",
  "embedded image (images disabled)"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.images", "no")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, "File content has changes in 1 place(s).")
})

################################################################################
# CONTENT comparison with images - magick library not available
################################################################################

test_that(paste(
  "Returns 'File content has changes in 1 place(s)' for files with",
  "with a single different row in content and differences in the single",
  "embedded image (images disabled)"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.images", "no")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, "File content has changes in 1 place(s).")
})

test_that(paste(
  "Returns 'File content has changes in 1 place(s).' for files with a single",
  "different row in content and embedded image differences with magick",
  "library not available"
), {
  file1 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")
  file2 <- testthat::test_path(base, "base_with_image.rtf")

  # mock the magick available method to return false to replicate situation
  # that magick library is not installed.
  local_mocked_bindings(
    check_magick_available = function() FALSE
  )

  config_local <- Config$new(FALSE)

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, paste(
    "File content has changes in 1 place(s)."
  ))
})

################################################################################
# Corrupted RTF files
################################################################################

test_that(paste(
  "Returns 'File content has changes in 5 place(s).' for corrupted",
  "RTF files"
), {
  file1 <- testthat::test_path(base, "changes_five_rows_content_corrupted.rtf")
  file2 <- testthat::test_path(base, "base_corrupted.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, paste(
    "File content has changes in 5 place(s)."
  ))
})

################################################################################
# Header and footer comparison (rtf.header_footer option)
################################################################################

test_that(paste(
  "Returns differences for files with a different row in footer",
  "when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, "Different number of lines in compared content.")
})

test_that(paste(
  "Returns 'No differences.' for footer changes that match the omit",
  "pattern when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_footer.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(
    config = config_local,
    omit   = "generated"
  )

  expect_equal(result, "No differences.")
})

test_that(paste(
  "Returns 'No differences.' for identical files",
  "when header and footer comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  config_local <- Config$new(FALSE)
  config_local$set("rtf.header_footer", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, "No differences.")
})

test_that("Header and footer text is extracted from the raw RTF", {
  file <- testthat::test_path(base, "base.rtf")

  comparator <- create_comparator(file, file)
  result     <- comparator$vrf_header_footer(file)

  expect_equal(result$header, "Page  of")
  expect_equal(result$footer, c(
    "Test RTF file generated 2024-02-06",
    "For verifyr2 testing purposes"
  ))
})

################################################################################
# Error handling
################################################################################

test_that(paste(
  "Returns 'Error reading file contents: ...' when the comparison fails"
), {
  file1 <- testthat::test_path(base, "base.rtf")
  file2 <- testthat::test_path(base, "copy.rtf")

  FailingComparator <- R6::R6Class(
    "FailingComparator",
    inherit = RtfFileComparator,
    public = list(
      vrf_summary_inner = function(config, omit) {
        stop("test failure")
      },
      vrf_details_inner = function(config, omit) {
        stop("test failure")
      }
    )
  )

  comparator <- FailingComparator$new(file1, file2)

  expect_equal(
    comparator$vrf_summary(config = config),
    "Error reading file contents: test failure"
  )

  details <- comparator$vrf_details(config = config)
  expect_equal(details[[1]]$type, "text")
  expect_equal(
    details[[1]]$contents,
    "Error reading file contents: test failure"
  )
})

################################################################################
# Embedded image text comparison (generic.images_text option)
################################################################################

test_that(paste(
  "Returns image text differences for changed embedded images",
  "when image text comparison is enabled"
), {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")

  first_image <- NULL

  # mock OCR so that the test does not depend on tesseract being installed
  local_mocked_bindings(
    check_tesseract_available = function() TRUE,
    image_text_lines = function(raw) {
      if (is.null(first_image)) first_image <<- raw
      if (identical(raw, first_image)) "Median 12.3" else "Median 12.9"
    }
  )

  config_local <- Config$new(FALSE)
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences.",
    "1/1 embedded images have text differences."
  ))

  details <- comparator$vrf_details(config = config_local)
  image   <- as.character(details[[length(details)]]$contents)

  expect_true(grepl("Image text differences:", image, fixed = TRUE))
})

test_that(paste(
  "Does not compare image text when image text comparison is disabled"
), {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences."
  ))
})

test_that("Image text comparison is not done without tesseract", {
  file1 <- testthat::test_path(base, "base_with_image.rtf")
  file2 <- testthat::test_path(base, "changes_one_row_content_one_image.rtf")

  local_mocked_bindings(
    check_tesseract_available = function() FALSE
  )

  config_local <- Config$new(FALSE)
  expect_equal(config_local$get("generic.images_text"), "no")
  schema_item <- config_local$get_schema_item("generic.images_text")
  expect_equal(schema_item$options, "no")

  # even if set explicitly, OCR is skipped when tesseract is not available
  config_local$set("generic.images_text", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, paste(
    "File content has changes in 1 place(s).",
    "1/1 embedded images have differences."
  ))
})

test_that("OCR text lines are cleaned from symbols and misread numbers", {
  lines <- c(
    "—— T-DXd (median 26.1)",
    "HR 0.72 (95% Cl 0.58, 0.89)",
    "Log-rank p = 0.0O21",
    "T T T T T T T",
    "5 10 15 20 25 30 35",
    "Difference −1.5 (−2.0, l.2)",
    "p ≤ 0.001",
    "",
    "n = 1O4",
    "Overall survival"
  )

  expect_equal(clean_ocr_lines(lines), c(
    "T-DXd (median 26.1)",
    "HR 0.72 (95% Cl 0.58, 0.89)",
    "Log-rank p = 0.0021",
    "5 10 15 20 25 30 35",
    "Difference -1.5 (-2.0, 1.2)",
    "p <= 0.001",
    "n = 104",
    "Overall survival"
  ))
})

################################################################################
# Swapped colour check for embedded images (generic.images_colour option)
################################################################################

# Create a png (raw) with two coloured horizontal bands on white background.
colour_bands_png <- function(top, bottom) {
  pixels <- array(1, dim = c(40, 60, 3))

  for (channel in 1:3) {
    pixels[5:10, 5:55, channel]  <- grDevices::col2rgb(top)[channel] / 255
    pixels[25:30, 5:55, channel] <- grDevices::col2rgb(bottom)[channel] / 255
  }

  magick::image_write(magick::image_read(pixels), format = "png")
}

# Write an RTF file with the given png embedded as hex data.
colour_bands_rtf <- function(png) {
  file <- tempfile(fileext = ".rtf")

  writeLines(c(
    "{\\rtf1\\ansi",
    "\\pard Figure 1\\par",
    paste0(
      "{\\pict\\pngblip\\picw60\\pich40 ",
      paste(as.character(png), collapse = ""),
      "}"
    ),
    "}"
  ), file)

  file
}

test_that("Detects swapped colours between two images", {
  testthat::skip_if_not_installed("magick")

  image1 <- colour_bands_png("#1f4e9e", "#c0392b")
  image2 <- colour_bands_png("#c0392b", "#1f4e9e")

  swap <- detect_colour_swap(image_colour_changes(image1, image2))

  expect_equal(colour_swap_label(swap), "blue and red")
})

test_that("Does not report a swap when only one colour changes", {
  testthat::skip_if_not_installed("magick")

  image1 <- colour_bands_png("#1f4e9e", "#c0392b")
  image2 <- colour_bands_png("#1f4e9e", "#2e8b57")

  expect_null(detect_colour_swap(image_colour_changes(image1, image2)))
})

test_that("Does not report a swap for identical colours", {
  testthat::skip_if_not_installed("magick")

  image1 <- colour_bands_png("#1f4e9e", "#c0392b")

  expect_null(image_colour_changes(image1, image1))
  expect_null(detect_colour_swap(NULL))
})

test_that("Gives basic colour names", {
  colours <- c("#C04020", "#2040A0", "#20A040", "#808080")

  expect_equal(
    vapply(colours, colour_name, character(1), USE.NAMES = FALSE),
    c("red", "blue", "green", "grey")
  )
  expect_equal(
    colour_swap_label(c("#2040A0", "#3050B0")),
    "#2040A0 and #3050B0"
  )
})

test_that(paste(
  "Returns swapped colours in summary for embedded images",
  "when swapped colour check is enabled"
), {
  testthat::skip_if_not_installed("magick")

  file1 <- colour_bands_rtf(colour_bands_png("#1f4e9e", "#c0392b"))
  file2 <- colour_bands_rtf(colour_bands_png("#c0392b", "#1f4e9e"))
  on.exit(unlink(c(file1, file2)))

  config_local <- Config$new(FALSE)
  config_local$set("generic.images_colour", "yes")

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config_local)

  expect_equal(result, paste(
    "No differences.",
    "1/1 embedded images have differences.",
    "Image 1: colours appear swapped (blue and red)."
  ))

  details <- comparator$vrf_details(config = config_local)
  image   <- as.character(details[[length(details)]]$contents)

  expect_true(grepl("Image colours appear swapped", image, fixed = TRUE))
})

test_that("Does not check for swapped colours when the option is disabled", {
  testthat::skip_if_not_installed("magick")

  file1 <- colour_bands_rtf(colour_bands_png("#1f4e9e", "#c0392b"))
  file2 <- colour_bands_rtf(colour_bands_png("#c0392b", "#1f4e9e"))
  on.exit(unlink(c(file1, file2)))

  comparator <- create_comparator(file1, file2)
  result     <- comparator$vrf_summary(config = config)

  expect_equal(result, paste(
    "No differences.",
    "1/1 embedded images have differences."
  ))
})

test_that("Swapped colour check option is locked to 'no' without magick", {
  local_mocked_bindings(
    check_magick_available = function() FALSE
  )

  config_local <- Config$new(FALSE)
  schema_item  <- config_local$get_schema_item("generic.images_colour")

  expect_equal(config_local$get("generic.images_colour"), "no")
  expect_equal(schema_item$options, "no")
})
