#' Export RAW ID and information for Manifest.CSV
#' @export
raw_export2manifest <- function(RAW_IDs) {
  rows <- vector("list", length(RAW_IDs))

  for (i in seq_along(RAW_IDs)) {
    RAW_ID <- RAW_IDs[i]
    filename <- basename(raw_file_by_id(RAW_ID))


    values <- list(
      instrument = raw_instrument(filename),
      sample = raw_sample(filename),
      acquired = raw_acquired(filename),
      operator = raw_user(filename),
      n_records = raw_len(RAW_ID)
      #sha256 = raw_info(RAW_ID)$sha256
    )

    bad <- names(values)[lengths(values) != 1]
    if (length(bad)) {
      stop(
        "ID ", RAW_ID, " has missing or non-scalar value(s): ",
        paste(bad, collapse = ", "),
        "\nFilename: ", filename
      )
    }

    rows[[i]] <- data.frame(
      raw_id = RAW_ID,
      type = "raw data",
      file_name =  filename,
      instrument = values$instrument,
      sample = values$sample,
      acquired = values$acquired,
      operator = values$operator,
      n_records = values$n_records,
      #sha256 = values$sha256,
      notes = "",
      stringsAsFactors = FALSE
    )
  }

  df <- do.call(rbind, rows)

  df
}

filename_parts <- function(filename) {
  parts <- strsplit(basename(filename), "_", fixed = TRUE)
  parts[[1]]
}

raw_user <- function(filename) {
  filename_parts(filename)[3]
}

raw_instrument <- function(filename) {
  filename_parts(filename)[4]
}

raw_sample <- function(filename) {
  filename_parts(filename)[5]
}

raw_acquired <- function(filename) {
  parts <- filename_parts(filename)
  as.Date(regmatches(parts[1], regexpr("[0-9]+", parts[1])), format = "%Y%m%d")
}

raw_len <- function(ID) {
  n = 1
  n
}
