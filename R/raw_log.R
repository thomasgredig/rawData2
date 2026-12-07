#' Returns log file for all recently loaded files
#' @export
raw_log_read <- function() {
  p_root <- find_raw_root()
  request_log <- file.path(p_root, RAWDATA_FOLDER, FILE_LOG)
  if (file.exists(request_log)) {
    log_lines <- readLines(request_log)
  } else {
    df_empty <- data.frame(
      ID = logical(),
      ID2 = character(),
      timestamp = character(),
      user = character()
    )
    return(df_empty)
  }

  log_df <- read.delim(
    text = paste(log_lines, collapse = "\n"),
    sep = "\t",
    header = TRUE,
    strip.white = TRUE,
    stringsAsFactors = FALSE
  )
  log_df$ID[log_df$ID == ""] <- NA

  log_df
}



#' Clears the entire log
#' @export
raw_log_clear <- function(clear = FALSE) {
  if (clear) {
    p_root <- find_raw_root()
    request_log <- file.path(p_root, RAWDATA_FOLDER, FILE_LOG)
    if (file.exists(request_log) ) {
      file.remove(log_file)
    } else {
      invisible(FALSE)
    }
  } else {
    message("To clear the RAW log file, use `clear=TRUE` option.")
    invisible(FALSE)
  }

  invisible(TRUE)
}

