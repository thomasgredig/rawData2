#' Retrieve a RAW filename by ID
#' @description
#' Use `options(rawdata2.log = TRUE)` to globally turn on loggin
#'
#' @param ID A numeric catalogue ID or a base64-style `ID2` value.
#' @param pkg package name
#' @param log Logical; if `TRUE`, append the request to the RAW audit log.
#' @return The normalized path to the matching file, or `NA_character_` when
#'   the file cannot be found.
#' @details Each request is appended to `RAW_log.txt` in the
#'  RAWDATA_FOLDER directory with its `ID`, `ID2`, timestamp, and system user.
#' @export
raw_file_by_id <- function(ID, pkg=NULL, log=NULL) {
  if (is.null(log)) {
    log <- getOption("rawdata2.log", FALSE)
    # can be turned on globally
    # options(rawdata2.log = TRUE)   # on
    # options(rawdata2.log = FALSE)  # off
  }

  match_index <- raw_idxByID(ID, pkg)
  if (!is.null(pkg)) {
    p <- file.path(tools::R_user_dir(pkg,which="data"), RAWDATA_FOLDER)
  } else {
    p = dirname(raw_paths_file())
  }
  raw_files <- raw_files_read(p)
  if (log) raw_file_by_id_append_log(ID, match_index, raw_files)

  filename <- raw_files$file[match_index]
  db_size <- raw_files$filesize[match_index]
  db_sha256 <- raw_files$sha256[match_index]

  if (file.exists(filename)) {
    f <- normalizePath(filename, winslash = "/", mustWork = FALSE)
    return(f)
  }

  raw_paths <- raw_paths_read(p)

  if (nrow(raw_paths) == 0L || !"path" %in% names(raw_paths)) {
    warning("No RAW search paths are registered.")
    return(NA_character_)
  }

  # Restrict the search to paths marked searchable, if that column exists.
  if ("searchable" %in% names(raw_paths)) {
    raw_paths <- raw_paths[
      !is.na(raw_paths$searchable) & raw_paths$searchable,
      ,
      drop = FALSE
    ]
  }

  # Only search directories that currently exist.
  raw_paths <- raw_paths[
    !is.na(raw_paths$path) & dir.exists(raw_paths$path),
    ,
    drop = FALSE
  ]

  if (nrow(raw_paths) == 0L) {
    warning("None of the registered RAW paths exist.")
    return(NA_character_)
  }

  candidate_paths <- file.path(raw_paths$path, filename)
  found <- file.exists(candidate_paths)

  if (!any(found)) {
    # check if it was moved to another folder
    for(p in raw_paths$path) {
      candidate_paths <- c()
      if (dir.exists(p)) {
        dir(p,pattern=basename(filename),
            fixed=TRUE, recursive = TRUE, full.names = TRUE) -> file_list
        candidate_paths = c(candidate_paths, file_list)
      }
    }
    if (length(candidate_paths)==0L) {
      warning("File not found in any registered RAW path: ", filename,"\n",
              "Consider adding paths with raw_path_append() and/or run raw_update() again.")
      return(NA_character_)
    } else {
      found <- file.exists(candidate_paths)
    }

  }

  matches <- candidate_paths[found]
  path_match = 1L # default
  if (length(matches) > 1L) {
    # need to check sha256 as two files could have the same name, same size, but different sha256
    actual_size = file.size(candidate_paths[found])
    which(actual_size == db_size) -> path_match
    if (length(path_match) > 1L) {
      # still found multiple files with same name and size, need to read file and check sha256
      actual_sha256 <- vapply(
        candidate_paths,
        digest::digest,
        character(1),
        algo = "sha256",
        file = TRUE
      )
      idx <- which(actual_sha256 == db_sha256)
      path_match <- path_match[idx]
    }
  }

  # if (length(matches[path_match])>1L) {
  #   warning("Duplicate files found for ID: ", ID)
  # }

  # case that file is found, but then file size does not match up.
  if (length(path_match) == 0L) {
    return(NA_character_)
  }

  normalizePath(matches[path_match][1], winslash = "/", mustWork = FALSE)
}


#' Append a raw_file_by_id request to the audit log
#' @param ID The requested numeric or base64-style catalogue identifier.
#' @param match_index The matched row index in `raw_files`.
#' @param raw_files The RAW file catalogue used to resolve the request.
#' @noRd
raw_file_by_id_append_log <- function(ID, match_index, raw_files) {
  requested_id <- NA_character_
  requested_id2 <- NA_character_

  if (!is.na(match_index)) {
    requested_id <- as.character(raw_files$ID[match_index])
    requested_id2 <- as.character(raw_files$ID2[match_index])
  } else if (is.numeric(ID) ||
             (is.character(ID) && grepl("^[0-9]+$", ID))) {
    requested_id <- as.character(ID)
  } else {
    requested_id2 <- as.character(ID)
  }

  log_file <- file.path(dirname(raw_paths_file()), FILE_LOG)
  if (!file.exists(log_file)) {
    cat("ID\tID2\ttimestamp\tuser\n", file = log_file)
  }

  cat(
    paste(
      ifelse(is.na(requested_id), "", requested_id),
      ifelse(is.na(requested_id2), "", requested_id2),
      format(Sys.time(), format = "%Y-%m-%dT%H:%M:%OS3%z"),
      ifelse(is.na(Sys.info()[["user"]]), "", Sys.info()[["user"]]),
      sep = "\t"
    ),
    "\n",
    file = log_file,
    append = TRUE
  )

  invisible(log_file)
}
