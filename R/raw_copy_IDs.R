#' Copy RAW files from current repository into a destination
#'
#' @param ID_list list of ID2
#' @param dest_path destination path for files
#'
#'
#' @export
raw_copy_IDs <- function(ID_list, dest_path) {

  if (!dir.exists(dest_path)) { invisible(FALSE) }
  for(ID in ID_list) {
    f <- raw_file_by_id(ID)
    if (file.exists(f)) {
      file.copy(from = f,
                to = file.path(dest_path, basename(f)))
    }
  }

  invisible(TRUE)
}
