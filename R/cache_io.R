# Writes to the shared download cache go to a file of this process's own,
# then move into place in one step. Two builds running at once (two people on
# the hosted app) can then never read or overwrite each other's half-written
# files; at worst both download the same file.

cache_tmp_path <- function(dest) paste0(dest, ".part", Sys.getpid())

cache_commit <- function(tmp, dest) {
  if (!file.rename(tmp, dest)) {
    if (file.exists(tmp)) file.remove(tmp)
    stop("Could not save ", dest)
  }
  invisible(dest)
}

cache_write_lines <- function(text, dest) {
  tmp <- cache_tmp_path(dest)
  writeLines(text, tmp)
  cache_commit(tmp, dest)
}

cache_save_rds <- function(object, dest) {
  tmp <- cache_tmp_path(dest)
  saveRDS(object, tmp)
  cache_commit(tmp, dest)
}
