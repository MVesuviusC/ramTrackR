#' Start processes with a unique name for process-name monitoring tests
#'
#' Copies `sleep` under a random name (<= 15 chars, the Linux comm limit) so
#' no unrelated processes match, then starts `n` of them.
#'
#' Multicall coreutils builds (uutils on Ubuntu >= 26.04, busybox) pick the
#' tool from the name they are run as, so a renamed copy of `sleep` exits
#' straight away. In that case a shell script is used instead: on Linux a
#' script's process name is the script's file name.
#'
#' @param n Number of processes to start.
#' @param seconds How long each process runs if not killed.
#' @param use_script `NA` to choose automatically, or TRUE/FALSE to force the
#'   shell script or the `sleep` copy.
#' @return A list with the process `name` and a `kill()` function that stops
#'   all of them and removes the temporary files.
start_named_processes <- function(n = 2, seconds = 120, use_script = NA) {
  sleep_bin <- Sys.which("sleep")
  testthat::skip_if(!nzchar(sleep_bin), "sleep binary not available")

  name <- paste0(
    "rtk",
    paste(sample(c(letters, 0:9), 8, replace = TRUE), collapse = "")
  )
  bin_dir <- tempfile("rtk_bin")
  dir.create(bin_dir)
  bin <- file.path(bin_dir, name)

  if (is.na(use_script)) {
    file.copy(sleep_bin, bin)
    Sys.chmod(bin, "755")
    status <- suppressWarnings(
      system2(bin, "0", stdout = FALSE, stderr = FALSE)
    )
    use_script <- !identical(as.integer(status), 0L)
  }

  if (use_script) {
    unlink(bin)
    writeLines(
      c(
        "#!/bin/sh",
        "i=0",
        paste0("while [ \"$i\" -lt ", seconds, " ]; do"),
        "  sleep 1",
        "  i=$((i + 1))",
        "done"
      ),
      bin
    )
    Sys.chmod(bin, "755")
    args <- character(0)
  } else {
    if (!file.exists(bin)) {
      file.copy(sleep_bin, bin)
      Sys.chmod(bin, "755")
    }
    args <- as.character(seconds)
  }

  for (i in seq_len(n)) {
    system2(bin, args, wait = FALSE)
  }

  kill <- function() {
    for (p in find_user_pids(name)) {
      try(ps::ps_kill(ps::ps_handle(p)), silent = TRUE)
    }
    unlink(bin_dir, recursive = TRUE)
  }

  list(name = name, kill = kill)
}
