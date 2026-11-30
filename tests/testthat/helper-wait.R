# The monitor runs in a separate R session started by callr, so how long it
# takes to start and write its first sample depends on the machine (about
# 0.5 s on a fast node, several seconds on CI runners). Tests poll for the
# state they need instead of sleeping for a fixed time.

#' Poll until a condition holds or a timeout passes
#'
#' @param condition Zero-argument function returning TRUE when done.
#' @param timeout Maximum seconds to wait.
#' @param poll Seconds between checks.
#' @return TRUE if the condition was met, FALSE on timeout.
wait_until <- function(condition, timeout = 30, poll = 0.1) {
  deadline <- Sys.time() + timeout
  repeat {
    if (isTRUE(condition())) {
      return(TRUE)
    }
    if (Sys.time() > deadline) {
      return(FALSE)
    }
    Sys.sleep(poll)
  }
}

#' Wait until a monitor has recorded at least `n` samples
#'
#' @param monitor A RamMonitor object.
#' @param n Minimum number of rows.
#' @param timeout Maximum seconds to wait.
#' @return TRUE if enough rows were recorded, FALSE on timeout.
wait_for_rows <- function(monitor, n = 1, timeout = 30) {
  wait_until(
    function() nrow(read_monitor_data(monitor)) >= n,
    timeout = timeout
  )
}

#' Wait until a monitor's background process has exited
#'
#' @param monitor A RamMonitor object.
#' @param timeout Maximum seconds to wait.
#' @return TRUE if the process exited, FALSE on timeout.
wait_for_exit <- function(monitor, timeout = 10) {
  wait_until(function() !monitor@process$px$is_alive(), timeout = timeout)
}
