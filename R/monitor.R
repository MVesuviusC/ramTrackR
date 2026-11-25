#' @importFrom methods is new setClass setGeneric setMethod
#' @importFrom utils read.csv write.table write.csv
NULL

#' RamMonitor S4 Class
#'
#' An S4 class to manage the state of a RAM monitoring process.
#' @slot pid Numeric. The process ID being monitored, or `NA` when
#'   monitoring by process name.
#' @slot process_name Character. The process name being monitored, or `NA`
#'   when monitoring a single PID.
#' @slot process Environment. Holds the background process handle.
#' @slot data_path Character. Path to the CSV data file.
#' @slot bookmarks Environment. Stores named timestamps as bookmarks.
#' @export
RamMonitor <- setClass(
  "RamMonitor",
  slots = c(
    pid = "numeric",
    process_name = "character",
    process = "environment",
    data_path = "character",
    bookmarks = "environment"
  )
)

#' Internal Data Reader
#'
#' @param monitor A RamMonitor object
#' @return A data.frame of RAM data or an empty data.frame
#' @noRd
read_monitor_data <- function(monitor) {
  if (!is(monitor, "RamMonitor")) {
    stop("monitor must be a RamMonitor object")
  }

  if (!file.exists(monitor@data_path)) {
    return(
      data.frame(
        timestamp = numeric(0),
        memory_bytes = numeric(0)
      )
    )
  }

  # Safe read with a tryCatch to prevent collisions on Windows
  # (callr process writing while we are reading)
  ram_data <- tryCatch(
    {
      read.csv(monitor@data_path)
    },
    error = function(e) {
      Sys.sleep(0.1)
      read.csv(monitor@data_path)
    }
  )

  return(ram_data)
}


#' Find PIDs of a User's Processes by Name
#'
#' Only uses `ps::` and base functions so it can run in the callr background
#' process.
#'
#' @param process_name Process name to match exactly.
#' @param user Username whose processes are considered. Defaults to the user
#'   running the current R session.
#' @return Integer vector of matching PIDs (possibly empty).
#' @noRd
find_user_pids <- function(process_name, user = ps::ps_username()) {
  # Filter here rather than with ps::ps(user = ), which warns when the user
  # has no processes
  procs <- ps::ps()
  keep <- !is.na(procs$name) &
    procs$name == process_name &
    !is.na(procs$username) &
    procs$username == user
  procs$pid[keep]
}

#' Total Resident Memory of a Set of Processes
#'
#' Processes that have exited (or cannot be read) between being listed and
#' being measured are skipped. Only uses `ps::` and base functions so it can
#' run in the callr background process.
#'
#' @param pids Integer vector of PIDs.
#' @param if_none Value returned when none of the processes could be
#'   measured (or `pids` is empty).
#' @return Summed RSS in bytes, or `if_none`.
#' @noRd
total_rss <- function(pids, if_none = NA_real_) {
  # ps::ps_handle() requires integer PIDs
  rss <- vapply(
    as.integer(pids),
    function(p) {
      tryCatch(
        as.numeric(ps::ps_memory_info(ps::ps_handle(p))[["rss"]]),
        error = function(e) NA_real_
      )
    },
    numeric(1)
  )
  if (length(rss) == 0 || all(is.na(rss))) {
    return(if_none)
  }
  sum(rss, na.rm = TRUE)
}

#' Detach a Function From Its Enclosing Environment
#'
#' callr serializes function arguments to the background process. A function
#' whose environment is the package namespace would make the child load the
#' installed copy of the package, so reset it to the global environment.
#'
#' @param f A function.
#' @return `f` with its environment set to `globalenv()`.
#' @noRd
detach_env <- function(f) {
  environment(f) <- globalenv()
  f
}

#' Internal Background Monitor Function
#'
#' When `process_name` is given, the set of matching processes owned by the
#' current user is refreshed on every poll and their RSS is summed, so
#' processes started after monitoring began are included. If none are running
#' 0 bytes is recorded and polling continues until the monitor is stopped, so
#' intermittently running programs are tracked. When monitoring a single
#' `pid`, polling ends once that process exits, since a PID cannot come back.
#' Polling always ends if the `parent_pid` session exits.
#'
#' @param pid Target Process ID (ignored when `process_name` is given)
#' @param process_name Optional process name to monitor
#' @param interval Polling interval
#' @param data_path Output file path
#' @param parent_pid Optional PID of the R session that started the monitor;
#'   polling stops if it exits so an orphaned monitor does not run forever
#' @param find_pids Function mapping a process name to PIDs
#' @param measure_rss Function mapping PIDs to total RSS in bytes, with an
#'   `if_none` argument giving the value returned when none are running
#' @noRd
monitor_bg_routine <- function(
  pid,
  process_name = NULL,
  interval,
  data_path,
  parent_pid = NULL,
  find_pids = find_user_pids,
  measure_rss = total_rss
) {
  write.csv(
    data.frame(
      timestamp = numeric(0),
      memory_bytes = numeric(0)
    ),
    file = data_path,
    row.names = FALSE
  )
  parent <- NULL
  running <- TRUE
  if (!is.null(parent_pid)) {
    # A handle (not a bare PID) guards against the PID being reused
    parent <- tryCatch(
      ps::ps_handle(as.integer(parent_pid)),
      error = function(e) NULL
    )
    running <- !is.null(parent)
  }
  while (running) {
    tryCatch(
      {
        # A single PID that is gone gives NA and ends polling; in name mode
        # "nothing running" is recorded as 0 and polling continues
        if (is.null(process_name)) {
          mem <- measure_rss(pid)
        } else {
          pids <- find_pids(process_name)
          mem <- measure_rss(pids, if_none = 0)
        }
        parent_alive <- is.null(parent) || ps::ps_is_running(parent)
        running <- parent_alive && !is.na(mem)
        if (running) {
          mem_row <- data.frame(
            timestamp = as.numeric(Sys.time()),
            memory_bytes = mem
          )
          write.table(
            mem_row,
            file = data_path,
            append = TRUE,
            sep = ",",
            col.names = FALSE,
            row.names = FALSE
          )
        }
      },
      error = function(e) {
        log_path <- sub("\\.csv$", ".log", data_path)
        cat(
          as.character(Sys.time()),
          ": ",
          e$message,
          "\n",
          file = log_path,
          append = TRUE
        )
        running <<- FALSE
      }
    )
    if (running) Sys.sleep(interval)
  }
}

#' Start Monitoring RAM
#'
#' @param pid Process ID to monitor. Defaults to current R session. Monitoring
#'   of a single PID ends automatically when that process exits.
#' @param process_name Optional process name. If provided, pid is ignored and
#'   the RAM usage of all processes with this name owned by the current user
#'   is summed. The set of matching processes is refreshed on every poll.
#'   When none are running 0 bytes is recorded, and monitoring continues until
#'   [stop_monitoring()] is called, so programs that run intermittently or
#'   have not started yet are still tracked. A warning is given if no
#'   matching process is running at the start.
#' @param interval Polling interval in seconds. Default is 1.
#' @param data_dir Directory to store the memory log. Default is tempdir().
#'
#' @return A RamMonitor S4 object.
#' @export
#' @importFrom callr r_bg
start_monitoring <- function(
  pid = NULL,
  process_name = NULL,
  interval = 1,
  data_dir = tempdir()
) {
  if (!is.null(process_name)) {
    if (!is.character(process_name) || length(process_name) != 1) {
      stop("process_name must be a single character string.")
    }
    user <- ps::ps_username()
    if (length(find_user_pids(process_name, user = user)) == 0) {
      warning(
        "No processes named '", process_name, "' owned by user '", user,
        "' are running yet; recording 0 bytes until one starts."
      )
    }
    pid <- NA_real_
    target_label <- gsub("[^A-Za-z0-9._-]", "_", process_name)
  } else {
    if (is.null(pid)) {
      pid <- Sys.getpid()
    }
    # ps::ps_handle() requires an integer, but users often pass e.g. 1234
    pid <- as.integer(pid)
    if (!ps::ps_is_running(ps::ps_handle(pid))) {
      stop("Target PID is not running.")
    }
    target_label <- pid
  }

  ram_file_name <- paste0(
    "ram_monitor_",
    as.integer(Sys.time()),
    "_",
    target_label,
    ".csv"
  )
  data_path <- file.path(
    data_dir,
    ram_file_name
  )
  data_path <- normalizePath(
    data_path,
    winslash = "/",
    mustWork = FALSE
  )

  px <- callr::r_bg(
    func = monitor_bg_routine,
    args = list(
      pid = pid,
      process_name = process_name,
      interval = interval,
      data_path = data_path,
      parent_pid = Sys.getpid(),
      find_pids = detach_env(find_user_pids),
      measure_rss = detach_env(total_rss)
    )
  )

  env_px <- new.env(parent = emptyenv())
  env_px$px <- px
  env_px$data_path <- data_path

  # Add a finalizer to kill the background process if the object is garbage
  # collected
  reg.finalizer(
    env_px,
    function(e) {
      if (e$px$is_alive()) {
        e$px$kill()
      }
    },
    onexit = TRUE
  )

  bookmarks_env <- new.env(parent = emptyenv())

  monitor <- RamMonitor(
    pid = as.numeric(pid),
    process_name = if (is.null(process_name)) NA_character_ else process_name,
    process = env_px,
    data_path = data_path,
    bookmarks = bookmarks_env
  )

  return(monitor)
}

#' Stop Monitoring (Generic)
#'
#' @param monitor A RamMonitor object
#' @param cleanup Logical. If TRUE, deletes the temporary data file.
#'   Default is FALSE.
#' @export
setGeneric("stop_monitoring", function(monitor, cleanup = FALSE) {
  standardGeneric("stop_monitoring")
})

#' @rdname stop_monitoring
#' @export
setMethod("stop_monitoring", "RamMonitor", function(monitor, cleanup = FALSE) {
  if (monitor@process$px$is_alive()) {
    monitor@process$px$kill()
  }

  if (cleanup && file.exists(monitor@data_path)) {
    unlink(monitor@data_path)
  }
})

#' Bookmark Time (Generic)
#'
#' @param monitor A RamMonitor object
#' @param label A string label
#' @export
setGeneric("bookmark_time", function(monitor, label) {
  standardGeneric("bookmark_time")
})

#' @rdname bookmark_time
#' @export
setMethod(
  "bookmark_time",
  signature(monitor = "RamMonitor", label = "character"),
  function(monitor, label) {
    ts <- as.numeric(Sys.time())
    monitor@bookmarks[[label]] <- ts
    invisible(ts)
  }
)

#' Get Current RAM Usage (Generic)
#' @param monitor A RamMonitor object
#' @return Numeric. Current RAM usage in GB.
#' @export
setGeneric("get_current_ram_usage", function(monitor) {
  standardGeneric("get_current_ram_usage")
})

#' @rdname get_current_ram_usage
#' @export
setMethod("get_current_ram_usage", "RamMonitor", function(monitor) {
  ram_data <- read_monitor_data(monitor)
  if (nrow(ram_data) == 0) {
    return(NA_real_)
  }
  return(ram_data$memory_bytes[nrow(ram_data)] / 1024^3)
})

#' Get Maximum RAM Usage (Generic)
#' @param monitor A RamMonitor object
#' @return Numeric. Maximum RAM usage in GB.
#' @export
setGeneric("get_max_ram_usage", function(monitor) {
  standardGeneric("get_max_ram_usage")
})

#' @rdname get_max_ram_usage
#' @export
setMethod("get_max_ram_usage", "RamMonitor", function(monitor) {
  ram_data <- read_monitor_data(monitor)
  if (nrow(ram_data) == 0) {
    return(NA_real_)
  }
  return(
    max(
      ram_data$memory_bytes,
      na.rm = TRUE
    ) /
      1024^3
  )
})

#' Get Detailed RAM Data (Generic)
#'
#' Retrieves the memory usage data as a tibble, including a column
#' indicating the "stage" of execution based on bookmarked timepoints.
#'
#' @param monitor A RamMonitor object
#' @return A tibble with columns `timestamp`, `memory_bytes`, `time`, `stage`
#' @export
#' @importFrom dplyr arrange mutate left_join select
#' @importFrom tibble as_tibble
setGeneric("get_ram_data", function(monitor) standardGeneric("get_ram_data"))

#' @rdname get_ram_data
#' @export
setMethod("get_ram_data", "RamMonitor", function(monitor) {
  ram_data <- read_monitor_data(monitor)

  if (nrow(ram_data) == 0) {
    return(
      tibble::tibble(
        timestamp = numeric(0),
        memory_bytes = numeric(0),
        time = as.POSIXct(character(0)),
        stage = character(0)
      )
    )
  }

  ram_tbl <- tibble::as_tibble(ram_data)
  ram_tbl$time <- as.POSIXct(
    ram_tbl$timestamp,
    origin = "1970-01-01"
  )

  bookmarks_list <- as.list(monitor@bookmarks)
  if (length(bookmarks_list) == 0) {
    ram_tbl$stage <- "Initialization"
    return(ram_tbl)
  }

  bookmarks_data <- data.frame(
    stage = names(bookmarks_list),
    timestamp = unlist(bookmarks_list),
    stringsAsFactors = FALSE
  )

  bookmarks_data <- bookmarks_data[order(bookmarks_data$timestamp), ]

  # Assign stages based on timestamp intervals
  ram_tbl$stage <- "Initialization"
  for (i in seq_len(nrow(bookmarks_data))) {
    bm_time <- bookmarks_data$timestamp[i]
    bm_label <- bookmarks_data$stage[i]
    ram_tbl$stage[ram_tbl$timestamp >= bm_time] <- bm_label
  }

  return(ram_tbl)
})

# Global variable declarations for R CMD check
if (getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    "timestamp",
    "memory_mb",
    "time",
    "memory_bytes",
    "stage",
    "label"
  ))
}
