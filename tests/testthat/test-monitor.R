test_that("RamMonitor core functionality works", {
  # Start monitor on current process
  monitor <- start_monitoring(interval = 0.5)
  expect_s4_class(monitor, "RamMonitor")
  
  # Wait for a poll
  expect_true(wait_for_rows(monitor))

  # Bookmark
  bookmark_time(monitor, "test_alloc")
  expect_true("test_alloc" %in% names(monitor@bookmarks))

  # Check memory info after a couple more polls
  expect_true(wait_for_rows(monitor, n = nrow(get_ram_data(monitor)) + 2))
  cur_ram <- get_current_ram_usage(monitor)
  expect_true(is.numeric(cur_ram))
  
  max_ram <- get_max_ram_usage(monitor)
  expect_true(is.numeric(max_ram))
  expect_true(max_ram >= cur_ram)
  
  # Plot
  p <- plot_ram_usage(monitor)
  expect_s3_class(p, "ggplot")
  
  # Stop monitoring
  stop_monitoring(monitor)
  expect_true(wait_for_exit(monitor))
})

test_that("RamMonitor edge cases handle errors gracefully", {
  # Invalid PID
  expect_error(start_monitoring(pid = 999999))
  
  # A process name with no running matches warns but still monitors
  expect_warning(
    no_match <- start_monitoring(process_name = "non_existent_process_xyz"),
    "are running yet"
  )
  expect_true(no_match@process$px$is_alive())
  stop_monitoring(no_match, cleanup = TRUE)
  
  # Empty/Missing data handling
  monitor <- start_monitoring(interval = 0.5)
  stop_monitoring(monitor)
  
  # Delete file and check getters
  if (file.exists(monitor@data_path)) unlink(monitor@data_path)
  
  expect_true(is.na(get_current_ram_usage(monitor)))
  expect_true(is.na(get_max_ram_usage(monitor)))
  
  df_empty <- get_ram_data(monitor)
  expect_s3_class(df_empty, "tbl_df")
  expect_equal(nrow(df_empty), 0)
  
  # Cleanup option
  monitor2 <- start_monitoring(interval = 0.5)
  data_path <- monitor2@data_path
  # The background process creates the file once it has started
  expect_true(wait_until(function() file.exists(data_path)))
  stop_monitoring(monitor2, cleanup = TRUE)
  expect_false(file.exists(data_path))
})

test_that("RamMonitor S4 generic dispatch works", {
  # Test with non-Monitor object
  expect_error(get_current_ram_usage(list()))
  expect_error(stop_monitoring("not a monitor"))
  expect_error(plot_ram_usage(list()))
})

test_that("find_user_pids only returns the current user's matching processes", {
  self_name <- ps::ps_name(ps::ps_handle())
  me <- ps::ps_username()

  pids <- find_user_pids(self_name)
  expect_true(Sys.getpid() %in% pids)

  # Every match is owned by the current user
  owners <- vapply(
    pids,
    function(p) {
      tryCatch(ps::ps_username(ps::ps_handle(p)), error = function(e) me)
    },
    character(1)
  )
  expect_true(all(owners == me))

  # Other users' processes are excluded
  expect_length(find_user_pids(self_name, user = "no_such_user_xyz"), 0)
  expect_length(find_user_pids("non_existent_process_xyz"), 0)
})

test_that("total_rss sums processes and skips ones that are gone", {
  self_rss <- total_rss(Sys.getpid())
  expect_true(is.numeric(self_rss) && self_rss > 0)

  # A PID that does not exist is skipped rather than failing
  expect_true(is.na(total_rss(999999)))
  expect_true(is.na(total_rss(integer(0))))
  expect_equal(total_rss(integer(0), if_none = 0), 0)
  expect_equal(total_rss(999999, if_none = 0), 0)
  expect_true(!is.na(total_rss(c(Sys.getpid(), 999999))))

  # Summing two live processes is larger than either one alone
  child <- callr::r_bg(function() Sys.sleep(10))
  on.exit(child$kill(), add = TRUE)
  Sys.sleep(0.5)
  child_rss <- total_rss(child$get_pid())
  both_rss <- total_rss(c(Sys.getpid(), child$get_pid()))
  expect_gt(both_rss, max(self_rss, child_rss) * 0.9)
  expect_gt(both_rss, child_rss)
})

test_that("monitor_bg_routine sums all matches and re-scans each poll", {
  data_path <- tempfile(fileext = ".csv")
  on.exit(unlink(data_path), add = TRUE)

  on.exit(unlink(sub("\\.csv$", ".log", data_path)), add = TRUE)

  # Simulate an intermittent program: the process set changes, disappears,
  # then comes back. Monitoring must not stop while nothing is running.
  scans <- list(c(1L, 2L), c(1L, 2L, 3L), integer(0), integer(0), 3L)
  i <- 0
  fake_find <- function(process_name) {
    expect_equal(process_name, "fake_proc")
    i <<- i + 1
    # Name mode only ends when stopped externally; simulate that with an error
    if (i > length(scans)) stop("simulated stop")
    scans[[i]]
  }
  fake_rss <- function(pids, if_none = NA_real_) {
    if (length(pids) == 0) if_none else 100 * length(pids)
  }

  monitor_bg_routine(
    pid = NA_real_,
    process_name = "fake_proc",
    interval = 0,
    data_path = data_path,
    find_pids = fake_find,
    measure_rss = fake_rss
  )

  ram_data <- read.csv(data_path)
  expect_equal(ram_data$memory_bytes, c(200, 300, 0, 0, 100))
  expect_equal(i, length(scans) + 1)
})

test_that("monitor_bg_routine records 0 when all matches exit mid-poll", {
  data_path <- tempfile(fileext = ".csv")
  on.exit(unlink(data_path), add = TRUE)
  on.exit(unlink(sub("\\.csv$", ".log", data_path)), add = TRUE)

  i <- 0
  fake_find <- function(process_name) {
    i <<- i + 1
    if (i > 1) stop("simulated stop")
    1L
  }

  monitor_bg_routine(
    pid = NA_real_,
    process_name = "fake_proc",
    interval = 0,
    data_path = data_path,
    find_pids = fake_find,
    measure_rss = function(pids, if_none = NA_real_) if_none
  )
  expect_equal(read.csv(data_path)$memory_bytes, 0)
})

test_that("monitor_bg_routine stops when the parent session exits", {
  data_path <- tempfile(fileext = ".csv")
  on.exit(unlink(data_path), add = TRUE)

  parent <- callr::r_bg(function() Sys.sleep(1))
  on.exit(parent$kill(), add = TRUE)

  start <- Sys.time()
  monitor_bg_routine(
    pid = NA_real_,
    process_name = "fake_proc",
    interval = 0.1,
    data_path = data_path,
    parent_pid = parent$get_pid(),
    find_pids = function(process_name) 1L,
    measure_rss = function(pids, if_none = NA_real_) 100
  )
  # Returned on its own after the "parent" exited, not via an error
  expect_lt(as.numeric(difftime(Sys.time(), start, units = "secs")), 10)
  expect_false(file.exists(sub("\\.csv$", ".log", data_path)))
  expect_gt(nrow(read.csv(data_path)), 0)

  # An already-dead parent means nothing is recorded
  monitor_bg_routine(
    pid = NA_real_,
    process_name = "fake_proc",
    interval = 0,
    data_path = data_path,
    parent_pid = 999999,
    find_pids = function(process_name) 1L,
    measure_rss = function(pids, if_none = NA_real_) 100
  )
  expect_equal(nrow(read.csv(data_path)), 0)
})

test_that("monitor_bg_routine stops when a single PID is gone", {
  data_path <- tempfile(fileext = ".csv")
  on.exit(unlink(data_path), add = TRUE)

  monitor_bg_routine(
    pid = 999999,
    interval = 0,
    data_path = data_path
  )
  expect_equal(nrow(read.csv(data_path)), 0)
})

test_that("start_monitoring by process_name sums all matching processes", {
  skip_on_cran()
  skip_on_os("windows")
  sleep_bin <- Sys.which("sleep")
  skip_if(!nzchar(sleep_bin), "sleep binary not available")

  # Copy sleep under a unique name (<= 15 chars, the Linux comm limit) so no
  # unrelated processes match
  proc_name <- paste0(
    "rtk",
    paste(sample(c(letters, 0:9), 8, replace = TRUE), collapse = "")
  )
  bin_dir <- tempfile("rtk_bin")
  dir.create(bin_dir)
  on.exit(unlink(bin_dir, recursive = TRUE), add = TRUE)
  proc_bin <- file.path(bin_dir, proc_name)
  file.copy(sleep_bin, proc_bin)
  Sys.chmod(proc_bin, "755")

  # Run them far longer than the test needs and kill them ourselves, so the
  # test does not race against how quickly the monitor starts
  kill_targets <- function() {
    for (p in find_user_pids(proc_name)) {
      try(ps::ps_kill(ps::ps_handle(p)), silent = TRUE)
    }
  }
  on.exit(kill_targets(), add = TRUE)
  system2(proc_bin, "120", wait = FALSE)
  system2(proc_bin, "120", wait = FALSE)
  expect_true(wait_until(function() length(find_user_pids(proc_name)) == 2))
  pids <- find_user_pids(proc_name)
  single_rss <- min(vapply(pids, total_rss, numeric(1)))

  monitor <- start_monitoring(process_name = proc_name, interval = 0.25)
  on.exit(stop_monitoring(monitor, cleanup = TRUE), add = TRUE)
  expect_true(is.na(monitor@pid))
  expect_equal(monitor@process_name, proc_name)

  # Both processes are counted, not just the first match
  expect_true(wait_for_rows(monitor))
  expect_gt(get_max_ram_usage(monitor) * 1024^3, single_rss * 1.5)

  # Once every matching process has exited, monitoring keeps going and
  # records 0 until the user stops it
  kill_targets()
  expect_true(wait_until(function() isTRUE(get_current_ram_usage(monitor) == 0)))
  n_rows <- nrow(get_ram_data(monitor))
  expect_true(wait_for_rows(monitor, n = n_rows + 2))
  expect_true(monitor@process$px$is_alive())

  stop_monitoring(monitor)
  expect_true(wait_for_exit(monitor))
})

test_that("start_monitoring by pid records pid and NA process_name", {
  monitor <- start_monitoring(interval = 0.5)
  on.exit(stop_monitoring(monitor, cleanup = TRUE), add = TRUE)
  expect_equal(monitor@pid, Sys.getpid())
  expect_true(is.na(monitor@process_name))
  expect_error(start_monitoring(process_name = c("a", "b")))
})

test_that("start_monitoring accepts a non-integer numeric pid", {
  monitor <- start_monitoring(pid = as.numeric(Sys.getpid()), interval = 0.25)
  on.exit(stop_monitoring(monitor, cleanup = TRUE), add = TRUE)
  expect_true(wait_for_rows(monitor))
  expect_gt(get_current_ram_usage(monitor), 0)
})
