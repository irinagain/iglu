test_that("all mode forwards interpolation arguments to episode calculations", {
  start_time <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  minutes <- seq(0, 1435, by = 5)
  minutes <- minutes[!(minutes %in% seq(130, 150, by = 5))]
  glucose <- rep(100, length(minutes))
  glucose[minutes %in% c(120, 125, 155, 160)] <- 60
  data <- data.frame(
    id = "synthetic-subject",
    time = start_time + minutes * 60,
    gl = glucose
  )

  episodes <- episode_calculation(
    data,
    dt0 = 5,
    inter_gap = 20,
    tz = "UTC"
  )
  expected <- episodes$avg_ep_per_day[
    episodes$type == "hypo" & episodes$level == "lv1"
  ]
  result <- all_metrics(data, dt0 = 5, inter_gap = 20, tz = "UTC")

  expect_equal(result$hypo_lv1, expected)
  expect_equal(result$hypo_lv1, 0)
})

test_that("consensus mode forwards interpolation arguments to episodes", {
  start_time <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  minutes <- seq(0, 300, by = 5)
  minutes <- minutes[!(minutes %in% seq(125, 145, by = 5))]
  data <- data.frame(
    id = "synthetic-subject",
    time = start_time + minutes * 60,
    gl = ifelse(minutes >= 60 & minutes <= 210, 60, 100)
  )

  episodes <- episode_calculation(
    data,
    dt0 = 5,
    inter_gap = 20,
    tz = "UTC"
  )
  expected <- episodes$total_episodes[
    episodes$type == "hypo" & episodes$level == "extended"
  ]
  result <- all_metrics(
    data,
    dt0 = 5,
    inter_gap = 20,
    tz = "UTC",
    metrics_to_include = "consensus_only"
  )

  expect_equal(result$total_extended_hypo_episodes, expected)
  expect_equal(result$total_extended_hypo_episodes, 0)
})

test_that("all_metrics forwards sampling frequency to active_percent", {
  start_time <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  data <- data.frame(
    id = "synthetic-subject",
    time = start_time + c(0, 15, 30, 45) * 60,
    gl = 100:103
  )

  expected <- active_percent(data, dt0 = 5, tz = "UTC")$active_percent
  result <- all_metrics(
    data,
    dt0 = 5,
    inter_gap = 45,
    tz = "UTC",
    metrics_to_include = "consensus_only"
  )

  expect_equal(result$active_percent, expected)
  expect_equal(result$active_percent, 40)
})

test_that("all_metrics gives the same MAG and AUC as mag() and auc()", {
  # 4 hours alternating between 100 and 110, then 10 minutes around 300 two days later
  minutes <- c(seq(480, 720, by = 5), 2880 + c(480, 485, 490))
  data <- data.frame(
    id = "synthetic-subject",
    time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + minutes * 60,
    gl = c(rep(c(100, 110), length.out = 49), 300, 310, 300)
  )

  result <- all_metrics(data, tz = "UTC")

  # every 5 min change is 10 mg/dL, i.e. 120 mg/dL per hour
  expect_equal(result$MAG, 120)
  expect_equal(result$MAG, mag(data)$MAG)
  expect_equal(result$AUC, auc(data, tz = "UTC")$hourly_auc)
})

test_that("MAG in all_metrics uses tz and does not depend on the order of rows", {
  # 02:00-02:55 does not exist on this date in New York
  time <- as.POSIXct("2024-03-10 00:00:00", tz = "UTC") + seq(0, 360, by = 5) * 60
  data <- data.frame(
    id = "synthetic-subject",
    time = format(time, "%Y-%m-%d %H:%M:%S"),
    gl = rep(c(100, 110), length.out = 73)
  )
  # larger changes in the hour that does not exist in New York
  data$gl[25:36] <- rep(c(100, 200), 6)
  old_tz <- Sys.getenv("TZ", unset = NA)
  Sys.setenv(TZ = "America/New_York")
  on.exit(if (is.na(old_tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old_tz))

  # 60 changes of 10 and 12 changes of 100 mg/dL in 6 hours
  expected <- sum(abs(diff(data$gl))) / 6
  expect_equal(expected, 300)
  expect_equal(optimized_iglu_functions(data, tz = "UTC")$MAG, expected)
  expect_warning(
    unsorted <- optimized_iglu_functions(data[c(37:73, 1:36), ], tz = "UTC"),
    "not in increasing order"
  )
  expect_equal(unsorted$MAG, expected)
})

test_that("MAG in all_metrics does not use gaps longer than inter_gap", {
  # changes of 10 mg/dL every 5 min, and a jump of 100 mg/dL in a 30 min gap
  minutes <- c(seq(0, 120, by = 5), seq(150, 270, by = 5))
  data <- data.frame(
    id = "synthetic-subject",
    time = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") + minutes * 60,
    gl = c(rep(c(100, 110), length.out = 25), rep(c(200, 210), length.out = 25))
  )

  # (48 * 10 + 100) mg/dL in 4.5 hours, or 48 * 10 mg/dL in 4 hours
  expect_equal(all_metrics(data, tz = "UTC")$MAG, 580 / 4.5)
  expect_equal(all_metrics(data, tz = "UTC", inter_gap = 20)$MAG, 120)
})
