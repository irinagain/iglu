test_that("CGMS2DayByDay aligns grid at 00:00 and avoids extra trailing day", {
  data_char <- data.frame(
    id = rep("subject1", 4),
    time = c(
      "2020-01-01 00:00:00",
      "2020-01-01 00:05:00",
      "2020-01-01 00:10:00",
      "2020-01-01 00:15:00"
    ),
    gl = c(150, 155, 160, 165)
  )

  res_char <- CGMS2DayByDay(data_char, tz = "UTC")
  expect_equal(dim(res_char$gd2d), c(1L, 288L))
  expect_equal(res_char$actual_dates, as.Date("2020-01-01"))
  expect_equal(res_char$gd2d[1, 1:4], c(150, 155, 160, 165))
  expect_true(all(is.na(res_char$gd2d[1, 5:288])))

  data_posix <- data_char
  data_posix$time <- as.POSIXct(data_char$time, tz = "UTC")
  res_posix <- CGMS2DayByDay(data_posix, tz = "UTC")
  expect_equal(res_posix$gd2d, res_char$gd2d)
  expect_equal(res_posix$actual_dates, res_char$actual_dates)
})

test_that("CGMS2DayByDay handles full single day and midnight boundary", {
  t0 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
  full_day <- data.frame(
    id = "subject1",
    time = t0 + seq(0, 1435, by = 5) * 60,
    gl = seq(100, length.out = 288)
  )

  res_full <- CGMS2DayByDay(full_day, tz = "UTC")
  expect_equal(dim(res_full$gd2d), c(1L, 288L))
  expect_equal(res_full$actual_dates, as.Date("2020-01-01"))
  expect_equal(res_full$gd2d[1, 1], 100)
  expect_equal(res_full$gd2d[1, 288], 387)

  midnight_cross <- data.frame(
    id = "subject1",
    time = as.POSIXct(
      c(
        "2020-01-01 23:55:00",
        "2020-01-02 00:00:00",
        "2020-01-02 00:05:00"
      ),
      tz = "UTC"
    ),
    gl = c(110, 120, 130)
  )

  res_cross <- CGMS2DayByDay(midnight_cross, dt0 = 5, tz = "UTC")
  expect_equal(dim(res_cross$gd2d), c(2L, 288L))
  expect_equal(res_cross$actual_dates, as.Date(c("2020-01-01", "2020-01-02")))
  expect_equal(res_cross$gd2d[1, 288], 110)
  expect_equal(res_cross$gd2d[2, 1:2], c(120, 130))
})

test_that("CGMS2DayByDay keeps POSIXct timestamps and dates in consistent timezone", {
  data_utc3 <- data.frame(
    id = rep("subject1", 4),
    time = as.POSIXct(
      c(
        "2020-01-01 00:00:00",
        "2020-01-01 00:05:00",
        "2020-01-01 00:10:00",
        "2020-01-01 00:15:00"
      ),
      tz = "Etc/GMT-3"
    ),
    gl = c(150, 155, 160, 165)
  )

  res_utc <- CGMS2DayByDay(data_utc3, tz = "UTC")
  expect_equal(dim(res_utc$gd2d), c(1L, 288L))
  expect_equal(res_utc$actual_dates, as.Date("2019-12-31"))
  # 21:00..21:15 UTC corresponds to columns 253..256 (0-indexed 252..255)
  expect_equal(res_utc$gd2d[1, 253:256], c(150, 155, 160, 165))
  expect_true(all(is.na(res_utc$gd2d[1, 1:252])))

  old_tz <- Sys.getenv("TZ", unset = NA_character_)
  on.exit({
    if (is.na(old_tz)) {
      Sys.unsetenv("TZ")
    } else {
      Sys.setenv(TZ = old_tz)
    }
  }, add = TRUE)
  Sys.setenv(TZ = "America/Los_Angeles")

  data_est <- data.frame(
    id = rep("subject1", 3),
    time = as.POSIXct(
      c(
        "2015-06-06 00:00:00",
        "2015-06-06 00:05:00",
        "2015-06-06 23:00:00"
      ),
      tz = "EST"
    ),
    gl = c(120, 125, 130)
  )

  res_est <- CGMS2DayByDay(data_est, dt0 = 5)
  expect_equal(dim(res_est$gd2d), c(1L, 288L))
  expect_equal(res_est$actual_dates, as.Date("2015-06-06"))
  expect_equal(res_est$gd2d[1, 1:2], c(120, 125))
})

test_that("downstream callers align interpolated timestamps with CGMS2DayByDay", {
  t0 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
  ep_data <- data.frame(
    id = "subject1",
    time = t0 + seq(0, 60, by = 5) * 60,
    gl = c(50, 50, 50, 50, rep(120, 9))
  )
  ep <- episode_calculation(ep_data, dt0 = 5, tz = "UTC", return_data = TRUE)
  expect_equal(ep$data$time[1], t0)

  meal_data <- data.frame(
    id = "subject1",
    time = t0 + seq(0, 1435, by = 5) * 60,
    gl = 100
  )
  meal_data$gl[1] <- 80
  meal_data$gl[meal_data$time == as.POSIXct("2020-01-01 01:05:00", tz = "UTC")] <- 200
  meals_df <- data.frame(
    id = "subject1",
    mealtime = as.POSIXct("2020-01-01 00:05:00", tz = "UTC"),
    meal = "B"
  )
  mm <- meal_metrics(
    meal_data,
    meals_df,
    interpolate = TRUE,
    adjust_mealtimes = FALSE,
    tz = "UTC"
  )
  expect_equal(mm$deltag, 120)
  expect_equal(mm$deltat, 60)

  grid_data <- data.frame(
    id = "subject1",
    time = t0 + c(0, 5, 10, 15, 60) * 60,
    gl = c(150, 155, 160, 165, 180)
  )
  grid_two <- rbind(
    grid_data,
    data.frame(
      id = "subject2",
      time = t0 + c(0, 5, 10, 15, 60) * 60,
      gl = c(170, 175, 180, 185, 200)
    )
  )

  p_lasagna_1 <- plot_lasagna_1subject(
    grid_data,
    dt0 = 5,
    tz = "UTC",
    static_or_gui = "ggplot"
  )
  expect_equal(p_lasagna_1$data$hour[1:4], c(0, 5, 10, 15) / 60)
  expect_equal(p_lasagna_1$data$glucose[1:4], c(150, 155, 160, 165))
  expect_equal(p_lasagna_1$data$hour[13], 1)
  expect_equal(p_lasagna_1$data$glucose[13], 180)
  b_lasagna_1 <- ggplot2::ggplot_build(p_lasagna_1)
  expect_false(any(is.na(b_lasagna_1$data[[1]]$xmin)))
  expect_lt(b_lasagna_1$data[[1]]$xmin[1], 0)

  p_lasagna_avg <- plot_lasagna(
    grid_two,
    datatype = "average",
    dt0 = 5,
    tz = "UTC",
    static_or_gui = "ggplot"
  )
  expect_equal(p_lasagna_avg$data$hour[1:4], c(0, 5, 10, 15) / 60)
  expect_equal(p_lasagna_avg$data$glucose[1:4], c(150, 155, 160, 165))
  expect_equal(p_lasagna_avg$data$hour[13], 1)
  expect_equal(p_lasagna_avg$data$glucose[13], 180)
  b_lasagna_avg <- ggplot2::ggplot_build(p_lasagna_avg)
  expect_false(any(is.na(b_lasagna_avg$data[[1]]$xmin)))
  expect_lt(b_lasagna_avg$data[[1]]$xmin[1], 0)

  p_lasagna_all <- plot_lasagna(
    grid_two,
    datatype = "all",
    dt0 = 5,
    tz = "UTC",
    static_or_gui = "ggplot"
  )
  expect_equal(p_lasagna_all$data$day[1:4], c(0, 5, 10, 15) / 1440)
  expect_equal(p_lasagna_all$data$glucose[1:4], c(150, 155, 160, 165))
  expect_equal(p_lasagna_all$data$day[13], 60 / 1440)
  expect_equal(p_lasagna_all$data$glucose[13], 180)
  b_lasagna_all <- ggplot2::ggplot_build(p_lasagna_all)
  expect_false(any(is.na(b_lasagna_all$data[[1]]$xmin)))

  p_agp_raw <- plot_agp(grid_data, smooth = FALSE, dt0 = 5, tz = "UTC")
  expect_equal(p_agp_raw$data$times[1:4], hms::as_hms(c(0, 5, 10, 15) * 60))
  expect_equal(p_agp_raw$data$median[1:4], c(150, 155, 160, 165))
  expect_equal(p_agp_raw$data$times[13], hms::as_hms(3600))
  expect_equal(p_agp_raw$data$median[13], 180)

  full_day <- data.frame(
    id = "subject1",
    time = t0 + seq(0, 1435, by = 5) * 60,
    gl = 100 + seq_len(288)
  )
  p_agp_smooth <- plot_agp(full_day, smooth = TRUE, dt0 = 5, tz = "UTC")
  expect_equal(p_agp_smooth$data$times_numeric[1], 0)
  expect_equal(utils::tail(p_agp_smooth$data$times_numeric, 1), 86100)
  expect_equal(p_agp_smooth$data$times[1], hms::as_hms(0))
  expect_equal(utils::tail(p_agp_smooth$data$times, 1), hms::as_hms(86100))

  p_roc <- plot_roc(grid_data, dt0 = 5, tz = "UTC")
  expect_equal(p_roc$data$time_ip[c(1:4, 13)], t0 + c(0, 5, 10, 15, 60) * 60)
  expect_equal(p_roc$data$gl_ip[c(1:4, 13)], c(150, 155, 160, 165, 180))
})
