test_that("ts_heatmap uses Week as x-axis and hover label for frequency = 7 ts objects", {
  ts_weekly_daily <- stats::ts(seq_len(35), start = c(9, 3), frequency = 7)
  p <- ts_heatmap(ts_weekly_daily)

  layout_attrs <- p$x$layoutAttrs[[1]]
  expect_equal(layout_attrs$xaxis$title, "Week")
  expect_equal(layout_attrs$yaxis$title, "Day of the week")

  hover_text <- as.character(p$x$attrs[[1]]$text)
  expect_true(all(grepl("Week :", hover_text, fixed = TRUE)))
  expect_false(any(grepl("Year :", hover_text, fixed = TRUE)))
})

test_that("ts_heatmap preserves Year as x-axis and hover label for non-weekly-cycle ts objects", {
  cases <- list(
    list(obj = stats::ts(seq_len(20), start = c(2020, 1), frequency = 4), y = "Quarter"),
    list(obj = stats::ts(seq_len(36), start = c(2020, 1), frequency = 12), y = "Month"),
    list(obj = stats::ts(seq_len(110), start = c(2020, 1), frequency = 52), y = "Week"),
    list(obj = stats::ts(seq_len(730), start = c(2020, 1), frequency = 365), y = "Day of the year")
  )

  for (case in cases) {
    p <- ts_heatmap(case$obj)
    layout_attrs <- p$x$layoutAttrs[[1]]
    expect_equal(layout_attrs$xaxis$title, "Year")
    expect_equal(layout_attrs$yaxis$title, case$y)

    hover_text <- as.character(p$x$attrs[[1]]$text)
    expect_true(all(grepl("Year :", hover_text, fixed = TRUE)))
  }
})

test_that("ts_heatmap preserves Year as x-axis for daily data.frame when wday = FALSE", {
  dates <- seq.Date(as.Date("2020-01-01"), by = "day", length.out = 400)
  df <- data.frame(date = dates, value = seq_along(dates))
  p <- ts_heatmap(df, wday = FALSE)

  layout_attrs <- p$x$layoutAttrs[[1]]
  expect_equal(layout_attrs$xaxis$title, "Year")
  expect_equal(layout_attrs$yaxis$title, "Day")
})
