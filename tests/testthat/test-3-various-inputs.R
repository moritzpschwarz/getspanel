##########################
######### load pandata_simulated
###########################
data("pandata_simulated")

pandata_simulated <- pandata_simulated[pandata_simulated$year>1979,]


test_that("Testing whether Date inputs work", {

  date_df <- pandata_simulated
  date_df$date <- rep(seq.Date(from = as.Date("2000-01-01"), to = as.Date("2005-01-01"), by = "quarter"),4)

  expect_silent(a <- isatpanel(data = date_df,formula = gdp~temp, index = c("country","date"),fesis = TRUE, print.searchinfo = FALSE))


})


test_that("Testing whether character inputs work for groups", {
  group_df <- pandata_simulated
  group_df$country <- rep(c("A","B","C","D"),each = 21)

  # wrong index
  expect_error(a <- isatpanel(data = group_df,formula = gdp~temp, index = c("country","date"),fesis = TRUE, print.searchinfo = FALSE),
               regexp = "The values for 'index' not found as column names in the 'data' argument. Can only name columns that exist.")

  expect_silent(a <- isatpanel(data = group_df,formula = gdp~temp, index = c("country","year"),fesis = TRUE, print.searchinfo = FALSE))
})

test_that("Testing whether a single unit results in the appropriate error message", {

  single_unit_df <- pandata_simulated[pandata_simulated$country == 1,]

  expect_error(a <- isatpanel(data = single_unit_df,formula = gdp~temp, index = c("country","year"),fesis = TRUE, print.searchinfo = FALSE),
               regexp = "Only one unique value in the id variable. This approach needs panel data i.e. more than one unit. Please check the data.")
})


rm(pandata_simulated)
data("pandata_simulated")
# write a few tests that check whether fesis, csis, cfesis work with date indicators
# this means creating a test_that environment
# then try to plot them
test_that("Testing whether Date inputs work for fesis, csis, cfesis", {

  date_df <- pandata_simulated
  date_df$date <- rep(seq.Date(from = as.Date("2000-01-01"), length.out = nrow(pandata_simulated)/4, by = "quarter"),4)

  expect_silent(a <- isatpanel(data = date_df,formula = gdp~temp, index = c("country","date"),fesis = TRUE, print.searchinfo = FALSE))
  # check that the time of get_indicators(a) is 2024-04-01, 2008-07-01, and 2009-01-01
  expect_equal(get_indicators(a)$fesis$time, structure(c(19814, 14061, 14245), class = "Date"))

  expect_silent(a <- isatpanel(data = date_df,formula = gdp~temp, index = c("country","date"),csis = TRUE, print.searchinfo = FALSE, t.pval = 0.01))
  expect_equal(get_indicators(a)$csis$time, structure(c(12143, 13695, 13787, 19905), class = "Date"))

  expect_silent(a <- isatpanel(data = date_df,formula = gdp~temp, index = c("country","date"),cfesis = TRUE, print.searchinfo = FALSE))
  expect_equal(get_indicators(a)$cfesis, structure(list(id = c("1", "2"),
                                                        time = structure(c(14061, 14061), class = "Date"),
                                                        name = c("temp", "temp")),
                                                   row.names = c("1.temp.cfesis1.2008-07-01", "1.temp.cfesis2.2008-07-01"),
                                                   class = "data.frame"))

  expect_silent(plot(a))
})

test_that("Indicator matrices match definitions across row orders and unbalanced panels", {
  check_indicators <- function(dat) {
    times <- sort(unique(dat$year))
    for (ind in c("jsis", "jiis", "fesis", "csis", "cfesis", "tis")) {
      args <- list(
        data = dat,
        formula = y ~ x1 + x2,
        index = c("unit", "year"),
        effect = "none",
        t.pval = 0.001,
        plot = FALSE,
        print.searchinfo = FALSE
      )
      args[[ind]] <- TRUE
      res <- do.call(isatpanel, args)
      ed <- res$estimateddata
      mat <- res$indicator_matrix[[ind]]
      expect_equal(nrow(mat), nrow(ed))

      for (col in colnames(mat)) {
        if (ind == "jsis") {
          k <- as.integer(sub("^sis", "", col))
          expected <- as.numeric(ed$time >= times[k])
        } else if (ind == "jiis") {
          k <- as.integer(sub("^iis", "", col))
          expected <- as.numeric(ed$time == times[k])
        } else if (ind == "fesis") {
          parts <- strsplit(sub("^fesis", "", col), "\\.")[[1]]
          expected <- as.numeric(ed$id == parts[1] & ed$time >= as.numeric(parts[2]))
        } else if (ind == "csis") {
          parts <- strsplit(col, "\\.csis")[[1]]
          expected <- ed[[parts[1]]] * as.numeric(ed$time >= as.numeric(parts[2]))
        } else if (ind == "cfesis") {
          m <- regexec("^(.+)\\.cfesis([^.]+)\\.(.+)$", col)
          g <- regmatches(col, m)[[1]]
          expected <- ed[[g[2]]] * as.numeric(ed$id == g[3] & ed$time >= as.numeric(g[4]))
        } else if (ind == "tis") {
          parts <- strsplit(sub("^tis", "", col), "\\.")[[1]]
          t_idx <- match(ed$time, times)
          t0_idx <- match(as.numeric(parts[2]), times)
          expected <- ifelse(ed$id == parts[1] & t_idx >= t0_idx, t_idx - t0_idx + 1, 0)
        }
        expect_equal(unname(mat[, col]), expected, info = paste(ind, col))
      }
    }
  }

  set.seed(123)
  base_df <- expand.grid(
    year = 2001:2008,
    unit = sprintf("c%02d", 1:5),
    stringsAsFactors = FALSE
  )[, c("unit", "year")]
  base_df$x1 <- rnorm(nrow(base_df))
  base_df$x2 <- rnorm(nrow(base_df))
  base_df$y <- rnorm(nrow(base_df))

  check_indicators(base_df)
  check_indicators(base_df[order(base_df$year, base_df$unit), ])

  unbal_df <- base_df[!(base_df$unit == "c01" & base_df$year == 2001), ]
  check_indicators(unbal_df)
  check_indicators(unbal_df[order(unbal_df$year, unbal_df$unit), ])
})

test_that("csis detects the same break regardless of row ordering", {
  set.seed(42)
  d <- expand.grid(
    year = 2001:2020,
    unit = sprintf("c%02d", 1:10),
    stringsAsFactors = FALSE
  )[, c("unit", "year")]
  d$x <- rnorm(nrow(d))
  d$y <- rnorm(10)[as.integer(factor(d$unit))] +
    ifelse(d$year >= 2011, 2, 1) * d$x +
    rnorm(nrow(d), sd = 0.5)

  fit <- function(dat) {
    isatpanel(
      data = dat,
      formula = y ~ x,
      index = c("unit", "year"),
      effect = "individual",
      csis = TRUE,
      t.pval = 0.01,
      plot = FALSE,
      print.searchinfo = FALSE
    )
  }

  by_unit <- fit(d)
  by_year <- fit(d[order(d$year, d$unit), ])

  expect_equal(by_unit$retained.indicators, by_year$retained.indicators)
  expect_equal(by_unit$retained.indicators$csis$time, 2011)
  expect_equal(by_unit$retained.indicators$csis$name, "x")
})


