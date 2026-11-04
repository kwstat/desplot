
dat <- data.frame(x = rep(1:3, 2), y = rep(1:2, each = 3),
                  yield = c(5.1, 6.2, 4.8, 5.5, 6.0, 5.9),
                  trt = c("A", "B", "C", "A", "B", "C"),
                  blk = c(1, 1, 1, 2, 2, 2))

resolve <- function(arg, data = dat) {
  desplot:::resolve_col(rlang::enquo(arg), data, "col")
}

test_that("resolve_col handles NULL / missing", {
  expect_null(resolve(NULL)$name)
  expect_null(desplot:::resolve_col(rlang::quo(), dat, "col")$name)
})

test_that("resolve_col handles bare names and strings", {
  expect_equal(resolve(trt)$name, "trt")
  expect_equal(resolve("trt")$name, "trt")
  expect_identical(resolve(trt)$data, dat)
  expect_error(resolve("nope"), "Could not find 'nope'")
})

test_that("resolve_col evaluates expressions into new columns", {
  r <- resolve(as.factor(blk))
  expect_equal(r$name, "as.factor(blk)")
  expect_equal(r$data[["as.factor(blk)"]], as.factor(dat$blk))
  expect_error(resolve(1:2), "must have length")
})

test_that("resolve_col accepts a variable holding a column name", {
  v <- "trt"
  expect_equal(resolve(v)$name, "trt")
})

test_that("desplot accepts bare names, strings, and expressions", {
  expect_silent(desplot(dat, yield ~ x * y, col = trt))
  expect_silent(desplot(dat, yield ~ x * y, col = "trt"))
  expect_silent(desplot(dat, yield ~ x * y, text = trt, out1 = blk))
  expect_silent(desplot(dat, yield ~ x * y, num = as.factor(blk)))
  expect_silent(desplot(dat, yield ~ x * y, col.string = "trt", cex=1.5))
  expect_silent(ggdesplot(dat, yield ~ x * y, col = "trt", cex=1.5))
  expect_silent(desplot(dat, yield ~ x * y, col = trt, gg = TRUE, cex=1.5))
})

test_that("desplot passes arguments through wrapper functions", {
  wrap_embrace <- function(d, v) desplot(d, yield ~ x * y, col = {{ v }})
  wrap_string <- function(d, v) desplot(d, yield ~ x * y, col = v)
  expect_silent(wrap_embrace(dat, trt))
  expect_silent(wrap_embrace(dat, as.factor(blk)))
  expect_silent(wrap_string(dat, "trt"))
})

test_that("ggdesplot accepts bare names, strings, and expressions", {
  expect_s3_class(ggdesplot(dat, yield ~ x * y, col = trt), "ggplot")
  expect_s3_class(ggdesplot(dat, yield ~ x * y, col = "trt"), "ggplot")
  expect_s3_class(ggdesplot(dat, yield ~ x * y, col.string = "trt"), "ggplot")
  expect_s3_class(ggdesplot(dat, yield ~ x * y, text = trt, out1 = blk,
                            out2 = "trt"), "ggplot")
  p <- ggdesplot(dat, yield ~ x * y, col = as.factor(blk))
  expect_s3_class(p, "ggplot")
  expect_true("as.factor(blk)" %in% names(p$data))
  expect_s3_class(ggdesplot(dat, yield ~ x * y, num = as.factor(blk)), "ggplot")
  v <- "trt"
  expect_s3_class(ggdesplot(dat, yield ~ x * y, col = v), "ggplot")
  expect_error(ggdesplot(dat, yield ~ x * y, col = "nope"), "Could not find")
})

test_that("ggdesplot passes arguments through wrapper functions", {
  wrap_embrace <- function(d, v) ggdesplot(d, yield ~ x * y, col = {{ v }})
  wrap_string <- function(d, v) ggdesplot(d, yield ~ x * y, col = v)
  wrap_null <- function(d, v = NULL) ggdesplot(d, yield ~ x * y, col = v)
  expect_s3_class(wrap_embrace(dat, trt), "ggplot")
  expect_s3_class(wrap_embrace(dat, as.factor(blk)), "ggplot")
  expect_s3_class(wrap_string(dat, "trt"), "ggplot")
  expect_s3_class(wrap_null(dat), "ggplot")
})

test_that("desplot(gg = TRUE) forwards expressions to ggdesplot", {
  expect_s3_class(desplot(dat, yield ~ x * y, col = as.factor(blk), gg = TRUE),
                  "ggplot")
})

test_that("conditioning terms in the formula may be expressions", {
  d <- rbind(transform(dat, loc = 1), transform(dat, loc = 2))
  expect_silent(desplot(d, yield ~ x * y | as.factor(loc)))
  expect_silent(desplot(d, ~ x * y | as.factor(loc), col = trt))
  expect_silent(desplot(d, yield ~ x * y | blk + as.factor(loc)))
  p <- ggdesplot(d, yield ~ x * y | as.factor(loc))
  expect_s3_class(p, "ggplot")
  expect_true("as.factor(loc)" %in% names(p$data))
  expect_s3_class(desplot(d, yield ~ x * y | as.factor(loc), gg = TRUE),
                  "ggplot")
  r <- desplot:::resolve_cond(yield ~ x * y | as.factor(loc), d)
  expect_equal(deparse(r$form), "yield ~ x * y | `as.factor(loc)`")
  expect_error(desplot:::resolve_cond(yield ~ x * y | rep(1, 2), d),
               "must have length")
})

test_that("subset and aspect are forwarded correctly", {
  p <- desplot(dat, yield ~ x * y, subset = blk == 1, gg = TRUE)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 3)
  expect_equal(desplot(dat, yield ~ x * y, aspect = 2)$aspect.ratio, 2)
  expect_equal(desplot(dat, yield ~ x * y, aspect = 2, gg = TRUE)$coordinates$ratio, 2)
})
