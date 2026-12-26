# Oddities in input data --------------------------------------------------

test_that("Character vectors in data do not trigger warnings", {
  d <- data.frame(
    x1=rep(letters[1:2], 2),
    x2=rep(letters[1:2], each=2),
    freq=1:4
  )
  expect_silent({
    pdf(NULL)
    alluvial(d[,1:2], freq=d$freq)
    dev.off()
  } )
})



# Output ------------------------------------------------------------------

test_that("alluvial() returns proper value", {
  d <- data.frame(
    x1=rep(letters[1:2], 2),
    x2=rep(letters[1:2], each=2),
    freq=1:4
  )
  pdf(NULL)
  expect_snapshot_value(alluvial(d[,1:2], freq=d$freq), style = "deparse")
  dev.off()
})

test_that("alluvial() produces a proper plot", {
  skip_on_cran()
  skip_on_ci()
  d <- data.frame(
    x1=rep(letters[1:2], 2),
    x2=rep(letters[1:2], each=2),
    freq=1:4
  )
  expect_snapshot_file({
    tfile <- tempfile()
    png(tfile)
    alluvial(d[,1:2], freq=d$freq)
    dev.off()
    tfile
  },
    "alluvial.png"
  )
})



# Custom ordering ---------------------------------------------------------

test_that("ordering argument reorders alluvia on every axis", {
  d <- expand.grid(
    x1 = c("a", "b"),
    x2 = c("c", "d"),
    x3 = c("e", "f"),
    stringsAsFactors = FALSE
  )
  # Shuffle rows so default row order and order() permutations are non-trivial
  d <- d[c(5, 2, 8, 1, 6, 3, 7, 4), ]
  freq <- seq_len(nrow(d))

  ord <- list(
    order(d$x1, d$x3, d$x2),
    order(d$x2, d$x3, d$x1),
    order(d$x3, d$x2, d$x1)
  )

  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  res <- alluvial(d, freq = freq, ordering = ord)

  for (i in seq_along(ord)) {
    ep <- res$endpoints[res$endpoints$.axis == i, ]
    expect_equal(order(ep$.bottom), ord[[i]])
    expect_equal(order(ep$.top), ord[[i]])
  }

  # Mixed NULL and custom ordering components
  res_partial <- alluvial(d, freq = freq, ordering = list(NULL, ord[[2]], NULL))
  ep1 <- res_partial$endpoints[res_partial$endpoints$.axis == 1, ]
  ep2 <- res_partial$endpoints[res_partial$endpoints$.axis == 2, ]
  ep3 <- res_partial$endpoints[res_partial$endpoints$.axis == 3, ]
  expect_equal(order(ep1$.bottom), order(d$x1, d$x2, d$x3))
  expect_equal(order(ep2$.bottom), ord[[2]])
  expect_equal(order(ep3$.bottom), order(d$x3, d$x1, d$x2))
})

test_that("ordering validates component structure", {
  d <- data.frame(
    x1 = rep(letters[1:2], 2),
    x2 = rep(letters[1:2], each = 2),
    freq = 1:4
  )
  expect_error(
    alluvial(d[, 1:2], freq = d$freq, ordering = list(1:4)),
    "should have 2 components"
  )
  expect_error(
    alluvial(d[, 1:2], freq = d$freq, ordering = list(1:3, NULL)),
    "permutations of 1:4"
  )
  expect_error(
    alluvial(d[, 1:2], freq = d$freq, ordering = list(c(1, 1, 2, 3), NULL)),
    "permutations of 1:4"
  )
})
